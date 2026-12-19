//! A growable two-space copying heap and zero-barrier generational nursery collector.
//!
//! Every allocated block starts with a single-word header packing its payload size in words and
//! whether the collector should scan its payload fields (`(size_words << 8) | tag`, bit 0 clear).
//! Collection runs Cheney's breadth-first copying algorithm, overwriting old from-space headers
//! with forwarding pointers (`new_payload | 1`) and growing semispace capacity geometrically when
//! live data outgrows the active space.
//!
//! Values use the same one-bit convention as OCaml: odd words are immediate values, while managed
//! pointers are word-aligned base payload pointers (`header + 8`) and therefore even. Full-width
//! scalars that cannot surrender a tag bit live in opaque one-word blocks. Because every managed
//! pointer points directly to a block payload base, locating its header is a single constant
//! subtraction with no block-start bitmap or dead-nursery header walk.

use alloc::{boxed::Box, vec};
use core::{mem::size_of, ptr};
use zydeco_machine::clif::{BLOCK_HEADER_BYTES, BLOCK_HEADER_SIZE_SHIFT};
use zydeco_machine::native::{AllocationKind, IMMEDIATE_TAG, WORD_BYTES, Word};

const FORWARDED_BIT: Word = 1;
const TAG_MASK: Word = 0xff;
pub(crate) const MAX_BLOCK_WORDS: usize = Word::MAX >> BLOCK_HEADER_SIZE_SHIFT;

/// Default initial semispace size (64 KiB) before geometric growth.
pub const DEFAULT_INITIAL_SPACE_BYTES: usize = 64 * 1024;
/// Default L2-resident nursery size (256 KiB) for [`GenerationalHeap`].
pub const DEFAULT_NURSERY_BYTES: usize = 256 * 1024;
/// Default initial tenured semispace size (512 KiB) for [`GenerationalHeap`].
pub const DEFAULT_INITIAL_TENURED_BYTES: usize = 512 * 1024;
/// Objects at or above this threshold (64 KiB) allocate directly in the tenured space.
const DIRECT_TENURE_BYTES: usize = 64 * 1024;
/// Reusable semispaces larger than 4 MiB shrink back to initial capacity on [`CheneyHeap::reset`].
pub const REUSE_SHRINK_THRESHOLD_BYTES: usize = 4 * 1024 * 1024;

/// Single-word header immediately before every managed payload pointer returned to generated code.
///
/// Unforwarded headers store `(size_words << BLOCK_HEADER_SIZE_SHIFT) | tag` with bit 0 clear.
/// Once copied during collection, the old from-space header stores `new_payload | FORWARDED_BIT`.
#[derive(Clone, Copy)]
#[repr(transparent)]
struct BlockHeader(Word);

const HEADER_BYTES: usize = size_of::<BlockHeader>();

const _: () = {
    assert!(size_of::<Word>() == WORD_BYTES, "the native runtime requires 64-bit words");
    assert!(HEADER_BYTES == WORD_BYTES);
    assert!(HEADER_BYTES == BLOCK_HEADER_BYTES);
};

impl BlockHeader {
    fn new(size_words: usize, tag: AllocationKind) -> Self {
        debug_assert!(size_words <= MAX_BLOCK_WORDS);
        Self((size_words << BLOCK_HEADER_SIZE_SHIFT) | (tag as Word))
    }

    fn size_words(self) -> usize {
        debug_assert_eq!(self.0 & FORWARDED_BIT, 0);
        self.0 >> BLOCK_HEADER_SIZE_SHIFT
    }

    fn tag(self) -> AllocationKind {
        debug_assert_eq!(self.0 & FORWARDED_BIT, 0);
        match self.0 & TAG_MASK {
            | value if value == AllocationKind::Scanned as Word => AllocationKind::Scanned,
            | value if value == AllocationKind::Opaque as Word => AllocationKind::Opaque,
            | value => panic!("invalid runtime block tag {value}"),
        }
    }

    fn forwarded_to(self) -> Option<*mut u8> {
        (self.0 & FORWARDED_BIT != 0).then_some((self.0 & !FORWARDED_BIT) as *mut u8)
    }

    fn set_forwarded_to(&mut self, payload: *mut u8) {
        debug_assert_eq!(payload as Word & FORWARDED_BIT, 0);
        self.0 = payload as Word | FORWARDED_BIT;
    }
}

/// Return the payload word count of an unforwarded managed heap block.
///
/// # Safety
///
/// `payload` must point to the base payload of a live, unforwarded managed block.
pub unsafe fn block_size_words(payload: *const u8) -> usize {
    let header = unsafe { payload.sub(HEADER_BYTES).cast::<BlockHeader>().read() };
    debug_assert!(header.forwarded_to().is_none());
    header.size_words()
}

/// Return the block header pointer when `value` is a word-aligned managed payload base inside
/// `[base, base + used)`. Immediates, misaligned words, and external addresses return `None`.
#[inline]
fn managed_header(value: Word, base: *mut u8, used: usize) -> Option<*mut BlockHeader> {
    if value & IMMEDIATE_TAG != 0 || value & (WORD_BYTES - 1) != 0 {
        return None;
    }
    let offset = value.checked_sub(base as Word)?;
    if offset < HEADER_BYTES || offset >= used {
        return None;
    }
    Some(unsafe { base.add(offset - HEADER_BYTES).cast::<BlockHeader>() })
}

/// Copy the block headed at `old_header` into to-space if not already forwarded, returning the
/// destination payload pointer.
#[inline]
unsafe fn copy_block(
    old_header: *mut BlockHeader, to_base: *mut u8, to_used: &mut usize, to_cap: usize,
) -> Word {
    let old_contents = unsafe { old_header.read() };
    if let Some(new_payload) = old_contents.forwarded_to() {
        return new_payload as Word;
    }
    let cell_bytes = CheneyHeap::cell_bytes(old_contents.size_words())
        .expect("a heap block has an invalid size");
    assert!(*to_used + cell_bytes <= to_cap, "live data does not fit in to-space");
    let new_header = unsafe { to_base.add(*to_used).cast::<BlockHeader>() };
    unsafe { ptr::copy_nonoverlapping(old_header.cast::<u8>(), new_header.cast(), cell_bytes) };
    let new_payload = unsafe { new_header.cast::<u8>().add(HEADER_BYTES) };
    unsafe { (*old_header).set_forwarded_to(new_payload) };
    *to_used += cell_bytes;
    new_payload as Word
}

/// One word-aligned semispace buffer.
#[repr(align(8))]
struct Space(Box<[Word]>);

impl Space {
    fn new(bytes: usize) -> Self {
        Self(vec![0; bytes.div_ceil(WORD_BYTES)].into_boxed_slice())
    }

    fn base(&mut self) -> *mut u8 {
        self.0.as_mut_ptr().cast()
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct OutOfMemory {
    pub requested_words: usize,
    pub live_bytes: usize,
    pub capacity_bytes: usize,
}

/// Cumulative allocation and collection telemetry observed on a managed heap.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct HeapStats {
    pub allocated_bytes: u64,
    pub copied_bytes: u64,
    pub collections: u64,
    pub live_bytes: usize,
    pub peak_semispace_bytes: usize,
}

#[derive(Clone, Copy)]
pub struct RootRange {
    pub start: *mut Word,
    pub end: *mut Word,
}

impl RootRange {
    pub const EMPTY: Self = Self { start: ptr::null_mut(), end: ptr::null_mut() };
}

pub struct Roots<'a> {
    pub stack: RootRange,
    pub frame: RootRange,
    pub slots: &'a mut [*mut Word],
}

/// Publish a complete root set only when collection needs to inspect it.
pub trait RootSource {
    fn with_roots<T>(self, trace: impl FnOnce(Roots<'_>) -> T) -> T;
}

impl RootSource for Roots<'_> {
    fn with_roots<T>(self, trace: impl FnOnce(Roots<'_>) -> T) -> T {
        trace(self)
    }
}

/// Two semispaces and the bump cursor in the currently active one.
pub struct CheneyHeap {
    spaces: [Space; 2],
    space_bytes: [usize; 2],
    initial_bytes: usize,
    max_bytes: Option<usize>,
    next_to_capacity: usize,
    active: usize,
    used: usize,
    baseline_live_bytes: usize,
    retired_allocated_bytes: u64,
    copied_bytes: u64,
    peak_semispace_bytes: usize,
    collections: usize,
}

impl Default for CheneyHeap {
    fn default() -> Self {
        Self::new()
    }
}

impl CheneyHeap {
    pub fn new() -> Self {
        Self::with_limits(DEFAULT_INITIAL_SPACE_BYTES, None)
    }

    /// Construct a heap with configurable initial semispace bytes and an optional growth ceiling.
    pub fn with_limits(initial_bytes: usize, max_bytes: Option<usize>) -> Self {
        assert!(initial_bytes >= HEADER_BYTES, "initial semispace must fit at least one header");
        assert!(initial_bytes.is_multiple_of(WORD_BYTES), "semispace capacity must be aligned");
        if let Some(max) = max_bytes {
            assert!(max >= initial_bytes, "maximum heap capacity cannot be below initial size");
            assert!(max.is_multiple_of(WORD_BYTES), "maximum heap capacity must be aligned");
        }
        Self {
            spaces: [Space::new(initial_bytes), Space::new(initial_bytes)],
            space_bytes: [initial_bytes, initial_bytes],
            initial_bytes,
            max_bytes,
            next_to_capacity: initial_bytes,
            active: 0,
            used: 0,
            baseline_live_bytes: 0,
            retired_allocated_bytes: 0,
            copied_bytes: 0,
            peak_semispace_bytes: initial_bytes,
            collections: 0,
        }
    }

    /// Current active semispace capacity in bytes.
    pub fn capacity_bytes(&self) -> usize {
        self.space_bytes[self.active]
    }

    /// Active bytes occupied by live/allocated blocks since the last collection.
    pub fn used_bytes(&self) -> usize {
        self.used
    }

    /// Number of copying collections performed on this heap.
    pub fn collections(&self) -> usize {
        self.collections
    }

    /// Cumulative mutator allocation, copying work, and peak semispace size.
    pub fn stats(&self) -> HeapStats {
        let epoch_allocated = self.used.saturating_sub(self.baseline_live_bytes) as u64;
        HeapStats {
            allocated_bytes: self.retired_allocated_bytes + epoch_allocated,
            copied_bytes: self.copied_bytes,
            collections: self.collections as u64,
            live_bytes: self.used,
            peak_semispace_bytes: self.peak_semispace_bytes,
        }
    }

    /// Current `[ptr, limit)` bump-allocation window in the active semispace.
    pub fn bump_bounds(&mut self) -> (*mut u8, *mut u8) {
        let cap = self.capacity_bytes();
        let base = self.active_base();
        unsafe { (base.add(self.used), base.add(cap)) }
    }

    /// Commit an inline bump-allocation cursor inside the active semispace.
    ///
    /// # Safety
    ///
    /// Every block between the previous cursor and `alloc_ptr` must start with a valid
    /// initialized `BlockHeader` covering contiguous bytes up to `alloc_ptr`.
    pub unsafe fn sync_bump_ptr(&mut self, alloc_ptr: *mut u8) {
        let base = self.active_base();
        let offset = unsafe { alloc_ptr.offset_from(base) };
        debug_assert!(offset >= 0, "bump pointer precedes active semispace");
        let offset = offset as usize;
        debug_assert!(offset >= self.used, "bump pointer moved backwards");
        debug_assert!(offset <= self.capacity_bytes(), "bump pointer overflowed semispace");
        debug_assert_eq!(offset % WORD_BYTES, 0, "bump pointer misaligned");
        self.used = offset;
    }

    /// Reset cursor and live state for runtime instance reuse, shrinking oversized buffers.
    pub fn reset(&mut self) {
        self.active = 0;
        self.used = 0;
        self.baseline_live_bytes = 0;
        self.retired_allocated_bytes = 0;
        self.copied_bytes = 0;
        self.collections = 0;
        self.next_to_capacity = self.initial_bytes;
        let shrink_limit = REUSE_SHRINK_THRESHOLD_BYTES.max(self.initial_bytes);
        for index in 0..2 {
            if self.space_bytes[index] > shrink_limit {
                self.spaces[index] = Space::new(self.initial_bytes);
                self.space_bytes[index] = self.initial_bytes;
            }
        }
        self.peak_semispace_bytes = self.space_bytes[0].max(self.space_bytes[1]);
    }

    /// Allocate a block, collecting (and growing geometrically when needed) if full.
    ///
    /// # Safety
    ///
    /// The root source must publish every live root. Its stack range and every nonnull slot
    /// address must be valid, word-aligned, writable, and exclusive while `trace` runs.
    pub unsafe fn allocate(
        &mut self, size_words: usize, tag: AllocationKind, roots: impl RootSource,
    ) -> Result<*mut u8, OutOfMemory> {
        let cell_bytes = Self::cell_bytes(size_words).ok_or_else(|| self.oom(size_words))?;
        if self.max_bytes.is_some_and(|max| cell_bytes > max) {
            return Err(self.oom(size_words));
        }

        if self.used.checked_add(cell_bytes).is_none_or(|total| total > self.capacity_bytes()) {
            let fits = roots
                .with_roots(|mut roots| unsafe { self.collect_or_grow(cell_bytes, &mut roots) });
            if !fits {
                return Err(self.oom(size_words));
            }
        }

        let base = unsafe { self.active_base().add(self.used) };
        unsafe { base.cast::<BlockHeader>().write(BlockHeader::new(size_words, tag)) };
        let payload = unsafe { base.add(HEADER_BYTES) };
        self.used += cell_bytes;
        Ok(payload)
    }

    unsafe fn collect_or_grow(&mut self, cell_bytes: usize, roots: &mut Roots<'_>) -> bool {
        let from_cap = self.capacity_bytes();
        let mut target_cap = self.next_to_capacity.max(from_cap);
        if cell_bytes > target_cap {
            let Some(grown) = self.grown_capacity(cell_bytes) else {
                return false;
            };
            target_cap = grown;
        }
        let to_index = 1 - self.active;
        self.ensure_space(to_index, target_cap);
        unsafe { self.collect(roots) };

        let Some(needed) = self.used.checked_add(cell_bytes) else {
            return false;
        };
        if needed > self.capacity_bytes() {
            let Some(bigger) = self.grown_capacity(needed) else {
                return false;
            };
            let next_to = 1 - self.active;
            self.ensure_space(next_to, bigger);
            unsafe { self.collect(roots) };
        }

        if let Some(doubled_live) = self.used.checked_mul(2)
            && doubled_live > self.capacity_bytes()
            && let Some(grown) = self.grown_capacity(doubled_live)
        {
            self.next_to_capacity = grown;
        } else {
            self.next_to_capacity = self.next_to_capacity.max(self.capacity_bytes());
        }

        self.used.checked_add(cell_bytes).is_some_and(|total| total <= self.capacity_bytes())
    }

    fn grown_capacity(&self, min_bytes: usize) -> Option<usize> {
        let aligned_min = min_bytes.checked_next_multiple_of(WORD_BYTES)?;
        if let Some(max) = self.max_bytes
            && aligned_min > max
        {
            return None;
        }
        let doubled = self.capacity_bytes().saturating_mul(2);
        let raw = doubled.max(aligned_min);
        let target = raw.checked_next_power_of_two().unwrap_or(aligned_min);
        Some(self.max_bytes.map_or(target, |max| target.min(max)))
    }

    fn ensure_space(&mut self, index: usize, target_bytes: usize) {
        if self.space_bytes[index] < target_bytes {
            self.spaces[index] = Space::new(target_bytes);
            self.space_bytes[index] = target_bytes;
        }
        self.peak_semispace_bytes = self.peak_semispace_bytes.max(self.space_bytes[index]);
    }

    fn cell_bytes(size_words: usize) -> Option<usize> {
        if size_words > MAX_BLOCK_WORDS {
            return None;
        }
        HEADER_BYTES.checked_add(size_words.checked_mul(WORD_BYTES)?)
    }

    fn oom(&self, requested_words: usize) -> OutOfMemory {
        OutOfMemory {
            requested_words,
            live_bytes: self.used,
            capacity_bytes: self.capacity_bytes(),
        }
    }

    fn active_base(&mut self) -> *mut u8 {
        self.spaces[self.active].base()
    }

    /// Swap semispaces and copy the transitive closure of the roots.
    unsafe fn collect(&mut self, roots: &mut Roots<'_>) {
        let from_index = self.active;
        let to_index = 1 - from_index;
        let from_base = self.spaces[from_index].base();
        let to_base = self.spaces[to_index].base();
        let from_used = self.used;
        let to_cap = self.space_bytes[to_index];
        let mut to_used = 0;

        for range in [roots.stack, roots.frame] {
            if !range.start.is_null() {
                unsafe {
                    Self::forward_range(
                        range.start,
                        range.end,
                        from_base,
                        from_used,
                        to_base,
                        &mut to_used,
                        to_cap,
                    );
                }
            }
        }
        for root in roots.slots.iter_mut().filter(|root| !root.is_null()) {
            let value = unsafe { **root };
            unsafe {
                **root = Self::forward(value, from_base, from_used, to_base, &mut to_used, to_cap);
            }
        }

        let mut scan = 0;
        while scan < to_used {
            let header_pointer = unsafe { to_base.add(scan).cast::<BlockHeader>() };
            let header = unsafe { header_pointer.read() };
            debug_assert!(header.forwarded_to().is_none());
            let size_words = header.size_words();
            let payload = unsafe { header_pointer.cast::<u8>().add(HEADER_BYTES).cast::<Word>() };

            if header.tag() == AllocationKind::Scanned {
                for index in 0..size_words {
                    let slot = unsafe { payload.add(index) };
                    let value = unsafe { slot.read() };
                    let forwarded = unsafe {
                        Self::forward(value, from_base, from_used, to_base, &mut to_used, to_cap)
                    };
                    unsafe { slot.write(forwarded) };
                }
            }
            scan += Self::cell_bytes(size_words).expect("valid block size overflowed");
        }
        debug_assert_eq!(scan, to_used);

        self.retired_allocated_bytes += from_used.saturating_sub(self.baseline_live_bytes) as u64;
        self.copied_bytes += to_used as u64;
        self.baseline_live_bytes = to_used;
        self.active = to_index;
        self.used = to_used;
        self.collections += 1;
    }

    unsafe fn forward_range(
        start: *mut Word, end: *mut Word, from_base: *mut u8, from_used: usize, to_base: *mut u8,
        to_used: &mut usize, to_cap: usize,
    ) {
        debug_assert!(start <= end);
        let mut slot = start;
        while slot < end {
            let value = unsafe { slot.read() };
            let forwarded =
                unsafe { Self::forward(value, from_base, from_used, to_base, to_used, to_cap) };
            unsafe { slot.write(forwarded) };
            slot = unsafe { slot.add(1) };
        }
    }

    #[inline]
    unsafe fn forward(
        value: Word, from_base: *mut u8, from_used: usize, to_base: *mut u8, to_used: &mut usize,
        to_cap: usize,
    ) -> Word {
        let Some(old_header) = managed_header(value, from_base, from_used) else {
            return value;
        };
        unsafe { copy_block(old_header, to_base, to_used, to_cap) }
    }
}

/// Two-generation copying heap exploiting strict immutability of managed `Scanned` blocks.
///
/// Mutator allocations bump inside a fixed L2-cache-friendly nursery. Because Zydeco never mutates
/// an existing scanned heap block to store a pointer to a younger block, tenured blocks never
/// reference nursery blocks; minor collections trace only stack/frame/host roots and evacuate
/// reachable nursery survivors directly into the active tenured semispace in `O(live_nursery)`
/// time without scanning tenured data or touching dead nursery objects.
pub struct GenerationalHeap {
    nursery: Space,
    nursery_bytes: usize,
    nursery_used: usize,
    tenured: CheneyHeap,
    retired_allocated_bytes: u64,
    copied_bytes: u64,
    minor_collections: u64,
    major_collections: u64,
}

impl Default for GenerationalHeap {
    fn default() -> Self {
        Self::new()
    }
}

impl GenerationalHeap {
    pub fn new() -> Self {
        Self::with_capacities(DEFAULT_NURSERY_BYTES, DEFAULT_INITIAL_TENURED_BYTES, None)
    }

    /// Construct a generational heap with explicit nursery, initial tenured, and optional
    /// maximum tenured capacities.
    pub fn with_capacities(
        nursery_bytes: usize, tenured_bytes: usize, max_tenured_bytes: Option<usize>,
    ) -> Self {
        assert!(nursery_bytes >= HEADER_BYTES, "nursery must fit at least one header");
        assert!(nursery_bytes.is_multiple_of(WORD_BYTES), "nursery capacity must be aligned");
        Self {
            nursery: Space::new(nursery_bytes),
            nursery_bytes,
            nursery_used: 0,
            tenured: CheneyHeap::with_limits(tenured_bytes, max_tenured_bytes),
            retired_allocated_bytes: 0,
            copied_bytes: 0,
            minor_collections: 0,
            major_collections: 0,
        }
    }

    pub fn minor_collections(&self) -> u64 {
        self.minor_collections
    }

    pub fn major_collections(&self) -> u64 {
        self.major_collections
    }

    pub fn collections(&self) -> u64 {
        self.minor_collections + self.major_collections
    }

    pub fn stats(&self) -> HeapStats {
        HeapStats {
            allocated_bytes: self.retired_allocated_bytes + self.nursery_used as u64,
            copied_bytes: self.copied_bytes,
            collections: self.collections(),
            live_bytes: self.tenured.used_bytes() + self.nursery_used,
            peak_semispace_bytes: self.nursery_bytes + self.tenured.peak_semispace_bytes,
        }
    }

    fn nursery_limit_bytes(&self) -> usize {
        match self.tenured.max_bytes {
            | Some(max) => self.nursery_bytes.min(max.saturating_sub(self.tenured.used)),
            | None => self.nursery_bytes,
        }
    }

    /// Current `[ptr, limit)` inline bump-allocation window inside the nursery.
    pub fn bump_bounds(&mut self) -> (*mut u8, *mut u8) {
        let limit = self.nursery_limit_bytes();
        let base = self.nursery.base();
        debug_assert!(self.nursery_used <= limit);
        unsafe { (base.add(self.nursery_used), base.add(limit)) }
    }

    /// Commit an inline bump-allocation cursor inside the nursery.
    ///
    /// # Safety
    ///
    /// Every block between the previous cursor and `alloc_ptr` must start with a valid
    /// initialized `BlockHeader` covering contiguous bytes up to `alloc_ptr`.
    pub unsafe fn sync_bump_ptr(&mut self, alloc_ptr: *mut u8) {
        let base = self.nursery.base();
        let offset = unsafe { alloc_ptr.offset_from(base) };
        debug_assert!(offset >= 0, "bump pointer precedes nursery");
        let offset = offset as usize;
        debug_assert!(offset >= self.nursery_used, "bump pointer moved backwards");
        debug_assert!(offset <= self.nursery_limit_bytes(), "bump pointer overflowed nursery");
        debug_assert_eq!(offset % WORD_BYTES, 0, "bump pointer misaligned");
        self.nursery_used = offset;
    }

    /// Reset nursery and tenured state for runtime instance reuse.
    pub fn reset(&mut self) {
        self.nursery_used = 0;
        self.retired_allocated_bytes = 0;
        self.copied_bytes = 0;
        self.minor_collections = 0;
        self.major_collections = 0;
        self.tenured.reset();
    }

    fn oom(&self, requested_words: usize) -> OutOfMemory {
        OutOfMemory {
            requested_words,
            live_bytes: self.tenured.used + self.nursery_used,
            capacity_bytes: self.tenured.capacity_bytes(),
        }
    }

    /// Allocate a block, promoting nursery survivors or running a major collection when full.
    ///
    /// # Safety
    ///
    /// The root source must publish every live root. Its stack range and every nonnull slot
    /// address must be valid, word-aligned, writable, and exclusive while `trace` runs.
    pub unsafe fn allocate(
        &mut self, size_words: usize, tag: AllocationKind, roots: impl RootSource,
    ) -> Result<*mut u8, OutOfMemory> {
        let cell_bytes = CheneyHeap::cell_bytes(size_words).ok_or_else(|| self.oom(size_words))?;
        if self.tenured.max_bytes.is_some_and(|max| cell_bytes > max) {
            return Err(self.oom(size_words));
        }

        if cell_bytes >= DIRECT_TENURE_BYTES || cell_bytes > self.nursery_bytes {
            return unsafe { self.allocate_direct_tenured(size_words, cell_bytes, tag, roots) };
        }

        let limit = self.nursery_limit_bytes();
        if self.nursery_used.checked_add(cell_bytes).is_none_or(|total| total > limit) {
            let fits = roots.with_roots(|mut roots| unsafe {
                self.reclaim_for_nursery(cell_bytes, &mut roots)
            });
            if !fits {
                return Err(self.oom(size_words));
            }
        }

        Ok(unsafe { self.bump_nursery(size_words, cell_bytes, tag) })
    }

    unsafe fn bump_nursery(
        &mut self, size_words: usize, cell_bytes: usize, tag: AllocationKind,
    ) -> *mut u8 {
        let base = unsafe { self.nursery.base().add(self.nursery_used) };
        unsafe { base.cast::<BlockHeader>().write(BlockHeader::new(size_words, tag)) };
        let payload = unsafe { base.add(HEADER_BYTES) };
        self.nursery_used += cell_bytes;
        payload
    }

    unsafe fn allocate_direct_tenured(
        &mut self, size_words: usize, cell_bytes: usize, tag: AllocationKind,
        roots: impl RootSource,
    ) -> Result<*mut u8, OutOfMemory> {
        let needs_space = self
            .tenured
            .used
            .checked_add(self.nursery_used)
            .and_then(|used| used.checked_add(cell_bytes))
            .is_none_or(|total| total > self.tenured.capacity_bytes());
        if self.nursery_used > 0 || needs_space {
            let fits = roots.with_roots(|mut roots| unsafe {
                if !needs_space {
                    self.collect_minor(&mut roots);
                    true
                } else {
                    self.collect_major(cell_bytes, &mut roots)
                }
            });
            if !fits {
                return Err(self.oom(size_words));
            }
        }

        let base = unsafe { self.tenured.active_base().add(self.tenured.used) };
        unsafe { base.cast::<BlockHeader>().write(BlockHeader::new(size_words, tag)) };
        let payload = unsafe { base.add(HEADER_BYTES) };
        self.tenured.used += cell_bytes;
        self.retired_allocated_bytes += cell_bytes as u64;
        Ok(payload)
    }

    unsafe fn reclaim_for_nursery(&mut self, cell_bytes: usize, roots: &mut Roots<'_>) -> bool {
        let can_minor = self.nursery_used > 0
            && self
                .tenured
                .used
                .checked_add(self.nursery_used)
                .is_some_and(|total| total <= self.tenured.capacity_bytes());
        if can_minor {
            unsafe { self.collect_minor(roots) };
            if cell_bytes <= self.nursery_limit_bytes() {
                return true;
            }
        }
        unsafe { self.collect_major(cell_bytes, roots) }
    }

    /// Evacuate reachable nursery objects directly into the active tenured semispace.
    unsafe fn collect_minor(&mut self, roots: &mut Roots<'_>) {
        let active = self.tenured.active;
        let n_base = self.nursery.base();
        let n_used = self.nursery_used;
        let t_base = self.tenured.spaces[active].base();
        let t_start = self.tenured.used;
        let mut t_used = t_start;
        let t_cap = self.tenured.space_bytes[active];

        for range in [roots.stack, roots.frame] {
            if !range.start.is_null() {
                unsafe {
                    CheneyHeap::forward_range(
                        range.start,
                        range.end,
                        n_base,
                        n_used,
                        t_base,
                        &mut t_used,
                        t_cap,
                    );
                }
            }
        }
        for root in roots.slots.iter_mut().filter(|root| !root.is_null()) {
            let value = unsafe { **root };
            unsafe {
                **root = CheneyHeap::forward(value, n_base, n_used, t_base, &mut t_used, t_cap);
            }
        }

        let mut scan = t_start;
        while scan < t_used {
            let header_ptr = unsafe { t_base.add(scan).cast::<BlockHeader>() };
            let header = unsafe { header_ptr.read() };
            let size_words = header.size_words();
            let payload = unsafe { header_ptr.cast::<u8>().add(HEADER_BYTES).cast::<Word>() };
            if header.tag() == AllocationKind::Scanned {
                for index in 0..size_words {
                    let slot = unsafe { payload.add(index) };
                    let value = unsafe { slot.read() };
                    let forwarded = unsafe {
                        CheneyHeap::forward(value, n_base, n_used, t_base, &mut t_used, t_cap)
                    };
                    unsafe { slot.write(forwarded) };
                }
            }
            scan += CheneyHeap::cell_bytes(size_words).expect("valid block size overflowed");
        }
        debug_assert_eq!(scan, t_used);

        self.retired_allocated_bytes += n_used as u64;
        self.copied_bytes += (t_used - t_start) as u64;
        self.tenured.used = t_used;
        self.nursery_used = 0;
        self.minor_collections += 1;
    }

    /// Evacuate both the nursery and the active tenured semispace into the inactive tenured space.
    unsafe fn collect_major(&mut self, extra_bytes: usize, roots: &mut Roots<'_>) -> bool {
        let from_index = self.tenured.active;
        let worst_case =
            self.tenured.used.saturating_add(self.nursery_used).saturating_add(extra_bytes);
        let mut target_cap = self.tenured.next_to_capacity.max(self.tenured.capacity_bytes());
        if worst_case > target_cap
            && let Some(grown) = self.tenured.grown_capacity(worst_case)
        {
            target_cap = grown;
        }
        if let Some(max) = self.tenured.max_bytes {
            target_cap = target_cap.min(max);
        }

        let to_index = 1 - from_index;
        self.tenured.ensure_space(to_index, target_cap);

        let n_base = self.nursery.base();
        let n_used = self.nursery_used;
        let from_base = self.tenured.spaces[from_index].base();
        let from_used = self.tenured.used;
        let to_base = self.tenured.spaces[to_index].base();
        let to_cap = self.tenured.space_bytes[to_index];
        let mut to_used = 0;

        for range in [roots.stack, roots.frame] {
            if !range.start.is_null() {
                let mut slot = range.start;
                while slot < range.end {
                    let value = unsafe { slot.read() };
                    let forwarded = unsafe {
                        Self::forward_major(
                            value,
                            n_base,
                            n_used,
                            from_base,
                            from_used,
                            to_base,
                            &mut to_used,
                            to_cap,
                        )
                    };
                    unsafe { slot.write(forwarded) };
                    slot = unsafe { slot.add(1) };
                }
            }
        }
        for root in roots.slots.iter_mut().filter(|root| !root.is_null()) {
            let value = unsafe { **root };
            let forwarded = unsafe {
                Self::forward_major(
                    value,
                    n_base,
                    n_used,
                    from_base,
                    from_used,
                    to_base,
                    &mut to_used,
                    to_cap,
                )
            };
            unsafe { **root = forwarded };
        }

        let mut scan = 0;
        while scan < to_used {
            let header_ptr = unsafe { to_base.add(scan).cast::<BlockHeader>() };
            let header = unsafe { header_ptr.read() };
            let size_words = header.size_words();
            let payload = unsafe { header_ptr.cast::<u8>().add(HEADER_BYTES).cast::<Word>() };
            if header.tag() == AllocationKind::Scanned {
                for index in 0..size_words {
                    let slot = unsafe { payload.add(index) };
                    let value = unsafe { slot.read() };
                    let forwarded = unsafe {
                        Self::forward_major(
                            value,
                            n_base,
                            n_used,
                            from_base,
                            from_used,
                            to_base,
                            &mut to_used,
                            to_cap,
                        )
                    };
                    unsafe { slot.write(forwarded) };
                }
            }
            scan += CheneyHeap::cell_bytes(size_words).expect("valid block size overflowed");
        }
        debug_assert_eq!(scan, to_used);

        self.retired_allocated_bytes += n_used as u64;
        self.copied_bytes += to_used as u64;
        self.nursery_used = 0;
        self.tenured.active = to_index;
        self.tenured.used = to_used;
        self.major_collections += 1;

        if let Some(quad_live) = to_used.checked_mul(4)
            && to_used.saturating_mul(3) > self.tenured.capacity_bytes()
            && let Some(grown) = self.tenured.grown_capacity(quad_live)
        {
            self.tenured.next_to_capacity = grown;
        } else {
            self.tenured.next_to_capacity =
                self.tenured.next_to_capacity.max(self.tenured.capacity_bytes());
        }

        let Some(needed) = self.tenured.used.checked_add(extra_bytes) else {
            return false;
        };
        if needed > self.tenured.capacity_bytes() {
            let Some(bigger) = self.tenured.grown_capacity(needed) else {
                return false;
            };
            let next_to = 1 - self.tenured.active;
            self.tenured.ensure_space(next_to, bigger);
            unsafe { self.tenured.collect(roots) };
            self.copied_bytes += self.tenured.used as u64;
            self.major_collections += 1;
        }

        self.tenured.used.checked_add(extra_bytes).is_some_and(|total| {
            total <= self.tenured.capacity_bytes()
                && self.tenured.max_bytes.is_none_or(|max| total <= max)
        })
    }

    #[allow(clippy::too_many_arguments)]
    #[inline]
    unsafe fn forward_major(
        value: Word, n_base: *mut u8, n_used: usize, from_base: *mut u8, from_used: usize,
        to_base: *mut u8, to_used: &mut usize, to_cap: usize,
    ) -> Word {
        let Some(old_header) = managed_header(value, n_base, n_used)
            .or_else(|| managed_header(value, from_base, from_used))
        else {
            return value;
        };
        unsafe { copy_block(old_header, to_base, to_used, to_cap) }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::vec::Vec;

    struct TestRoots<const N: usize> {
        words: [Word; N],
    }

    impl<const N: usize> TestRoots<N> {
        fn new(words: [Word; N]) -> Self {
            Self { words }
        }

        fn roots(&mut self) -> Roots<'_> {
            let start = self.words.as_mut_ptr();
            Roots {
                stack: RootRange { start, end: unsafe { start.add(N) } },
                frame: RootRange::EMPTY,
                slots: &mut [],
            }
        }

        unsafe fn allocate(
            &mut self, heap: &mut CheneyHeap, words: usize, tag: AllocationKind,
        ) -> Result<*mut u8, OutOfMemory> {
            unsafe { heap.allocate(words, tag, self.roots()) }
        }

        unsafe fn collect(&mut self, heap: &mut CheneyHeap) {
            let mut roots = self.roots();
            unsafe { heap.collect(&mut roots) };
        }
    }

    unsafe fn write_words(payload: *mut u8, words: &[Word]) {
        for (index, word) in words.iter().copied().enumerate() {
            unsafe { payload.cast::<Word>().add(index).write(word) };
        }
    }

    fn immediate(value: Word) -> Word {
        (value << 1) | IMMEDIATE_TAG
    }

    #[test]
    fn managed_header_accepts_base_payloads_and_rejects_invalid_or_external_words() {
        let mut heap = CheneyHeap::with_limits(4096, Some(4096));
        let mut roots = TestRoots::new([]);
        let base = heap.active_base();
        let blocks = [1, 58, 1, 119, 3, 190, 64, 1]
            .into_iter()
            .map(|words| {
                let payload =
                    unsafe { roots.allocate(&mut heap, words, AllocationKind::Scanned) }.unwrap();
                unsafe { write_words(payload, &vec![IMMEDIATE_TAG; words]) };
                (payload as Word, words)
            })
            .collect::<Vec<_>>();
        let used = heap.used_bytes();

        for &(payload, words) in &blocks {
            let header = managed_header(payload, base, used).expect("base payload pointer");
            assert_eq!(header as Word + HEADER_BYTES, payload);
            assert_eq!(unsafe { block_size_words(payload as *const u8) }, words);
            for invalid in [payload | IMMEDIATE_TAG, payload + 2] {
                assert!(managed_header(invalid, base, used).is_none());
            }
        }

        let foreign = IMMEDIATE_TAG;
        let inactive = heap.spaces[1 - heap.active].base() as Word + HEADER_BYTES;
        for invalid in [
            0,
            base as Word,
            ptr::from_ref(&foreign) as Word,
            inactive,
            base as Word + used,
            base as Word + 4096,
        ] {
            assert!(managed_header(invalid, base, used).is_none());
        }
        assert_eq!(heap.collections(), 0);
    }

    #[test]
    fn large_product_aliases_survive_semispace_reuse() {
        let mut heap = CheneyHeap::with_limits(4096, Some(4096));
        let mut roots = TestRoots::new([IMMEDIATE_TAG; 3]);
        for _ in 0..32 {
            let garbage = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
            unsafe { write_words(garbage, &[IMMEDIATE_TAG]) };
        }
        let leaf = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
        unsafe { write_words(leaf, &[immediate(77)]) };
        roots.words[0] = leaf as Word;
        let product = unsafe { roots.allocate(&mut heap, 200, AllocationKind::Scanned) }.unwrap();
        let mut fields = (0..200).map(immediate).collect::<Vec<_>>();
        fields[199] = roots.words[0];
        unsafe { write_words(product, &fields) };
        roots.words = [product as Word, product as Word, roots.words[0]];

        for _ in 0..6 {
            let previous = roots.words[0];
            unsafe { roots.collect(&mut heap) };
            assert_ne!(roots.words[0], previous);
            assert_eq!(roots.words[0], roots.words[1]);
            assert_eq!(heap.used_bytes(), 2 * HEADER_BYTES + 201 * WORD_BYTES);
            let product = roots.words[0] as *const Word;
            for field in 0..199 {
                assert_eq!(unsafe { product.add(field).read() }, immediate(field));
            }
            assert_eq!(unsafe { product.add(199).read() }, roots.words[2]);
            assert_eq!(unsafe { (roots.words[2] as *const Word).read() }, immediate(77));

            while heap.used_bytes() + HEADER_BYTES + WORD_BYTES <= 4096 {
                let garbage =
                    unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
                unsafe { write_words(garbage, &[IMMEDIATE_TAG]) };
            }
        }
    }

    #[test]
    fn chain_collection_preserves_deep_linked_graphs() {
        for blocks in [1024, 4096, 16384] {
            let mut heap = CheneyHeap::with_limits(512 * 1024, Some(512 * 1024));
            let mut roots = TestRoots::new([IMMEDIATE_TAG]);
            for _ in 0..blocks {
                let previous = roots.words[0];
                let payload =
                    unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
                unsafe { write_words(payload, &[previous]) };
                roots.words[0] = payload as Word;
            }
            unsafe { roots.collect(&mut heap) };
            assert_eq!(heap.used_bytes(), blocks * (HEADER_BYTES + WORD_BYTES));
            let mut node = roots.words[0];
            for _ in 0..blocks {
                assert_ne!(node, IMMEDIATE_TAG);
                node = unsafe { (node as *const Word).read() };
            }
            assert_eq!(node, IMMEDIATE_TAG);
        }
    }

    #[test]
    fn shared_aliases_collapse_to_one_copied_block() {
        let mut heap = CheneyHeap::with_limits(512 * 1024, Some(512 * 1024));
        let mut roots = TestRoots::new([IMMEDIATE_TAG]);
        for _ in 0..4096 {
            let payload = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
            unsafe { write_words(payload, &[immediate(42)]) };
            roots.words[0] = payload as Word;
        }
        let mut aliases = TestRoots::new([roots.words[0]; 8192]);
        unsafe { aliases.collect(&mut heap) };
        assert_eq!(heap.used_bytes(), HEADER_BYTES + WORD_BYTES);
        assert!(aliases.words.iter().all(|&word| word == aliases.words[0]));
        assert_eq!(unsafe { (aliases.words[0] as *const Word).read() }, immediate(42));
    }

    #[test]
    fn copies_reachable_blocks_and_rewrites_edges() {
        let mut heap = CheneyHeap::with_limits(96, Some(96));
        let mut roots = TestRoots::new([0]);
        let leaf = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(leaf, &[immediate(41)]) };
        let parent = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(parent, &[leaf as Word]) };
        roots.words[0] = parent as Word;

        let garbage = unsafe { roots.allocate(&mut heap, 6, AllocationKind::Scanned).unwrap() };
        unsafe {
            write_words(
                garbage,
                &[
                    immediate(1),
                    immediate(2),
                    immediate(3),
                    immediate(4),
                    immediate(5),
                    immediate(6),
                ],
            );
        }
        let old_parent = roots.words[0];
        let fresh = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(fresh, &[immediate(99)]) };

        assert_eq!(heap.collections(), 1);
        assert_ne!(roots.words[0], old_parent);
        let moved_parent = roots.words[0] as *mut Word;
        let moved_leaf = unsafe { moved_parent.read() } as *mut Word;
        assert_eq!(unsafe { moved_leaf.read() }, immediate(41));
        assert_eq!(heap.used_bytes(), 3 * (HEADER_BYTES + WORD_BYTES));
    }

    #[test]
    fn tagged_immediate_cannot_be_mistaken_for_a_heap_pointer() {
        let mut heap = CheneyHeap::with_limits(56, Some(56));
        let mut roots = TestRoots::new([0]);
        let target = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        let pointer_shaped_payload = target as Word | IMMEDIATE_TAG;
        roots.words[0] = pointer_shaped_payload;

        let garbage = unsafe { roots.allocate(&mut heap, 2, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(garbage, &[IMMEDIATE_TAG, IMMEDIATE_TAG]) };
        let fresh = unsafe { roots.allocate(&mut heap, 2, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(fresh, &[IMMEDIATE_TAG, IMMEDIATE_TAG]) };

        assert_eq!(heap.collections(), 1);
        assert_eq!(roots.words[0], pointer_shaped_payload);
        assert_eq!(heap.used_bytes(), HEADER_BYTES + 2 * WORD_BYTES);
    }

    #[test]
    fn forwarding_breaks_cycles_without_a_mark_stack() {
        let mut heap = CheneyHeap::with_limits(64, Some(64));
        let mut roots = TestRoots::new([0]);
        let first = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        let second = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe {
            write_words(first, &[second as Word]);
            write_words(second, &[first as Word]);
        }
        roots.words[0] = first as Word;
        let garbage = unsafe { roots.allocate(&mut heap, 2, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(garbage, &[immediate(7), immediate(8)]) };
        let fresh = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(fresh, &[immediate(9)]) };

        let moved_first = roots.words[0] as *mut Word;
        let moved_second = unsafe { moved_first.read() } as *mut Word;
        assert_eq!(unsafe { moved_second.read() }, moved_first as Word);
        assert_eq!(heap.collections(), 1);
    }

    #[test]
    fn opaque_blocks_do_not_trace_payload_words() {
        let mut heap = CheneyHeap::with_limits(64, Some(64));
        let mut roots = TestRoots::new([0]);
        let target = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(target, &[immediate(77)]) };
        let opaque = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Opaque).unwrap() };
        unsafe { write_words(opaque, &[target as Word]) };
        roots.words[0] = opaque as Word;
        let garbage = unsafe { roots.allocate(&mut heap, 3, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(garbage, &[immediate(1), immediate(2), immediate(3)]) };
        let fresh = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(fresh, &[immediate(4)]) };

        assert_eq!(heap.collections(), 1);
        assert_eq!(heap.used_bytes(), 2 * (HEADER_BYTES + WORD_BYTES));
    }

    #[test]
    fn rewrites_registered_host_roots() {
        let mut heap = CheneyHeap::with_limits(56, Some(56));
        let mut roots = TestRoots::new([]);
        let target = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(target, &[immediate(55)]) };
        let mut host_value = target as Word;

        let garbage = unsafe { roots.allocate(&mut heap, 2, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(garbage, &[immediate(1), immediate(2)]) };
        let mut host_slots = [ptr::addr_of_mut!(host_value)];
        let empty = ptr::null_mut();
        let root_set = Roots {
            stack: RootRange { start: empty, end: empty },
            frame: RootRange::EMPTY,
            slots: &mut host_slots,
        };
        let fresh = unsafe { heap.allocate(2, AllocationKind::Scanned, root_set) }
            .expect("collection succeeds");
        unsafe { write_words(fresh, &[immediate(3), immediate(4)]) };

        assert_eq!(heap.collections(), 1);
        assert_ne!(host_value, target as Word);
        assert_eq!(unsafe { (host_value as *mut Word).read() }, immediate(55));
    }

    #[test]
    fn reports_oom_when_the_live_set_leaves_no_room() {
        let mut heap = CheneyHeap::with_limits(40, Some(40));
        let mut roots = TestRoots::new([0, 0]);
        let first = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(first, &[immediate(0)]) };
        roots.words[0] = first as Word;
        let second = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned).unwrap() };
        unsafe { write_words(second, &[immediate(0)]) };
        roots.words[1] = second as Word;

        let error = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap_err();
        assert_eq!(error.requested_words, 1);
        assert_eq!(error.live_bytes, 2 * (HEADER_BYTES + WORD_BYTES));
        assert_eq!(error.capacity_bytes, 40);
        assert!(
            roots.words.iter().all(|&root| unsafe { (root as *const Word).read() == immediate(0) })
        );
        roots.words[1] = IMMEDIATE_TAG;
        let fresh = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
        unsafe { write_words(fresh, &[immediate(1)]) };
        assert_eq!(heap.collections(), 2);
        assert_eq!(heap.used_bytes(), 2 * (HEADER_BYTES + WORD_BYTES));
        assert_eq!(unsafe { (roots.words[0] as *const Word).read() }, immediate(0));
    }

    #[test]
    fn geometric_growth_preserves_live_graphs_and_aliases() {
        let mut heap = CheneyHeap::with_limits(128, None);
        let mut roots = TestRoots::new([IMMEDIATE_TAG, IMMEDIATE_TAG]);
        // Build 2,048 live 2-word nodes (48 KiB total cell bytes) starting from 128 B.
        for index in 0..2048 {
            let payload = unsafe { roots.allocate(&mut heap, 2, AllocationKind::Scanned) }.unwrap();
            let previous = roots.words[0];
            unsafe { write_words(payload, &[previous, immediate(index)]) };
            roots.words[0] = payload as Word;
            if index == 100 {
                roots.words[1] = payload as Word;
            }
        }
        assert!(heap.capacity_bytes() >= 48 * 1024);
        assert_eq!(unsafe { (roots.words[1] as *const Word).add(1).read() }, immediate(100));

        let mut node = roots.words[0];
        for expected in (0..2048).rev() {
            let words = node as *const Word;
            assert_eq!(unsafe { words.add(1).read() }, immediate(expected));
            node = unsafe { words.read() };
        }
        assert_eq!(node, IMMEDIATE_TAG);
    }

    #[test]
    fn single_large_allocation_grows_semispace_and_reset_shrinks_oversized_buffers() {
        let mut heap = CheneyHeap::with_limits(DEFAULT_INITIAL_SPACE_BYTES, None);
        let mut roots = TestRoots::new([IMMEDIATE_TAG]);
        let retained = unsafe { roots.allocate(&mut heap, 1, AllocationKind::Scanned) }.unwrap();
        unsafe { write_words(retained, &[immediate(42)]) };
        roots.words[0] = retained as Word;

        // Allocate > 4 MiB in one opaque block, forcing growth past REUSE_SHRINK_THRESHOLD_BYTES.
        let large_words = 600_000;
        let large =
            unsafe { roots.allocate(&mut heap, large_words, AllocationKind::Opaque) }.unwrap();
        unsafe { write_words(large, &[immediate(99)]) };
        assert!(heap.capacity_bytes() > REUSE_SHRINK_THRESHOLD_BYTES);
        assert_eq!(unsafe { (roots.words[0] as *const Word).read() }, immediate(42));

        heap.reset();
        assert_eq!(heap.used_bytes(), 0);
        assert_eq!(heap.collections(), 0);
        assert_eq!(heap.space_bytes, [DEFAULT_INITIAL_SPACE_BYTES, DEFAULT_INITIAL_SPACE_BYTES]);
    }

    unsafe fn bump_inline(
        bump_ptr: &mut *mut u8, limit: *mut u8, words: usize, tag: AllocationKind,
    ) -> Option<*mut u8> {
        let cell_bytes = HEADER_BYTES + words * WORD_BYTES;
        if unsafe { limit.offset_from(*bump_ptr) } < cell_bytes as isize {
            return None;
        }
        let header = (*bump_ptr).cast::<BlockHeader>();
        unsafe { header.write(BlockHeader::new(words, tag)) };
        let payload = unsafe { (*bump_ptr).add(HEADER_BYTES) };
        *bump_ptr = unsafe { (*bump_ptr).add(cell_bytes) };
        Some(payload)
    }

    #[test]
    fn inline_bump_allocations_survive_collection_and_growth() {
        let mut heap = CheneyHeap::with_limits(96, None);
        let (mut bump_ptr, mut limit) = heap.bump_bounds();

        let opaque =
            unsafe { bump_inline(&mut bump_ptr, limit, 2, AllocationKind::Opaque) }.unwrap();
        unsafe { write_words(opaque, &[0xDEAD_BEEF_CAFE_0000, immediate(9)]) };
        let pair =
            unsafe { bump_inline(&mut bump_ptr, limit, 2, AllocationKind::Scanned) }.unwrap();
        unsafe { write_words(pair, &[opaque as Word, immediate(42)]) };
        let garbage =
            unsafe { bump_inline(&mut bump_ptr, limit, 1, AllocationKind::Scanned) }.unwrap();
        unsafe { write_words(garbage, &[immediate(7)]) };

        unsafe { heap.sync_bump_ptr(bump_ptr) };
        let mut frame_roots = [pair as Word, opaque as Word];
        let mut sps_roots = [pair as Word];
        let fresh = unsafe {
            heap.allocate(
                8,
                AllocationKind::Scanned,
                Roots {
                    stack: RootRange {
                        start: sps_roots.as_mut_ptr(),
                        end: sps_roots.as_mut_ptr().add(sps_roots.len()),
                    },
                    frame: RootRange {
                        start: frame_roots.as_mut_ptr(),
                        end: frame_roots.as_mut_ptr().add(frame_roots.len()),
                    },
                    slots: &mut [],
                },
            )
        }
        .unwrap();
        unsafe { write_words(fresh, &[immediate(100); 8]) };
        assert_eq!(heap.collections(), 2);
        assert_eq!(heap.capacity_bytes(), 256);
        let (_, new_limit) = heap.bump_bounds();
        limit = new_limit;
        assert!(!limit.is_null());

        let moved_pair = sps_roots[0] as *const Word;
        assert_ne!(moved_pair as usize, pair as usize);
        assert_eq!(frame_roots[0], moved_pair as Word);
        assert_eq!(unsafe { moved_pair.add(1).read() }, immediate(42));
        let moved_opaque = unsafe { moved_pair.read() } as *const Word;
        assert_eq!(frame_roots[1], moved_opaque as Word);
        assert_eq!(unsafe { moved_opaque.read() }, 0xDEAD_BEEF_CAFE_0000);
        assert_eq!(unsafe { moved_opaque.add(1).read() }, immediate(9));
    }

    #[test]
    fn heap_stats_track_mutator_allocations_without_double_counting_survivors() {
        // Each two-word cell takes 1 header word + 2 payload words = 24 bytes.
        let mut heap = CheneyHeap::with_limits(48, None);
        assert_eq!(
            heap.stats(),
            HeapStats {
                allocated_bytes: 0,
                copied_bytes: 0,
                collections: 0,
                live_bytes: 0,
                peak_semispace_bytes: 48,
            }
        );

        let mut empty = TestRoots::new([]);
        let survivor = unsafe { heap.allocate(2, AllocationKind::Scanned, empty.roots()) }.unwrap();
        unsafe { write_words(survivor, &[immediate(10), immediate(20)]) };
        let dead = unsafe { heap.allocate(2, AllocationKind::Opaque, empty.roots()) }.unwrap();
        unsafe { write_words(dead, &[111, 222]) };
        assert_eq!(heap.stats().allocated_bytes, 48);
        assert_eq!(heap.stats().collections, 0);

        let mut live_root = [survivor as Word];
        let next = unsafe {
            heap.allocate(
                2,
                AllocationKind::Opaque,
                Roots {
                    stack: RootRange {
                        start: live_root.as_mut_ptr(),
                        end: live_root.as_mut_ptr().add(1),
                    },
                    frame: RootRange::EMPTY,
                    slots: &mut [],
                },
            )
        }
        .unwrap();
        unsafe { write_words(next, &[333, 444]) };

        let after_first_gc = heap.stats();
        assert_eq!(after_first_gc.collections, 1);
        assert_eq!(after_first_gc.copied_bytes, 24);
        assert_eq!(after_first_gc.allocated_bytes, 72);
        assert_eq!(after_first_gc.live_bytes, 48);

        let third = unsafe {
            heap.allocate(
                2,
                AllocationKind::Opaque,
                Roots {
                    stack: RootRange {
                        start: live_root.as_mut_ptr(),
                        end: live_root.as_mut_ptr().add(1),
                    },
                    frame: RootRange::EMPTY,
                    slots: &mut [],
                },
            )
        }
        .unwrap();
        unsafe { write_words(third, &[555, 666]) };

        let after_second_gc = heap.stats();
        assert_eq!(after_second_gc.collections, 2);
        assert_eq!(after_second_gc.copied_bytes, 48);
        assert_eq!(after_second_gc.allocated_bytes, 96);

        heap.reset();
        assert_eq!(heap.stats().allocated_bytes, 0);
        assert_eq!(heap.stats().copied_bytes, 0);
        assert_eq!(heap.stats().collections, 0);
    }

    #[test]
    fn generational_minor_collection_promotes_survivors_without_moving_tenured_objects() {
        let mut heap = GenerationalHeap::with_capacities(96, 1024, None);
        let mut roots = TestRoots::new([IMMEDIATE_TAG, IMMEDIATE_TAG]);

        // Allocate a surviving node in the nursery and alias it in two root slots.
        let tenured_leaf =
            unsafe { heap.allocate(2, AllocationKind::Scanned, roots.roots()) }.unwrap();
        unsafe { write_words(tenured_leaf, &[immediate(11), immediate(22)]) };
        roots.words[0] = tenured_leaf as Word;
        roots.words[1] = tenured_leaf as Word;

        // Fill nursery with garbage until minor promotion runs (each 2-word block is 24 bytes).
        for _ in 0..4 {
            let g = unsafe { heap.allocate(2, AllocationKind::Scanned, roots.roots()) }.unwrap();
            unsafe { write_words(g, &[IMMEDIATE_TAG, IMMEDIATE_TAG]) };
        }
        assert_eq!(heap.minor_collections(), 1);
        assert_eq!(heap.major_collections(), 0);
        let promoted_addr = roots.words[0];
        assert_eq!(roots.words[1], promoted_addr);

        // Churn many short-lived nursery objects: tenured object stays at the exact same address.
        for _ in 0..24 {
            let g = unsafe { heap.allocate(2, AllocationKind::Scanned, roots.roots()) }.unwrap();
            unsafe { write_words(g, &[IMMEDIATE_TAG, IMMEDIATE_TAG]) };
        }
        assert!(heap.minor_collections() >= 4);
        assert_eq!(heap.major_collections(), 0);
        assert_eq!(roots.words[0], promoted_addr);
        assert_eq!(roots.words[1], promoted_addr);
        let words = promoted_addr as *const Word;
        assert_eq!(unsafe { words.read() }, immediate(11));
        assert_eq!(unsafe { words.add(1).read() }, immediate(22));
    }

    #[test]
    fn generational_major_collection_and_direct_tenured_alloc_preserve_graph_and_oom() {
        let mut heap = GenerationalHeap::with_capacities(96, 256, None);
        let mut roots = TestRoots::new([IMMEDIATE_TAG, IMMEDIATE_TAG]);

        // Build a 128-node chain spanning minor promotions and major collections.
        for index in 0..128 {
            let node = unsafe { heap.allocate(2, AllocationKind::Scanned, roots.roots()) }.unwrap();
            let prev = roots.words[0];
            unsafe { write_words(node, &[prev, immediate(index)]) };
            roots.words[0] = node as Word;
            if index == 42 {
                roots.words[1] = node as Word;
            }
        }
        assert!(heap.major_collections() >= 1);
        assert_eq!(unsafe { (roots.words[1] as *const Word).add(1).read() }, immediate(42));

        // Direct large opaque allocation (> 64 KiB) goes straight to tenured without corrupting roots.
        let large = unsafe { heap.allocate(9000, AllocationKind::Opaque, roots.roots()) }.unwrap();
        unsafe { write_words(large, &[0xCAFE_BABE_1234_5678]) };
        let mut cur = roots.words[0];
        for expected in (0..128).rev() {
            let words = cur as *const Word;
            assert_eq!(unsafe { words.add(1).read() }, immediate(expected));
            cur = unsafe { words.read() };
        }
        assert_eq!(cur, IMMEDIATE_TAG);

        // Bounded heap rejects OOM while preserving live graph.
        // Each 1-word block is 16 bytes: three live blocks = 48 bytes; a 3-word request = 32 bytes > 16 free.
        let mut bounded = GenerationalHeap::with_capacities(48, 64, Some(64));
        let mut broots = TestRoots::new([IMMEDIATE_TAG; 3]);
        let a = unsafe { bounded.allocate(1, AllocationKind::Scanned, broots.roots()) }.unwrap();
        unsafe { write_words(a, &[immediate(7)]) };
        broots.words[0] = a as Word;
        let b = unsafe { bounded.allocate(1, AllocationKind::Scanned, broots.roots()) }.unwrap();
        unsafe { write_words(b, &[immediate(8)]) };
        broots.words[1] = b as Word;
        let c = unsafe { bounded.allocate(1, AllocationKind::Scanned, broots.roots()) }.unwrap();
        unsafe { write_words(c, &[immediate(9)]) };
        broots.words[2] = c as Word;
        let err =
            unsafe { bounded.allocate(3, AllocationKind::Scanned, broots.roots()) }.unwrap_err();
        assert_eq!(err.requested_words, 3);
        assert_eq!(unsafe { (broots.words[0] as *const Word).read() }, immediate(7));
        assert_eq!(unsafe { (broots.words[1] as *const Word).read() }, immediate(8));
        assert_eq!(unsafe { (broots.words[2] as *const Word).read() }, immediate(9));

        heap.reset();
        assert_eq!(heap.stats().allocated_bytes, 0);
        assert_eq!(heap.stats().copied_bytes, 0);
        assert_eq!(heap.stats().collections, 0);
    }
}
