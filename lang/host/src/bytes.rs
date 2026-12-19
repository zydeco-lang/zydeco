//! Shared byte operations and the length-prefixed payload of `ByteArray` and `String`.
//! Only `String` requires UTF-8. Native and Wasm payloads both use a little-endian u64 length.

use core::{ptr, slice};
use zydeco_machine::{
    memory::{Address, MemoryError, MemoryLayout},
    native::{IMMEDIATE_TAG, WORD_BYTES, Word},
};

pub fn byte_at(bytes: &[u8], index: i64) -> Option<u8> {
    bytes.get(usize::try_from(index).ok()?).copied()
}

/// Copy one window synchronously. Reject an invalid source before touching the destination.
///
/// # Safety
/// For a valid nonempty range the destination must be live, writable for `count` bytes and
/// disjoint from the immutable owner. No managed pointer may escape the call.
pub unsafe fn copy_from_byte_array(
    bytes: &[u8], offset: i64, destination: Address, count: i64,
) -> Result<(), MemoryError> {
    let offset = usize::try_from(offset).map_err(|_| MemoryError::InvalidLayout)?;
    let count = usize::try_from(count).map_err(|_| MemoryError::InvalidLayout)?;
    let source =
        bytes.get(offset..).and_then(|tail| tail.get(..count)).ok_or(MemoryError::InvalidLayout)?;
    if !source.is_empty() {
        unsafe { ptr::copy_nonoverlapping(source.as_ptr(), destination.pointer(), source.len()) };
    }
    Ok(())
}

/// Check the count before borrowing the source of a managed byte array.
///
/// # Safety
/// A nonempty, representable span must be readable, initialized and unchanged throughout `'a`.
pub unsafe fn checked_bytes<'a>(address: Address, count: i64) -> Result<&'a [u8], MemoryError> {
    let layout = MemoryLayout::for_request(count, 1)?;
    // The destination also needs space for its length and word alignment.
    #[cfg(target_pointer_width = "64")]
    if heap_bytes_words(layout.size()) > crate::gc::MAX_BLOCK_WORDS {
        return Err(MemoryError::InvalidLayout);
    }
    #[cfg(target_pointer_width = "32")]
    core::alloc::Layout::from_size_align(WORD_BYTES + layout.size(), WORD_BYTES)
        .map_err(|_| MemoryError::InvalidLayout)?;
    Ok(unsafe { address.bytes(layout.size()) })
}

/// Payload size in 64-bit words, including the length prefix.
pub const fn heap_bytes_words(byte_len: usize) -> usize {
    1 + byte_len.div_ceil(WORD_BYTES)
}

/// Copy a byte slice into a fresh managed payload.
///
/// # Safety
/// `payload` must be word-aligned, disjoint from `bytes`, and writable for
/// `heap_bytes_words(bytes.len())` words.
pub unsafe fn write_heap_bytes(payload: *mut u8, bytes: &[u8]) {
    unsafe {
        payload.cast::<u64>().write((bytes.len() as u64).to_le());
        ptr::copy_nonoverlapping(bytes.as_ptr(), payload.add(WORD_BYTES), bytes.len());
    }
}

/// Borrow the bytes of a managed payload or static string.
///
/// # Safety
/// `raw` must point to an aligned, initialized length-prefixed payload that remains
/// live, immobile and unchanged throughout `'a`.
pub unsafe fn borrow_heap_bytes<'a>(raw: Word) -> &'a [u8] {
    debug_assert_eq!(raw & IMMEDIATE_TAG, 0, "expected a pointer, got an immediate");
    debug_assert_ne!(raw, 0, "null payload pointer");
    let length = u64::from_le(unsafe { (raw as *const u64).read() });
    let length = usize::try_from(length).expect("byte length fits usize");
    unsafe { slice::from_raw_parts((raw as *const u8).add(WORD_BYTES), length) }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn copy_checks_the_whole_range_before_writing() {
        let bytes = &[0, 0xff, 0x80];
        let mut out = [42; 4];
        let target = Address::from_pointer(out.as_mut_ptr()).offset(1);
        for (start, count) in [
            (-1, 1),
            (0, -1),
            (3, 1),
            (4, 0),
            (2, 2),
            (1 << 32, 1),
            (1, 1 << 32),
            (i64::MAX, i64::MAX),
        ] {
            assert_eq!(
                unsafe { copy_from_byte_array(bytes, start, target, count) },
                Err(MemoryError::InvalidLayout)
            );
            assert_eq!(out, [42; 4]);
        }
        unsafe {
            copy_from_byte_array(&[], 0, Address::NULL, 0).unwrap();
            copy_from_byte_array(bytes, 3, Address::NULL, 0).unwrap();
            copy_from_byte_array(bytes, 1, target, 2).unwrap();
        }
        assert_eq!(out, [42, 0xff, 0x80, 42]);
    }

    #[test]
    fn managed_bytes_copy_binary_data_and_check_indices() {
        let mut source = [0, 0xff, 0x80];
        let mut payload = [0_u64; heap_bytes_words(3)];
        let address = Address::from_pointer(source.as_mut_ptr());
        let bytes = unsafe { checked_bytes(address, 3) }.unwrap();
        unsafe { write_heap_bytes(payload.as_mut_ptr().cast(), bytes) };
        source.fill(42);
        let owned = unsafe { borrow_heap_bytes(payload.as_ptr() as Word) };
        assert_eq!(owned, &[0, 0xff, 0x80]);
        assert_eq!(byte_at(owned, 0), Some(0));
        assert_eq!(byte_at(owned, 1), Some(255));
        assert_eq!(byte_at(owned, 2), Some(128));
        for index in [-1, 3, 1 << 32] {
            assert_eq!(byte_at(owned, index), None);
        }
    }

    #[test]
    fn empty_and_invalid_counts_do_not_read_memory() {
        let bytes = unsafe { checked_bytes(Address::NULL, 0) }.unwrap();
        let mut payload = [u64::MAX; heap_bytes_words(0)];
        unsafe { write_heap_bytes(payload.as_mut_ptr().cast(), bytes) };
        let owned = unsafe { borrow_heap_bytes(payload.as_ptr() as Word) };
        assert!(owned.is_empty());
        assert_eq!(byte_at(owned, 0), None);
        for count in [-1, isize::MAX as i64] {
            assert_eq!(
                unsafe { checked_bytes(Address::NULL, count) },
                Err(MemoryError::InvalidLayout)
            );
        }
    }
}
