//! Portable 64-bit native runtime ABI contract shared by `zydeco-cranelift` and `runtime`.

use crate::native::{AllocationKind, WORD_BYTES, Word};
use crate::transfer::{HostTransfer, TransferField};

/// Fixed-offset VM context header shared between `zydeco-cranelift` generated code and
/// `runtime/clif.rs`.
///
/// The Cranelift runtime instance places this header at offset 0 so all hot bump-allocation,
/// SPS-stack, and host-transfer fields live at constant byte displacements from `vmctx`.
#[derive(Clone, Copy, Debug)]
#[repr(C)]
pub struct ClifVmCtxHeader {
    pub alloc_ptr: *mut u8,
    pub alloc_limit: *mut u8,
    pub sps_sp: *mut Word,
    pub sps_base: *mut Word,
    pub sps_limit: *mut Word,
    pub transfer: HostTransfer<Word>,
}

pub const VMCTX_ALLOC_PTR: i32 = 0;
pub const VMCTX_ALLOC_LIMIT: i32 = 8;
pub const VMCTX_SPS_SP: i32 = 16;
pub const VMCTX_SPS_BASE: i32 = 24;
pub const VMCTX_SPS_LIMIT: i32 = 32;

/// Five 64-bit slots precede the record, even if the compiler runs on a narrower host.
pub const fn vmctx_transfer_offset(field: TransferField) -> i32 {
    (5 * WORD_BYTES + field.offset()) as i32
}

pub const BLOCK_HEADER_BYTES: usize = 8;
pub const BLOCK_HEADER_SIZE_SHIFT: u32 = 8;
pub const ALLOC_KIND_SCANNED: usize = AllocationKind::Scanned as usize;
pub const ALLOC_KIND_OPAQUE: usize = AllocationKind::Opaque as usize;

/// Encode a single-word unforwarded GC block header (`(size_words << 8) | kind`).
///
/// Bit 0 stays clear in unforwarded headers and becomes `1` when Cheney collection
/// overwrites the header with a forwarding pointer.
pub const fn encode_block_header(size_words: usize, kind: usize) -> u64 {
    ((size_words as u64) << BLOCK_HEADER_SIZE_SHIFT) | (kind as u64)
}

pub const CLIF_HOST_PREFIX: &str = "zydeco_clif_";
pub const CLIF_ALLOC_SLOW_SYMBOL: &str = "zydeco_clif_alloc_slow";
pub const CLIF_REIFY_CTOR_PAYLOAD_SYMBOL: &str = "zydeco_clif_reify_ctor_payload";
pub const CLIF_GROW_SPS_SYMBOL: &str = "zydeco_clif_grow_sps";
pub const CLIF_FAIL_SYMBOL: &str = "zydeco_clif_fail";
pub const CLIF_ENTRY_BEGIN_SYMBOL: &str = "zydeco_clif_entry_begin";
pub const CLIF_ENTRY_END_SYMBOL: &str = "zydeco_clif_entry_end";

#[cfg(target_pointer_width = "64")]
const _: () = {
    use core::mem::{offset_of, size_of};
    assert!(size_of::<Word>() == WORD_BYTES);
    assert!(offset_of!(ClifVmCtxHeader, alloc_ptr) as i32 == VMCTX_ALLOC_PTR);
    assert!(offset_of!(ClifVmCtxHeader, alloc_limit) as i32 == VMCTX_ALLOC_LIMIT);
    assert!(offset_of!(ClifVmCtxHeader, sps_sp) as i32 == VMCTX_SPS_SP);
    assert!(offset_of!(ClifVmCtxHeader, sps_base) as i32 == VMCTX_SPS_BASE);
    assert!(offset_of!(ClifVmCtxHeader, sps_limit) as i32 == VMCTX_SPS_LIMIT);
    assert!(
        offset_of!(ClifVmCtxHeader, transfer) as i32 == vmctx_transfer_offset(TransferField::Arity)
    );
    assert!(size_of::<ClifVmCtxHeader>() == 72);
};

include!(concat!(env!("OUT_DIR"), "/clif_contract.rs"));
