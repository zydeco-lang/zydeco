//! Control calls select a closure and supply up to two arguments. Both targets exchange
//! 64-bit words, even when the address of this record is a 32-bit linear-memory pointer.

/// One invocation owns this scratch record until the next control transfer.
/// Unused slots are cleared on every write.
#[repr(C)]
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct HostTransfer<W> {
    arity: W,
    closure: W,
    first: W,
    second: W,
}

impl<W: From<u8>> HostTransfer<W> {
    pub fn none(closure: W) -> Self {
        Self { arity: 0.into(), closure, first: 0.into(), second: 0.into() }
    }

    pub fn one(closure: W, first: W) -> Self {
        Self { arity: 1.into(), closure, first, second: 0.into() }
    }

    pub fn two(closure: W, first: W, second: W) -> Self {
        Self { arity: 2.into(), closure, first, second }
    }
}

/// Byte offsets within the target record, independent of the compiler host.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TransferField {
    Arity,
    Closure,
    First,
    Second,
}

impl TransferField {
    /// In pop order after the closure environment. Emitters push the active prefix in reverse.
    pub const ARGUMENTS: [Self; 2] = [Self::First, Self::Second];

    pub const fn offset(self) -> usize {
        use core::mem::offset_of;
        match self {
            | Self::Arity => offset_of!(HostTransfer<u64>, arity),
            | Self::Closure => offset_of!(HostTransfer<u64>, closure),
            | Self::First => offset_of!(HostTransfer<u64>, first),
            | Self::Second => offset_of!(HostTransfer<u64>, second),
        }
    }
}

// Pin the ABI for every target, including wasm32-wasip1.
const _: () = {
    use core::mem::size_of;
    assert!(size_of::<HostTransfer<u64>>() == 32);
    assert!(TransferField::Arity.offset() == 0);
    assert!(TransferField::Closure.offset() == 8);
    assert!(TransferField::First.offset() == 16);
    assert!(TransferField::Second.offset() == 24);
};

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn records_preserve_argument_order_and_clear_unused_slots() {
        let closure = 0x1_0000_0008_u64;
        let first = 0x2_0000_0001;
        let second = u64::MAX;
        for (record, expected) in [
            (HostTransfer::none(closure), [0, closure, 0, 0]),
            (HostTransfer::one(closure, first), [1, closure, first, 0]),
            (HostTransfer::two(closure, first, second), [2, closure, first, second]),
        ] {
            let HostTransfer { arity, closure, first, second } = record;
            assert_eq!([arity, closure, first, second], expected);
        }
        assert_eq!(TransferField::ARGUMENTS.map(TransferField::offset), [16, 24]);
    }
}
