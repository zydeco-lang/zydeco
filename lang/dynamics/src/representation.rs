//! Primitive scalar storage operations. Layout composition belongs to Zydeco code.

use crate::{host::HostValue, memory::MemoryRuntime, syntax::*};
use zydeco_machine::memory::Address;
use zydeco_syntax::memory::{AccessKind, MemoryAccess, MemoryScalar};

pub(crate) struct ScalarMemory;

impl ScalarMemory {
    /// # Safety
    /// The address must start a readable, initialized extent of the scalar's width.
    pub(crate) unsafe fn read<T>(
        scalar: MemoryScalar, address: Address,
    ) -> Result<SemValue<T>, RuntimeError> {
        if scalar == MemoryScalar::Address {
            return Ok(HostValue::Address(unsafe { address.load_address() }).into());
        }
        let width = usize::from(scalar.bytes());
        let mut bytes = [0; 8];
        bytes[..width].copy_from_slice(unsafe { address.bytes(width) });
        let literal = scalar.literal(u64::from_le_bytes(bytes));
        Ok(SemValue::Literal(literal.ok_or(RuntimeError::IntegerRange)?))
    }

    /// # Safety
    /// The address must start a writable extent of the scalar's width.
    pub(crate) unsafe fn write<T>(scalar: MemoryScalar, address: Address, value: &SemValue<T>) {
        match value {
            | SemValue::Host(HostValue::Address(value)) => unsafe { address.store_address(*value) },
            | SemValue::Literal(literal) => {
                let bits = scalar.bits(literal).expect("checked store of its scalar type");
                unsafe { address.write(&bits.to_le_bytes()[..usize::from(scalar.bytes())]) }
            }
            | _ => unreachable!("only scalars have a stored form"),
        }
    }

    /// Run the host operation that is one access.
    pub(crate) fn invoke<T: Clone>(
        MemoryAccess { scalar, kind }: MemoryAccess, arguments: &[SemValue<T>],
    ) -> Result<HostAction<T>, RuntimeError> {
        // SAFETY: the source raw-memory contract establishes the extent at the address.
        unsafe {
            match (kind, arguments) {
                | (AccessKind::Load, [address, success]) => {
                    let value = Self::read(scalar, MemoryRuntime::address(address))?;
                    Ok(MemoryRuntime::resume(success, [value]))
                }
                | (AccessKind::Store, [address, value, success]) => {
                    Self::write(scalar, MemoryRuntime::address(address), value);
                    Ok(MemoryRuntime::resume(success, []))
                }
                | _ => unreachable!("a checked access has the arguments of its kind"),
            }
        }
    }
}
