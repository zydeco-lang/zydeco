//! The instruction sequences over the shared tagged runtime-word representation.
//!
//! The word encoding itself — the immediate boundary, the integer and float
//! classification — lives in [`zydeco_syntax::word`], which every backend and the
//! external boundary pins share. This module adds the WebAssembly function bodies
//! that decode, encode, box, divide, and access linear-memory words.

use wasm_encoder::{Instruction as WasmInstruction, MemArg};
use zydeco_syntax::memory::{AccessWidth, MemoryScalar};
use zydeco_syntax::scalar::{ScalarProgram, ScalarStep, ScalarType};
use zydeco_syntax::{
    ComparisonOp, ComparisonPredicate, FloatArithmetic, FloatType, IntegerArithmetic, IntegerType,
    PrimitiveOp, SpareBox,
};

pub use zydeco_syntax::word::{EncodedScalar, RuntimeWord, ScalarRepresentation, WordError};

use crate::{
    Limits, WORD_BYTES, WORD_MEMORY, WasmEmitError,
    object::{FuncRef, RelocFunction},
};

const RAW_MEMORY: MemArg = MemArg { offset: 0, align: 0, memory_index: 0 };

/// The `i64` local holding the tagged pointer word of a freshly allocated box.
///
/// The emitted sequences extend the allocator's `i32` address into this local and wrap
/// it back for the store, so the local always holds a complete runtime word.
#[derive(Clone, Copy)]
pub struct PointerLocal(pub u32);

impl PointerLocal {
    /// Bind the pointer of a freshly allocated box and expose its store address.
    fn bind_allocation(&self, function: &mut RelocFunction) {
        function.instruction(&WasmInstruction::I64ExtendI32U);
        function.instruction(&WasmInstruction::LocalTee(self.0));
        function.instruction(&WasmInstruction::I32WrapI64);
    }

    /// Push the pointer as a tagged word.
    fn push_word(&self, function: &mut RelocFunction) {
        function.instruction(&WasmInstruction::LocalGet(self.0));
    }
}

/// Shared instruction sequences over a relocatable function under construction.
///
/// Each sequence calls `alloc_function` (`zydeco_wasm_alloc`) and leaves its result on
/// the operand stack unless a local is named.
pub struct WordEmitter<'f> {
    function: &'f mut RelocFunction,
    alloc_function: FuncRef,
}

impl<'f> WordEmitter<'f> {
    pub fn new(function: &'f mut RelocFunction, alloc_function: FuncRef) -> Self {
        Self { function, alloc_function }
    }

    /// Compare two ordinary value locals, leaving an i32 condition without
    /// changing either local or constructing an ordinary result value.
    pub fn comparison(&mut self, operation: ComparisonOp, first: u32, second: u32) {
        for local in [first, second] {
            self.function.instruction(&WasmInstruction::LocalGet(local));
            match operation {
                | ComparisonOp::Integer(ty, _) => {
                    if ty.representation() == ScalarRepresentation::OpaqueBox {
                        self.function.instruction(&WasmInstruction::I32WrapI64);
                        self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
                    } else {
                        self.function.instruction(&WasmInstruction::I64Const(1));
                        self.function.instruction(&if ty.is_signed() {
                            WasmInstruction::I64ShrS
                        } else {
                            WasmInstruction::I64ShrU
                        });
                    }
                }
                | ComparisonOp::Float(FloatType::Float32, _) => {
                    self.function.instruction(&WasmInstruction::I64Const(1));
                    self.function.instruction(&WasmInstruction::I64ShrU);
                    self.function.instruction(&WasmInstruction::I32WrapI64);
                    self.function.instruction(&WasmInstruction::F32ReinterpretI32);
                }
                | ComparisonOp::Float(FloatType::Float64, _) => {
                    self.function.instruction(&WasmInstruction::I32WrapI64);
                    self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
                    self.function.instruction(&WasmInstruction::F64ReinterpretI64);
                }
            }
        }
        let instruction = match operation {
            | ComparisonOp::Integer(ty, predicate) => match (predicate, ty.is_signed()) {
                | (ComparisonPredicate::Eq, _) => WasmInstruction::I64Eq,
                | (ComparisonPredicate::Lt, true) => WasmInstruction::I64LtS,
                | (ComparisonPredicate::Gt, true) => WasmInstruction::I64GtS,
                | (ComparisonPredicate::Lt, false) => WasmInstruction::I64LtU,
                | (ComparisonPredicate::Gt, false) => WasmInstruction::I64GtU,
            },
            | ComparisonOp::Float(FloatType::Float32, predicate) => match predicate {
                | ComparisonPredicate::Eq => WasmInstruction::F32Eq,
                | ComparisonPredicate::Lt => WasmInstruction::F32Lt,
                | ComparisonPredicate::Gt => WasmInstruction::F32Gt,
            },
            | ComparisonOp::Float(FloatType::Float64, predicate) => match predicate {
                | ComparisonPredicate::Eq => WasmInstruction::F64Eq,
                | ComparisonPredicate::Lt => WasmInstruction::F64Lt,
                | ComparisonPredicate::Gt => WasmInstruction::F64Gt,
            },
        };
        self.function.instruction(&instruction);
    }

    /// Emit an inline little-endian linear-memory load (`[address: i64] -> [raw_bits: i64]`).
    pub fn raw_load(&mut self, scalar: MemoryScalar) {
        self.function.instruction(&WasmInstruction::I32WrapI64);
        let instruction = match scalar {
            | MemoryScalar::Integer(IntegerType::Int8) => WasmInstruction::I64Load8S(RAW_MEMORY),
            | MemoryScalar::Integer(IntegerType::UInt8) => WasmInstruction::I64Load8U(RAW_MEMORY),
            | MemoryScalar::Integer(IntegerType::Int16) => WasmInstruction::I64Load16S(RAW_MEMORY),
            | MemoryScalar::Integer(IntegerType::UInt16) => WasmInstruction::I64Load16U(RAW_MEMORY),
            | MemoryScalar::Integer(IntegerType::Int32) => WasmInstruction::I64Load32S(RAW_MEMORY),
            | MemoryScalar::Integer(IntegerType::UInt32)
            | MemoryScalar::Float(FloatType::Float32) => WasmInstruction::I64Load32U(RAW_MEMORY),
            | MemoryScalar::Integer(
                IntegerType::Int64 | IntegerType::UInt64 | IntegerType::Int | IntegerType::UInt,
            )
            | MemoryScalar::Float(FloatType::Float64)
            | MemoryScalar::Address => WasmInstruction::I64Load(RAW_MEMORY),
        };
        self.function.instruction(&instruction);
    }

    /// Emit an inline little-endian linear-memory store (`[address: i64, raw_bits: i64] -> []`).
    pub fn raw_store(&mut self, scalar: MemoryScalar, scratch: u32) {
        self.function.instruction(&WasmInstruction::LocalSet(scratch));
        self.function.instruction(&WasmInstruction::I32WrapI64);
        self.function.instruction(&WasmInstruction::LocalGet(scratch));
        let instruction = match scalar.width() {
            | AccessWidth::Bits8 => WasmInstruction::I64Store8(RAW_MEMORY),
            | AccessWidth::Bits16 => WasmInstruction::I64Store16(RAW_MEMORY),
            | AccessWidth::Bits32 => WasmInstruction::I64Store32(RAW_MEMORY),
            | AccessWidth::Bits64 => WasmInstruction::I64Store(RAW_MEMORY),
        };
        self.function.instruction(&instruction);
    }

    /// Decode an ordinary store operand into raw bits in its occurrence-local home.
    pub fn memory_decode(&mut self, scalar: MemoryScalar, local: u32) {
        match scalar {
            | MemoryScalar::Integer(ty) => self.decode_integer(local, ty),
            | MemoryScalar::Float(ty) => {
                self.function.instruction(&WasmInstruction::LocalGet(local));
                match ty {
                    | FloatType::Float32 => {
                        self.function.instruction(&WasmInstruction::I64Const(1));
                        self.function.instruction(&WasmInstruction::I64ShrU);
                    }
                    | FloatType::Float64 => {
                        self.function.instruction(&WasmInstruction::I32WrapI64);
                        self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
                    }
                }
                self.function.instruction(&WasmInstruction::LocalSet(local));
            }
            | MemoryScalar::Address => {}
        }
    }

    /// Validate a loaded carrier, then leave its ordinary value on the operand stack.
    pub fn memory_encode(&mut self, scalar: MemoryScalar, local: u32, pointer: PointerLocal) {
        if let MemoryScalar::Integer(ty) = scalar {
            if matches!(ty, IntegerType::Int | IntegerType::UInt) {
                self.function.instruction(&WasmInstruction::LocalGet(local));
                self.function.instruction(&WasmInstruction::LocalGet(local));
                self.function.instruction(&WasmInstruction::I64Const(1));
                self.function.instruction(&WasmInstruction::I64Shl);
                self.function.instruction(&WasmInstruction::I64Const(1));
                self.function.instruction(&if ty.is_signed() {
                    WasmInstruction::I64ShrS
                } else {
                    WasmInstruction::I64ShrU
                });
                self.function.instruction(&WasmInstruction::I64Ne);
                self.function.instruction(&WasmInstruction::If(wasm_encoder::BlockType::Empty));
                crate::WasmRuntimeFailure::emit(crate::RuntimeFailure::IntegerRange, self.function);
                self.function.instruction(&WasmInstruction::End);
            }
            if ty.is_signed() && ty.storage_bits() < 64 {
                let shift = (64 - ty.storage_bits()) as i64;
                self.function.instruction(&WasmInstruction::LocalGet(local));
                self.function.instruction(&WasmInstruction::I64Const(shift));
                self.function.instruction(&WasmInstruction::I64Shl);
                self.function.instruction(&WasmInstruction::I64Const(shift));
                self.function.instruction(&WasmInstruction::I64ShrS);
                self.function.instruction(&WasmInstruction::LocalSet(local));
            }
        }
        match scalar.value_type().map(|ty| ty.representation()) {
            | Some(ScalarRepresentation::Immediate) => self.tag_local(local),
            | Some(ScalarRepresentation::OpaqueBox) => self.box_local(local, pointer),
            | None => {
                self.function.instruction(&WasmInstruction::LocalGet(local));
            }
        }
    }

    /// Store `bits` in a fresh one-word box and leave the tagged pointer word on the
    /// operand stack.
    pub fn boxed(&mut self, bits: u64, pointer: PointerLocal) {
        self.function.instruction(&WasmInstruction::I32Const(1));
        self.function.call(self.alloc_function);
        pointer.bind_allocation(self.function);
        self.function.instruction(&WasmInstruction::I64Const(bits as i64));
        self.function.instruction(&WasmInstruction::I64Store(WORD_MEMORY));
        pointer.push_word(self.function);
    }

    /// Compute a signed division or remainder of the decoded locals into `result`,
    /// trapping on a zero divisor. The caller wraps the result to the source width.
    fn signed_division(
        &mut self, ty: IntegerType, first: u32, second: u32, result: u32, remainder: bool,
    ) {
        self.function.instruction(&WasmInstruction::LocalGet(second));
        self.function.instruction(&WasmInstruction::I64Eqz);
        self.function.instruction(&WasmInstruction::If(wasm_encoder::BlockType::Empty));
        if remainder {
            crate::WasmRuntimeFailure::emit(
                crate::RuntimeFailure::IntegerRemainderByZero,
                self.function,
            );
        } else {
            crate::WasmRuntimeFailure::emit(
                crate::RuntimeFailure::IntegerDivisionByZero,
                self.function,
            );
        }
        self.function.instruction(&WasmInstruction::End);
        if ty == IntegerType::Int64 {
            self.function.instruction(&WasmInstruction::LocalGet(first));
            self.function.instruction(&WasmInstruction::I64Const(i64::MIN));
            self.function.instruction(&WasmInstruction::I64Eq);
            self.function.instruction(&WasmInstruction::LocalGet(second));
            self.function.instruction(&WasmInstruction::I64Const(-1));
            self.function.instruction(&WasmInstruction::I64Eq);
            self.function.instruction(&WasmInstruction::I32And);
            self.function.instruction(&WasmInstruction::If(wasm_encoder::BlockType::Result(
                wasm_encoder::ValType::I64,
            )));
            self.function.instruction(&WasmInstruction::I64Const(if remainder {
                0
            } else {
                i64::MIN
            }));
            self.function.instruction(&WasmInstruction::Else);
        }
        self.function.instruction(&WasmInstruction::LocalGet(first));
        self.function.instruction(&WasmInstruction::LocalGet(second));
        self.function.instruction(&if remainder {
            WasmInstruction::I64RemS
        } else {
            WasmInstruction::I64DivS
        });
        if ty == IntegerType::Int64 {
            self.function.instruction(&WasmInstruction::End);
        }
        self.function.instruction(&WasmInstruction::LocalSet(result));
    }

    /// Emit the trailing spare-box argument of a host call that expects one.
    pub fn spare_box(&mut self, spare: Option<SpareBox>) {
        if let Some(spare) = spare {
            match spare {
                | SpareBox::Opaque => {
                    self.function.instruction(&WasmInstruction::I32Const(1));
                    self.function.call(self.alloc_function);
                }
            }
        }
    }

    /// Each definition has a distinct i64 local; raw bits never enter value memory.
    /// Inputs have been placed in the first locals. Leave the ordinary result on the stack.
    pub fn scalar_region(&mut self, program: &ScalarProgram, base: u32, pointer: PointerLocal) {
        for (index, step) in program.region().steps.iter().enumerate() {
            let target = base + (program.region().inputs.len() + index) as u32;
            match *step {
                | ScalarStep::Decode { ty, value } => {
                    let source = base + value.0 as u32;
                    self.function.instruction(&WasmInstruction::LocalGet(source));
                    self.function.instruction(&WasmInstruction::LocalSet(target));
                    match ty {
                        | ScalarType::Integer(ty) => self.decode_integer(target, ty),
                        | ScalarType::Float(ty) => {
                            self.function.instruction(&WasmInstruction::LocalGet(target));
                            match ty {
                                | FloatType::Float32 => {
                                    self.function.instruction(&WasmInstruction::I64Const(1));
                                    self.function.instruction(&WasmInstruction::I64ShrU);
                                }
                                | FloatType::Float64 => {
                                    self.function.instruction(&WasmInstruction::I32WrapI64);
                                    self.function
                                        .instruction(&WasmInstruction::I64Load(WORD_MEMORY));
                                }
                            }
                            self.function.instruction(&WasmInstruction::LocalSet(target));
                        }
                    }
                }
                | ScalarStep::Encode { ty, raw } => {
                    let source = base + raw.0 as u32;
                    match ty.representation() {
                        | ScalarRepresentation::Immediate => self.tag_local(source),
                        | ScalarRepresentation::OpaqueBox => self.box_local(source, pointer),
                    }
                    self.function.instruction(&WasmInstruction::LocalSet(target));
                }
                | ScalarStep::Arithmetic { operation, operands } => {
                    self.raw_arithmetic(
                        operation,
                        base + operands[0].0 as u32,
                        base + operands[1].0 as u32,
                        target,
                    );
                }
            }
        }
        self.function
            .instruction(&WasmInstruction::LocalGet(base + program.region().result.0 as u32));
    }

    /// Inputs are raw locals. No value memory, allocation, or source callback is used.
    pub fn scalar_kernel(&mut self, kernel: &zydeco_syntax::scalar::ScalarKernel, base: u32) {
        use zydeco_syntax::scalar::KernelStep;
        let region = kernel.region();
        for (index, step) in region.steps.iter().enumerate() {
            let target = base + (region.inputs.len() + index) as u32;
            match step {
                | KernelStep::Literal(literal) => {
                    let ty = ScalarType::of_literal(literal).expect("verified scalar");
                    let bits = MemoryScalar::from(ty).bits(literal).expect("typed scalar bits");
                    self.function.instruction(&WasmInstruction::I64Const(bits as i64));
                    self.function.instruction(&WasmInstruction::LocalSet(target));
                }
                | KernelStep::Arithmetic { operation, operands } => self.raw_arithmetic(
                    *operation,
                    base + operands[0].0 as u32,
                    base + operands[1].0 as u32,
                    target,
                ),
            }
        }
        self.function.instruction(&WasmInstruction::LocalGet(base + region.result.0 as u32));
    }

    fn raw_arithmetic(&mut self, operation: PrimitiveOp, first: u32, second: u32, result: u32) {
        match operation {
            | PrimitiveOp::Integer(ty, operation) => {
                match operation {
                    | IntegerArithmetic::Div | IntegerArithmetic::Mod if ty.is_signed() => {
                        self.signed_division(
                            ty,
                            first,
                            second,
                            result,
                            operation == IntegerArithmetic::Mod,
                        );
                    }
                    | operation => {
                        let instruction = match operation {
                            | IntegerArithmetic::Add => WasmInstruction::I64Add,
                            | IntegerArithmetic::Sub => WasmInstruction::I64Sub,
                            | IntegerArithmetic::Mul => WasmInstruction::I64Mul,
                            | IntegerArithmetic::Div | IntegerArithmetic::Mod => {
                                self.function.instruction(&WasmInstruction::LocalGet(second));
                                self.function.instruction(&WasmInstruction::I64Eqz);
                                self.function.instruction(&WasmInstruction::If(
                                    wasm_encoder::BlockType::Empty,
                                ));
                                if operation == IntegerArithmetic::Mod {
                                    crate::WasmRuntimeFailure::emit(
                                        crate::RuntimeFailure::IntegerRemainderByZero,
                                        self.function,
                                    );
                                } else {
                                    crate::WasmRuntimeFailure::emit(
                                        crate::RuntimeFailure::IntegerDivisionByZero,
                                        self.function,
                                    );
                                }
                                self.function.instruction(&WasmInstruction::End);
                                if operation == IntegerArithmetic::Mod {
                                    WasmInstruction::I64RemU
                                } else {
                                    WasmInstruction::I64DivU
                                }
                            }
                        };
                        self.function.instruction(&WasmInstruction::LocalGet(first));
                        self.function.instruction(&WasmInstruction::LocalGet(second));
                        self.function.instruction(&instruction);
                        self.function.instruction(&WasmInstruction::LocalSet(result));
                    }
                }
                let by = i64::from(64 - ty.bits());
                self.function.instruction(&WasmInstruction::LocalGet(result));
                self.function.instruction(&WasmInstruction::I64Const(by));
                self.function.instruction(&WasmInstruction::I64Shl);
                self.function.instruction(&WasmInstruction::I64Const(by));
                self.function.instruction(&if ty.is_signed() {
                    WasmInstruction::I64ShrS
                } else {
                    WasmInstruction::I64ShrU
                });
                self.function.instruction(&WasmInstruction::LocalSet(result));
            }
            | PrimitiveOp::Float(ty, operation) => {
                for local in [first, second] {
                    self.function.instruction(&WasmInstruction::LocalGet(local));
                    match ty {
                        | FloatType::Float32 => {
                            self.function.instruction(&WasmInstruction::I32WrapI64);
                            self.function.instruction(&WasmInstruction::F32ReinterpretI32);
                        }
                        | FloatType::Float64 => {
                            self.function.instruction(&WasmInstruction::F64ReinterpretI64);
                        }
                    }
                }
                self.function.instruction(&match (ty, operation) {
                    | (FloatType::Float32, FloatArithmetic::Add) => WasmInstruction::F32Add,
                    | (FloatType::Float32, FloatArithmetic::Sub) => WasmInstruction::F32Sub,
                    | (FloatType::Float32, FloatArithmetic::Mul) => WasmInstruction::F32Mul,
                    | (FloatType::Float32, FloatArithmetic::Div) => WasmInstruction::F32Div,
                    | (FloatType::Float64, FloatArithmetic::Add) => WasmInstruction::F64Add,
                    | (FloatType::Float64, FloatArithmetic::Sub) => WasmInstruction::F64Sub,
                    | (FloatType::Float64, FloatArithmetic::Mul) => WasmInstruction::F64Mul,
                    | (FloatType::Float64, FloatArithmetic::Div) => WasmInstruction::F64Div,
                });
                match ty {
                    | FloatType::Float32 => {
                        self.function.instruction(&WasmInstruction::I32ReinterpretF32);
                        self.function.instruction(&WasmInstruction::I64ExtendI32U);
                    }
                    | FloatType::Float64 => {
                        self.function.instruction(&WasmInstruction::I64ReinterpretF64);
                    }
                }
                self.function.instruction(&WasmInstruction::LocalSet(result));
            }
        }
    }

    fn decode_integer(&mut self, local: u32, ty: IntegerType) {
        self.function.instruction(&WasmInstruction::LocalGet(local));
        match ty.representation() {
            | ScalarRepresentation::OpaqueBox => {
                self.function.instruction(&WasmInstruction::I32WrapI64);
                self.function.instruction(&WasmInstruction::I64Load(WORD_MEMORY));
            }
            | ScalarRepresentation::Immediate => {
                self.function.instruction(&WasmInstruction::I64Const(1));
                self.function.instruction(&if ty.is_signed() {
                    WasmInstruction::I64ShrS
                } else {
                    WasmInstruction::I64ShrU
                });
            }
        }
        self.function.instruction(&WasmInstruction::LocalSet(local));
    }

    fn tag_local(&mut self, local: u32) {
        self.function.instruction(&WasmInstruction::LocalGet(local));
        self.tag_immediate();
    }

    pub fn tag_immediate(&mut self) {
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64Shl);
        self.function.instruction(&WasmInstruction::I64Const(1));
        self.function.instruction(&WasmInstruction::I64Or);
    }

    fn box_local(&mut self, local: u32, pointer: PointerLocal) {
        self.function.instruction(&WasmInstruction::I32Const(1));
        self.function.call(self.alloc_function);
        pointer.bind_allocation(self.function);
        self.function.instruction(&WasmInstruction::LocalGet(local));
        self.function.instruction(&WasmInstruction::I64Store(WORD_MEMORY));
        pointer.push_word(self.function);
    }
}

/// Field addressing within boxed products.
pub struct ProductFields;

impl ProductFields {
    /// The byte offset of one field.
    pub fn byte_offset(index: usize) -> Result<u32, WasmEmitError> {
        Limits::u32(index, "product field index")?
            .checked_mul(WORD_BYTES)
            .ok_or(WasmEmitError::Limit { what: "product field offset", value: index })
    }

    /// Checked memory access to one field.
    pub fn word_at(index: usize) -> Result<MemArg, WasmEmitError> {
        Ok(MemArg { offset: u64::from(Self::byte_offset(index)?), ..WORD_MEMORY })
    }

    /// Memory access to one compile-time-constant field.
    pub fn word_at_const(index: u32) -> MemArg {
        MemArg { offset: u64::from(index * WORD_BYTES), ..WORD_MEMORY }
    }
}
