use crate::EmitError;
use crate::lower::{CaseEmitter, EvalValue};
use cranelift_codegen::ir::condcodes::{FloatCC, IntCC};
use cranelift_codegen::ir::{BlockArg, InstBuilder, MemFlagsData, Value as ClifValue, types};
use cranelift_frontend::Variable;
use zydeco_abi::RuntimeFailure;
use zydeco_machine::clif::ALLOC_KIND_OPAQUE;
use zydeco_machine::word::ScalarRepresentation;
use zydeco_stackir::low::scalar::MemoryCall;
use zydeco_stackir::low::syntax::{self as sps, CompuId, Value, ValueId, ValuePattern};
use zydeco_syntax::memory::{AccessWidth, MemoryScalar};
use zydeco_syntax::primitive::{
    ComparisonOp, ComparisonPredicate, FloatArithmetic, IntegerArithmetic, PrimitiveOp,
};
use zydeco_syntax::scalar::{KernelStep, ScalarId, ScalarStep, ScalarType};
use zydeco_syntax::{FloatLiteral, FloatType, IntegerLiteral, IntegerType, Literal};

fn literal_const_i64(lit: &Literal) -> Option<i64> {
    let Literal::Integer(int) = *lit else { return None };
    match int {
        | IntegerLiteral::Int8(v) => Some(i64::from(v)),
        | IntegerLiteral::Int16(v) => Some(i64::from(v)),
        | IntegerLiteral::Int32(v) => Some(i64::from(v)),
        | IntegerLiteral::Int64(v) | IntegerLiteral::Int(v) => Some(v),
        | IntegerLiteral::UInt8(v) => Some(i64::from(v)),
        | IntegerLiteral::UInt16(v) => Some(i64::from(v)),
        | IntegerLiteral::UInt32(v) => Some(i64::from(v)),
        | IntegerLiteral::UInt64(v) | IntegerLiteral::UInt(v) => Some(v as i64),
        | IntegerLiteral::Unresolved(_) => None,
    }
}

fn validated_raw_literal(
    em: &mut CaseEmitter<'_, '_>, lit: &Literal,
) -> Result<(ClifValue, Option<i64>), EmitError> {
    if let Literal::Integer(int) = *lit {
        int.encode_runtime()?;
    }
    Ok((raw_literal(em, lit), literal_const_i64(lit)))
}

fn can_emit_raw_direct(em: &CaseEmitter<'_, '_>, id: ValueId, ty: ScalarType) -> bool {
    match &em.arena.inner.values[&id] {
        | Value::Literal(lit) => {
            ScalarType::of_literal(lit) == Some(ty)
                && (ty.representation() == ScalarRepresentation::Immediate
                    || em.plan.raw_scalars_enabled())
        }
        | Value::Var(def) => em.raw_scalars.get(*def) == Some(ty),
        | Value::Primitive(_) => {
            em.plan.raw_scalars_enabled() && em.plan.scalars.call(id).program.region().output == ty
        }
        | _ => false,
    }
}

/// Emit `id` directly in its raw Cranelift representation (`I64`, `F32`, or `F64`)
/// along with its integer constant value if statically known.
pub(crate) fn emit_raw_scalar(
    em: &mut CaseEmitter<'_, '_>, id: ValueId, ty: ScalarType,
) -> Result<(ClifValue, Option<i64>), EmitError> {
    match em.arena.inner.values[&id].clone() {
        | Value::Literal(lit) if ScalarType::of_literal(&lit) == Some(ty) => {
            validated_raw_literal(em, &lit)
        }
        | Value::Var(def) if em.raw_scalars.get(def) == Some(ty) => {
            Ok((em.use_raw_var(def)?, None))
        }
        | Value::Primitive(_)
            if em.plan.raw_scalars_enabled()
                && em.plan.scalars.call(id).program.region().output == ty =>
        {
            emit_scalar_call_inner(em, id, true)
        }
        | _ => {
            let word = em.emit_word(id)?;
            Ok((decode_scalar(em, ty, word), None))
        }
    }
}

pub(crate) fn emit_scalar_call(
    em: &mut CaseEmitter<'_, '_>, id: ValueId,
) -> Result<ClifValue, EmitError> {
    emit_scalar_call_inner(em, id, false).map(|(val, _)| val)
}

fn emit_scalar_call_inner(
    em: &mut CaseEmitter<'_, '_>, id: ValueId, want_raw: bool,
) -> Result<(ClifValue, Option<i64>), EmitError> {
    enum EvalInput {
        Raw(ClifValue, Option<i64>),
        Boxed(Variable, Option<i64>),
    }

    let call = em.plan.scalars.call(id).clone();
    let region = call.program.region();
    let temp_base = em.temp_vars.len();
    let mut rev_inputs = Vec::with_capacity(call.inputs.len());
    for (idx, &input) in call.inputs.iter().enumerate().rev() {
        let ty = region.inputs[idx];
        match em.arena.inner.values[&input].clone() {
            | Value::Literal(lit) if ScalarType::of_literal(&lit) == Some(ty) => {
                if ty.representation() == ScalarRepresentation::Immediate
                    || em.plan.raw_scalars_enabled()
                {
                    let (raw, c) = validated_raw_literal(em, &lit)?;
                    rev_inputs.push(EvalInput::Raw(raw, c));
                } else {
                    let word = em.emit_word(input)?;
                    rev_inputs.push(EvalInput::Boxed(em.push_temp(word), literal_const_i64(&lit)));
                }
            }
            | Value::Var(def) if em.raw_scalars.get(def) == Some(ty) => {
                rev_inputs.push(EvalInput::Raw(em.use_raw_var(def)?, None));
            }
            | _ => {
                let word = em.emit_word(input)?;
                rev_inputs.push(EvalInput::Boxed(em.push_temp(word), None));
            }
        }
    }

    let inputs_len = call.inputs.len();
    let mut vals = Vec::with_capacity(inputs_len + region.steps.len());
    let mut already_raw = Vec::with_capacity(inputs_len + region.steps.len());
    let mut consts = Vec::with_capacity(inputs_len + region.steps.len());
    for item in rev_inputs.into_iter().rev() {
        match item {
            | EvalInput::Raw(v, c) => {
                vals.push(v);
                already_raw.push(true);
                consts.push(c);
            }
            | EvalInput::Boxed(var, c) => {
                vals.push(em.builder.use_var(var));
                already_raw.push(false);
                consts.push(c);
            }
        }
    }
    em.temp_vars.truncate(temp_base);

    for (step_idx, step) in region.steps.iter().enumerate() {
        let step_id = ScalarId(inputs_len + step_idx);
        let (out, is_raw, c) = match *step {
            | ScalarStep::Decode { ty, value } => {
                if already_raw[value.0] {
                    (vals[value.0], true, consts[value.0])
                } else {
                    (decode_scalar(em, ty, vals[value.0]), true, consts[value.0])
                }
            }
            | ScalarStep::Encode { ty, raw } => {
                if want_raw && step_id == region.result {
                    (vals[raw.0], true, consts[raw.0])
                } else {
                    (encode_scalar(em, ty, vals[raw.0]), false, None)
                }
            }
            | ScalarStep::Arithmetic { operation, operands } => {
                let res = emit_primitive_op(
                    em,
                    operation,
                    vals[operands[0].0],
                    vals[operands[1].0],
                    consts[operands[1].0],
                );
                (res, true, None)
            }
        };
        vals.push(out);
        already_raw.push(is_raw);
        consts.push(c);
    }
    Ok((vals[region.result.0], consts[region.result.0]))
}

pub(crate) fn emit_compare_branch(
    em: &mut CaseEmitter<'_, '_>, cmp: sps::CompareBranch,
) -> Result<(), EmitError> {
    let cmp_ty = match cmp.operation {
        | ComparisonOp::Integer(ty, _) => ScalarType::Integer(ty),
        | ComparisonOp::Float(ty, _) => ScalarType::Float(ty),
    };
    let temp_base = em.temp_vars.len();
    let rhs_raw = if can_emit_raw_direct(em, cmp.operands[1], cmp_ty) {
        Some(emit_raw_scalar(em, cmp.operands[1], cmp_ty)?.0)
    } else {
        None
    };
    let rhs_var = if rhs_raw.is_none() {
        let rhs_w = em.emit_word(cmp.operands[1])?;
        Some(em.push_temp(rhs_w))
    } else {
        None
    };
    let lhs = if can_emit_raw_direct(em, cmp.operands[0], cmp_ty) {
        emit_raw_scalar(em, cmp.operands[0], cmp_ty)?.0
    } else {
        let lhs_w = em.emit_word(cmp.operands[0])?;
        decode_scalar(em, cmp_ty, lhs_w)
    };
    let rhs = match (rhs_raw, rhs_var) {
        | (Some(raw), _) => raw,
        | (None, Some(var)) => {
            let reloaded = em.builder.use_var(var);
            decode_scalar(em, cmp_ty, reloaded)
        }
        | (None, None) => unreachable!(),
    };
    em.temp_vars.truncate(temp_base);

    let cond = match cmp.operation {
        | ComparisonOp::Integer(ty, pred) => {
            let cc = match (ty.is_signed(), pred) {
                | (_, ComparisonPredicate::Eq) => IntCC::Equal,
                | (true, ComparisonPredicate::Lt) => IntCC::SignedLessThan,
                | (false, ComparisonPredicate::Lt) => IntCC::UnsignedLessThan,
                | (true, ComparisonPredicate::Gt) => IntCC::SignedGreaterThan,
                | (false, ComparisonPredicate::Gt) => IntCC::UnsignedGreaterThan,
            };
            em.builder.ins().icmp(cc, lhs, rhs)
        }
        | ComparisonOp::Float(_, pred) => {
            let cc = match pred {
                | ComparisonPredicate::Eq => FloatCC::Equal,
                | ComparisonPredicate::Lt => FloatCC::LessThan,
                | ComparisonPredicate::Gt => FloatCC::GreaterThan,
            };
            em.builder.ins().fcmp(cc, lhs, rhs)
        }
    };

    let true_block = em.builder.create_block();
    let false_block = em.builder.create_block();
    em.builder.ins().brif(cond, true_block, &[], false_block, &[]);

    let saved_defined = em.save_defined_defs();
    em.builder.switch_to_block(true_block);
    em.emit_compu(cmp.when_true)?;

    em.restore_defined_defs(saved_defined);
    em.builder.switch_to_block(false_block);
    em.emit_compu(cmp.when_false)
}

pub(crate) fn emit_memory_step(
    em: &mut CaseEmitter<'_, '_>, step: sps::MemoryStep,
) -> Result<CompuId, EmitError> {
    match step {
        | sps::MemoryStep::Load { scalar, address, result, next } => {
            let addr = em.emit_word(address)?;
            let raw = raw_load(em, scalar, addr);
            validate_memory_carrier(em, scalar, raw);
            if let ValuePattern::Var(def) = em.arena.inner.vpats[&result]
                && let Some(ty) = em.raw_scalars.get(def)
            {
                em.bind_raw_var(def, ty, raw);
            } else {
                let encoded = encode_memory_value(em, scalar, raw);
                em.bind_pattern(result, EvalValue::Word(encoded))?;
            }
            Ok(next)
        }
        | sps::MemoryStep::Store { scalar, address, value, next } => {
            if let Some(ty) = scalar.value_type()
                && can_emit_raw_direct(em, value, ty)
            {
                let (raw, _) = emit_raw_scalar(em, value, ty)?;
                let addr = em.emit_word(address)?;
                raw_store(em, scalar, addr, raw);
                return Ok(next);
            }
            let temp_base = em.temp_vars.len();
            let val_w = em.emit_word(value)?;
            let val_var = em.push_temp(val_w);
            let addr = em.emit_word(address)?;
            let reloaded_val = em.builder.use_var(val_var);
            em.temp_vars.truncate(temp_base);
            let raw = decode_memory_value(em, scalar, reloaded_val);
            raw_store(em, scalar, addr, raw);
            Ok(next)
        }
    }
}

pub(crate) fn emit_memory_call(
    em: &mut CaseEmitter<'_, '_>, call: &MemoryCall,
) -> Result<(), EmitError> {
    enum KernelInput {
        Raw(ClifValue),
        Boxed(Variable),
    }

    for binding in &call.address_bindings {
        let value = em.emit_value(binding.value)?;
        em.bind_pattern(binding.binder, value)?;
    }

    let scalar = call.kernel.scalar();
    let region = call.kernel.region();
    let load_count = call.load_addresses.len();

    let temp_base = em.temp_vars.len();
    let mut rev_inputs = Vec::with_capacity(call.inputs.len());
    for (idx, &input) in call.inputs.iter().enumerate().rev() {
        let input_ty = region.inputs[load_count + idx];
        if let Value::Var(def) = em.arena.inner.values[&input]
            && em.raw_scalars.get(def) == Some(input_ty)
        {
            rev_inputs.push(KernelInput::Raw(em.use_raw_var(def)?));
        } else {
            let w = em.emit_word(input)?;
            rev_inputs.push(KernelInput::Boxed(em.push_temp(w)));
        }
    }
    let store_w = em.emit_word(call.store_address)?;
    let store_var = em.push_temp(store_w);
    let mut load_vars = Vec::with_capacity(load_count);
    for &load_address in &call.load_addresses {
        let load_w = em.emit_word(load_address)?;
        load_vars.push(em.push_temp(load_w));
    }

    let load_addrs: Vec<ClifValue> = load_vars.into_iter().map(|v| em.builder.use_var(v)).collect();
    let store_addr = em.builder.use_var(store_var);
    let mut vals = Vec::with_capacity(load_count + call.inputs.len() + region.steps.len());
    let mut consts = Vec::with_capacity(load_count + call.inputs.len() + region.steps.len());
    for load_addr in load_addrs {
        vals.push(raw_load(em, scalar, load_addr));
        consts.push(None);
    }
    for (idx, input) in rev_inputs.into_iter().rev().enumerate() {
        let raw = match input {
            | KernelInput::Raw(v) => v,
            | KernelInput::Boxed(var) => {
                let word = em.builder.use_var(var);
                decode_scalar(em, region.inputs[load_count + idx], word)
            }
        };
        vals.push(raw);
        consts.push(None);
    }
    em.temp_vars.truncate(temp_base);

    for step in &region.steps {
        let (out, c) = match step {
            | KernelStep::Literal(lit) => (raw_literal(em, lit), literal_const_i64(lit)),
            | KernelStep::Arithmetic { operation, operands } => (
                emit_primitive_op(
                    em,
                    *operation,
                    vals[operands[0].0],
                    vals[operands[1].0],
                    consts[operands[1].0],
                ),
                None,
            ),
        };
        vals.push(out);
        consts.push(c);
    }
    raw_store(em, scalar, store_addr, vals[region.result.0]);
    Ok(())
}

fn raw_literal(em: &mut CaseEmitter<'_, '_>, lit: &Literal) -> ClifValue {
    match *lit {
        | Literal::Integer(int) => {
            let bits = match int {
                | IntegerLiteral::Int8(v) => i64::from(v),
                | IntegerLiteral::Int16(v) => i64::from(v),
                | IntegerLiteral::Int32(v) => i64::from(v),
                | IntegerLiteral::Int64(v) | IntegerLiteral::Int(v) => v,
                | IntegerLiteral::UInt8(v) => i64::from(v),
                | IntegerLiteral::UInt16(v) => i64::from(v),
                | IntegerLiteral::UInt32(v) => i64::from(v),
                | IntegerLiteral::UInt64(v) | IntegerLiteral::UInt(v) => v as i64,
                | IntegerLiteral::Unresolved(_) => {
                    unreachable!("unresolved integer literal reached codegen")
                }
            };
            em.builder.ins().iconst(types::I64, bits)
        }
        | Literal::Float(FloatLiteral::Float32(bits)) => {
            em.builder.ins().f32const(f32::from_bits(bits))
        }
        | Literal::Float(FloatLiteral::Float64(bits)) => {
            em.builder.ins().f64const(f64::from_bits(bits))
        }
        | Literal::Char(ch) => em.builder.ins().iconst(types::I64, i64::from(ch as u32)),
        | Literal::String(_) => unreachable!("kernel literal is never a string"),
    }
}

pub(crate) fn decode_scalar(
    em: &mut CaseEmitter<'_, '_>, ty: ScalarType, word: ClifValue,
) -> ClifValue {
    match ty {
        | ScalarType::Integer(int_ty) => decode_integer(em, int_ty, word),
        | ScalarType::Float(FloatType::Float32) => {
            let shifted = em.builder.ins().ushr_imm_u(word, 1);
            let bits32 = em.builder.ins().ireduce(types::I32, shifted);
            em.builder.ins().bitcast(types::F32, MemFlagsData::new(), bits32)
        }
        | ScalarType::Float(FloatType::Float64) => {
            em.builder.ins().load(types::F64, MemFlagsData::trusted(), word, 0)
        }
    }
}

pub(crate) fn decode_integer(
    em: &mut CaseEmitter<'_, '_>, ty: IntegerType, word: ClifValue,
) -> ClifValue {
    match ty.representation() {
        | ScalarRepresentation::Immediate => {
            let shifted = if ty.is_signed() {
                em.builder.ins().sshr_imm_u(word, 1)
            } else {
                em.builder.ins().ushr_imm_u(word, 1)
            };
            if matches!(ty, IntegerType::Int | IntegerType::UInt) {
                shifted
            } else {
                narrow_integer(em, ty, shifted)
            }
        }
        | ScalarRepresentation::OpaqueBox => {
            em.builder.ins().load(types::I64, MemFlagsData::trusted(), word, 0)
        }
    }
}

pub(crate) fn encode_scalar(
    em: &mut CaseEmitter<'_, '_>, ty: ScalarType, raw: ClifValue,
) -> ClifValue {
    match ty {
        | ScalarType::Integer(int_ty) => encode_integer(em, int_ty, raw),
        | ScalarType::Float(FloatType::Float32) => {
            let bits32 = em.builder.ins().bitcast(types::I32, MemFlagsData::new(), raw);
            let bits64 = em.builder.ins().uextend(types::I64, bits32);
            let shifted = em.builder.ins().ishl_imm_u(bits64, 1);
            em.builder.ins().bor_imm_u(shifted, 1)
        }
        | ScalarType::Float(FloatType::Float64) => {
            let ptr = em.emit_alloc(ALLOC_KIND_OPAQUE, 1);
            em.builder.ins().store(MemFlagsData::trusted(), raw, ptr, 0);
            ptr
        }
    }
}

pub(crate) fn encode_integer(
    em: &mut CaseEmitter<'_, '_>, ty: IntegerType, raw: ClifValue,
) -> ClifValue {
    match ty.representation() {
        | ScalarRepresentation::Immediate => {
            let shifted = em.builder.ins().ishl_imm_u(raw, 1);
            em.builder.ins().bor_imm_u(shifted, 1)
        }
        | ScalarRepresentation::OpaqueBox => {
            let ptr = em.emit_alloc(ALLOC_KIND_OPAQUE, 1);
            em.builder.ins().store(MemFlagsData::trusted(), raw, ptr, 0);
            ptr
        }
    }
}

fn narrow_integer(em: &mut CaseEmitter<'_, '_>, ty: IntegerType, val: ClifValue) -> ClifValue {
    match ty {
        | IntegerType::Int8 => {
            let r = em.builder.ins().ireduce(types::I8, val);
            em.builder.ins().sextend(types::I64, r)
        }
        | IntegerType::Int16 => {
            let r = em.builder.ins().ireduce(types::I16, val);
            em.builder.ins().sextend(types::I64, r)
        }
        | IntegerType::Int32 => {
            let r = em.builder.ins().ireduce(types::I32, val);
            em.builder.ins().sextend(types::I64, r)
        }
        | IntegerType::Int => {
            let s = em.builder.ins().ishl_imm_u(val, 1);
            em.builder.ins().sshr_imm_u(s, 1)
        }
        | IntegerType::Int64 | IntegerType::UInt64 => val,
        | IntegerType::UInt8 => {
            let r = em.builder.ins().ireduce(types::I8, val);
            em.builder.ins().uextend(types::I64, r)
        }
        | IntegerType::UInt16 => {
            let r = em.builder.ins().ireduce(types::I16, val);
            em.builder.ins().uextend(types::I64, r)
        }
        | IntegerType::UInt32 => {
            let r = em.builder.ins().ireduce(types::I32, val);
            em.builder.ins().uextend(types::I64, r)
        }
        | IntegerType::UInt => {
            let s = em.builder.ins().ishl_imm_u(val, 1);
            em.builder.ins().ushr_imm_u(s, 1)
        }
    }
}

fn emit_primitive_op(
    em: &mut CaseEmitter<'_, '_>, op: PrimitiveOp, lhs: ClifValue, rhs: ClifValue,
    rhs_const: Option<i64>,
) -> ClifValue {
    match op {
        | PrimitiveOp::Float(_, arith) => match arith {
            | FloatArithmetic::Add => em.builder.ins().fadd(lhs, rhs),
            | FloatArithmetic::Sub => em.builder.ins().fsub(lhs, rhs),
            | FloatArithmetic::Mul => em.builder.ins().fmul(lhs, rhs),
            | FloatArithmetic::Div => em.builder.ins().fdiv(lhs, rhs),
        },
        | PrimitiveOp::Integer(ty, arith) => match arith {
            | IntegerArithmetic::Add => {
                let raw = em.builder.ins().iadd(lhs, rhs);
                narrow_integer(em, ty, raw)
            }
            | IntegerArithmetic::Sub => {
                let raw = em.builder.ins().isub(lhs, rhs);
                narrow_integer(em, ty, raw)
            }
            | IntegerArithmetic::Mul => {
                let raw = em.builder.ins().imul(lhs, rhs);
                narrow_integer(em, ty, raw)
            }
            | IntegerArithmetic::Div => emit_div_rem(em, ty, lhs, rhs, rhs_const, false),
            | IntegerArithmetic::Mod => emit_div_rem(em, ty, lhs, rhs, rhs_const, true),
        },
    }
}

/// Hacker's Delight (2nd ed.) Figure 10-1: compute `(magic, shift, add_dividend)` for signed
/// 64-bit integer division by a positive constant `d >= 3` truncating toward zero.
fn signed_magic_64(d: i64) -> (i64, u32, bool) {
    debug_assert!(d >= 3);
    let two_63: u128 = 1_u128 << 63;
    let ad = d as u128;
    let anc = two_63 - 1 - (two_63 % ad);
    let mut p: u32 = 63;
    let mut q1 = two_63 / anc;
    let mut r1 = two_63 - q1 * anc;
    let mut q2 = two_63 / ad;
    let mut r2 = two_63 - q2 * ad;
    loop {
        p += 1;
        q1 <<= 1;
        r1 <<= 1;
        if r1 >= anc {
            q1 += 1;
            r1 -= anc;
        }
        q2 <<= 1;
        r2 <<= 1;
        if r2 >= ad {
            q2 += 1;
            r2 -= ad;
        }
        let delta = ad - r2;
        if !(q1 < delta || (q1 == delta && r1 == 0)) {
            break;
        }
    }
    let m = q2 + 1;
    let shift = p - 64;
    let add_dividend = m >= two_63;
    ((m as u64) as i64, shift, add_dividend)
}

fn emit_const_div_rem(
    em: &mut CaseEmitter<'_, '_>, ty: IntegerType, lhs: ClifValue, rhs: ClifValue, c: i64,
    is_rem: bool,
) -> ClifValue {
    if c == 1 {
        return if is_rem { em.builder.ins().iconst(types::I64, 0) } else { lhs };
    }
    if ty.is_signed() && c == -1 {
        return if is_rem {
            em.builder.ins().iconst(types::I64, 0)
        } else {
            let raw = em.builder.ins().ineg(lhs);
            narrow_integer(em, ty, raw)
        };
    }
    if !ty.is_signed() {
        let d = c as u64;
        return if d.is_power_of_two() {
            if is_rem {
                em.builder.ins().band_imm_s(lhs, (d - 1) as i64)
            } else {
                em.builder.ins().ushr_imm_u(lhs, i64::from(d.trailing_zeros()))
            }
        } else if is_rem {
            em.builder.ins().urem(lhs, rhs)
        } else {
            em.builder.ins().udiv(lhs, rhs)
        };
    }
    if c >= 2 {
        let d = c as u64;
        if d.is_power_of_two() {
            let k = i64::from(d.trailing_zeros());
            let biased = if k == 1 {
                let sign = em.builder.ins().ushr_imm_u(lhs, 63);
                em.builder.ins().iadd(lhs, sign)
            } else {
                let sign_mask = em.builder.ins().sshr_imm_u(lhs, 63);
                let bias = em.builder.ins().ushr_imm_u(sign_mask, 64 - k);
                em.builder.ins().iadd(lhs, bias)
            };
            return if is_rem {
                let masked = em.builder.ins().band_imm_s(biased, -c);
                em.builder.ins().isub(lhs, masked)
            } else {
                em.builder.ins().sshr_imm_u(biased, k)
            };
        }
        let (magic, shift, add_dividend) = signed_magic_64(c);
        let magic_val = em.builder.ins().iconst(types::I64, magic);
        let mut q = em.builder.ins().smulhi(lhs, magic_val);
        if add_dividend {
            q = em.builder.ins().iadd(q, lhs);
        }
        if shift > 0 {
            q = em.builder.ins().sshr_imm_u(q, i64::from(shift));
        }
        let sign = em.builder.ins().ushr_imm_u(lhs, 63);
        let quot = em.builder.ins().iadd(q, sign);
        return if is_rem {
            let prod = em.builder.ins().imul(quot, rhs);
            em.builder.ins().isub(lhs, prod)
        } else {
            quot
        };
    }
    // Negative constant divisor other than -1: nonzero and non-overflowing.
    if is_rem {
        em.builder.ins().srem(lhs, rhs)
    } else {
        let raw = em.builder.ins().sdiv(lhs, rhs);
        narrow_integer(em, ty, raw)
    }
}

fn emit_div_rem(
    em: &mut CaseEmitter<'_, '_>, ty: IntegerType, lhs: ClifValue, rhs: ClifValue,
    rhs_const: Option<i64>, is_rem: bool,
) -> ClifValue {
    if let Some(c) = rhs_const
        && c != 0
    {
        return emit_const_div_rem(em, ty, lhs, rhs, c, is_rem);
    }
    let is_zero = em.builder.ins().icmp_imm_s(IntCC::Equal, rhs, 0);
    let ok_block = em.builder.create_block();
    let fail_block = em.builder.create_block();
    em.builder.set_cold_block(fail_block);
    em.builder.ins().brif(is_zero, fail_block, &[], ok_block, &[]);

    em.builder.switch_to_block(fail_block);
    em.emit_fail(if is_rem {
        RuntimeFailure::IntegerRemainderByZero
    } else {
        RuntimeFailure::IntegerDivisionByZero
    });

    em.builder.switch_to_block(ok_block);
    let raw = if ty == IntegerType::Int64 {
        let is_neg_one = em.builder.ins().icmp_imm_s(IntCC::Equal, rhs, -1);
        let neg_one_block = em.builder.create_block();
        let norm_block = em.builder.create_block();
        let merge_block = em.builder.create_block();
        em.builder.append_block_param(merge_block, types::I64);
        em.builder.set_cold_block(neg_one_block);
        em.builder.ins().brif(is_neg_one, neg_one_block, &[], norm_block, &[]);

        em.builder.switch_to_block(neg_one_block);
        let edge_res = if is_rem {
            em.builder.ins().iconst(types::I64, 0)
        } else {
            em.builder.ins().ineg(lhs)
        };
        em.builder.ins().jump(merge_block, &[BlockArg::Value(edge_res)]);

        em.builder.switch_to_block(norm_block);
        let norm_res =
            if is_rem { em.builder.ins().srem(lhs, rhs) } else { em.builder.ins().sdiv(lhs, rhs) };
        em.builder.ins().jump(merge_block, &[BlockArg::Value(norm_res)]);

        em.builder.switch_to_block(merge_block);
        em.builder.block_params(merge_block)[0]
    } else if ty.is_signed() {
        if is_rem { em.builder.ins().srem(lhs, rhs) } else { em.builder.ins().sdiv(lhs, rhs) }
    } else if is_rem {
        em.builder.ins().urem(lhs, rhs)
    } else {
        em.builder.ins().udiv(lhs, rhs)
    };
    if is_rem || !ty.is_signed() { raw } else { narrow_integer(em, ty, raw) }
}

fn raw_load(em: &mut CaseEmitter<'_, '_>, scalar: MemoryScalar, addr: ClifValue) -> ClifValue {
    let flags = MemFlagsData::new();
    match scalar {
        | MemoryScalar::Address => em.builder.ins().load(types::I64, flags, addr, 0),
        | MemoryScalar::Float(FloatType::Float32) => {
            em.builder.ins().load(types::F32, flags, addr, 0)
        }
        | MemoryScalar::Float(FloatType::Float64) => {
            em.builder.ins().load(types::F64, flags, addr, 0)
        }
        | MemoryScalar::Integer(ty) => match (scalar.width(), ty.is_signed()) {
            | (AccessWidth::Bits8, true) => em.builder.ins().sload8(types::I64, flags, addr, 0),
            | (AccessWidth::Bits8, false) => em.builder.ins().uload8(types::I64, flags, addr, 0),
            | (AccessWidth::Bits16, true) => em.builder.ins().sload16(types::I64, flags, addr, 0),
            | (AccessWidth::Bits16, false) => em.builder.ins().uload16(types::I64, flags, addr, 0),
            | (AccessWidth::Bits32, true) => em.builder.ins().sload32(flags, addr, 0),
            | (AccessWidth::Bits32, false) => em.builder.ins().uload32(flags, addr, 0),
            | (AccessWidth::Bits64, _) => em.builder.ins().load(types::I64, flags, addr, 0),
        },
    }
}

fn raw_store(em: &mut CaseEmitter<'_, '_>, scalar: MemoryScalar, addr: ClifValue, raw: ClifValue) {
    let flags = MemFlagsData::new();
    match scalar.width() {
        | AccessWidth::Bits8 => {
            em.builder.ins().istore8(flags, raw, addr, 0);
        }
        | AccessWidth::Bits16 => {
            em.builder.ins().istore16(flags, raw, addr, 0);
        }
        | AccessWidth::Bits32 => match scalar {
            | MemoryScalar::Float(FloatType::Float32) => {
                em.builder.ins().store(flags, raw, addr, 0);
            }
            | _ => {
                em.builder.ins().istore32(flags, raw, addr, 0);
            }
        },
        | AccessWidth::Bits64 => {
            em.builder.ins().store(flags, raw, addr, 0);
        }
    }
}

fn validate_memory_carrier(em: &mut CaseEmitter<'_, '_>, scalar: MemoryScalar, raw: ClifValue) {
    let MemoryScalar::Integer(ty @ (IntegerType::Int | IntegerType::UInt)) = scalar else {
        return;
    };
    let shifted = em.builder.ins().ishl_imm_u(raw, 1);
    let roundtrip = if ty.is_signed() {
        em.builder.ins().sshr_imm_u(shifted, 1)
    } else {
        em.builder.ins().ushr_imm_u(shifted, 1)
    };
    let in_range = em.builder.ins().icmp(IntCC::Equal, raw, roundtrip);
    let ok_block = em.builder.create_block();
    let fail_block = em.builder.create_block();
    em.builder.set_cold_block(fail_block);
    em.builder.ins().brif(in_range, ok_block, &[], fail_block, &[]);

    em.builder.switch_to_block(fail_block);
    em.emit_fail(RuntimeFailure::IntegerRange);

    em.builder.switch_to_block(ok_block);
}

fn encode_memory_value(
    em: &mut CaseEmitter<'_, '_>, scalar: MemoryScalar, raw: ClifValue,
) -> ClifValue {
    match scalar.value_type() {
        | Some(ty) => encode_scalar(em, ty, raw),
        | None => raw,
    }
}

fn decode_memory_value(
    em: &mut CaseEmitter<'_, '_>, scalar: MemoryScalar, word: ClifValue,
) -> ClifValue {
    match scalar.value_type() {
        | Some(ty) => decode_scalar(em, ty, word),
        | None => word,
    }
}

#[cfg(test)]
mod tests {
    use super::signed_magic_64;

    fn eval_magic(n: i64, d: i64) -> (i64, i64) {
        let (magic, shift, add_dividend) = signed_magic_64(d);
        let mut q = ((i128::from(n) * i128::from(magic)) >> 64) as i64;
        if add_dividend {
            q = q.wrapping_add(n);
        }
        if shift > 0 {
            q >>= shift;
        }
        let quot = q.wrapping_add(((n as u64) >> 63) as i64);
        let rem = n.wrapping_sub(quot.wrapping_mul(d));
        (quot, rem)
    }

    #[test]
    fn signed_magic_64_matches_exact_division_and_remainder_across_boundaries() {
        let divisors = [
            3_i64,
            5,
            6,
            7,
            9,
            10,
            11,
            13,
            15,
            17,
            63,
            100,
            255,
            997,
            1000,
            16_383,
            16_385,
            65_537,
            262_143,
            1_000_000_007,
            (1_i64 << 62) - 1,
            (1_i64 << 62) + 1,
            i64::MAX - 1,
            i64::MAX,
        ];
        let mut dividends = vec![
            i64::MIN,
            i64::MIN + 1,
            i64::MIN + 2,
            i64::MIN / 2,
            -1_000_000_008,
            -1_000_000_007,
            -1_000_000_006,
            -262_145,
            -262_144,
            -262_143,
            -998,
            -997,
            -996,
            996,
            997,
            998,
            262_143,
            262_144,
            262_145,
            1_000_000_006,
            1_000_000_007,
            1_000_000_008,
            i64::MAX / 2,
            i64::MAX - 2,
            i64::MAX - 1,
            i64::MAX,
        ];
        dividends.extend(-64_i64..=64_i64);
        let mut state: u64 = 0x9e37_79b9_7f4a_7c15;
        for _ in 0..256 {
            state = state.wrapping_mul(6364136223846793005).wrapping_add(1442695040888963407);
            dividends.push(state as i64);
        }

        for &d in &divisors {
            for &n in &dividends {
                assert_eq!(
                    eval_magic(n, d),
                    (n.wrapping_div(d), n.wrapping_rem(d)),
                    "n={n}, d={d}"
                );
            }
            for delta in -2_i64..=2_i64 {
                for base in [d, -d, d.saturating_mul(2), (-d).saturating_mul(2)] {
                    let n = base.saturating_add(delta);
                    assert_eq!(
                        eval_magic(n, d),
                        (n.wrapping_div(d), n.wrapping_rem(d)),
                        "n={n}, d={d}"
                    );
                }
            }
        }
    }
}
