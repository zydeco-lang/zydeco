//! Close a local, single-use scalar chain at a store without publishing raw source values.

use super::*;
use zydeco_syntax::scalar::{KernelRegion, KernelStep, ScalarKernel};

const MAX_KERNEL_LOADS: usize = 8;

/// A total address calculation moved before the raw loads. Its binding remains
/// available to the kernel and successor with the original address protocol.
#[derive(Clone, Debug)]
pub struct AddressBinding {
    pub binder: VPatId,
    pub value: ValueId,
}

#[derive(Clone, Debug)]
pub struct MemoryCall {
    pub address_bindings: Vec<AddressBinding>,
    pub load_addresses: Vec<ValueId>,
    pub store_address: ValueId,
    pub inputs: Vec<ValueId>,
    pub kernel: ScalarKernel,
    pub next: CompuId,
}

impl MemoryCall {
    pub(super) fn at(
        arena: &SpsLowInnerArena, start: CompuId, uses: &SecondaryMap<DefId, usize>,
    ) -> Option<(Self, Vec<CompuId>)> {
        let Computation::Memory(MemoryStep::Load { scalar, address, result, next }) =
            arena.compus[&start]
        else {
            return None;
        };
        let ty = scalar.value_type()?;
        if ty.representation() != ScalarRepresentation::OpaqueBox {
            return None;
        }
        let ValuePattern::Var(loaded) = arena.vpats[&result] else {
            return None;
        };
        if uses.get(loaded).copied().unwrap_or(0) == 0 {
            return None;
        }
        let mut load_addresses = vec![address];
        let mut expressions =
            Expressions { nodes: vec![Expression::Loaded(0)], ..Expressions::default() };
        let mut bindings = SecondaryMap::new();
        bindings.insert_new(loaded, (0, ty));
        let mut address_bindings = Vec::new();
        let mut absorbed = vec![start];
        let mut seen_trapping_arith = false;
        let mut cursor = next;
        loop {
            if bindings.len() + address_bindings.len() > MAX_OPERATIONS + load_addresses.len() {
                return None;
            }
            match &arena.compus[&cursor] {
                | Computation::Memory(MemoryStep::Load {
                    scalar: load_scalar,
                    address: load_addr,
                    result,
                    next,
                }) => {
                    if seen_trapping_arith
                        || *load_scalar != scalar
                        || load_addresses.len() >= MAX_KERNEL_LOADS
                    {
                        return None;
                    }
                    let ValuePattern::Var(def) = arena.vpats[result] else {
                        return None;
                    };
                    if uses.get(def).copied().unwrap_or(0) == 0
                        || bindings.contains_key(def)
                        || !Self::independent_address(arena, *load_addr, &bindings)
                    {
                        return None;
                    }
                    let load_idx = load_addresses.len();
                    load_addresses.push(*load_addr);
                    let node_idx = expressions.nodes.len();
                    expressions.nodes.push(Expression::Loaded(load_idx));
                    bindings.insert_new(def, (node_idx, ty));
                    absorbed.push(cursor);
                    cursor = *next;
                }
                | Computation::LetValue(binding) => {
                    let ValuePattern::Var(def) = arena.vpats[&binding.binder] else {
                        return None;
                    };
                    if matches!(arena.values[&binding.bindee], Value::AddrOffset(_))
                        && Self::independent_address(arena, binding.bindee, &bindings)
                    {
                        address_bindings
                            .push(AddressBinding { binder: binding.binder, value: binding.bindee });
                        absorbed.push(cursor);
                        cursor = binding.tail;
                        continue;
                    }
                    if uses.get(def).copied().unwrap_or(0) == 0 {
                        return None;
                    }
                    let nodes_before = expressions.nodes.len();
                    let (result, _) =
                        expressions.value(arena, binding.bindee, Some(ty), &bindings)?;
                    if expressions.nodes[nodes_before..].iter().any(|node| {
                        matches!(
                            node,
                            Expression::Arithmetic(
                                PrimitiveOp::Integer(
                                    _,
                                    IntegerArithmetic::Div | IntegerArithmetic::Mod,
                                ),
                                _,
                            )
                        )
                    }) {
                        seen_trapping_arith = true;
                    }
                    bindings.insert_new(def, (result, ty));
                    absorbed.push(cursor);
                    cursor = binding.tail;
                }
                | Computation::Memory(MemoryStep::Store {
                    scalar: stored,
                    address: destination,
                    value,
                    next,
                }) if *stored == scalar => {
                    // Only total, independent address calculations may move before the loads.
                    if !Self::independent_address(arena, *destination, &bindings) {
                        return None;
                    }
                    let (result, _) = expressions.value(arena, *value, Some(ty), &bindings)?;
                    if bindings.iter().any(|(def, _)| {
                        expressions.substituted_count(def) != uses.get(def).copied().unwrap_or(0)
                    }) {
                        return None;
                    }
                    let (inputs, kernel) =
                        expressions.finish_kernel(arena, ty, load_addresses.len(), result)?;
                    absorbed.push(cursor);
                    return Some((
                        Self {
                            address_bindings,
                            load_addresses,
                            store_address: *destination,
                            inputs,
                            kernel,
                            next: *next,
                        },
                        absorbed,
                    ));
                }
                | _ => return None,
            }
        }
    }

    fn independent_address(
        arena: &SpsLowInnerArena, address: ValueId,
        bindings: &SecondaryMap<DefId, (usize, ScalarType)>,
    ) -> bool {
        let mut address = address;
        for _ in 0..MAX_OPERATIONS {
            match &arena.values[&address] {
                | Value::Var(def) => return !bindings.contains_key(def),
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    let total = match &arena.values[displacement] {
                        | Value::Var(def) => !bindings.contains_key(def),
                        | Value::Literal(Literal::Integer(IntegerLiteral::Int(_))) => true,
                        | _ => false,
                    };
                    if !total {
                        return false;
                    }
                    address = *base;
                }
                | _ => return false,
            }
        }
        false
    }
}

impl Expressions {
    fn finish_kernel(
        self, arena: &SpsLowInnerArena, output: ScalarType, load_count: usize, result: usize,
    ) -> Option<(Vec<ValueId>, ScalarKernel)> {
        let (inputs, types): (Vec<_>, Vec<_>) = self
            .nodes
            .iter()
            .filter_map(|node| match node {
                | Expression::Input(id, ty) if matches!(arena.values[id], Value::Var(_)) => {
                    Some((*id, *ty))
                }
                | _ => None,
            })
            .unzip();
        let mut region = KernelRegion {
            inputs: std::iter::repeat_n(output, load_count).chain(types).collect(),
            output,
            steps: Vec::new(),
            result: ScalarId(0),
        };
        let mut next_input = load_count;
        let mut definitions = Vec::<ScalarId>::new();
        for node in self.nodes {
            let step = match node {
                | Expression::Loaded(load_idx) => {
                    definitions.push(ScalarId(load_idx));
                    continue;
                }
                | Expression::Input(id, _) => match &arena.values[&id] {
                    | Value::Var(_) => {
                        definitions.push(ScalarId(next_input));
                        next_input += 1;
                        continue;
                    }
                    | Value::Literal(literal) => KernelStep::Literal(literal.clone()),
                    | _ => return None,
                },
                | Expression::Arithmetic(operation, operands) => KernelStep::Arithmetic {
                    operation,
                    operands: operands.map(|id| definitions[id]),
                },
            };
            definitions.push(ScalarId(region.inputs.len() + region.steps.len()));
            region.steps.push(step);
        }
        region.result = definitions[result];
        Some((inputs, region.verify().ok()?))
    }
}
