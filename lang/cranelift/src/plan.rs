use crate::EmitError;
use std::collections::{BTreeMap, BTreeSet, HashMap};
use zydeco_abi::DirectTextOp;
use zydeco_stackir::SpsLowProgram;
use zydeco_stackir::low::layout::CallLayout;
use zydeco_stackir::low::representation::{RepresentationPolicy, RepresentationStrategy};
use zydeco_stackir::low::scalar::ScalarPlans;
use zydeco_stackir::low::syntax::{
    self as sps, CompuId, Computation, DefId, ExternalFunction, LetLabel, SpsLowArena, Value,
    ValueExt, ValueId,
};
use zydeco_syntax::{ForeignImport, ForeignLibraryName, HostOp, Literal, UnitImport};

/// A first-order native procedure compiled as its own `CallConv::Tail` function.
#[derive(Clone, Copy)]
pub(crate) struct Case {
    pub(crate) index: usize,
    pub(crate) label: Option<DefId>,
    pub(crate) entry: Option<sps::EntryParameters>,
    pub(crate) body: CompuId,
}

/// Static immutable UTF-8 `HeapString` record (`[len: u64 LE, utf8_bytes..., padding]`) in `.rodata`.
pub(crate) struct StaticStringLiteral {
    pub(crate) symbol: String,
    pub(crate) bytes: Vec<u8>,
}

/// Deterministic compilation plan for one `SpsLowProgram`.
pub(crate) struct ModulePlan<'p> {
    pub(crate) arena: &'p SpsLowArena,
    pub(crate) cases: Vec<Case>,
    pub(crate) case_labels: HashMap<DefId, usize>,
    pub(crate) static_strings: Vec<StaticStringLiteral>,
    pub(crate) string_indices: HashMap<ValueId, usize>,
    pub(crate) host_roles: BTreeSet<HostOp>,
    pub(crate) foreign_imports: Vec<ForeignImport>,
    pub(crate) foreign_libraries: Vec<ForeignLibraryName>,
    pub(crate) unit_imports: Vec<UnitImport>,
    pub(crate) strategy: RepresentationStrategy,
    pub(crate) layout: CallLayout<'p>,
    pub(crate) scalars: ScalarPlans,
}

impl<'p> ModulePlan<'p> {
    pub(crate) fn new(
        program: &'p SpsLowProgram, strategy: RepresentationStrategy,
    ) -> Result<Self, EmitError> {
        let arena = program.arena();
        let (cases, case_labels) = collect_cases(arena, program.root());
        let (static_strings, string_indices) = collect_strings(arena);
        let (host_roles, foreign_imports, foreign_libraries, unit_imports) = collect_externs(arena);
        let layout = CallLayout::new(program, &strategy)?;
        let scalars = ScalarPlans::new(program, strategy.scalar_boxing());

        Ok(Self {
            arena,
            cases,
            case_labels,
            static_strings,
            string_indices,
            host_roles,
            foreign_imports,
            foreign_libraries,
            unit_imports,
            strategy,
            layout,
            scalars,
        })
    }

    pub(crate) fn is_code_label(&self, def: DefId) -> bool {
        self.case_labels.contains_key(&def)
    }

    pub(crate) fn raw_scalars_enabled(&self) -> bool {
        self.strategy != RepresentationStrategy::Boxed
    }
}

fn collect_cases(arena: &SpsLowArena, root: CompuId) -> (Vec<Case>, HashMap<DefId, usize>) {
    let mut named = Vec::new();
    for (_, value) in arena.inner.values.iter() {
        if let Value::Ext(ValueExt::Block(block)) = value {
            named.push((block.label, Some(block.entry), block.body));
        }
    }
    for (_, compu) in arena.inner.compus.iter() {
        if let Computation::Ext(sps::CompuExt::LetLabel(LetLabel {
            label,
            kind: sps::LabelKind::Closed,
            body,
            ..
        })) = compu
        {
            named.push((*label, None, *body));
        }
    }
    // Sort by label id so emitted functions and symbols are byte-reproducible.
    named.sort_unstable_by_key(|(label, _, _)| *label);

    let mut cases = Vec::with_capacity(1 + named.len());
    cases.push(Case { index: 0, label: None, entry: None, body: root });
    for (offset, (label, entry, body)) in named.into_iter().enumerate() {
        cases.push(Case { index: 1 + offset, label: Some(label), entry, body });
    }
    let case_labels =
        cases.iter().filter_map(|case| case.label.map(|label| (label, case.index))).collect();
    (cases, case_labels)
}

fn collect_strings(arena: &SpsLowArena) -> (Vec<StaticStringLiteral>, HashMap<ValueId, usize>) {
    let mut entries = Vec::new();
    for (id, value) in arena.inner.values.iter() {
        if let Value::Literal(Literal::String(text)) = value {
            entries.push((id, text.as_str().to_owned()));
        }
    }
    entries.sort_unstable_by_key(|(id, _)| *id);

    let mut deduplicated: BTreeMap<String, usize> = BTreeMap::new();
    let mut literals = Vec::new();
    let mut string_indices = HashMap::new();
    for (id, text) in entries {
        let index = if let Some(&existing) = deduplicated.get(&text) {
            existing
        } else {
            let index = literals.len();
            let raw = text.as_bytes();
            let total = (8 + raw.len()).next_multiple_of(8);
            let mut bytes = Vec::with_capacity(total);
            bytes.extend_from_slice(&(raw.len() as u64).to_le_bytes());
            bytes.extend_from_slice(raw);
            bytes.resize(total, 0);
            literals.push(StaticStringLiteral { symbol: format!("zydeco_str_{index}"), bytes });
            deduplicated.insert(text, index);
            index
        };
        string_indices.insert(id, index);
    }
    (literals, string_indices)
}

fn collect_externs(
    arena: &SpsLowArena,
) -> (BTreeSet<HostOp>, Vec<ForeignImport>, Vec<ForeignLibraryName>, Vec<UnitImport>) {
    let mut host_roles = BTreeSet::new();
    let mut foreign_map: BTreeMap<(String, String), ForeignImport> = BTreeMap::new();
    let mut foreign_libs = BTreeSet::new();
    let mut unit_map: BTreeMap<(String, String), UnitImport> = BTreeMap::new();

    for (_, compu) in arena.inner.compus.iter() {
        let Computation::ExternCall(call) = compu else { continue };
        match &call.function {
            | ExternalFunction::Host(role) => {
                if DirectTextOp::from_host(*role).is_none() {
                    host_roles.insert(*role);
                }
            }
            | ExternalFunction::Foreign(import) => {
                foreign_libs.insert(import.target.library.clone());
                foreign_map.insert(
                    (
                        import.target.library.as_str().to_owned(),
                        import.target.symbol.as_str().to_owned(),
                    ),
                    import.clone(),
                );
            }
            | ExternalFunction::Unit(import) => {
                unit_map.insert(
                    (
                        import.target.library.as_str().to_owned(),
                        import.target.symbol.as_str().to_owned(),
                    ),
                    import.clone(),
                );
            }
        }
    }

    (
        host_roles,
        foreign_map.into_values().collect(),
        foreign_libs.into_iter().collect(),
        unit_map.into_values().collect(),
    )
}

#[cfg(test)]
mod tests {
    use super::ModulePlan;
    use crate::{liveness::CaseLiveness, raw_scalars::RawScalarPlan};
    use zydeco_stackir::{
        SpsFragment, SpsLowProgram,
        low::{RepresentationStrategy, syntax::*},
    };

    #[test]
    fn only_text_operations_requiring_the_runtime_are_declared() {
        use zydeco_abi::IntrinsicOp;

        let mut arena = SpsLowArena::default();
        for op in [
            IntrinsicOp::StringByteLength,
            IntrinsicOp::StringAsByteArray,
            IntrinsicOp::ByteArrayLength,
            IntrinsicOp::CharCodepoint,
            IntrinsicOp::CharFromCodepoint,
            IntrinsicOp::ByteArrayGet,
            IntrinsicOp::ByteArrayToString,
        ] {
            let function = ExternalFunction::Host(op.into());
            let stack = StackVar.build(&mut arena, None);
            let _: CompuId = ExternCall { function, stack }.build(&mut arena, None);
        }
        let (roles, ..) = super::collect_externs(&arena);
        assert_eq!(roles, [IntrinsicOp::ByteArrayToString.into()].into());
    }

    #[test]
    fn peeled_parameters_and_live_captures_agree_at_local_jumps() {
        let mut arena = SpsLowArena::default();
        let [label, a, b, x, y, k] = std::array::from_fn(|_| arena.admin.fresh_def());
        let int = |v, arena: &mut SpsLowArena| -> ValueId {
            Literal::Integer(IntegerLiteral::Int(v)).build(arena, None)
        };

        // A local label takes two scalars. One caller supplies both syntactically, followed by
        // a continuation capturing x and y. The other takes b from the ambient stack.
        let mut body = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        for def in [b, a] {
            let binder = Cons(def.build(&mut arena, None), StackVar);
            let bindee = StackVar.build(&mut arena, None);
            body = LetArg { binder, bindee, tail: body }.build(&mut arena, None);
        }
        let result = Hole.build(&mut arena, None);
        let fields: Vec<VPatId> = (0..2).map(|_| Hole.build(&mut arena, None)).collect();
        let environment = VCons::new(fields).build(&mut arena, None);
        let entry = EntryParameters::Continuation { result, environment };
        let end = SHole(StackVar.build(&mut arena, None)).build(&mut arena, None);
        let code = Block { label: k, entry, body: end }.build(&mut arena, None);
        let fields: Vec<ValueId> = [x, y].map(|def| def.build(&mut arena, None)).into();
        let env: ValueId = VCons::new(fields).build(&mut arena, None);
        let residual = Cons(env, StackVar.build(&mut arena, None)).build(&mut arena, None);
        let package = ContinuationPackage { code, residual }.build(&mut arena, None);
        let stack = Cons(int(2, &mut arena), package).build(&mut arena, None);
        let stack = Cons(int(1, &mut arena), stack).build(&mut arena, None);
        let when_true = JumpLabel { label, stack }.build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let stack = Cons(int(3, &mut arena), ambient).build(&mut arena, None);
        let when_false = JumpLabel { label, stack }.build(&mut arena, None);
        let tail = CompareBranch {
            operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
            operands: [int(1, &mut arena), int(2, &mut arena)],
            when_true,
            when_false,
        }
        .build(&mut arena, None);
        let ambient = StackVar.build(&mut arena, None);
        let bindee = Cons(int(4, &mut arena), ambient).build(&mut arena, None);
        let tail = LetStack { binder: StackVar, bindee, tail }.build(&mut arena, None);
        let mut root = LetLabel { label, kind: LabelKind::Local, recursive: false, body, tail }
            .build(&mut arena, None);
        for (def, value) in [(y, 6), (x, 5)] {
            let binder = def.build(&mut arena, None);
            let bindee = Literal::Integer(IntegerLiteral::Int64(value)).build(&mut arena, None);
            root = LetValue { binder, bindee, tail: root }.build(&mut arena, None);
        }
        let program = SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap();
        for &strategy in RepresentationStrategy::ALL {
            let plan = ModulePlan::new(&program, strategy).unwrap();
            let case = plan.cases[0];
            let live = CaseLiveness::analyze(&plan, case);
            assert!(live.live_defs(when_true).eq([x, y]), "{strategy}");
            assert!(live.live_defs(when_false).next().is_none(), "{strategy}");
            let raw = RawScalarPlan::analyze(&plan, case);
            assert_eq!(raw.contains(a), strategy != RepresentationStrategy::Boxed);
            assert!(!raw.contains(b), "{strategy} must pop the shortfall as a word");
            assert!(!raw.contains(x) && !raw.contains(y), "{strategy} must root both captures");
        }
    }
}
