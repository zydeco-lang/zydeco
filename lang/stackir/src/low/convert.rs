//! Closure conversion from lexical SPS to first-order SPSLow.

use super::{check::SpsLowProgram, syntax as low};
use crate::SpsFragment;
use crate::arena::{Construct as _, DefinitionNames as _};
use crate::high::{
    check::FragmentProgram,
    syntax as high,
    traverse::{Together, Traversal},
    variables::Variables,
};
use crate::ir;
use crate::protocol::{StackProtocol, ValueProtocol};
use derive_more::{AsMut, AsRef};
use std::{collections::HashMap, convert::Infallible};
use zydeco_foundation::{context::Context, dense::SecondaryMap, pass::CompilerPass};
use zydeco_syntax::VarName;

mod pattern;
mod procedures;
mod fold;

/// Convert lexical SPS into first-order SPSLow with fresh construction state.
#[derive(Default)]
pub struct SpsLowConverter;

impl CompilerPass<FragmentProgram> for SpsLowConverter {
    type Output = SpsLowProgram;
    type Error = Infallible;

    fn run(&mut self, program: FragmentProgram) -> Result<Self::Output, Self::Error> {
        Ok(ClosureConversion::new(program).convert())
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
struct RenameEnvId(usize);

#[derive(Debug)]
struct RenameEnv {
    parent: Option<RenameEnvId>,
    bindings: HashMap<high::DefId, high::DefId>,
}

struct Captures {
    env: RenameEnvId,
    /// Source definitions paired with fresh block bindings in environment order.
    bindings: Vec<(high::DefId, high::DefId)>,
}

struct PatternTranslation {
    pattern: low::VPatId,
    bindings: Vec<(high::DefId, high::DefId)>,
}

/// Consume SPS and construct a fresh first-order SPSLow program.
#[derive(AsRef, AsMut)]
struct ClosureConversion {
    source: high::SpsArena,
    #[as_ref(low::SpsLowArena)]
    #[as_mut(low::SpsLowArena)]
    arena: low::SpsLowArena,
    root: high::CompuId,
    envs: Vec<RenameEnv>,
    variables: Variables,
    /// The label kind of each procedure binding, or `None` for a procedure that no call reaches.
    procedures: SecondaryMap<high::CompuId, Option<low::LabelKind>>,
    /// The variables that every jump to a converted label pushes, in order; none for a local label.
    labels: SecondaryMap<high::DefId, Vec<high::DefId>>,
    /// Conversion is homomorphic on stack lets, so the output keeps the input's fragment.
    fragment: SpsFragment,
}

impl ClosureConversion {
    fn new(program: FragmentProgram) -> Self {
        let fragment = program.fragment();
        let high::SpsRebuild { source, target, root } = program.into_program().into_rebuild();
        let mut analyses =
            Together { first: Variables::default(), second: procedures::Placement::default() };
        Traversal { arena: &source.inner }.run(root.into(), &mut analyses);
        let Together { first: variables, second: placement } = analyses;
        let arena = low::SpsLowArena {
            admin: low::SpsLowAdminArena::continuing(target.admin),
            inner: low::SpsLowInnerArena {
                protocols: target.inner.protocols,
                ..Default::default()
            },
        };
        Self {
            source,
            arena,
            root,
            envs: vec![RenameEnv { parent: None, bindings: HashMap::new() }],
            variables,
            procedures: placement.kinds,
            labels: SecondaryMap::new(),
            fragment,
        }
    }

    fn convert(mut self) -> SpsLowProgram {
        let source = self.root;
        let root = fold::ConversionFolder::new(&mut self).run(source);
        SpsLowProgram::from_pass(self.arena, root, self.fragment)
    }

    fn extend_env(
        &mut self, parent: RenameEnvId,
        bindings: impl IntoIterator<Item = (high::DefId, high::DefId)>,
    ) -> RenameEnvId {
        let id = RenameEnvId(self.envs.len());
        self.envs
            .push(RenameEnv { parent: Some(parent), bindings: bindings.into_iter().collect() });
        id
    }

    fn renamed_def(&self, mut env: RenameEnvId, def: high::DefId) -> high::DefId {
        loop {
            let RenameEnv { parent, bindings } = &self.envs[env.0];
            if let Some(renamed) = bindings.get(&def) {
                return *renamed;
            }
            match parent {
                | Some(parent) => env = *parent,
                | None => return def,
            }
        }
    }

    fn alloc_def(&mut self, name: VarName) -> high::DefId {
        self.arena.admin.alloc_def(name)
    }

    fn alloc_like(&mut self, original: high::DefId) -> high::DefId {
        self.alloc_def(self.arena.admin.def_name(&original))
    }

    fn alloc_capture(&mut self, captured: high::DefId) -> high::DefId {
        let name = self.arena.admin.def_name(&captured);
        self.alloc_def(VarName::new(format!("{}#cap", name.as_str())))
    }

    fn alloc_label(&mut self, role: &str) -> high::DefId {
        self.alloc_def(VarName::new(format!("__{role}_code__")))
    }

    /// The variables a body reads under `env`. A call to a closed procedure reads the variables
    /// that its jump pushes; a label itself is static code, never captured.
    fn sorted_free_vars(
        &self, body: high::CompuId, excluded: Context<high::DefId>, env: RenameEnvId,
    ) -> Vec<high::DefId> {
        let free =
            self.variables.free_variables(body.into()).expect("validated closure body").clone()
                - excluded;
        let mut vars: Vec<_> = free
            .into_iter()
            .flat_map(|def| match self.labels.get(self.renamed_def(env, def)) {
                | Some(variables) => variables.clone(),
                | None => vec![def],
            })
            .collect();
        vars.sort_unstable();
        vars.dedup();
        vars
    }

    fn build_environment_pattern(&mut self, mut items: Vec<low::VPatId>) -> low::VPatId {
        match items.len() {
            | 0 => low::Triv.build(self, None),
            | 1 => items.pop().unwrap(),
            | _ => low::VCons::new(items).build(self, None),
        }
    }

    fn build_environment_value(
        &mut self, mut items: Vec<low::ValueId>, site: Option<ir::TermId>,
    ) -> low::ValueId {
        match items.len() {
            | 0 => low::Triv.build(self, site),
            | 1 => items.pop().unwrap(),
            | _ => low::VCons::new(items).build(self, site),
        }
    }

    fn translated_var(
        &mut self, def: high::DefId, env: RenameEnvId, site: Option<ir::TermId>,
    ) -> low::ValueId {
        self.renamed_def(env, def).build(self, site)
    }

    fn captured_pattern(&mut self, bindings: &[(high::DefId, high::DefId)]) -> low::VPatId {
        let patterns = bindings.iter().map(|(_, captured)| captured.build(self, None)).collect();
        self.build_environment_pattern(patterns)
    }

    fn captured_value_inside(
        &mut self, bindings: &[(high::DefId, high::DefId)], site: Option<ir::TermId>,
    ) -> low::ValueId {
        let values = bindings.iter().map(|(_, captured)| captured.build(self, site)).collect();
        self.build_environment_value(values, site)
    }

    fn captured_value_outside(
        &mut self, captures: Captures, site: Option<ir::TermId>,
    ) -> low::ValueId {
        let values = captures
            .bindings
            .into_iter()
            .map(|(source, _)| self.translated_var(source, captures.env, site))
            .collect();
        self.build_environment_value(values, site)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::arena::Construct;

    struct Fixture {
        arena: high::SpsArena,
    }

    impl Fixture {
        fn new() -> Self {
            Self { arena: high::SpsArena::default() }
        }

        fn def(&mut self, name: &str) -> high::DefId {
            self.arena.admin.alloc_def(VarName::new(name))
        }

        fn build<U, S, T>(&mut self, node: U) -> T
        where
            U: Construct<S, T, high::SpsArena>,
        {
            node.build(&mut self.arena, None)
        }

        fn convert(self, root: high::CompuId) -> SpsLowProgram {
            fold::tests::Fixture::convert(&self.arena, root)
        }

        fn check_single_continuation_capture(inner: &low::SpsLowInnerArena) {
            let package = inner
                .stacks
                .iter()
                .find_map(|(_, stack)| match stack {
                    | low::Stack::Ext(low::StackExt::ContinuationPackage(package)) => Some(package),
                    | _ => None,
                })
                .expect("expected a continuation package");
            let low::Stack::Arg(low::Cons(value, rest)) = inner.stacks[package.residual] else {
                panic!("missing continuation environment")
            };
            assert!(matches!(inner.stacks[rest], low::Stack::Var(_)));
            assert!(matches!(inner.values[value], low::Value::Var(_)));
            let low::Value::Ext(low::ValueExt::Block(block)) = &inner.values[package.code] else {
                panic!("missing continuation block")
            };
            assert!(matches!(inner.vpats[block.entry.environment()], low::ValuePattern::Var(_)));
        }
    }

    #[test]
    fn closure_conversion_introduces_a_value_package_and_block() {
        let mut fixture = Fixture::new();
        let captured = fixture.def("captured");
        let captured_use: high::ValueId = fixture.build(captured);
        let closure_stack = fixture.build(high::StackVar);
        let closure_body =
            fixture.build(high::SReturn { stack: closure_stack, value: captured_use });
        let closure = fixture.build(high::Closure { stack: high::StackVar, body: closure_body });
        let call_stack = fixture.build(high::StackVar);
        let call = fixture.build(high::SForce { thunk: closure, stack: call_stack });
        let binder: high::VPatId = fixture.build(captured);
        let bindee = fixture.build(high::Triv);
        let root = fixture.build(high::Let { binder, bindee, tail: call });

        let program = fixture.convert(root);
        let arena = program.arena();
        assert_eq!(arena.admin.defs[&captured].plain(), "captured");
        let package = arena
            .inner
            .values
            .iter()
            .find_map(|(_, value)| match value {
                | low::Value::Ext(low::ValueExt::ClosurePackage(package)) => Some(package),
                | _ => None,
            })
            .unwrap();
        // A single capture passes its variable directly without wrapping it in a 1-tuple.
        assert!(matches!(arena.inner.values[&package.environment], low::Value::Var(_)));
        assert!(!arena.inner.values.iter().any(|(_, value)| matches!(value, low::Value::VCons(_))));
        let block = arena
            .inner
            .values
            .iter()
            .find_map(|(_, value)| match value {
                | low::Value::Ext(low::ValueExt::Block(block)) => Some(block),
                | _ => None,
            })
            .unwrap();
        assert!(matches!(
            block.entry,
            low::EntryParameters::Closure { environment }
                if matches!(arena.inner.vpats[&environment], low::ValuePattern::Var(_))
        ));
        assert_eq!(
            block.entry.words().map(|(role, _)| role).collect::<Vec<_>>(),
            vec![low::EntryRole::Environment]
        );
        assert!(matches!(
            arena.inner.compus[&block.body],
            low::Computation::Ext(low::CompuExt::OpenContinuation(_))
        ));
        assert!(arena.inner.compus.iter().any(|(_, compu)| matches!(
            compu,
            low::Computation::Ext(low::CompuExt::OpenClosure(_))
        )));
    }

    #[test]
    fn single_capture_environments_stay_unboxed_while_multi_captures_use_products() {
        // Single-capture continuation and fixed point pass their captured word directly.
        let mut fixture = Fixture::new();
        let cap = fixture.def("cap");
        let returned = fixture.def("returned");
        let cap_use: high::ValueId = fixture.build(cap);
        let body_stack = fixture.build(high::StackVar);
        let body = fixture.build(high::SReturn { stack: body_stack, value: cap_use });
        let binder: high::VPatId = fixture.build(returned);
        let continuation = fixture.build(high::Kont { binder, body });
        let value = fixture.build(high::Triv);
        let ret = fixture.build(high::SReturn { stack: continuation, value });
        let cap_pat: high::VPatId = fixture.build(cap);
        let unit = fixture.build(high::Triv);
        let root = fixture.build(high::Let { binder: cap_pat, bindee: unit, tail: ret });

        let program = fixture.convert(root);
        let inner = &program.arena().inner;
        assert!(!inner.values.iter().any(|(_, v)| matches!(v, low::Value::VCons(_))));
        Fixture::check_single_continuation_capture(inner);

        // Single-capture `SFix` passes `cap` directly both outside and inside its self-package.
        let mut fixture = Fixture::new();
        let cap = fixture.def("cap");
        let recursive = fixture.def("recursive");
        let cap_use: high::ValueId = fixture.build(cap);
        let rec_val: high::ValueId = fixture.build(recursive);
        let ambient = fixture.build(high::StackVar);
        let call_stack = fixture.build(high::Cons(cap_use, ambient));
        let body = fixture.build(high::SForce { thunk: rec_val, stack: call_stack });
        let root_stack = fixture.build(high::StackVar);
        let fix = fixture.build(high::SFix { param: recursive, stack: root_stack, body });
        let cap_pat: high::VPatId = fixture.build(cap);
        let unit = fixture.build(high::Triv);
        let root = fixture.build(high::Let { binder: cap_pat, bindee: unit, tail: fix });

        let program = fixture.convert(root);
        let inner = &program.arena().inner;
        assert!(!inner.values.iter().any(|(_, v)| matches!(v, low::Value::VCons(_))));
        assert!(inner.values.iter().any(|(_, v)| matches!(
            v,
            low::Value::Ext(low::ValueExt::ClosurePackage(low::ClosurePackage { environment, .. }))
                if matches!(inner.values[environment], low::Value::Var(_))
        )));

        // Two captures pack into a 2-field `VCons` product.
        let mut fixture = Fixture::new();
        let first = fixture.def("first");
        let second = fixture.def("second");
        let pair_vals = vec![fixture.build(first), fixture.build(second)];
        let pair = fixture.build(high::VCons::new(pair_vals));
        let body_stack = fixture.build(high::StackVar);
        let body = fixture.build(high::SReturn { stack: body_stack, value: pair });
        let closure = fixture.build(high::Closure { stack: high::StackVar, body });
        let root_stack = fixture.build(high::StackVar);
        let ret = fixture.build(high::SReturn { stack: root_stack, value: closure });
        let second_pat: high::VPatId = fixture.build(second);
        let unit = fixture.build(high::Triv);
        let bind_second = fixture.build(high::Let { binder: second_pat, bindee: unit, tail: ret });
        let first_pat: high::VPatId = fixture.build(first);
        let unit = fixture.build(high::Triv);
        let root = fixture.build(high::Let { binder: first_pat, bindee: unit, tail: bind_second });

        let program = fixture.convert(root);
        let inner = &program.arena().inner;
        let package = inner
            .values
            .iter()
            .find_map(|(_, v)| match v {
                | low::Value::Ext(low::ValueExt::ClosurePackage(p)) => Some(p),
                | _ => None,
            })
            .unwrap();
        assert!(matches!(
            &inner.values[&package.environment],
            low::Value::VCons(vcons) if vcons.arity() == 2
        ));
    }

    #[test]
    fn continuation_conversion_introduces_a_stack_package() {
        let mut fixture = Fixture::new();
        let returned = fixture.def("returned");
        let binder: high::VPatId = fixture.build(returned);
        let returned_value: high::ValueId = fixture.build(returned);
        let body_stack = fixture.build(high::StackVar);
        let body = fixture.build(high::SReturn { stack: body_stack, value: returned_value });
        let continuation = fixture.build(high::Kont { binder, body });
        let value = fixture.build(high::Triv);
        let root = fixture.build(high::SReturn { stack: continuation, value });

        let program = fixture.convert(root);
        let low::Computation::Ext(low::CompuExt::OpenContinuation(low::OpenContinuation {
            package,
            ..
        })) = &program.arena().inner.compus[&program.root()]
        else {
            panic!("return must open a continuation package")
        };
        let low::Stack::Ext(low::StackExt::ContinuationPackage(low::ContinuationPackage {
            code,
            ..
        })) = program.arena().inner.stacks[package]
        else {
            panic!("return must retain its continuation package")
        };
        let low::Value::Ext(low::ValueExt::Block(block)) = &program.arena().inner.values[&code]
        else {
            panic!("continuation must have a block entry")
        };
        assert_eq!(
            block.entry.words().map(|(role, _)| role).collect::<Vec<_>>(),
            vec![low::EntryRole::Result, low::EntryRole::Environment]
        );
        assert!(matches!(
            program.arena().inner.compus[&block.body],
            low::Computation::Ext(low::CompuExt::OpenContinuation(_))
        ));

        // Dropping the actual result binder leaves the resumed body open.
        let low::EntryParameters::Continuation { result, .. } = block.entry else { unreachable!() };
        let label = block.label;
        let (mut arena, root) = program.into_parts();
        let low::ValuePattern::Var(def) = arena.inner.vpats[result] else { unreachable!() };
        arena.inner.vpats[result] = low::ValuePattern::Hole(low::Hole);
        assert_eq!(
            SpsLowProgram::try_new(arena, root, SpsFragment::BranchJoin).unwrap_err(),
            crate::low::SpsLowValidationError::ImplicitBlockCapture { label, captures: vec![def] }
        );
    }

    #[test]
    fn fix_conversion_uses_a_self_named_block() {
        let mut fixture = Fixture::new();
        let recursive = fixture.def("recursive");
        let recursive_value: high::ValueId = fixture.build(recursive);
        let body_stack = fixture.build(high::StackVar);
        let body = fixture.build(high::SForce { thunk: recursive_value, stack: body_stack });
        let root_stack = fixture.build(high::StackVar);
        let root = fixture.build(high::SFix { param: recursive, stack: root_stack, body });

        let program = fixture.convert(root);
        let low::Computation::Ext(low::CompuExt::Jump(low::Jump { target, .. })) =
            &program.arena().inner.compus[&program.root()]
        else {
            panic!("fix must enter a first-order block")
        };
        assert!(matches!(
            program.arena().inner.values[target],
            low::Value::Ext(low::ValueExt::Block(_))
        ));
        assert!(
            program.arena().inner.values.iter().any(|(_, value)| matches!(
                value,
                low::Value::Ext(low::ValueExt::ClosurePackage(_))
            ))
        );
    }

    impl Fixture {
        /// `let y = () in letproc p • = • @ y in` the computation that `tail` builds.
        fn procedure_reading(
            &mut self, tail: impl FnOnce(&mut Self, high::DefId) -> high::CompuId,
        ) -> high::CompuId {
            let y = self.def("y");
            let procedure = self.def("p");
            let read: high::ValueId = self.build(y);
            let stack = self.build(high::StackVar);
            let body = self.build(high::SReturn { stack, value: read });
            let tail = tail(self, procedure);
            let bound = self.build(high::LetProc {
                procedure,
                recursive: false,
                stack: high::StackVar,
                body,
                tail,
            });
            let binder: high::VPatId = self.build(y);
            let bindee = self.build(high::Triv);
            self.build(high::Let { binder, bindee, tail: bound })
        }

        fn call(&mut self, procedure: high::DefId, stack: high::StackId) -> high::CompuId {
            self.build(high::CallProc { procedure, stack })
        }
    }

    /// Every label kind and every jump's stack in a converted program.
    fn labels(program: &SpsLowProgram) -> (Vec<low::LabelKind>, Vec<low::StackId>) {
        let inner = &program.arena().inner;
        let kinds = inner
            .compus
            .iter()
            .filter_map(|(_, compu)| match compu {
                | low::Computation::Ext(low::CompuExt::LetLabel(low::LetLabel {
                    kind, ..
                })) => Some(*kind),
                | _ => None,
            })
            .collect();
        let jumps = inner
            .compus
            .iter()
            .filter_map(|(_, compu)| match compu {
                | low::Computation::Ext(low::CompuExt::JumpLabel(low::JumpLabel {
                    stack, ..
                })) => Some(*stack),
                | _ => None,
            })
            .collect();
        (kinds, jumps)
    }

    #[test]
    fn a_procedure_called_from_its_block_becomes_a_local_label_over_that_frame() {
        let mut fixture = Fixture::new();
        let root = fixture.procedure_reading(|fixture, procedure| {
            let stack = fixture.build(high::StackVar);
            fixture.call(procedure, stack)
        });
        let program = fixture.convert(root);
        let inner = &program.arena().inner;
        let (kinds, jumps) = labels(&program);
        assert_eq!(kinds, vec![low::LabelKind::Local]);
        assert_eq!(jumps.len(), 1);
        assert!(matches!(inner.stacks[&jumps[0]], low::Stack::Var(_)));
        assert!(
            !inner.values.iter().any(|(_, value)| matches!(
                value,
                low::Value::Ext(low::ValueExt::ClosurePackage(_))
            ))
        );
    }

    #[test]
    fn a_procedure_called_inside_a_continuation_becomes_a_closed_label() {
        // let y = () in letproc p • = • @ y in p ! (kont _ -> p ! •)
        let mut fixture = Fixture::new();
        let root = fixture.procedure_reading(|fixture, procedure| {
            let stack = fixture.build(high::StackVar);
            let resumed = fixture.call(procedure, stack);
            let binder = fixture.build(high::Hole);
            let kont = fixture.build(high::Kont { binder, body: resumed });
            fixture.call(procedure, kont)
        });
        let program = fixture.convert(root);
        let inner = &program.arena().inner;
        let (kinds, jumps) = labels(&program);
        assert_eq!(kinds, vec![low::LabelKind::Closed]);
        // Both jumps push the variable that the closed body pops, and the continuation captures it.
        assert_eq!(jumps.len(), 2);
        for stack in jumps {
            assert!(matches!(inner.stacks[&stack], low::Stack::Arg(_)));
        }
        Fixture::check_single_continuation_capture(inner);
        assert!(
            !inner.values.iter().any(|(_, value)| matches!(
                value,
                low::Value::Ext(low::ValueExt::ClosurePackage(_))
            ))
        );
    }

    #[test]
    fn a_procedure_without_calls_is_dropped() {
        let mut fixture = Fixture::new();
        let root = fixture.procedure_reading(|fixture, _| {
            let value = fixture.build(high::Triv);
            let stack = fixture.build(high::StackVar);
            fixture.build(high::SReturn { stack, value })
        });
        let program = fixture.convert(root);
        assert_eq!(labels(&program), (Vec::new(), Vec::new()));
    }

    #[test]
    fn recursive_procedure_without_kont_is_local_and_with_kont_is_closed() {
        for has_kont in [false, true] {
            let mut fixture = Fixture::new();
            let y = fixture.def("y");
            let procedure = fixture.def("loop");
            let read: high::ValueId = fixture.build(y);
            let stack = fixture.build(high::StackVar);
            let done = fixture.build(high::SReturn { stack, value: read });
            let stack = fixture.build(high::StackVar);
            let self_call = fixture.call(procedure, stack);
            let body = if has_kont {
                let binder = fixture.build(high::Hole);
                let kont = fixture.build(high::Kont { binder, body: done });
                fixture.call(procedure, kont)
            } else {
                let operands = [0, 1]
                    .map(|v| fixture.build(high::Literal::Integer(high::IntegerLiteral::Int(v))));
                let branch = fixture.build(high::CompareBranch {
                    operation: high::ComparisonOp::Integer(
                        high::IntegerType::Int,
                        high::ComparisonPredicate::Lt,
                    ),
                    operands,
                    when_true: done,
                    when_false: self_call,
                });
                let ambient = fixture.build(high::StackVar);
                fixture.build(high::Let { binder: high::StackVar, bindee: ambient, tail: branch })
            };
            let tail_stack = fixture.build(high::StackVar);
            let tail = fixture.call(procedure, tail_stack);
            let bound = fixture.build(high::LetProc {
                procedure,
                recursive: true,
                stack: high::StackVar,
                body,
                tail,
            });
            let binder: high::VPatId = fixture.build(y);
            let bindee = fixture.build(high::Triv);
            let root = fixture.build(high::Let { binder, bindee, tail: bound });
            let program = fixture.convert(root);
            let (kinds, _) = labels(&program);
            let expected = if has_kont { low::LabelKind::Closed } else { low::LabelKind::Local };
            assert_eq!(kinds, vec![expected]);
        }
    }

    #[test]
    fn tail_recursive_procedure_with_exit_kont_to_other_procedure_stays_local() {
        let mut fixture = Fixture::new();
        let y = fixture.def("y");
        let outer_loop = fixture.def("outer_loop");
        let next_proc = fixture.def("next_proc");

        // next_proc body: return y
        let next_read: high::ValueId = fixture.build(y);
        let next_s = fixture.build(high::StackVar);
        let next_body = fixture.build(high::SReturn { stack: next_s, value: next_read });

        // exit branch of outer_loop: letproc next_proc = ... in next_proc ! (kont _ -> • @ y)
        let after_read: high::ValueId = fixture.build(y);
        let after_s = fixture.build(high::StackVar);
        let after_done = fixture.build(high::SReturn { stack: after_s, value: after_read });
        let kont_binder = fixture.build(high::Hole);
        let kont = fixture.build(high::Kont { binder: kont_binder, body: after_done });
        let next_call = fixture.call(next_proc, kont);
        let exit_branch = fixture.build(high::LetProc {
            procedure: next_proc,
            recursive: false,
            stack: high::StackVar,
            body: next_body,
            tail: next_call,
        });

        // recursive branch of outer_loop: outer_loop ! •
        let rec_s = fixture.build(high::StackVar);
        let self_call = fixture.call(outer_loop, rec_s);
        let operands =
            [0, 1].map(|v| fixture.build(high::Literal::Integer(high::IntegerLiteral::Int(v))));
        let branch = fixture.build(high::CompareBranch {
            operation: high::ComparisonOp::Integer(
                high::IntegerType::Int,
                high::ComparisonPredicate::Lt,
            ),
            operands,
            when_true: exit_branch,
            when_false: self_call,
        });
        let ambient = fixture.build(high::StackVar);
        let loop_body =
            fixture.build(high::Let { binder: high::StackVar, bindee: ambient, tail: branch });

        let tail_s = fixture.build(high::StackVar);
        let loop_tail = fixture.call(outer_loop, tail_s);
        let bound = fixture.build(high::LetProc {
            procedure: outer_loop,
            recursive: true,
            stack: high::StackVar,
            body: loop_body,
            tail: loop_tail,
        });
        let binder: high::VPatId = fixture.build(y);
        let bindee = fixture.build(high::Triv);
        let root = fixture.build(high::Let { binder, bindee, tail: bound });
        let program = fixture.convert(root);
        let (kinds, _) = labels(&program);
        assert_eq!(kinds, vec![low::LabelKind::Local, low::LabelKind::Local]);
    }
}
