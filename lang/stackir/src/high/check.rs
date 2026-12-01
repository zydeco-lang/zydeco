//! Sanity checks for the stack-passing style ZIR.
//!
//! The closed-root check is intended for debugging. [`FragmentProgram`](crate::high::check::FragmentProgram)
//! additionally exposes the compiling scheme's stack placement as a checked boundary.

use super::syntax::*;
use super::traverse::{Edge, Node, Occurrence, Scopes, Traversal, Visitor};
use super::variables::{FreeVars, Variables};
use crate::scheme::{FrameShape, PlacementError, SpsScheme, StackConsumer, StackShape};
use rustc_hash::FxHashMap;
use zydeco_foundation::diagnostic::Diagnostics;

/// A lexical Stack IR tree that lies in the fragment of the scheme that compiled it.
#[derive(Debug)]
pub struct FragmentProgram {
    program: SpsProgram,
    scheme: SpsScheme,
}

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum FragmentError {
    #[error("computation {compu:?} leaves its scheme's fragment: {error}")]
    Placement { compu: CompuId, error: PlacementError },
    #[error("computation node {compu:?} occurs more than once in lexical Stack IR")]
    SharedComputation { compu: CompuId },
    #[error("stack node {stack:?} occurs more than once in lexical Stack IR")]
    SharedStack { stack: StackId },
    #[error("value node {value:?} occurs more than once in lexical Stack IR")]
    SharedValue { value: ValueId },
    #[error("pattern node {pattern:?} occurs more than once in lexical Stack IR")]
    SharedPattern { pattern: VPatId },
    #[error("computation {compu:?} calls procedure {procedure:?} outside the tail that binds it")]
    ProcedureOutOfScope { compu: CompuId, procedure: DefId },
    #[error(
        "computation {compu:?} calls open procedure {procedure:?} under a closure or fixed point, which hides non-closed procedures bound outside it"
    )]
    ProcedureUnderClosure { compu: CompuId, procedure: DefId },
    #[error("value {value:?} names procedure {procedure:?}, but a procedure is not a value")]
    ProcedureAsValue { value: ValueId, procedure: DefId },
}

impl FragmentProgram {
    /// Recheck lexical ownership and stack placement without rebuilding the program.
    pub fn validate(&self) -> Result<(), FragmentErrors> {
        FragmentValidator::validate(&self.program, self.scheme)
    }

    pub fn try_new(program: SpsProgram, scheme: SpsScheme) -> Result<Self, FragmentErrors> {
        FragmentValidator::validate(&program, scheme)?;
        Ok(Self { program, scheme })
    }

    /// Construct a [`FragmentProgram`] produced by a compiler pass, validating in debug builds.
    pub(crate) fn from_pass(program: SpsProgram, scheme: SpsScheme) -> Self {
        #[cfg(debug_assertions)]
        {
            Self::try_new(program, scheme)
                .expect("compiler pass preserves lexical ownership and its scheme's fragment")
        }
        #[cfg(not(debug_assertions))]
        {
            Self { program, scheme }
        }
    }

    /// The scheme whose fragment contains this program.
    pub fn scheme(&self) -> SpsScheme {
        self.scheme
    }

    pub fn as_program(&self) -> &SpsProgram {
        &self.program
    }

    pub fn into_program(self) -> SpsProgram {
        self.program
    }
}

impl AsRef<SpsProgram> for FragmentProgram {
    fn as_ref(&self) -> &SpsProgram {
        self.as_program()
    }
}

impl From<FragmentProgram> for SpsProgram {
    fn from(program: FragmentProgram) -> Self {
        program.into_program()
    }
}

pub type FragmentErrors = Diagnostics<FragmentError>;

/// Independent observer of ownership, stack placement in one scheme's fragment, and procedure scope.
pub struct FragmentValidator<'a> {
    scheme: SpsScheme,
    arena: &'a SpsInnerArena,
    variables: Variables,
    errors: Vec<FragmentError>,
    /// The procedure scopes around the current node.
    scopes: Scopes<ProcedureScope>,
    /// Value-closedness state and deferred cross-closure calls of each `LetProc`.
    procs: SecondaryMap<CompuId, ProcInfo>,
    /// Maps a `LetProc`'s `body` node back to its owning `LetProc` computation ID.
    body_to_proc: FxHashMap<CompuId, CompuId>,
    /// Enclosing `LetProc` bindings whose `body` is currently being traversed.
    active_bodies: Vec<CompuId>,
    /// Nested `LetProc` bindings whose closedness depends on an active enclosing `LetProc`.
    pending_procs: Vec<CompuId>,
}

struct ProcInfo {
    def: DefId,
    recursive: bool,
    body: CompuId,
    cross_closure_calls: Vec<CompuId>,
    closed: Option<bool>,
    pending_deps: Vec<CompuId>,
}

/// A region where procedure calls are resolved.
#[derive(Clone, Copy, Debug)]
enum ProcedureScope {
    /// The tail (or recursive body) of a procedure binding, where the procedure can be called.
    Bound { def: DefId, binding: CompuId },
    /// A closure or fixed-point body, which hides open procedures bound outside it.
    Closed,
}

impl<'a> FragmentValidator<'a> {
    pub fn new(scheme: SpsScheme, arena: &'a SpsInnerArena) -> Self {
        Self {
            scheme,
            arena,
            variables: Variables::default(),
            errors: Vec::new(),
            scopes: Scopes::default(),
            procs: SecondaryMap::new(),
            body_to_proc: FxHashMap::default(),
            active_bodies: Vec::new(),
            pending_procs: Vec::new(),
        }
    }

    fn validate(program: &SpsProgram, scheme: SpsScheme) -> Result<(), FragmentErrors> {
        let arena = &program.arena().inner;
        let mut validator = FragmentValidator::new(scheme, arena);
        Traversal { arena }.run(program.root().into(), &mut validator);
        validator.into_result()
    }

    pub fn errors(&self) -> &[FragmentError] {
        &self.errors
    }

    pub fn into_result(self) -> Result<(), FragmentErrors> {
        match Diagnostics::with_errors(self.errors) {
            | Some(errors) => Err(errors),
            | None => Ok(()),
        }
    }

    /// Open the scopes that start at `node` and check the procedure names it uses.
    fn resolve(&mut self, node: Node<'_>) -> Option<FragmentError> {
        self.scopes.enter(node.id());
        match node {
            | Node::Value(_, Value::Ext(ValueExt::Closure(_))) => {
                self.scopes.push(node.id(), ProcedureScope::Closed);
                None
            }
            | Node::Value(value, Value::Var(def)) => self
                .scopes
                .innermost_first()
                .any(|scope| matches!(scope, ProcedureScope::Bound { def: bound, .. } if bound == def))
                .then_some(FragmentError::ProcedureAsValue { value, procedure: *def }),
            | Node::Computation(
                id,
                Computation::Ext(CompuExt::LetProc(LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })),
            ) => {
                self.procs.insert_new(
                    id,
                    ProcInfo {
                        def: *procedure,
                        recursive: *recursive,
                        body: *body,
                        cross_closure_calls: Vec::new(),
                        closed: None,
                        pending_deps: Vec::new(),
                    },
                );
                self.body_to_proc.insert(*body, id);
                let bound = ProcedureScope::Bound { def: *procedure, binding: id };
                self.scopes.open_at((*tail).into(), bound);
                if *recursive {
                    self.scopes.open_at((*body).into(), bound);
                }
                None
            }
            | Node::Computation(_, Computation::Ext(CompuExt::Fix(SFix { body, .. }))) => {
                self.scopes.open_at((*body).into(), ProcedureScope::Closed);
                None
            }
            | Node::Computation(
                compu,
                Computation::Ext(CompuExt::CallProc(CallProc { procedure, .. })),
            ) => {
                let mut crossed_closure = false;
                for scope in self.scopes.innermost_first() {
                    match *scope {
                        | ProcedureScope::Closed => crossed_closure = true,
                        | ProcedureScope::Bound { def: bound, binding } if bound == *procedure => {
                            if !crossed_closure {
                                return None;
                            }
                            return match self.procs[binding].closed {
                                | Some(true) => None,
                                | Some(false) => Some(FragmentError::ProcedureUnderClosure {
                                    compu,
                                    procedure: *procedure,
                                }),
                                | None => {
                                    self.procs[binding].cross_closure_calls.push(compu);
                                    None
                                }
                            };
                        }
                        | ProcedureScope::Bound { .. } => {}
                    }
                }
                Some(FragmentError::ProcedureOutOfScope { compu, procedure: *procedure })
            }
            | _ => None,
        }
    }

    fn finish_proc_body(&mut self, proc_id: CompuId) {
        let ProcInfo { def: proc_def, recursive, body, .. } = self.procs[proc_id];
        let Some(free) = self.variables.free_variables(body.into()) else {
            return;
        };
        let mut open = false;
        let mut deps = Vec::new();
        for def in free {
            if recursive && *def == proc_def {
                continue;
            }
            let binding = self.scopes.innermost_first().find_map(|scope| match *scope {
                | ProcedureScope::Bound { def: bound, binding } if bound == *def => Some(binding),
                | _ => None,
            });
            let Some(dep) = binding else {
                open = true;
                break;
            };
            match self.procs[dep].closed {
                | Some(false) => {
                    open = true;
                    break;
                }
                | Some(true) => {}
                | None => deps.push(dep),
            }
        }
        if open {
            self.procs[proc_id].closed = Some(false);
            self.flush_open_proc_calls(proc_id);
        } else if deps.is_empty() {
            self.procs[proc_id].closed = Some(true);
        } else {
            self.procs[proc_id].pending_deps = deps;
            self.pending_procs.push(proc_id);
        }
        if self.active_bodies.is_empty() && !self.pending_procs.is_empty() {
            self.resolve_pending_procs();
        }
    }

    fn flush_open_proc_calls(&mut self, proc_id: CompuId) {
        let procedure = self.procs[proc_id].def;
        for compu in std::mem::take(&mut self.procs[proc_id].cross_closure_calls) {
            self.errors.push(FragmentError::ProcedureUnderClosure { compu, procedure });
        }
    }

    fn resolve_pending_procs(&mut self) {
        loop {
            let mut changed = false;
            for &proc_id in &self.pending_procs {
                if self.procs[proc_id].closed.is_none()
                    && self.procs[proc_id]
                        .pending_deps
                        .iter()
                        .any(|&dep| self.procs[dep].closed == Some(false))
                {
                    self.procs[proc_id].closed = Some(false);
                    changed = true;
                }
            }
            if !changed {
                break;
            }
        }
        let pending = std::mem::take(&mut self.pending_procs);
        for proc_id in pending {
            if self.procs[proc_id].closed.is_none() {
                self.procs[proc_id].closed = Some(true);
            } else if self.procs[proc_id].closed == Some(false) {
                self.flush_open_proc_calls(proc_id);
            }
        }
    }
}

impl StackConsumer<Sps> for CompuExt {
    fn consumed_stack(&self) -> Option<StackId> {
        match self {
            | Self::Force(SForce { stack, .. })
            | Self::Ret(SReturn { stack, .. })
            | Self::Fix(SFix { stack, .. })
            | Self::CallProc(CallProc { stack, .. }) => Some(*stack),
            | Self::LetProc(_) => None,
        }
    }
}

impl StackShape<Sps> for StackExt {
    fn shape(&self, _: &SpsInnerArena) -> FrameShape {
        match self {
            | Self::Kont(_) => FrameShape::Frame,
        }
    }
}

impl Visitor<Sps> for FragmentValidator<'_> {
    fn enter(&mut self, node: Node<'_>, edge: Edge, occurrence: Occurrence) {
        self.variables.enter(node, edge, occurrence);
        if occurrence != Occurrence::First {
            self.errors.push(match node {
                | Node::Pattern(pattern, _) => FragmentError::SharedPattern { pattern },
                | Node::Value(value, _) => FragmentError::SharedValue { value },
                | Node::Stack(stack, _) => FragmentError::SharedStack { stack },
                | Node::Computation(compu, _) => FragmentError::SharedComputation { compu },
            });
            return;
        }
        if let Node::Computation(id, _) = node
            && let Some(&proc_id) = self.body_to_proc.get(&id)
        {
            self.active_bodies.push(proc_id);
        }
        if let Some(error) = self.resolve(node) {
            self.errors.push(error);
        }
        if let Node::Computation(compu, computation) = node
            && let Some(error) = self.scheme.check(computation.stack_use(edge, self.arena))
        {
            self.errors.push(FragmentError::Placement { compu, error });
        }
    }

    fn exit(&mut self, node: Node<'_>) {
        self.variables.exit(node);
        if let Node::Computation(id, _) = node {
            if self.active_bodies.last().is_some_and(|&proc_id| self.procs[proc_id].body == id) {
                let proc_id = self.active_bodies.pop().unwrap();
                self.finish_proc_body(proc_id);
            }
            if self.procs.contains_key(id) && self.procs[id].closed == Some(false) {
                self.flush_open_proc_calls(id);
            }
        }
        self.scopes.exit(node.id());
    }
}

/// Check that the given stack IR arena is well-formed enough for debugging.
///
/// This function panics if the root computation has free variables.
pub fn check(program: &SpsProgram) {
    check_closed_root(program);
}

/// Ensure that the program root is closed (has no free variables).
fn check_closed_root(program: &SpsProgram) {
    let fv = program.root().free_vars(program.arena());
    let fv_str = fv
        .iter()
        .map(|def| {
            let name = program.arena().admin.def_name(def);
            format!("{}[#{}]", name.plain(), def.index())
        })
        .collect::<Vec<_>>()
        .join(", ");
    if !fv.is_empty() {
        panic!("stack IR root {:?} is not closed; free variables: {}", program.root(), fv_str);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct Fixture {
        arena: SpsArena,
        scrut: ValueId,
        branch: CompuId,
    }

    impl Fixture {
        fn new() -> Self {
            let mut arena = SpsArena::default();
            let scrut = Triv.build(&mut arena, None);
            let stack = StackVar.build(&mut arena, None);
            let value = Triv.build(&mut arena, None);
            let branch = SReturn { stack, value }.build(&mut arena, None);
            Self { arena, scrut, branch }
        }

        fn coprod_match(&mut self) -> CompuId {
            let binder = Triv.build(&mut self.arena, None);
            SCoprodMatch { scrut: self.scrut, arms: vec![Matcher { binder, tail: self.branch }] }
                .build(&mut self.arena, None)
        }

        fn comparison(&mut self) -> CompuId {
            let operands = [1, 2].map(|value| {
                Literal::Integer(IntegerLiteral::Int(value)).build(&mut self.arena, None)
            });
            let stack = StackVar.build(&mut self.arena, None);
            let value = Triv.build(&mut self.arena, None);
            let when_false = SReturn { stack, value }.build(&mut self.arena, None);
            CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int, ComparisonPredicate::Lt),
                operands,
                when_true: self.branch,
                when_false,
            }
            .build(&mut self.arena, None)
        }
    }

    #[test]
    fn branch_join_accepts_a_guarded_coproduct_match() {
        let mut fixture = Fixture::new();
        let body = fixture.coprod_match();
        let bindee = StackVar.build(&mut fixture.arena, None);
        let root = Let { binder: StackVar, bindee, tail: body }.build(&mut fixture.arena, None);

        let program = SpsProgram::new(fixture.arena, root);
        assert!(FragmentProgram::try_new(program, SpsScheme::BranchJoin).is_ok());
    }

    #[test]
    fn branch_join_rejects_an_unguarded_coproduct_match() {
        let mut fixture = Fixture::new();
        let root = fixture.coprod_match();
        let program = SpsProgram::new(fixture.arena, root);

        assert_eq!(
            FragmentProgram::try_new(program, SpsScheme::BranchJoin).unwrap_err(),
            FragmentError::Placement { compu: root, error: PlacementError::UnguardedBranch }.into()
        );
    }

    #[test]
    fn comparisons_require_a_join_and_distinct_successor_occurrences() {
        let mut fixture = Fixture::new();
        let branch = fixture.comparison();
        let mut validator = FragmentValidator::new(SpsScheme::BranchJoin, &fixture.arena.inner);
        Traversal { arena: &fixture.arena.inner }.run(branch.into(), &mut validator);
        assert_eq!(
            validator.into_result().unwrap_err(),
            FragmentError::Placement { compu: branch, error: PlacementError::UnguardedBranch }
                .into()
        );
        let mut arena = fixture.arena;
        let bindee = StackVar.build(&mut arena, None);
        let root = Let { binder: StackVar, bindee, tail: branch }.build(&mut arena, None);
        let mut validator = FragmentValidator::new(SpsScheme::BranchJoin, &arena.inner);
        Traversal { arena: &arena.inner }.run(root.into(), &mut validator);
        validator.into_result().unwrap();
        let Computation::Compare(compare) = &mut arena.inner.compus[&branch] else {
            unreachable!()
        };
        compare.when_false = compare.when_true;
        assert_eq!(
            FragmentProgram::try_new(SpsProgram::new(arena, root), SpsScheme::BranchJoin)
                .unwrap_err(),
            FragmentError::SharedComputation { compu: fixture.branch }.into()
        );
    }

    #[test]
    fn branch_join_rejects_a_non_branch_stack_let() {
        let mut fixture = Fixture::new();
        let bindee = StackVar.build(&mut fixture.arena, None);
        let root =
            Let { binder: StackVar, bindee, tail: fixture.branch }.build(&mut fixture.arena, None);
        let program = SpsProgram::new(fixture.arena, root);

        assert_eq!(
            FragmentProgram::try_new(program, SpsScheme::BranchJoin).unwrap_err(),
            FragmentError::Placement { compu: root, error: PlacementError::NonBranchStackLet }
                .into()
        );
    }

    #[test]
    fn duplicating_accepts_a_bare_branch_and_rejects_any_stack_let() {
        let mut fixture = Fixture::new();
        let root = fixture.coprod_match();
        let program = SpsProgram::new(fixture.arena, root);
        assert!(FragmentProgram::try_new(program, SpsScheme::Duplicating).is_ok());

        let mut fixture = Fixture::new();
        let body = fixture.coprod_match();
        let bindee = StackVar.build(&mut fixture.arena, None);
        let root = Let { binder: StackVar, bindee, tail: body }.build(&mut fixture.arena, None);
        let program = SpsProgram::new(fixture.arena, root);
        assert_eq!(
            FragmentProgram::try_new(program, SpsScheme::Duplicating).unwrap_err(),
            FragmentError::Placement { compu: root, error: PlacementError::UnexpectedStackLet }
                .into()
        );
    }

    #[test]
    fn full_accepts_single_frame_lets_and_rejects_other_stack_shapes() {
        let full = SpsScheme::Full;
        let program = |arena: SpsArena, root| {
            FragmentProgram::try_new(SpsProgram::new(arena, root), full)
                .map(drop)
                .map_err(|errors| errors.into_iter().next().unwrap())
        };
        let consumer = |arena: &mut SpsArena, stack: StackId| -> CompuId {
            let thunk: ValueId = Triv.build(arena, None);
            SForce { thunk, stack }.build(arena, None)
        };
        let frame = |arena: &mut SpsArena, rest: StackId| -> StackId {
            let value: ValueId = Triv.build(arena, None);
            Cons(value, rest).build(arena, None)
        };

        let mut arena = SpsArena::default();
        let ambient = StackVar.build(&mut arena, None);
        let tail = consumer(&mut arena, ambient);
        let ambient = StackVar.build(&mut arena, None);
        let bindee = frame(&mut arena, ambient);
        let root = Let { binder: StackVar, bindee, tail }.build(&mut arena, None);
        assert_eq!(program(arena, root), Ok(()));

        let mut arena = SpsArena::default();
        let ambient = StackVar.build(&mut arena, None);
        let tail = consumer(&mut arena, ambient);
        let bindee = StackVar.build(&mut arena, None);
        let root = Let { binder: StackVar, bindee, tail }.build(&mut arena, None);
        let error = PlacementError::IdentityStackLet;
        assert_eq!(program(arena, root), Err(FragmentError::Placement { compu: root, error }));

        let mut arena = SpsArena::default();
        let ambient = StackVar.build(&mut arena, None);
        let tail = consumer(&mut arena, ambient);
        let ambient = StackVar.build(&mut arena, None);
        let deeper = frame(&mut arena, ambient);
        let bindee = frame(&mut arena, deeper);
        let root = Let { binder: StackVar, bindee, tail }.build(&mut arena, None);
        let error = PlacementError::CompoundStackLet;
        assert_eq!(program(arena, root), Err(FragmentError::Placement { compu: root, error }));

        let mut arena = SpsArena::default();
        let ambient = StackVar.build(&mut arena, None);
        let stack = frame(&mut arena, ambient);
        let root = consumer(&mut arena, stack);
        let error = PlacementError::NonAmbientConsumer;
        assert_eq!(program(arena, root), Err(FragmentError::Placement { compu: root, error }));
    }

    /// One procedure and the computations that bind and call it.
    struct Procedures {
        arena: SpsArena,
        procedure: DefId,
    }

    impl Procedures {
        fn new() -> Self {
            let mut arena = SpsArena::default();
            let procedure = arena.admin.fresh_def();
            Self { arena, procedure }
        }

        fn call_with(&mut self, stack: StackId) -> CompuId {
            CallProc { procedure: self.procedure, stack }.build(&mut self.arena, None)
        }

        fn call(&mut self) -> CompuId {
            let stack = StackVar.build(&mut self.arena, None);
            self.call_with(stack)
        }

        fn returns_unit(&mut self) -> CompuId {
            let stack = StackVar.build(&mut self.arena, None);
            let value = Triv.build(&mut self.arena, None);
            SReturn { stack, value }.build(&mut self.arena, None)
        }

        fn bind_with(&mut self, recursive: bool, body: CompuId, tail: CompuId) -> CompuId {
            LetProc { procedure: self.procedure, recursive, stack: StackVar, body, tail }
                .build(&mut self.arena, None)
        }

        fn bind(&mut self, body: CompuId, tail: CompuId) -> CompuId {
            self.bind_with(false, body, tail)
        }

        fn check(self, root: CompuId, scheme: SpsScheme) -> Result<(), FragmentError> {
            FragmentProgram::try_new(SpsProgram::new(self.arena, root), scheme)
                .map(drop)
                .map_err(|errors| errors.into_iter().next().unwrap())
        }
    }

    #[test]
    fn procedures_are_called_in_their_tail_including_under_continuations() {
        let mut procedures = Procedures::new();
        let resumed = procedures.call();
        let binder: VPatId = Triv.build(&mut procedures.arena, None);
        let kont = Kont { binder, body: resumed }.build(&mut procedures.arena, None);
        let tail = procedures.call_with(kont);
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));
    }

    #[test]
    fn recursive_procedures_accept_self_calls_in_their_body() {
        let mut procedures = Procedures::new();
        let recursive = procedures.call();
        let tail = procedures.call();
        let root = procedures.bind_with(true, recursive, tail);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));
    }

    #[test]
    fn procedures_reject_calls_outside_their_tail() {
        let mut procedures = Procedures::new();
        let recursive = procedures.call();
        let tail = procedures.call();
        let root = procedures.bind(recursive, tail);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureOutOfScope { compu: recursive, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));

        let mut procedures = Procedures::new();
        let root = procedures.call();
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureOutOfScope { compu: root, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));
    }

    #[test]
    fn closed_procedures_accept_calls_under_closures_and_fixed_points() {
        // Direct closed procedure under a closure.
        let mut procedures = Procedures::new();
        let call = procedures.call();
        let value = Closure { stack: StackVar, body: call }.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SReturn { stack, value }.build(&mut procedures.arena, None);
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));

        // Direct closed procedure under a fixed point.
        let mut procedures = Procedures::new();
        let call = procedures.call();
        let param = procedures.arena.admin.fresh_def();
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SFix { param, stack, body: call }.build(&mut procedures.arena, None);
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));

        // Transitive closed chain: outer `q` is closed, `p` calls `q`, closure calls `p`.
        let mut procedures = Procedures::new();
        let q = procedures.arena.admin.fresh_def();
        let p_body = {
            let stack = StackVar.build(&mut procedures.arena, None);
            CallProc { procedure: q, stack }.build(&mut procedures.arena, None)
        };
        let call_p = procedures.call();
        let value = Closure { stack: StackVar, body: call_p }.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SReturn { stack, value }.build(&mut procedures.arena, None);
        let bind_p = procedures.bind(p_body, tail);
        let q_body = procedures.returns_unit();
        let root =
            LetProc { procedure: q, recursive: false, stack: StackVar, body: q_body, tail: bind_p }
                .build(&mut procedures.arena, None);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));

        // Recursive closed procedure called from a closure inside its own body.
        let mut procedures = Procedures::new();
        let self_call = procedures.call();
        let thunk = Closure { stack: StackVar, body: self_call }.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let body = SReturn { stack, value: thunk }.build(&mut procedures.arena, None);
        let tail = procedures.call();
        let root = procedures.bind_with(true, body, tail);
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Ok(()));
    }

    #[test]
    fn open_procedures_reject_calls_under_closures_and_fixed_points() {
        // Open procedure (reads outer value `y`) called under a closure.
        let mut procedures = Procedures::new();
        let y = procedures.arena.admin.fresh_def();
        let y_val: ValueId = y.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let body = SReturn { stack, value: y_val }.build(&mut procedures.arena, None);
        let call = procedures.call();
        let value = Closure { stack: StackVar, body: call }.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SReturn { stack, value }.build(&mut procedures.arena, None);
        let bound = procedures.bind(body, tail);
        let y_pat: VPatId = y.build(&mut procedures.arena, None);
        let unit = Triv.build(&mut procedures.arena, None);
        let root =
            Let { binder: y_pat, bindee: unit, tail: bound }.build(&mut procedures.arena, None);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureUnderClosure { compu: call, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));

        // Open procedure called under a fixed point.
        let mut procedures = Procedures::new();
        let y = procedures.arena.admin.fresh_def();
        let y_val: ValueId = y.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let body = SReturn { stack, value: y_val }.build(&mut procedures.arena, None);
        let call = procedures.call();
        let param = procedures.arena.admin.fresh_def();
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SFix { param, stack, body: call }.build(&mut procedures.arena, None);
        let bound = procedures.bind(body, tail);
        let y_pat: VPatId = y.build(&mut procedures.arena, None);
        let unit = Triv.build(&mut procedures.arena, None);
        let root =
            Let { binder: y_pat, bindee: unit, tail: bound }.build(&mut procedures.arena, None);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureUnderClosure { compu: call, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));

        // Transitively open procedure (`p` calls open `q`) rejected under a closure.
        let mut procedures = Procedures::new();
        let y = procedures.arena.admin.fresh_def();
        let q = procedures.arena.admin.fresh_def();
        let y_val: ValueId = y.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let q_body = SReturn { stack, value: y_val }.build(&mut procedures.arena, None);
        let p_body = {
            let stack = StackVar.build(&mut procedures.arena, None);
            CallProc { procedure: q, stack }.build(&mut procedures.arena, None)
        };
        let call_p = procedures.call();
        let value = Closure { stack: StackVar, body: call_p }.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SReturn { stack, value }.build(&mut procedures.arena, None);
        let bind_p = procedures.bind(p_body, tail);
        let bind_q =
            LetProc { procedure: q, recursive: false, stack: StackVar, body: q_body, tail: bind_p }
                .build(&mut procedures.arena, None);
        let y_pat: VPatId = y.build(&mut procedures.arena, None);
        let unit = Triv.build(&mut procedures.arena, None);
        let root =
            Let { binder: y_pat, bindee: unit, tail: bind_q }.build(&mut procedures.arena, None);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureUnderClosure { compu: call_p, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));

        // Recursive open procedure calling itself under a closure in its own body is rejected.
        let mut procedures = Procedures::new();
        let y = procedures.arena.admin.fresh_def();
        let self_call = procedures.call();
        let thunk = Closure { stack: StackVar, body: self_call }.build(&mut procedures.arena, None);
        let y_val: ValueId = y.build(&mut procedures.arena, None);
        let pair = VCons::new(vec![y_val, thunk], ProductLayout { arity: 2 })
            .build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let body = SReturn { stack, value: pair }.build(&mut procedures.arena, None);
        let tail = procedures.call();
        let bound = procedures.bind_with(true, body, tail);
        let y_pat: VPatId = y.build(&mut procedures.arena, None);
        let unit = Triv.build(&mut procedures.arena, None);
        let root =
            Let { binder: y_pat, bindee: unit, tail: bound }.build(&mut procedures.arena, None);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureUnderClosure { compu: self_call, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));
    }

    #[test]
    fn procedures_are_not_values() {
        let mut procedures = Procedures::new();
        let value = procedures.procedure.build(&mut procedures.arena, None);
        let stack = StackVar.build(&mut procedures.arena, None);
        let tail = SReturn { stack, value }.build(&mut procedures.arena, None);
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        let procedure = procedures.procedure;
        let error = FragmentError::ProcedureAsValue { value, procedure };
        assert_eq!(procedures.check(root, SpsScheme::BranchJoin), Err(error));
    }

    #[test]
    fn full_requires_a_procedure_call_to_receive_the_ambient_stack() {
        let mut procedures = Procedures::new();
        let tail = procedures.call();
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        assert_eq!(procedures.check(root, SpsScheme::Full), Ok(()));

        let mut procedures = Procedures::new();
        let argument: ValueId = Triv.build(&mut procedures.arena, None);
        let ambient: StackId = StackVar.build(&mut procedures.arena, None);
        let stack = Cons(argument, ambient).build(&mut procedures.arena, None);
        let tail = procedures.call_with(stack);
        let body = procedures.returns_unit();
        let root = procedures.bind(body, tail);
        let error = PlacementError::NonAmbientConsumer;
        assert_eq!(
            procedures.check(root, SpsScheme::Full),
            Err(FragmentError::Placement { compu: tail, error })
        );
    }

    #[test]
    fn branch_join_rejects_implicit_arena_sharing() {
        let mut fixture = Fixture::new();
        let value = Triv.build(&mut fixture.arena, None);
        let pair = VCons::new(vec![value, value], ProductLayout { arity: 2 })
            .build(&mut fixture.arena, None);
        let stack = StackVar.build(&mut fixture.arena, None);
        let root = SReturn { stack, value: pair }.build(&mut fixture.arena, None);
        let program = SpsProgram::new(fixture.arena, root);

        assert_eq!(
            FragmentProgram::try_new(program, SpsScheme::BranchJoin).unwrap_err(),
            FragmentError::SharedValue { value }.into()
        );
    }
}
