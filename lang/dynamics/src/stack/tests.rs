use super::*;
use crate::{
    Runtime,
    host::{Limits, Resource, Usage},
};
use zydeco_foundation::pass::CompilerPass;
use zydeco_ir::{
    self as ir, BuiltinPackagePlan, BuiltinPackageValue, CoreArena, CoreProgram, CoreRoot,
};
use zydeco_stackir::{
    RootLowerer, SpsFragment, SpsLowConverter, high::syntax::Sps, low::syntax::SpsLow,
};

/// One core program as each interpreter sees it.
struct Versions {
    limits: Limits,
    program: CoreProgram,
    builtin: Option<BuiltinPackagePlan>,
}

impl Versions {
    /// How the program ends as Core, SPS, and SPSLow, and what it takes.
    fn run(&self) -> [(Result<String, RuntimeError>, Usage); 3] {
        let mut sps = RootLowerer { fragment: SpsFragment::BranchJoin };
        let sps = sps.run_with_builtin(&self.program, self.builtin.as_ref());
        let (nodes, root) = (&sps.as_program().arena().inner, sps.as_program().root());
        let core = self.on(|host| {
            let packages = self.builtin.as_slice();
            let mut runtime = Runtime::with_host(host, &self.program).with_packages(packages);
            (Self::end(runtime.run()), runtime.host.usage())
        });
        let high = self.stack::<Sps>(nodes, root);
        let low = SpsLowConverter.run_infallible(sps);
        [core, high, self.stack::<SpsLow>(&low.arena().inner, low.root())]
    }

    fn stack<P: Executable>(
        &self, nodes: &P::Nodes, root: P::CompuId,
    ) -> (Result<String, RuntimeError>, Usage) {
        self.on(|host| {
            let mut runtime = StackRuntime::<P>::new(host, nodes, root);
            (Self::end(runtime.run()), runtime.host.usage())
        })
    }

    fn on<R>(&self, run: impl FnOnce(Host<'_>) -> R) -> R {
        let (mut input, mut output, mut stderr) = (std::io::empty(), Vec::new(), Vec::new());
        run(Host::new(&mut input, &mut output, &mut stderr, &[]).with_limits(self.limits))
    }

    fn end<T>(end: ProgKont<T>) -> Result<String, RuntimeError> {
        match end {
            | ProgKont::Ret(SemValue::Literal(ref value)) => Ok(format!("{value:?}")),
            | ProgKont::Error(error) => Err(error),
            | ProgKont::Ret(_) | ProgKont::ExitCode(_) => unreachable!("not in these programs"),
        }
    }
}

#[test]
fn an_endless_program_ends_at_the_first_limit() {
    for (steps, cells, first) in
        [(1_000, 100_000, Resource::Steps), (100_000, 1_000, Resource::Cells)]
    {
        // fix loop => do _ <- ret 1; ! loop
        let mut arena = CoreArena::default();
        let param = arena.vars.alloc(VarName::new("loop"));
        let again = arena.values.alloc(ir::Value::Var(param));
        let tail = arena.compus.alloc(ir::Computation::Force(Force(again)));
        let one = arena.values.alloc(ir::Value::Lit(Literal::Integer(1.into())));
        let bindee = arena.compus.alloc(ir::Computation::Ret(Return(one)));
        let binder = arena.vpats.alloc(ir::ValuePattern::Hole(Hole));
        let body = arena.compus.alloc(ir::Computation::Do(Bind { binder, bindee, tail }));
        let root = arena.compus.alloc(ir::Computation::Fix { param, body });
        let program = CoreProgram::new(arena, CoreRoot::Compu(root));
        let limits = Limits { steps, cells };
        for (end, usage) in (Versions { limits, program, builtin: None }).run() {
            let Err(RuntimeError::Exhausted(found)) = end else { panic!("{end:?}") };
            assert_eq!(found, first);
            assert_eq!(usage.steps == steps, first == Resource::Steps);
        }
    }
}

#[test]
fn cells_count_the_same_things_in_core_and_sps() {
    // fn _ =>
    //   do items <- ret (1, @(intrinsic(int/add)), @(extern(…)));
    //   ! { fn (first, _, _) => ret first } items
    let mut arena = CoreArena::default();
    let [items, first] = ["items", "first"].map(|name| arena.vars.alloc(VarName::new(name)));
    let add = IntrinsicOp::Integer(IntegerType::Int, IntegerIntrinsicOp::Add);
    let extern_function = CheckedImport::C(ForeignImport {
        target: ForeignTarget {
            abi: ForeignAbi::C,
            library: ForeignLibraryName::parse("library").unwrap(),
            symbol: ForeignSymbolName::parse("function").unwrap(),
        },
        signature: ForeignSignature::new(Vec::new(), ForeignResult::Unit).unwrap(),
    });
    let values = [
        ir::Value::Lit(Literal::Integer(1.into())),
        ir::Value::IntrinsicOp(add),
        ir::Value::Foreign(extern_function),
    ];
    let values = values.map(|value| arena.values.alloc(value));
    let values = arena.values.alloc(ir::Value::VCons(VCons::new(values.to_vec())));
    let bindee = arena.compus.alloc(ir::Computation::Ret(Return(values)));
    let result = arena.values.alloc(ir::Value::Var(first));
    let body = arena.compus.alloc(ir::Computation::Ret(Return(result)));
    let hole = || ir::ValuePattern::Hole(Hole);
    let fields = [ir::ValuePattern::Var(first), hole(), hole()];
    let fields = fields.map(|field| arena.vpats.alloc(field));
    let binder = arena.vpats.alloc(ir::ValuePattern::VCons(VCons::new(fields.to_vec())));
    let body = arena.compus.alloc(ir::Computation::VAbs(Abs(binder, body)));
    let function = arena.values.alloc(ir::Value::Thunk(Thunk(body)));
    let function = arena.compus.alloc(ir::Computation::Force(Force(function)));
    let argument = arena.values.alloc(ir::Value::Var(items));
    let tail = arena.compus.alloc(ir::Computation::VApp(App(function, argument)));
    let binder = arena.vpats.alloc(ir::ValuePattern::Var(items));
    let body = arena.compus.alloc(ir::Computation::Do(Bind { binder, bindee, tail }));
    let host = arena.vpats.alloc(hole());
    let root = arena.compus.alloc(ir::Computation::VAbs(Abs(host, body)));
    let program = CoreProgram::new(arena, CoreRoot::Compu(root));
    let operation = BuiltinPackageValue::Operation(BuiltinValueRole::ArgAt);
    let value = BuiltinPackageValue::Product(vec![operation, BuiltinPackageValue::Unit]);
    let builtin = Some(BuiltinPackagePlan { value });
    let [core, high, low] = Versions { limits: Limits::default(), program, builtin }.run();
    for (end, _) in [&core, &high, &low] {
        assert_eq!(end.as_deref().ok(), Some("Integer(1)"), "{end:?}");
    }
    // The host passes a closure in a product of two as an argument. The program makes a continuation,
    // two closures in a product of three, and a function with an argument, and it binds two variables.
    assert_eq!([core.1.cells, high.1.cells], [4 + 1 + 5 + 2 + 2; 2]);
}
