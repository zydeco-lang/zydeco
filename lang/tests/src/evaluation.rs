//! The reference interpreter and the stack machine on one program.

use zydeco_cli::SpsSelection;
use zydeco_dynamics::{
    ProgKont, Runtime,
    host::Host,
    stack::{Executable, StackRuntime},
};
use zydeco_foundation::pass::CompilerPass;
use zydeco_session::ExecutableProgram;
use zydeco_stackir::{RootLowerer, SpsLowConverter, high::syntax::Sps, low::syntax::SpsLow};

/// How a program ended, and everything it wrote until then.
#[derive(Debug, Eq, PartialEq)]
pub struct Evaluation {
    pub end: Result<i32, String>,
    pub output: String,
    pub stderr: String,
}

impl Evaluation {
    fn on<T>(run: impl FnOnce(Host<'_>) -> ProgKont<T>) -> Self {
        let (mut input, mut output, mut stderr) = (std::io::empty(), Vec::new(), Vec::new());
        // Every version has to draw the same random numbers.
        let host = Host::new(&mut input, &mut output, &mut stderr, &[]).with_seed(1);
        let end = match run(host) {
            | ProgKont::ExitCode(code) => Ok(code),
            | ProgKont::Error(error) => Err(error.to_string()),
            | ProgKont::Ret(_) => unreachable!("an executable program exits or fails"),
        };
        let [output, stderr] = [output, stderr].map(|text| String::from_utf8(text).unwrap());
        Self { end, output, stderr }
    }

    pub fn core(program: &ExecutableProgram) -> Self {
        let packages = std::slice::from_ref(&program.builtin);
        Self::on(|host| Runtime::with_host(host, &program.core).with_packages(packages).run())
    }

    fn stack<P: Executable>(nodes: &P::Nodes, root: P::CompuId) -> Self {
        Self::on(|host| StackRuntime::<P>::new(host, nodes, root).run())
    }

    /// Require that SPS and SPSLow under a selection behave as this evaluation of the source.
    pub fn assert_preserved(&self, program: &ExecutableProgram, selection: &SpsSelection) {
        let SpsSelection { fragment, plan } = selection;
        let sps = RootLowerer { fragment: *fragment }
            .run_with_builtin(&program.core, Some(&program.builtin));
        let sps = plan.instantiate().run_infallible(sps);
        let high = Self::stack::<Sps>(&sps.as_program().arena().inner, sps.as_program().root());
        assert_eq!(&high, self, "SPS under {fragment}, {plan}");
        let low = SpsLowConverter.run_infallible(sps);
        let low = Self::stack::<SpsLow>(&low.arena().inner, low.root());
        assert_eq!(&low, self, "SPSLow under {fragment}, {plan}");
    }
}
