//! Running the programs of a trace.
//!
//! A trace is made while its author still types, so a program runs for a moment only, and it cannot
//! leave the interpreter: it gets no files, no raw memory, and no foreign code.

use crate::event::{Ending, Evaluation};
use std::{
    io::{self, Write},
    panic::{AssertUnwindSafe, catch_unwind},
};
use zydeco_dynamics::{
    ProgKont, Runtime,
    host::{Host, HostAccess, Limits, Usage},
    stack::{Executable, StackRuntime},
    syntax::RuntimeError,
};
use zydeco_ir::{BuiltinPackagePlan, CoreProgram};

const LIMITS: Limits = Limits { steps: 200_000, cells: 1_000_000 };

/// The start of what a program writes.
#[derive(Default)]
struct Output {
    bytes: Vec<u8>,
    truncated: bool,
}

impl Output {
    const LIMIT: usize = 64 * 1024;

    /// The program writes text, but the limit can fall inside a character.
    fn into_text(mut self) -> String {
        if let Err(error) = str::from_utf8(&self.bytes) {
            self.bytes.truncate(error.valid_up_to());
        }
        String::from_utf8(self.bytes).expect("the rest is text")
    }
}

impl Write for Output {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        let room = Self::LIMIT - self.bytes.len();
        self.bytes.extend_from_slice(&bytes[..bytes.len().min(room)]);
        self.truncated |= bytes.len() > room;
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

impl Evaluation {
    pub(crate) fn core(program: &CoreProgram, builtin: &BuiltinPackagePlan) -> Self {
        Self::on(|host| {
            let packages = std::slice::from_ref(builtin);
            let mut runtime = Runtime::with_host(host, program).with_packages(packages);
            (Ending::of(|| runtime.run()), runtime.host.usage())
        })
    }

    pub(crate) fn stack<P: Executable>(nodes: &P::Nodes, root: P::CompuId) -> Self {
        Self::on(|host| {
            let mut runtime = StackRuntime::<P>::new(host, nodes, root);
            (Ending::of(|| runtime.run()), runtime.host.usage())
        })
    }

    fn on(run: impl FnOnce(Host<'_>) -> (Ending, Usage)) -> Self {
        let (mut input, mut output, mut errors) = (io::empty(), Output::default(), io::sink());
        let host = Host::new(&mut input, &mut output, &mut errors, &[])
            .with_access(HostAccess::Isolated)
            .with_limits(LIMITS)
            // Every program of a trace has to draw the same random numbers.
            .with_seed(1);
        let (outcome, Usage { steps, cells }) = run(host);
        let truncated = output.truncated;
        Self { outcome, output: output.into_text(), truncated, steps, cells }
    }
}

impl Ending {
    /// How a run ends. Release builds do not check what a pass returns, so a mistake in a pass can
    /// first show when the interpreter meets a program that makes no sense.
    fn of<T>(run: impl FnOnce() -> ProgKont<T>) -> Self {
        let end = match catch_unwind(AssertUnwindSafe(run)) {
            | Ok(end) => end,
            | Err(panic) => {
                let message = panic.downcast_ref::<String>().map(String::as_str);
                let message = message.or_else(|| panic.downcast_ref::<&str>().copied());
                let message = message.unwrap_or("the interpreter panicked");
                return Self::Error(format!("malformed program: {message}"));
            }
        };
        match end {
            | ProgKont::ExitCode(code) => Self::Exit(code),
            | ProgKont::Error(RuntimeError::Exhausted(resource)) => {
                Self::Exhausted(resource.to_string())
            }
            | ProgKont::Error(RuntimeError::RefusedHost(op)) => Self::Refused(op.to_string()),
            | ProgKont::Error(RuntimeError::RefusedForeign(symbol)) => {
                Self::Refused(symbol.to_string())
            }
            | ProgKont::Error(error) => Self::Error(error.to_string()),
            | ProgKont::Ret(_) => Self::Error("malformed program: it returned".to_owned()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use zydeco_stackir::high::syntax::*;

    #[test]
    fn a_program_that_makes_no_sense_ends_with_an_error() {
        let mut nodes = SpsInnerArena::default();
        let value = nodes.values.alloc(Value::Literal(Literal::Integer(1.into())));
        let stack = nodes.stacks.alloc(Stack::Var(StackVar));
        // One calls a number, and the other returns it to nobody.
        let calls = CompuExt::Force(SForce { thunk: value, stack });
        let returns = CompuExt::Ret(SReturn { stack, value });
        for program in [calls, returns] {
            let root = nodes.compus.alloc(program.into());
            let run = Evaluation::stack::<Sps>(&nodes, root);
            let Ending::Error(message) = run.outcome else { panic!("{:?}", run.outcome) };
            assert!(message.starts_with("malformed program: "), "{message}");
            assert_eq!(run.steps, 1);
        }
    }
}
