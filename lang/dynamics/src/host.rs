use crate::{
    builtin::{BuiltinFailure, BuiltinRuntime},
    foreign::ForeignRuntime,
    syntax::{HostAction, RuntimeError, SemValue},
};
use std::{
    collections::BTreeMap,
    io::{self, BufRead, Write},
    path::PathBuf,
    sync::Arc,
};
pub(crate) use zydeco_abi::HostIoErrorKind;
pub use zydeco_host::io::{HostIoError, HostIoRuntime, ReaderHandle, WriterHandle};
use zydeco_host::random::{self, RandomSequence};
use zydeco_machine::memory::{Address, MemoryError, RetainedMemory};
use zydeco_syntax::{ForeignImport, ForeignLibraryName, HostOp, IntrinsicOp};

/// What a program may reach besides its arguments and standard streams.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub enum HostAccess {
    /// Everything that the user who runs it may reach.
    #[default]
    Full,
    /// No files, no raw memory, and no foreign code.
    Isolated,
}

/// Bounds of one evaluation. The default sets none.
#[derive(Clone, Copy, Debug)]
pub struct Limits {
    pub steps: u64,
    pub cells: u64,
}

impl Default for Limits {
    fn default() -> Self {
        Self { steps: u64::MAX, cells: u64::MAX }
    }
}

/// What one evaluation took, by the same rule in every language that it can run in.
#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct Usage {
    /// Computations entered. The values in one, and the host operation it calls, belong to its step.
    pub steps: u64,
    /// Closures, constructors, product items, and stack frames made, and variables that a pattern
    /// binds, whether or not they are still in use. What a closure captures is shared, so it counts
    /// only where the program copies it.
    /// Bytes that a step reads to check whether they are text count too, each
    /// [`BYTES_PER_CELL`](Self::BYTES_PER_CELL) of them as one cell.
    pub cells: u64,
}

impl Usage {
    pub const BYTES_PER_CELL: usize = 64;
}

/// The bound that ended an evaluation.
#[derive(Clone, Copy, Debug, Eq, PartialEq, derive_more::Display)]
pub enum Resource {
    #[display("steps")]
    Steps,
    #[display("cells")]
    Cells,
}

/// The surroundings of one evaluation, whichever language the program is in: its streams and
/// arguments, what it may reach, and how much it may take.
pub struct Host<'rt> {
    input: &'rt mut dyn BufRead,
    output: &'rt mut dyn Write,
    stderr: &'rt mut dyn Write,
    args: &'rt [String],
    access: HostAccess,
    limits: Limits,
    usage: Usage,
    resources: HostRuntime,
    foreign: ForeignRuntime,
}

impl<'rt> Host<'rt> {
    pub fn new(
        input: &'rt mut dyn BufRead, output: &'rt mut dyn Write, stderr: &'rt mut dyn Write,
        args: &'rt [String],
    ) -> Self {
        Self {
            input,
            output,
            stderr,
            args,
            access: HostAccess::default(),
            limits: Limits::default(),
            usage: Usage::default(),
            resources: HostRuntime::new(),
            foreign: ForeignRuntime::new(),
        }
    }

    pub fn with_access(self, access: HostAccess) -> Self {
        Self { access, ..self }
    }

    pub fn with_limits(self, limits: Limits) -> Self {
        Self { limits, ..self }
    }

    /// Draw random numbers from the sequence of a seed instead of the system.
    pub fn with_seed(mut self, seed: u64) -> Self {
        self.resources.random = Some(RandomSequence(seed));
        self
    }

    /// Resolve explicit logical library identities to exact, preflighted artifact paths.
    pub fn with_foreign_libraries(mut self, paths: BTreeMap<ForeignLibraryName, PathBuf>) -> Self {
        self.foreign = self.foreign.with_paths(paths);
        self
    }

    /// What the evaluation has taken so far.
    pub fn usage(&self) -> Usage {
        self.usage
    }

    /// Count the entry of one computation, unless a bound is reached before it.
    pub(crate) fn step(&mut self) -> Result<(), RuntimeError> {
        if self.usage.steps >= self.limits.steps {
            return Err(RuntimeError::Exhausted(Resource::Steps));
        }
        if self.usage.cells > self.limits.cells {
            return Err(RuntimeError::Exhausted(Resource::Cells));
        }
        self.usage.steps += 1;
        Ok(())
    }

    pub(crate) fn allocate(&mut self, cells: usize) {
        self.usage.cells += cells as u64;
    }

    /// Run a host operation. A refused one has no effect.
    pub(crate) fn call<T: Clone>(
        &mut self, op: HostOp, args: Vec<SemValue<T>>,
    ) -> Result<HostAction<T>, BuiltinFailure> {
        if self.access == HostAccess::Isolated && op.leaves_program() {
            return Err(BuiltinFailure::Runtime(RuntimeError::RefusedHost(op)));
        }
        if op == IntrinsicOp::ByteArrayToString.into()
            && let [SemValue::Host(HostValue::ByteArray(bytes)), ..] = &args[..]
        {
            self.allocate(bytes.len() / Usage::BYTES_PER_CELL);
        }
        let Self { input, output, stderr, args: argv, resources, .. } = self;
        BuiltinRuntime::invoke(op, args, *input, *output, *stderr, argv, resources)
    }

    pub(crate) fn call_foreign<T>(
        &mut self, import: &ForeignImport, args: Vec<SemValue<T>>,
    ) -> Result<SemValue<T>, RuntimeError> {
        match self.access {
            | HostAccess::Full => Ok(self.foreign.invoke(import, args)?),
            | HostAccess::Isolated => {
                Err(RuntimeError::RefusedForeign(import.target.symbol.clone()))
            }
        }
    }
}

/// Opaque values whose representation belongs to the interpreter runtime.
#[derive(Clone, Debug)]
pub enum HostValue {
    Address(Address),
    ByteArray(Arc<[u8]>),
    Reader(ReaderHandle),
    Writer(WriterHandle),
}

/// File resources owned by one interpreter invocation.
#[derive(Debug)]
pub struct HostRuntime {
    pub(crate) memory: RetainedMemory,
    pub(crate) io: HostIoRuntime,
    /// Replaces the random numbers of the system.
    random: Option<RandomSequence>,
}

impl HostRuntime {
    pub(crate) fn new() -> Self {
        Self { memory: RetainedMemory::default(), io: HostIoRuntime::new(), random: None }
    }

    pub(crate) fn random_int(&mut self) -> io::Result<i64> {
        match &mut self.random {
            | None => random::random_signed_int(),
            | Some(sequence) => Ok(sequence.next_signed_int()),
        }
    }

    pub(crate) fn import_memory(&mut self, bytes: &[u8]) -> io::Result<Address> {
        self.memory.import(bytes).map_err(HostIoError::memory)
    }

    pub(crate) fn write_memory(
        &mut self, writer: WriterHandle, address: Address, length: i64, output: &mut dyn io::Write,
        stderr: &mut dyn io::Write,
    ) -> io::Result<()> {
        let length =
            usize::try_from(length).map_err(|_| HostIoError::memory(MemoryError::InvalidLayout))?;
        let bytes = unsafe { address.bytes(length) };
        self.io.write_with(writer, output, stderr, |stream| stream.write_all(bytes))
    }

    pub(crate) fn open_reader(&mut self, path: &str) -> io::Result<ReaderHandle> {
        self.io.open_reader(path)
    }

    pub(crate) fn create_writer(&mut self, path: &str) -> io::Result<WriterHandle> {
        self.io.create_writer(path)
    }

    pub(crate) fn append_writer(&mut self, path: &str) -> io::Result<WriterHandle> {
        self.io.append_writer(path)
    }

    pub(crate) fn close_reader(&mut self, handle: ReaderHandle) -> io::Result<()> {
        self.io.close_reader(handle)
    }

    pub(crate) fn close_writer(
        &mut self, handle: WriterHandle, output: &mut dyn io::Write, stderr: &mut dyn io::Write,
    ) -> io::Result<()> {
        self.io.close_writer_with(handle, output, stderr)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::syntax::ThunkBody;
    use std::rc::Rc;
    use zydeco_syntax::{
        BuiltinValueRole as Role, ForeignAbi, ForeignResult, ForeignSignature, ForeignSymbolName,
        ForeignTarget,
    };

    /// The operations get no arguments, so one that ran would panic. The library is nowhere, so
    /// looking for it would be another error.
    #[test]
    fn an_isolated_host_refuses_files_addresses_and_libraries_before_they_act() {
        let (mut input, mut output, mut stderr) = (io::empty(), Vec::new(), Vec::new());
        let mut host =
            Host::new(&mut input, &mut output, &mut stderr, &[]).with_access(HostAccess::Isolated);
        for role in [Role::FsOpenReader, Role::MemoryNull, Role::IoReadAll, Role::IoWriteAll] {
            let result = host.call::<Rc<ThunkBody>>(role.into(), Vec::new());
            let Err(BuiltinFailure::Runtime(RuntimeError::RefusedHost(refused))) = result else {
                panic!("{role} was not refused")
            };
            assert_eq!(refused, role.into());
        }
        let target = ForeignTarget {
            abi: ForeignAbi::C,
            library: ForeignLibraryName::parse("nowhere").unwrap(),
            symbol: ForeignSymbolName::parse("function").unwrap(),
        };
        let signature = ForeignSignature::new(Vec::new(), ForeignResult::Unit).unwrap();
        let import = ForeignImport { target, signature };
        let result = host.call_foreign::<Rc<ThunkBody>>(&import, Vec::new());
        let Err(RuntimeError::RefusedForeign(refused)) = result else { panic!("{result:?}") };
        assert_eq!(refused, import.target.symbol);
    }
}
