use crate::{
    host::{HostIoErrorKind, HostRuntime, HostValue, ReaderHandle, WriterHandle},
    syntax::*,
};
use std::io::{self, BufRead, Write};
use zydeco_host::{io::LineInput, string as host_str};

type ZValue<T> = SemValue<T>;
/// An operation that acts, or the exit code of one that ends the program.
type HostResult<T, E = i32> = Result<HostAction<T>, E>;

fn ret<T: Clone, E>(value: ZValue<T>) -> HostResult<T, E> {
    Ok(HostAction::Return(value))
}

fn resume<T: Clone, E>(
    continuation: &ZValue<T>, arguments: impl Into<Vec<ZValue<T>>>,
) -> HostResult<T, E> {
    Ok(HostAction::Resume { continuation: continuation.clone(), arguments: arguments.into() })
}

pub(crate) struct Branch;

impl Branch {
    fn select<T: Clone>(
        condition: bool, when_true: &ZValue<T>, when_false: &ZValue<T>,
    ) -> HostResult<T> {
        let selected = if condition { when_true } else { when_false };
        resume(selected, [])
    }

    /// Select one continuation using the same typed semantics as constant folding.
    pub(crate) fn scalar<T: Clone>(operation: ComparisonOp, args: Vec<ZValue<T>>) -> HostResult<T> {
        let [
            ZValue::Literal(first),
            ZValue::Literal(second),
            when_true @ ZValue::Thunk(_),
            when_false @ ZValue::Thunk(_),
        ] = args.as_slice()
        else {
            unreachable!("checked comparison arguments")
        };
        let condition = operation
            .evaluate(&[first.clone(), second.clone()])
            .expect("checked comparison operand types");
        Self::select(condition, when_true, when_false)
    }
}

pub fn integer_to_string<T: Clone>(
    integer_type: IntegerType, args: Vec<ZValue<T>>,
) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::Integer(value))]
            if value.integer_type() == Some(integer_type) =>
        {
            ret(Literal::String(value.to_string().into()).into())
        }
        | _ => unreachable!("type-checked integer rendering received a mismatched value"),
    }
}

/// Convert a floating-point literal to its shortest round-trippable decimal form.
pub fn float_to_string<T: Clone>(float_type: FloatType, args: Vec<ZValue<T>>) -> HostResult<T> {
    let rendered = match (float_type, args.as_slice()) {
        | (FloatType::Float32, [ZValue::Literal(Literal::Float(FloatLiteral::Float32(bits)))]) => {
            f32::from_bits(*bits).to_string()
        }
        | (FloatType::Float64, [ZValue::Literal(Literal::Float(FloatLiteral::Float64(bits)))]) => {
            f64::from_bits(*bits).to_string()
        }
        | _ => unreachable!("type-checked float rendering received a mismatched value"),
    };
    ret(Literal::String(rendered.into()).into())
}

// /* Strings */
/// Return the number of bytes in a string's UTF-8 encoding.
pub fn str_byte_length<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::String(string))] => {
            ret(Literal::Integer((string.byte_len() as i64).into()).into())
        }
        | _ => unreachable!(""),
    }
}

struct OptionalValueBranch;

impl OptionalValueBranch {
    fn select<T: Clone>(
        value: Option<ZValue<T>>, when_none: &ZValue<T>, when_some: &ZValue<T>,
    ) -> HostResult<T> {
        match value {
            | None => resume(when_none, []),
            | Some(value) => resume(when_some, vec![value]),
        }
    }
}

pub(crate) struct ByteArray;

impl ByteArray {
    pub(crate) fn from_string<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
        let [ZValue::Literal(Literal::String(text))] = args.as_slice() else {
            unreachable!("checked String as_byte_array arguments")
        };
        ret(HostValue::ByteArray(text.shared_bytes()).into())
    }

    pub(crate) fn to_string<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
        let [
            ZValue::Host(HostValue::ByteArray(bytes)),
            when_none @ ZValue::Thunk(_),
            when_some @ ZValue::Thunk(_),
        ] = args.as_slice()
        else {
            unreachable!("checked ByteArray to_string arguments")
        };
        let text = Utf8String::try_from(bytes.clone()).ok().map(|s| Literal::String(s).into());
        OptionalValueBranch::select(text, when_none, when_some)
    }

    pub(crate) fn length<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
        let [ZValue::Host(HostValue::ByteArray(bytes))] = args.as_slice() else {
            unreachable!("checked ByteArray length arguments")
        };
        ret(Literal::Integer(IntegerLiteral::Int(bytes.len() as i64)).into())
    }

    pub(crate) fn get<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
        let [
            ZValue::Host(HostValue::ByteArray(bytes)),
            ZValue::Literal(Literal::Integer(IntegerLiteral::Int(index))),
            when_none @ ZValue::Thunk(_),
            when_some @ ZValue::Thunk(_),
        ] = args.as_slice()
        else {
            unreachable!("checked ByteArray get arguments")
        };
        let byte = zydeco_host::bytes::byte_at(bytes, *index)
            .map(|byte| Literal::Integer(IntegerLiteral::UInt8(byte)).into());
        OptionalValueBranch::select(byte, when_none, when_some)
    }
}

/// Convert a character literal to its integer codepoint.
pub fn char_codepoint<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::Char(a))] => {
            ret(Literal::Integer((*a as u32 as i64).into()).into())
        }
        | _ => unreachable!(""),
    }
}

/// Validate an integer as a Unicode scalar value and select a continuation.
pub fn char_from_codepoint_branch<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Literal(Literal::Integer(IntegerLiteral::Int(codepoint))),
            when_none @ ZValue::Thunk(_),
            when_some @ ZValue::Thunk(_),
        ] => {
            let character = host_str::char_from_codepoint(*codepoint)
                .map(|character| Literal::Char(character).into());
            OptionalValueBranch::select(character, when_none, when_some)
        }
        | _ => unreachable!(""),
    }
}

// /* IO */
struct HostContinuation;

impl HostContinuation {
    fn memory<T: Clone>(
        host: &mut HostRuntime, bytes: Vec<u8>, error: &ZValue<T>, success: &ZValue<T>,
    ) -> HostResult<T> {
        match host.import_memory(&bytes) {
            | Ok(access) => Ok(crate::memory::MemoryRuntime::resume(
                success,
                [
                    HostValue::Address(access).into(),
                    crate::memory::MemoryRuntime::int_value(bytes.len() as i64),
                ],
            )),
            | Err(fault) => Self::io_error(error, fault),
        }
    }

    fn force<T: Clone>(continuation: &ZValue<T>) -> HostAction<T> {
        HostAction::Resume { continuation: continuation.clone(), arguments: Vec::new() }
    }

    fn one<T: Clone>(continuation: &ZValue<T>, argument: ZValue<T>) -> HostAction<T> {
        HostAction::Resume { continuation: continuation.clone(), arguments: vec![argument] }
    }

    fn two<T: Clone>(
        continuation: &ZValue<T>, first: ZValue<T>, second: ZValue<T>,
    ) -> HostAction<T> {
        HostAction::Resume { continuation: continuation.clone(), arguments: vec![first, second] }
    }

    fn io_error<T: Clone>(continuation: &ZValue<T>, error: io::Error) -> HostResult<T> {
        let kind = Literal::Integer((HostIoErrorKind::from_io_error(&error) as i64).into()).into();
        let message = Literal::String(error.to_string().into()).into();
        Ok(Self::two(continuation, kind, message))
    }
}

/// Return the interpreter's injected standard-input capability.
pub fn stdin<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [] => ret(HostValue::Reader(ReaderHandle::STDIN).into()),
        | _ => unreachable!(""),
    }
}

/// Return the interpreter's injected standard-output capability.
pub fn stdout<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [] => ret(HostValue::Writer(WriterHandle::STDOUT).into()),
        | _ => unreachable!(""),
    }
}

/// Return the interpreter's injected standard-error capability.
pub fn stderr<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [] => ret(HostValue::Writer(WriterHandle::STDERR).into()),
        | _ => unreachable!(""),
    }
}

/// Read at most the requested number of bytes from a capability.
pub fn io_read<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Reader(reader)),
            ZValue::Literal(Literal::Integer(IntegerLiteral::Int(count))),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => {
            match host.io.read_with(*reader, input, |reader| LineInput::read_up_to(reader, *count))
            {
                | Ok(bytes) => HostContinuation::memory(host, bytes, when_error, when_success),
                | Err(error) => HostContinuation::io_error(when_error, error),
            }
        }
        | _ => unreachable!(""),
    }
}

/// Read one byte line, distinguishing EOF from failure.
pub fn io_read_line<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Reader(reader)),
            when_error @ ZValue::Thunk(_),
            when_eof @ ZValue::Thunk(_),
            when_line @ ZValue::Thunk(_),
        ] => match host.io.read_with(*reader, input, LineInput::read_line_bytes) {
            | Ok((0, _)) => Ok(HostContinuation::force(when_eof)),
            | Ok((_, bytes)) => HostContinuation::memory(host, bytes, when_error, when_line),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

/// Read all remaining bytes from a capability.
pub fn io_read_all<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Reader(reader)),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => match host.io.read_with(*reader, input, LineInput::read_all) {
            | Ok(bytes) => HostContinuation::memory(host, bytes, when_error, when_success),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

/// Write an entire byte buffer to a capability.
pub fn io_write_all<T: Clone>(
    args: Vec<ZValue<T>>, output: &mut dyn Write, stderr: &mut dyn Write, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Writer(writer)),
            ZValue::Host(HostValue::Address(address)),
            ZValue::Literal(Literal::Integer(IntegerLiteral::Int(length))),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => match host.write_memory(*writer, *address, *length, output, stderr) {
            | Ok(()) => Ok(HostContinuation::force(when_success)),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

/// Flush buffered data through a writable capability.
pub fn io_flush<T: Clone>(
    args: Vec<ZValue<T>>, output: &mut dyn Write, stderr: &mut dyn Write, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Writer(writer)),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => match host.io.write_with(*writer, output, stderr, |writer| writer.flush()) {
            | Ok(()) => Ok(HostContinuation::force(when_success)),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

/// Close a readable capability, preserving standard input as a process resource.
pub fn io_close_reader<T: Clone>(args: Vec<ZValue<T>>, host: &mut HostRuntime) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Reader(reader)),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => match host.close_reader(*reader) {
            | Ok(()) => Ok(HostContinuation::force(when_success)),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

/// Close a writable capability after flushing it.
pub fn io_close_writer<T: Clone>(
    args: Vec<ZValue<T>>, output: &mut dyn Write, stderr: &mut dyn Write, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [
            ZValue::Host(HostValue::Writer(writer)),
            when_error @ ZValue::Thunk(_),
            when_success @ ZValue::Thunk(_),
        ] => match host.close_writer(*writer, output, stderr) {
            | Ok(()) => Ok(HostContinuation::force(when_success)),
            | Err(error) => HostContinuation::io_error(when_error, error),
        },
        | _ => unreachable!(""),
    }
}

struct FileIo;

impl FileIo {
    fn open<T: Clone>(
        args: &[ZValue<T>],
        operation: impl FnOnce(&mut HostRuntime, &str) -> io::Result<ZValue<T>>,
        host: &mut HostRuntime,
    ) -> HostResult<T> {
        match args {
            | [
                ZValue::Literal(Literal::String(path)),
                when_error @ ZValue::Thunk(_),
                when_success @ ZValue::Thunk(_),
            ] => match operation(host, path.as_str()) {
                | Ok(capability) => Ok(HostContinuation::one(when_success, capability)),
                | Err(error) => HostContinuation::io_error(when_error, error),
            },
            | _ => unreachable!(""),
        }
    }
}

/// Open an existing file for buffered reading.
pub fn fs_open_reader<T: Clone>(args: Vec<ZValue<T>>, host: &mut HostRuntime) -> HostResult<T> {
    FileIo::open(
        &args,
        |host, path| host.open_reader(path).map(|handle| HostValue::Reader(handle).into()),
        host,
    )
}

/// Create or truncate a file for writing.
pub fn fs_create_writer<T: Clone>(args: Vec<ZValue<T>>, host: &mut HostRuntime) -> HostResult<T> {
    FileIo::open(
        &args,
        |host, path| host.create_writer(path).map(|handle| HostValue::Writer(handle).into()),
        host,
    )
}

/// Create or open a file for appending.
pub fn fs_append_writer<T: Clone>(args: Vec<ZValue<T>>, host: &mut HostRuntime) -> HostResult<T> {
    FileIo::open(
        &args,
        |host, path| host.append_writer(path).map(|handle| HostValue::Writer(handle).into()),
        host,
    )
}

/// Write a string to output and then force the provided continuation.
pub fn write_str<T: Clone>(args: Vec<ZValue<T>>, output: &mut dyn Write) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::String(s)), e @ ZValue::Thunk(..)] => {
            output
                .write_all(s.as_str().as_bytes())
                .and_then(|_| output.flush())
                .expect("legacy standard-output write failed");
            resume(e, [])
        }
        | _ => unreachable!(""),
    }
}

/// Write an integer to output and then force the provided continuation.
pub fn write_int<T: Clone>(args: Vec<ZValue<T>>, output: &mut dyn Write) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::Integer(IntegerLiteral::Int(i))), e @ ZValue::Thunk(..)] => {
            write!(output, "{i}")
                .and_then(|_| output.flush())
                .expect("legacy standard-output write failed");
            resume(e, [])
        }
        | _ => unreachable!(""),
    }
}

/// Write a string and newline to output, then force the continuation.
pub fn write_line<T: Clone>(args: Vec<ZValue<T>>, output: &mut dyn Write) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::String(line)), e @ ZValue::Thunk(..)] => {
            writeln!(output, "{line}")
                .and_then(|_| output.flush())
                .expect("legacy standard-output write failed");
            resume(e, [])
        }
        | _ => unreachable!(""),
    }
}

/// Read a line from input and pass it to the continuation.
pub fn read_line<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [e @ ZValue::Thunk(_)] => {
            let line = host
                .io
                .read_with(ReaderHandle::STDIN, input, LineInput::read_line)
                .expect("legacy standard-input read failed");
            resume(e, [Literal::String(line.into()).into()])
        }
        | _ => unreachable!(""),
    }
}

/// Read a line and select either the failure continuation or the successful
/// integer continuation without constructing a library-defined option value.
pub fn read_line_as_int_branch<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [failure @ ZValue::Thunk(_), success @ ZValue::Thunk(_)] => {
            let line = host
                .io
                .read_with(ReaderHandle::STDIN, input, LineInput::read_line)
                .expect("legacy standard-input read failed");
            match host_str::parse_signed_int(&line)
                .and_then(|integer| IntegerLiteral::new(integer.into()).with_type(IntegerType::Int))
            {
                | Some(integer) => resume(success, [Literal::Integer(integer).into()]),
                | None => resume(failure, []),
            }
        }
        | _ => unreachable!(""),
    }
}

/// Read all remaining input and pass it to the continuation.
pub fn read_till_eof<T: Clone>(
    args: Vec<ZValue<T>>, input: &mut dyn BufRead, host: &mut HostRuntime,
) -> HostResult<T> {
    match args.as_slice() {
        | [e @ ZValue::Thunk(_)] => {
            let line = host
                .io
                .read_with(ReaderHandle::STDIN, input, LineInput::read_remaining)
                .expect("legacy standard-input read failed");
            resume(e, [Literal::String(line.into()).into()])
        }
        | _ => unreachable!(""),
    }
}

/// Lookup in the invocation's stable argument sequence; tails are ordinary library computations.
pub fn arg_at<T: Clone>(args: Vec<ZValue<T>>, argv: &[String]) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::Integer(IntegerLiteral::Int(index))), when_none, when_some] => {
            let argument = usize::try_from(*index).ok().and_then(|index| argv.get(index));
            match argument {
                | Some(argument) => {
                    resume(when_some, [Literal::String(argument.as_str().into()).into()])
                }
                | None => resume(when_none, []),
            }
        }
        | _ => unreachable!("checked argument lookup classifier"),
    }
}

/// Produce a random integer literal and pass it to the continuation.
pub fn random_int<T: Clone>(args: Vec<ZValue<T>>, host: &mut HostRuntime) -> HostResult<T> {
    match args.as_slice() {
        | [k] => {
            let integer = host.random_int().expect("cannot read random source");
            let i = Literal::Integer(integer.into());
            resume(k, [i.into()])
        }
        | _ => unreachable!(""),
    }
}

/// Exit evaluation with the provided integer exit code.
pub fn exit<T: Clone>(args: Vec<ZValue<T>>) -> HostResult<T> {
    match args.as_slice() {
        | [ZValue::Literal(Literal::Integer(IntegerLiteral::Int(a)))] => Err(*a as i32),
        | _ => unreachable!(""),
    }
}

/// Explicit conversion between machine integers and their exact-width counterparts.
pub(crate) struct IntegerConversion;

impl IntegerConversion {
    pub(crate) fn widen<T: Clone>(target: IntegerType, args: Vec<ZValue<T>>) -> HostResult<T> {
        let [ZValue::Literal(Literal::Integer(value))] = args.as_slice() else {
            unreachable!("checked integer widening receives one integer")
        };
        ret(Literal::Integer(value.with_type(target).expect("widening preserves the value")).into())
    }

    pub(crate) fn narrow<T: Clone>(target: IntegerType, args: Vec<ZValue<T>>) -> HostResult<T> {
        let [ZValue::Literal(Literal::Integer(value)), when_none, when_some] = args.as_slice()
        else {
            unreachable!("checked integer narrowing receives an integer and two continuations")
        };
        OptionalValueBranch::select(
            value.with_type(target).map(|value| Literal::Integer(value).into()),
            when_none,
            when_some,
        )
    }
}
