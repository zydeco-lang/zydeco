//! First-order SPSLow: code is closed, and packages carry what it needs.

use super::{Executable, Frame, Next, StackRuntime};
use crate::{
    env::EvalEnv,
    syntax::{RuntimeError, SemValue, Triv},
};
use std::rc::Rc;
use zydeco_stackir::low::syntax::{
    Block, ClosurePackage, CompuExt, CompuId, ContinuationPackage, DefId, EntryParameters, Jump,
    JumpLabel, LabelKind, LetLabel, OpenClosure, OpenContinuation, SecondaryMap, SpsLow, StackExt,
    Value, ValueExt, ValueId,
};

/// Code as a value.
#[derive(Clone, Debug)]
pub enum Code {
    Block(ValueId),
    Closure(Rc<SemPackage>),
    /// What waits below the last continuation: a jump there ends the program.
    Return,
}

/// A block with the environment that it receives when it is entered.
#[derive(Debug)]
pub struct SemPackage {
    environment: SemValue<Code>,
    block: ValueId,
}

/// Environments hold further packages, so releasing one can release a chain of them.
impl Drop for SemPackage {
    fn drop(&mut self) {
        let environment = std::mem::replace(&mut self.environment, SemValue::Triv(Triv));
        zydeco_foundation::stack::maybe_grow(|| drop(environment));
    }
}

impl StackRuntime<'_, '_, SpsLow> {
    fn code(&mut self, id: ValueId) -> Result<Code, RuntimeError> {
        let SemValue::Thunk(ref code) = self.value(id)? else {
            unreachable!("a checked code value")
        };
        Ok(code.clone())
    }

    fn block(&mut self, id: ValueId) -> Result<ValueId, RuntimeError> {
        let Code::Block(block) = self.code(id)? else { unreachable!("a package holds a block") };
        Ok(block)
    }

    /// Start a block with its administrative word: the environment of a closure, or the result that
    /// a continuation waited for.
    fn enter_block(&mut self, id: ValueId, word: SemValue<Code>) -> CompuId {
        let nodes = self.nodes;
        let Value::Ext(ValueExt::Block(Block { label, entry, body })) = &nodes.values[id] else {
            unreachable!("code is a block")
        };
        self.env = EvalEnv::new();
        self.env.insert(*label, SemValue::Thunk(Code::Block(id)));
        match *entry {
            | EntryParameters::Closure { environment } => self.bind(environment, &word),
            | EntryParameters::Continuation { result, environment } => {
                self.bind(result, &word);
                let saved = self.pop_arg();
                self.bind(environment, &saved);
            }
        }
        *body
    }
}

impl Executable for SpsLow {
    type Suspended = Code;
    type Continuation = ValueId;
    type Labels = SecondaryMap<DefId, (LabelKind, CompuId)>;

    fn value(
        runtime: &mut StackRuntime<'_, '_, Self>, id: ValueId, form: &ValueExt,
    ) -> Result<SemValue<Code>, RuntimeError> {
        Ok(SemValue::Thunk(match form {
            | ValueExt::Block(_) => Code::Block(id),
            | ValueExt::ClosurePackage(ClosurePackage { environment, code }) => {
                let environment = runtime.value(*environment)?;
                let block = runtime.block(*code)?;
                runtime.host.allocate(1);
                Code::Closure(Rc::new(SemPackage { environment, block }))
            }
        }))
    }

    fn push(runtime: &mut StackRuntime<'_, '_, Self>, form: &StackExt) -> Result<(), RuntimeError> {
        let StackExt::ContinuationPackage(ContinuationPackage { code, residual }) = form;
        runtime.build(*residual)?;
        let block = runtime.block(*code)?;
        runtime.push(Frame::Kont(block));
        Ok(())
    }

    fn step(
        runtime: &mut StackRuntime<'_, '_, Self>, form: &CompuExt,
    ) -> Result<Next<Self>, RuntimeError> {
        Ok(Next::Run(match form {
            | CompuExt::Jump(Jump { target, argument, stack }) => {
                runtime.build(*stack)?;
                let (_, word) = argument.word();
                let word = runtime.value(word)?;
                match runtime.code(*target)? {
                    | Code::Block(block) => runtime.enter_block(block, word),
                    | Code::Return => return Ok(Next::Done(crate::ProgKont::Ret(word))),
                    | Code::Closure(_) => unreachable!("a package is opened before a jump"),
                }
            }
            | CompuExt::LetLabel(LetLabel { label, kind, body, tail, .. }) => {
                runtime.labels.upsert(*label, (*kind, *body));
                *tail
            }
            | CompuExt::JumpLabel(JumpLabel { label, stack }) => {
                runtime.build(*stack)?;
                let (kind, body) = runtime.labels[label];
                // A local label reads the activation that every jump to it lies in.
                if kind == LabelKind::Closed {
                    runtime.env = EvalEnv::new();
                }
                body
            }
            | CompuExt::OpenClosure(OpenClosure { package, environment, code, body }) => {
                let Code::Closure(package) = runtime.code(*package)? else {
                    unreachable!("a closure is a package")
                };
                runtime.bind(*environment, &package.environment);
                runtime.bind(*code, &SemValue::Thunk(Code::Block(package.block)));
                *body
            }
            | CompuExt::OpenContinuation(OpenContinuation { package, code, body }) => {
                runtime.build(*package)?;
                let found = match runtime.stack.pop() {
                    | Some(Frame::Kont(block)) => Code::Block(block),
                    | None => Code::Return,
                    | Some(_) => unreachable!("a continuation is on the stack"),
                };
                runtime.bind(*code, &SemValue::Thunk(found));
                *body
            }
        }))
    }

    fn enter(runtime: &mut StackRuntime<'_, '_, Self>, code: Code) -> CompuId {
        let Code::Closure(package) = code else { unreachable!("a thunk is a package") };
        runtime.enter_block(package.block, package.environment.clone())
    }

    fn resume(
        runtime: &mut StackRuntime<'_, '_, Self>, block: ValueId, value: SemValue<Code>,
    ) -> CompuId {
        runtime.enter_block(block, value)
    }
}
