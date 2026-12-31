//! Evaluation of stack IR: one machine for lexical SPS and first-order SPSLow.
//!
//! The machine keeps the ambient stack `•` as one vector of frames. Every program consumes `•` exactly
//! once on each path, and a closure receives its stack when it is called, so no two terms ever share
//! a stack: evaluating a stack expression pushes its frames onto the ambient one.

use crate::{
    builtin::BuiltinFailure,
    env::EvalEnv,
    host::{Host, HostValue},
    representation::ScalarMemory,
    syntax::{HostAction, ProgKont, RuntimeError, SemValue},
};
use std::{fmt::Debug, rc::Rc};
use zydeco_foundation::stack::maybe_grow;
use zydeco_stackir::syntax::*;

mod high;
mod low;
#[cfg(test)]
mod tests;

/// The variables of one activation.
pub type Env<P> = EvalEnv<SemValue<<P as Executable>::Suspended>, DefId>;

type Outcome<P> = ProgKont<<P as Executable>::Suspended>;

/// How one level of the stack IR runs the forms that it adds to the shared ones.
pub trait Executable: Phase {
    /// A computation that waits in a value.
    type Suspended: Clone + Debug;
    /// A computation that waits on the stack for a value.
    type Continuation: Debug;
    /// Second-class code that is reached by name and not through the environment.
    type Labels: Default;

    fn value(
        runtime: &mut StackRuntime<'_, '_, Self>, id: Self::ValueId, form: &Self::ValueExt,
    ) -> Result<SemValue<Self::Suspended>, RuntimeError>;

    /// Push the frames of a stack form onto the ambient stack.
    fn push(
        runtime: &mut StackRuntime<'_, '_, Self>, form: &Self::StackExt,
    ) -> Result<(), RuntimeError>;

    fn step(
        runtime: &mut StackRuntime<'_, '_, Self>, form: &Self::CompuExt,
    ) -> Result<Next<Self>, RuntimeError>;

    /// Run a suspended computation on the ambient stack.
    fn enter(runtime: &mut StackRuntime<'_, '_, Self>, suspended: Self::Suspended)
    -> Self::CompuId;

    /// Hand a value to the continuation that waited for it.
    fn resume(
        runtime: &mut StackRuntime<'_, '_, Self>, continuation: Self::Continuation,
        value: SemValue<Self::Suspended>,
    ) -> Self::CompuId;
}

#[derive(Debug)]
enum Frame<P: Executable> {
    Arg(SemValue<P::Suspended>),
    Tag(DtorIdx),
    Kont(P::Continuation),
}

/// What follows one step.
pub enum Next<P: Executable> {
    Run(P::CompuId),
    Done(ProgKont<P::Suspended>),
}

/// The state of one evaluation of a borrowed stack program.
pub struct StackRuntime<'prog, 'rt, P: Executable> {
    nodes: &'prog P::Nodes,
    root: P::CompuId,
    pub host: Host<'rt>,
    env: Env<P>,
    stack: Vec<Frame<P>>,
    labels: P::Labels,
}

impl<'prog, 'rt, P: Executable> StackRuntime<'prog, 'rt, P> {
    pub fn new(host: Host<'rt>, nodes: &'prog P::Nodes, root: P::CompuId) -> Self {
        let (env, stack, labels) = (EvalEnv::new(), Vec::new(), P::Labels::default());
        Self { nodes, root, host, env, stack, labels }
    }

    /// Evaluate the program until it completes, exits, fails, or reaches a limit.
    pub fn run(&mut self) -> Outcome<P> {
        let mut current = self.root;
        loop {
            match self.step(current) {
                | Ok(Next::Run(next)) => current = next,
                | Ok(Next::Done(outcome)) => return outcome,
                | Err(error) => return ProgKont::Error(error),
            }
        }
    }

    fn step(&mut self, id: P::CompuId) -> Result<Next<P>, RuntimeError> {
        self.host.step()?;
        let nodes = self.nodes;
        Ok(Next::Run(match &nodes.compus()[id] {
            | Computation::Hole(SHole(_)) => unreachable!("an executable program has no holes"),
            | Computation::ProductMatch(SProductMatch { scrut: bindee, binder, body: tail })
            | Computation::LetValue(Let { binder, bindee, tail }) => {
                let value = self.value(*bindee)?;
                self.bind(*binder, &value);
                *tail
            }
            | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                let scrut = self.value(*scrut)?;
                // What an arm bound before it failed is out of scope in every other arm.
                let arm = arms.iter().find(|arm| self.matches(arm.binder, &scrut));
                arm.ok_or(RuntimeError::PatternMatch)?.tail
            }
            | Computation::Compare(CompareBranch {
                operation,
                operands,
                when_true,
                when_false,
            }) => {
                let holds = operation.evaluate(&self.operands(operands)?)?;
                if holds { *when_true } else { *when_false }
            }
            | Computation::LetStack(Let { binder: StackVar, bindee, tail }) => {
                self.build(*bindee)?;
                *tail
            }
            | Computation::LetArg(Let { binder: Cons(binder, StackVar), bindee, tail }) => {
                self.build(*bindee)?;
                let value = self.pop_arg();
                self.bind(*binder, &value);
                *tail
            }
            | Computation::CoCase(SCoMatch { scrut, arms }) => {
                self.build(*scrut)?;
                let Some(Frame::Tag(found)) = self.stack.pop() else {
                    unreachable!("an observation is on the stack")
                };
                let mut arms = arms.iter();
                arms.find(|arm| arm.dtor.0 == found).expect("the observation is covered").tail
            }
            | Computation::Memory(MemoryStep::Load { scalar, address, result, next }) => {
                let address = self.address(*address)?;
                // SAFETY: the source raw-load contract establishes a readable, initialized extent.
                let value = unsafe { ScalarMemory::read(*scalar, address) }?;
                self.bind(*result, &value);
                *next
            }
            | Computation::Memory(MemoryStep::Store { scalar, address, value, next }) => {
                let value = self.value(*value)?;
                let address = self.address(*address)?;
                // SAFETY: the source raw-store contract establishes the destination extent and write access.
                unsafe { ScalarMemory::write(*scalar, address, &value) };
                *next
            }
            | Computation::ExternCall(ExternCall { function, stack }) => {
                self.build(*stack)?;
                return self.call(function);
            }
            | Computation::Ext(form) => return P::step(self, form),
        }))
    }

    /// Values are pure except that arithmetic can trap.
    fn value(&mut self, id: P::ValueId) -> Result<SemValue<P::Suspended>, RuntimeError> {
        let nodes = self.nodes;
        maybe_grow(|| {
            Ok(match &nodes.values()[id] {
                | Value::Hole(_) => unreachable!("an executable program has no holes"),
                | Value::Var(def) => self.env.get(*def).expect("the variable is bound").clone(),
                | Value::Triv(_) => SemValue::Triv(Triv),
                | Value::Literal(literal) => SemValue::Literal(literal.clone()),
                | Value::Ctor(Ctor(tag, payload)) => {
                    let payload = Rc::new(self.value(*payload)?);
                    self.host.allocate(1);
                    SemValue::Ctor(Ctor(tag.name, payload))
                }
                | Value::VCons(VCons { items }) => {
                    let values = items.iter().map(|item| self.value(*item));
                    let values = values.collect::<Result<Rc<[_]>, _>>()?;
                    self.host.allocate(values.len());
                    SemValue::VCons(values)
                }
                | Value::Primitive(Primitive { operation, operands }) => {
                    SemValue::Literal(operation.evaluate(&self.operands(operands)?)?)
                }
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    let SemValue::Literal(Literal::Integer(displacement)) =
                        self.value(*displacement)?
                    else {
                        unreachable!("a displacement is an integer")
                    };
                    let base = self.address(*base)?;
                    HostValue::Address(base.offset(displacement.value() as i64)).into()
                }
                | Value::Ext(form) => return P::value(self, id, form),
            })
        })
    }

    fn operands(
        &mut self, [first, second]: &[P::ValueId; 2],
    ) -> Result<[Literal; 2], RuntimeError> {
        let second = self.value(*second)?;
        let first = self.value(*first)?;
        let (SemValue::Literal(first), SemValue::Literal(second)) = (&first, &second) else {
            unreachable!("checked scalar operands")
        };
        Ok([first.clone(), second.clone()])
    }

    fn address(&mut self, id: P::ValueId) -> Result<zydeco_machine::memory::Address, RuntimeError> {
        let SemValue::Host(HostValue::Address(address)) = self.value(id)? else {
            unreachable!("a checked address")
        };
        Ok(address)
    }

    fn matches(&mut self, pattern: P::VPatId, value: &SemValue<P::Suspended>) -> bool {
        let nodes = self.nodes;
        maybe_grow(|| match (&nodes.vpats()[pattern], value) {
            | (ValuePattern::Hole(_), _) | (ValuePattern::Triv(_), SemValue::Triv(_)) => true,
            | (ValuePattern::Var(def), _) => {
                self.host.allocate(1);
                self.env.insert(*def, value.clone());
                true
            }
            | (ValuePattern::Ctor(Ctor(tag, body)), SemValue::Ctor(Ctor(found, payload))) => {
                tag.name == *found && self.matches(*body, payload)
            }
            | (ValuePattern::Alias(Alias(patterns)), _) => {
                patterns.iter().all(|pattern| self.matches(*pattern, value))
            }
            | (ValuePattern::VCons(VCons { items }), SemValue::VCons(values)) => {
                let mut fields = items.iter().zip(values.iter());
                fields.all(|(pattern, value)| self.matches(*pattern, value))
            }
            | _ => unreachable!("a checked pattern has the shape of its value"),
        })
    }

    fn bind(&mut self, pattern: P::VPatId, value: &SemValue<P::Suspended>) {
        assert!(self.matches(pattern, value), "a binder is irrefutable");
    }

    fn build(&mut self, id: P::StackId) -> Result<(), RuntimeError> {
        let nodes = self.nodes;
        maybe_grow(|| {
            match &nodes.stacks()[id] {
                | Stack::Var(StackVar) => {}
                | Stack::Arg(Cons(value, rest)) => {
                    self.build(*rest)?;
                    let value = self.value(*value)?;
                    self.push(Frame::Arg(value));
                }
                | Stack::Tag(Cons(tag, rest)) => {
                    self.build(*rest)?;
                    self.push(Frame::Tag(tag.clone()));
                }
                | Stack::Ext(form) => P::push(self, form)?,
            }
            Ok(())
        })
    }

    fn push(&mut self, frame: Frame<P>) {
        self.host.allocate(1);
        self.stack.push(frame);
    }

    fn pop_arg(&mut self) -> SemValue<P::Suspended> {
        let Some(Frame::Arg(value)) = self.stack.pop() else {
            unreachable!("an argument is on the stack")
        };
        value
    }

    fn call(&mut self, function: &ExternalFunction) -> Result<Next<P>, RuntimeError> {
        match function {
            | ExternalFunction::Host(op) => {
                let args = (0..op.arity()).map(|_| self.pop_arg()).collect();
                match self.host.call(*op, args) {
                    | Ok(HostAction::Return(value)) => Ok(self.resume(value)),
                    | Ok(HostAction::Resume { continuation, arguments }) => {
                        arguments.into_iter().rev().for_each(|value| self.push(Frame::Arg(value)));
                        let SemValue::Thunk(ref suspended) = continuation else {
                            unreachable!("a host continuation is a thunk")
                        };
                        Ok(Next::Run(P::enter(self, suspended.clone())))
                    }
                    | Err(BuiltinFailure::Exit(code)) => Ok(Next::Done(ProgKont::ExitCode(code))),
                    | Err(BuiltinFailure::Runtime(error)) => Err(error),
                }
            }
            | ExternalFunction::Foreign(import) => {
                let args = import.signature.parameters().iter().map(|_| self.pop_arg()).collect();
                let value = self.host.call_foreign(import, args)?;
                Ok(self.resume(value))
            }
            | ExternalFunction::Unit(_) => Err(crate::ForeignRuntimeError::NativeUnit.into()),
        }
    }

    /// Hand a value to the ambient stack.
    fn resume(&mut self, value: SemValue<P::Suspended>) -> Next<P> {
        match self.stack.pop() {
            | None => Next::Done(ProgKont::Ret(value)),
            | Some(Frame::Kont(continuation)) => Next::Run(P::resume(self, continuation, value)),
            | Some(Frame::Arg(_) | Frame::Tag(_)) => unreachable!("a continuation is on the stack"),
        }
    }
}
