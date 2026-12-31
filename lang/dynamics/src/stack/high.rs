//! Lexical SPS: closures and continuations keep the environment that they were written in.

use super::{Env, Executable, Frame, Next, StackRuntime};
use crate::syntax::{RuntimeError, SemValue};
use std::rc::Rc;
use zydeco_stackir::high::syntax::{
    CallProc, Closure, CompuExt, CompuId, DefId, Kont, LetProc, SFix, SForce, SReturn, Sps,
    StackExt, VPatId, ValueExt, ValueId,
};

/// A computation and its environment, in which `this` names the closure itself.
#[derive(Debug)]
pub struct SemClosure {
    body: CompuId,
    env: Env<Sps>,
    this: Option<DefId>,
}

/// A computation that waits for `binder`, and its environment.
#[derive(Debug)]
pub struct SemKont {
    binder: VPatId,
    body: CompuId,
    env: Env<Sps>,
}

impl StackRuntime<'_, '_, Sps> {
    fn close(&self, body: CompuId, this: Option<DefId>) -> SemValue<Rc<SemClosure>> {
        SemValue::Thunk(Rc::new(SemClosure { body, env: self.env.clone(), this }))
    }

    fn enter_value(&mut self, value: SemValue<Rc<SemClosure>>) -> Next<Sps> {
        let SemValue::Thunk(ref closure) = value else { unreachable!("only closures run") };
        Next::Run(Sps::enter(self, closure.clone()))
    }
}

impl Executable for Sps {
    type Suspended = Rc<SemClosure>;
    type Continuation = SemKont;
    type Labels = ();

    fn value(
        runtime: &mut StackRuntime<'_, '_, Self>, _: ValueId, form: &ValueExt,
    ) -> Result<SemValue<Rc<SemClosure>>, RuntimeError> {
        let ValueExt::Closure(Closure { body, .. }) = form;
        runtime.host.allocate(1);
        Ok(runtime.close(*body, None))
    }

    fn push(runtime: &mut StackRuntime<'_, '_, Self>, form: &StackExt) -> Result<(), RuntimeError> {
        let StackExt::Kont(Kont { binder, body }) = form;
        let env = runtime.env.clone();
        runtime.push(Frame::Kont(SemKont { binder: *binder, body: *body, env }));
        Ok(())
    }

    fn step(
        runtime: &mut StackRuntime<'_, '_, Self>, form: &CompuExt,
    ) -> Result<Next<Self>, RuntimeError> {
        match form {
            | CompuExt::Force(SForce { thunk, stack }) => {
                runtime.build(*stack)?;
                let closure = runtime.value(*thunk)?;
                Ok(runtime.enter_value(closure))
            }
            | CompuExt::Ret(SReturn { stack, value }) => {
                runtime.build(*stack)?;
                let value = runtime.value(*value)?;
                Ok(runtime.resume(value))
            }
            | CompuExt::Fix(SFix { param, stack, body }) => {
                runtime.build(*stack)?;
                runtime.host.allocate(1);
                let closure = runtime.close(*body, Some(*param));
                Ok(runtime.enter_value(closure))
            }
            // A procedure is a closure that only calls reach, so it takes no cell. It is found through
            // the environment because copies of a procedure share its definition.
            | CompuExt::LetProc(LetProc { procedure, recursive, body, tail, .. }) => {
                let closure = runtime.close(*body, recursive.then_some(*procedure));
                runtime.env.insert(*procedure, closure);
                Ok(Next::Run(*tail))
            }
            | CompuExt::CallProc(CallProc { procedure, stack }) => {
                runtime.build(*stack)?;
                let closure = runtime.env.get(*procedure).expect("the procedure is in scope");
                Ok(runtime.enter_value(closure.clone()))
            }
        }
    }

    fn enter(runtime: &mut StackRuntime<'_, '_, Self>, closure: Rc<SemClosure>) -> CompuId {
        runtime.env = closure.env.clone();
        if let Some(this) = closure.this {
            runtime.env.insert(this, SemValue::Thunk(closure.clone()));
        }
        closure.body
    }

    fn resume(
        runtime: &mut StackRuntime<'_, '_, Self>, SemKont { binder, body, env }: SemKont,
        value: SemValue<Rc<SemClosure>>,
    ) -> CompuId {
        runtime.env = env;
        runtime.bind(binder, &value);
        body
    }
}
