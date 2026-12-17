//! Where closure conversion places each procedure's label.
//!
//! A local label runs in the frame of the block that binds it, so every jump to it must lie in that
//! block. Each continuation becomes a block of its own, so a call inside a continuation reaches the
//! label from another frame, and so does a call inside the body of a closed procedure. A procedure
//! with such a call becomes a closed label, whose free variables each call pushes. Inner procedures
//! are placed first, because a closed procedure moves the calls in its body to another frame.

use super::{high, low};
use crate::high::traverse::{EntityId, Node, Visitor};
use zydeco_foundation::{context::CoContext, dense::SecondaryMap};

/// The calls a subtree makes to procedures bound outside it, split by whether they stay in the
/// subtree's frame on the ambient stack (`local`), push a continuation onto the stack before
/// calling (`non_tail`), or run from inside a separate frame (`crossing`), plus whether a stack
/// expression itself introduces a continuation (`has_kont`).
#[derive(Default)]
struct Calls {
    local: CoContext<high::DefId>,
    non_tail: CoContext<high::DefId>,
    crossing: CoContext<high::DefId>,
    has_kont: bool,
}

impl Calls {
    fn join(self, other: Self) -> Self {
        Self {
            local: self.local + other.local,
            non_tail: self.non_tail + other.non_tail,
            crossing: self.crossing + other.crossing,
            has_kont: self.has_kont || other.has_kont,
        }
    }

    /// The calls of a subtree that runs in a frame of its own all cross into it.
    fn enclosed(self) -> Self {
        Self {
            local: CoContext::new(),
            non_tail: CoContext::new(),
            crossing: self.local + self.non_tail + self.crossing,
            has_kont: false,
        }
    }

    fn without(self, procedure: &high::DefId) -> Self {
        Self {
            local: self.local - procedure,
            non_tail: self.non_tail - procedure,
            crossing: self.crossing - procedure,
            has_kont: self.has_kont,
        }
    }

    fn reach(&self, procedure: &high::DefId) -> (bool, bool, bool) {
        let contains = |calls: &CoContext<high::DefId>| calls.iter().any(|call| call == procedure);
        (contains(&self.local), contains(&self.non_tail), contains(&self.crossing))
    }
}

/// Bottom-up placement of every procedure binding. `None` marks a procedure that no call reaches.
#[derive(Default)]
pub(super) struct Placement {
    values: SecondaryMap<high::ValueId, Calls>,
    stacks: SecondaryMap<high::StackId, Calls>,
    compus: SecondaryMap<high::CompuId, Calls>,
    pub(super) kinds: SecondaryMap<high::CompuId, Option<low::LabelKind>>,
}

impl Placement {
    fn take(&mut self, child: impl Into<EntityId>) -> Calls {
        match child.into() {
            | EntityId::Pattern(_) => Calls::default(),
            | EntityId::Value(id) => self.values.remove(id).unwrap_or_default(),
            | EntityId::Stack(id) => self.stacks.remove(id).unwrap_or_default(),
            | EntityId::Computation(id) => self.compus.remove(id).unwrap_or_default(),
        }
    }

    fn children(&mut self, node: Node<'_>) -> Calls {
        (0..)
            .map_while(|position| node.child(position))
            .fold(Calls::default(), |calls, (child, _)| calls.join(self.take(child)))
    }
}

impl Visitor<high::Sps> for Placement {
    fn exit(&mut self, node: Node<'_>) {
        use high::{Computation as Compu, Value};
        let calls = match node {
            | Node::Pattern(..) => return,
            // Continuation, closure, and fixed-point bodies run in frames of their own.
            | Node::Stack(_, high::Stack::Ext(high::StackExt::Kont(_))) => {
                let mut calls = self.children(node).enclosed();
                calls.has_kont = true;
                calls
            }
            | Node::Value(_, Value::Ext(high::ValueExt::Closure(_))) => {
                self.children(node).enclosed()
            }
            | Node::Computation(
                _,
                Compu::Ext(high::CompuExt::Fix(high::SFix { stack, body, .. })),
            ) => self.take(*stack).join(self.take(*body).enclosed()),
            | Node::Computation(_, Compu::LetStack(high::Let { bindee, tail, .. })) => {
                let mut bindee = self.take(*bindee);
                let mut tail = self.take(*tail);
                if std::mem::replace(&mut bindee.has_kont, false) {
                    tail.non_tail = tail.non_tail + std::mem::take(&mut tail.local);
                }
                bindee.join(tail)
            }
            | Node::Computation(
                _,
                Compu::Ext(high::CompuExt::CallProc(high::CallProc { procedure, stack })),
            ) => {
                let mut stack = self.take(*stack);
                let call = if std::mem::replace(&mut stack.has_kont, false) {
                    Calls { non_tail: CoContext::singleton(*procedure), ..Calls::default() }
                } else {
                    Calls { local: CoContext::singleton(*procedure), ..Calls::default() }
                };
                stack.join(call)
            }
            | Node::Computation(
                id,
                Compu::Ext(high::CompuExt::LetProc(high::LetProc {
                    procedure,
                    recursive,
                    body,
                    tail,
                    ..
                })),
            ) => {
                let tail = self.take(*tail);
                let body = self.take(*body);
                let (tail_local, tail_non_tail, tail_crossing) = tail.reach(procedure);
                let (_, body_non_tail, body_crossing) = body.reach(procedure);
                // Keep non-tail-recursive loops (whose own recursive activations push a `Kont`)
                // on `Closed` so native frame lowering starts a fresh frame per activation.
                let kind = if !tail_local && !tail_non_tail && !tail_crossing {
                    None
                } else if tail_crossing || (*recursive && (body_crossing || body_non_tail)) {
                    Some(low::LabelKind::Closed)
                } else {
                    Some(low::LabelKind::Local)
                };
                self.kinds.insert_new(id, kind);
                let tail = tail.without(procedure);
                let mut body = if *recursive { body.without(procedure) } else { body };
                match kind {
                    | None => tail,
                    | Some(low::LabelKind::Closed) => tail.join(body.enclosed()),
                    | Some(low::LabelKind::Local) => {
                        if tail_non_tail || (*recursive && body_non_tail) {
                            body.non_tail = body.non_tail + std::mem::take(&mut body.local);
                        }
                        tail.join(body)
                    }
                }
            }
            | _ => self.children(node),
        };
        match node.id() {
            | EntityId::Pattern(_) => {}
            | EntityId::Value(id) => self.values.insert_new(id, calls),
            | EntityId::Stack(id) => self.stacks.insert_new(id, calls),
            | EntityId::Computation(id) => self.compus.insert_new(id, calls),
        }
    }
}
