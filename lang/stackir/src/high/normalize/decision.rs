//! Decide patterns from borrowed producer facts, retaining source-order uncertainty.

use super::*;
use zydeco_foundation::fold::{Folder, Step};

pub(super) struct DecisionFolder<'a> {
    pub source: &'a SpsInnerArena,
}

impl<'a> Folder for DecisionFolder<'a> {
    type Input = (VPatId, &'a KnownValue);
    type Output = Option<bool>;
    type Frame = (VPatId, &'a KnownValue, usize);

    fn enter(&mut self, (binder, known): Self::Input) -> Step<Self> {
        match &self.source.vpats[&binder] {
            | ValuePattern::Hole(_) | ValuePattern::Var(_) | ValuePattern::Triv(_) => {
                Step::Return(Some(true))
            }
            | ValuePattern::Ctor(Ctor(ctor, body)) => match known {
                | KnownValue::Constructor { tag, payload: value, .. } if tag == ctor => {
                    Step::TailCall((*body, value.as_ref()))
                }
                | KnownValue::Constructor { .. } => Step::Return(Some(false)),
                | _ => Step::Return(None),
            },
            | ValuePattern::Alias(_) | ValuePattern::VCons(_) => self.advance(binder, known, 0),
        }
    }

    fn resume(
        &mut self, (binder, known, position): Self::Frame, matched: Option<bool>,
    ) -> Step<Self> {
        match matched {
            | Some(true) => self.advance(binder, known, position),
            | Some(false) | None => Step::Return(matched),
        }
    }
}

impl<'a> DecisionFolder<'a> {
    fn advance(&mut self, binder: VPatId, known: &'a KnownValue, position: usize) -> Step<Self> {
        let child = match &self.source.vpats[&binder] {
            | ValuePattern::Alias(Alias(ConsN(head, tail))) => {
                if position == head.len() { Some(tail) } else { head.get(position) }
                    .map(|pattern| (*pattern, known))
            }
            | ValuePattern::VCons(VCons { items }) => {
                let KnownValue::Product(fields) = known else {
                    return Step::Return(None);
                };
                if fields.len() != items.len() {
                    return Step::Return(None);
                }
                items.get(position).map(|pattern| (*pattern, fields[position].as_ref()))
            }
            | _ => unreachable!("a pattern with field decisions"),
        };
        match child {
            | Some(input) => Step::Call { input, frame: (binder, known, position + 1) },
            | None => Step::Return(Some(true)),
        }
    }
}

#[cfg(test)]
mod tests;
