//! Explicit stack prefixes at continuation openings and host returns. A label has one stack per
//! jump. An argument pop or case arm exposes only the suffix of a matching frame.

use super::*;
use std::collections::HashSet;

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub(super) enum Source {
    #[default]
    Opaque,
    Stack(StackId),
    Label(DefId),
    /// Ambient stack at the start of the tail after a pop or observation.
    Rest(CompuId),
}

#[derive(Clone, Copy, Eq, Hash, PartialEq)]
enum Demand {
    Continuation { consumer: CompuId, arguments: usize },
    Argument(CompuId),
    Tag(usize, CompuId),
}

#[derive(Default)]
pub(super) struct Prefixes {
    ambient: SecondaryMap<StackId, Source>,
    jumps: HashMap<DefId, Vec<StackId>>,
    work: Vec<(Source, Demand)>,
}

impl Prefixes {
    pub fn ambient(&mut self, stack: StackId, source: Source) {
        self.ambient.insert_new(stack, source);
    }

    pub fn jump(&mut self, jump: &JumpLabel) {
        self.jumps.entry(jump.label).or_default().push(jump.stack);
    }

    pub fn argument(&mut self, stack: StackId, tail: CompuId) -> Source {
        self.work.push((Source::Stack(stack), Demand::Argument(tail)));
        Source::Rest(tail)
    }

    pub fn observation(&mut self, stack: StackId, tag: &DtorIdx, tail: CompuId) -> Source {
        self.work.push((Source::Stack(stack), Demand::Tag(tag.idx, tail)));
        Source::Rest(tail)
    }

    pub fn continuation(&mut self, stack: StackId, consumer: CompuId, arguments: usize) {
        self.work.push((Source::Stack(stack), Demand::Continuation { consumer, arguments }));
    }

    pub fn check(mut self, arena: &SpsLowInnerArena) -> Result<(), ProtocolError> {
        // The ordinary protocol comparison already checks uninterrupted local stacks.
        if self.jumps.is_empty()
            || !self.work.iter().any(|(_, d)| matches!(d, Demand::Continuation { .. }))
        {
            return Ok(());
        }
        // Either the consumer or the matching pop can be discovered first. Join them
        // in both orders. Each (source, demand) pair is processed once, even in a loop
        // that pushes another frame on every jump.
        let mut seen = HashSet::new();
        let mut consumers: HashMap<CompuId, Vec<Demand>> = HashMap::new();
        let mut suffixes: HashMap<CompuId, Vec<StackId>> = HashMap::new();
        while let Some((source, demand)) = self.work.pop() {
            if !seen.insert((source, demand)) {
                continue;
            }
            match source {
                | Source::Opaque => {}
                | Source::Label(label) => {
                    for &stack in self.jumps.get(&label).into_iter().flatten() {
                        self.work.push((Source::Stack(stack), demand));
                    }
                }
                | Source::Rest(tail) => {
                    consumers.entry(tail).or_default().push(demand);
                    for &rest in suffixes.get(&tail).into_iter().flatten() {
                        self.work.push((Source::Stack(rest), demand));
                    }
                }
                | Source::Stack(stack) => {
                    let (tail, rest) = match (&arena.stacks[stack], demand) {
                        | (Stack::Var(_), _) => {
                            self.work.push((self.ambient[&stack], demand));
                            continue;
                        }
                        | (
                            Stack::Arg(_) | Stack::Tag(_),
                            Demand::Continuation { consumer, arguments: 0 },
                        ) => {
                            return Err(ProtocolError::ContinuationPrefix { consumer, stack });
                        }
                        | (Stack::Ext(_), Demand::Continuation { arguments: 0, .. }) => continue,
                        | (
                            Stack::Arg(Cons(_, rest)),
                            Demand::Continuation { consumer, arguments },
                        ) => {
                            self.continuation(*rest, consumer, arguments - 1);
                            continue;
                        }
                        | (_, Demand::Continuation { consumer, .. }) => {
                            return Err(ProtocolError::HostArgument { call: consumer, stack });
                        }
                        | (Stack::Arg(Cons(_, rest)), Demand::Argument(tail)) => (tail, *rest),
                        | (Stack::Tag(Cons(tag, rest)), Demand::Tag(idx, tail)) if tag.idx == idx => {
                            (tail, *rest)
                        }
                        // A package hides its residual. Other tag arms do not consume this frame.
                        | _ => continue,
                    };
                    suffixes.entry(tail).or_default().push(rest);
                    for &consumer in consumers.get(&tail).into_iter().flatten() {
                        self.work.push((Source::Stack(rest), consumer));
                    }
                }
            }
        }
        Ok(())
    }
}
