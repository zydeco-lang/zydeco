//! Explicit argument prefixes, independent of register budgets and representation policy.

use super::*;
use std::collections::HashSet;

#[derive(Default)]
pub struct ScalarFlow {
    labels: Vec<(DefId, CompuId)>,
    jumps: HashMap<DefId, Vec<(CompuId, StackId)>>,
    sources: HashMap<DefId, ScalarSource>,
}

pub enum ScalarSource {
    Alias(DefId),
    Parameter {
        label: DefId,
        arm: Option<usize>,
        slot: usize,
        incoming: Vec<(CompuId, ValueId)>,
        /// Every predecessor supplies an explicit value, with no dynamic dispatch.
        complete: bool,
    },
}

impl ScalarFlow {
    /// Validation records the visited tree. Native planning also includes uncalled cases.
    pub fn record(&mut self, arena: &SpsLowInnerArena, id: CompuId) {
        match &arena.compus[&id] {
            | Computation::Ext(CompuExt::LetLabel(binding)) => {
                self.labels.push((binding.label, binding.body));
            }
            | Computation::Ext(CompuExt::JumpLabel(jump)) => {
                self.jumps.entry(jump.label).or_default().push((id, jump.stack));
            }
            | Computation::LetValue(LetValue { binder, bindee, .. }) => {
                if let ValuePattern::Var(dst) = arena.vpats[binder]
                    && let Value::Var(src) = arena.values[bindee]
                {
                    self.sources.insert(dst, ScalarSource::Alias(src));
                }
            }
            | _ => {}
        }
    }

    pub fn finish(mut self, arena: &SpsLowInnerArena) -> HashMap<DefId, ScalarSource> {
        for (label, body) in std::mem::take(&mut self.labels) {
            let mut jumps = self.jumps.remove(&label).unwrap_or_default();
            let count = jumps.len();
            let body = self.prefix(arena, label, body, None, &mut jumps, true);
            let Computation::CoCase(SCoMatch { scrut, arms }) = &arena.compus[&body] else {
                continue;
            };
            if !matches!(arena.stacks[scrut], Stack::Var(_)) {
                continue;
            }
            let mut selected: HashMap<_, Vec<_>> =
                arms.iter().map(|arm| (arm.dtor.0.idx, Vec::new())).collect();
            let mut complete = jumps.len() == count;
            for (jump, stack) in jumps {
                if let Stack::Tag(Cons(tag, rest)) = &arena.stacks[&stack]
                    && let Some(inputs) = selected.get_mut(&tag.idx)
                {
                    inputs.push((jump, *rest));
                } else {
                    complete = false;
                }
            }
            for CoMatcher { dtor: Cons(tag, _), tail } in arms {
                let mut inputs = selected.remove(&tag.idx).unwrap_or_default();
                self.prefix(arena, label, *tail, Some(tag.idx), &mut inputs, complete);
            }
        }
        self.sources
    }

    fn prefix(
        &mut self, arena: &SpsLowInnerArena, label: DefId, mut body: CompuId, arm: Option<usize>,
        jumps: &mut Vec<(CompuId, StackId)>, mut complete: bool,
    ) -> CompuId {
        let mut slot = 0;
        while let Computation::LetArg(LetArg { binder: Cons(pat, _), bindee, tail }) =
            &arena.compus[&body]
            && matches!(arena.stacks[bindee], Stack::Var(_))
        {
            let mut incoming = Vec::with_capacity(jumps.len());
            jumps.retain_mut(|(jump, stack)| {
                let Stack::Arg(Cons(value, rest)) = arena.stacks[&*stack] else {
                    complete = false;
                    return false;
                };
                *stack = rest;
                incoming.push((*jump, value));
                true
            });
            if let ValuePattern::Var(def) = arena.vpats[pat] {
                self.sources.insert(
                    def,
                    ScalarSource::Parameter {
                        label,
                        arm,
                        slot,
                        complete: complete && !incoming.is_empty(),
                        incoming,
                    },
                );
            }
            slot += 1;
            body = *tail;
        }
        body
    }
}

/// Only a concrete consumer or declared argument constrains an incoming word.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
enum Requirement {
    Scalar(ScalarType),
    Closure,
}

impl Requirement {
    fn protocol(self) -> ValueProtocol {
        match self {
            | Self::Scalar(ty) => ValueProtocol::from(memory::MemoryScalar::from(ty)),
            | Self::Closure => ValueProtocol::Thunk(Box::default()),
        }
    }
}

pub(super) struct ArgumentChecks {
    pub flow: ScalarFlow,
    code_values: SecondaryMap<ValueId, EntryKind>,
    arguments: HashMap<ValueId, ValueProtocol>,
    uses: Vec<(DefId, Requirement, ValueId)>,
}

impl ArgumentChecks {
    pub fn new(code_values: SecondaryMap<ValueId, EntryKind>) -> Self {
        Self {
            flow: ScalarFlow::default(),
            code_values,
            arguments: HashMap::new(),
            uses: Vec::new(),
        }
    }

    fn check_data(
        code_values: &SecondaryMap<ValueId, EntryKind>, value: ValueId, expected: &ValueProtocol,
        use_site: ValueId,
    ) -> Result<(), ProtocolError> {
        if let Some(&kind) = code_values.get(value) {
            return Err(ProtocolError::CodeAsData {
                value,
                kind,
                expected: expected.clone(),
                use_site,
            });
        }
        Ok(())
    }

    pub fn require(
        &mut self, arena: &SpsLowInnerArena, value: ValueId, expected: &ValueProtocol,
    ) -> Result<(), ProtocolError> {
        let requirement = match expected {
            | ValueProtocol::Primitive(PrimitiveType::Integer(ty)) => {
                Requirement::Scalar(ScalarType::Integer(*ty))
            }
            | ValueProtocol::Primitive(PrimitiveType::Float(ty)) => {
                Requirement::Scalar(ScalarType::Float(*ty))
            }
            | ValueProtocol::Thunk(_) => Requirement::Closure,
            | _ => return Ok(()),
        };
        Self::check_data(&self.code_values, value, expected, value)?;
        if let Value::Var(def) = arena.values[&value] {
            self.uses.push((def, requirement, value));
        }
        Ok(())
    }

    pub fn jump(
        &mut self, arena: &SpsLowInnerArena, jump: &JumpLabel, mut found: &StackProtocol,
    ) -> Result<(), ProtocolError> {
        let mut stack = jump.stack;
        let mut declared = arena.label_protocols.get(jump.label);
        loop {
            declared = declared.map(StackProtocol::runtime_head);
            match (&arena.stacks[&stack], found) {
                | (Stack::Arg(Cons(value, rest)), StackProtocol::Argument(actual, next)) => {
                    self.arguments.insert(*value, (**actual).clone());
                    declared = if let Some(StackProtocol::Argument(expected, tail)) = declared {
                        self.require(arena, *value, expected)?;
                        Some(tail)
                    } else {
                        None
                    };
                    stack = *rest;
                    found = next;
                }
                | (Stack::Tag(Cons(tag, rest)), StackProtocol::Tag(_, next)) => {
                    declared = match declared {
                        | Some(StackProtocol::Tag(_, tail)) => Some(tail),
                        | Some(StackProtocol::Codata(id)) => {
                            arena.protocols.get(*id).and_then(|def| def.observation(tag))
                        }
                        | _ => None,
                    };
                    stack = *rest;
                    found = next;
                }
                | _ => return Ok(()),
            }
        }
    }

    pub fn check(self, arena: &SpsLowInnerArena) -> Result<(), ProtocolError> {
        if self.uses.is_empty() {
            return Ok(());
        }
        let sources = self.flow.finish(arena);
        let mut seen = HashSet::new();
        let mut work = std::collections::VecDeque::from(self.uses);
        while let Some((def, expected, use_site)) = work.pop_front() {
            if !seen.insert((def, expected)) {
                continue;
            }
            match sources.get(&def) {
                | None => {}
                | Some(ScalarSource::Alias(src)) => work.push_back((*src, expected, use_site)),
                | Some(ScalarSource::Parameter { label, arm, slot, incoming, .. }) => {
                    let required = expected.protocol();
                    for &(jump, value) in incoming {
                        Self::check_data(&self.code_values, value, &required, use_site)?;
                        let found = &self.arguments[&value];
                        if !arena.protocols.values_agree(&required, found) {
                            let Requirement::Scalar(expected) = expected else {
                                return Err(ProtocolError::Value {
                                    value,
                                    expected: required,
                                    found: found.clone(),
                                });
                            };
                            return Err(ProtocolError::ScalarArgument {
                                label: *label,
                                arm: *arm,
                                slot: *slot,
                                jump,
                                value,
                                expected,
                                found: found.clone(),
                                use_site,
                            });
                        }
                        if let Value::Var(src) = arena.values[&value] {
                            work.push_back((src, expected, use_site));
                        }
                    }
                }
            }
        }
        Ok(())
    }
}
