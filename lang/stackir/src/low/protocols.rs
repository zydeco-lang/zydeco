//! Check known source protocol components while leaving unknown stack extent opaque.

use super::syntax::*;
use crate::protocol::{ProtocolGraphError, StackProtocol, ValueProtocol};
use std::collections::HashMap;
use zydeco_syntax::scalar::ScalarType;

mod flow;
mod prefix;
pub use flow::{ScalarFlow, ScalarSource};

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum ProtocolError {
    #[error(transparent)]
    Graph(#[from] ProtocolGraphError),
    #[error("entry {block:?} declares {found:?} protocol evidence for a {expected:?} entry")]
    EntryKind { block: ValueId, expected: EntryKind, found: EntryKind },
    #[error("computation {compu:?} requires stack protocol {expected}, found {found}")]
    Stack { compu: CompuId, expected: StackProtocol, found: StackProtocol },
    #[error(
        "computation {consumer:?} requires a continuation at {stack:?}, found an argument or tag"
    )]
    ContinuationPrefix { consumer: CompuId, stack: StackId },
    #[error(
        "returning host call {call:?} requires an argument at {stack:?}, found a tag or continuation"
    )]
    HostArgument { call: CompuId, stack: StackId },
    #[error("value {value:?} requires protocol {expected}, found {found}")]
    Value { value: ValueId, expected: ValueProtocol, found: ValueProtocol },
    #[error("value {value:?} is {kind:?} code, but {use_site:?} requires {expected}")]
    CodeAsData { value: ValueId, kind: EntryKind, expected: ValueProtocol, use_site: ValueId },
    #[error(
        "jump {jump:?} to {label:?} arm {arm:?} supplies {value:?} ({found}) at slot {slot}, but {use_site:?} requires {expected:?}"
    )]
    ScalarArgument {
        label: DefId,
        arm: Option<usize>,
        slot: usize,
        jump: CompuId,
        value: ValueId,
        expected: ScalarType,
        found: ValueProtocol,
        use_site: ValueId,
    },
    #[error("parameter {pattern:?} requires protocol {expected}, found {found}")]
    Parameter { pattern: VPatId, expected: ValueProtocol, found: ValueProtocol },
    #[error("computation {compu:?} requires a codata protocol, found {found}")]
    ExpectedCodata { compu: CompuId, found: StackProtocol },
    #[error("computation {compu:?} expects observations {expected:?}, found {found:?}")]
    Observations { compu: CompuId, expected: Vec<DtorIdx>, found: Vec<DtorIdx> },
    #[error("computation {compu:?} has no branch for observation {tag:?}")]
    MissingObservation { compu: CompuId, tag: DtorIdx },
}

#[derive(Clone, Default)]
struct ValueFact {
    protocol: ValueProtocol,
    code: Option<EntryProtocol>,
    fields: Vec<ValueFact>,
}

impl ValueFact {
    fn with_protocol(protocol: ValueProtocol) -> Self {
        zydeco_foundation::stack::maybe_grow(|| {
            let fields = match &protocol {
                | ValueProtocol::Product(fields) => {
                    fields.iter().cloned().map(Self::with_protocol).collect()
                }
                | _ => Vec::new(),
            };
            Self { protocol, fields, code: None }
        })
    }

    fn product(fields: Vec<Self>) -> Self {
        Self {
            protocol: ValueProtocol::Product(
                fields.iter().map(|field| field.protocol.clone()).collect(),
            ),
            fields,
            code: None,
        }
    }

    fn with_code(code: EntryProtocol) -> Self {
        Self { code: Some(code), ..Self::default() }
    }
}

#[derive(Clone, Default)]
struct Context {
    values: HashMap<DefId, ValueFact>,
    stack: StackProtocol,
    source: prefix::Source,
}

pub(super) struct ProtocolValidator<'a> {
    arena: &'a SpsLowInnerArena,
    checks: flow::ArgumentChecks,
    prefixes: prefix::Prefixes,
}

impl<'a> ProtocolValidator<'a> {
    fn new(arena: &'a SpsLowInnerArena, code_values: SecondaryMap<ValueId, EntryKind>) -> Self {
        Self {
            arena,
            checks: flow::ArgumentChecks::new(code_values),
            prefixes: prefix::Prefixes::default(),
        }
    }

    pub(super) fn validate(
        arena: &'a SpsLowInnerArena, root: CompuId, code_values: SecondaryMap<ValueId, EntryKind>,
    ) -> Result<(), ProtocolError> {
        arena.protocols.validate()?;
        for value in arena
            .value_protocols
            .iter()
            .map(|(_, value)| value)
            .chain(arena.pattern_protocols.iter().map(|(_, value)| value))
        {
            arena.protocols.validate_value(value)?;
        }
        for (_, entry) in arena.entry_protocols.iter() {
            match entry {
                | EntryProtocol::Closure(stack) => arena.protocols.validate_stack(stack)?,
                | EntryProtocol::Continuation(value) => arena.protocols.validate_value(value)?,
            }
        }
        let cases = arena.case_protocols.iter().map(|(_, stack)| stack);
        for stack in cases.chain(arena.label_protocols.iter().map(|(_, stack)| stack)) {
            arena.protocols.validate_stack(stack)?;
        }
        let mut validator = Self::new(arena, code_values);
        validator.compu(root, Context::default())?;
        validator.checks.check(arena)?;
        validator.prefixes.check(arena)
    }

    fn check_stack(
        &self, compu: CompuId, expected: &StackProtocol, found: &StackProtocol,
    ) -> Result<(), ProtocolError> {
        if self.arena.protocols.stacks_agree(expected, found) {
            Ok(())
        } else {
            Err(ProtocolError::Stack { compu, expected: expected.clone(), found: found.clone() })
        }
    }

    fn check_value(
        &mut self, value: ValueId, expected: &ValueProtocol, found: &ValueProtocol,
    ) -> Result<(), ProtocolError> {
        self.checks.require(self.arena, value, expected)?;
        if self.arena.protocols.values_agree(expected, found) {
            Ok(())
        } else {
            Err(ProtocolError::Value { value, expected: expected.clone(), found: found.clone() })
        }
    }

    fn entry(
        &self, id: ValueId, parameters: EntryParameters,
    ) -> Result<EntryProtocol, ProtocolError> {
        let entry = self
            .arena
            .entry_protocols
            .get(id)
            .cloned()
            .unwrap_or_else(|| EntryProtocol::unknown(parameters.kind()));
        if entry.kind() != parameters.kind() {
            return Err(ProtocolError::EntryKind {
                block: id,
                expected: parameters.kind(),
                found: entry.kind(),
            });
        }
        Ok(entry)
    }

    fn parameter(&self, pattern: VPatId, found: &ValueProtocol) -> Result<(), ProtocolError> {
        if let Some(expected) = self.arena.pattern_protocols.get(pattern)
            && !self.arena.protocols.values_agree(expected, found)
        {
            return Err(ProtocolError::Parameter {
                pattern,
                expected: expected.clone(),
                found: found.clone(),
            });
        }
        Ok(())
    }

    fn bind(&self, id: VPatId, mut fact: ValueFact, context: &mut Context) {
        zydeco_foundation::stack::maybe_grow(|| {
            if let Some(protocol) = self.arena.pattern_protocols.get(id) {
                fact.protocol = fact.protocol.with_evidence(protocol);
                if fact.fields.is_empty() {
                    fact.fields = ValueFact::with_protocol(fact.protocol.clone()).fields;
                }
            }
            match &self.arena.vpats[&id] {
                | ValuePattern::Var(def) => {
                    context.values.insert(*def, fact);
                }
                | ValuePattern::Alias(Alias(patterns)) => {
                    for pattern in patterns {
                        self.bind(*pattern, fact.clone(), context);
                    }
                }
                | ValuePattern::VCons(product) => {
                    for (index, pattern) in product.items.iter().enumerate() {
                        let field = if fact.fields.len() == product.arity() {
                            fact.fields[index].clone()
                        } else {
                            ValueFact::default()
                        };
                        self.bind(*pattern, field, context);
                    }
                }
                | ValuePattern::Ctor(Ctor(_, pattern)) => {
                    self.bind(*pattern, ValueFact::default(), context)
                }
                | ValuePattern::Hole(_) | ValuePattern::Triv(_) => {}
            }
        })
    }

    fn value(&mut self, id: ValueId, context: &Context) -> Result<ValueFact, ProtocolError> {
        zydeco_foundation::stack::maybe_grow(|| {
            let mut fact = match &self.arena.values[&id] {
                | Value::Var(def) => context.values.get(def).cloned().unwrap_or_default(),
                | Value::Ext(ValueExt::Block(Block { label, entry, body })) => {
                    let protocol = self.entry(id, *entry)?;
                    let mut local = Context::default();
                    local.values.insert(*label, ValueFact::with_code(protocol.clone()));
                    self.bind(entry.environment(), ValueFact::default(), &mut local);
                    match &protocol {
                        | EntryProtocol::Closure(stack) => local.stack = stack.clone(),
                        | EntryProtocol::Continuation(value) => {
                            let EntryParameters::Continuation { result, .. } = entry else {
                                unreachable!()
                            };
                            self.parameter(*result, value)?;
                            self.bind(*result, ValueFact::with_protocol(value.clone()), &mut local);
                        }
                    }
                    self.compu(*body, local)?;
                    ValueFact::with_code(protocol)
                }
                | Value::Ext(ValueExt::ClosurePackage(ClosurePackage { environment, code })) => {
                    self.value(*environment, context)?;
                    let code = self.value(*code, context)?;
                    let stack = match code.code {
                        | Some(EntryProtocol::Closure(stack)) => stack,
                        | _ => StackProtocol::Unknown,
                    };
                    ValueFact::with_protocol(ValueProtocol::Thunk(Box::new(stack)))
                }
                | Value::VCons(product) => {
                    let fields = product
                        .items
                        .iter()
                        .map(|value| self.value(*value, context))
                        .collect::<Result<Vec<_>, _>>()?;
                    ValueFact::product(fields)
                }
                | Value::Triv(_) => ValueFact::with_protocol(ValueProtocol::Unit),
                | Value::Literal(literal) => ValueFact::with_protocol(match literal {
                    | Literal::Integer(value) => value
                        .integer_type()
                        .map(|ty| ValueProtocol::Primitive(PrimitiveType::Integer(ty)))
                        .unwrap_or_default(),
                    | Literal::Float(value) => {
                        ValueProtocol::Primitive(PrimitiveType::Float(value.float_type()))
                    }
                    | Literal::String(_) => ValueProtocol::Primitive(PrimitiveType::String),
                    | Literal::Char(_) => ValueProtocol::Primitive(PrimitiveType::Char),
                }),
                | Value::AddrOffset(AddrOffset { base, displacement }) => {
                    for (value, expected) in [
                        (*base, ValueProtocol::Address),
                        (
                            *displacement,
                            ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int)),
                        ),
                    ] {
                        let fact = self.value(value, context)?;
                        self.check_value(value, &expected, &fact.protocol)?;
                    }
                    ValueFact::with_protocol(ValueProtocol::Address)
                }
                | Value::Primitive(Primitive { operation, operands }) => {
                    let expected = ValueProtocol::Primitive(match operation {
                        | PrimitiveOp::Integer(ty, _) => PrimitiveType::Integer(*ty),
                        | PrimitiveOp::Float(ty, _) => PrimitiveType::Float(*ty),
                    });
                    for &operand in operands {
                        let fact = self.value(operand, context)?;
                        self.check_value(operand, &expected, &fact.protocol)?;
                    }
                    ValueFact::with_protocol(expected)
                }
                | Value::Ctor(Ctor(_, body)) => {
                    self.value(*body, context)?;
                    ValueFact::default()
                }
                | Value::Hole(_) => ValueFact::default(),
            };
            if let Some(protocol) = self.arena.value_protocols.get(id) {
                if matches!(self.arena.values[&id], Value::Ext(ValueExt::ClosurePackage(_))) {
                    self.check_value(id, protocol, &fact.protocol)?;
                }
                fact.protocol = fact.protocol.with_evidence(protocol);
                if fact.fields.is_empty() {
                    fact.fields = ValueFact::with_protocol(fact.protocol.clone()).fields;
                }
            }
            Ok(fact)
        })
    }

    fn stack(&mut self, id: StackId, context: &Context) -> Result<StackProtocol, ProtocolError> {
        zydeco_foundation::stack::maybe_grow(|| {
            Ok(match &self.arena.stacks[&id] {
                | Stack::Var(_) => {
                    self.prefixes.ambient(id, context.source);
                    context.stack.runtime_head().clone()
                }
                | Stack::Arg(Cons(value, rest)) => StackProtocol::Argument(
                    Box::new(self.value(*value, context)?.protocol),
                    Box::new(self.stack(*rest, context)?),
                ),
                | Stack::Tag(Cons(tag, rest)) => {
                    StackProtocol::Tag(tag.clone(), Box::new(self.stack(*rest, context)?))
                }
                | Stack::Ext(StackExt::ContinuationPackage(ContinuationPackage {
                    code,
                    residual,
                })) => {
                    let code = self.value(*code, context)?;
                    self.stack(*residual, context)?;
                    let value = match code.code {
                        | Some(EntryProtocol::Continuation(value)) => value,
                        | _ => ValueProtocol::Unknown,
                    };
                    StackProtocol::Continuation(Box::new(value))
                }
            })
        })
    }

    fn case(
        &mut self, id: CompuId, case: &SCoMatch, context: Context,
    ) -> Result<(), ProtocolError> {
        zydeco_foundation::stack::maybe_grow(|| {
            let SCoMatch { scrut, arms } = case;
            let supplied = self.stack(*scrut, &context)?;
            let expected = match self.arena.case_protocols.get(id) {
                | Some(expected) => {
                    self.check_stack(id, expected, &supplied)?;
                    expected
                }
                | None => &supplied,
            };
            let definition = match expected.runtime_head() {
                | StackProtocol::Codata(protocol) => {
                    let definition = self
                        .arena
                        .protocols
                        .get(*protocol)
                        .expect("protocol references were validated");
                    let expected = definition
                        .observations
                        .iter()
                        .map(|(tag, _)| tag.clone())
                        .collect::<Vec<_>>();
                    let found = arms.iter().map(|arm| arm.dtor.0.clone()).collect::<Vec<_>>();
                    if expected.len() != found.len()
                        || expected.iter().any(|tag| !found.contains(tag))
                    {
                        return Err(ProtocolError::Observations { compu: id, expected, found });
                    }
                    Some(definition)
                }
                | StackProtocol::Tag(tag, _) => {
                    if !arms.iter().any(|arm| &arm.dtor.0 == tag) {
                        return Err(ProtocolError::MissingObservation {
                            compu: id,
                            tag: tag.clone(),
                        });
                    }
                    None
                }
                | StackProtocol::Unknown | StackProtocol::Parameter(_) => None,
                | found => {
                    return Err(ProtocolError::ExpectedCodata { compu: id, found: found.clone() });
                }
            };
            for CoMatcher { dtor: Cons(tag, _), tail } in arms {
                let mut branch = context.clone();
                branch.source = self.prefixes.observation(*scrut, tag, *tail);
                let declared = definition
                    .and_then(|definition| definition.observation(tag))
                    .cloned()
                    .unwrap_or_default();
                branch.stack = match &supplied {
                    | StackProtocol::Tag(selected, rest) if selected == tag => {
                        rest.clone().with_evidence(&declared)
                    }
                    | _ => declared,
                };
                self.compu(*tail, branch)?;
            }
            Ok(())
        })
    }

    #[allow(clippy::too_many_lines)]
    fn compu(&mut self, mut id: CompuId, mut context: Context) -> Result<(), ProtocolError> {
        zydeco_foundation::stack::maybe_grow(|| {
            loop {
                self.checks.flow.record(self.arena, id);
                match &self.arena.compus[&id] {
                    | Computation::Memory(MemoryStep::Load { scalar, address, result, next }) => {
                        let address_fact = self.value(*address, &context)?;
                        self.check_value(
                            *address,
                            &ValueProtocol::Address,
                            &address_fact.protocol,
                        )?;
                        let protocol = ValueProtocol::from(*scalar);
                        self.parameter(*result, &protocol)?;
                        self.bind(*result, ValueFact::with_protocol(protocol), &mut context);
                        id = *next;
                    }
                    | Computation::Memory(MemoryStep::Store { scalar, address, value, next }) => {
                        let address_fact = self.value(*address, &context)?;
                        self.check_value(
                            *address,
                            &ValueProtocol::Address,
                            &address_fact.protocol,
                        )?;
                        let value_fact = self.value(*value, &context)?;
                        self.check_value(
                            *value,
                            &ValueProtocol::from(*scalar),
                            &value_fact.protocol,
                        )?;
                        id = *next;
                    }
                    | Computation::Hole(SHole(stack)) => {
                        self.stack(*stack, &context)?;
                        return Ok(());
                    }
                    | Computation::ExternCall(ExternCall { function, stack }) => {
                        let found = self.stack(*stack, &context)?;
                        if let ExternalFunction::Host(op) = function
                            && op.call_mode() == zydeco_abi::HostCallMode::Returning
                        {
                            let result = StackProtocol::Continuation(Box::default());
                            let expected = (0..op.arity()).fold(result, |rest, _| {
                                StackProtocol::Argument(Box::default(), Box::new(rest))
                            });
                            self.check_stack(id, &expected, &found)?;
                            self.prefixes.continuation(*stack, id, op.arity());
                        }
                        return Ok(());
                    }
                    | Computation::Ext(CompuExt::Jump(Jump { target, argument, stack })) => {
                        let code = self
                            .value(*target, &context)?
                            .code
                            .unwrap_or_else(|| EntryProtocol::unknown(argument.kind()));
                        let value = self.value(argument.word().1, &context)?;
                        let stack = self.stack(*stack, &context)?;
                        match code {
                            | EntryProtocol::Closure(expected) => {
                                self.check_stack(id, &expected, &stack)?
                            }
                            | EntryProtocol::Continuation(expected) => {
                                self.check_value(argument.word().1, &expected, &value.protocol)?
                            }
                        }
                        return Ok(());
                    }
                    // A label body runs on the stack each jump supplies, over the variables in scope.
                    | Computation::Ext(CompuExt::LetLabel(LetLabel {
                        label, body, tail, ..
                    })) => {
                        let stack =
                            self.arena.label_protocols.get(label).cloned().unwrap_or_default();
                        let source = prefix::Source::Label(*label);
                        self.compu(*body, Context { stack, source, ..context.clone() })?;
                        id = *tail;
                    }
                    | Computation::Ext(CompuExt::JumpLabel(jump @ JumpLabel { label, stack })) => {
                        let found = self.stack(*stack, &context)?;
                        if let Some(expected) = self.arena.label_protocols.get(label) {
                            self.check_stack(id, expected, &found)?;
                        }
                        self.checks.jump(self.arena, jump, &found)?;
                        self.prefixes.jump(jump);
                        return Ok(());
                    }
                    | Computation::ProductMatch(SProductMatch { scrut, binder, body })
                    | Computation::LetValue(LetValue { bindee: scrut, binder, tail: body }) => {
                        let value = self.value(*scrut, &context)?;
                        self.bind(*binder, value, &mut context);
                        id = *body;
                    }
                    | Computation::Compare(CompareBranch {
                        operation,
                        operands,
                        when_true,
                        when_false,
                    }) => {
                        for operand in operands {
                            let fact = self.value(*operand, &context)?;
                            self.check_value(
                                *operand,
                                &ValueProtocol::Primitive(operation.operand_type()),
                                &fact.protocol,
                            )?;
                        }
                        self.compu(*when_true, context.clone())?;
                        id = *when_false;
                    }
                    | Computation::CoprodMatch(SCoprodMatch { scrut, arms }) => {
                        self.value(*scrut, &context)?;
                        for Matcher { binder, tail } in arms {
                            let mut branch = context.clone();
                            self.bind(*binder, ValueFact::default(), &mut branch);
                            self.compu(*tail, branch)?;
                        }
                        return Ok(());
                    }
                    | Computation::LetStack(LetStack { bindee, tail, .. }) => {
                        context.stack = self.stack(*bindee, &context)?;
                        context.source = prefix::Source::Stack(*bindee);
                        id = *tail;
                    }
                    | Computation::LetArg(LetArg { binder: Cons(binder, _), bindee, tail }) => {
                        let stack = self.stack(*bindee, &context)?;
                        self.check_stack(
                            id,
                            &StackProtocol::Argument(Box::default(), Box::default()),
                            &stack,
                        )?;
                        let (value, rest) = match stack {
                            | StackProtocol::Argument(value, rest) => (*value, *rest),
                            | _ => (ValueProtocol::Unknown, StackProtocol::Unknown),
                        };
                        self.parameter(*binder, &value)?;
                        self.bind(*binder, ValueFact::with_protocol(value), &mut context);
                        context.stack = rest;
                        context.source = self.prefixes.argument(*bindee, *tail);
                        id = *tail;
                    }
                    | Computation::CoCase(case) => return self.case(id, case, context),
                    | Computation::Ext(CompuExt::OpenClosure(OpenClosure {
                        package,
                        environment,
                        code,
                        body,
                    })) => {
                        let value = self.value(*package, &context)?.protocol;
                        self.check_value(*package, &ValueProtocol::Thunk(Box::default()), &value)?;
                        let protocol = match value {
                            | ValueProtocol::Thunk(stack) => *stack,
                            | _ => StackProtocol::Unknown,
                        };
                        self.bind(*environment, ValueFact::default(), &mut context);
                        self.bind(
                            *code,
                            ValueFact::with_code(EntryProtocol::Closure(protocol)),
                            &mut context,
                        );
                        id = *body;
                    }
                    | Computation::Ext(CompuExt::OpenContinuation(OpenContinuation {
                        package,
                        code,
                        body,
                    })) => {
                        let stack = self.stack(*package, &context)?;
                        self.check_stack(id, &StackProtocol::Continuation(Box::default()), &stack)?;
                        self.prefixes.continuation(*package, id, 0);
                        let value = match stack {
                            | StackProtocol::Continuation(value) => *value,
                            | _ => ValueProtocol::Unknown,
                        };
                        self.bind(
                            *code,
                            ValueFact::with_code(EntryProtocol::Continuation(value)),
                            &mut context,
                        );
                        // Opening hides the saved extent. Only the provenance checker relates it
                        // to the eventual jump; there is no physical end-of-frame descriptor.
                        context.stack = StackProtocol::Unknown;
                        context.source = prefix::Source::Opaque;
                        id = *body;
                    }
                }
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        SpsFragment,
        low::{SpsLowProgram, SpsLowValidationError},
    };

    fn check_protocol(arena: SpsLowArena, root: CompuId, error: Option<ProtocolError>) {
        let checked = SpsLowProgram::try_new(arena, root, SpsFragment::Duplicating);
        match error {
            | None => checked.unwrap().validate().unwrap(),
            | Some(error) => {
                assert_eq!(checked.err(), Some(SpsLowValidationError::Protocol(error)))
            }
        }
    }

    fn check_integer_inputs(ty: IntegerType, found: PrimitiveType) {
        for bad in [None, Some(0), Some(1)] {
            let mut arena = SpsLowArena::default();
            let operands = [0, 1].map(|i| {
                let n: i32 = [7, 3][i];
                let input = if bad == Some(i) { found } else { PrimitiveType::Integer(ty) };
                let literal = match input {
                    | PrimitiveType::Integer(int) => {
                        Literal::Integer(IntegerLiteral::from_value(n.into(), int))
                    }
                    | PrimitiveType::Float(float) => {
                        Literal::Float(FloatLiteral::from(f64::from(n)).with_type(float).unwrap())
                    }
                    | PrimitiveType::Char => Literal::Char(char::from_digit(n as u32, 10).unwrap()),
                    | _ => unreachable!(),
                };
                literal.build(&mut arena, None)
            });
            let value =
                Primitive { operation: PrimitiveOp::Integer(ty, IntegerArithmetic::Sub), operands }
                    .build(&mut arena, None);
            let stack = Cons(value, StackVar.build(&mut arena, None)).build(&mut arena, None);
            let root = SHole(stack).build(&mut arena, None);
            check_protocol(
                arena,
                root,
                bad.map(|i| ProtocolError::Value {
                    value: operands[i],
                    expected: ValueProtocol::Primitive(PrimitiveType::Integer(ty)),
                    found: ValueProtocol::Primitive(found),
                }),
            );
        }
    }

    mod arguments;

    #[test]
    fn arithmetic_checks_tagged_and_boxed_operands_on_both_sides() {
        use IntegerType::{Int, Int64};
        check_integer_inputs(Int64, PrimitiveType::Integer(Int));
        check_integer_inputs(Int, PrimitiveType::Integer(Int64));
    }

    #[test]
    fn arithmetic_distinguishes_types_with_identical_storage() {
        use IntegerType::{Int32, Int64, UInt32, UInt64};
        check_integer_inputs(Int64, PrimitiveType::Integer(UInt64));
        check_integer_inputs(Int64, PrimitiveType::Float(FloatType::Float64));
        check_integer_inputs(Int32, PrimitiveType::Integer(UInt32));
        check_integer_inputs(UInt32, PrimitiveType::Float(FloatType::Float32));
        check_integer_inputs(Int64, PrimitiveType::Char);
    }

    #[test]
    fn arithmetic_uses_the_producer_protocol() {
        use IntegerType::{Int, Int64};
        #[derive(Clone, Copy)]
        enum Producer {
            Binding,
            Field,
            Nested,
        }
        for producer in [Producer::Binding, Producer::Field, Producer::Nested] {
            for ty in [Int64, Int] {
                let mut arena = SpsLowArena::default();
                let def = arena.admin.fresh_def();
                let literal = |n, ty| Literal::Integer(IntegerLiteral::from_value(n, ty));
                let sub = |ty, operands| Primitive {
                    operation: PrimitiveOp::Integer(ty, IntegerArithmetic::Sub),
                    operands,
                };
                let source = literal(7, ty).build(&mut arena, None);
                let operand = match producer {
                    | Producer::Nested => sub(ty, [source, literal(1, ty).build(&mut arena, None)])
                        .build(&mut arena, None),
                    | _ => def.build(&mut arena, None),
                };
                let value = sub(Int64, [operand, literal(3, Int64).build(&mut arena, None)])
                    .build(&mut arena, None);
                let stack = Cons(value, StackVar.build(&mut arena, None)).build(&mut arena, None);
                let tail = SHole(stack).build(&mut arena, None);
                let root = match producer {
                    | Producer::Nested => tail,
                    | Producer::Binding => {
                        LetValue { binder: def.build(&mut arena, None), bindee: source, tail }
                            .build(&mut arena, None)
                    }
                    | Producer::Field => {
                        let fields = vec![Triv.build(&mut arena, None), source];
                        let patterns =
                            vec![Hole.build(&mut arena, None), def.build(&mut arena, None)];
                        SProductMatch {
                            scrut: VCons::new(fields).build(&mut arena, None),
                            binder: VCons::new(patterns).build(&mut arena, None),
                            body: tail,
                        }
                        .build(&mut arena, None)
                    }
                };
                check_protocol(
                    arena,
                    root,
                    (ty != Int64).then_some(ProtocolError::Value {
                        value: operand,
                        expected: ValueProtocol::Primitive(PrimitiveType::Integer(Int64)),
                        found: ValueProtocol::Primitive(PrimitiveType::Integer(ty)),
                    }),
                );
            }
        }
    }

    #[test]
    fn arithmetic_permits_unknown_words_and_rejects_known_unit() {
        for known in [false, true] {
            let mut arena = SpsLowArena::default();
            let def = arena.admin.fresh_def();
            let pattern = def.build(&mut arena, None);
            if known {
                arena.inner.pattern_protocols.insert_new(pattern, ValueProtocol::Unit);
            }
            let operand = def.build(&mut arena, None);
            let three =
                Literal::Float(FloatLiteral::Float64(3f64.to_bits())).build(&mut arena, None);
            let value = Primitive {
                operation: PrimitiveOp::Float(FloatType::Float64, FloatArithmetic::Sub),
                operands: [operand, three],
            }
            .build(&mut arena, None);
            let stack = Cons(value, StackVar.build(&mut arena, None)).build(&mut arena, None);
            let tail = SHole(stack).build(&mut arena, None);
            let root = LetArg {
                binder: Cons(pattern, StackVar),
                bindee: StackVar.build(&mut arena, None),
                tail,
            }
            .build(&mut arena, None);
            check_protocol(
                arena,
                root,
                known.then_some(ProtocolError::Value {
                    value: operand,
                    expected: ValueProtocol::Primitive(PrimitiveType::Float(FloatType::Float64)),
                    found: ValueProtocol::Unit,
                }),
            );
        }
    }

    #[test]
    fn comparisons_check_both_operands_and_both_successor_protocols() {
        // Vary each input independently; a true first arm must not hide a bad second arm.
        for rejected in [None, Some(0), Some(1), Some(2), Some(3)] {
            let mut arena = SpsLowArena::default();
            let operands = [0, 1].map(|index| {
                let value = if rejected == Some(index) {
                    IntegerLiteral::UInt64(1)
                } else {
                    IntegerLiteral::Int64(1)
                };
                Literal::Integer(value).build(&mut arena, None)
            });
            let successors = [2, 3].map(|index| {
                let stack = StackVar.build(&mut arena, None);
                let tail = SHole(stack).build(&mut arena, None);
                let binder = Hole.build(&mut arena, None);
                let protocol = if rejected == Some(index) {
                    ValueProtocol::Unit
                } else {
                    ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int))
                };
                arena.inner.pattern_protocols.insert_new(binder, protocol);
                let bindee = StackVar.build(&mut arena, None);
                (
                    LetArg { binder: Cons(binder, StackVar), bindee, tail }.build(&mut arena, None),
                    binder,
                )
            });
            let root = CompareBranch {
                operation: ComparisonOp::Integer(IntegerType::Int64, ComparisonPredicate::Eq),
                operands,
                when_true: successors[0].0,
                when_false: successors[1].0,
            }
            .build(&mut arena, None);
            let context = Context {
                stack: StackProtocol::Argument(
                    Box::new(ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int))),
                    Box::default(),
                ),
                ..Context::default()
            };
            let checked =
                ProtocolValidator::new(&arena.inner, SecondaryMap::new()).compu(root, context);
            match rejected {
                | None => checked.unwrap(),
                | Some(index @ (0 | 1)) => assert!(
                    matches!(checked, Err(ProtocolError::Value { value, .. }) if value == operands[index])
                ),
                | Some(index) => assert!(
                    matches!(checked, Err(ProtocolError::Parameter { pattern, .. }) if pattern == successors[index - 2].1)
                ),
            }
        }
    }

    #[test]
    fn memory_steps_check_load_results_and_store_operands() {
        use memory::MemoryScalar;
        for store_type in [IntegerType::Int64, IntegerType::UInt64] {
            let mut arena = SpsLowArena::default();
            let base = arena.admin.fresh_def();
            let loaded = arena.admin.fresh_def();
            let address = base.build(&mut arena, None);
            let store_address = base.build(&mut arena, None);
            let value = loaded.build(&mut arena, None);
            let result = loaded.build(&mut arena, None);
            let stack = StackVar.build(&mut arena, None);
            let next = SHole(stack).build(&mut arena, None);
            let next = MemoryStep::Store {
                scalar: MemoryScalar::Integer(store_type),
                address: store_address,
                value,
                next,
            }
            .build(&mut arena, None);
            let root = MemoryStep::Load {
                scalar: MemoryScalar::Integer(IntegerType::Int64),
                address,
                result,
                next,
            }
            .build(&mut arena, None);
            let context = Context {
                values: HashMap::from([(base, ValueFact::with_protocol(ValueProtocol::Address))]),
                ..Context::default()
            };
            let checked =
                ProtocolValidator::new(&arena.inner, SecondaryMap::new()).compu(root, context);
            if store_type == IntegerType::Int64 {
                checked.unwrap();
            } else {
                assert!(
                    matches!(checked, Err(ProtocolError::Value { value: found, .. }) if found == value)
                );
            }
        }
    }

    #[test]
    fn address_offsets_check_operands_and_preserve_address_results() {
        for (base_protocol, displacement, valid) in [
            (ValueProtocol::Address, IntegerLiteral::Int(-7), true),
            (
                ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::UInt64)),
                IntegerLiteral::Int(0),
                false,
            ),
            (ValueProtocol::Address, IntegerLiteral::Int64(0), false),
        ] {
            let mut arena = SpsLowArena::default();
            let definition = arena.admin.fresh_def();
            let base = definition.build(&mut arena, None);
            let delta = Literal::Integer(displacement).build(&mut arena, None);
            let value = AddrOffset { base, displacement: delta }.build(&mut arena, None);
            let context = Context {
                values: HashMap::from([(definition, ValueFact::with_protocol(base_protocol))]),
                ..Context::default()
            };
            let result =
                ProtocolValidator::new(&arena.inner, SecondaryMap::new()).value(value, &context);
            if valid {
                assert_eq!(result.unwrap().protocol, ValueProtocol::Address);
            } else {
                let expected_value = if displacement.integer_type() == Some(IntegerType::Int) {
                    base
                } else {
                    delta
                };
                assert!(
                    matches!(result, Err(ProtocolError::Value { value, .. }) if value == expected_value)
                );
            }
        }
    }
}
