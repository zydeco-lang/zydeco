use crate::high::syntax::*;
use crate::{SpsFragment, ir};
pub use zydeco_abi::HostCallMode;

impl ExternalFunction {
    /// Wrap an external call in an SPS closure compiled under `fragment`, for the core term at
    /// `site`.
    pub fn make_function<Arena>(
        self, fragment: SpsFragment, site: Option<ir::TermId>, arena: &mut Arena,
    ) -> ValueId
    where
        Arena: AsMut<SpsArena>,
    {
        let Some(function) = self.expand(fragment, arena) else {
            let stack = StackVar.build(arena, site);
            let body = ExternCall { function: self, stack }.build(arena, site);
            return Closure { stack: StackVar, body }.build(arena, site);
        };
        if let Some(site) = site {
            arena.as_mut().admin.value_sites.insert_new(function, site);
        }
        function
    }

    /// Spell out a function that needs no call. Core only names it, so its body has no site.
    fn expand<Arena: AsMut<SpsArena>>(
        &self, fragment: SpsFragment, arena: &mut Arena,
    ) -> Option<ValueId> {
        let ExternalFunction::Host(op) = *self else { return None };
        if let Some(operation) = PrimitiveOp::from_host(op) {
            Some(Primitive::make_function(arena, operation))
        } else if let Some(operation) = ComparisonOp::from_host(op) {
            Some(CompareBranch::make_function(arena, operation, fragment))
        } else if op == HostOp::Builtin(BuiltinValueRole::MemoryOffset) {
            Some(AddrOffset::make_function(arena))
        } else {
            let access = memory::MemoryAccess::from_host(op)?;
            Some(MemoryStep::make_function(arena, access, fragment))
        }
    }
}

impl Primitive {
    /// Materialize the pure two-argument arithmetic body directly so lowering and normalization
    /// never go through a host-call ABI for primitives.
    fn make_function<Arena: AsMut<SpsArena>>(arena: &mut Arena, operation: PrimitiveOp) -> ValueId {
        use crate::protocol::ValueProtocol;
        let [first, second] = ["__primitive_first__", "__primitive_second__"]
            .map(|name| arena.as_mut().admin.alloc_def(VarName::new(name)));
        let value = Primitive {
            operation,
            operands: [first.build(arena, None), second.build(arena, None)],
        }
        .build(arena, None);
        let stack = StackVar.build(arena, None);
        let body = SReturn { stack, value }.build(arena, None);
        let scalar = match operation {
            | PrimitiveOp::Integer(integer, _) => PrimitiveType::Integer(integer),
            | PrimitiveOp::Float(float, _) => PrimitiveType::Float(float),
        };
        let protocol = ValueProtocol::Primitive(scalar);
        let body = [first, second].into_iter().rev().fold(body, |tail, def| {
            let binder = def.build(arena, None);
            arena.as_mut().inner.pattern_protocols.insert_new(binder, protocol.clone());
            let bindee = StackVar.build(arena, None);
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(arena, None)
        });
        let function = Closure { stack: StackVar, body }.build(arena, None);
        arena.as_mut().inner.builtin_functions.insert_new(function, operation.host());
        function
    }
}

impl CompareBranch {
    /// Keep primitive selection in the builtin body, including at escaping uses
    /// and when optional normalization is disabled.
    fn make_function<Arena: AsMut<SpsArena>>(
        arena: &mut Arena, operation: ComparisonOp, fragment: SpsFragment,
    ) -> ValueId {
        use crate::protocol::ValueProtocol;
        let [first, second, when_true, when_false] =
            ["__compare_first__", "__compare_second__", "__compare_true__", "__compare_false__"]
                .map(|name| arena.as_mut().admin.alloc_def(VarName::new(name)));
        let [when_true_body, when_false_body] = [when_true, when_false].map(|def| {
            let thunk = def.build(arena, None);
            let stack = StackVar.build(arena, None);
            SForce { thunk, stack }.build(arena, None)
        });
        let operands = [first, second].map(|def| def.build(arena, None));
        let branch = CompareBranch {
            operation,
            operands,
            when_true: when_true_body,
            when_false: when_false_body,
        }
        .build(arena, None);
        // Both successors consume the ambient stack, which only the branch-join fragment names.
        let body = if fragment == SpsFragment::BranchJoin {
            let bindee = StackVar.build(arena, None);
            Let { binder: StackVar, bindee, tail: branch }.build(arena, None)
        } else {
            branch
        };
        let scalar = ValueProtocol::Primitive(operation.operand_type());
        let body = [
            (first, scalar.clone()),
            (second, scalar),
            (when_true, ValueProtocol::Thunk(Box::default())),
            (when_false, ValueProtocol::Thunk(Box::default())),
        ]
        .into_iter()
        .rev()
        .fold(body, |tail, (def, protocol)| {
            let binder = def.build(arena, None);
            arena.as_mut().inner.pattern_protocols.insert_new(binder, protocol);
            let bindee = StackVar.build(arena, None);
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(arena, None)
        });
        let function = Closure { stack: StackVar, body }.build(arena, None);
        arena.as_mut().inner.builtin_functions.insert_new(function, operation.host());
        function
    }
}

impl MemoryStep {
    fn make_function<Arena: AsMut<SpsArena>>(
        arena: &mut Arena, access: memory::MemoryAccess, fragment: SpsFragment,
    ) -> ValueId {
        use crate::protocol::ValueProtocol;
        use memory::AccessKind;
        let protocol = ValueProtocol::from(access.scalar);
        let [address, value, success] =
            ["__memory_address__", "__memory_value__", "__memory_success__"]
                .map(|name| arena.as_mut().admin.alloc_def(VarName::new(name)));
        let thunk = success.build(arena, None);
        let stack = StackVar.build(arena, None);
        let next = if access.kind == AccessKind::Load {
            let value: ValueId = value.build(arena, None);
            let frame = Cons(value, stack).build(arena, None);
            // The full fragment names the loaded value's frame before resuming the success thunk.
            if fragment == SpsFragment::Full {
                let ambient = StackVar.build(arena, None);
                let tail = SForce { thunk, stack: ambient }.build(arena, None);
                Let { binder: StackVar, bindee: frame, tail }.build(arena, None)
            } else {
                SForce { thunk, stack: frame }.build(arena, None)
            }
        } else {
            SForce { thunk, stack }.build(arena, None)
        };
        let address_value = address.build(arena, None);
        let body = match access.kind {
            | AccessKind::Load => {
                let result = value.build(arena, None);
                arena.as_mut().inner.pattern_protocols.insert_new(result, protocol.clone());
                MemoryStep::Load { scalar: access.scalar, address: address_value, result, next }
            }
            | AccessKind::Store => MemoryStep::Store {
                scalar: access.scalar,
                address: address_value,
                value: value.build(arena, None),
                next,
            },
        }
        .build(arena, None);
        let operands = [
            Some((address, ValueProtocol::Address)),
            (access.kind == AccessKind::Store).then_some((value, protocol)),
            Some((success, ValueProtocol::Unknown)),
        ];
        let body = operands.into_iter().flatten().rev().fold(body, |tail, (def, protocol)| {
            let binder = def.build(arena, None);
            arena.as_mut().inner.pattern_protocols.insert_new(binder, protocol);
            let bindee = StackVar.build(arena, None);
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(arena, None)
        });
        let function = Closure { stack: StackVar, body }.build(arena, None);
        arena.as_mut().inner.builtin_functions.insert_new(function, access.host());
        function
    }
}

impl AddrOffset {
    /// Materialize the builtin's pure body even when optional normalization is disabled.
    fn make_function<Arena: AsMut<SpsArena>>(arena: &mut Arena) -> ValueId {
        use crate::protocol::ValueProtocol;

        let [base, displacement] = ["__address_base__", "__byte_displacement__"]
            .map(|name| arena.as_mut().admin.alloc_def(VarName::new(name)));
        let value = AddrOffset {
            base: base.build(arena, None),
            displacement: displacement.build(arena, None),
        }
        .build(arena, None);
        let stack = StackVar.build(arena, None);
        let body = SReturn { stack, value }.build(arena, None);
        let body = [
            (displacement, ValueProtocol::Primitive(PrimitiveType::Integer(IntegerType::Int))),
            (base, ValueProtocol::Address),
        ]
        .into_iter()
        .fold(body, |tail, (def, protocol)| {
            let binder = def.build(arena, None);
            arena.as_mut().inner.pattern_protocols.insert_new(binder, protocol);
            let bindee = StackVar.build(arena, None);
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(arena, None)
        });
        let function = Closure { stack: StackVar, body }.build(arena, None);
        arena
            .as_mut()
            .inner
            .builtin_functions
            .insert_new(function, HostOp::Builtin(BuiltinValueRole::MemoryOffset));
        function
    }
}
