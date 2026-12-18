use super::*;
use crate::high::syntax::*;
use zydeco_foundation::{dense::DenseId, fold::Explicit};

struct Fixture {
    arena: high::SpsArena,
    next_origin: usize,
}

impl Fixture {
    fn new() -> Self {
        Self { arena: high::SpsArena::default(), next_origin: 0 }
    }

    fn pattern(&mut self, pattern: impl Into<high::ValuePattern>) -> high::VPatId {
        let origin = crate::ir::VPatId::from_index(self.next_origin);
        self.next_origin += 1;
        pattern.into().build(&mut self.arena, Some(origin))
    }

    fn program(mut self, binder: high::VPatId) -> FragmentProgram {
        let stack = StackVar.build(&mut self.arena, None);
        let value = Triv.build(&mut self.arena, None);
        let tail = SReturn { stack, value }.build(&mut self.arena, None);
        let bindee = StackVar.build(&mut self.arena, None);
        let root =
            Let { binder: Cons(binder, StackVar), bindee, tail }.build(&mut self.arena, None);
        FragmentProgram::try_new(SpsProgram::new(self.arena, root), SpsFragment::BranchJoin)
            .unwrap()
    }
}

#[test]
fn pattern_translation_preserves_binding_order_origins_layouts_and_protocols() {
    let mut fixture = Fixture::new();
    let def: DefId = fixture.arena.admin.alloc_def(VarName::new("argument"));
    let variable = fixture.pattern(def);
    let ctor = fixture.pattern(Ctor(CtorIdx { idx: 1, name: CtorName::new("+Item") }, variable));
    let other: DefId = fixture.arena.admin.alloc_def(VarName::new("second"));
    let second = fixture.pattern(other);
    let alias = fixture.pattern(Alias(ConsN(vec![ctor], second)));
    let unit = fixture.pattern(Triv);
    fixture.arena.inner.pattern_protocols.insert_new(unit, ValueProtocol::Unit);
    let inner_hole = fixture.pattern(Hole);
    let nested = fixture.pattern(VCons::new(vec![inner_hole]));
    let root = fixture.pattern(VCons::new(vec![alias, unit, nested]));
    let mut conversion = ClosureConversion::new(fixture.program(root));
    let translated = Explicit::run(&mut PatternFolder { conversion: &mut conversion }, root);
    assert_eq!(conversion.arena.inner.vpats.len(), 8);
    assert_eq!(
        translated.bindings.iter().map(|(source, _)| *source).collect::<Vec<_>>(),
        [def, other]
    );
    for (source, fresh) in &translated.bindings {
        assert_ne!(fresh, source);
    }
    let output = translated.pattern;
    assert_eq!(
        conversion.arena.admin.pattern_site(output),
        conversion.source.admin.pattern_site(root)
    );
    let low::ValuePattern::VCons(low::VCons { items }) = &conversion.arena.inner.vpats[&output]
    else {
        panic!()
    };
    assert_eq!(items.len(), 3);
    assert_eq!(conversion.arena.inner.pattern_protocols[&items[1]], ValueProtocol::Unit);
    assert_eq!(
        conversion.arena.admin.pattern_site(items[1]),
        conversion.source.admin.pattern_site(unit)
    );
    assert!(
        matches!(&conversion.arena.inner.vpats[&items[2]], low::ValuePattern::VCons(product) if product.items.len() == 1)
    );
}

#[test]
fn deep_pattern_translation_and_destruction_use_a_small_stack() {
    std::thread::Builder::new()
        .stack_size(512 * 1024)
        .spawn(|| {
            let mut fixture = Fixture::new();
            let def: DefId = fixture.arena.admin.alloc_def(VarName::new("argument"));
            let mut root = fixture.pattern(def);
            for _ in 0..8192 {
                let hole = fixture.pattern(Hole);
                root = fixture.pattern(Alias(ConsN(vec![root], hole)));
            }
            let mut conversion = ClosureConversion::new(fixture.program(root));
            let output = Explicit::run(&mut PatternFolder { conversion: &mut conversion }, root);
            assert_eq!(output.bindings.len(), 1);
            assert_eq!(output.bindings[0].0, def);
            assert_eq!(conversion.arena.inner.vpats.len(), 16385);
        })
        .unwrap()
        .join()
        .unwrap();
}

#[test]
fn empty_products_reject_the_parent_before_publishing() {
    let mut fixture = Fixture::new();
    let hole = fixture.pattern(Hole);
    let unit = fixture.pattern(Triv);
    let root = fixture.pattern(VCons::new(vec![hole, unit]));
    let mut conversion = ClosureConversion::new(fixture.program(root));
    let high::ValuePattern::VCons(product) = &mut conversion.source.inner.vpats[&root] else {
        panic!()
    };
    product.items.clear();
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        Explicit::run(&mut PatternFolder { conversion: &mut conversion }, root)
    }));
    let message = result.err().expect("an empty product is rejected");
    let message = message
        .downcast_ref::<&str>()
        .copied()
        .or_else(|| message.downcast_ref::<String>().map(String::as_str));
    assert_eq!(message, Some("assertion failed: !items.is_empty()"));
    assert_eq!(conversion.arena.inner.vpats.len(), 0);
}
