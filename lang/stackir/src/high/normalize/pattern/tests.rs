use super::*;
use crate::protocol::ValueProtocol;
use zydeco_foundation::{dense::DenseId, fold::Explicit};

struct Fixture {
    source: SpsArena,
    next_origin: usize,
}

impl Fixture {
    fn pattern(&mut self, pattern: impl Into<ValuePattern>) -> VPatId {
        let origin = crate::ir::VPatId::from_index(self.next_origin);
        self.next_origin += 1;
        pattern.into().build(&mut self.source, Some(origin))
    }

    fn normalization(mut self, binder: VPatId) -> Normalization {
        let value = Triv.build(&mut self.source, None);
        let stack = StackVar.build(&mut self.source, None);
        let tail = SReturn { stack, value }.build(&mut self.source, None);
        let stack = StackVar.build(&mut self.source, None);
        let root = Let { binder: Cons(binder, StackVar), bindee: stack, tail }
            .build(&mut self.source, None);
        let program =
            FragmentProgram::try_new(SpsProgram::new(self.source, root), SpsFragment::BranchJoin)
                .unwrap();
        Normalization::new(program)
    }
}

#[test]
fn pattern_copies_preserve_children_definitions_layouts_and_evidence() {
    let mut fixture = Fixture { source: SpsArena::default(), next_origin: 0 };
    let definition: DefId = fixture.source.admin.alloc_def(VarName::new("argument"));
    let variable = fixture.pattern(definition);
    let constructor =
        fixture.pattern(Ctor(CtorIdx { idx: 2, name: CtorName::new("+Item") }, variable));
    let hole = fixture.pattern(Hole);
    let unit = fixture.pattern(Triv);
    fixture.source.inner.pattern_protocols.insert_new(unit, ValueProtocol::Unit);
    let alias = fixture.pattern(Alias(ConsN(vec![hole], unit)));
    let inner_hole = fixture.pattern(Hole);
    let nested = fixture.pattern(VCons::new(vec![inner_hole]));
    let root = fixture.pattern(VCons::new(vec![constructor, alias, nested]));
    let mut norm = fixture.normalization(root);
    let empty = HashMap::new();
    let output = Explicit::run(&mut PatternFolder { norm: &mut norm, renamings: &empty }, root);
    assert_eq!(norm.arena.inner.vpats.len(), 8);
    let ValuePattern::VCons(VCons { items }) = &norm.arena.inner.vpats[&output] else {
        panic!("product")
    };
    assert_eq!(items.len(), 3);
    assert_eq!(norm.arena.admin.pattern_site(output), norm.source.admin.pattern_site(root));
    let ValuePattern::Ctor(Ctor(tag, child)) = &norm.arena.inner.vpats[&items[0]] else {
        panic!("constructor")
    };
    assert_eq!(tag.idx, 2);
    assert!(
        matches!(&norm.arena.inner.vpats[child], ValuePattern::Var(actual) if *actual == definition)
    );
    let ValuePattern::Alias(Alias(ConsN(head, tail))) = &norm.arena.inner.vpats[&items[1]] else {
        panic!("alias")
    };
    assert!(matches!(norm.arena.inner.vpats[&head[0]], ValuePattern::Hole(_)));
    assert!(matches!(norm.arena.inner.vpats[tail], ValuePattern::Triv(_)));
    assert_eq!(norm.arena.inner.pattern_protocols[tail], ValueProtocol::Unit);
    assert_eq!(norm.arena.admin.pattern_site(*tail), norm.source.admin.pattern_site(unit));
    assert!(
        matches!(&norm.arena.inner.vpats[&items[2]], ValuePattern::VCons(VCons { items }) if items.len() == 1)
    );
}

#[test]
fn empty_products_are_rejected_before_allocating_the_parent() {
    let mut fixture = Fixture { source: SpsArena::default(), next_origin: 0 };
    let hole = fixture.pattern(Hole);
    let unit = fixture.pattern(Triv);
    let root = fixture.pattern(VCons::new(vec![hole, unit]));
    let mut norm = fixture.normalization(root);
    let ValuePattern::VCons(product) = &mut norm.source.inner.vpats[&root] else { unreachable!() };
    product.items.clear();
    let empty = HashMap::new();
    let rejected = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        Explicit::run(&mut PatternFolder { norm: &mut norm, renamings: &empty }, root)
    }));
    let error = rejected.expect_err("an empty product cannot be reconstructed");
    let message = error
        .downcast_ref::<String>()
        .map(String::as_str)
        .or_else(|| error.downcast_ref::<&str>().copied());
    assert_eq!(message, Some("assertion failed: !items.is_empty()"));
    assert_eq!(norm.arena.inner.vpats.len(), 0);
}
