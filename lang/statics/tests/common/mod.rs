use zydeco_foundation::prelude::IdAllocator;
use zydeco_statics::{
    Alloc, Tycker,
    surface_syntax::{ScopedArena, SpanArena},
    syntax::*,
};

pub struct TestFixture;

impl TestFixture {
    pub fn run(test: impl FnOnce(&mut Tycker<'_>)) {
        let spans = SpanArena::new();
        let mut scoped = ScopedArena::default();
        let root = IdAllocator::<zydeco_surface::scoped::arena::ScopedScope>::new().alloc();
        scoped.terms.insert_new(root, zydeco_surface::scoped::syntax::Hole.into());
        test(&mut Tycker::new(&Default::default(), root, &spans, &scoped));
    }

    pub fn kinds(tycker: &mut Tycker<'_>) -> (KindId, KindId) {
        (Alloc::alloc(tycker, VType, (), &()), Alloc::alloc(tycker, CType, (), &()))
    }
}
