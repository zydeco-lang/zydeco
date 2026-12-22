//! Run as a zydeco-statics example in each archived revision.
use std::{io, thread, time::Instant};
use zydeco_statics::{Computation, Tycker, Type};
use zydeco_surface::{
    scoped::{ResolveFolder, syntax::App},
    textual::{StrictParser, syntax::Parser},
};

fn main() {
    thread::Builder::new()
        .stack_size(64 << 20)
        .spawn(|| {
            for row in io::stdin().lines() {
                let row = row.unwrap();
                let (repeat, source) = row.split_once('\t').unwrap();
                let repeat: usize = repeat.parse().unwrap();
                let mut parser = Parser::new();
                let unit = StrictParser::source(source, &mut parser).unwrap();
                let (spans, textual) = parser.finish();
                let resolved = ResolveFolder::new(&spans, &textual).run_source(unit.root).unwrap();
                let scoped = resolved.arena.into_inner();
                let root = resolved.root;
                let spaces = Default::default();
                let check = || Tycker::new(&spaces, root, &spans, &scoped).check_source(root);

                // Inspect one warm-up result outside the timed loop.
                let arena = check().unwrap().statics;
                let nodes = arena.types_pre.len();
                let thunks = arena
                    .types_pre
                    .ids()
                    .filter(|&id| {
                        matches!(arena.normalized_at(id), Some(Type::App(App(head, _)))
                        if matches!(arena.normalized_at(*head), Some(Type::Thk(_))))
                    })
                    .count();
                let fixes = arena
                    .compus
                    .iter()
                    .filter(|(_, term)| matches!(term, Computation::Fix(_)))
                    .count();
                assert_eq!(scoped.binding_headers.iter().count(), fixes);
                drop(arena);
                let mut times = Vec::with_capacity(repeat);
                for i in 0..(repeat + 4) {
                    let start = Instant::now();
                    let result = check();
                    let ns = start.elapsed().as_nanos();
                    assert_eq!(result.unwrap().statics.types_pre.len(), nodes);
                    if i >= 4 {
                        times.push(ns);
                    }
                }
                times.sort_unstable();
                println!("{fixes},{nodes},{thunks},{}", times[repeat / 2]);
            }
        })
        .unwrap()
        .join()
        .unwrap();
}
