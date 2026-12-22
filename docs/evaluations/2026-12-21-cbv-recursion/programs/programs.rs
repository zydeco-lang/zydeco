//! Recheck the resolved import graph of each CBV program as a single source.
use std::{io, path::Path, thread, time::Instant};
use zydeco_session::CompilerSession;
use zydeco_statics::{Computation, Tycker, Type};
use zydeco_surface::scoped::syntax::{App, Term};

fn main() {
    thread::Builder::new()
        .stack_size(64 << 20)
        .spawn(|| {
            for row in io::stdin().lines() {
                let row = row.unwrap();
                let (repeat, path) = row.split_once('\t').unwrap();
                let repeat: usize = repeat.parse().unwrap();
                let session = CompilerSession::with_working_directory(Path::new("."));
                let analysis = session.analyze(path).unwrap();
                assert!(analysis.outcome().root().is_some());
                let graph = analysis.graph();
                let file = &graph.sources[&graph.root];
                let scoped = analysis.scoped();
                // run_unit wraps the root in a let binding for the synthetic prelude import.
                let mut roots = scoped.terms.iter().filter_map(|(id, term)| {
                    let Term::Let(binding) = term else { return None };
                    (scoped.origins.source(&id.into()) == Some(file.root.into())
                        && matches!(scoped.terms[&binding.bindee], Term::SourceBoundary(_))
                        && scoped.origins.source(&binding.bindee.into()).is_none())
                    .then_some(id)
                });
                let root = roots.next().unwrap();
                assert!(roots.next().is_none());
                let spans = analysis.spans();
                let spaces = Default::default();
                let check = || Tycker::new(&spaces, root, spans, scoped).check_source(root);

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
