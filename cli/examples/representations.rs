//! Compare native product and closure sites for the local representation policies.
//! Each site contributes once, independent of its runtime execution count.

use std::path::PathBuf;
use zydeco_cli::{BackendProgram, CommandCompiler};
use zydeco_stackir::low::{
    representation::{RepresentationPolicy, RepresentationStrategy, Shared, UnboxingOpportunity},
    unbox::{CellCounts, LocalUnboxing},
};

/// A type-level policy experiment that needs no change to the analysis or emitters.
struct FieldLimit<P, const MAX: usize>(P);

impl<P: RepresentationPolicy, const MAX: usize> RepresentationPolicy for FieldLimit<P, MAX> {
    fn unbox(&self, opportunity: UnboxingOpportunity) -> bool {
        opportunity.fields <= MAX && self.0.unbox(opportunity)
    }
}

fn main() {
    if let Err(error) = Experiment::run() {
        eprintln!("{error}");
        std::process::exit(1);
    }
}

struct Experiment;

impl Experiment {
    fn run() -> Result<(), Box<dyn std::error::Error>> {
        let sources = std::env::args_os().skip(1).map(PathBuf::from).collect::<Vec<_>>();
        if sources.is_empty() {
            return Err("supply one or more executable Zydeco source paths".into());
        }
        println!(
            "source,policy,product_cells,product_payload_words,eliminated_cells,expanded_variables"
        );
        let compiler = CommandCompiler::default();
        for source in sources {
            let backend = compiler.lower(&source)?;
            for &strategy in RepresentationStrategy::ALL {
                Self::measure(&source, &backend, strategy.name(), &strategy);
            }
            Self::measure(&source, &backend, "shared-max-1", &FieldLimit::<_, 1>(Shared));
            Self::measure(&source, &backend, "shared-max-4", &FieldLimit::<_, 4>(Shared));
        }
        Ok(())
    }

    fn measure(
        source: &std::path::Path, backend: &BackendProgram, name: &str,
        policy: &impl RepresentationPolicy,
    ) {
        let unboxing = LocalUnboxing::with_policy(&backend.sps_low, policy);
        let cells = CellCounts::collect(&backend.sps_low, Some(&unboxing));
        println!(
            "{},{name},{},{},{},{}",
            source.display(),
            cells.products + cells.closures,
            cells.payload_words,
            cells.eliminated,
            unboxing.unboxed_vars.len()
        );
    }
}
