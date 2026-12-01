use std::path::PathBuf;

use zydeco_bench::manifest::{ScaleKind, SuiteCatalog, TierKind};

#[test]
fn repository_benchmark_suites_discover_and_cover_all_five_tiers() {
    let suites_dir = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("suites");
    let catalog = SuiteCatalog::discover(&suites_dir).expect("valid benchmark suites");
    let workloads = catalog.workloads().collect::<Vec<_>>();
    assert!(workloads.len() >= 5, "expected at least one workload per tier");

    for tier in TierKind::ALL {
        assert!(
            !catalog.select(Some(tier), None).is_empty(),
            "missing benchmark workload for tier `{tier}`"
        );
    }

    for spec in workloads {
        for scale in ScaleKind::ALL {
            assert!(
                spec.scales.contains_key(&scale),
                "workload `{}` missing `{scale}` scale",
                spec.id
            );
        }
    }
}
