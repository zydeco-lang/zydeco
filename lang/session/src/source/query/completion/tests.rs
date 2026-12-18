use super::*;
use std::path::PathBuf;
use zydeco_statics::check::AnnotationCompatibility;
use zydeco_statics::fmt::{Formatter, Pretty};

struct Fixture {
    directory: tempfile::TempDir,
    session: CompilerSession,
    path: PathBuf,
    offset: usize,
}

impl Fixture {
    fn new(marked: &str) -> Self {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("main.zy");
        let mut fixture = Self { directory, session: CompilerSession::default(), path, offset: 0 };
        fixture.edit(marked);
        fixture
    }

    fn edit(&mut self, marked: &str) {
        self.offset = marked.find('¦').expect("a fixture needs a cursor");
        self.session.set_overlay(&self.path, marked.replacen('¦', "", 1)).unwrap();
    }

    fn with_dependency(mut self, name: &str, source: &str) -> Self {
        self.session.set_overlay(self.directory.path().join(name), source.to_owned()).unwrap();
        self
    }

    fn completion(&self) -> Arc<CompletionAnalysis> {
        self.session.complete(&self.path, self.offset).unwrap().unwrap_or_else(|| {
            panic!(
                "no term completion at {} in {:?}",
                self.offset,
                self.session.source_text(&self.path).unwrap()
            )
        })
    }

    fn local_names(&self) -> Vec<String> {
        // These fixtures exercise authored scope; default vocabulary is checked separately below.
        self.completion()
            .candidates
            .iter()
            .filter(|candidate| {
                !zydeco_surface::metadata::CorePrelude::closed_names()
                    .any(|name| name == candidate.name.as_str())
            })
            .map(|candidate| candidate.name.as_str().to_owned())
            .collect()
    }

    fn annotation(&self, name: &str) -> Option<String> {
        let completion = self.completion();
        let candidate =
            completion.candidates.iter().find(|candidate| candidate.name.as_str() == name)?;
        let semantics = completion.semantics.as_ref()?;
        let annotation = semantics.annotation(candidate.definition)?;
        let formatter = Formatter::new(&semantics.scoped, &semantics.statics);
        let mut rendered = String::new();
        annotation.pretty(&formatter).render_fmt(100, &mut rendered).ok()?;
        Some(rendered)
    }

    fn compatibility(&self, name: &str) -> Option<AnnotationCompatibility> {
        let completion = self.completion();
        let semantics = completion.semantics.as_ref()?;
        let definition = semantics
            .scoped
            .defs
            .iter()
            .find_map(|(definition, found)| (found.as_str() == name).then_some(*definition))?;
        Some(semantics.compatibility(definition))
    }

    fn assert_insertions(&mut self, completion: &CompletionAnalysis, cases: [(&str, bool); 2]) {
        for (candidate, accepted) in cases {
            let mut source = completion.source.clone();
            source.replace_range(completion.replacement.clone(), candidate);
            self.session.set_overlay(&self.path, source).unwrap();
            let analysis = self.session.analyze(&self.path).unwrap();
            assert_eq!(analysis.outcome().root().is_some(), accepted, "{candidate}");
            if !accepted {
                assert!(analysis.outcome().diagnostics().unwrap().iter().any(|diagnostic| {
                    diagnostic.code == zydeco_statics::TyckDiagnosticCode::TypeMismatch
                }));
            }
        }
    }

    fn check_package_copies(bind: impl Fn(&str, &str) -> String) {
        const COPY: &str = "let value = @(import(data)) in value";
        let a = r#"@[package(library, name(a))] (@[package(library, name(data))] 41, @(import("copy.zy")))"#;
        // Two files with identical text provide a control for the shared path.
        for file in ["other.zy", "copy.zy"] {
            let b = format!(
                r#"@[package(library, name(b))] (@[package(library, name(data))] "text", @(import("{file}")))"#
            );
            let bindings = bind(a, &b);
            for (ty, matching, other) in [("Int", "left", "right"), ("String", "right", "left")] {
                let source = format!("{bindings} in (_¦ : {ty})");
                let mut fixture = Self::new(&source)
                    .with_dependency("copy.zy", COPY)
                    .with_dependency("other.zy", COPY);
                let completion = fixture.completion();
                assert!(Arc::ptr_eq(&completion, &fixture.completion()));
                assert_eq!(fixture.local_names(), [matching], "{source}");
                assert_eq!(fixture.compatibility(matching), Some(AnnotationCompatibility::Equal));
                assert_eq!(fixture.compatibility(other), Some(AnnotationCompatibility::Mismatch));
                fixture.assert_insertions(&completion, [(matching, true), (other, false)]);
            }
        }
    }
}

#[test]
fn names_follow_lexical_proximity_and_shadowing() {
    let fixture = Fixture::new("let outer = 1 in let value = 2 in fn value => ¦");
    assert_eq!(fixture.local_names(), ["value", "outer"]);
    let completion = fixture.completion();
    let semantics = completion.semantics.as_ref().unwrap();
    let value = &completion.candidates[0];
    let origin = semantics.scoped.origins.source(&value.definition.into()).unwrap();
    let zydeco_surface::textual::syntax::EntityId::Def(_) = origin else {
        panic!("the winning definition must be an authored binder")
    };
    assert_eq!(value.distance, 0);
    assert_eq!(semantics.scoped.defs[&value.definition].as_str(), "value");
}

#[test]
fn package_annotation_preserves_its_cursor_and_enclosing_bindings() {
    let fixture = Fixture::new(
        r#"let outer = 1 in
        (#lib = @[package(library, name(lib))] val (inner : @(intrinsic(int))) => ¦)"#,
    );
    assert_eq!(fixture.local_names(), ["inner", "outer"]);
    assert!(fixture.annotation("inner").is_some());
}

#[test]
fn sequential_bindees_and_annotations_exclude_the_new_binder() {
    for source in [
        "let earlier = 1 in let later = ¦ in later",
        "let earlier = 1 in fn (later : ¦) => later",
        "do earlier <- ret 1; do later <- ret ¦; ret later",
        "let earlier = 1 in exists (later as ¦) . later",
    ] {
        assert_eq!(Fixture::new(source).local_names(), ["earlier"], "{source}");
    }
    assert_eq!(
        Fixture::new("let earlier = 1 in let later = 2 in ¦").local_names(),
        ["later", "earlier"]
    );
}

#[test]
fn dependent_parameters_see_only_preceding_parameters() {
    assert_eq!(Fixture::new("fn first (second : ¦) third => first").local_names(), ["first"]);
    assert_eq!(Fixture::new("pi First . pi (Second : ¦) . First").local_names(), ["First"]);
    assert_eq!(Fixture::new("sigma First . sigma (Second : ¦) . First").local_names(), ["First"]);
}

#[test]
fn recursive_binders_and_value_parameters_are_visible_in_their_bodies() {
    assert_eq!(Fixture::new("fix recurse => ¦").local_names(), ["recurse"]);
    assert_eq!(Fixture::new("val argument => ¦").local_names(), ["argument"]);
}

#[test]
fn block_wide_bindings_include_later_definitions_but_not_nested_blocks() {
    let fixture = Fixture::new(
        "begin let alpha = ¦ that let beta = 1 that (begin let hidden = 2 that hidden end) end",
    );
    assert_eq!(fixture.local_names(), ["alpha", "beta"]);
    assert_eq!(
        Fixture::new("begin let outer = 1 that begin let inner = 2 that ¦ end end").local_names(),
        ["inner", "outer"],
    );
}

#[test]
fn branches_do_not_leak_their_binders_to_siblings_or_the_enclosing_scope() {
    let fixture =
        Fixture::new("let outer = 1 in match missing | +A left => left | +B right => ¦ end");
    assert_eq!(fixture.local_names(), ["right", "outer"]);
    assert_eq!(
        Fixture::new("let outer = 1 in (match missing | +A left => left end, ¦)").local_names(),
        ["outer"],
    );
}

#[test]
fn unrelated_unbound_names_do_not_discard_the_cursor_scope() {
    for source in [
        "let value = 1 in (missing, _¦)",
        "let value = 1 in (_¦, missing)",
        "let broken = missing in let value = 1 in _¦",
    ] {
        let fixture = Fixture::new(source);
        assert!(fixture.local_names().iter().any(|name| name == "value"), "{source}");
        assert!(matches!(
            fixture.session.analyze(&fixture.path),
            Err(AnalysisError::Resolve { .. })
        ));
    }
}

#[test]
fn recovered_syntax_and_type_errors_keep_visible_names() {
    for source in ["let value = 1 in (?, ¦)", "let value = (1 : ()) in ¦", "fn untyped => ¦"] {
        let fixture = Fixture::new(source);
        assert_eq!(fixture.local_names().len(), 1, "{source}");
        assert!(fixture.completion().semantics.is_some(), "{source}");
    }
    assert_eq!(Fixture::new("fn untyped => ¦").local_names(), ["untyped"]);
}

#[test]
fn a_later_fatal_resolution_error_preserves_an_already_captured_scope() {
    let fixture = Fixture::new("let value = 1 in (¦, param invalid that invalid)");
    assert_eq!(fixture.local_names(), ["value"]);
    assert!(fixture.completion().semantics.is_none());
    assert!(matches!(
        fixture.session.analyze(&fixture.path),
        Err(AnalysisError::Source { .. }) | Err(AnalysisError::Resolve { .. })
    ));
}

#[test]
fn ordinary_definition_annotations_are_available_despite_the_completion_hole() {
    let fixture = Fixture::new("let value = 1 in ¦");
    assert_eq!(fixture.annotation("value").as_deref(), Some("Int"));
    assert_eq!(
        Fixture::new("let Number = @[intrinsic(int)] _ in ¦").annotation("Number").as_deref(),
        Some("VType"),
    );
}

#[test]
fn expected_annotations_rank_equal_names_and_filter_only_rigid_mismatches() {
    let fixture = Fixture::new(
        "let matching = 1 in let other = 'x' in val unknown => (_¦ : @[intrinsic(int)] _)",
    );
    assert_eq!(fixture.local_names(), ["matching", "unknown"]);
    assert_eq!(fixture.compatibility("matching"), Some(AnnotationCompatibility::Equal));
    assert_eq!(fixture.compatibility("unknown"), Some(AnnotationCompatibility::Unknown));
    assert_eq!(fixture.compatibility("other"), Some(AnnotationCompatibility::Mismatch));
    assert!(matches!(
        fixture.completion().semantics.as_ref().unwrap().typing.expectations(),
        [AnnId::Type(_)]
    ));
}

#[test]
fn unresolved_expected_types_keep_values_unknown_but_reject_type_names() {
    let fixture = Fixture::new(
        "let Number = @[intrinsic(int)] _ in let value = 1 in do result <- ret _¦; ret result",
    );
    assert_eq!(fixture.local_names(), ["value"]);
    assert_eq!(fixture.compatibility("value"), Some(AnnotationCompatibility::Unknown));
    assert_eq!(fixture.compatibility("Number"), Some(AnnotationCompatibility::Mismatch));
    assert!(matches!(
        fixture.completion().semantics.as_ref().unwrap().typing.expectations(),
        [AnnId::Type(_)]
    ));
}

#[test]
fn rigid_candidate_evidence_agrees_with_checking_the_inserted_name() {
    let mut fixture =
        Fixture::new("let matching = 1 in let other = 'x' in (_¦ : @[intrinsic(int)] _)");
    let completion = fixture.completion();
    assert_eq!(fixture.local_names(), ["matching"]);
    fixture.assert_insertions(&completion, [("matching", true), ("other", false)]);
}

#[test]
fn transparent_aliases_preserve_expected_annotation_equality() {
    let fixture = Fixture::new(
        "let Number = @[intrinsic(int)] _ in let Alias = Number in let value = 1 in (_¦ : Alias)",
    );
    assert_eq!(fixture.local_names(), ["value"]);
    assert_eq!(fixture.compatibility("value"), Some(AnnotationCompatibility::Equal));
    assert_eq!(fixture.compatibility("Alias"), Some(AnnotationCompatibility::Mismatch));
}

#[test]
fn cbpv_completion_checks_the_bare_name_without_implicit_return_or_force() {
    let bare = Fixture::new("let value = 1 in (_¦ : (@[intrinsic(ret)] _) (@[intrinsic(int)] _))");
    assert!(bare.local_names().is_empty());
    assert_eq!(bare.compatibility("value"), Some(AnnotationCompatibility::Mismatch));

    let returned =
        Fixture::new("let value = 1 in (ret _¦ : (@[intrinsic(ret)] _) (@[intrinsic(int)] _))");
    assert_eq!(returned.local_names(), ["value"]);
    assert_eq!(returned.compatibility("value"), Some(AnnotationCompatibility::Equal));

    let forced = Fixture::new(
        "let suspended = { ret 1 } in (! _¦ : (@[intrinsic(ret)] _) (@[intrinsic(int)] _))",
    );
    assert_eq!(forced.local_names(), ["suspended"]);
    assert_eq!(forced.compatibility("suspended"), Some(AnnotationCompatibility::Equal));
}

#[test]
fn changing_the_current_expected_type_changes_completion_evidence() {
    let mut fixture =
        Fixture::new("let number = 1 in let letter = 'x' in (_¦ : @[intrinsic(int)] _)");
    assert_eq!(fixture.local_names(), ["number"]);
    fixture.edit("let number = 1 in let letter = 'x' in (_¦ : @[intrinsic(char)] _)");
    assert_eq!(fixture.local_names(), ["letter"]);
    assert_eq!(fixture.compatibility("number"), Some(AnnotationCompatibility::Mismatch));
    assert_eq!(fixture.compatibility("letter"), Some(AnnotationCompatibility::Equal));
}

#[test]
fn synthesis_sites_keep_every_visible_annotation_unknown() {
    let fixture = Fixture::new("let matching = 1 in let other = 'x' in _¦");
    assert_eq!(fixture.local_names(), ["other", "matching"]);
    assert_eq!(fixture.compatibility("matching"), Some(AnnotationCompatibility::Unknown));
    assert_eq!(fixture.compatibility("other"), Some(AnnotationCompatibility::Unknown));
    assert!(fixture.completion().semantics.as_ref().unwrap().typing.expectations().is_empty());
}

#[test]
fn exact_prefix_match_remains_primary_over_type_evidence() {
    let fixture = Fixture::new("let item_equal = 1 in val item => (item¦ : @[intrinsic(int)] _)");
    assert_eq!(fixture.local_names(), ["item", "item_equal"]);
    assert_eq!(fixture.compatibility("item"), Some(AnnotationCompatibility::Unknown));
    assert_eq!(fixture.compatibility("item_equal"), Some(AnnotationCompatibility::Equal));
}

#[test]
fn a_companion_signature_supplies_the_root_expectation() {
    let fixture = Fixture::new("let matching = 1 in let other = 'x' in _¦")
        .with_dependency("main.zyi", "@(intrinsic(int))");
    assert_eq!(fixture.local_names(), ["matching"]);
    assert_eq!(fixture.compatibility("matching"), Some(AnnotationCompatibility::Equal));
    assert_eq!(fixture.compatibility("other"), Some(AnnotationCompatibility::Mismatch));
}

#[test]
fn package_copy_completion_checks_integer_package_first() {
    Fixture::check_package_copies(|a, b| format!("let ((_, left), (_, right)) = ({a}, {b})"));
}

#[test]
fn package_copy_completion_checks_string_package_first() {
    Fixture::check_package_copies(|a, b| format!("let ((_, right), (_, left)) = ({b}, {a})"));
}

#[test]
fn source_graph_copying_preserves_the_cursor_without_exporting_imported_locals() {
    let fixture = Fixture::new("let public = @[import(\"provider.zy\")] _ in ¦")
        .with_dependency("provider.zy", "let private = 1 in private")
        .with_dependency("provider.zyi", "@(intrinsic(int))");
    assert_eq!(fixture.local_names(), ["public"]);
    assert_eq!(fixture.annotation("public").as_deref(), Some("Int"));
}

#[test]
fn imported_sources_cannot_capture_the_importers_scope() {
    let fixture =
        Fixture::new("let secret = 1 in let imported = @[import(\"provider.zy\")] _ in ¦")
            .with_dependency("provider.zy", "secret");
    assert_eq!(fixture.local_names(), ["imported", "secret"]);
    assert!(fixture.annotation("imported").is_none());
    assert!(matches!(
        fixture.session.analyze(&fixture.path),
        Err(AnalysisError::Source { .. }) | Err(AnalysisError::Resolve { .. })
    ));
}

#[test]
fn discarded_import_payload_is_not_a_semantic_completion_site() {
    let fixture = Fixture::new("let local = 1 in @[import(\"provider.zy\")] ¦")
        .with_dependency("provider.zy", "1");
    assert!(fixture.session.complete(&fixture.path, fixture.offset).unwrap().is_none());
}

#[test]
fn prefix_filtering_uses_the_whole_token_edit_and_exact_matches_rank_first() {
    let fixture = Fixture::new("let value = 1 in let value_long = 2 in val¦ue_suffix");
    assert_eq!(fixture.local_names(), ["value_long", "value"]);
    let completion = fixture.completion();
    assert_eq!(&completion.source[completion.replacement.clone()], "value_suffix");
    let fixture = Fixture::new("let value = 1 in let value_long = 2 in value¦");
    assert_eq!(fixture.local_names(), ["value", "value_long"]);
    let fixture = Fixture::new("let value = 1 in let other = 2 in val¦");
    assert_eq!(fixture.local_names(), ["value"]);
    let completion = fixture.completion();
    assert_eq!(&completion.source[completion.replacement.clone()], "val");
}

#[test]
fn explicit_holes_are_replaced_and_do_not_become_a_name_prefix() {
    let fixture = Fixture::new("let value = 1 in _¦");
    assert_eq!(fixture.local_names(), ["value"]);
    let completion = fixture.completion();
    assert_eq!(&completion.source[completion.replacement.clone()], "_");
}

#[test]
fn binding_and_member_sites_do_not_offer_ordinary_names() {
    for source in [
        "let outer = 1 in fn ¦ => outer",
        "let outer = 1 in let ¦ = 2 in outer",
        "let outer = 1 in outer .fi¦eld",
        "let outer = 1 in outer #fi¦eld",
        "let outer = 1 in outer/fi¦eld",
        "let outer = 1 in +Con¦structor()",
    ] {
        let fixture = Fixture::new(source);
        assert!(
            fixture.session.complete(&fixture.path, fixture.offset).unwrap().is_none(),
            "{source}"
        );
    }
}

#[test]
fn invalid_and_opaque_cursors_are_rejected_without_affecting_valid_positions() {
    let fixture = Fixture::new("let value = 1 in \"🦀¦\"");
    assert!(matches!(
        fixture.session.complete(&fixture.path, fixture.offset),
        Err(CompletionError::Cursor(CompletionCursorError::OpaqueSource { .. }))
    ));
    assert!(matches!(
        fixture.session.complete(&fixture.path, fixture.offset - 1),
        Err(CompletionError::Cursor(CompletionCursorError::InvalidCharacterBoundary { .. }))
    ));
    assert!(matches!(
        fixture.session.complete(&fixture.path, usize::MAX),
        Err(CompletionError::Cursor(CompletionCursorError::OutOfBounds { .. }))
    ));
    for source in ["let value = 1 in /- ¦ -/", "let value = 1 in -- ¦", "let value = 1 in \"¦"] {
        let fixture = Fixture::new(source);
        assert!(matches!(
            fixture.session.complete(&fixture.path, fixture.offset),
            Err(CompletionError::Cursor(CompletionCursorError::OpaqueSource { .. }))
        ));
    }
    assert_eq!(Fixture::new("let value = 1 in /- 🦀 -/ ¦").local_names(), ["value"]);
}

#[test]
fn completion_does_not_replace_strict_analysis_or_accept_recovered_programs() {
    let fixture = Fixture::new("let value = 1 in val¦ue");
    let before = fixture.session.analyze(&fixture.path).unwrap();
    let source = fixture.session.source_text(&fixture.path).unwrap();
    assert_eq!(fixture.local_names(), ["value"]);
    let after = fixture.session.analyze(&fixture.path).unwrap();
    assert!(Arc::ptr_eq(&before, &after));
    assert_eq!(fixture.session.source_text(&fixture.path).unwrap(), source);

    let fixture = Fixture::new("let value = 1 in ¦");
    assert!(matches!(fixture.session.analyze(&fixture.path), Err(AnalysisError::Source { .. })));
    assert_eq!(fixture.local_names(), ["value"]);
    assert!(matches!(fixture.session.analyze(&fixture.path), Err(AnalysisError::Source { .. })));
}

#[test]
fn current_overlay_and_dependency_changes_invalidate_completion_results() {
    let mut fixture = Fixture::new("let old = 1 in ¦");
    let previous = fixture.completion();
    fixture.edit("let new = 2 in ¦");
    assert_eq!(fixture.local_names(), ["new"]);
    assert!(!Arc::ptr_eq(&previous, &fixture.completion()));

    let mut fixture = Fixture::new("let imported = @[import(\"provider.zy\")] _ in ¦")
        .with_dependency("provider.zy", "1");
    assert_eq!(fixture.annotation("imported").as_deref(), Some("Int"));
    fixture
        .session
        .set_overlay(fixture.directory.path().join("provider.zy"), "\"text\"".into())
        .unwrap();
    assert_eq!(fixture.annotation("imported").as_deref(), Some("String"));
}

#[test]
fn completion_uses_the_selected_project_and_package_context() {
    use crate::source::{PackageContext, Project};
    let mut fixture = Fixture::new("let value = @(import(data)) in val¦")
        .with_dependency("packages.zy", "@[package(library, name(std/data))] 42");
    let mut project = Project::new(vec![fixture.directory.path().join("packages.zy")]);
    let root = PackageContext::at_root(project.root);
    project.entry_context = Some(root.with_package(root.resolve(&"std".parse().unwrap()).unwrap()));
    let project = Arc::new(project);
    let complete = |fixture: &Fixture| {
        fixture
            .session
            .complete_in(&fixture.path, fixture.offset, project.clone())
            .unwrap()
            .unwrap()
    };
    let completion = complete(&fixture);
    assert_eq!(
        completion.candidates.iter().map(|candidate| candidate.name.as_str()).collect::<Vec<_>>(),
        ["value"]
    );
    assert!(completion.semantics.is_some());
    assert!(fixture.session.query_counters().snapshot().check_unit > 0);
    fixture.session.query_counters().reset();
    assert!(Arc::ptr_eq(&completion, &complete(&fixture)));

    // Rebuild the edited root, but keep the resolved package dependency.
    fixture.edit("let value = @(import(data)) in (val¦ : Int)");
    let edited = complete(&fixture);
    assert!(!Arc::ptr_eq(&completion, &edited));
    assert_eq!(edited.candidates[0].name.as_str(), "value");
    let semantics = edited.semantics.as_ref().unwrap();
    assert_eq!(
        semantics.compatibility(edited.candidates[0].definition),
        AnnotationCompatibility::Equal
    );
    assert_eq!(fixture.session.query_counters().snapshot().check_unit, 0);
    assert!(fixture.session.complete(&fixture.path, fixture.offset).is_err());
}

#[test]
fn default_names_are_available_ranked_after_authored_names_and_shadowable() {
    let fixture = Fixture::new("let value = 1 in ¦");
    let completion = fixture.completion();
    assert_eq!(completion.candidates[0].name.as_str(), "value");
    let defaults = completion.candidates[1..]
        .iter()
        .map(|candidate| candidate.name.as_str())
        .collect::<std::collections::BTreeSet<_>>();
    assert_eq!(defaults, zydeco_surface::metadata::CorePrelude::closed_names().collect());
    assert!(completion.implicit_os);
    assert_eq!(fixture.annotation("Int").as_deref(), Some("VType"));
    let shadow = Fixture::new("let Int = Unit in In¦");
    let completion = shadow.completion();
    let int =
        completion.candidates.iter().find(|candidate| candidate.name.as_str() == "Int").unwrap();
    assert!(!completion.semantics.as_ref().unwrap().scoped.is_prelude_definition(int.definition));
    assert_eq!(
        completion.candidates.iter().filter(|candidate| candidate.name.as_str() == "Int").count(),
        1
    );
}

#[test]
fn opt_out_removes_default_completions_but_preserves_authored_names() {
    let fixture = Fixture::new("let Int = Unit in @[prelude(none)] ¦");
    let completion = fixture.completion();
    assert_eq!(
        completion.candidates.iter().map(|candidate| candidate.name.as_str()).collect::<Vec<_>>(),
        ["Int"]
    );
    assert!(!completion.implicit_os);
    assert!(Fixture::new("@[prelude(none)] ¦").completion().candidates.is_empty());
}
