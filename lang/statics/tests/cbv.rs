use zydeco_statics::{TyckDiagnosticCode, Tycker};
use zydeco_surface::{
    scoped::ResolveFolder,
    textual::{StrictParser, syntax as t},
};

#[test]
fn cbv_requires_total_bindings_even_in_a_previously_marked_arena() {
    for (body, site) in [
        ("let +T() = (+F() : B) in 0", "+T()"),
        ("let +T() = (+F() : B) that 0", "+T()"),
        ("fn (+T() : B) => 0", "+T() : B"),
        ("((fn (+T()) => 0) : B -> I)", "+T()"),
        ("param (+T() : B) that 0", "+T() : B"),
        ("fn (f : pi (+T() : B) . I) => 0", "+T() : B"),
        ("let fix f (+T() : B) : I = 0 in 0", "+T() : B"),
    ] {
        let source = format!(
            "@[cbv] (let V = @(intrinsic(vtype)) that
            let I : V = @(intrinsic(int)) that
            let B : V = data | +T : @(intrinsic(unit)) | +F : @(intrinsic(unit)) end that {body})"
        );
        let mut parser = t::Parser::new();
        let unit = StrictParser::source(&source, &mut parser).unwrap();
        let (spans, textual) = parser.finish();
        let resolved = ResolveFolder::new(&spans, &textual).run_source(unit.root).unwrap();
        let mut arena = resolved.arena.into_inner();
        // Mark even the inner patterns reached after stripping a parameter annotation.
        arena.partial_binders.extend(textual.pats.iter().map(|(id, _)| *id));
        let checker = Tycker::new(&Default::default(), resolved.root, &spans, &arena);
        let Err(diagnostics) = checker.check_source(resolved.root) else {
            panic!("accepted a refutable CBV binder in {body}");
        };
        let error = diagnostics
            .iter()
            .find(|d| d.code == TyckDiagnosticCode::RefutableBinding)
            .unwrap_or_else(|| panic!("{body}: {diagnostics:?}"));
        assert_eq!(&source[error.primary.as_ref().unwrap().span.range()], site, "{body}");
        assert!(error.message.contains("`match`"));
        assert!(!error.message.contains("@[partial]"));
    }
}
