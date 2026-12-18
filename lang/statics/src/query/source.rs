//! Coarse source and completion checking queries.

use super::*;
use std::sync::Arc;

/// The complete result of checking one source snapshot.
#[derive(Clone, Debug)]
pub struct TyckOutput {
    /// The immutable name-resolved arena used during checking.
    pub scoped: Arc<su::ScopedArena>,
    /// The recoverable checking outcome.
    pub outcome: SourceCheckOutcome,
}

impl TyckOutput {
    /// Check one resolved snapshot. Only a caller with tracked inputs can memoize this result.
    pub fn check_resolved(
        db: &dyn TyckDb, spans: &su::SpanArena, scoped: Arc<su::ScopedArena>, root: su::TermId,
    ) -> Self {
        let checker = Tycker::new(db.generated_def_spaces(), root, spans, &scoped);
        let outcome = checker.check_source_outcome(root);
        Self { scoped, outcome }
    }
}

/// Exact resolved cursor identity and definitions to compare in one disposable check.
#[salsa::tracked]
pub struct CompletionInput<'db> {
    #[tracked]
    #[returns(copy)]
    pub target: su::TermId,
    #[tracked]
    #[returns(ref)]
    pub definitions: Vec<su::DefId>,
}

/// Completion evidence and the source arenas owning every annotation it mentions.
#[derive(Clone, Debug)]
pub struct CompletionTyckOutput {
    pub source: TyckOutput,
    pub typing: CompletionTyping,
}

// A tracked snapshot may share its complete typed arena until LRU eviction.
// The outcome owns its arenas and diagnostics without database-tied references.
#[salsa::tracked(returns(clone), no_eq, unsafe(non_salsa_values), lru = 1)]
pub fn check_source<'db>(db: &'db dyn TyckDb, data: ScopedData<'db>) -> TyckOutput {
    TyckOutput::check_resolved(db, data.spans(db), Arc::clone(data.scoped(db)), data.root(db))
}

/// Compile an explicit boundary without changing the ordinary source-import query.
#[salsa::tracked(returns(clone), no_eq, unsafe(non_salsa_values), lru = 1)]
pub fn check_library<'db>(
    db: &'db dyn TyckDb, data: ScopedData<'db>, contract: zydeco_surface::metadata::LibraryContract,
) -> Result<crate::CheckedLibrary, crate::LibraryCheckError> {
    let root = data.root(db);
    let mut tycker = Tycker::new(db.generated_def_spaces(), root, data.spans(db), data.scoped(db));
    let root = tycker.run_judgments(root);
    tycker.finish_judgments();
    let root = root
        .and_then(|root| tycker.finish_check().map(|()| root))
        .map_err(|_| crate::LibraryCheckError::Checking(tycker.error_diagnostics()))?;
    let exports = tycker.prepare_library(root, &contract)?;
    tycker.strip_checker_state();
    Ok(crate::CheckedLibrary { exports })
}

/// Prepare one native initializer without replacing ordinary source import semantics.
#[salsa::tracked(returns(clone), no_eq, unsafe(non_salsa_values), lru = 1)]
pub fn check_unit<'db>(
    db: &'db dyn TyckDb, data: ScopedData<'db>,
) -> Result<crate::CheckedUnit, crate::LibraryCheckError> {
    let root = data.root(db);
    let mut tycker = Tycker::new(db.generated_def_spaces(), root, data.spans(db), data.scoped(db));
    let root = tycker.run_judgments(root);
    tycker.finish_judgments();
    let root = root
        .and_then(|root| tycker.finish_check().map(|()| root))
        .map_err(|_| crate::LibraryCheckError::Checking(tycker.error_diagnostics()))?;
    let initializer = tycker.prepare_unit(root)?;
    tycker.strip_checker_state();
    Ok(crate::CheckedUnit { initializer })
}

/// Check current recovered syntax and compare names before transient environments are released.
#[salsa::tracked(returns(clone), no_eq, unsafe(non_salsa_values), lru = 1)]
pub fn check_completion<'db>(
    db: &'db dyn TyckDb, data: ScopedData<'db>, completion: CompletionInput<'db>,
) -> CompletionTyckOutput {
    let root = data.root(db);
    let scoped = Arc::clone(data.scoped(db));
    let mut tycker = Tycker::new(db.generated_def_spaces(), root, data.spans(db), &scoped);
    tycker.set_completion_target(completion.target(db));
    let result = tycker.run_source(root);
    let typing =
        tycker.completion_typing(completion.definitions(db)).expect("completion capture active");
    let outcome = tycker.into_source_outcome(result);
    CompletionTyckOutput { source: TyckOutput { scoped, outcome }, typing }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::check::tests::TestDb;
    use zydeco_foundation::arena::IdAllocator;

    #[salsa::tracked(returns(copy))]
    fn tracked_triv<'db>(db: &'db dyn TyckDb, term: InternedTerm<'db>) -> ScopedData<'db> {
        let root = term.id(db);
        let mut scoped = su::ScopedArena::default();
        scoped.terms.insert_new(root, su::Triv.into());
        ScopedData::new(db, Arc::default(), Arc::new(scoped), root)
    }

    #[test]
    fn direct_checks_leave_the_tracked_source_memo_intact() {
        let db = TestDb::default();
        let root = IdAllocator::<su::ScopedScope>::new().alloc();
        let data = tracked_triv(&db, InternedTerm::new(&db, root));
        let before = check_source(&db, data).outcome.into_result().unwrap();

        let mut other = su::ScopedArena::default();
        other.terms.insert_new(root, su::Hole.into());
        let direct = TyckOutput::check_resolved(&db, data.spans(&db), Arc::new(other), root);
        assert!(matches!(direct.outcome, SourceCheckOutcome::Rejected(_)));

        let after = check_source(&db, data).outcome.into_result().unwrap();
        assert!(Arc::ptr_eq(&before.statics, &after.statics));
    }
}
