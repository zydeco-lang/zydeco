use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::Arc,
};
use tower_lsp::lsp_types::{
    Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DocumentSymbol, Hover,
    HoverContents, Location, MarkupContent, MarkupKind, NumberOrString, Position,
    PrepareRenameResponse, Range, SemanticToken, SymbolKind, TextEdit, Url, WorkspaceEdit,
};
use zydeco_foundation::{
    arena::ArenaAccess,
    span::{FileId, FileMap, LineCol, SourceMap},
};
use zydeco_session::{
    AnalysisError, CompilerSession, ProgramAnalysis, SourceDiagnosticSite, SourceLoadErrors,
    source::SourcePath,
};
use zydeco_statics::{
    arena::StaticsArena,
    fmt::{Formatter, SealedTypeEquation},
    syntax::{AbstId, AnnId, TermAnnId, TermId as TypedTermId},
};
use zydeco_surface::{
    scoped::arena::ScopedArena,
    scoped::syntax::{DefId, EntityId, TermId},
};
use zydeco_syntax::Pretty;

use crate::{
    cursor::RangeEnd,
    hover::{
        HoverLineWidth, HoverOptions, HoverSignature, SealedTypeEquationPreview,
        TypeDefinitionLink, TypeDefinitionPreview,
    },
    progress::{AnalysisProgress, SourceDiscovery},
    rename::{RenameRejection, Renamer},
    semantic::SemanticHighlighter,
    span_index::SpanIndex,
    type_links::TypeReferenceCollector,
};

/// Compiler analysis state for one editor root.
pub(crate) struct ProjectState {
    analysis: Arc<ProgramAnalysis>,
    /// The analyzed root, for fact lookups against the session's memoized
    /// queries.
    root: PathBuf,
    root_file_id: FileId,
    path_to_file: HashMap<PathBuf, FileId>,
    file_uris: Vec<Option<Url>>,
    span_index: SpanIndex,
    semantic_tokens: Vec<SemanticToken>,
}

#[derive(Copy, Clone)]
struct SymbolOccurrence {
    definition: DefId,
    range: Range,
}

#[derive(Copy, Clone, Debug)]
enum ProjectFailureOrigin {
    Compiler,
    Cajun,
}

impl ProjectFailureOrigin {
    fn source(self) -> &'static str {
        match self {
            | Self::Compiler => "zydeco",
            | Self::Cajun => "cajun",
        }
    }
}

/// A failed refresh retaining every compiler diagnostic and its provenance.
#[derive(Debug)]
pub(crate) struct ProjectFailure {
    diagnostics: Vec<ProjectDiagnostic>,
}

impl ProjectFailure {
    fn from_source_error(error: &SourceLoadErrors) -> Self {
        Self {
            diagnostics: error
                .diagnostics()
                .into_iter()
                .map(|diagnostic| ProjectDiagnostic::compiler(diagnostic.message, diagnostic.site))
                .collect(),
        }
    }

    fn from_analysis_error(error: &AnalysisError) -> Self {
        Self {
            diagnostics: error
                .diagnostics()
                .into_iter()
                .map(|diagnostic| ProjectDiagnostic::compiler(diagnostic.message, diagnostic.site))
                .collect(),
        }
    }

    pub(crate) fn internal(message: impl Into<String>) -> Self {
        Self {
            diagnostics: vec![ProjectDiagnostic {
                message: message.into(),
                site: None,
                origin: ProjectFailureOrigin::Cajun,
            }],
        }
    }

    /// The failures for the file at `path`. `read` gives the text of a source file.
    pub(crate) fn diagnostics(
        &self, path: Option<&Path>, read: impl Fn(&Path) -> Option<String>,
    ) -> Vec<Diagnostic> {
        self.diagnostics.iter().map(|diagnostic| diagnostic.diagnostic(path, &read)).collect()
    }
}

/// A failed project refresh that retains compiler source provenance.
#[derive(Debug)]
struct ProjectDiagnostic {
    message: String,
    site: Option<SourceDiagnosticSite>,
    origin: ProjectFailureOrigin,
}

impl ProjectDiagnostic {
    fn compiler(message: impl Into<String>, site: Option<SourceDiagnosticSite>) -> Self {
        Self { message: message.into(), site, origin: ProjectFailureOrigin::Compiler }
    }

    fn range(site: &SourceDiagnosticSite, file: &FileMap) -> Option<Range> {
        Some(Range::new(
            ProjectState::position(file.line_col_utf16(site.range().start)?),
            ProjectState::position(file.line_col_utf16(site.range().end)?),
        ))
    }

    fn diagnostic(
        &self, published_path: Option<&Path>, read: &impl Fn(&Path) -> Option<String>,
    ) -> Diagnostic {
        let identity =
            |path: &Path| SourcePath::identity(path).unwrap_or_else(|_| path.to_path_buf());
        let mut range = None;
        let mut message = self.message.clone();
        if let Some(site) = &self.site {
            let file = read(site.path()).map(|source| FileMap::local(source, None));
            if published_path.is_some_and(|path| identity(path) == identity(site.path())) {
                range = file.and_then(|file| Self::range(site, &file));
            } else {
                // A range always lies in the published file, so the message says where this is.
                let start = file.and_then(|file| file.line_col_utf16(site.range().start));
                let start = start.map(|start| format!(":{start}")).unwrap_or_default();
                message = format!("{}{start}: {message}", site.path().display());
            }
        }
        Diagnostic {
            range: range.unwrap_or_default(),
            severity: Some(DiagnosticSeverity::ERROR),
            source: Some(self.origin.source().to_owned()),
            message,
            ..Diagnostic::default()
        }
    }
}

impl ProjectState {
    #[cfg(test)]
    pub(crate) fn load(
        source_path: &Path, overrides: &HashMap<PathBuf, String>,
    ) -> Result<(Self, CompilerSession), ProjectFailure> {
        Self::load_with_progress(source_path, overrides, |_| {})
    }

    #[cfg(test)]
    pub(crate) fn load_with_progress(
        source_path: &Path, overrides: &HashMap<PathBuf, String>,
        progress: impl FnMut(AnalysisProgress),
    ) -> Result<(Self, CompilerSession), ProjectFailure> {
        let mut session = CompilerSession::default();
        overrides.iter().try_for_each(|(path, source)| {
            session
                .set_overlay(path, source.clone())
                .map_err(|error| ProjectFailure::from_source_error(&error.into()))
        })?;
        Self::load_from_session(source_path, &session, progress).map(|project| (project, session))
    }

    pub(crate) fn load_from_session(
        source_path: &Path, session: &CompilerSession, mut progress: impl FnMut(AnalysisProgress),
    ) -> Result<Self, ProjectFailure> {
        let graph = session
            .graph(source_path)
            .map_err(|error| ProjectFailure::from_source_error(&error))?;
        let source_count = graph.sources.len();
        graph.sources.iter().enumerate().for_each(|(index, (_, source))| {
            progress(AnalysisProgress::Loading(SourceDiscovery {
                path: source.path.clone(),
                discovered: index + 1,
            }))
        });
        progress(AnalysisProgress::Parsing { source_count });
        progress(AnalysisProgress::Resolving { source_count });
        progress(AnalysisProgress::Tycking { source_count });
        let analysis = session
            .analyze(source_path)
            .map_err(|error| ProjectFailure::from_analysis_error(&error))?;
        let source_map = analysis
            .spans()
            .source_map()
            .ok_or_else(|| ProjectFailure::internal("the analyzed program omitted a source map"))?;
        let slot_count =
            source_map.files().iter().map(|file| file.id().0 as usize + 1).max().unwrap_or(0);
        let mut path_to_file = HashMap::with_capacity(source_map.files().len());
        let mut file_uris = vec![None; slot_count];
        for file in source_map.files() {
            let file_path = file.path();
            if !file_path.as_os_str().is_empty() {
                let normalized = SourcePath::identity(&file_path).unwrap_or(file_path);
                let uri = Url::from_file_path(&normalized).ok();
                path_to_file.insert(normalized, file.id());
                if let Some(slot) = file_uris.get_mut(file.id().0 as usize) {
                    *slot = uri;
                }
            }
        }
        let root = SourcePath::identity(source_path).unwrap_or_else(|_| source_path.to_path_buf());
        let root_file_id = path_to_file.get(&root).copied().ok_or_else(|| {
            ProjectFailure::internal(format!("the parsed program omitted `{}`", root.display()))
        })?;
        let root_file = source_map.file(root_file_id).ok_or_else(|| {
            ProjectFailure::internal(format!("the parsed program omitted `{}`", root.display()))
        })?;
        let scoped = analysis.scoped();
        let span_index = SpanIndex::build(analysis.spans(), scoped);
        // Materialize ephemerally for initial semantic highlighting; hover
        // re-materializes on demand so switching files lets Salsa's LRU drop
        // old StaticsArenas.
        let statics = session
            .materialize_arena(&analysis)
            .map_err(|error| ProjectFailure::from_analysis_error(&error))?;
        progress(AnalysisProgress::Highlighting { path: root.clone() });
        let semantic_tokens = SemanticHighlighter::compiler_refined(
            root_file.source(),
            root_file_id,
            root_file,
            analysis.spans(),
            scoped,
            Some(&statics),
        );
        drop(statics);

        Ok(Self {
            analysis,
            root,
            root_file_id,
            path_to_file,
            file_uris,
            span_index,
            semantic_tokens,
        })
    }

    pub(crate) fn definition(&self, file_path: &Path, position: Position) -> Option<Location> {
        let occurrence = self.symbol_at(file_path, position)?;
        self.definition_location(occurrence.definition)
    }

    pub(crate) fn references(
        &self, file_path: &Path, position: Position, include_declaration: bool,
    ) -> Option<Vec<Location>> {
        let definition = self.symbol_at(file_path, position)?.definition;
        let declaration =
            include_declaration.then(|| self.definition_range(definition)).into_iter().flatten();
        let locations = declaration
            .chain(self.use_ranges(definition))
            .filter_map(|(file, bytes)| self.location(file, bytes));
        Some(Self::ordered_locations(locations.collect()))
    }

    /// Offer the identifier under or immediately before the position for interactive renaming.
    ///
    /// Names introduced by data, codata, and comatch arms resolve during type
    /// checking rather than name resolution, so they have no resolver-backed
    /// occurrence set and are not offered.
    pub(crate) fn prepare_rename(
        &self, file_path: &Path, position: Position,
    ) -> Option<PrepareRenameResponse> {
        let occurrence = self.symbol_at(file_path, position)?;
        self.renamable_definition(occurrence.definition).ok()?;
        let placeholder = self.scoped().defs[&occurrence.definition].as_str().to_owned();
        Some(PrepareRenameResponse::RangeWithPlaceholder { range: occurrence.range, placeholder })
    }

    /// Rewrite the definition and every resolved use of the symbol under or immediately before
    /// the position, across all files of the analyzed import closure.
    pub(crate) fn rename(
        &self, file_path: &Path, position: Position, new_name: &str,
    ) -> Result<WorkspaceEdit, RenameRejection> {
        let SymbolOccurrence { definition, .. } =
            self.symbol_at(file_path, position).ok_or(RenameRejection::Unresolved)?;
        let declaration = self.renamable_definition(definition)?;
        let renamer = Renamer::adopt(self.scoped().defs[&definition].as_str(), new_name)?;
        let edits = std::iter::once(declaration).chain(self.use_ranges(definition)).filter_map(
            |(file, name)| {
                let pun = self.span_index.file(file.id())?.pun_at(name.start);
                let (bytes, new_text) = renamer.rewrite(file.source(), name, pun);
                let Location { uri, range } = self.location(file, bytes)?;
                Some((uri, TextEdit { range, new_text }))
            },
        );
        Ok(Renamer::workspace_edit(edits))
    }

    /// The definition site of a symbol that a rename can rewrite at every occurrence.
    fn renamable_definition(
        &self, definition: DefId,
    ) -> Result<(&FileMap, std::ops::Range<usize>), RenameRejection> {
        if self.is_implicit_definition(definition) {
            return Err(RenameRejection::Synthesized);
        }
        if self.binder_definitions(definition).any(|copy| self.span_index.is_implicitly_used(copy))
        {
            let name = self.scoped().defs[&definition].as_str().to_owned();
            return Err(RenameRejection::ImplicitlyUsed { name });
        }
        self.definition_range(definition).ok_or(RenameRejection::Synthesized)
    }

    pub(crate) fn hover(
        &self, session: &CompilerSession, file_path: &Path, position: Position,
        options: HoverOptions,
    ) -> Option<Hover> {
        let symbol = self.symbol_at_with_range_end(file_path, position, options.range_end);
        let term = if symbol.is_none() {
            Some(self.term_at(file_path, position, options.range_end)?)
        } else {
            None
        };
        let statics = session.materialize_arena(&self.analysis).ok()?;
        if let Some(occurrence) = symbol
            && let Some(hover) =
                self.symbol_hover(session, &statics, &occurrence, options.line_width)
        {
            return Some(hover);
        }
        let (term, range) =
            term.or_else(|| self.term_at(file_path, position, options.range_end))?;
        self.term_hover_at(&statics, term, range, options.line_width)
    }

    fn symbol_hover(
        &self, session: &CompilerSession, statics: &StaticsArena, occurrence: &SymbolOccurrence,
        line_width: HoverLineWidth,
    ) -> Option<Hover> {
        let name = &self.scoped().defs[&occurrence.definition];
        let annotation =
            session.annotation_of_def(&self.root, occurrence.definition).ok().flatten()?;
        let formatter = Formatter::new(self.scoped(), statics);
        let definition_type =
            session.type_definition_of_def(&self.root, occurrence.definition).ok().flatten();
        let annotation_width =
            HoverSignature::annotation_width(name.as_str(), line_width, definition_type.is_some());
        let mut annotation_text = String::new();
        annotation.pretty(&formatter).render_fmt(annotation_width, &mut annotation_text).ok()?;
        let definition = definition_type.and_then(|definition| {
            let mut rendered = String::new();
            definition
                .pretty(&formatter)
                .render_fmt(HoverSignature::nested_width(line_width), &mut rendered)
                .ok()?;
            Some(TypeDefinitionPreview::new(rendered))
        });
        let displayed_definition =
            definition.as_ref().filter(|definition| definition.is_expanded()).and(definition_type);
        let references = TypeReferenceCollector::collect(statics, annotation, displayed_definition);
        let definitions = references
            .definitions()
            .filter(|definition| *definition != occurrence.definition)
            .filter_map(|definition| self.type_definition_link(definition));
        let sealed_types = references
            .sealed_types()
            .filter(|sealed| statics.abst_hints.get(sealed).copied() != Some(occurrence.definition))
            .filter_map(|sealed| {
                self.sealed_type_equation(statics, sealed, &formatter, line_width)
            });
        let mut signature =
            HoverSignature::with_definitions(name.as_str(), &annotation_text, definitions)
                .with_definition(definition)
                .with_sealed_types(sealed_types)
                .markdown();
        if self.is_implicit_definition(occurrence.definition) {
            signature.push_str("\n\nProvided by the core prelude (implicit by default).");
        }
        Some(Hover {
            contents: HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: signature,
            }),
            range: Some(occurrence.range),
        })
    }

    fn term_at(
        &self, file_path: &Path, position: Position, range_end: RangeEnd,
    ) -> Option<(TermId, Range)> {
        let file_id = self.file_id_for(file_path)?;
        let file_map = self.file_map(file_id)?;
        let offset =
            file_map.offset_utf16(LineCol { line: position.line, column: position.character })?;
        let (term, bytes) = self.span_index.file(file_id)?.term_at(offset, range_end)?;
        let range = Self::byte_range_in_file(file_map, bytes)?;
        Some((term, range))
    }

    fn term_hover_at(
        &self, statics: &StaticsArena, term: TermId, range: Range, line_width: HoverLineWidth,
    ) -> Option<Hover> {
        let (checked, annotation) = match statics.term_annotation(term)? {
            | TermAnnId::Value(term, annotation) => {
                (TypedTermId::Value(term), AnnId::Type(annotation))
            }
            | TermAnnId::Compu(term, annotation) => {
                (TypedTermId::Compu(term), AnnId::Type(annotation))
            }
            | TermAnnId::Type(term, kind) => (TypedTermId::Type(term), AnnId::Kind(kind)),
            | TermAnnId::Kind(_) | TermAnnId::Hole(_) => return None,
        };
        let formatter = Formatter::new(self.scoped(), statics);
        let mut rendered = String::new();
        checked.pretty(&formatter).render_fmt(line_width.columns(), &mut rendered).ok()?;
        let label = Self::term_label(rendered, line_width);
        let mut annotation_text = String::new();
        annotation
            .pretty(&formatter)
            .render_fmt(
                HoverSignature::annotation_width(&label, line_width, false),
                &mut annotation_text,
            )
            .ok()?;
        let references = TypeReferenceCollector::collect(statics, annotation, None);
        let definitions =
            references.definitions().filter_map(|definition| self.type_definition_link(definition));
        let sealed_types = references.sealed_types().filter_map(|sealed| {
            self.sealed_type_equation(statics, sealed, &formatter, line_width)
        });
        let signature = HoverSignature::with_definitions(&label, &annotation_text, definitions)
            .with_sealed_types(sealed_types)
            .markdown();
        Some(Hover {
            contents: HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: signature,
            }),
            range: Some(range),
        })
    }

    /// The columns a term label leaves for the annotation it introduces.
    const MIN_ANNOTATION_COLUMNS: usize = 20;

    /// Label a hovered term by its rendered form, eliding to `…` when the
    /// rendering spans lines or crowds out the annotation. The editor already
    /// shows the hovered source, so the hover keeps only the type.
    fn term_label(rendered: String, line_width: HoverLineWidth) -> String {
        let budget = line_width.columns().saturating_sub(Self::MIN_ANNOTATION_COLUMNS + 3);
        let fits = !rendered.contains('\n') && rendered.chars().count() <= budget;
        if fits { rendered } else { "…".to_owned() }
    }

    pub(crate) fn document_symbols(&self, file_path: &Path) -> Vec<DocumentSymbol> {
        let Some(file_id) = self.file_id_for(file_path) else {
            return Vec::new();
        };
        let Some(file_map) = self.file_map(file_id) else {
            return Vec::new();
        };
        let Some(file_index) = self.span_index.file(file_id) else {
            return Vec::new();
        };
        let defs = &self.scoped().defs;
        file_index
            .document_symbols()
            .filter_map(|(definition, bytes)| {
                let name = defs.get(definition)?;
                let range = Self::byte_range_in_file(file_map, bytes.clone())?;
                Some(Self::document_symbol(name.as_str().to_owned(), range))
            })
            .collect()
    }

    pub(crate) fn semantic_tokens(&self, file_path: &Path) -> Option<Vec<SemanticToken>> {
        (self.file_id_for(file_path) == Some(self.root_file_id))
            .then(|| self.semantic_tokens.clone())
    }

    pub(crate) fn diagnostics(&self, file_path: &Path) -> Vec<Diagnostic> {
        let Some(file_id) = self.file_id_for(file_path) else {
            return Vec::new();
        };
        let Some(file_map) = self.file_map(file_id) else {
            return Vec::new();
        };
        let mut diagnostics = self
            .analysis
            .warnings()
            .into_iter()
            .filter(|site| self.file_id_for(site.path()) == Some(file_id))
            .filter_map(|site| {
                Some(Diagnostic {
                    range: Self::byte_range_in_file(file_map, site.warning.range().clone())?,
                    severity: Some(DiagnosticSeverity::WARNING),
                    code: Some(NumberOrString::String(site.warning.code().to_owned())),
                    source: Some("zydeco".to_owned()),
                    message: format!("{}. {}", site.warning.message(), site.warning.note()),
                    ..Diagnostic::default()
                })
            })
            .collect::<Vec<_>>();
        if let (Some(type_diagnostics), Some(source_map)) =
            (self.analysis.outcome().diagnostics(), self.source_map())
        {
            diagnostics.extend(type_diagnostics.iter().filter_map(|diagnostic| {
                // LSP diagnostics require a real per-file range. An internal failure without a
                // source anchor remains available to non-file frontends instead of being
                // misrepresented at the beginning of the root document.
                let primary = diagnostic.primary.as_ref()?;
                let (primary_file, primary_bytes) = source_map.range(primary.span)?;
                if primary_file.id() != file_id {
                    return None;
                }
                let range = Self::byte_range_in_file(primary_file, primary_bytes)?;
                let related_information = diagnostic
                    .related
                    .iter()
                    .filter_map(|related| {
                        let (related_file, related_bytes) = source_map.range(related.span)?;
                        let uri = self.file_uri(related_file.id())?.clone();
                        Some(DiagnosticRelatedInformation {
                            location: Location {
                                uri,
                                range: Self::byte_range_in_file(related_file, related_bytes)?,
                            },
                            message: related.message.clone(),
                        })
                    })
                    .collect::<Vec<_>>();
                let message = match diagnostic.help.as_slice() {
                    | [] => diagnostic.message.clone(),
                    | help => format!("{}\n\nHelp: {}", diagnostic.message, help.join("\nHelp: ")),
                };
                Some(Diagnostic {
                    range,
                    severity: Some(DiagnosticSeverity::ERROR),
                    code: Some(NumberOrString::String(diagnostic.code.to_string())),
                    source: Some("zydeco".to_owned()),
                    message,
                    related_information: (!related_information.is_empty())
                        .then_some(related_information),
                    ..Diagnostic::default()
                })
            }));
        }
        diagnostics
    }

    pub(crate) fn document_links(
        &self, file_path: &Path,
    ) -> Vec<tower_lsp::lsp_types::DocumentLink> {
        crate::document_links::ImportDocumentLinks::new(self.analysis.graph()).for_file(file_path)
    }

    /// Shared lookup for symbol commands: accept either identifier edge without extending its range.
    fn symbol_at(&self, file_path: &Path, position: Position) -> Option<SymbolOccurrence> {
        self.symbol_at_with_range_end(file_path, position, RangeEnd::Inclusive)
    }

    /// The same occurrence lookup with an explicit endpoint policy, used by configurable hover.
    fn symbol_at_with_range_end(
        &self, file_path: &Path, position: Position, range_end: RangeEnd,
    ) -> Option<SymbolOccurrence> {
        let file_id = self.file_id_for(file_path)?;
        let file_map = self.file_map(file_id)?;
        let offset =
            file_map.offset_utf16(LineCol { line: position.line, column: position.character })?;
        let (definition, bytes) = self.span_index.file(file_id)?.symbol_at(offset, range_end)?;
        let range = Self::byte_range_in_file(file_map, bytes)?;
        Some(SymbolOccurrence { definition, range })
    }

    /// Prelude binders have annotation origins rather than editable identifier tokens.
    fn is_implicit_definition(&self, definition: DefId) -> bool {
        self.scoped().is_prelude_definition(definition)
    }

    fn definition_location(&self, definition: DefId) -> Option<Location> {
        let (file, bytes) = self.definition_range(definition)?;
        self.location(file, bytes)
    }

    fn definition_range(&self, definition: DefId) -> Option<(&FileMap, std::ops::Range<usize>)> {
        if self.scoped().is_default_prelude_definition(definition) {
            return None;
        }
        self.entity_range(definition.into())
    }

    /// Every scoped definition of the binder that introduces `definition`.
    ///
    /// Lowering gives a binder one definition for each scope that sees it. `let fix` binds its name
    /// inside the recursive body and again after it, and an annotated parameter is bound in the body
    /// and again in the signature. The copies share the binder's source range, which also identifies
    /// them across separately resolved units of one file.
    fn binder_definitions(&self, definition: DefId) -> impl Iterator<Item = DefId> + '_ {
        let copies = self
            .entity_range(definition.into())
            .and_then(|(file, range)| Some(self.span_index.file(file.id())?.definitions_at(&range)))
            .unwrap_or_default();
        // Prelude overrides share one annotation range without sharing a binder, so they are not
        // indexed and stand for themselves.
        std::iter::once(definition)
            .chain(copies.iter().map(|(copy, _)| *copy).filter(move |copy| *copy != definition))
    }

    /// Where the symbol is used, whichever scoped definition of its binder a use resolves to.
    fn use_ranges(
        &self, definition: DefId,
    ) -> impl Iterator<Item = (&FileMap, std::ops::Range<usize>)> {
        self.binder_definitions(definition)
            .flat_map(|definition| self.scoped().users.forth(&definition))
            .filter_map(|term| self.entity_range((*term).into()))
    }

    fn type_definition_link(&self, definition: DefId) -> Option<TypeDefinitionLink> {
        let name = self.scoped().defs.get(&definition)?.as_str().to_owned();
        let location = self.definition_location(definition)?;
        Some(TypeDefinitionLink::new(name, location.uri, location.range.start))
    }

    fn sealed_type_equation(
        &self, statics: &StaticsArena, sealed: AbstId, formatter: &Formatter<'_>,
        line_width: HoverLineWidth,
    ) -> Option<SealedTypeEquationPreview> {
        let mut rendered = String::new();
        SealedTypeEquation::new(statics, sealed)?
            .pretty(formatter)
            .render_fmt(line_width.columns(), &mut rendered)
            .ok()?;
        Some(SealedTypeEquationPreview::new(rendered))
    }

    fn entity_range(&self, entity: EntityId) -> Option<(&FileMap, std::ops::Range<usize>)> {
        let origin = self.scoped().origins.source(&entity)?;
        self.source_map()?.range(self.analysis.spans()[&origin])
    }

    fn location(&self, file: &FileMap, bytes: std::ops::Range<usize>) -> Option<Location> {
        let uri = self.file_uri(file.id())?.clone();
        Some(Location { uri, range: Self::byte_range_in_file(file, bytes)? })
    }

    fn ordered_locations(mut locations: Vec<Location>) -> Vec<Location> {
        locations.sort_by(|left, right| {
            (
                left.uri.as_str(),
                left.range.start.line,
                left.range.start.character,
                left.range.end.line,
                left.range.end.character,
            )
                .cmp(&(
                    right.uri.as_str(),
                    right.range.start.line,
                    right.range.start.character,
                    right.range.end.line,
                    right.range.end.character,
                ))
        });
        locations.dedup();
        locations
    }

    fn file_id_for(&self, file_path: &Path) -> Option<FileId> {
        if let Some(&id) = self.path_to_file.get(file_path) {
            return Some(id);
        }
        let normalized = SourcePath::identity(file_path).ok()?;
        self.path_to_file.get(&normalized).copied()
    }

    fn source_map(&self) -> Option<&SourceMap> {
        self.analysis.spans().source_map()
    }

    fn file_map(&self, id: FileId) -> Option<&FileMap> {
        self.source_map()?.file(id)
    }

    fn file_uri(&self, id: FileId) -> Option<&Url> {
        self.file_uris.get(id.0 as usize)?.as_ref()
    }

    fn byte_range_in_file(file_map: &FileMap, range: std::ops::Range<usize>) -> Option<Range> {
        Some(Range::new(
            Self::position(file_map.line_col_utf16(range.start)?),
            Self::position(file_map.line_col_utf16(range.end)?),
        ))
    }

    fn position(cursor: LineCol) -> Position {
        Position::new(cursor.line, cursor.column)
    }

    fn scoped(&self) -> &ScopedArena {
        self.analysis.scoped()
    }

    #[allow(deprecated)]
    fn document_symbol(name: String, range: Range) -> DocumentSymbol {
        DocumentSymbol {
            name,
            detail: None,
            kind: SymbolKind::VARIABLE,
            tags: None,
            deprecated: None,
            range,
            selection_range: range,
            children: None,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{ProjectDiagnostic, ProjectFailure, ProjectState};
    use crate::{
        hover::{HoverLineWidth, HoverOptions},
        progress::{AnalysisProgress, SourceDiscovery},
        rename::{NameClass, RenameRejection},
        semantic::SemanticHighlighter,
    };
    use std::{collections::HashMap, path::Path};
    use tower_lsp::lsp_types::{
        DiagnosticSeverity, HoverContents, Location, NumberOrString, Position,
        PrepareRenameResponse, Range, SemanticToken, SemanticTokensLegend, TextEdit, Url,
        WorkspaceEdit,
    };
    use zydeco_foundation::span::{FileMap, LineCol};
    use zydeco_session::SourceDiagnosticSite;

    #[test]
    fn desugaring_failures_publish_separate_editor_diagnostics() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("lowering.zy");
        let source = "(\n  @[typeof(extra)] 1,\n  @[typeof(extra)] 2\n)\n";
        std::fs::write(&path, source).unwrap();
        let error = zydeco_session::CompilerSession::default().analyze(&path).unwrap_err();
        let failure = ProjectFailure::from_analysis_error(&error);
        let diagnostics = failure.diagnostics(Some(&path), |_| Some(source.to_owned()));
        assert_eq!(diagnostics.len(), 2);
        let mut lines =
            diagnostics.iter().map(|diagnostic| diagnostic.range.start.line).collect::<Vec<_>>();
        lines.sort();
        assert_eq!(lines, [1, 2]);
        assert!(
            diagnostics.iter().all(|diagnostic| diagnostic.source.as_deref() == Some("zydeco"))
        );
        std::fs::write(&path, "(@[typeof] 1, @[typeof] 2)").unwrap();
        let accepted = zydeco_session::CompilerSession::default().analyze(&path).unwrap();
        assert!(accepted.outcome().root().is_some());
    }

    #[test]
    fn source_directive_failures_publish_all_editor_locations() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("directives.zy");
        let source = "(\n  @(import),\n  @(import(0)),\n  @[literal(extra)] _\n)";
        std::fs::write(&path, source).unwrap();
        let error = zydeco_session::CompilerSession::default().graph(&path).unwrap_err();
        let failure = ProjectFailure::from_source_error(&error);
        let diagnostics = failure.diagnostics(Some(&path), |_| Some(source.to_owned()));
        assert_eq!(diagnostics.len(), 3);
        let mut lines =
            diagnostics.iter().map(|diagnostic| diagnostic.range.start.line).collect::<Vec<_>>();
        lines.sort();
        assert_eq!(lines, [1, 2, 3]);
        std::fs::write(&path, "(1, 2, \"text\")").unwrap();
        assert!(zydeco_session::CompilerSession::default().graph(&path).is_ok());
    }

    #[test]
    fn resolution_failures_publish_each_unbound_reference() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("resolution.zy");
        let source = "(let value = \"😀\" in missing, absent)";
        std::fs::write(&path, source).unwrap();
        let error = zydeco_session::CompilerSession::default().analyze(&path).unwrap_err();
        let diagnostics = ProjectFailure::from_analysis_error(&error)
            .diagnostics(Some(&path), |_| Some(source.to_owned()));
        assert_eq!(diagnostics.len(), 2);
        for name in ["missing", "absent"] {
            let diagnostic =
                diagnostics.iter().find(|diagnostic| diagnostic.message.contains(name)).unwrap();
            assert_eq!(diagnostic.range.start, source_position(source, name));
        }
        std::fs::write(&path, "(1, 2)").unwrap();
        assert!(
            zydeco_session::CompilerSession::default()
                .analyze(&path)
                .unwrap()
                .outcome()
                .root()
                .is_some()
        );
    }

    #[test]
    fn parser_failures_publish_every_retained_issue() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("parser-issues.zy");
        let source = "let first = in\nlet second =";
        std::fs::write(&path, source).unwrap();
        let error = zydeco_session::CompilerSession::default().analyze(&path).unwrap_err();
        let diagnostics = ProjectFailure::from_analysis_error(&error)
            .diagnostics(Some(&path), |_| Some(source.to_owned()));
        assert_eq!(diagnostics.len(), 2);
        assert_eq!(diagnostics[0].range, Range::new(Position::new(0, 12), Position::new(0, 14)));
        assert_eq!(diagnostics[1].range, Range::new(Position::new(1, 12), Position::new(1, 12)));
        assert!(diagnostics[0].message.contains("Unrecognized token"));
        assert!(diagnostics[1].message.contains("Unrecognized EOF"));
        std::fs::write(&path, "let first = 1 in let second = 2 in second").unwrap();
        assert!(
            zydeco_session::CompilerSession::default()
                .analyze(&path)
                .unwrap()
                .outcome()
                .root()
                .is_some()
        );
    }

    #[test]
    fn failures_in_another_file_say_where_it_is() {
        let directory = tempfile::tempdir().unwrap();
        let directory = directory.path().canonicalize().unwrap();
        let write = |name: &str, source: &str| {
            std::fs::write(directory.join(name), source).unwrap();
            directory.join(name)
        };
        let other = write("other.zy", "let value =\n  (1, in\nvalue");
        let main = write("main.zy", r#"let value = @(import("other.zy")) in value"#);
        let messages = || {
            let analysis = zydeco_session::CompilerSession::default().analyze(&main);
            let failure = ProjectFailure::from_analysis_error(&analysis.unwrap_err());
            let read = |path: &Path| std::fs::read_to_string(path).ok();
            let diagnostics = failure.diagnostics(Some(&main), read).into_iter();
            diagnostics.map(|diagnostic| (diagnostic.range, diagnostic.message)).collect::<Vec<_>>()
        };
        let [(range, message)] = &messages()[..] else { panic!("one diagnostic") };
        assert_eq!(*range, Range::default());
        assert!(
            message.starts_with(&format!("{}:2:7: Unrecognized token `in`", other.display())),
            "{message}"
        );
        // A failure in the file itself has a range and needs no words for it.
        write("main.zy", "(1, in");
        let [(range, message)] = &messages()[..] else { panic!("one diagnostic") };
        assert_eq!(range.start, Position::new(0, 4));
        assert!(message.starts_with("Unrecognized token `in`"), "{message}");
    }

    #[test]
    fn failed_analysis_ranges_are_measured_in_utf16() {
        let path = Path::new("unicode-error.zy");
        let failure = ProjectFailure {
            diagnostics: vec![ProjectDiagnostic::compiler(
                "parse error",
                Some(SourceDiagnosticSite::new(path.to_path_buf(), 5..6)),
            )],
        };

        let diagnostics = failure.diagnostics(Some(path), |_| Some("😀 ?".to_owned()));
        let [diagnostic] = diagnostics.as_slice() else { panic!("one diagnostic") };

        assert_eq!(diagnostic.range, Range::new(Position::new(0, 3), Position::new(0, 4)));
    }

    fn fenced_zydeco_sources(markdown: &str) -> Vec<&str> {
        markdown
            .split("```zydeco\n")
            .skip(1)
            .map(|fence| fence.split_once("\n```").expect("Zydeco fence should be closed").0)
            .collect()
    }

    fn source_position(source: &str, needle: &str) -> Position {
        let byte = source.find(needle).unwrap_or_else(|| panic!("missing source text: {needle}"));
        let before = &source[..byte];
        let line = before.bytes().filter(|byte| *byte == b'\n').count() as u32;
        let line_start = before.rfind('\n').map_or(0, |newline| newline + 1);
        let character = source[line_start..byte].encode_utf16().count() as u32;
        Position::new(line, character)
    }

    /// Every range that spells `name`, in source order.
    fn spelled_ranges(source: &str, name: &str) -> Vec<Range> {
        let file = FileMap::local(source, None);
        let position = |byte| ProjectState::position(file.line_col_utf16(byte).unwrap());
        source
            .match_indices(name)
            .map(|(byte, _)| Range::new(position(byte), position(byte + name.len())))
            .collect()
    }

    /// Require each occurrence to select all of `symbol`, and nothing else, in both commands.
    fn assert_symbol(project: &ProjectState, path: &Path, symbol: &[Range], replacement: &str) {
        let uri = Url::from_file_path(path.canonicalize().unwrap()).unwrap();
        for occurrence in symbol {
            let references = project.references(path, occurrence.start, true).unwrap();
            assert_eq!(
                references.iter().map(|location| location.range).collect::<Vec<_>>(),
                symbol,
                "references from {occurrence:?}"
            );
            let changes = project.rename(path, occurrence.start, replacement).unwrap().changes;
            assert_eq!(
                changes.unwrap()[&uri].iter().map(|edit| edit.range).collect::<Vec<_>>(),
                symbol,
                "rename from {occurrence:?}"
            );
        }
    }

    /// The source after renaming the symbol at `position`, whose occurrences are all in this file.
    fn renamed(
        project: &ProjectState, path: &Path, source: &str, position: Position, replacement: &str,
    ) -> String {
        let uri = Url::from_file_path(path.canonicalize().unwrap()).unwrap();
        let file = FileMap::local(source, None);
        let byte = |Position { line, character }| {
            file.offset_utf16(LineCol { line, column: character }).unwrap()
        };
        let changes = project.rename(path, position, replacement).unwrap().changes.unwrap();
        assert_eq!(changes.len(), 1);
        changes[&uri].iter().rev().fold(source.to_owned(), |mut text, edit| {
            text.replace_range(byte(edit.range.start)..byte(edit.range.end), &edit.new_text);
            text
        })
    }

    fn definition_url(path: &Path, position: Position) -> Url {
        let mut definition = Url::from_file_path(path).unwrap();
        definition.set_fragment(Some(&format!(
            "L{},{}",
            position.line + 1,
            position.character + 1
        )));
        definition
    }

    struct DecodedToken {
        text: String,
        token_type: String,
        modifiers: Vec<String>,
    }

    struct SemanticTokenDecoder<'source> {
        source: &'source str,
        map: FileMap,
        legend: SemanticTokensLegend,
    }

    impl<'source> SemanticTokenDecoder<'source> {
        fn new(source: &'source str) -> Self {
            Self {
                source,
                map: FileMap::local(source, None),
                legend: SemanticHighlighter::legend(),
            }
        }

        fn decode(&self, tokens: &[SemanticToken]) -> Vec<DecodedToken> {
            tokens
                .iter()
                .scan((0_u32, 0_u32), |previous, token| {
                    let line = previous.0 + token.delta_line;
                    let start = if token.delta_line == 0 {
                        previous.1 + token.delta_start
                    } else {
                        token.delta_start
                    };
                    *previous = (line, start);
                    let byte_start = self.map.offset_utf16(LineCol { line, column: start })?;
                    let byte_end =
                        self.map.offset_utf16(LineCol { line, column: start + token.length })?;
                    let token_type =
                        self.legend.token_types[token.token_type as usize].as_str().to_owned();
                    let modifiers = self
                        .legend
                        .token_modifiers
                        .iter()
                        .enumerate()
                        .filter(|(index, _)| token.token_modifiers_bitset & (1 << index) != 0)
                        .map(|(_, modifier)| modifier.as_str().to_owned())
                        .collect();
                    Some(DecodedToken {
                        text: self.source[byte_start..byte_end].to_owned(),
                        token_type,
                        modifiers,
                    })
                })
                .collect()
        }
    }

    #[test]
    fn analysis_reports_discovery_before_whole_program_phases() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "()\n").unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let library = library.canonicalize().unwrap();
        let root = root.canonicalize().unwrap();
        let mut progress = Vec::new();

        ProjectState::load_with_progress(&root, &HashMap::new(), |update| progress.push(update))
            .unwrap();

        let count = progress
            .iter()
            .take_while(|update| matches!(update, AnalysisProgress::Loading(_)))
            .count();
        assert_eq!(count, 7, "two explicit files plus the closed default dependency");
        let paths = progress[..count]
            .iter()
            .enumerate()
            .map(|(index, update)| {
                let AnalysisProgress::Loading(SourceDiscovery { path, discovered }) = update else {
                    unreachable!()
                };
                assert_eq!(*discovered, index + 1);
                path
            })
            .collect::<std::collections::HashSet<_>>();
        assert!(paths.contains(&root));
        assert!(paths.contains(&library));
        let phases = &progress[count..];
        assert_eq!(
            phases,
            vec![
                AnalysisProgress::Parsing { source_count: count },
                AnalysisProgress::Resolving { source_count: count },
                AnalysisProgress::Tycking { source_count: count },
                AnalysisProgress::Highlighting { path: root },
            ]
        );
    }

    #[test]
    fn resolved_symbols_support_definition_references_and_type_hover_across_imports() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "begin\n  let answer = () that\n  (answer, answer)\nend\n")
            .unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let (project, session) = ProjectState::load(&root, &HashMap::new()).unwrap();

        let definition = project.definition(&library, Position::new(1, 7)).unwrap();
        assert_eq!(definition.uri.to_file_path().unwrap(), library.canonicalize().unwrap());
        assert_eq!(definition.range.start, Position::new(1, 6));

        let references = project.references(&library, Position::new(2, 4), true).unwrap();
        assert_eq!(references.len(), 3);
        assert_eq!(references[0].range.start, Position::new(1, 6));
        assert_eq!(references[1].range.start, Position::new(2, 3));
        assert_eq!(references[2].range.start, Position::new(2, 11));

        let uses = project.references(&library, Position::new(1, 7), false).unwrap();
        assert_eq!(uses.len(), 2);
        let hover = project
            .hover(&session, &library, Position::new(2, 4), HoverOptions::default())
            .unwrap();
        assert_eq!(hover.range.unwrap().start, Position::new(2, 3));
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        assert_eq!(contents.value, "```zydeco\nanswer : Unit\n```");
    }

    #[test]
    fn default_names_have_no_editable_definition_or_document_symbol() {
        let directory = tempfile::tempdir().unwrap();
        let root = directory.path().join("main.zy");
        std::fs::write(&root, "let value : Int = 0 in\nvalue\n").unwrap();
        let (project, session) = ProjectState::load(&root, &HashMap::new()).unwrap();
        let position = Position::new(0, 13);
        assert_eq!(
            project
                .document_symbols(&root)
                .iter()
                .map(|symbol| symbol.name.as_str())
                .collect::<Vec<_>>(),
            ["value"]
        );
        assert_eq!(project.definition(&root, position), None);
        assert_eq!(project.prepare_rename(&root, position), None);
        assert!(matches!(
            project.rename(&root, position, "Number"),
            Err(RenameRejection::Synthesized)
        ));
        let hover = project.hover(&session, &root, position, HoverOptions::default()).unwrap();
        let HoverContents::Markup(contents) = hover.contents else { panic!() };
        assert!(contents.value.contains("core prelude"));
    }

    #[test]
    fn prelude_symbols_keep_annotation_origins_without_renaming_generated_binders() {
        let directory = tempfile::tempdir().unwrap();
        let root = directory.path().join("main.zy");
        let std =
            Path::new(env!("CARGO_MANIFEST_DIR")).join("../../lib/std").canonicalize().unwrap();
        let source = format!(
            r#"param val (/process; builtin) : @(import("{}/builtin.zy")) in
let closed = @(import("{}/prelude.zy")) in
let prelude = (closed, pack (= OS as OS) where () end) in
@[prelude(from(prelude))]
let value : Int = 0 in
value
"#,
            std.display(),
            std.display()
        );
        std::fs::write(&root, &source).unwrap();
        let (project, session) = ProjectState::load(&root, &HashMap::new()).unwrap();
        let core_use = Position::new(4, 13);
        let definition = project.definition(&root, core_use).unwrap();
        assert_eq!(definition.range.start, Position::new(3, 2));
        assert_eq!(project.prepare_rename(&root, core_use), None);
        assert!(matches!(
            project.rename(&root, core_use, "Number"),
            Err(RenameRejection::Synthesized)
        ));
        assert_eq!(project.definition(&root, Position::new(3, 11)), None);
        let hover = project.hover(&session, &root, core_use, HoverOptions::default()).unwrap();
        let HoverContents::Markup(contents) = hover.contents else { panic!() };
        assert!(contents.value.contains("Provided by the core prelude (implicit by default)."));
        let provider_use = Position::new(3, 17);
        let definition = project.definition(&root, provider_use).unwrap();
        assert_eq!(definition.range.start, Position::new(2, 4));
        let changes = project.rename(&root, provider_use, "view").unwrap().changes.unwrap();
        let edits = &changes[&Url::from_file_path(root.canonicalize().unwrap()).unwrap()];
        assert_eq!(edits.len(), 2);
        assert_eq!(edits[1].range, Range::new(Position::new(3, 15), Position::new(3, 22)));
        assert!(edits.iter().all(|edit| edit.new_text == "view"));
    }

    #[test]
    fn rename_rewrites_each_resolved_occurrence_across_imports() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "begin\n  let answer = () that\n  (answer, answer)\nend\n")
            .unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let (project, _session) = ProjectState::load(&root, &HashMap::new()).unwrap();

        let from_binder = project.rename(&library, Position::new(1, 7), "result").unwrap();
        let from_use = project.rename(&library, Position::new(2, 4), "result").unwrap();
        assert_eq!(from_binder, from_use);

        let changes = from_binder.changes.unwrap();
        let library = library.canonicalize().unwrap();
        assert_eq!(changes.len(), 1);
        let edits = &changes[&Url::from_file_path(&library).unwrap()];
        assert_eq!(edits.len(), 3);
        assert!(edits.iter().all(|edit| edit.new_text == "result"));
        assert_eq!(
            edits.iter().map(|edit| edit.range.start).collect::<Vec<_>>(),
            vec![Position::new(1, 6), Position::new(2, 3), Position::new(2, 11)]
        );
    }

    #[test]
    fn an_annotated_parameter_is_one_symbol_in_its_signature_and_body() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("main.zy");
        // Both functions call their parameters `Item` and `value`, which are unrelated symbols.
        let source = concat!(
            "let ! first (Item : VType) (value : Item) : Ret Item =\n",
            "  let copy : Item = value in ret copy\n",
            "in\n",
            "let ! second (Item : VType) (value : Item) : Ret Item = ret value in\n",
            "do one <- ! first Int 1;\n",
            "! second Int one\n",
        );
        std::fs::write(&path, source).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        assert!(project.diagnostics(&path).is_empty());

        let types = spelled_ranges(source, "Item");
        let (first, second) = types.split_at(4);
        assert_eq!(second.len(), 3, "the binder, the annotation of `value`, and the result");
        assert_symbol(&project, &path, first, "Element");
        assert_symbol(&project, &path, second, "Element");
        let values = spelled_ranges(source, "value");
        let (first, second) = values.split_at(2);
        assert_eq!(second.len(), 2, "the binder and its use");
        assert_symbol(&project, &path, first, "element");
        assert_symbol(&project, &path, second, "element");

        let symbols = project.document_symbols(&path);
        assert_eq!(
            symbols.iter().map(|symbol| symbol.name.as_str()).collect::<Vec<_>>(),
            ["first", "Item", "value", "copy", "second", "Item", "value", "one"],
            "each binder is outlined once"
        );
    }

    #[test]
    fn renaming_a_view_head_keeps_its_type_arguments() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("main.zy");
        let source = concat!(
            "let val keep (T : VType) (value : T) = value in\n",
            "let keep[Int] ~> direct = 1 in\n",
            "let ! through (keep[Int] ~> parameter : Int) : Ret Int = ret parameter in\n",
            "! through direct\n",
        );
        std::fs::write(&path, source).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        assert!(project.diagnostics(&path).is_empty());

        assert_symbol(&project, &path, &spelled_ranges(source, "keep"), "retain");
        let arguments = source_position(source, "] ~> direct");
        assert_eq!(
            project.rename(&path, Position::new(arguments.line, arguments.character + 1), "retain"),
            Err(RenameRejection::Unresolved),
            "the type arguments are not part of the name"
        );
    }

    #[test]
    fn renaming_a_punned_variable_keeps_its_field() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("main.zy");
        // The fields called `second` are never punned, even where the variable has the same name.
        let source = concat!(
            "let first = 1 in\n",
            "let library = pack (= Item as Int) where = first : Item, #second = first end in\n",
            "let (/Item; /first; /second = second : Item) = library in\n",
            "let (= /- a = b -/ first, #second = copy) = (= first, #second = second) in\n",
            "ret (first, copy)\n",
        );
        std::fs::write(&path, source).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        assert!(project.diagnostics(&path).is_empty());

        for (binder, replacement, rewritten) in [
            (
                "first = 1",
                "renamed",
                [
                    ("let first = 1", "let renamed = 1"),
                    (
                        "= first : Item, #second = first",
                        "#first = renamed : Item, #second = renamed",
                    ),
                ],
            ),
            (
                "Item as Int",
                "Renamed",
                [
                    ("(= Item as Int)", "(#Item = Renamed as Int)"),
                    ("= first : Item,", "= first : Renamed,"),
                ],
            ),
            (
                "Item; /first",
                "Renamed",
                [("(/Item;", "(/Item = Renamed;"), ("second : Item)", "second : Renamed)")],
            ),
            (
                "first; /second",
                "renamed",
                [("/first;", "/first = renamed;"), ("(= first,", "(#first = renamed,")],
            ),
            (
                "second : Item)",
                "renamed",
                [
                    ("/second = second", "/second = renamed"),
                    ("#second = second", "#second = renamed"),
                ],
            ),
            (
                "first, #second = copy",
                "renamed",
                [
                    ("(= /- a = b -/ first,", "(#first = /- a = b -/ renamed,"),
                    ("ret (first,", "ret (renamed,"),
                ],
            ),
        ] {
            let position = source_position(source, binder);
            let expected = rewritten.iter().fold(source.to_owned(), |text, (old, new)| {
                assert_eq!(source.matches(old).count(), 1, "{old:?}");
                text.replace(old, new)
            });
            let actual = renamed(&project, &path, source, position, replacement);
            assert_eq!(actual, expected, "rename {binder:?}");
            let edited = HashMap::from([(path.clone(), actual)]);
            let (edited, _session) = ProjectState::load(&path, &edited).unwrap();
            assert_eq!(edited.diagnostics(&path), [], "rename {binder:?}");
        }

        let punned = source_position(source, "first; /second");
        assert_eq!(renamed(&project, &path, source, punned, "first"), source, "the name is kept");
    }

    #[test]
    fn a_name_that_a_monadic_block_looks_up_is_not_renamed() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("main.zy");
        let monads = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/effect/monad.zy")
            .canonicalize()
            .unwrap();
        let opening = format!(
            "let (/Monad = Monad; /Algebra = Algebra) = @(import(\"{}\")) in\n",
            monads.display()
        );
        let source = format!(
            "{opening}let First = Monad in\n{opening}{}",
            "@[monadic] begin\n  do value <- ret 1;\n  ret value\nend\n"
        );
        std::fs::write(&path, &source).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        assert!(project.diagnostics(&path).is_empty());

        // Each opening spells the field and then the binder, and only the alias uses the first one.
        let [_, first, alias, _, second] = spelled_ranges(&source, "Monad")[..] else {
            panic!("two openings and one alias should spell the name")
        };
        assert_symbol(&project, &path, &[first, alias], "Renamed");

        assert_eq!(project.prepare_rename(&path, second.start), None);
        assert_eq!(
            project.rename(&path, second.start, "Renamed"),
            Err(RenameRejection::ImplicitlyUsed { name: "Monad".to_owned() })
        );
        let block = source_position(&source, "@[monadic]");
        let uses = project.references(&path, second.start, false).unwrap();
        assert_eq!(uses.iter().map(|usage| usage.range.start).collect::<Vec<_>>(), [block]);

        // The source inside the block belongs to its own terms.
        assert_eq!(project.definition(&path, source_position(&source, "do value")), None);
        let literal = source_position(&source, "1;");
        let hover = project.hover(&session, &path, literal, HoverOptions::default()).unwrap();
        let HoverContents::Markup(contents) = hover.contents else { panic!() };
        assert_eq!(contents.value, "```zydeco\n1 : Int\n```");
    }

    #[test]
    fn symbol_queries_accept_both_identifier_edges_without_extending_ranges() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();

        for (name, replacement) in [("W", "Wide"), ("answer", "result")] {
            let source =
                format!("let {name} = () in\r\n/- 😀 -/ let pair = ({name} , {name}) in\r\n{name}");
            std::fs::write(&library, &source).unwrap();
            let (project, _session) = ProjectState::load(&root, &HashMap::new()).unwrap();
            assert!(project.diagnostics(&library).is_empty());
            let ranges = spelled_ranges(&source, name);
            assert_eq!(ranges.len(), 4, "the definition, two pair elements, and the EOF use");
            let uri = Url::from_file_path(library.canonicalize().unwrap()).unwrap();
            let locations = ranges
                .iter()
                .map(|range| Location { uri: uri.clone(), range: *range })
                .collect::<Vec<_>>();
            let expected = WorkspaceEdit {
                changes: Some(HashMap::from([(
                    uri,
                    ranges
                        .iter()
                        .map(|range| TextEdit { range: *range, new_text: replacement.to_owned() })
                        .collect(),
                )])),
                ..WorkspaceEdit::default()
            };

            for range in ranges {
                for character in range.start.character..=range.end.character {
                    let position = Position::new(range.start.line, character);
                    assert_eq!(
                        project.definition(&library, position),
                        Some(locations[0].clone()),
                        "{name} at {position:?}"
                    );
                    assert_eq!(
                        project.references(&library, position, true),
                        Some(locations.clone()),
                        "{name} at {position:?}"
                    );
                    assert_eq!(
                        project.references(&library, position, false),
                        Some(locations[1..].to_vec()),
                        "{name} at {position:?}"
                    );
                    assert_eq!(
                        project.prepare_rename(&library, position),
                        Some(PrepareRenameResponse::RangeWithPlaceholder {
                            range,
                            placeholder: name.to_owned(),
                        }),
                        "{name} at {position:?}"
                    );
                    assert_eq!(
                        project.rename(&library, position, replacement),
                        Ok(expected.clone()),
                        "{name} at {position:?}"
                    );
                }

                let beyond_end = Position::new(range.end.line, range.end.character + 1);
                assert_eq!(project.definition(&library, beyond_end), None);
                assert_eq!(project.references(&library, beyond_end, true), None);
                assert_eq!(project.references(&library, beyond_end, false), None);
                assert_eq!(project.prepare_rename(&library, beyond_end), None);
                assert_eq!(
                    project.rename(&library, beyond_end, replacement),
                    Err(RenameRejection::Unresolved)
                );
            }
        }
    }

    #[test]
    fn rename_preserves_name_classes_and_refuses_grammar_words() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "begin\n  let answer = () that\n  (answer, answer)\nend\n")
            .unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let (project, _session) = ProjectState::load(&root, &HashMap::new()).unwrap();

        assert_eq!(
            project.rename(&library, Position::new(1, 7), "Answer"),
            Err(RenameRejection::Lexical {
                proposed: "Answer".to_owned(),
                class: NameClass::Lower
            })
        );
        assert_eq!(
            project.rename(&library, Position::new(1, 7), "let"),
            Err(RenameRejection::Reserved { proposed: "let".to_owned() })
        );
        assert_eq!(project.rename(&library, Position::new(1, 7), ""), Err(RenameRejection::Empty));

        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/builtin/recursive-data.zy")
            .canonicalize()
            .unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let position = source_position(&source, "Nat : VType");
        let edit = project.rename(&path, position, "Nat2").unwrap();
        let edits = &edit.changes.unwrap()[&Url::from_file_path(&path).unwrap()];
        assert_eq!(edits.len(), 5, "the definition plus four type uses: {edits:?}");
        assert!(edits.iter().all(|edit| edit.new_text == "Nat2"));
        assert_eq!(
            project.rename(&path, position, "nat"),
            Err(RenameRejection::Lexical { proposed: "nat".to_owned(), class: NameClass::Upper })
        );
    }

    #[test]
    fn prepare_rename_offers_the_identifier_and_placeholder() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "begin\n  let answer = () that\n  (answer, answer)\nend\n")
            .unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let (project, _session) = ProjectState::load(&root, &HashMap::new()).unwrap();

        assert_eq!(
            project.prepare_rename(&library, Position::new(2, 4)),
            Some(PrepareRenameResponse::RangeWithPlaceholder {
                range: Range::new(Position::new(2, 3), Position::new(2, 9)),
                placeholder: "answer".to_owned(),
            })
        );
        assert_eq!(project.prepare_rename(&library, Position::new(0, 1)), None);
    }

    #[test]
    fn rename_refuses_unresolved_and_arm_introduced_names() {
        let directory = tempfile::tempdir().unwrap();
        let library = directory.path().join("library.zy");
        let root = directory.path().join("main.zy");
        std::fs::write(&library, "begin\n  let answer = () that\n  (answer, answer)\nend\n")
            .unwrap();
        std::fs::write(&root, "@(import(\"library.zy\"))\n").unwrap();
        let (project, _session) = ProjectState::load(&root, &HashMap::new()).unwrap();

        assert_eq!(
            project.rename(&library, Position::new(1, 15), "result"),
            Err(RenameRejection::Unresolved)
        );

        // Constructor names resolve during type checking, not name resolution,
        // so a data arm occurrence has no resolver-backed occurrence set yet.
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/builtin/recursive-data.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let constructor = source_position(&source, "Z();");
        assert_eq!(project.rename(&path, constructor, "Z2"), Err(RenameRejection::Unresolved));
        assert_eq!(project.prepare_rename(&path, constructor), None);
    }

    #[test]
    fn type_hover_uses_source_names_for_polymorphic_types() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let value = source_position(&source, "value : A");
        let hover = project.hover(&session, &path, value, HoverOptions::default()).unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        let definition = definition_url(&path, source_position(&source, "A : VType"));

        assert_eq!(
            contents.value,
            format!("```zydeco\nvalue : A\n```\n\nTypes:\n\n- [`A` ↗](<{definition}>)")
        );
    }

    #[test]
    fn type_hover_links_through_context_reordered_type_aliases() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/core/uniform.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let copy = source_position(&source, "copy : Number");
        let hover = project.hover(&session, &path, copy, HoverOptions::default()).unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        let definition = definition_url(&path, source_position(&source, "A : VType) . A -> OS"));

        assert_eq!(
            contents.value,
            format!("```zydeco\ncopy : A\n```\n\nTypes:\n\n- [`A` ↗](<{definition}>)")
        );
    }

    #[test]
    fn type_hover_expands_short_definitions_and_collapses_long_ones() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/data/option.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let option = source_position(&source, "Option (A : VType)");
        let parameter = definition_url(&path, source_position(&source, "A : VType) ="));

        let short = project.hover(&session, &path, option, HoverOptions::default()).unwrap();
        let HoverContents::Markup(short) = short.contents else {
            panic!("type hover should use markup content")
        };
        assert_eq!(
            short.value,
            format!(
                concat!(
                    "```zydeco\n",
                    "Option : VType -> VType =\n",
                    "  fn A =>\n",
                    "    data\n",
                    "    | +None : Unit\n",
                    "    | +Some : A\n",
                    "    end\n",
                    "```\n\n",
                    "Types:\n\n",
                    "- [`A` ↗](<{parameter}>)"
                ),
                parameter = parameter
            )
        );

        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/data/package.zy")
            .canonicalize()
            .unwrap();
        let source = concat!(
            "let LongRecord (A : VType) (B : VType) =\n",
            "  (#first_value :: A)\n",
            "  * (#second_value :: B)\n",
            "  * (#third_value :: A)\n",
            "  * (#fourth_value :: B)\n",
            "  * (#fifth_value :: A)\n",
            "  * (#sixth_value :: B)\n",
            "in\n",
            "()\n",
        );
        let overrides = HashMap::from([(path.clone(), source.to_owned())]);
        let (project, session) = ProjectState::load(&path, &overrides).unwrap();
        let long = project
            .hover(&session, &path, source_position(source, "LongRecord"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(long) = long.contents else {
            panic!("type hover should use markup content")
        };
        assert_eq!(long.value, "```zydeco\nLongRecord : VType -> VType -> VType =\n  ...\n```");
    }

    #[test]
    fn type_hover_pretty_prints_within_the_client_column_budget() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/data/package.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let line_width = HoverLineWidth::new(32).unwrap();
        let hover = project
            .hover(
                &session,
                &path,
                source_position(&source, "zip (A : VType)"),
                HoverOptions { line_width, ..HoverOptions::default() },
            )
            .unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        let sources = fenced_zydeco_sources(&contents.value);

        assert!(
            sources
                .iter()
                .flat_map(|source| source.lines())
                .all(|line| line.chars().count() <= line_width.columns()),
            "every rendered line should fit the client column budget:\n{}",
            contents.value
        );
        assert!(
            sources.first().is_some_and(|source| source.lines().count() > 1),
            "the narrow hover should wrap:\n{}",
            contents.value
        );
    }

    #[test]
    fn type_hover_breaks_either_constructor_signatures_at_72_columns() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/data/package.zy")
            .canonicalize()
            .unwrap();
        let source = concat!(
            "param (/VType; /CType; /Thk; /Ret) : @(import(\"../builtin.zy\")) in\n",
            "begin\n",
            "  def Either (L : VType) (R : VType) =\n",
            "    data\n",
            "    | +Left : L\n",
            "    | +Right : R\n",
            "    end\n",
            "  that\n",
            "  def ! right (L : VType) (R : VType) (value : R) : Ret (Either L R) =\n",
            "    ret +Right(value)\n",
            "  that\n",
            "  ()\n",
            "end\n",
        );
        let overrides = HashMap::from([(path.clone(), source.to_owned())]);
        let (project, session) = ProjectState::load(&path, &overrides).unwrap();
        let line_width = HoverLineWidth::new(72).unwrap();
        let hover = project
            .hover(
                &session,
                &path,
                source_position(source, "right (L : VType)"),
                HoverOptions { line_width, ..HoverOptions::default() },
            )
            .unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        let sources = fenced_zydeco_sources(&contents.value);
        let signature = sources.first().expect("type hover should contain a Zydeco code fence");

        assert!(
            signature.lines().count() > 1,
            "the signature should be pretty-printed:\n{}",
            contents.value
        );
        assert!(
            sources
                .iter()
                .flat_map(|source| source.lines())
                .all(|line| line.chars().count() <= line_width.columns()),
            "the either hover should fit without Zed soft-wrapping it:\n{}",
            contents.value
        );
        assert_eq!(sources.len(), 2, "the declaration and equation should use separate fences");
        assert!(contents.value.contains("```\n\nwhere\n\n```zydeco\n"));
    }

    #[test]
    fn type_hover_recovers_recursive_definition_bodies() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/builtin/recursive-data.zy")
            .canonicalize()
            .unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let hover = project
            .hover(
                &session,
                &path,
                source_position(&source, "Nat : VType"),
                HoverOptions::default(),
            )
            .unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };

        assert_eq!(
            contents.value,
            concat!(
                "```zydeco\n",
                "Nat : VType =\n",
                "  data\n",
                "  | +Z : Unit\n",
                "  | +S : Nat\n",
                "  end\n",
                "```"
            )
        );
    }

    #[test]
    fn term_hover_explains_sealed_types_with_where_equations() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/builtin/recursive-data.zy")
            .canonicalize()
            .unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let hover = project
            .hover(&session, &path, source_position(&source, "value\n"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("type hover should use markup content")
        };
        let definition = definition_url(&path, source_position(&source, "Nat : VType"));

        assert_eq!(
            contents.value,
            format!(
                concat!(
                    "```zydeco\n",
                    "value : Nat\n",
                    "```\n\n",
                    "where\n\n",
                    "```zydeco\n",
                    "Nat : VType\n",
                    "  = data\n",
                    "    | +Z : Unit\n",
                    "    | +S : Nat\n",
                    "    end\n",
                    "```\n\n",
                    "Types:\n\n",
                    "- [`Nat` ↗](<{definition}>)"
                ),
                definition = definition
            )
        );
    }

    #[test]
    fn term_hover_reports_the_projected_type_of_field_projections() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();

        let field = project
            .hover(&session, &path, source_position(&source, "/exit"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = field.contents else {
            panic!("projection hover should use markup content")
        };
        let builtin = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/std/builtin.zy")
            .canonicalize()
            .unwrap();
        let builtin_source = std::fs::read_to_string(&builtin).unwrap();
        let definition = definition_url(&builtin, source_position(&builtin_source, "SystemOS :"));

        assert_eq!(
            contents.value,
            format!(
                concat!(
                    "```zydeco\n",
                    "process/exit : Thk (Int -> SystemOS)\n",
                    "```\n\n",
                    "Types:\n\n",
                    "- [`SystemOS` ↗](<{definition}>)"
                ),
                definition = definition
            )
        );
        assert_eq!(field.range.unwrap().start, source_position(&source, "process/exit"));

        let head = project
            .hover(
                &session,
                &path,
                source_position(&source, "process/exit"),
                HoverOptions::default(),
            )
            .unwrap();
        let HoverContents::Markup(head_contents) = head.contents else {
            panic!("symbol hover should use markup content")
        };
        assert!(
            head_contents.value.starts_with("```zydeco\nprocess :"),
            "the projected head should keep its symbol hover:\n{}",
            head_contents.value
        );
    }

    #[test]
    fn term_hover_links_type_definitions_of_module_projections() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/pack/deep-selection.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();

        let module = project
            .hover(
                &session,
                &path,
                source_position(&source, "stdio/write_line"),
                HoverOptions::default(),
            )
            .unwrap();
        let HoverContents::Markup(contents) = module.contents else {
            panic!("projection hover should use markup content")
        };
        assert!(
            contents.value.starts_with("```zydeco\nstdio :"),
            "unexpected hover:\n{}",
            contents.value
        );
        assert!(
            contents.value.contains("#write_line"),
            "the module hover should list its operations:\n{}",
            contents.value
        );
        assert!(
            contents.value.contains("[`SystemReader` ↗]"),
            "the module hover should link its capability definitions:\n{}",
            contents.value
        );
        assert!(
            contents.value.contains("[`SystemWriter` ↗]"),
            "the module hover should link its capability definitions:\n{}",
            contents.value
        );
        assert!(
            contents.value.contains("[`SystemOS` ↗]"),
            "the module hover should link its capability definitions:\n{}",
            contents.value
        );
    }

    #[test]
    fn term_hover_reports_types_of_subexpressions_under_the_cursor() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, session) = ProjectState::load(&path, &HashMap::new()).unwrap();

        let application = project
            .hover(&session, &path, source_position(&source, " Int 0"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = application.contents else {
            panic!("term hover should use markup content")
        };
        assert_eq!(
            fenced_zydeco_sources(&contents.value),
            vec!["((! id Int) 0) : Ret Int"],
            "hovering between the parts of an application should report the innermost term:\n{}",
            contents.value
        );
        assert_eq!(application.range.unwrap().start, source_position(&source, "! id Int"));

        let literal = project
            .hover(&session, &path, source_position(&source, "0;"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = literal.contents else {
            panic!("term hover should use markup content")
        };
        assert_eq!(
            fenced_zydeco_sources(&contents.value),
            vec!["0 : Int"],
            "hovering a literal should report its type:\n{}",
            contents.value
        );

        let block = project
            .hover(&session, &path, source_position(&source, "end"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = block.contents else {
            panic!("term hover should use markup content")
        };
        assert!(
            contents.value.starts_with("```zydeco\n… :"),
            "a term whose rendering spans lines should collapse to its type:\n{}",
            contents.value
        );
    }

    #[test]
    fn semantic_tokens_refine_resolved_names_with_cbpv_classes() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let encoded = project.semantic_tokens(&path).unwrap();
        let decoded = SemanticTokenDecoder::new(&source).decode(&encoded);
        let has = |text: &str, token_type: &str, modifier: &str| {
            decoded.iter().any(|token| {
                token.text == text
                    && token.token_type == token_type
                    && token.modifiers.iter().any(|found| found == modifier)
            })
        };

        assert!(has("VType", "type", "kind"));
        assert!(has("A", "typeParameter", "valueType"));
        assert!(has("Int", "type", "valueType"));
        assert!(has("OS", "type", "computationType"));
        assert!(has("x", "variable", "value"));
        assert!(has("process", "parameter", "value"));
        assert!(
            decoded.iter().any(|token| { token.text == "exit" && token.token_type == "property" })
        );
        assert!(decoded.iter().any(|token| {
            token.text == "x" && token.modifiers.iter().any(|modifier| modifier == "declaration")
        }));
    }

    #[test]
    fn semantic_tokens_mark_value_pi_and_value_abstraction_binders_as_parameters() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/core/value-views.zy")
            .canonicalize()
            .unwrap();
        let source = concat!(
            "begin\n",
            "  param (\n",
            "    (/VType; /process) :\n",
            "    @(import(\"../../std/builtin.zy\"))\n",
            "  ) that\n",
            "  let identity : val pi (A : VType) (value : A) . A =\n",
            "    val (B : VType) (item : B) => item\n",
            "  that\n",
            "  ! process/exit 0\n",
            "end\n",
        );
        let overrides = HashMap::from([(path.clone(), source.to_owned())]);
        let (project, _session) = ProjectState::load(&path, &overrides).unwrap();
        let encoded = project.semantic_tokens(&path).unwrap();
        let decoded = SemanticTokenDecoder::new(source).decode(&encoded);
        let has = |text: &str, token_type: &str, modifier: &str| {
            decoded.iter().any(|token| {
                token.text == text
                    && token.token_type == token_type
                    && token.modifiers.iter().any(|found| found == modifier)
            })
        };

        assert!(has("A", "typeParameter", "valueType"));
        assert!(has("value", "parameter", "value"));
        assert!(has("B", "typeParameter", "valueType"));
        assert!(has("item", "parameter", "value"));
    }

    #[test]
    fn type_errors_surface_as_error_diagnostics() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let broken = source.replace("! id~ OS { ! process/exit x }", "x x");
        assert_ne!(source, broken);
        let overrides = HashMap::from([(path.clone(), broken.clone())]);
        let (project, _session) = ProjectState::load(&path, &overrides).unwrap();
        let diagnostics = project.diagnostics(&path);
        let diagnostic = diagnostics
            .iter()
            .find(|diagnostic| {
                diagnostic.code == Some(NumberOrString::String("tyck.type-expected".to_owned()))
            })
            .expect("the invalid application should have a type diagnostic");

        assert_eq!(diagnostic.severity, Some(DiagnosticSeverity::ERROR));
        assert_eq!(diagnostic.source.as_deref(), Some("zydeco"));
        let application = source_position(&broken, "x x");
        assert_eq!(
            diagnostic.range,
            Range::new(
                application,
                Position::new(application.line, application.character + "x x".len() as u32),
            )
        );
        assert!(diagnostic.related_information.is_none());
    }

    #[test]
    fn missing_annotation_diagnostics_use_the_innermost_source_span() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/core/fail-annotation.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let (project, _session) = ProjectState::load(&path, &HashMap::new()).unwrap();
        let diagnostics = project.diagnostics(&path);
        let [diagnostic] = diagnostics.as_slice() else {
            panic!("expected one focused diagnostic, got {diagnostics:?}")
        };

        assert_eq!(
            diagnostic.code,
            Some(NumberOrString::String("tyck.missing-annotation".to_owned()))
        );
        assert_eq!(diagnostic.range.start, source_position(&source, "+True()\n"));
        assert!(diagnostic.message.contains("constructor `+True`"));
        assert!(diagnostic.message.contains("Help: add a type ascription"));
        assert!(diagnostic.related_information.is_none());
    }

    #[test]
    fn semantic_tokens_retain_established_static_classes_after_type_errors() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../lib/tests/demos/forall.zy")
            .canonicalize()
            .unwrap();
        let source = std::fs::read_to_string(&path).unwrap();
        let broken = source.replace(
            "! id~ OS { ! process/exit x }",
            "let stop : Thk (Int -> OS) = process/exit in x x",
        );
        assert_ne!(source, broken);
        let overrides = HashMap::from([(path.clone(), broken.clone())]);
        let (project, _session) = ProjectState::load(&path, &overrides).unwrap();
        let encoded = project.semantic_tokens(&path).unwrap();
        let decoded = SemanticTokenDecoder::new(&broken).decode(&encoded);

        assert!(decoded.iter().any(|token| {
            token.text == "Int" && token.modifiers.iter().any(|modifier| modifier == "valueType")
        }));
        assert!(decoded.iter().any(|token| {
            token.text == "OS"
                && token.modifiers.iter().any(|modifier| modifier == "computationType")
        }));
    }

    #[test]
    fn hover_rematerializes_after_eviction_without_pinning_statics_arena() {
        let directory = tempfile::tempdir().unwrap();
        let a = directory.path().join("a.zy");
        let b = directory.path().join("b.zy");
        let stray = directory.path().join("stray.zy");
        let source_a = "  \ndef a = 1 in\nret a\n";
        let source_b = "def b = \"ok\" in\nret b\n";
        std::fs::write(&a, source_a).unwrap();
        std::fs::write(&b, source_b).unwrap();

        let mut session = zydeco_session::CompilerSession::default();
        let project_a = ProjectState::load_from_session(&a, &session, |_| {}).unwrap();
        let _project_b = ProjectState::load_from_session(&b, &session, |_| {}).unwrap();
        // Trigger Salsa LRU eviction of earlier check memos via another overlay revision.
        session.set_overlay(&b, "def b = \"updated\" in\nret b\n".to_owned()).unwrap();

        let hover = project_a
            .hover(&session, &a, source_position(source_a, "a = 1"), HoverOptions::default())
            .unwrap();
        let HoverContents::Markup(contents) = hover.contents else {
            panic!("symbol hover should use markup content")
        };
        assert_eq!(fenced_zydeco_sources(&contents.value), vec!["a : Int"]);
        assert!(
            project_a
                .hover(&session, &stray, Position::new(1, 4), HoverOptions::default())
                .is_none()
        );
        assert!(
            project_a.hover(&session, &a, Position::new(0, 0), HoverOptions::default()).is_none()
        );
    }
}
