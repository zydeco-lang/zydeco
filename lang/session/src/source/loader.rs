use crate::source::{
    SourceFile, SourceGraph, SourceGraphScope, SourceId, SourceImport, SourceImportId, SourceKind,
    SourceLoadError, SourceLoadErrors, SourceParseError, SourceParseErrors, SourcePath,
    SourceTemplate, SourceWarning,
};
use std::{
    collections::HashMap,
    ffi::OsString,
    path::{Path, PathBuf},
    rc::Rc,
    sync::Arc,
};
use zydeco_foundation::{
    prelude::{ArenaDense, FrozenArena},
    span::FileMap,
};
use zydeco_surface::{
    diagnostic::Diagnostics,
    textual::{
        ImportSite, ImportTarget, ParseError, SourceInventory, SourceView, StrictParser,
        syntax as t,
    },
};

pub(crate) trait SourceProvider {
    fn load(&mut self, path: &Path) -> Result<Arc<SourceTemplate>, SourceLoadError>;

    fn load_optional(
        &mut self, path: &Path,
    ) -> Result<Option<Arc<SourceTemplate>>, SourceLoadError>;
}

// The selected term carries the key space of its parsed template. A declaration selection
// can also override the lexical name at one annotation.
#[derive(PartialEq, Eq, Hash)]
struct ScopeKey {
    root: t::TermId,
    context: super::PackageContext,
    selected: Option<(t::TermId, super::PackageNamespace)>,
}

pub(crate) struct SourceGraphLoader<Provider> {
    sources: ArenaDense<SourceGraphScope, SourceId>,
    imports: ArenaDense<SourceGraphScope, SourceImportId>,
    active: HashMap<(PathBuf, t::TermId, super::PackageContext), SourceId>,
    file_routes: Vec<(PathBuf, t::TermId, SourceId)>,
    root: Option<SourceId>,
    errors: Vec<SourceLoadError>,
    provider: Provider,
    prelude: PathBuf,
    paths: HashMap<OsString, PathBuf>,
    scopes: HashMap<ScopeKey, Rc<super::PackageScope>>,
    templates: HashMap<PathBuf, TemplateState>,
    definitions: Vec<super::Definition>,
    indexed: std::collections::HashSet<(PathBuf, super::PackageContext)>,
    indexing: std::collections::HashSet<PathBuf>,
    next_opaque: u64,
}

impl SourceTemplate {
    #[cfg(test)]
    pub(crate) fn parse(path: PathBuf, source: String) -> Result<Self, SourceParseErrors> {
        Self::parse_with_id(zydeco_foundation::span::FileId(0), path, source)
    }

    pub(crate) fn parse_with_id(
        file_id: zydeco_foundation::span::FileId, path: PathBuf, source: String,
    ) -> Result<Self, SourceParseErrors> {
        let file = FileMap::new(
            file_id,
            source.as_str(),
            Some(Arc::new(path.clone())),
            zydeco_foundation::span::BytePos(0),
        );
        let mut parser = t::Parser::new();
        let unit = StrictParser::source(&source, &mut parser).map_err(|error| {
            SourceParseError::Parse {
                error: Box::new(ParseError { error, file_map: file.clone() }),
            }
        })?;
        Self::with_syntax(path, source, file, parser, unit)
    }

    /// Validate source directives identically for strict and completion parses.
    pub(super) fn with_syntax(
        path: PathBuf, source: String, file: FileMap, parser: t::Parser, unit: t::SourceUnit,
    ) -> Result<Self, SourceParseErrors> {
        let SourceInventory {
            documentation,
            warnings,
            imports,
            literals,
            builtins,
            intrinsics,
            packages,
            discovery,
        } = SourceInventory::scan(SourceView {
            unit: &unit,
            arena: &parser.arena,
            spans: &parser.spans,
        });
        let warnings: Vec<_> = warnings.into_iter().map(SourceWarning::from).collect();
        let diagnostics = imports
            .diagnostics
            .into_iter()
            .map(|error| SourceParseError::Directive { path: path.clone(), error: Box::new(error) })
            .chain(builtins.diagnostics.into_iter().map(|error| {
                SourceParseError::BuiltinDirective { path: path.clone(), error: Box::new(error) }
            }))
            .chain(intrinsics.diagnostics.into_iter().map(|error| {
                SourceParseError::IntrinsicDirective { path: path.clone(), error: Box::new(error) }
            }))
            .chain(literals.diagnostics.into_iter().map(|error| {
                SourceParseError::LiteralDirective { path: path.clone(), error: Box::new(error) }
            }))
            .chain(packages.diagnostics.into_iter().map(|error| {
                SourceParseError::PackageDirective { path: path.clone(), error: Box::new(error) }
            }))
            .chain(discovery.diagnostics.into_iter().map(|error| {
                SourceParseError::DiscoveryDirective { path: path.clone(), error: Box::new(error) }
            }))
            .collect();
        if let Some(errors) = Diagnostics::with_errors(diagnostics) {
            return Err(errors);
        }
        let import_sites = imports.facts;
        let literals = literals.facts;
        let package_sites = packages.facts;
        let discovery = discovery.facts;
        let (spans, arena) = parser.finish();
        let syntax_digest = crate::source::digest::compute_syntax_digest(
            crate::source::digest::SyntaxDigestInput {
                spans: &spans,
                arena: &arena,
                unit,
                documentation: &documentation,
                warnings: &warnings,
                import_sites: &import_sites,
                literals: &literals,
                package_sites: &package_sites,
                discovery: &discovery,
            },
        );
        Ok(Self {
            file_id: file.id(),
            path,
            source,
            file,
            spans: FrozenArena::new(spans),
            arena: FrozenArena::new(arena),
            unit,
            syntax_digest,
            documentation,
            warnings,
            import_sites,
            literals,
            package_sites,
            discovery,
        })
    }
}

#[derive(Clone)]
enum TemplateState {
    Complete(Arc<SourceTemplate>),
    Missing,
    Rejected,
}

/// The first requester attaches context to a provider failure; later requests do not replay it.
enum LoadFailure {
    Unreported(SourceLoadError),
    Reported,
}

impl From<SourceLoadError> for LoadFailure {
    fn from(error: SourceLoadError) -> Self {
        Self::Unreported(error)
    }
}

impl<Provider: SourceProvider> SourceGraphLoader<Provider> {
    pub(crate) fn with_provider(provider: Provider, prelude: PathBuf) -> Self {
        Self {
            sources: ArenaDense::new(),
            imports: ArenaDense::new(),
            active: HashMap::new(),
            file_routes: Vec::new(),
            root: None,
            errors: Vec::new(),
            provider,
            prelude,
            paths: HashMap::new(),
            scopes: HashMap::new(),
            templates: HashMap::new(),
            definitions: Vec::new(),
            indexed: Default::default(),
            indexing: Default::default(),
            next_opaque: 0,
        }
    }

    pub(crate) fn load_root(
        mut self, root: &Path, package: Option<&super::PackagePath>, project: Arc<super::Project>,
    ) -> Result<SourceGraph, SourceLoadErrors> {
        let context = project
            .entry_context
            .clone()
            .unwrap_or_else(|| super::PackageContext::at_root(project.root));
        if let Err(error) =
            self.prepare_project(&project, super::PackageContext::at_root(project.root))
        {
            self.report(error);
        }
        let canonical = SourcePath::identity(root).map_err(|source| SourceLoadError::RootPath {
            path: root.to_path_buf(),
            source: source.into(),
        })?;
        let result = self.load_selection(&canonical, package, context);
        match result {
            | Ok(root) => self.root = Some(root),
            | Err(error) => self.report(error),
        }
        self.complete_definitions();
        let graph = self.root.map(|root| SourceGraph {
            root,
            root_instance: super::PackageInstanceId(0),
            sources: FrozenArena::new(self.sources),
            imports: FrozenArena::new(self.imports),
            inputs: {
                let mut inputs = self
                    .templates
                    .values()
                    .filter_map(|state| match state {
                        | TemplateState::Complete(template) => Some(template.clone()),
                        | _ => None,
                    })
                    .collect::<Vec<_>>();
                inputs.sort_by(|a, b| a.path.cmp(&b.path));
                inputs
            },
            packages: Vec::new(),
            instances: Vec::new(),
        });
        if let Some(graph) = &graph {
            self.errors.extend(graph.cycles().into_iter().map(SourceLoadError::Cycle));
        }
        if let Some(errors) = SourceLoadErrors::with_errors(self.errors) {
            return Err(errors);
        }
        graph.expect("successful load has a root").merge(self.definitions)
    }

    fn load_selection(
        &mut self, path: &Path, package: Option<&super::PackagePath>,
        context: super::PackageContext,
    ) -> Result<SourceId, LoadFailure> {
        let path = self.canonical(path)?;
        let template = self.template(&path, false)?.expect("required root");
        if package.is_none() || !self.indexed.iter().any(|(path, _)| path == &template.path) {
            self.index(template.clone(), context.clone())?;
        }
        match package {
            | Some(path) => {
                let namespace = context
                    .resolve(path)
                    .map_err(super::PackageError::from)
                    .map_err(SourceLoadError::from)?;
                let definition = self
                    .definition(&namespace)
                    .ok_or_else(|| super::PackageError::Unknown { name: path.clone() })
                    .map_err(SourceLoadError::from)?;
                self.load_definition(definition)
            }
            | None => self.load_template(template.clone(), template.unit.root, context, None, true),
        }
    }

    fn complete_definitions(&mut self) {
        // Complete reached declarations and every competing claim to their names.
        // Project inputs supply available definitions; selecting a term determines code reachability.
        let mut attempted = std::collections::HashSet::new();
        loop {
            let namespaces = self
                .definitions
                .iter()
                .filter(|definition| definition.reachable)
                .map(|definition| definition.namespace.clone())
                .collect::<std::collections::HashSet<_>>();
            let Some(index) =
                self.definitions.iter().enumerate().find_map(|(index, definition)| {
                    (definition.source.is_none()
                        && !attempted.contains(&index)
                        && namespaces.contains(&definition.namespace))
                    .then_some(index)
                })
            else {
                break;
            };
            attempted.insert(index);
            let definition = self.definitions[index].clone();
            match self.load_definition(definition) {
                | Ok(source) => self.definitions[index].source = Some(source),
                | Err(error) => self.report(error),
            }
        }
    }

    fn prepare_project(
        &mut self, project: &super::Project, context: super::PackageContext,
    ) -> Result<(), LoadFailure> {
        for path in &project.sources {
            let path = self.canonical(path)?;
            let template = self.template(&path, false)?.expect("project source");
            self.index(template, context.clone())?;
        }
        for registration in &project.registrations {
            let namespace = context
                .resolve(&registration.namespace)
                .map_err(super::PackageError::from)
                .map_err(SourceLoadError::from)?;
            self.prepare_project(
                &registration.project,
                super::PackageContext { root: namespace.clone(), package: namespace },
            )?;
        }
        Ok(())
    }

    fn canonical(&mut self, path: &Path) -> Result<PathBuf, SourceLoadError> {
        // Path equality normalizes some spellings before the filesystem sees them.
        if let Some(found) = self.paths.get(path.as_os_str()) {
            return Ok(found.clone());
        }
        let canonical = SourcePath::identity(path).map_err(|source| SourceLoadError::Read {
            path: path.to_path_buf(),
            source: source.into(),
        })?;
        self.paths.insert(path.as_os_str().to_owned(), canonical.clone());
        Ok(canonical)
    }

    fn report(&mut self, error: LoadFailure) {
        if let LoadFailure::Unreported(error) = error {
            self.errors.push(error);
        }
    }

    fn template(
        &mut self, path: &Path, optional: bool,
    ) -> Result<Option<Arc<SourceTemplate>>, LoadFailure> {
        match self.templates.get(path) {
            | Some(TemplateState::Complete(template)) => return Ok(Some(template.clone())),
            | Some(TemplateState::Rejected) => return Err(LoadFailure::Reported),
            | Some(TemplateState::Missing) if optional => return Ok(None),
            | Some(TemplateState::Missing) | None => {}
        }
        let result = if optional {
            self.provider.load_optional(path)
        } else {
            self.provider.load(path).map(Some)
        };
        let state = match &result {
            | Ok(Some(template)) => TemplateState::Complete(template.clone()),
            | Ok(None) => TemplateState::Missing,
            | Err(_) => TemplateState::Rejected,
        };
        self.templates.insert(path.to_path_buf(), state);
        result.map_err(Into::into)
    }

    // Discovery is speculative. Leave failures to the first required import and its span.
    fn discover(&mut self, path: &Path) -> Option<Arc<SourceTemplate>> {
        if let Some(TemplateState::Complete(template)) = self.templates.get(path) {
            return Some(template.clone());
        }
        let template = self.provider.load(path).ok()?;
        self.templates.insert(path.to_owned(), TemplateState::Complete(template.clone()));
        Some(template)
    }

    fn scope(
        &mut self, template: &Arc<SourceTemplate>, root: t::TermId,
        context: &super::PackageContext, selected: Option<(t::TermId, super::PackageNamespace)>,
    ) -> Result<Rc<super::PackageScope>, SourceLoadError> {
        let key = ScopeKey { root, context: context.clone(), selected };
        if let Some(scope) = self.scopes.get(&key) {
            return Ok(scope.clone());
        }
        let before = self.next_opaque;
        let scope = Rc::new(super::PackageScope::scan(
            template,
            root,
            context.clone(),
            key.selected.clone(),
            &mut self.next_opaque,
        )?);
        // Anonymous names belong to this occurrence, including during discovery.
        if before == self.next_opaque {
            self.scopes.insert(key, scope.clone());
        }
        Ok(scope)
    }

    fn index(
        &mut self, template: Arc<SourceTemplate>, context: super::PackageContext,
    ) -> Result<(), LoadFailure> {
        if self.indexing.contains(&template.path)
            || !self.indexed.insert((template.path.clone(), context.clone()))
        {
            return Ok(());
        }
        self.indexing.insert(template.path.clone());
        let known_opaque = context
            .package
            .components
            .iter()
            .chain(&context.root.components)
            .filter_map(|component| match component {
                | super::NamespaceComponent::Opaque(name) => Some(*name),
                | super::NamespaceComponent::Name(_) => None,
            })
            .collect::<std::collections::HashSet<_>>();
        let known = |component: &super::NamespaceComponent| match component {
            | super::NamespaceComponent::Name(_) => true,
            | super::NamespaceComponent::Opaque(name) => known_opaque.contains(name),
        };
        let scope = self.scope(&template, template.unit.root, &context, None)?;
        self.register(
            scope
                .definitions
                .iter()
                .filter(|definition| definition.namespace.components.iter().all(known)),
            None,
        );
        // Discover definitions through quoted-file routes before selecting package imports.
        // Required loading attaches provider failures to the original import occurrence.
        for site in &scope.imports {
            let ImportTarget::Source(super::SourceReference::Path(path)) = &site.directive.target
            else {
                continue;
            };
            let context = &scope.contexts[&site.term];
            if !context.package.components.iter().all(known) {
                continue;
            }
            let path = self.canonical(&template.path.parent().unwrap().join(path))?;
            if let Some(imported) = self.discover(&path) {
                self.index(imported, context.clone())?;
            }
        }
        self.indexing.remove(&template.path);
        Ok(())
    }

    fn register<'a>(
        &mut self, definitions: impl Iterator<Item = &'a super::Definition>,
        source: Option<(t::TermId, SourceId)>,
    ) {
        for definition in definitions {
            let selected =
                source.and_then(|(root, id)| (root == definition.site.term).then_some(id));
            let existing = self.definitions.iter_mut().find(|existing| {
                existing.namespace == definition.namespace
                    && existing.template.path == definition.template.path
                    && existing.site.annotation == definition.site.annotation
                    && existing.enclosing == definition.enclosing
            });
            if let Some(existing) = existing {
                existing.reachable |= source.is_some();
                existing.source = existing.source.or(selected);
            } else {
                self.definitions.push(super::Definition {
                    reachable: source.is_some(),
                    source: selected,
                    ..definition.clone()
                });
            }
        }
    }

    fn definition(&self, namespace: &super::PackageNamespace) -> Option<super::Definition> {
        self.definitions.iter().find(|definition| &definition.namespace == namespace).cloned()
    }

    fn load_definition(&mut self, definition: super::Definition) -> Result<SourceId, LoadFailure> {
        // The selected declaration keeps its lexical name; each import receives a fresh candidate.
        self.load_template(
            definition.template,
            definition.site.term,
            definition.enclosing,
            Some((definition.site.annotation, definition.namespace)),
            false,
        )
    }

    fn load_template(
        &mut self, template: Arc<SourceTemplate>, root: t::TermId, context: super::PackageContext,
        selected: Option<(t::TermId, super::PackageNamespace)>, file_route: bool,
    ) -> Result<SourceId, LoadFailure> {
        let key = (template.path.clone(), root, context.clone());
        if let Some(source) = self.active.get(&key) {
            return Ok(*source);
        }
        if file_route
            && let Some((_, _, source)) = self
                .file_routes
                .iter()
                .find(|(path, term, _)| *path == template.path && *term == root)
        {
            return Ok(*source);
        }
        let scope = self.scope(&template, root, &context, selected)?;
        let source = self.sources.alloc(SourceFile {
            template: template.clone(),
            root,
            imports: Vec::new(),
            signature: None,
            prelude: None,
            context,
            contexts: scope.contexts.clone(),
            instances: Vec::new(),
        });
        self.register(scope.definitions.iter(), Some((root, source)));
        self.active.insert(key.clone(), source);
        let previous_routes =
            if file_route { None } else { Some(std::mem::take(&mut self.file_routes)) };
        self.file_routes.push((template.path.clone(), root, source));
        // Make sibling file declarations available before choosing any named import.
        for site in &scope.imports {
            if let ImportTarget::Source(super::SourceReference::Path(path)) = &site.directive.target
            {
                let context = self.sources[&source].contexts[&site.term].clone();
                let path = self.canonical(&template.path.parent().unwrap().join(path))?;
                if let Some(imported) = self.discover(&path)
                    && let Err(error) = self.index(imported, context)
                {
                    self.report(error);
                }
            }
        }
        for site in &scope.imports {
            match self.load_import(source, &template.path, site) {
                | Ok(import) => self.sources[&source].imports.push(import),
                | Err(error) => self.report(error),
            }
        }
        if super::prelude::DefaultPrelude::enabled(&template.arena, template.unit.root)
            && super::prelude::DefaultPrelude::enabled(&template.arena, root)
        {
            let path = self.prelude.clone();
            match self.load_selection(&path, None, self.sources[&source].context.clone()) {
                | Ok(prelude) => self.sources[&source].prelude = Some(prelude),
                | Err(error) => self.report(error),
            }
        }
        if root == template.unit.root
            && let Some(path) = SourceKind::companion(&template.path)
        {
            let result = (|| {
                let path = self.canonical(&path)?;
                let Some(signature) = self.template(&path, true)? else {
                    return Ok(None);
                };
                self.load_template(
                    signature.clone(),
                    signature.unit.root,
                    self.sources[&source].context.clone(),
                    None,
                    true,
                )
                .map(Some)
            })();
            match result {
                | Ok(signature) => self.sources[&source].signature = signature,
                | Err(error) => self.report(error),
            }
        }
        self.file_routes.pop();
        if let Some(previous) = previous_routes {
            self.file_routes = previous;
        }
        self.active.remove(&key);
        Ok(source)
    }

    fn load_import(
        &mut self, importer: SourceId, importer_path: &Path, site: &ImportSite,
    ) -> Result<SourceImportId, LoadFailure> {
        let parent = importer_path.parent().expect("source parent");
        let context = self.sources[&importer].contexts[&site.term].clone();
        let target = &site.directive.target;
        let result = (|| {
            let path = match target {
                | ImportTarget::Source(super::SourceReference::Package(path)) => {
                    let namespace = context
                        .resolve(path)
                        .map_err(super::PackageError::from)
                        .map_err(SourceLoadError::from)?;
                    let definition = self
                        .definition(&namespace)
                        .ok_or_else(|| super::PackageError::Unknown { name: path.clone() })
                        .map_err(SourceLoadError::from)?;
                    return self.load_definition(definition);
                }
                | ImportTarget::Source(super::SourceReference::Path(path)) => parent.join(path),
                | ImportTarget::Input(number) => number.overlay_path(parent),
            };
            let path = self.canonical(&path)?;
            let template = self.template(&path, false)?.expect("required import");
            self.load_template(template.clone(), template.unit.root, context, None, true)
        })();
        let imported = result.map_err(|error| {
            let LoadFailure::Unreported(error) = error else {
                return error;
            };
            LoadFailure::Unreported(match (target, error) {
                | (
                    ImportTarget::Source(super::SourceReference::Path(path)),
                    SourceLoadError::Read { source, .. },
                ) => SourceLoadError::ImportPath {
                    importer: importer_path.to_path_buf(),
                    requested: parent.join(path),
                    span: Box::new(site.directive.span),
                    source,
                },
                | (ImportTarget::Input(input), SourceLoadError::Read { source, .. }) => {
                    SourceLoadError::ImportInput {
                        importer: importer_path.to_path_buf(),
                        input: *input,
                        span: Box::new(site.directive.span),
                        source,
                    }
                }
                | (ImportTarget::Source(super::SourceReference::Package(_)), error) => {
                    SourceLoadError::PackageImport {
                        importer: importer_path.to_path_buf(),
                        span: site.directive.span,
                        error: Box::new(error),
                    }
                }
                | (_, error) => error,
            })
        })?;
        Ok(self.imports.alloc(SourceImport {
            importer,
            imported,
            term: site.term,
            span: site.directive.span,
        }))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    struct SingleReadProvider(HashMap<PathBuf, String>);

    impl SourceProvider for SingleReadProvider {
        fn load(&mut self, path: &Path) -> Result<Arc<SourceTemplate>, SourceLoadError> {
            let text = self.0.remove(path).expect("each template should be requested once");
            Ok(Arc::new(SourceTemplate::parse(path.to_owned(), text)?))
        }

        fn load_optional(
            &mut self, _: &Path,
        ) -> Result<Option<Arc<SourceTemplate>>, SourceLoadError> {
            Ok(None)
        }
    }

    #[test]
    fn discovery_and_required_imports_share_templates_but_keep_both_routes() {
        let dir = tempfile::tempdir().unwrap();
        let base = dir.path().canonicalize().unwrap();
        let root = base.join("main.zy");
        let provider = SingleReadProvider(HashMap::from([
            (
                root.clone(),
                r#"@[prelude(none)] (@(import("copy.zy")), @(import("./copy.zy")))"#.into(),
            ),
            (base.join("copy.zy"), "@[prelude(none)] 42".into()),
        ]));
        let loader = SourceGraphLoader::with_provider(provider, base.join("prelude.zy"));
        let graph = loader.load_root(&root, None, Arc::default()).unwrap();
        assert_eq!(graph.inputs.len(), 2);
        assert_eq!(graph.instances.len(), 3);
        let routes = &graph.instances[graph.root_instance.0].imports;
        let [a, b] = [0, 1].map(|i| &graph.instances[routes[i].1.0]);
        assert!(Arc::ptr_eq(&a.template, &b.template));
        assert_eq!(a.source, b.source);
    }
}
