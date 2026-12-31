//! Compiling step by step, and what became of every node in each step.

use crate::{
    core::Core,
    event::{
        Diagnostic, Evaluation, Event, FORMAT, Language, Name, Node, Outcome, Pass, Program,
        Remark, Site,
    },
    page::{Item, Outline, Page, Place},
    source::{Folder, Source, Symbols, Units},
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::{
    io,
    path::Path,
    sync::Arc,
    time::{Duration, Instant},
};
use zydeco_dynamics::stack::Executable;
use zydeco_foundation::{
    dense::DenseId,
    pass::CompilerPass,
    span::{FileMap, SourceMap},
};
use zydeco_ir::{BuiltinPackagePlan, CoreProgram, syntax::CoreRoot};
use zydeco_session::{
    AnalysisError, CompilerSession, ExecutableError,
    source::{PackageId, Project, SourceLoadError, SourceReference},
};
use zydeco_stackir::{
    FragmentProgram, RootLowerer, SpsLowConverter,
    arena::AdminArena,
    high::syntax::{DefId, Sps, SpsInnerArena},
    history::Numbered,
    low::syntax::SpsLow,
    passes::{SpsPass, SpsSelection},
    remark::Rule,
    syntax::Phase,
    traverse::EntityId,
};
use zydeco_statics::TyckDiagnostic;
use zydeco_syntax::{
    HostOp, Pretty,
    fmt::{Mark, MarkKind, RcDoc},
};

/// Compiles source roots and reports every step.
pub struct Tracer<'a> {
    pub session: &'a CompilerSession,
    pub project: Arc<Project>,
    pub selection: &'a SpsSelection,
    /// Places in other files are given from this folder.
    pub folder: &'a Path,
    /// Whether to run every program as well.
    pub run: bool,
}

/// A trace that could not be started or finished.
#[derive(Debug, thiserror::Error)]
pub enum TraceError {
    #[error(transparent)]
    Source(#[from] SourceLoadError),
    #[error("cannot write the trace: {0}")]
    Output(#[from] io::Error),
}

impl Tracer<'_> {
    /// Compile the text that the session holds for `path`. The trace of a program that the compiler
    /// rejects is complete, and ends with the diagnostics.
    pub fn trace(
        &self, path: &Path, emit: impl FnMut(&Event) -> io::Result<()>,
    ) -> Result<(), TraceError> {
        let package = self.session.selection(&SourceReference::Path(path.into()), &self.project)?;
        let text = self.session.source_text(path)?.ok_or_else(|| SourceLoadError::Read {
            path: path.into(),
            source: Arc::new(io::ErrorKind::NotFound.into()),
        })?;
        Ok(self.record(&package, &text, Log(emit))?)
    }

    fn record<E: FnMut(&Event) -> io::Result<()>>(
        &self, package: &PackageId, text: &str, mut log: Log<E>,
    ) -> io::Result<()> {
        let start = Instant::now();
        let analysis = match self.session.analyze_package(package, self.project.clone()) {
            | Ok(analysis) => analysis,
            | Err(error) => {
                let found = self.unread(&error, &package.path, text);
                let elapsed = start.elapsed();
                let (names, nodes) = (Vec::new(), Vec::new());
                let text = text.to_owned();
                log.start(Program { language: Language::Source, text, size: 0, names, nodes })?;
                return log.pass("check", Outcome::Diagnostics(found), elapsed, Vec::new());
            }
        };
        let statics = self.session.materialize_arena(&analysis);
        let statics = statics.expect("an analyzed program can be checked again");
        let elapsed = start.elapsed();

        let map = analysis.spans().source_map().expect("an analysis has a source map");
        let file = map.files().iter().find(|file| file.path() == package.path);
        let file = file.expect("an analysis contains its root");
        let mut symbols = Symbols::default();
        let source = Source::new(file, analysis.spans(), analysis.scoped(), &statics, &mut symbols);
        log.start(source.program())?;
        if let Some(found) = analysis.outcome().diagnostics() {
            let found = found.iter().map(|found| self.rejected(found, map, &source));
            let result = Outcome::Diagnostics(found.collect());
            return log.pass("check", result, elapsed, Vec::new());
        }
        // Types and other things that only exist while checking leave no program behind.
        let Some(program) = &statics.core else {
            return log.pass("check", Outcome::Accepted, elapsed, Vec::new());
        };
        let scoped = analysis.scoped();
        let (folder, source, statics) = (Folder(self.folder), &source, &*statics);
        let core = Core { folder, program, spans: analysis.spans(), source, scoped, statics };
        let definitions = core.definitions(&mut symbols);
        let mut follower = Follower { log, core, symbols, definitions, run: false };
        let version = follower.core(elapsed)?;
        // Only computations run on a stack.
        let CoreRoot::Compu(_) = program.root() else { return Ok(()) };
        let builtin = match self.session.executable_program(&analysis) {
            | Ok(executable) => Some(executable.builtin),
            // It does without the host.
            | Err(ExecutableError::NonBuiltinExecutable { .. }) => None,
            | Err(error) => {
                let found = vec![Diagnostic { message: error.to_string(), site: None }];
                let result = Outcome::Diagnostics(found);
                return follower.log.pass("lower", result, Duration::ZERO, Vec::new());
            }
        };
        if let Some(builtin) = &builtin
            && self.run
        {
            follower.run = true;
            follower.log.evaluation(Evaluation::core(program, builtin))?;
        }
        self.lower(program, builtin.as_ref(), &mut follower, version)
    }

    /// Follow a computation through the stack languages.
    fn lower<E: FnMut(&Event) -> io::Result<()>>(
        &self, core: &CoreProgram, builtin: Option<&BuiltinPackagePlan>,
        follower: &mut Follower<'_, E>, mut version: Version,
    ) -> io::Result<()> {
        let start = Instant::now();
        let mut lowerer = RootLowerer { fragment: self.selection.fragment };
        let mut program = lowerer.run_with_builtin(core, builtin);
        let elapsed = start.elapsed();
        version = follower.lowered(&program, &version, elapsed)?;
        for pass in self.selection.plan.passes() {
            (program, version) = follower.pass(*pass, program, version)?;
        }
        follower.close(program, &version)
    }

    /// Why a program could not even be checked.
    fn unread(&self, error: &AnalysisError, path: &Path, text: &str) -> Vec<Diagnostic> {
        let units = Units::of(text);
        let diagnostics = error.diagnostics().into_iter().map(|found| {
            let site = found.site.map(|site| {
                if site.path() == path {
                    return Site::Range(units.range(site.range()));
                }
                let text = self.session.source_text(site.path()).ok().flatten().unwrap_or_default();
                let file = FileMap::local(text, Some(Arc::new(site.path().to_path_buf())));
                Site::Place(Folder(self.folder).place(&file, site.range().start))
            });
            Diagnostic { message: found.message, site }
        });
        diagnostics.collect()
    }

    /// Why a program was rejected.
    fn rejected(&self, found: &TyckDiagnostic, map: &SourceMap, source: &Source<'_>) -> Diagnostic {
        let lines: Vec<_> = std::iter::once(&found.message).chain(&found.help).cloned().collect();
        let site = found.primary.as_ref().and_then(|label| map.range(label.span));
        let site = site.map(|(file, bytes)| {
            if file.id() == source.file.id() {
                Site::Range(source.range(&bytes))
            } else {
                Site::Place(Folder(self.folder).place(file, bytes.start))
            }
        });
        Diagnostic { message: lines.join("\n"), site }
    }
}

/// Writes the events of a trace.
struct Log<E>(E);

impl<E: FnMut(&Event) -> io::Result<()>> Log<E> {
    fn start(&mut self, program: Program) -> io::Result<()> {
        (self.0)(&Event::Start { format: FORMAT, compiler: env!("CARGO_PKG_VERSION"), program })
    }

    fn pass(
        &mut self, name: &'static str, result: Outcome, elapsed: Duration, remarks: Vec<Remark>,
    ) -> io::Result<()> {
        let millis = elapsed.as_secs_f64() * 1000.0;
        (self.0)(&Event::Pass(Pass { name, millis, remarks, result }))
    }

    fn evaluation(&mut self, evaluation: Evaluation) -> io::Result<()> {
        (self.0)(&Event::Evaluation(evaluation))
    }
}

/// A printed program, as its reader and the next step know it.
struct Version {
    page: Page,
    /// The parts of the page that name a host operation.
    hosts: FxHashSet<usize>,
    /// Every node in the order of the text, whether or not the page shows it.
    order: Vec<Mark>,
    /// The core node that each of them was made for.
    nodes: FxHashMap<Mark, Option<Mark>>,
    /// The pattern that binds a definition.
    binders: FxHashMap<usize, Mark>,
}

/// Follows the program from step to step.
struct Follower<'a, E> {
    log: Log<E>,
    core: Core<'a>,
    symbols: Symbols,
    /// The variable behind every definition of a stack program. Those of the core program come
    /// first, and passes only add more.
    definitions: Vec<usize>,
    /// Whether to run every new program.
    run: bool,
}

impl<E: FnMut(&Event) -> io::Result<()>> Follower<'_, E> {
    fn core(&mut self, elapsed: Duration) -> io::Result<Version> {
        let formatter = zydeco_ir::fmt::Formatter::new(self.core.program.arena());
        let document = self.core.program.pretty(&formatter);
        let outline = Outline::of(&document);
        let nodes = outline.items.iter().map(|item| (item.mark, Some(item.mark))).collect();
        let page = self.page(&document, &outline, &nodes, |_| None);
        let origins = page.parts.iter().map(|part| {
            let bytes = self.core.local(part.mark)?;
            self.core.source.node(&bytes)
        });
        let origins: Vec<_> = origins.collect();
        let version = Version::new(&outline, page, nodes, |_| None);
        let shown = Outcome::Program(self.program(Language::Core, &version, &origins));
        self.log.pass("check", shown, elapsed, Vec::new())?;
        Ok(version)
    }

    fn lowered(
        &mut self, program: &FragmentProgram, input: &Version, elapsed: Duration,
    ) -> io::Result<Version> {
        let arena = program.as_program().arena();
        let formatter = zydeco_stackir::high::fmt::Formatter::new(&arena.admin, &arena.inner);
        let document = program.as_program().root().pretty(&formatter);
        let site = |node: Mark| arena.admin.site(EntityId::marked(node)?);
        let host = |node: Mark| Self::host_operation(&arena.inner, node);
        let (version, origins) = self.follow(&document, input, &arena.admin, site, host);
        let shown = Outcome::Program(self.program(Language::Sps, &version, &origins));
        self.log.pass("lower", shown, elapsed, Vec::new())?;
        self.evaluate::<Sps>(&arena.inner, program.as_program().root())?;
        Ok(version)
    }

    fn pass(
        &mut self, mut pass: SpsPass, program: FragmentProgram, input: Version,
    ) -> io::Result<(FragmentProgram, Version)> {
        let Numbered { program, nodes: numbers } = program.numbered();
        let start = Instant::now();
        let Ok(output) = pass.run(program);
        let elapsed = start.elapsed();
        let program = output.as_program();
        let arena = program.arena();
        let formatter = zydeco_stackir::high::fmt::Formatter::new(&arena.admin, &arena.inner);
        let document = program.root().pretty(&formatter);
        let origin = |node: Mark| {
            let number = arena.admin.number(EntityId::marked(node)?)?;
            Some(numbers[number].mark())
        };
        let host = |node: Mark| Self::host_operation(&arena.inner, node);
        let (version, origins) = self.follow(&document, &input, &arena.admin, origin, host);
        let mut said = FxHashSet::default();
        let remarks = arena.admin.remarks.iter().flatten().filter_map(|remark| {
            let node = match *input.page.places.get(&numbers[remark.site.index()].mark())? {
                | Place::At(part) => part,
                // The author compares two numbers by calling a host operation, and its code branches.
                | Place::Behind(part)
                    if remark.decision == Rule::BranchSelected.into()
                        && input.hosts.contains(&part) =>
                {
                    part
                }
                | Place::Behind(_) => return None,
            };
            let (decision, message) = (remark.decision.into(), remark.decision.to_string());
            // A pass can come to the same node more than once.
            said.insert((node, remark.decision)).then_some(Remark { node, decision, message })
        });
        let remarks = remarks.collect();
        // The text does not show a change of the code that it leaves out.
        let stays = |(new, old): (&Mark, &Mark)| {
            new.kind == old.kind && origin(*new).is_none_or(|origin| origin == *old)
        };
        let same = version.page.text == input.page.text
            && version.order.len() == input.order.len()
            && version.order.iter().zip(&input.order).all(stays);
        let result = if same {
            Outcome::Unchanged
        } else {
            Outcome::Program(self.program(Language::Sps, &version, &origins))
        };
        self.log.pass(pass.name(), result, elapsed, remarks)?;
        if !same {
            self.evaluate::<Sps>(&arena.inner, program.root())?;
        }
        drop(document);
        Ok((output, version))
    }

    fn close(&mut self, program: FragmentProgram, input: &Version) -> io::Result<()> {
        let Numbered { program, nodes: numbers } = program.numbered();
        let start = Instant::now();
        let Ok(program) = SpsLowConverter.run(program);
        let elapsed = start.elapsed();
        let arena = program.arena();
        let formatter = zydeco_stackir::low::fmt::Formatter::new(&arena.admin, &arena.inner);
        let document = program.root().pretty(&formatter);
        let origin = |node: Mark| {
            let number = arena.admin.number(EntityId::marked(node)?)?;
            Some(numbers[number].mark())
        };
        let (version, origins) = self.follow(&document, input, &arena.admin, origin, |_| None);
        let shown = Outcome::Program(self.program(Language::SpsLow, &version, &origins));
        self.log.pass("close", shown, elapsed, Vec::new())?;
        self.evaluate::<SpsLow>(&arena.inner, program.root())
    }

    /// The name of the host operation that a value makes callable.
    fn host_operation(nodes: &SpsInnerArena, node: Mark) -> Option<String> {
        let EntityId::Value(value) = EntityId::<Sps>::marked(node)? else { return None };
        Some(match nodes.builtin_functions.get(value)? {
            | HostOp::Intrinsic(op) => op.source_name(),
            | HostOp::Builtin(role) => role.source_name(),
        })
    }

    fn evaluate<P: Executable>(&mut self, nodes: &P::Nodes, root: P::CompuId) -> io::Result<()> {
        if self.run { self.log.evaluation(Evaluation::stack::<P>(nodes, root)) } else { Ok(()) }
    }

    /// Print a program whose nodes were made from those of `input`, with the origin of each part.
    fn follow<P: Phase>(
        &mut self, document: &RcDoc<'_>, input: &Version, admin: &AdminArena<P>,
        origin: impl Fn(Mark) -> Option<Mark>, host: impl Fn(Mark) -> Option<String>,
    ) -> (Version, Vec<Option<usize>>) {
        for (definition, _) in admin.defs.iter().skip(self.definitions.len()) {
            let original = admin.renamed.get(definition);
            let symbol = original.map(|original| self.definitions[original.index()]);
            self.definitions.push(symbol.unwrap_or_else(|| self.symbols.fresh()));
        }
        let outline = Outline::of(document);
        // A pattern that a step made for a variable has no site, but the variable has a pattern.
        let bound = |item: &Item| {
            let [definition] = item.names[..] else { return None };
            let original = |definition: &DefId| admin.renamed.get(*definition).copied();
            std::iter::successors(Some(DefId::from_index(definition)), original)
                .find_map(|definition| input.binders.get(&definition.index()).copied())
        };
        let origins = outline.items.iter().filter_map(|item| {
            let pattern = item.mark.kind == MarkKind::Pattern;
            let origin = origin(item.mark).or_else(|| bound(item).filter(|_| pattern));
            Some((item.mark, origin?))
        });
        let origins: FxHashMap<_, _> = origins.collect();
        let core = |node: Mark| *input.nodes.get(origins.get(&node)?)?;
        let nodes = outline.items.iter().map(|item| (item.mark, core(item.mark))).collect();
        let page = self.page(document, &outline, &nodes, &host);
        let origins = page.parts.iter().map(|part| {
            let (Place::At(shown) | Place::Behind(shown)) =
                *input.page.places.get(origins.get(&part.mark)?)?;
            Some(shown)
        });
        let origins = origins.collect();
        (Version::new(&outline, page, nodes, host), origins)
    }

    /// Lay out the author's part of a program: what was made from the file, and what a step invented
    /// for a variable of the file. A name stands for the rest, like `‹int/add›` or `‹int.zy:12›`.
    fn page(
        &self, document: &RcDoc<'_>, outline: &Outline, nodes: &FxHashMap<Mark, Option<Mark>>,
        host: impl Fn(Mark) -> Option<String>,
    ) -> Page {
        let own = |item: &Item| match nodes[&item.mark] {
            // The author names a host operation, but did not write what it does.
            | Some(core) => self.core.local(core).is_some() && host(item.mark).is_none(),
            | None => {
                let binds = |name: &usize| self.core.source.binds(self.definitions[*name]);
                item.names.iter().any(binds)
            }
        };
        outline.page(document, own, |item| {
            let file = || {
                let place = self.core.place(nodes[&item.mark]?)?;
                Some(place.rsplit('/').next()?.to_owned())
            };
            host(item.mark).or_else(file)
        })
    }

    fn program(
        &self, language: Language, Version { page, nodes, .. }: &Version, origins: &[Option<usize>],
    ) -> Program {
        let names = page.names.iter().map(|name| Name {
            range: name.range,
            symbol: self.definitions[name.definition],
            binds: name.binds,
        });
        let shown = page.parts.iter().zip(origins).map(|(part, origin)| {
            let foreign = nodes[&part.mark].filter(|core| self.core.local(*core).is_none());
            // Checked facts are about core nodes. Later nodes lead back to them.
            let checked = (language == Language::Core).then_some(part.mark);
            Node {
                range: part.range,
                origin: *origin,
                ty: checked.and_then(|node| self.core.ty(node)),
                protocol: checked.and_then(|node| self.core.protocol(node)),
                place: foreign.and_then(|core| self.core.place(core)),
            }
        });
        Program {
            language,
            text: page.text.clone(),
            size: nodes.len(),
            names: names.collect(),
            nodes: shown.collect(),
        }
    }
}

impl Version {
    fn new(
        outline: &Outline, page: Page, nodes: FxHashMap<Mark, Option<Mark>>,
        host: impl Fn(Mark) -> Option<String>,
    ) -> Self {
        let hosts = page.parts.iter().enumerate().filter(|(_, part)| host(part.mark).is_some());
        let hosts = hosts.map(|(part, _)| part).collect();
        let order = outline.items.iter().map(|item| item.mark).collect();
        let patterns = outline.items.iter().filter(|item| item.mark.kind == MarkKind::Pattern);
        let binders = patterns.filter_map(|item| Some((*item.names.first()?, item.mark)));
        Self { page, hosts, order, nodes, binders: binders.collect() }
    }
}
