//! The traced file as its author wrote it: resolved names and checked types.

use crate::event::{Language, Name, Node, Program, Range};
use rustc_hash::FxHashMap;
use std::{
    cmp::Reverse,
    fmt::{self, Display, Write},
    ops::Range as Bytes,
    path::Path,
};
use zydeco_foundation::{
    arena::ArenaAccess,
    span::{FileMap, SourceMap, Span},
};
use zydeco_statics::{
    arena::StaticsArena,
    fmt::Formatter,
    syntax::{AnnId, TermAnnId},
};
use zydeco_surface::{
    scoped::{
        arena::ScopedArena,
        syntax::{DefId, Internal, PatId, Pattern, Term},
    },
    textual::{
        lexer::{LexicalRole, LexicalTokens},
        syntax::SpanArena,
    },
};
use zydeco_syntax::{Abs, CoMatch, Pretty, Ugly};

/// Numbers for variables. Whatever was bound at one place in the source is one variable, even when
/// the resolver made several definitions of it.
#[derive(Default)]
pub struct Symbols {
    bound: FxHashMap<usize, usize>,
    count: usize,
}

impl Symbols {
    pub fn fresh(&mut self) -> usize {
        self.count += 1;
        self.count - 1
    }

    /// The variable that is bound at a place.
    pub fn bound_at(&mut self, binder: Span) -> usize {
        if let Some(symbol) = self.bound.get(&binder.lo()) {
            return *symbol;
        }
        let symbol = self.fresh();
        self.bound.insert(binder.lo(), symbol);
        symbol
    }
}

/// How many UTF-16 units come before a byte.
pub struct Units(Vec<usize>);

impl Units {
    pub fn of(text: &str) -> Self {
        let mut before = vec![0; text.len() + 1];
        let mut units = 0;
        for (at, c) in text.char_indices() {
            before[at..at + c.len_utf8()].fill(units);
            units += c.len_utf16();
        }
        before[text.len()] = units;
        Self(before)
    }

    pub fn range(&self, bytes: &Bytes<usize>) -> Range {
        Range(self.0[bytes.start], self.0[bytes.end])
    }
}

/// The start of a type or protocol, as much as fits on a screen. That of a library package fills
/// pages.
pub struct Short {
    text: String,
    room: usize,
}

impl Short {
    const LONG: usize = 200;

    pub fn of(text: &impl Display) -> String {
        let mut short = Self { text: String::new(), room: Self::LONG };
        // Writing only fails at the end of the room.
        let _ = write!(short, "{text}");
        short.text
    }

    pub fn ty<T>(ty: &T, scoped: &ScopedArena, statics: &StaticsArena) -> String
    where
        T: for<'f> Pretty<'f, Formatter<'f>>,
    {
        Self::of(&ty.ugly(&Formatter::new(scoped, statics).with_room(Self::LONG)))
    }
}

impl Write for Short {
    fn write_str(&mut self, piece: &str) -> fmt::Result {
        let end = piece.char_indices().nth(self.room).map(|(end, _)| end);
        self.text.push_str(&piece[..end.unwrap_or(piece.len())]);
        if end.is_some() {
            self.text.push('…');
            return Err(fmt::Error);
        }
        self.room -= piece.chars().count();
        Ok(())
    }
}

/// The folder from which places in other files are given.
#[derive(Clone, Copy)]
pub struct Folder<'a>(pub &'a Path);

impl Folder<'_> {
    /// A line in some file, such as `lib/std/primitive/int.zy:12`.
    pub fn place(self, file: &FileMap, byte: usize) -> String {
        let path = file.path();
        let path = path.strip_prefix(self.0).unwrap_or(&path);
        format!("{}:{}", path.display(), file.line_col(byte).line + 1)
    }
}

/// How a term is related to the text at its place. The resolver puts several terms at one place.
enum Standing {
    /// It is written there if it is the first one.
    First,
    /// It is written there, but its parts come before it.
    Last,
    /// Something else is written there, like the body in `let ! f (x : A) = body`, which gives its
    /// place to the whole function.
    Around,
    /// It keeps the place for another one, and is written there only if none comes.
    Instead,
}

impl Standing {
    fn of(
        form: &Term, text: &str, scoped: &ScopedArena, is_there: &impl Fn(PatId) -> bool,
    ) -> Self {
        let function = |parameter: PatId| {
            if is_there(parameter) { Self::Last } else { Self::Around }
        };
        match form {
            | Term::Hole(_) => Self::Instead,
            // `let ! f = (body)` stands for a thunk of the body.
            | Term::Thunk(_) if !text.starts_with('{') => Self::Around,
            | Term::Let(_) | Term::RecGroup(_) | Term::Pack(_) | Term::MoBlock(_) => Self::Last,
            | Term::Abs(Abs(parameters, _)) => function(parameters[0]),
            | Term::ValAbs(Abs(parameter, _)) => function(*parameter),
            // In `fn .run x => body` it belongs to the function inside.
            | Term::CoMatch(CoMatch { arms }) => {
                match arms.first().map(|arm| &scoped.terms[&arm.tail]) {
                    | Some(tail @ Term::Abs(_)) => Self::of(tail, text, scoped, is_there),
                    | _ => Self::First,
                }
            }
            | _ => Self::First,
        }
    }
}

/// The nodes and names of one file.
pub struct Source<'a> {
    pub file: &'a FileMap,
    units: Units,
    /// The variables by the places of their names, and whether they are bound there.
    names: FxHashMap<Bytes<usize>, (usize, bool)>,
    /// Outer nodes first. No two of them cross, because the parser made them.
    nodes: Vec<(Bytes<usize>, Option<String>)>,
    /// Variables with smaller numbers are bound in this file.
    foreign: usize,
}

impl<'a> Source<'a> {
    pub fn new(
        file: &'a FileMap, spans: &SpanArena, scoped: &ScopedArena, statics: &StaticsArena,
        symbols: &mut Symbols,
    ) -> Self {
        let map = spans.source_map().expect("an analysis has a source map");
        let local = |span: Span| {
            let (found, range) = map.range(span)?;
            (found.id() == file.id()).then_some(range)
        };
        // Where a definition is bound, unless it is built in.
        let binder = |def: DefId| {
            let bound = scoped.origins.source(&def.into())?;
            (!scoped.is_prelude_definition(def)).then(|| spans[&bound])
        };
        let mut names = FxHashMap::default();
        for (def, _) in scoped.defs.iter() {
            if let Some(span) = binder(*def)
                && let Some(range) = local(span)
            {
                names.insert(range, (symbols.bound_at(span), true));
            }
        }
        let foreign = symbols.count;
        let (mut built_in, mut os) = (FxHashMap::default(), None);
        let (mut nodes, mut kept) = (FxHashMap::default(), Vec::new());
        for (term, form) in scoped.terms.iter() {
            let Some(entity) = scoped.origins.source(&term.into()) else { continue };
            let Some(range) = local(spans[&entity]) else { continue };
            match form {
                | Term::Var(def) => {
                    names.entry(range.clone()).or_insert_with(|| match binder(*def) {
                        | Some(span) => (symbols.bound_at(span), false),
                        | None => (*built_in.entry(*def).or_insert_with(|| symbols.fresh()), false),
                    });
                }
                // A program can name this type even if nothing binds it.
                | Term::Internal(Internal::OS) => {
                    let symbol = *os.get_or_insert_with(|| symbols.fresh());
                    names.insert(range.clone(), (symbol, false));
                }
                | _ => {}
            }
            let is_there = |pattern: PatId| {
                let bound = scoped.origins.source(&pattern.into()).and_then(|at| local(spans[&at]));
                bound.is_some_and(|bound| range.start <= bound.start && bound.end <= range.end)
            };
            let ty = statics.term_annotation(term).and_then(|term| match term {
                | TermAnnId::Value(_, ty) | TermAnnId::Compu(_, ty) => Some(AnnId::Type(ty)),
                | TermAnnId::Type(_, kind) => Some(AnnId::Kind(kind)),
                | TermAnnId::Kind(_) | TermAnnId::Hole(_) => None,
            });
            match Standing::of(form, &file.source()[range.clone()], scoped, &is_there) {
                | Standing::First => {
                    nodes.entry(range).or_insert(ty);
                }
                | Standing::Last => {
                    nodes.insert(range, ty);
                }
                | Standing::Around => {
                    nodes.entry(range).or_insert(None);
                }
                | Standing::Instead => kept.push((range, ty)),
            }
        }
        // The resolver makes up patterns, too, but only in the place of a term.
        for (pattern, form) in scoped.pats.iter() {
            let Some(entity) = scoped.origins.source(&pattern.into()) else { continue };
            let Some(range) = local(spans[&entity]) else { continue };
            let ty = match form {
                | Pattern::Var(def) => statics.annotations_var.get(def).copied(),
                | _ => None,
            };
            nodes.entry(range).or_insert(ty);
        }
        for (range, ty) in kept {
            nodes.entry(range).or_insert(ty);
        }
        let nodes = nodes.into_iter().map(|(range, ty)| {
            let ty = ty.map(|ty| Short::ty(&ty, scoped, statics));
            (range, ty)
        });
        let mut nodes: Vec<_> = nodes.collect();
        nodes.sort_by_key(|(range, _)| (range.start, Reverse(range.end)));
        Self { file, units: Units::of(file.source()), names, nodes, foreign }
    }

    /// Whether a variable is bound in this file.
    pub fn binds(&self, symbol: usize) -> bool {
        symbol < self.foreign
    }

    /// The bytes that a span covers in this file.
    pub fn local(&self, map: &SourceMap, span: Span) -> Option<Bytes<usize>> {
        let (found, range) = map.range(span)?;
        (found.id() == self.file.id()).then_some(range)
    }

    /// The node that some bytes are the text of.
    pub fn node(&self, bytes: &Bytes<usize>) -> Option<usize> {
        let place = (bytes.start, Reverse(bytes.end));
        self.nodes.binary_search_by_key(&place, |(range, _)| (range.start, Reverse(range.end))).ok()
    }

    pub fn range(&self, bytes: &Bytes<usize>) -> Range {
        self.units.range(bytes)
    }

    pub fn program(&self) -> Program {
        let tokens = LexicalTokens::new(self.file.source());
        let names = tokens.filter(|token| {
            matches!(token.role, LexicalRole::UpperIdentifier | LexicalRole::LowerIdentifier)
        });
        let names = names.filter_map(|token| {
            let (symbol, binds) = *self.names.get(&token.range)?;
            Some(Name { range: self.range(&token.range), symbol, binds })
        });
        let nodes = self.nodes.iter().map(|(bytes, ty)| Node {
            range: self.range(bytes),
            origin: None,
            ty: ty.clone(),
            protocol: None,
            place: None,
        });
        Program {
            language: Language::Source,
            text: self.file.source().to_owned(),
            size: self.nodes.len(),
            names: names.collect(),
            nodes: nodes.collect(),
        }
    }
}
