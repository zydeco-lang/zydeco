//! What the checker knows about the nodes of a core program.

use crate::source::{Folder, Short, Source, Symbols};
use std::ops::Range as Bytes;
use zydeco_foundation::{dense::DenseId, span::Span};
use zydeco_ir::{
    CoreProgram,
    syntax::{CompuId, Computation, Let, VPatId, Value, ValueId},
};
use zydeco_statics::arena::StaticsArena;
use zydeco_surface::{scoped::arena::ScopedArena, textual::syntax::SpanArena};
use zydeco_syntax::fmt::{Mark, MarkKind};

pub struct Core<'a> {
    pub folder: Folder<'a>,
    pub program: &'a CoreProgram,
    pub spans: &'a SpanArena,
    pub source: &'a Source<'a>,
    pub scoped: &'a ScopedArena,
    pub statics: &'a StaticsArena,
}

impl Core<'_> {
    fn span(&self, node: Mark) -> Option<Span> {
        let span = match node.kind {
            | MarkKind::Pattern => self.program.vpat_spans.get(VPatId::from_index(node.index)),
            | MarkKind::Value => self.program.value_spans.get(ValueId::from_index(node.index)),
            | MarkKind::Computation => {
                self.program.compu_spans.get(CompuId::from_index(node.index))
            }
            | MarkKind::Definition | MarkKind::Stack => None,
        };
        span.copied()
    }

    /// The part of the traced file that a node was elaborated from. The binding of a value that
    /// comes from another file can still name it here.
    pub fn local(&self, node: Mark) -> Option<Bytes<usize>> {
        let map = self.spans.source_map()?;
        let local = |node| self.source.local(map, self.span(node)?);
        local(node).or_else(|| local(self.binder(node)?))
    }

    fn binder(&self, node: Mark) -> Option<Mark> {
        let arena = self.program.arena();
        let binder = match node.kind {
            | MarkKind::Value => match &arena.values[ValueId::from_index(node.index)] {
                | Value::Let(Let { binder, .. }) => binder,
                | _ => return None,
            },
            | MarkKind::Computation => match &arena.compus[CompuId::from_index(node.index)] {
                | Computation::Let(Let { binder, .. }) => binder,
                | _ => return None,
            },
            | MarkKind::Pattern | MarkKind::Definition | MarkKind::Stack => return None,
        };
        Some(MarkKind::Pattern.at(*binder))
    }

    /// Where a node was elaborated from, in whichever file.
    pub fn place(&self, node: Mark) -> Option<String> {
        let (file, bytes) = self.spans.source_map()?.range(self.span(node)?)?;
        Some(self.folder.place(file, bytes.start))
    }

    pub fn ty(&self, node: Mark) -> Option<String> {
        let facts = &self.statics.core_facts;
        let ty = match node.kind {
            | MarkKind::Pattern => facts.vpats.get(VPatId::from_index(node.index)),
            | MarkKind::Value => facts.values.get(ValueId::from_index(node.index)),
            | MarkKind::Computation => facts.compus.get(CompuId::from_index(node.index)),
            | MarkKind::Definition | MarkKind::Stack => None,
        };
        Some(Short::ty(ty?, self.scoped, self.statics))
    }

    pub fn protocol(&self, node: Mark) -> Option<String> {
        let program = self.program;
        match node.kind {
            | MarkKind::Pattern => {
                program.pattern_protocols.get(VPatId::from_index(node.index)).map(Short::of)
            }
            | MarkKind::Value => {
                program.value_protocols.get(ValueId::from_index(node.index)).map(Short::of)
            }
            | MarkKind::Computation => {
                program.compu_protocols.get(CompuId::from_index(node.index)).map(Short::of)
            }
            | MarkKind::Definition | MarkKind::Stack => None,
        }
    }

    /// The variable of the source behind every variable of the program.
    pub fn definitions(&self, symbols: &mut Symbols) -> Vec<usize> {
        let known = &self.statics.core_facts.vars;
        let variables = self.program.vars.iter().map(|(var, _)| match known.get(var) {
            | Some(binder) => symbols.bound_at(*binder),
            | None => symbols.fresh(),
        });
        variables.collect()
    }
}
