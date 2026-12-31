//! Field puns, where one identifier names both a field and the variable it carries.

use std::ops::Range;
use zydeco_surface::textual::{LexicalRole, LexicalTokens};

/// The punctuation that announces a punned field.
#[derive(Clone, Copy, Debug)]
pub(crate) enum PunMarker {
    /// `= x`, short for `#x = x`.
    Equals,
    /// `/x`, short for `/x = x`.
    Slash,
}

/// A field pun, located by the offset where its marker starts.
#[derive(Clone, Copy, Debug)]
pub(crate) struct FieldPun {
    marker: PunMarker,
    start: usize,
}

impl FieldPun {
    /// Recognize a pun by the source between the start of a field and its payload.
    ///
    /// The long forms spell the field's name there, whereas a pun has only its marker.
    pub(crate) fn recognize(
        marker: PunMarker, source: &str, start: usize, payload: usize,
    ) -> Option<Self> {
        let prefix = source.get(start..payload)?;
        let tokens = LexicalTokens::new(prefix).filter(|token| token.role != LexicalRole::Comment);
        (tokens.count() == 1).then_some(Self { marker, start })
    }

    /// Replace the pun whose identifier covers `name` by its long form, carrying `variable`.
    pub(crate) fn expand(
        self, source: &str, name: Range<usize>, variable: &str,
    ) -> (Range<usize>, String) {
        let marker = &source[self.start..name.start];
        let field = &source[name.clone()];
        let text = match self.marker {
            | PunMarker::Equals => format!("#{field} {marker}{variable}"),
            | PunMarker::Slash => format!("{marker}{field} = {variable}"),
        };
        (self.start..name.end, text)
    }
}
