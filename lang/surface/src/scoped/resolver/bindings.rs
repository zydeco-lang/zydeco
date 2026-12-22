//! Binding flavors, parameter abstractions, copattern spines, and lexical `in`/`that` emission.

use super::{FoldResult, ResolveFolder};
use crate::scoped::blocks::take_or_alloc_residual;
use crate::scoped::syntax::*;
use crate::textual::syntax as t;
use rustc_hash::FxHashMap;
use zydeco_foundation::err::CollectReported;
use zydeco_syntax::SpanView;

#[derive(Clone, Copy)]
pub(super) enum TextualCoPatItem {
    Pat(t::PatId),
    Dtor(DtorName),
}

enum Segment<P> {
    Plain(Vec<P>),
    Value(P),
    Dtor(DtorName),
}

pub(super) fn flatten_textual_copattern(
    textual: &t::TextArena, id: t::CoPatId,
) -> Vec<TextualCoPatItem> {
    let mut out = Vec::new();
    collect_textual_copattern(textual, id, &mut out);
    out
}

fn collect_textual_copattern(
    textual: &t::TextArena, id: t::CoPatId, out: &mut Vec<TextualCoPatItem>,
) {
    zydeco_foundation::stack::maybe_grow(|| {
        let mut current = id;
        let mut right_reversed = Vec::new();
        let leaf = loop {
            match &textual.copats[&current] {
                | t::CoPattern::App(t::Appli(items)) => {
                    let mut idx = items.len();
                    while idx > 1 {
                        idx -= 1;
                        right_reversed.push(items[idx]);
                    }
                    if let Some(&first) = items.first() {
                        current = first;
                    } else {
                        break None;
                    }
                }
                | other => break Some(other),
            }
        };
        match leaf {
            | Some(t::CoPattern::Pat(pat)) => out.push(TextualCoPatItem::Pat(*pat)),
            | Some(t::CoPattern::Dtor(dtor)) => out.push(TextualCoPatItem::Dtor(*dtor)),
            | Some(t::CoPattern::App(_)) | None => {}
        }
        for item in right_reversed.into_iter().rev() {
            collect_textual_copattern(textual, item, out);
        }
    });
}

fn split_segments(
    items: &[TextualCoPatItem], flavor: ParameterFlavor,
) -> (Vec<Segment<t::PatId>>, bool) {
    let mut segments = Vec::new();
    let mut run = Vec::new();
    let mut has_dtor = false;
    for &item in items {
        match item {
            | TextualCoPatItem::Pat(pat) => match flavor {
                | ParameterFlavor::Plain => run.push(pat),
                | ParameterFlavor::Value => segments.push(Segment::Value(pat)),
            },
            | TextualCoPatItem::Dtor(dtor) => {
                has_dtor = true;
                if !run.is_empty() {
                    segments.push(Segment::Plain(std::mem::take(&mut run)));
                }
                segments.push(Segment::Dtor(dtor));
            }
        }
    }
    if !run.is_empty() {
        segments.push(Segment::Plain(run));
    }
    (segments, has_dtor)
}

impl<O: super::ResolutionObserver> ResolveFolder<'_, O> {
    pub(in crate::scoped) fn lower_binding(
        &mut self, binding: t::GenBind<t::TermId>, mode: t::DefinitionMode, id: t::TermId,
        preallocated: Option<&FxHashMap<t::DefId, DefId>>,
    ) -> FoldResult<Definition> {
        let t::GenBind { flavor, binder, params, ty, bindee } = binding;
        let source = bindee.into();
        let items = params.map(|p| flatten_textual_copattern(self.textual, p)).unwrap_or_default();
        let param_flavor = if flavor == t::BindingFlavor::Value {
            ParameterFlavor::Value
        } else {
            ParameterFlavor::Plain
        };
        let (segments, has_dtor) = split_segments(&items, param_flavor);
        if param_flavor == ParameterFlavor::Value && has_dtor {
            let origin = params.expect("dtor came from parameters");
            return Err(self.report_primary(super::ResolveError::ValueParameterNotPattern(
                origin.span(self.spans).clone().make(origin),
            )));
        }

        let body_res = self.lower_binding_body(flavor, binder, &segments, bindee, source);
        let classifier_res = if ty.is_none() && flavor == t::BindingFlavor::Plain {
            Ok(self.builder.alloc_term(Hole, source))
        } else {
            self.lower_classifier(&items, param_flavor, has_dtor, ty, source)
        };
        let binder_res = self.lower_pattern(binder, preallocated);

        let body = body_res?;
        let classifier = classifier_res?;
        let binder = binder_res?;
        let header_flavor = match flavor {
            | t::BindingFlavor::Recursive => Some(BindingHeaderFlavor::Recursive),
            | t::BindingFlavor::Computation => Some(BindingHeaderFlavor::Computation),
            | t::BindingFlavor::Plain | t::BindingFlavor::Value => None,
        };
        let bindee = if let Some(flavor) = header_flavor {
            let header = BindingHeader { flavor, body, classifier };
            let tm = self.builder.alloc_term(Thunk(body), source);
            let thunk = self.builder.thunk(source);
            let ty = self.builder.alloc_term(App(thunk, vec![classifier]), source);
            let bindee = self.builder.alloc_term(Ann { tm, ty }, source);
            self.builder.binding_headers.insert_new(bindee, header);
            bindee
        } else {
            self.builder.alloc_term(Ann { tm: body, ty: classifier }, source)
        };
        let bindee = match mode {
            | t::DefinitionMode::Transparent => bindee,
            | t::DefinitionMode::Nominal => self.builder.alloc_term(Sealed(bindee), id.into()),
        };
        Ok(Definition { binder, bindee })
    }

    fn lower_binding_body(
        &mut self, flavor: t::BindingFlavor, binder: t::PatId, segments: &[Segment<t::PatId>],
        bindee: t::TermId, source: t::EntityId,
    ) -> FoldResult<TermId> {
        let mark = self.scope.mark();
        let fix_binder = if flavor == t::BindingFlavor::Recursive {
            let prev_copy = self.secondary_copy;
            self.secondary_copy = true;
            let res = self.lower_pattern(binder, None);
            self.secondary_copy = prev_copy;
            Some(res)
        } else {
            None
        };
        let segs_res = self.lower_segments_and_body(segments, bindee, source);
        self.scope.rollback(mark);
        let fix_binder = fix_binder.transpose()?;
        let mut body = segs_res?;
        if let Some(fix_binder) = fix_binder {
            body = self.builder.alloc_term(Fix(fix_binder, body), source);
        }
        Ok(body)
    }

    /// Freshen the leading parameters for the signature. A destructor stops the
    /// telescope and discards the written result after resolving it in the outer scope.
    fn lower_classifier(
        &mut self, items: &[TextualCoPatItem], flavor: ParameterFlavor, has_dtor: bool,
        ty: Option<t::TermId>, source: t::EntityId,
    ) -> FoldResult<TermId> {
        if has_dtor && let Some(ty) = ty {
            self.lower_term(ty)?;
        }
        let mark = self.scope.mark();
        let (pats, result) = if has_dtor {
            let hole = self.builder.alloc_term(Hole, source);
            (self.lower_classifier_pats(items), Ok(hole))
        } else {
            let pats = self.lower_classifier_pats(items);
            let result = match ty {
                | Some(ty) => self.lower_term(ty),
                | None => Ok(self.builder.alloc_term(Hole, source)),
            };
            (pats, result)
        };
        self.scope.rollback(mark);
        let pats = pats?;
        let result = result?;
        Ok(match flavor {
            | ParameterFlavor::Plain if pats.is_empty() => result,
            | ParameterFlavor::Plain => self.builder.alloc_term(Pi(pats, result), source),
            | ParameterFlavor::Value => pats
                .into_iter()
                .rev()
                .fold(result, |body, pat| self.builder.alloc_term(ValPi(pat, body), source)),
        })
    }

    fn lower_classifier_pats(&mut self, items: &[TextualCoPatItem]) -> FoldResult<Vec<PatId>> {
        let prev = self.secondary_copy;
        self.secondary_copy = true;
        let res = items
            .iter()
            .map_while(|item| match item {
                | TextualCoPatItem::Pat(pat) => Some(self.lower_pattern(*pat, None)),
                | TextualCoPatItem::Dtor(_) => None,
            })
            .collect_reported();
        self.secondary_copy = prev;
        res
    }

    fn lower_segments_and_body(
        &mut self, segments: &[Segment<t::PatId>], body_term: t::TermId, source: t::EntityId,
    ) -> FoldResult<TermId> {
        let lowered = segments
            .iter()
            .map(|segment| match segment {
                | Segment::Plain(pats) => pats
                    .iter()
                    .map(|p| self.lower_pattern(*p, None))
                    .collect_reported()
                    .map(Segment::Plain),
                | Segment::Value(pat) => self.lower_pattern(*pat, None).map(Segment::Value),
                | Segment::Dtor(dtor) => Ok(Segment::Dtor(*dtor)),
            })
            .collect_reported::<Vec<_>>();
        let body = self.lower_term(body_term)?;
        Ok(lowered?.into_iter().rev().fold(body, |acc, seg| match seg {
            | Segment::Plain(pats) => self.builder.alloc_term(Abs(pats, acc), source),
            | Segment::Value(pat) => self.builder.alloc_term(Term::ValAbs(Abs(pat, acc)), source),
            | Segment::Dtor(dtor) => self
                .builder
                .alloc_term(CoMatch { arms: vec![CoMatcher { dtor, tail: acc }] }, source),
        }))
    }

    pub(super) fn lower_abstraction(
        &mut self, t::Abs(params, tail): t::Abs<t::CoPatId, t::TermId>, id: t::TermId,
    ) -> FoldResult<TermId> {
        let items = flatten_textual_copattern(self.textual, params);
        let (segments, has_dtor) = split_segments(&items, ParameterFlavor::Plain);
        let ann = match self.textual.terms[&tail] {
            | t::Term::Ann(t::Ann { tm, ty }) => Some((tm, ty)),
            | _ => None,
        };
        let body_term = ann.map_or(tail, |(tm, _)| tm);
        let mark = self.scope.mark();
        let body = self.lower_segments_and_body(&segments, body_term, id.into());
        self.scope.rollback(mark);

        let Some((_, ty)) = ann else { return body };
        if has_dtor {
            let mark = self.scope.mark();
            let result = self.lower_term(ty);
            self.scope.rollback(mark);
            result?;
            return body;
        }
        let ty =
            self.lower_classifier(&items, ParameterFlavor::Plain, false, Some(ty), id.into())?;
        Ok(self.builder.alloc_term(Ann { tm: body?, ty }, id.into()))
    }

    pub(super) fn lower_value_abstraction(
        &mut self, t::Abs(params, tail): t::Abs<t::CoPatId, t::TermId>, id: t::TermId,
    ) -> FoldResult<TermId> {
        let items = flatten_textual_copattern(self.textual, params);
        let (segments, has_dtor) = split_segments(&items, ParameterFlavor::Value);
        if has_dtor {
            return Err(self.report_primary(super::ResolveError::ValueParameterNotPattern(
                params.span(self.spans).clone().make(params),
            )));
        }
        let mark = self.scope.mark();
        let body = self.lower_segments_and_body(&segments, tail, id.into());
        self.scope.rollback(mark);
        body
    }

    pub(super) fn lower_fix(
        &mut self, t::Fix(binder, body): t::Fix<t::PatId, t::TermId>, id: t::TermId,
    ) -> FoldResult<TermId> {
        let mark = self.scope.mark();
        let binder = self.lower_pattern(binder, None);
        let body = binder.and_then(|binder| Ok((binder, self.lower_term(body)?)));
        self.scope.rollback(mark);
        let (binder, body) = body?;
        Ok(self.builder.alloc_term(Fix(binder, body), id.into()))
    }

    pub(super) fn lower_do(
        &mut self, t::Bind { binder, bindee, tail }: t::Bind<t::PatId, t::TermId, t::TermId>,
        id: t::TermId,
    ) -> FoldResult<TermId> {
        let bindee = self.lower_term(bindee);
        let mark = self.scope.mark();
        let binder = self.lower_pattern(binder, None);
        let res = match (bindee, binder) {
            | (Ok(bindee), Ok(binder)) => {
                self.lower_term(tail).map(|tail| Bind { binder, bindee, tail })
            }
            | (Err(err), _) | (_, Err(err)) => Err(err),
        };
        self.scope.rollback(mark);
        Ok(self.builder.alloc_term(res?, id.into()))
    }

    pub(super) fn lower_let_in(
        &mut self, binding: t::GenBind<t::TermId>, mode: t::DefinitionMode, tail: t::TermId,
        id: t::TermId,
    ) -> FoldResult<TermId> {
        let mark = self.scope.mark();
        let res = self.lower_binding(binding, mode, id, None).and_then(
            |Definition { binder, bindee }| {
                self.lower_term(tail).map(|tail| Let { binder, bindee, tail })
            },
        );
        self.scope.rollback(mark);
        Ok(self.builder.alloc_term(res?, id.into()))
    }

    pub(super) fn lower_context_bind(
        &mut self, t::ContextBind { mode, binding, placement, tail }: t::ContextBind, id: t::TermId,
    ) -> FoldResult<TermId> {
        match placement {
            | t::Placement::In => self.lower_let_in(binding, mode, tail, id),
            | t::Placement::That => {
                if self.scope.boundary.is_none() || !self.active_block_candidates.contains_key(&id)
                {
                    return Err(self.report_primary(super::ResolveError::UnenclosedThat(
                        *id.span(self.spans),
                    )));
                }
                let tail = self.lower_term(tail)?;
                Ok(take_or_alloc_residual(
                    &mut self.builder,
                    &mut self.active_block_candidates,
                    id,
                    tail,
                ))
            }
        }
    }

    pub(super) fn lower_param(
        &mut self, t::Param { flavor, binder, placement, tail }: t::Param, id: t::TermId,
    ) -> FoldResult<TermId> {
        match placement {
            | t::Placement::In => {
                let mark = self.scope.mark();
                let binder = self.lower_pattern(binder, None);
                let tail = binder.and_then(|binder| Ok((binder, self.lower_term(tail)?)));
                self.scope.rollback(mark);
                let (binder, tail) = tail?;
                let term: Term = match flavor {
                    | ParameterFlavor::Plain => Abs(vec![binder], tail).into(),
                    | ParameterFlavor::Value => Term::ValAbs(Abs(binder, tail)),
                };
                Ok(self.builder.alloc_term(term, id.into()))
            }
            | t::Placement::That => {
                if self.scope.boundary.is_none() || !self.active_block_candidates.contains_key(&id)
                {
                    return Err(self.report_primary(super::ResolveError::UnenclosedThat(
                        *id.span(self.spans),
                    )));
                }
                let tail = self.lower_term(tail)?;
                Ok(take_or_alloc_residual(
                    &mut self.builder,
                    &mut self.active_block_candidates,
                    id,
                    tail,
                ))
            }
        }
    }

    pub(super) fn lower_comatch(
        &mut self, t::CoMatchParam { arms }: t::CoMatchParam, id: t::TermId,
    ) -> FoldResult<TermId> {
        let clauses = arms
            .into_iter()
            .map(|t::CoMatcherParam { params, tail }| {
                let items = flatten_textual_copattern(self.textual, params);
                let mark = self.scope.mark();
                let mut lowered = Vec::with_capacity(items.len());
                let mut failed = None;
                for item in items {
                    match item {
                        | TextualCoPatItem::Pat(pat) => match self.lower_pattern(pat, None) {
                            | Ok(pat) => lowered.push(CoPatternItem::Pat(pat)),
                            | Err(err) => failed = Some(err),
                        },
                        | TextualCoPatItem::Dtor(dtor) => lowered.push(CoPatternItem::Dtor(dtor)),
                    }
                }
                let tail_res = self.lower_term(tail);
                self.scope.rollback(mark);
                if let Some(err) = failed {
                    let _ = tail_res?;
                    return Err(err);
                }
                let spine = CoPatternSpine::from_items(lowered)
                    .expect("parsed comatch clauses have a nonempty copattern spine");
                Ok(CoPatternClause { spine, tail: tail_res? })
            })
            .collect_reported::<Vec<_>>()?;
        Ok(self.builder.alloc_term(CoMatchClauses { clauses }, id.into()))
    }
}
