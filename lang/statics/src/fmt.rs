//! Formatters for scoped and statics entities in the type checker.
//!
//! Gap discipline follows the formatter layout laws:
//! a gap the canonical families declare as a boundary renders as `RcDoc::line()`
//! inside a group, so the width can break it, while `RcDoc::space()` is reserved
//! for gaps the layout laws pin as canonical spacing, which never break.

use super::syntax::*;
use crate::arena::StaticsArena;
use std::cell::Cell;
use zydeco_surface::scoped::syntax::ScopedArena;

/* -------------------------------- Formatter ------------------------------- */

pub use zydeco_syntax::{Pretty, Ugly};

pub struct Formatter<'arena> {
    scoped: &'arena ScopedArena,
    statics: &'arena StaticsArena,
    pub indent: isize,
    /// How many more types to print.
    room: Cell<usize>,
}
impl<'arena> Formatter<'arena> {
    pub fn new(scoped: &'arena ScopedArena, statics: &'arena StaticsArena) -> Self {
        Formatter { scoped, statics, indent: 2, room: Cell::new(usize::MAX) }
    }

    /// Print only so many types, and `…` for the others. A type can have the same part in many
    /// places, so it may be far longer in print than in memory.
    pub fn with_room(self, types: usize) -> Self {
        self.room.set(types);
        self
    }

    fn def_name(&self, id: &DefId) -> &zydeco_syntax::VarName {
        self.statics.def_name(self.scoped, id)
    }
}

/// A type node that stands without parentheses in an application argument.
fn is_type_atom(f: &Formatter<'_>, ty: &TypeId) -> bool {
    if f.room.get() == 0 {
        return true;
    }
    match f.statics.types_pre.get(ty) {
        | Some(Fillable::Done(
            Type::Var(_)
            | Type::Abst(_)
            | Type::Proj(_)
            | Type::Named(_)
            | Type::Thk(_)
            | Type::Ret(_)
            | Type::Unit(_)
            | Type::Opaque(_)
            | Type::Primitive(_)
            | Type::OS(_),
        ))
        | Some(Fillable::Fill(_))
        | None => true,
        | Some(Fillable::Done(_)) => false,
    }
}

/// A type node that also binds tighter than arrows and products, so it stands
/// without parentheses in a domain or component position.
fn is_type_tight(f: &Formatter<'_>, ty: &TypeId) -> bool {
    match f.statics.types_pre.get(ty) {
        | Some(Fillable::Done(Type::App(_))) => true,
        | _ => is_type_atom(f, ty),
    }
}

/// Render a type in an operand position, parenthesized when its node cannot
/// stand there unparenthesized.
fn atom_type<'a>(f: &'a Formatter<'a>, ty: &TypeId) -> RcDoc<'a> {
    if is_type_atom(f, ty) { ty.pretty(f) } else { paren_type(f, ty) }
}

fn tight_type<'a>(f: &'a Formatter<'a>, ty: &TypeId) -> RcDoc<'a> {
    if is_type_tight(f, ty) { ty.pretty(f) } else { paren_type(f, ty) }
}

/// Render a parenthesized type as a delimited region: the opener hugs the
/// current line, the contents nest one level inside, and the closer returns
/// to the region's own indentation when the region spans lines.
fn paren_type<'a>(f: &'a Formatter<'a>, ty: &TypeId) -> RcDoc<'a> {
    RcDoc::concat([
        RcDoc::text("("),
        RcDoc::concat([RcDoc::line_(), ty.pretty(f)]).nest(f.indent).group(),
        RcDoc::line_(),
        RcDoc::text(")"),
    ])
    .group()
}

/// Render one flattened chain of an infix type operator.
///
/// Following the textual infix-chain family, operators take a space on each
/// side when the chain fits, and lead the continuation lines without recursive
/// indentation when it does not: an operand's internal breaks align under the
/// operand, one operator width past the boundary.
fn infix_chain<'a>(f: &'a Formatter<'a>, operands: Vec<RcDoc<'a>>, symbol: &'a str) -> RcDoc<'a> {
    let symbol_width = isize::try_from(symbol.len()).unwrap_or(isize::MAX);
    let hanging = f.indent.max(symbol_width.saturating_add(1));
    let mut operands = operands.into_iter();
    let chain = operands.next().expect("an infix chain has a leading operand").nest(hanging);
    operands
        .fold(chain, |chain, operand| {
            chain
                .append(RcDoc::line())
                .append(RcDoc::text(symbol))
                .append(RcDoc::space())
                .append(operand.nest(hanging))
        })
        .group()
}

/// Print an existential binder pattern in its source spelling, dropping the
/// field labels that witness tracking wraps around package components.
fn witness_pattern<'a>(f: &'a Formatter<'a>, pattern: &TPatId) -> RcDoc<'a> {
    match f.statics.tpats.get(pattern) {
        | Some(TypePattern::Named(Named(_, inner))) => witness_pattern(f, inner),
        | _ => pattern.pretty(f),
    }
}

/// Print an existential binder kind in its source spelling, dropping the
/// component label that qualifies the kind of a projected witness.
fn witness_kind<'a>(f: &'a Formatter<'a>, kind: KindId) -> RcDoc<'a> {
    match f.statics.kinds_pre.get(kind) {
        | Some(Fillable::Done(Kind::Label(Label(_, inner)))) => inner.pretty(f),
        | _ => kind.pretty(f),
    }
}

/// A source-facing equation that reveals the representation behind one
/// lexically sealed abstract type.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SealedTypeEquation(AbstId);

impl SealedTypeEquation {
    pub fn new(statics: &StaticsArena, sealed: AbstId) -> Option<Self> {
        let definition = statics.seals.get(sealed)?;
        statics.type_kind_at(*definition)?;
        Some(Self(sealed))
    }
}

/* --------------------------------- Pretty --------------------------------- */

use zydeco_syntax::fmt::RcDoc;

impl<'a> Pretty<'a, Formatter<'a>> for DefId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let name = f.def_name(self);
        name.pretty(f)
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for KindId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let kd = &f.statics.kinds_pre[self];
            match kd {
                | Fillable::Fill(_) => RcDoc::text("_"),
                | Fillable::Done(kind) => match kind {
                    | Kind::VType(VType) => RcDoc::text("VType"),
                    | Kind::CType(CType) => RcDoc::text("CType"),
                    | Kind::Arrow(kd) => {
                        // Kind arrows associate to the right and print as one
                        // chain, mirroring type arrows.
                        let Arrow(func, arg) = kd;
                        let mut operands = vec![func.pretty(f)];
                        let mut tail = *arg;
                        while let Some(Fillable::Done(Kind::Arrow(Arrow(domain, codomain)))) =
                            f.statics.kinds_pre.get(tail)
                        {
                            operands.push(domain.pretty(f));
                            tail = *codomain;
                        }
                        operands.push(tail.pretty(f));
                        infix_chain(f, operands, "->")
                    }
                    | Kind::Label(kd) => kd.pretty(f),
                },
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for KPatId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match &f.statics.kpats[self] {
            | KindPattern::Hole(pattern) => pattern.pretty(f),
            | KindPattern::Var(definition) => definition.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for TPatId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let tpat = &f.statics.tpats[self];
            match tpat {
                | TypePattern::Hole(tpat) => tpat.pretty(f),
                | TypePattern::Var(def) => def.pretty(f),
                | TypePattern::Named(tpat) => tpat.pretty(f),
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for TypeId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Some(room) = f.room.get().checked_sub(1) else { return RcDoc::text("…") };
        f.room.set(room);
        zydeco_foundation::stack::maybe_grow(|| {
            let ty = &f.statics.types_pre[self];
            match ty {
                | Fillable::Fill(_) => RcDoc::text("_"),
                | Fillable::Done(ty) => match ty {
                    | Type::Var(def) => def.pretty(f),
                    | Type::Abst(abst) => abst.pretty(f),
                    | Type::Abs(ty) => ty.pretty(f),
                    | Type::App(App(func, arg)) => RcDoc::concat([
                        tight_type(f, func),
                        RcDoc::concat([RcDoc::line(), atom_type(f, arg)]).group().nest(f.indent),
                    ]),
                    | Type::Named(ty) => ty.pretty(f),
                    | Type::Label(ty) => ty.pretty(f),
                    | Type::Proj(ty) => ty.pretty(f),
                    | Type::Thk(ThkTy) => RcDoc::text("Thk"),
                    | Type::Ret(RetTy) => RcDoc::text("Ret"),
                    | Type::Unit(UnitTy) => RcDoc::text("Unit"),
                    | Type::Opaque(OpaqueTy) => RcDoc::text("Opaque"),
                    | Type::Primitive(PrimitiveTy(primitive)) => RcDoc::text(primitive.type_name()),
                    | Type::OS(OSTy) => RcDoc::text("OS"),
                    | Type::ValPi(ty) => ty.pretty(f),
                    | Type::Arrow(Arrow(func, arg)) => {
                        // Arrows associate to the right; printing the whole spine as
                        // one chain lets the renderer decide every `->` boundary as a
                        // single grammatical group.
                        let mut operands = vec![tight_type(f, func)];
                        let mut tail = *arg;
                        while let Some(Fillable::Done(Type::Arrow(Arrow(domain, codomain)))) =
                            f.statics.types_pre.get(tail)
                        {
                            operands.push(tight_type(f, domain));
                            tail = *codomain;
                        }
                        operands.push(tail.pretty(f));
                        infix_chain(f, operands, "->")
                    }
                    | Type::Forall(ty) => ty.pretty(f),
                    | Type::PackPi(ty) => ty.pretty(f),
                    | Type::Prod(Prod(components)) => infix_chain(
                        f,
                        components.iter().map(|component| tight_type(f, component)).collect(),
                        "*",
                    ),
                    | Type::Exists(ty) => ty.pretty(f),
                    | Type::ManifestKind(ty) => ty.pretty(f),
                    | Type::Data(ty) => ty.pretty(f),
                    | Type::CoData(ty) => ty.pretty(f),
                },
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for StaticPatId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | StaticPatId::Kind(pattern) => pattern.pretty(f),
            | StaticPatId::Type(pattern) => pattern.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for StaticTermId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | StaticTermId::Kind(kind) => kind.pretty(f),
            | StaticTermId::Type(ty) => ty.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for VPatId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let vpat = &f.statics.vpats[self];
            use ValuePattern as VPat;
            match vpat {
                | VPat::Hole(vpat) => vpat.pretty(f),
                | VPat::Var(vpat) => vpat.pretty(f),
                | VPat::Named(vpat) => vpat.pretty(f),
                | VPat::Ctor(vpat) => vpat.pretty(f),
                | VPat::Lit(literal) => literal.pretty(f),
                | VPat::Alias(vpat) => vpat.pretty(f),
                | VPat::Triv(vpat) => vpat.pretty(f),
                | VPat::VCons(vpat) => vpat.pretty(f),
                | VPat::SCons(vpat) => vpat.pretty(f),
                | VPat::View(view) => RcDoc::concat([
                    view.function.pretty(f),
                    RcDoc::text(" ~> "),
                    view.pattern.pretty(f),
                ]),
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ValueId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let value = &f.statics.values[self];
            match value {
                | Value::Hole(value) => value.pretty(f),
                | Value::Var(value) => value.pretty(f),
                | Value::Named(value) => value.pretty(f),
                | Value::Let(value) => value.pretty(f),
                | Value::Match(value) => value.pretty(f),
                | Value::IntOp(IntValueOp { operation, operands: [left, right] }) => {
                    RcDoc::concat([
                        RcDoc::text(operation.intrinsic_name()),
                        RcDoc::space(),
                        left.pretty(f),
                        RcDoc::space(),
                        right.pretty(f),
                    ])
                }
                | Value::IntrinsicOp(operation) => {
                    RcDoc::text(format!("@(intrinsic({}))", operation.source_name()))
                }
                | Value::ValAbs(Abs(binder, body)) => RcDoc::concat([
                    RcDoc::text("val"),
                    RcDoc::space(),
                    binder.pretty(f),
                    RcDoc::space(),
                    RcDoc::text("=>"),
                    RcDoc::concat([RcDoc::line(), body.pretty(f)]).nest(f.indent),
                ]),
                | Value::ValApp(App(function, argument)) => RcDoc::concat([
                    RcDoc::text("("),
                    function.pretty(f),
                    RcDoc::concat([RcDoc::line(), argument.pretty(f)]).group().nest(f.indent),
                    RcDoc::text(")"),
                ]),
                | Value::Thunk(value) => value.pretty(f),
                | Value::Ctor(value) => value.pretty(f),
                | Value::Triv(value) => value.pretty(f),
                | Value::VCons(value) => value.pretty(f),
                | Value::SCons(value) => value.pretty(f),
                | Value::Seal(value) => RcDoc::concat([RcDoc::text("seal "), value.pretty(f)]),
                | Value::Proj(value) => value.pretty(f),
                | Value::Lit(value) => value.pretty(f),
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for CompuId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let compu = &f.statics.compus[self];
            use Computation as Compu;
            match compu {
                | Compu::Hole(compu) => compu.pretty(f),
                | Compu::VAbs(compu) => compu.pretty(f),
                | Compu::VApp(compu) => compu.pretty(f),
                | Compu::TAbs(compu) => compu.pretty(f),
                | Compu::TApp(compu) => compu.pretty(f),
                | Compu::Fix(compu) => compu.pretty(f),
                | Compu::Force(compu) => compu.pretty(f),
                | Compu::Ret(compu) => compu.pretty(f),
                | Compu::Do(compu) => compu.pretty(f),
                | Compu::Let(compu) => compu.pretty(f),
                | Compu::Match(compu) => compu.pretty(f),
                | Compu::CoMatch(compu) => compu.pretty(f),
                | Compu::Dtor(compu) => compu.pretty(f),
            }
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for AnnId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | AnnId::Set => RcDoc::text("Set"),
            | AnnId::Kind(kd) => kd.pretty(f),
            | AnnId::Type(ty) => ty.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for TermId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | TermId::Kind(kd) => kd.pretty(f),
            | TermId::Type(ty) => ty.pretty(f),
            | TermId::Value(v) => v.pretty(f),
            | TermId::Compu(c) => c.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for AbstId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let () = &f.statics.absts[self];
        match f.statics.abst_hints.get(self) {
            | Some(hint) => f.def_name(hint).pretty(f),
            | None => {
                RcDoc::text(format!("#{}", zydeco_foundation::dense::DenseId::raw_u32(*self)))
            }
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for SealedTypeEquation {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let sealed = self.0;
        let definition = f.statics.seals[&sealed];
        let kind = f.statics.type_kind(definition);
        RcDoc::concat([
            sealed.pretty(f),
            RcDoc::text(" :"),
            RcDoc::space(),
            kind.pretty(f),
            RcDoc::concat([
                RcDoc::hardline(),
                RcDoc::text("="),
                RcDoc::space(),
                definition.pretty(f).nest(f.indent),
            ])
            .nest(f.indent),
        ])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for DataId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let data = &f.statics.datas[self];
            RcDoc::concat([
                RcDoc::text("data"),
                RcDoc::concat(data.iter().map(|(ctor, ty)| {
                    RcDoc::concat([
                        RcDoc::hardline(),
                        RcDoc::text("|"),
                        RcDoc::space(),
                        ctor.pretty(f),
                        RcDoc::space(),
                        RcDoc::text(":"),
                        RcDoc::concat([RcDoc::line(), ty.pretty(f)]).group().nest(f.indent),
                    ])
                })),
                RcDoc::hardline(),
                RcDoc::text("end"),
            ])
            .group()
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for CoDataId {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        zydeco_foundation::stack::maybe_grow(|| {
            let codata = &f.statics.codatas[self];
            RcDoc::concat([
                RcDoc::text("codata"),
                RcDoc::concat(codata.iter().map(|(dtor, ty)| {
                    RcDoc::concat([
                        RcDoc::hardline(),
                        RcDoc::text("|"),
                        RcDoc::space(),
                        dtor.pretty(f),
                        RcDoc::space(),
                        RcDoc::text(":"),
                        RcDoc::concat([RcDoc::line(), ty.pretty(f)]).group().nest(f.indent),
                    ])
                })),
                RcDoc::hardline(),
                RcDoc::text("end"),
            ])
            .group()
        })
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for VarName {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text(self.as_str())
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for FieldName {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text(self.plain_str())
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for CtorName {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text(self.as_str())
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for DtorName {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text(self.as_str())
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Hole {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text("_")
    }
}

impl<'a, S, T> Pretty<'a, Formatter<'a>> for Abs<S, T>
where
    S: Pretty<'a, Formatter<'a>>,
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Abs(binder, body) = self;
        RcDoc::concat([
            RcDoc::text("fn"),
            RcDoc::space(),
            binder.pretty(f),
            RcDoc::space(),
            RcDoc::text("=>"),
            RcDoc::concat([RcDoc::line(), body.pretty(f)]).nest(f.indent),
        ])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for TypeAbstraction {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        Abs(self.binder.pattern, self.body).pretty(f)
    }
}

impl<'a, S, T> Pretty<'a, Formatter<'a>> for App<S, T>
where
    S: Pretty<'a, Formatter<'a>>,
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let App(func, arg) = self;
        RcDoc::concat([
            RcDoc::text("("),
            func.pretty(f),
            RcDoc::concat([RcDoc::line(), arg.pretty(f)]).group().nest(f.indent),
            RcDoc::text(")"),
        ])
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Named<FieldName, T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Named(name, inner) = self;
        RcDoc::concat([
            RcDoc::text("("),
            RcDoc::text("#"),
            name.pretty(f),
            RcDoc::space(),
            RcDoc::text("="),
            RcDoc::space(),
            inner.pretty(f),
            RcDoc::text(")"),
        ])
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Label<FieldName, T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Label(name, inner) = self;
        RcDoc::text("#").append(name.pretty(f)).append(RcDoc::text(" :: ")).append(inner.pretty(f))
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Proj<TypeId, FieldName> {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Proj(head, name) = self;
        head.pretty(f).append(RcDoc::text("/")).append(name.pretty(f))
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Triv {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::text("()")
    }
}

impl<'a, S, T> Pretty<'a, Formatter<'a>> for ConsN<S, T>
where
    S: Pretty<'a, Formatter<'a>>,
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let ConsN(items, tail) = self;
        let items = items.iter().map(|item| item.pretty(f)).chain(std::iter::once(tail.pretty(f)));
        RcDoc::concat([
            RcDoc::text("("),
            RcDoc::intersperse(items, RcDoc::text(", ")),
            RcDoc::text(")"),
        ])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Alias<VPatId> {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Alias(patterns) = self;
        RcDoc::concat([
            RcDoc::text("("),
            RcDoc::intersperse(patterns.iter().map(|pattern| pattern.pretty(f)), RcDoc::text("; ")),
            RcDoc::text(")"),
        ])
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Vec<T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::concat([
            RcDoc::text("("),
            RcDoc::intersperse(self.iter().map(|item| item.pretty(f)), RcDoc::text(", ")),
            RcDoc::text(")"),
        ])
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Sealed<T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Sealed(t) = self;
        t.pretty(f)
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Thunk<T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Thunk(t) = self;
        RcDoc::concat([
            RcDoc::text("{"),
            RcDoc::space(),
            t.pretty(f),
            RcDoc::space(),
            RcDoc::text("}"),
        ])
        .group()
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Force<T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Force(t) = self;
        RcDoc::concat([RcDoc::text("!"), RcDoc::space(), t.pretty(f)])
    }
}

impl<'a, T> Pretty<'a, Formatter<'a>> for Return<T>
where
    T: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Return(t) = self;
        RcDoc::concat([RcDoc::text("ret"), RcDoc::space(), t.pretty(f)])
    }
}

impl<'a, Br, Be, Tail> Pretty<'a, Formatter<'a>> for Bind<Br, Be, Tail>
where
    Br: Pretty<'a, Formatter<'a>>,
    Be: Pretty<'a, Formatter<'a>>,
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Bind { binder, bindee, tail } = self;
        RcDoc::concat([
            RcDoc::text("do"),
            RcDoc::space(),
            binder.pretty(f),
            RcDoc::space(),
            RcDoc::text("<-"),
            RcDoc::concat([RcDoc::line(), bindee.pretty(f), RcDoc::line(), RcDoc::text(";")])
                .group()
                .nest(f.indent),
            RcDoc::concat([RcDoc::line(), tail.pretty(f)]).group(),
        ])
    }
}

impl<'a, Br, Be, Tail> Pretty<'a, Formatter<'a>> for Let<Br, Be, Tail>
where
    Br: Pretty<'a, Formatter<'a>>,
    Be: Pretty<'a, Formatter<'a>>,
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Let { binder, bindee, tail } = self;
        RcDoc::concat([
            RcDoc::text("let"),
            RcDoc::space(),
            binder.pretty(f),
            RcDoc::space(),
            RcDoc::text("="),
            RcDoc::concat([
                RcDoc::concat([RcDoc::line(), bindee.pretty(f)]).nest(f.indent),
                RcDoc::line(),
                RcDoc::text("in"),
            ])
            .group(),
            RcDoc::concat([RcDoc::line(), tail.pretty(f)]).group(),
        ])
    }
}

impl<'a, P, Tm> Pretty<'a, Formatter<'a>> for Fix<P, Tm>
where
    P: Pretty<'a, Formatter<'a>>,
    Tm: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Fix(p, tm) = self;
        RcDoc::concat([
            RcDoc::text("fix"),
            RcDoc::space(),
            p.pretty(f),
            RcDoc::space(),
            RcDoc::text("=>"),
            RcDoc::concat([RcDoc::line(), tm.pretty(f)]).nest(f.indent).group(),
        ])
    }
}

impl<'a, Tail> Pretty<'a, Formatter<'a>> for Ctor<CtorName, Tail>
where
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Ctor(name, tail) = self;
        RcDoc::concat([name.pretty(f), RcDoc::text("("), tail.pretty(f), RcDoc::text(")")])
    }
}

impl<'a, Tail> Pretty<'a, Formatter<'a>> for Dtor<Tail, DtorName>
where
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Dtor(tail, name) = self;
        RcDoc::concat([tail.pretty(f), RcDoc::space(), name.pretty(f)])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ResolvedField {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        self.name.pretty(f)
    }
}

impl<'a, Head> Pretty<'a, Formatter<'a>> for Proj<Head, ResolvedField>
where
    Head: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Proj(head, field) = self;
        RcDoc::concat([head.pretty(f), RcDoc::text("/"), field.pretty(f)])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Literal {
    fn pretty(&self, _f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | Literal::Integer(i) => RcDoc::text(format!("{i:?}")),
            | Literal::Float(value) => RcDoc::text(format!("{value:?}")),
            // Fixme: escape string
            | Literal::String(str) => RcDoc::text(format!("{str:?}")),
            | Literal::Char(c) => RcDoc::text(format!("{c:?}")),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for TypeBinder {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let kind = f.statics.annotations_tpat[&self.pattern];
        RcDoc::concat([
            RcDoc::text("("),
            self.pattern.pretty(f),
            RcDoc::text(" :"),
            RcDoc::space(),
            kind.pretty(f),
            RcDoc::text(")"),
        ])
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ValPi {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let binder = match &self.binder {
            | ValPiBinder::Type(binder) => binder.pretty(f),
            | ValPiBinder::Value(parameter) => {
                let witnesses = parameter.witnesses.as_ref().map(|witnesses| {
                    RcDoc::concat([
                        RcDoc::text("["),
                        RcDoc::intersperse(
                            witnesses.iter().map(|witness| witness.pretty(f)),
                            RcDoc::text(", "),
                        ),
                        RcDoc::text("]"),
                    ])
                });
                RcDoc::concat([
                    RcDoc::text("("),
                    witnesses.unwrap_or_else(|| RcDoc::text("_")),
                    RcDoc::text(" :"),
                    RcDoc::space(),
                    parameter.domain.pretty(f),
                    RcDoc::text(")"),
                ])
            }
        };
        RcDoc::concat([
            RcDoc::text("val pi"),
            RcDoc::space(),
            binder,
            RcDoc::space(),
            RcDoc::text("."),
            RcDoc::concat([RcDoc::line(), self.codomain.pretty(f)]).group().nest(f.indent),
        ])
        .group()
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ValBinder {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | ValBinder::Type(pattern) => {
                let kind = f.statics.annotations_tpat[pattern];
                RcDoc::concat([
                    RcDoc::text("("),
                    pattern.pretty(f),
                    RcDoc::text(" :"),
                    RcDoc::space(),
                    kind.pretty(f),
                    RcDoc::text(")"),
                ])
            }
            | ValBinder::Value(pattern) => pattern.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ValArgument {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        match self {
            | ValArgument::Type(argument) => {
                RcDoc::concat([RcDoc::text("["), argument.pretty(f), RcDoc::text("]")])
            }
            | ValArgument::Value(argument) => argument.pretty(f),
        }
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Forall {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Forall(abst, ty) = self;
        RcDoc::concat([
            RcDoc::text("forall"),
            RcDoc::space(),
            abst.pretty(f),
            RcDoc::space(),
            RcDoc::text("."),
            RcDoc::concat([RcDoc::line(), ty.pretty(f)]).group().nest(f.indent),
        ])
        .group()
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for PackPi {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let witnesses = self.witnesses.iter().map(|witness| witness.pretty(f));
        RcDoc::concat([
            RcDoc::text("pack-pi"),
            RcDoc::space(),
            RcDoc::text("(["),
            RcDoc::intersperse(witnesses, RcDoc::concat([RcDoc::text(","), RcDoc::line()]))
                .nest(f.indent),
            RcDoc::text("] :"),
            RcDoc::space(),
            self.domain.pretty(f),
            RcDoc::text(")"),
            RcDoc::space(),
            RcDoc::text("."),
            RcDoc::concat([RcDoc::line(), self.codomain.pretty(f)]).group().nest(f.indent),
        ])
        .group()
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for Exists {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let binder = match self.mode {
            | ExistsMode::Abstract => RcDoc::concat([
                RcDoc::text("("),
                witness_pattern(f, &self.binder.pattern),
                RcDoc::text(" :"),
                RcDoc::space(),
                witness_kind(f, f.statics.annotations_tpat[&self.binder.pattern]),
                RcDoc::text(")"),
            ]),
            | ExistsMode::Manifest(definition) => {
                let kind = f.statics.annotations_tpat[&self.binder.pattern];
                RcDoc::concat([
                    RcDoc::text("("),
                    RcDoc::text("="),
                    RcDoc::space(),
                    witness_pattern(f, &self.binder.pattern),
                    RcDoc::text(" as"),
                    RcDoc::space(),
                    definition.pretty(f),
                    RcDoc::text(" :"),
                    RcDoc::space(),
                    witness_kind(f, kind),
                    RcDoc::text(")"),
                ])
            }
        };
        RcDoc::concat([
            RcDoc::text("exists"),
            RcDoc::space(),
            binder,
            RcDoc::space(),
            RcDoc::text("."),
            RcDoc::concat([RcDoc::line(), self.body.pretty(f)]).group().nest(f.indent),
        ])
        .group()
    }
}

impl<'a> Pretty<'a, Formatter<'a>> for ManifestKind {
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        RcDoc::concat([
            RcDoc::text("exists"),
            RcDoc::space(),
            RcDoc::text("("),
            self.binder.pretty(f),
            RcDoc::text(" as"),
            RcDoc::space(),
            self.definition.pretty(f),
            RcDoc::text(")"),
            RcDoc::space(),
            RcDoc::text("."),
            RcDoc::concat([RcDoc::line(), self.body.pretty(f)]).group().nest(f.indent),
        ])
        .group()
    }
}

impl<'a, Sc, Br, Tail> Pretty<'a, Formatter<'a>> for Match<Sc, Br, Tail>
where
    Sc: Pretty<'a, Formatter<'a>>,
    Br: Pretty<'a, Formatter<'a>>,
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let Match { scrut, arms } = self;
        let _ = arms;
        RcDoc::concat([
            RcDoc::text("match"),
            RcDoc::space(),
            scrut.pretty(f),
            RcDoc::concat(arms.iter().map(|Matcher { binder, tail }| {
                RcDoc::concat([
                    RcDoc::line(),
                    RcDoc::text("|"),
                    RcDoc::space(),
                    binder.pretty(f),
                    RcDoc::space(),
                    RcDoc::text("=>"),
                    RcDoc::concat([RcDoc::line(), tail.pretty(f)]).nest(f.indent),
                ])
            })),
            RcDoc::line(),
            RcDoc::text("end"),
        ])
    }
}

impl<'a, Tail> Pretty<'a, Formatter<'a>> for CoMatch<DtorName, Tail>
where
    Tail: Pretty<'a, Formatter<'a>>,
{
    fn pretty(&self, f: &'a Formatter) -> RcDoc<'a> {
        let CoMatch { arms } = self;
        let _ = f;
        let _ = arms;
        RcDoc::concat([
            RcDoc::text("comatch"),
            RcDoc::concat(arms.iter().map(|CoMatcher { dtor, tail }| {
                RcDoc::concat([
                    RcDoc::line(),
                    RcDoc::text("|"),
                    RcDoc::space(),
                    dtor.pretty(f),
                    RcDoc::space(),
                    RcDoc::text("=>"),
                    RcDoc::concat([RcDoc::line(), tail.pretty(f)]).nest(f.indent),
                ])
            })),
            RcDoc::line(),
            RcDoc::text("end"),
        ])
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Alloc, DefGenAllocator, StaticsAlloc};
    use zydeco_foundation::prelude::IdAllocator;
    use zydeco_surface::scoped::arena::{ScopedArena, ScopedScope};
    use zydeco_syntax::{IntegerType, PrimitiveType, VarName};

    /// A minimal arena that allocates the types the printer renders.
    struct FormatterFixture {
        allocator: DefGenAllocator,
        statics: StaticsArena,
        defs: IdAllocator<ScopedScope>,
        scoped: ScopedArena,
    }

    impl Default for FormatterFixture {
        fn default() -> Self {
            Self {
                allocator: DefGenAllocator::new(
                    &Default::default(),
                    IdAllocator::<ScopedScope>::new().alloc(),
                ),
                statics: StaticsArena::default(),
                defs: IdAllocator::new(),
                scoped: ScopedArena::default(),
            }
        }
    }

    impl AsMut<DefGenAllocator> for FormatterFixture {
        fn as_mut(&mut self) -> &mut DefGenAllocator {
            &mut self.allocator
        }
    }

    impl AsMut<StaticsArena> for FormatterFixture {
        fn as_mut(&mut self) -> &mut StaticsArena {
            &mut self.statics
        }
    }

    impl FormatterFixture {
        fn vtype(&mut self) -> KindId {
            self.alloc_kind_pre(Fillable::Done(Kind::VType(VType)))
        }

        fn primitive(&mut self, primitive: PrimitiveType) -> TypeId {
            let kind = self.vtype();
            self.alloc_type_pre(Fillable::Done(Type::Primitive(PrimitiveTy(primitive))), kind)
        }

        fn arrow(&mut self, domain: TypeId, codomain: TypeId) -> TypeId {
            let kind = self.vtype();
            self.alloc_type_pre(Fillable::Done(Type::Arrow(Arrow(domain, codomain))), kind)
        }

        fn product(&mut self, components: Vec<TypeId>) -> TypeId {
            let kind = self.vtype();
            self.alloc_type_pre(Fillable::Done(Type::Prod(Prod(components))), kind)
        }

        fn cctype(&mut self) -> KindId {
            self.alloc_kind_pre(Fillable::Done(Kind::CType(CType)))
        }

        fn kind_arrow(&mut self, domain: KindId, codomain: KindId) -> KindId {
            self.alloc_kind_pre(Fillable::Done(Kind::Arrow(Arrow(domain, codomain))))
        }

        fn named_witness(&mut self, name: &str) -> AbstId {
            let definition = self.defs.alloc();
            self.scoped.insert_def(definition, VarName::new(name));
            let kind = self.vtype();
            let abst = Alloc::alloc(self, None::<DefId>, kind, &());
            self.statics.abst_hints.insert_new(abst, definition);
            abst
        }

        fn pack_pi(&mut self, witnesses: &[AbstId], domain: TypeId, codomain: TypeId) -> TypeId {
            let kind = self.vtype();
            let mut witnesses = witnesses.iter().copied();
            let telescope = PackTelescope::new(
                witnesses.next().expect("a pack-pi opens at least one witness"),
                witnesses,
            );
            self.alloc_type_pre(
                Fillable::Done(Type::PackPi(Box::new(PackPi {
                    domain,
                    witnesses: telescope,
                    codomain,
                }))),
                kind,
            )
        }

        fn render(&self, ty: TypeId, width: usize) -> String {
            let formatter = Formatter::new(&self.scoped, &self.statics);
            let mut output = String::new();
            ty.pretty(&formatter)
                .render_fmt(width, &mut output)
                .expect("rendering a formatter document cannot fail");
            output
        }

        fn render_kind(&self, kind: KindId, width: usize) -> String {
            let formatter = Formatter::new(&self.scoped, &self.statics);
            let mut output = String::new();
            kind.pretty(&formatter)
                .render_fmt(width, &mut output)
                .expect("rendering a formatter document cannot fail");
            output
        }
    }

    #[test]
    fn kind_chains_break_like_type_chains() {
        let mut fixture = FormatterFixture::default();
        let vtype = fixture.vtype();
        let ctype = fixture.cctype();
        let codomain = fixture.kind_arrow(ctype, vtype);
        let chain = fixture.kind_arrow(vtype, codomain);

        assert_eq!(fixture.render_kind(chain, 100), "VType -> CType -> VType");
        assert_eq!(fixture.render_kind(chain, 10), "VType\n-> CType\n-> VType");
    }

    #[test]
    fn pack_pi_witness_lists_break_at_commas() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let character = fixture.primitive(PrimitiveType::Char);
        let left = fixture.named_witness("SystemOS");
        let right = fixture.named_witness("SystemReader");
        let pack_pi = fixture.pack_pi(&[left, right], int, character);

        assert_eq!(fixture.render(pack_pi, 100), "pack-pi ([SystemOS, SystemReader] : Int) . Char");
        assert_eq!(
            fixture.render(pack_pi, 36),
            "pack-pi ([SystemOS,\n  SystemReader] : Int) . Char"
        );
    }

    #[test]
    fn infix_chains_stay_compact_when_they_fit() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let codomain = fixture.arrow(string, int);
        let chain = fixture.arrow(int, codomain);

        assert_eq!(fixture.render(chain, 100), "Int -> String -> Int");

        let product = fixture.product(vec![int, string]);
        assert_eq!(fixture.render(product, 100), "Int * String");
    }

    #[test]
    fn a_type_prints_no_more_parts_than_there_is_room_for() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        // Every pair holds the one before it twice, so no memory could hold this one in print.
        let pair = (0..64).fold(int, |part, _| fixture.product(vec![part, part]));
        let formatter = Formatter::new(&fixture.scoped, &fixture.statics).with_room(3);
        assert_eq!(pair.ugly(&formatter), "((… * …) * …) * …");
    }

    #[test]
    fn overflowing_arrow_chains_lead_continuations_with_operators() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let codomain = fixture.arrow(string, int);
        let chain = fixture.arrow(int, codomain);

        assert_eq!(fixture.render(chain, 15), "Int\n-> String\n-> Int");
    }

    #[test]
    fn overflowing_product_chains_lead_continuations_with_operators() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let product = fixture.product(vec![int, string, int]);

        assert_eq!(fixture.render(product, 15), "Int\n* String\n* Int");
    }

    #[test]
    fn overflowing_regions_nest_contents_and_return_their_closer() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let codomain = fixture.arrow(string, int);
        let chain = fixture.arrow(int, codomain);
        let product = fixture.product(vec![chain, int]);

        assert_eq!(
            fixture.render(product, 15),
            "(\n    Int\n    -> String\n    -> Int\n  )\n* Int"
        );
    }

    #[test]
    fn fitting_regions_stay_intact_when_their_chain_breaks() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let product = fixture.product(vec![int, string]);
        let arrow = fixture.arrow(product, int);

        assert_eq!(fixture.render(arrow, 16), "(Int * String)\n-> Int");
    }

    #[test]
    fn nested_chains_parenthesize_compactly() {
        let mut fixture = FormatterFixture::default();
        let int = fixture.primitive(PrimitiveType::Integer(IntegerType::Int));
        let string = fixture.primitive(PrimitiveType::String);
        let product = fixture.product(vec![int, string]);
        let arrow = fixture.arrow(int, string);

        let product_domain = fixture.arrow(product, int);
        assert_eq!(fixture.render(product_domain, 100), "(Int * String) -> Int");

        let arrow_component = fixture.product(vec![arrow, int]);
        assert_eq!(fixture.render(arrow_component, 100), "(Int -> String) * Int");
    }
}
