//! Printed programs as text, and where each node is in it.
//!
//! Printers mark what each node prints, so one walk over the document of a program finds its nodes,
//! whatever its language. Code of other files is left out before the text is laid out: a library can
//! print hundreds of megabytes around a few lines of the author.

use crate::event::Range;
use pretty::{Doc, Render, RenderAnnotated};
use rustc_hash::{FxHashMap, FxHashSet};
use std::convert::Infallible;
use zydeco_foundation::stack::maybe_grow;
use zydeco_syntax::fmt::{Mark, MarkKind, RcDoc};

const WIDTH: usize = 100;

/// Parts of other files up to this many nodes are quicker to read than to look up.
const SMALL: usize = 8;

/// One node of a printed program.
#[derive(Debug)]
pub struct Item {
    pub mark: Mark,
    /// The variables that the node itself binds or mentions, in the order of its text.
    pub names: Vec<usize>,
    /// The items directly inside this one.
    children: Vec<usize>,
    /// The first item after those inside this one.
    end: usize,
}

/// The nodes of a printed program in the order of their text, outer nodes first.
#[derive(Default)]
pub struct Outline {
    pub items: Vec<Item>,
    open: Vec<usize>,
}

impl Outline {
    pub fn of(document: &RcDoc<'_>) -> Self {
        let mut outline = Self::default();
        outline.read(document);
        outline
    }

    fn read(&mut self, document: &RcDoc<'_>) {
        maybe_grow(|| match &**document {
            | Doc::Append(first, second) => {
                self.read(first);
                self.read(second);
            }
            | Doc::Group(inner) | Doc::Nest(_, inner) => self.read(inner),
            | Doc::Annotated(Mark { kind: MarkKind::Definition, index }, _) => {
                if let Some(user) = self.open.last() {
                    self.items[*user].names.push(*index);
                }
            }
            | Doc::Annotated(mark, inner) => {
                let index = self.items.len();
                if let Some(outer) = self.open.last() {
                    self.items[*outer].children.push(index);
                }
                self.items.push(Item {
                    mark: *mark,
                    names: Vec::new(),
                    children: Vec::new(),
                    end: index,
                });
                self.open.push(index);
                self.read(inner);
                self.open.pop();
                self.items[index].end = self.items.len();
            }
            // Printers mark only what they join, group, or indent.
            | _ => {}
        });
    }

    /// Lay out the program without the code that its author did not write.
    pub fn page(
        &self, document: &RcDoc<'_>, own: impl Fn(&Item) -> bool, binds: impl Fn(&Item) -> bool,
        place: impl Fn(&Item) -> Option<String>,
    ) -> Page {
        let mut wanted = vec![false; self.items.len()];
        let mut binding = wanted.clone();
        for (index, item) in self.items.iter().enumerate().rev() {
            let has = |found: &[bool]| item.children.iter().any(|child| found[*child]);
            wanted[index] = own(item) || has(&wanted);
            binding[index] = item.mark.kind == MarkKind::Pattern && (binds(item) || has(&binding));
        }
        let mut excerpt = Excerpt {
            outline: self,
            wanted,
            binding,
            used: FxHashSet::default(),
            left_out: vec![false; self.items.len()],
            shown: Vec::new(),
            place,
        };
        excerpt.select(0);
        let document = excerpt.of(document, &mut 0);
        let (spots, binders) = (excerpt.spots(), excerpt.binders());
        let mut page = Page { spots, binders, ..Page::default() };
        let Ok(()) = document.render_raw(WIDTH, &mut page);
        page
    }

    /// What follows a binding, and what it binds: `let x = v in …` or `letproc f • -> … in …`.
    fn binding<'a>(&self, item: &'a Item) -> Option<(usize, &'a [usize])> {
        let (last, head) = item.children.split_last()?;
        let kinds = |items: &[usize]| {
            items.iter().map(|item| self.items[*item].mark.kind).collect::<Vec<_>>()
        };
        let binds = match kinds(head)[..] {
            | [MarkKind::Pattern, MarkKind::Value] => true,
            | [MarkKind::Computation] => {
                !item.names.is_empty() && kinds(&[*last])[..] == [MarkKind::Computation]
            }
            | _ => false,
        };
        binds.then_some((*last, head))
    }
}

/// The parts of a document that are worth reading.
struct Excerpt<'a, F> {
    outline: &'a Outline,
    /// The author's items, and those around them.
    wanted: Vec<bool>,
    /// Patterns that bind a variable of the author, although the compiler can have made them.
    binding: Vec<bool>,
    /// The variables that the page mentions.
    used: FxHashSet<usize>,
    /// Bindings of which only the rest is shown.
    left_out: Vec<bool>,
    /// The items on the page, in the order of its text.
    shown: Vec<usize>,
    place: F,
}

impl<F: Fn(&Item) -> Option<String>> Excerpt<'_, F> {
    /// Leave out every binding that the author did not write and that nothing on the page needs.
    fn select(&mut self, index: usize) {
        let item = &self.outline.items[index];
        maybe_grow(|| match self.outline.binding(item) {
            | Some((rest, head)) => {
                self.select(rest);
                let binder = &self.outline.items[head[0]..self.outline.items[head[0]].end];
                let mut bound = match binder[0].mark.kind {
                    | MarkKind::Pattern => binder.iter().flat_map(|item| &item.names).collect(),
                    | _ => item.names.iter().collect::<Vec<_>>(),
                }
                .into_iter();
                let used = bound.any(|name| self.used.contains(name));
                if used || head.iter().any(|part| self.wanted[*part]) {
                    head.iter().for_each(|part| self.select(*part));
                } else {
                    self.left_out[index] = true;
                }
            }
            | None if self.is_named(index) => {}
            | None => {
                self.used.extend(&item.names);
                item.children.iter().for_each(|part| self.select(*part));
            }
        });
    }

    /// Whether the page only names an item that is no binding.
    fn is_named(&self, index: usize) -> bool {
        let kept = self.wanted[index] || self.binding[index];
        !kept && self.outline.items[index].end - index > SMALL
    }

    /// Copy a document whose first item is `next`.
    fn of<'a>(&mut self, document: &RcDoc<'a>, next: &mut usize) -> RcDoc<'a> {
        maybe_grow(|| match &**document {
            | Doc::Append(first, second) => {
                let first = self.of(first, next);
                first.append(self.of(second, next))
            }
            | Doc::Group(inner) => self.of(inner, next).group(),
            | Doc::Nest(indent, inner) => self.of(inner, next).nest(*indent),
            | Doc::Annotated(mark, inner) if mark.kind != MarkKind::Definition => {
                let index = *next;
                let item = &self.outline.items[index];
                *next = index + 1;
                if self.left_out[index] {
                    let rest = *item.children.last().expect("a binding has a rest");
                    let shown = self.part(inner, next, rest).expect("a binding prints its rest");
                    *next = item.end;
                    return shown;
                }
                self.shown.push(index);
                if self.outline.binding(item).is_none() && self.is_named(index) {
                    *next = item.end;
                    let place = (self.place)(item).unwrap_or_else(|| "…".to_owned());
                    RcDoc::text(format!("‹{place}›")).annotate(*mark)
                } else {
                    self.of(inner, next).annotate(*mark)
                }
            }
            | _ => document.clone(),
        })
    }

    /// Copy only the part of a document that `target` printed.
    fn part<'a>(
        &mut self, document: &RcDoc<'a>, next: &mut usize, target: usize,
    ) -> Option<RcDoc<'a>> {
        match &**document {
            | Doc::Append(first, second) => {
                self.part(first, next, target).or_else(|| self.part(second, next, target))
            }
            | Doc::Group(inner) | Doc::Nest(_, inner) => self.part(inner, next, target),
            | Doc::Annotated(mark, _) if mark.kind != MarkKind::Definition => {
                if *next == target {
                    return Some(self.of(document, next));
                }
                *next = self.outline.items[*next].end;
                None
            }
            | _ => None,
        }
    }

    /// The nodes on the page that bind the names they print themselves: patterns, and everything
    /// else that has a body of its own, like a procedure. The rest only mentions its names.
    fn binders(&self) -> FxHashSet<Mark> {
        let items = &self.outline.items;
        let has_body = |child: &usize| items[*child].mark.kind == MarkKind::Computation;
        let shown = self.shown.iter().map(|index| &items[*index]);
        let binders = shown.filter(|item| {
            item.mark.kind == MarkKind::Pattern || item.children.iter().any(has_body)
        });
        binders.map(|item| item.mark).collect()
    }

    /// Where to look for each node, once the document is copied.
    fn spots(&self) -> FxHashMap<Mark, Spot> {
        let mut spots = FxHashMap::default();
        let items = &self.outline.items;
        let only_named =
            |index: usize| self.outline.binding(&items[index]).is_none() && self.is_named(index);
        for (part, index) in self.shown.iter().enumerate().filter(|(_, index)| !only_named(**index))
        {
            spots.entry(items[*index].mark).or_insert(Spot::At(part));
        }
        for (part, index) in self.shown.iter().enumerate().filter(|(_, index)| only_named(**index))
        {
            for hidden in &items[*index..items[*index].end] {
                spots.entry(hidden.mark).or_insert(Spot::Behind(part));
            }
        }
        spots
    }
}

/// Where a page shows a node.
#[derive(Clone, Copy, Debug)]
pub enum Spot {
    /// This part is the node. A node that is printed twice counts where it comes first.
    At(usize),
    /// This part only names the node, or the code that the node belongs to.
    Behind(usize),
}

/// One node in the text of a program.
#[derive(Debug)]
pub struct Part {
    pub mark: Mark,
    pub range: Range,
}

/// One variable in the text of a program.
#[derive(Debug)]
pub struct Mention {
    pub range: Range,
    /// The number that the program itself gives the variable.
    pub definition: usize,
    pub binds: bool,
}

/// The text of a program and what each part of it says. Ranges count UTF-16 units.
#[derive(Default)]
pub struct Page {
    pub text: String,
    /// Outer parts first.
    pub parts: Vec<Part>,
    pub names: Vec<Mention>,
    /// The nodes that the text shows or names. It says nothing about the rest.
    pub spots: FxHashMap<Mark, Spot>,
    binders: FxHashSet<Mark>,
    at: usize,
    open: Vec<usize>,
}

impl Render for Page {
    type Error = Infallible;

    fn write_str(&mut self, text: &str) -> Result<usize, Infallible> {
        self.text.push_str(text);
        self.at += text.encode_utf16().count();
        Ok(text.len())
    }

    fn fail_doc(&self) -> Infallible {
        unreachable!("the printers build no failing document")
    }
}

impl<'a> RenderAnnotated<'a, Mark> for Page {
    fn push_annotation(&mut self, mark: &'a Mark) -> Result<(), Infallible> {
        let range = Range(self.at, self.at);
        if mark.kind == MarkKind::Definition {
            let owner = self.open.last().map(|part| self.parts[*part].mark);
            let binds = owner.is_some_and(|owner| self.binders.contains(&owner));
            self.names.push(Mention { range, definition: mark.index, binds });
        } else {
            self.open.push(self.parts.len());
            self.parts.push(Part { mark: *mark, range });
        }
        Ok(())
    }

    fn pop_annotation(&mut self) -> Result<(), Infallible> {
        // A name contains no other mark, so the last name is open as long as it is empty.
        if let Some(Mention { range, .. }) = self.names.last_mut()
            && range.0 == range.1
        {
            range.1 = self.at;
            return Ok(());
        }
        let part = self.open.pop().expect("annotations nest");
        self.parts[part].range.1 = self.at;
        Ok(())
    }
}
