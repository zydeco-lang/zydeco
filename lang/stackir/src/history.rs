//! Following nodes through one step of the pipeline.
//!
//! A step rebuilds its arena, so the identifier of a node does not survive it. The site of the node
//! does: every pass hands it on to what it makes of the node, and none decides anything by it.
//! Numbering the sites before a step therefore tells afterwards where each node came from.

use crate::{
    FragmentProgram, SpsProgram,
    arena::AdminArena,
    high::{
        syntax::Sps,
        traverse::{EntityId as SpsEntityId, Node as SpsNode},
    },
    ir,
    syntax::Phase,
    traverse::{Edge, EntityId, Occurrence, Traversal, Visitor},
};
use zydeco_foundation::dense::DenseId;
use zydeco_syntax::fmt::{Mark, MarkKind};

/// A program whose sites are the numbers of its own nodes instead of core terms.
pub struct Numbered {
    pub program: FragmentProgram,
    /// The nodes below the root by number. A node comes before those inside it.
    pub nodes: Vec<SpsEntityId>,
}

impl FragmentProgram {
    /// Give every node its own number as its site. The core sites are lost.
    pub fn numbered(self) -> Numbered {
        let fragment = self.fragment();
        let (mut arena, root) = self.into_program().into_parts();
        let mut numbering = Numbering::default();
        Traversal { arena: &arena.inner }.run(root.into(), &mut numbering);
        let Numbering { nodes, sites } = numbering;
        let AdminArena { defs, renamed, .. } = arena.admin;
        arena.admin = AdminArena { defs, renamed, remarks: Some(Vec::new()), ..sites };
        let program = FragmentProgram::from_pass(SpsProgram::new(arena, root), fragment);
        Numbered { program, nodes }
    }
}

impl<P: Phase> AdminArena<P> {
    /// The mark of the core node that a node was made for.
    pub fn site(&self, node: EntityId<P>) -> Option<Mark> {
        let site = match node {
            | EntityId::Pattern(id) => {
                return self.pattern_site(id).map(|site| MarkKind::Pattern.at(site));
            }
            | EntityId::Value(id) => self.value_sites.get(id),
            | EntityId::Stack(id) => self.stack_sites.get(id),
            | EntityId::Computation(id) => self.compu_sites.get(id),
        };
        site.map(|site| match site {
            | ir::TermId::Value(id) => MarkKind::Value.at(*id),
            | ir::TermId::Compu(id) => MarkKind::Computation.at(*id),
        })
    }

    /// The number of the node that this one was made from, in what a step made of a [`Numbered`]
    /// program. A node that the step introduced on its own has none.
    pub fn number(&self, node: EntityId<P>) -> Option<usize> {
        self.site(node).map(|site| site.index)
    }
}

/// Collects the nodes in the order in which the traversal enters them.
#[derive(Default)]
struct Numbering {
    nodes: Vec<SpsEntityId>,
    sites: AdminArena<Sps>,
}

impl Visitor<Sps> for Numbering {
    fn enter(&mut self, node: SpsNode<'_>, _: Edge<Sps>, occurrence: Occurrence) {
        debug_assert_eq!(occurrence, Occurrence::First, "lexical programs share no nodes");
        let number = self.nodes.len();
        self.nodes.push(node.id());
        let site = ir::TermId::Compu(ir::CompuId::from_index(number));
        match node.id() {
            | EntityId::Pattern(id) => {
                self.sites.pat_sites.insert_new(id, ir::VPatId::from_index(number));
            }
            | EntityId::Value(id) => self.sites.value_sites.insert_new(id, site),
            | EntityId::Stack(id) => self.sites.stack_sites.insert_new(id, site),
            | EntityId::Computation(id) => self.sites.compu_sites.insert_new(id, site),
        }
    }
}
