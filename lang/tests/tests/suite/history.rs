//! Steps hand on the sites of nodes and decide nothing by them, so a step does the same to a
//! numbered program, and the numbers tell which node each node was made from.

use std::{collections::HashSet, path::PathBuf};
use zydeco_cli::{CommandCompiler, SpsFragment, SpsPlan};
use zydeco_foundation::pass::CompilerPass;
use zydeco_stackir::{
    FragmentProgram, RootLowerer, SpsLowConverter, SpsLowProgram, SpsProgram,
    arena::{AdminArena, DefinitionNames},
    high::syntax::{CompuExt, Computation, Sps},
    history::Numbered,
    syntax::{Phase, ValuePattern},
    traverse::{Edge, EntityId, Node, Occurrence, Traversal, Visitor},
};
use zydeco_syntax::Pretty;

struct Fixture;

impl Fixture {
    fn follow(name: &str) {
        let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..").join(name);
        let executable = CommandCompiler::default().executable(&path).unwrap();
        for &fragment in SpsFragment::ALL {
            let export = RootLowerer { fragment }.run_with_builtin(&executable.core, None);
            let strays = Self::invented(&export);
            // Only the stack that a caller supplies has no counterpart in Core.
            assert!(matches!(strays[..], [EntityId::Stack(_)]), "{name}, {fragment}: {strays:?}");
            let lower = || {
                let mut lowerer = RootLowerer { fragment };
                lowerer.run_with_builtin(&executable.core, Some(&executable.builtin))
            };
            let (mut plain, mut followed, mut bare) = (lower(), lower(), Self::bare(lower()));
            for pass in SpsPlan::Default.passes() {
                let step = format!("{name}, fragment {fragment}, {pass}");
                let run = |program| pass.clone().run_infallible(program);
                let Numbered { program, nodes } = followed.numbered();
                let returns = Self::returns(&program, &nodes);
                let places = Self::places(&program, &nodes);
                let names = program.as_program().arena().admin.defs.len();
                let before = Self::sps(&program);
                (plain, followed, bare) = (run(plain), run(program), run(bare));
                assert_eq!(Self::sps(&followed), Self::sps(&plain), "{step}: numbered sites");
                assert_eq!(Self::sps(&bare), Self::sps(&plain), "{step}: no sites");
                assert_eq!(Self::strays(&followed, nodes.len()), [], "{step}");
                let (program, arena) = (followed.as_program(), followed.as_program().arena());
                let root = EntityId::Computation(program.root());
                let mut check = Jumps { admin: &arena.admin, returns, step: &step };
                Traversal { arena: &arena.inner }.run(root, &mut check);
                let mut check = Copies { admin: &arena.admin, places, step: &step };
                Traversal { arena: &arena.inner }.run(root, &mut check);
                if Self::sps(&followed) == before {
                    let mut order = Order { admin: &arena.admin, numbers: Vec::new() };
                    Traversal { arena: &arena.inner }.run(root, &mut order);
                    let itself = (0..nodes.len()).map(Some).collect::<Vec<_>>();
                    assert_eq!(order.numbers, itself, "{step}: nothing changed");
                }
                for (def, name) in arena.admin.defs.iter().skip(names) {
                    let known = arena.admin.renamed.get(def).is_some();
                    let invented = ["join", "join_arm", "__memory_read__"].contains(&name.as_str());
                    assert!(known || invented, "{step}: {}", name.as_str());
                }
            }
            let step = format!("{name}, fragment {fragment}, closure conversion");
            let names = followed.as_program().arena().admin.defs.len();
            let run = |program| SpsLowConverter.run_infallible(program);
            let Numbered { program, nodes } = followed.numbered();
            let places = Self::places(&program, &nodes);
            let (plain, followed, bare) = (run(plain), run(program), run(bare));
            assert_eq!(Self::sps_low(&followed), Self::sps_low(&plain), "{step}: numbered sites");
            assert_eq!(Self::sps_low(&bare), Self::sps_low(&plain), "{step}: no sites");
            let (root, arena) = (EntityId::Computation(followed.root()), followed.arena());
            let mut check = Strays { admin: &arena.admin, before: nodes.len(), found: Vec::new() };
            Traversal { arena: &arena.inner }.run(root, &mut check);
            assert_eq!(check.found, [], "{step}");
            let mut check = Copies { admin: &arena.admin, places, step: &step };
            Traversal { arena: &arena.inner }.run(root, &mut check);
            for (def, name) in arena.admin.defs.iter().skip(names) {
                let known = arena.admin.renamed.get(def).is_some();
                assert!(known || name.as_str().starts_with("__"), "{step}: {}", name.as_str());
            }
        }
    }

    /// The same program without any site.
    fn bare(program: FragmentProgram) -> FragmentProgram {
        let fragment = program.fragment();
        let (mut arena, root) = program.into_program().into_parts();
        arena.admin = AdminArena { defs: arena.admin.defs, ..AdminArena::default() };
        FragmentProgram::try_new(SpsProgram::new(arena, root), fragment).unwrap()
    }

    /// The numbers of the nodes that return a value.
    fn returns(program: &FragmentProgram, nodes: &[EntityId<Sps>]) -> HashSet<usize> {
        let compus = &program.as_program().arena().inner.compus;
        let returns = |node: &EntityId<Sps>| match node {
            | EntityId::Computation(id) => {
                matches!(compus[id], Computation::Ext(CompuExt::Ret(_)))
            }
            | _ => false,
        };
        (0..nodes.len()).filter(|number| returns(&nodes[*number])).collect()
    }

    /// The parent of every node, and which of its children the node is.
    fn places(program: &FragmentProgram, nodes: &[EntityId<Sps>]) -> Vec<Option<(usize, usize)>> {
        let arena = program.as_program().arena();
        let mut places = vec![None; nodes.len()];
        for (parent, id) in nodes.iter().enumerate() {
            let node = id.node(&arena.inner);
            let children = (0..).map_while(|position| node.child(position));
            for (position, (child, _)) in children.enumerate() {
                places[arena.admin.number(child).unwrap()] = Some((parent, position));
            }
        }
        places
    }

    /// What lowering made from no node of Core, except for what built-in functions do.
    fn invented(program: &FragmentProgram) -> Vec<EntityId<Sps>> {
        let functions = &program.as_program().arena().inner.builtin_functions;
        let bodies = functions.iter().flat_map(|(function, _)| {
            Self::strays_in(program, EntityId::Value(function), 0).into_iter().skip(1)
        });
        let bodies = bodies.collect::<HashSet<_>>();
        let strays = Self::strays(program, usize::MAX).into_iter();
        strays.filter(|node| !bodies.contains(node)).collect()
    }

    fn strays(program: &FragmentProgram, before: usize) -> Vec<EntityId<Sps>> {
        Self::strays_in(program, EntityId::Computation(program.as_program().root()), before)
    }

    fn strays_in(
        program: &FragmentProgram, root: EntityId<Sps>, before: usize,
    ) -> Vec<EntityId<Sps>> {
        let arena = program.as_program().arena();
        let mut check = Strays { admin: &arena.admin, before, found: Vec::new() };
        Traversal { arena: &arena.inner }.run(root, &mut check);
        check.found
    }

    fn sps(program: &FragmentProgram) -> String {
        let arena = program.as_program().arena();
        let formatter = zydeco_stackir::high::fmt::Formatter::new(&arena.admin, &arena.inner);
        program.as_program().pretty(&formatter).pretty(100).to_string()
    }

    fn sps_low(program: &SpsLowProgram) -> String {
        let arena = program.arena();
        let formatter = zydeco_stackir::low::fmt::Formatter::new(&arena.admin, &arena.inner);
        program.pretty(&formatter).pretty(100).to_string()
    }
}

/// Collects the nodes of a version that were not made from a node of the one before.
struct Strays<'a, P: Phase> {
    admin: &'a AdminArena<P>,
    before: usize,
    found: Vec<EntityId<P>>,
}

impl<P: Phase> Visitor<P> for Strays<'_, P> {
    fn enter(&mut self, node: Node<'_, P>, _: Edge<P>, _: Occurrence) {
        let mut inside = (0..).map_while(|position| node.child(position));
        let known = match (self.admin.number(node.id()), node) {
            | (Some(number), Node::Pattern(..)) => {
                number < self.before && inside.all(|(part, _)| self.admin.number(part).is_some())
            }
            | (Some(number), _) => number < self.before,
            // A step may bind variables of its own, or bind one of the program in another place.
            | (None, Node::Pattern(_, ValuePattern::Var(variable))) => {
                let name = self.admin.def_name(variable);
                self.admin.renamed.get(*variable).is_some() || name.as_str().starts_with("__")
            }
            | (None, Node::Pattern(..)) => {
                inside.all(|(part, _)| self.admin.number(part).is_none())
            }
            | (None, _) => false,
        };
        if !known {
            self.found.push(node.id());
        }
    }
}

/// Checks that a call in the place of a return was made from it together with its stack.
struct Jumps<'a> {
    admin: &'a AdminArena<Sps>,
    returns: HashSet<usize>,
    step: &'a str,
}

impl Visitor<Sps> for Jumps<'_> {
    fn enter(&mut self, node: Node<'_, Sps>, _: Edge<Sps>, _: Occurrence) {
        let (id, stack) = match node {
            | Node::Computation(id, Computation::Ext(CompuExt::CallProc(call))) => (id, call.stack),
            | Node::Computation(id, Computation::Ext(CompuExt::Force(force))) => (id, force.stack),
            | _ => return,
        };
        let number = self.admin.number(EntityId::Computation(id));
        if number.is_some_and(|number| self.returns.contains(&number)) {
            let stack = self.admin.number(EntityId::Stack(stack));
            assert_eq!(stack, number, "{}: {id:?}", self.step);
        }
    }
}

/// Checks that a node with the children of another was made from that one.
struct Copies<'a, P: Phase> {
    admin: &'a AdminArena<P>,
    places: Vec<Option<(usize, usize)>>,
    step: &'a str,
}

impl<P: Phase> Visitor<P> for Copies<'_, P> {
    fn enter(&mut self, node: Node<'_, P>, _: Edge<P>, _: Occurrence) {
        let children = (0..).map_while(|position| node.child(position)).enumerate();
        // A variable that a step bound anew has no number. One child alone tells little:
        // a thunk may well hold the body of another.
        let numbered = children.filter_map(|(position, (child, _))| {
            Some((position, self.places[self.admin.number(child)?]?))
        });
        let numbered = numbered.collect::<Vec<_>>();
        if let [(_, (parent, _)), _, ..] = numbered[..]
            && numbered.iter().all(|(position, place)| *place == (parent, *position))
        {
            let number = self.admin.number(node.id());
            assert_eq!(number, Some(parent), "{}: {node:?}", self.step);
        }
    }
}

/// Collects the numbers of all nodes in the order that gave them their numbers.
struct Order<'a> {
    admin: &'a AdminArena<Sps>,
    numbers: Vec<Option<usize>>,
}

impl Visitor<Sps> for Order<'_> {
    fn enter(&mut self, node: Node<'_, Sps>, _: Edge<Sps>, _: Occurrence) {
        self.numbers.push(self.admin.number(node.id()));
    }
}

macro_rules! steps_keep_sites {
    ($($name:ident => $file:literal),* $(,)?) => {
        $(
            #[test]
            fn $name() {
                Fixture::follow($file);
            }
        )*
    };
}

// Together, these programs reach nearly every place where lowering, a pass, or closure conversion
// makes a node or a variable of its own.
steps_keep_sites! {
    stream_fusion => "lib/tests/cbn/stream-fusion.zy",
    stream_query => "bench/suites/control-codata/retained-stream-query/main.zy",
    codata_contract => "lib/tests/core/runtime-codata-contract.zy",
    mutual_recursion => "lib/tests/demos/even-odd-codata.zy",
    recursive_functions => "lib/tests/cbv/recursion.zy",
    loops_in_several_arguments => "lib/tests/cbv/breadth-first.zy",
    recursive_closures => "lib/tests/core/fix-closure.zy",
    parameterized_protocols => "lib/tests/core/parameterized-protocols.zy",
    nested_patterns => "lib/tests/core/nested-constructor-patterns.zy",
    literal_patterns => "lib/tests/core/literal-pattern.zy",
    host_operations => "lib/tests/builtin/numeric-widths.zy",
    foreign_functions => "lib/tests/ffi/xxhash.zy",
    known_results => "lib/tests/demos/regex.zy",
}
