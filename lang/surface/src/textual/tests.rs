pub(super) mod corpus;

use crate::textual::arena::TextArena;
use crate::{
    metadata::{
        BuiltinMetaError, IntrinsicMeta, IntrinsicMetaError, MetadataValidationError,
        MonadicMetaError,
    },
    scoped::{self, ResolveError, ResolveFolder, fmt::Formatter as ScopedFormatter},
    textual::syntax::{
        Abs, Alias, Ann, Appli, BindingFlavor, Block, BuiltinRole, BuiltinValueRole, ContextBind,
        Ctor, DefinitionMode, Dtor, EntityId, ExistentialParameter, Exists, Force, Hole,
        IntegerLiteral, IntegerType, IntrinsicRole, Label, Literal, ManifestPattern, Meta,
        MetaNode, MetaTerm, Named, Pack, Param, ParameterFlavor, Paren, Parser, PatId, Pattern,
        Pipeline, PipelineDirection, Placement, Prod, Proj, ProjectionPattern, Return, Seal,
        SourceUnit, Term, TermId, ViewPattern,
    },
};
use std::{collections::HashMap, ops::Range};
use zydeco_syntax::Ugly;

use super::*;

/// Stable AST structure and source-level values of a parsed tree, without its arena IDs.
///
/// Each node keeps its own syntax as `Debug` prints it, with every child identity replaced
/// by that child's traversal index, so two parses agree exactly when their shapes and values do.
/// Spans carried inside a payload, such as metadata on existential parameters,
/// agree only between parses of one source.
#[derive(Debug, Eq, PartialEq)]
pub(super) struct SyntaxProjection {
    nodes: Vec<ProjectedNode>,
}

#[derive(Debug, Eq, PartialEq)]
struct ProjectedNode {
    syntax: String,
    children: Vec<usize>,
}

impl SyntaxProjection {
    /// Project the tree reachable from `root`, together with each projected node's source range.
    pub(super) fn with_root(parser: &Parser, root: TermId) -> (Self, Vec<Range<usize>>) {
        let arena = &parser.arena;
        let mut indices = HashMap::new();
        let mut order = Vec::new();
        let mut pending = vec![EntityId::Term(root)];
        while let Some(entity) = pending.pop() {
            if let std::collections::hash_map::Entry::Vacant(entry) = indices.entry(entity) {
                entry.insert(order.len());
                order.push(entity);
                pending.extend(arena.children(entity).into_iter().rev());
            }
        }
        let nodes = order
            .iter()
            .map(|entity| {
                let children = arena.children(*entity);
                let syntax = children.iter().fold(Self::syntax(arena, *entity), |syntax, child| {
                    syntax.replace(&Self::identity(*child), &format!("#{}", indices[child]))
                });
                ProjectedNode {
                    syntax,
                    children: children.iter().map(|child| indices[child]).collect(),
                }
            })
            .collect();
        let ranges = order.iter().map(|entity| parser.spans[entity].range()).collect();
        (Self { nodes }, ranges)
    }

    fn syntax(arena: &TextArena, entity: EntityId) -> String {
        match entity {
            | EntityId::Def(id) => format!("{:?}", arena.defs[&id]),
            | EntityId::Pat(id) => format!("{:?}", arena.pats[&id]),
            | EntityId::CoPat(id) => format!("{:?}", arena.copats[&id]),
            | EntityId::Meta(id) => format!("{:?}", arena.metas[&id]),
            | EntityId::Term(id) => format!("{:?}", arena.terms[&id]),
        }
    }

    /// How a child's arena identity appears inside its parent's `Debug` output.
    fn identity(entity: EntityId) -> String {
        match entity {
            | EntityId::Def(id) => format!("{id:?}"),
            | EntityId::Pat(id) => format!("{id:?}"),
            | EntityId::CoPat(id) => format!("{id:?}"),
            | EntityId::Meta(id) => format!("{id:?}"),
            | EntityId::Term(id) => format!("{id:?}"),
        }
    }
}

/// A pattern parsed in the binder position of a `let`, where the grammar admits every pattern form.
struct BoundPattern;

impl BoundPattern {
    fn parse(pattern: &str, parser: &mut Parser) -> PatId {
        let source = format!("let {pattern} = value in value");
        let root = StrictParser::source(&source, parser).unwrap().root;
        let Term::ContextBind(ContextBind { binding, .. }) = &parser.arena.terms[&root] else {
            panic!("expected `{source}` to parse as a let binding")
        };
        binding.binder
    }
}

#[test]
fn syntax_projection_compares_shapes_and_values_but_not_arena_ids() {
    let project = |source: &str, parser: &mut Parser| {
        let root = StrictParser::source(source, parser).unwrap().root;
        SyntaxProjection::with_root(parser, root).0
    };
    let mut shared = Parser::new();
    let original = project("let x = 1 in x", &mut shared);
    // A second parse into the same arena allocates fresh IDs for the same tree.
    assert_eq!(project("let x = 1 in x", &mut shared), original);
    for changed in ["let y = 1 in y", "let x = 2 in x", "let x = (1) in x", "def x = 1 in x"] {
        assert_ne!(project(changed, &mut Parser::new()), original, "{changed}");
    }
}

#[test]
fn rejects_retired_do_tilde_syntax() {
    let retired = "do~ first; second";
    let mut parser = Parser::new();
    assert!(StrictParser::source(retired, &mut parser).is_err());

    let explicit = "first { second }";
    let mut parser = Parser::new();
    StrictParser::source(explicit, &mut parser)
        .map(|unit| unit.root)
        .expect("explicit continuation application must remain available");
}

#[test]
fn rejects_retired_monadic_block_syntax() {
    let source = "monadic ret () end";
    let mut parser = Parser::new();
    assert!(
        StrictParser::source(source, &mut parser).is_err(),
        "the delimited monadic keyword form must remain retired"
    );
}

#[test]
fn monadic_metadata_lowers_arbitrary_terms_to_monadic_blocks() {
    [("@[monadic] fn value => ret value", false), ("@[monadic] begin ret () end", true)]
        .into_iter()
        .for_each(|(source, expects_block_body)| {
            let mut parser = Parser::new();
            let unit = StrictParser::source(source, &mut parser)
                .unwrap_or_else(|error| panic!("expected `{source}` to parse: {error}"));
            let output = ResolveFolder::new(&parser.spans, &parser.arena)
                .run_open_fragment(unit.root)
                .unwrap_or_else(|error| panic!("expected `{source}` to lower: {error}"));
            let scoped::syntax::Term::MoBlock(block) = &output.arena.terms[&output.root] else {
                panic!("expected `{source}` to lower to a monadic block")
            };
            let body = &block.body;

            assert_eq!(
                matches!(output.arena.terms[body], scoped::syntax::Term::Block(_)),
                expects_block_body,
                "the annotation must preserve its payload term"
            );
        });
}

#[test]
fn monadic_metadata_rejects_arguments() {
    let source = "@[monadic(extra)] ret ()";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    let error = match ResolveFolder::new(&parser.spans, &parser.arena).run_source(unit.root) {
        | Ok(_) => panic!("monadic metadata must not accept arguments"),
        | Err(errors) => {
            assert_eq!(errors.len(), 1);
            errors.into_iter().next().unwrap()
        }
    };

    assert!(matches!(
        &error,
        ResolveError::InvalidMonadicMeta { source: MonadicMetaError::Arguments { found: 1 }, .. }
    ));
    assert_eq!(&source[error.primary_span().range()], "monadic(extra)");
}

#[test]
fn typeof_metadata_preserves_its_operand_in_a_distinct_elaboration_form() {
    ["@[typeof] ret 1", "@[typeof()] ret 1"].into_iter().for_each(|source| {
        let mut parser = Parser::new();
        let unit = StrictParser::source(source, &mut parser).unwrap();
        let output =
            ResolveFolder::new(&parser.spans, &parser.arena).run_open_fragment(unit.root).unwrap();
        let scoped::syntax::Term::TypeOf(scoped::syntax::TypeOf(operand)) =
            output.arena.terms[&output.root]
        else {
            panic!("typeof must lower to a classifier query")
        };
        let scoped::syntax::Term::Ann(scoped::syntax::Ann { tm, .. }) =
            output.arena.terms[&operand]
        else {
            panic!("return synthesis must retain its lowered annotation")
        };
        assert!(matches!(output.arena.terms[&tm], scoped::syntax::Term::Ret(_)));
    });
}

#[test]
fn typeof_metadata_rejects_arguments_at_the_annotation_span() {
    let source = "@[typeof(extra)] ret 1";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    let error = match ResolveFolder::new(&parser.spans, &parser.arena).run_source(unit.root) {
        | Ok(_) => panic!("typeof metadata must not accept arguments"),
        | Err(errors) => {
            assert_eq!(errors.len(), 1);
            errors.into_iter().next().unwrap()
        }
    };
    assert!(matches!(
        &error,
        ResolveError::InvalidTypeOfMeta {
            source: MetadataValidationError::Arity { expected: 0, found: 1, .. },
            ..
        }
    ));
    assert_eq!(&source[error.primary_span().range()], "typeof(extra)");
}

#[test]
fn typeof_metadata_extent_survives_scoped_formatting() {
    let source = "(@[typeof] fn value => ret value) argument";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    let output =
        ResolveFolder::new(&parser.spans, &parser.arena).run_open_fragment(unit.root).unwrap();
    let formatted = output.root.ugly(&ScopedFormatter::plain_names(&output.arena));
    let mut reparsed = Parser::new();
    let unit = StrictParser::source(&formatted, &mut reparsed).unwrap();
    let output =
        ResolveFolder::new(&reparsed.spans, &reparsed.arena).run_open_fragment(unit.root).unwrap();
    let scoped::syntax::Term::App(scoped::syntax::App(function, _)) =
        output.arena.terms[&output.root]
    else {
        panic!("the application must remain outside typeof")
    };
    assert!(matches!(output.arena.terms[&function], scoped::syntax::Term::TypeOf(_)));
}

#[test]
fn metadata_payload_errors_highlight_the_payload() {
    let source = "@[intrinsic(unit)] Unit";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    let error = match ResolveFolder::new(&parser.spans, &parser.arena).run_source(unit.root) {
        | Ok(_) => panic!("intrinsic metadata must reject a non-hole payload"),
        | Err(errors) => {
            assert_eq!(errors.len(), 1);
            errors.into_iter().next().unwrap()
        }
    };

    assert!(matches!(&error, ResolveError::IntrinsicPayloadNotHole(_)));
    assert_eq!(&source[error.primary_span().range()], "Unit");
}

#[test]
fn monadic_metadata_extent_survives_scoped_formatting() {
    let source = "(@[monadic] fn value => ret value) argument";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    let output =
        ResolveFolder::new(&parser.spans, &parser.arena).run_open_fragment(unit.root).unwrap();
    let rendered = output.root.ugly(&ScopedFormatter::plain_names(&output.arena));

    let mut reparsed = Parser::new();
    let unit = StrictParser::source(&rendered, &mut reparsed)
        .unwrap_or_else(|error| panic!("expected `{rendered}` to reparse: {error}"));
    let output =
        ResolveFolder::new(&reparsed.spans, &reparsed.arena).run_open_fragment(unit.root).unwrap();
    let scoped::syntax::Term::App(scoped::syntax::App(function, _)) =
        output.arena.terms[&output.root]
    else {
        panic!("expected the reparsed root to remain an application")
    };

    assert!(matches!(output.arena.terms[&function], scoped::syntax::Term::MoBlock(_)));
}

#[test]
fn retired_monadic_keywords_are_available_as_identifiers() {
    let source = "let monadic = 1 in let monadically = monadic in monadically";
    let mut parser = Parser::new();
    StrictParser::source(source, &mut parser)
        .map(|unit| unit.root)
        .expect("retired monadic keywords must lex as ordinary identifiers");
}

#[test]
fn parses_decimal_and_scientific_float_literals() {
    [("1.25", 1.25), ("-2.5e1", -25.0), ("1e3", 1000.0)].into_iter().for_each(
        |(source, expected)| {
            let mut parser = Parser::new();
            let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();
            let Term::Lit(Literal::Float(value)) = parser.arena.terms[&term] else {
                panic!("expected `{source}` to parse as a float literal")
            };
            assert_eq!(value.value(), expected);
        },
    );

    let source = "1";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&term],
        Term::Lit(Literal::Integer(IntegerLiteral::Unresolved(1)))
    ));
}

#[test]
fn separates_term_body_arrows_from_type_arrows() {
    [
        "A -> B",
        "fn value => ret value",
        "fix recur => ret ()",
        "match value | _ => ret () end",
        "comatch | .read => ret () end",
    ]
    .into_iter()
    .for_each(|source| {
        let mut parser = Parser::new();
        StrictParser::source(source, &mut parser)
            .map(|unit| unit.root)
            .unwrap_or_else(|error| panic!("expected `{source}` to parse: {error}"));
    });

    [
        "A => B",
        "fn value -> ret value",
        "fix recur -> ret ()",
        "match value | _ -> ret () end",
        "comatch value => ret value end",
        "comatch | .read -> ret () end",
        "comatch value -> ret value end",
    ]
    .into_iter()
    .for_each(|source| {
        let mut parser = Parser::new();
        assert!(
            StrictParser::source(source, &mut parser).is_err(),
            "expected `{source}` to be rejected"
        );
    });
}

#[test]
fn metadata_preserves_identifiers_strings_integers_and_applications() {
    let source = r#"@[debug(name,"value",1,nested("path"))] _"#;
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Meta(MetaTerm(meta, payload)) = &parser.arena.terms[&term] else {
        panic!("expected a metadata term")
    };
    let MetaNode::Apply { callee, args } = &parser.arena.metas[meta] else {
        panic!("expected applied metadata")
    };
    let [name, value, integer, nested] = args.as_slice() else {
        panic!("expected four metadata arguments")
    };
    let MetaNode::Apply { args: nested_args, .. } = &parser.arena.metas[nested] else {
        panic!("expected a nested metadata application")
    };
    let [path] = nested_args.as_slice() else { panic!("expected one nested argument") };

    assert_eq!(callee, "debug");
    assert_eq!(
        parser.arena.semantic_meta(*meta),
        Meta::apply(
            "debug",
            [
                Meta::ident("name"),
                Meta::string("value"),
                Meta::integer(1),
                Meta::apply("nested", [Meta::string("path")]),
            ],
        ),
    );
    assert!(matches!(parser.arena.terms[payload], Term::Hole(Hole)));
    assert_eq!(
        parser.arena.semantic_meta(*meta).to_string(),
        r#"debug(name,"value",1,nested("path"))"#,
    );

    [
        (*meta, r#"debug(name,"value",1,nested("path"))"#),
        (*name, "name"),
        (*value, r#""value""#),
        (*integer, "1"),
        (*nested, r#"nested("path")"#),
        (*path, r#""path""#),
    ]
    .into_iter()
    .for_each(|(metadata, expected)| {
        let range = parser.spans[&EntityId::Meta(metadata)].range();
        assert_eq!(&source[range], expected);
    });
    let path_cursor = source.find("path").unwrap();
    assert_eq!(parser.spans.lookup_cursor(path_cursor).first(), Some(&EntityId::Meta(*path)));
}

#[test]
fn parenthesized_metadata_defaults_its_payload_to_a_hole() {
    let source = r#"@(debug(name,"value",1,nested("path")))"#;
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Meta(MetaTerm(meta, payload)) = &parser.arena.terms[&term] else {
        panic!("expected a metadata term")
    };
    assert_eq!(
        parser.arena.semantic_meta(*meta).to_string(),
        r#"debug(name,"value",1,nested("path"))"#,
    );
    assert!(matches!(parser.arena.terms[payload], Term::Hole(Hole)));

    // `@(meta)` and `@[meta] _` are indistinguishable once parsed.
    let bracketed = r#"@[debug(name,"value",1,nested("path"))] _"#;
    let mut bracketed_parser = Parser::new();
    let bracketed_term =
        StrictParser::source(bracketed, &mut bracketed_parser).map(|unit| unit.root).unwrap();
    assert_eq!(
        SyntaxProjection::with_root(&parser, term).0,
        SyntaxProjection::with_root(&bracketed_parser, bracketed_term).0,
    );
}

#[test]
fn parenthesized_metadata_rejects_an_empty_annotation() {
    let source = "@()";
    let mut parser = Parser::new();
    assert!(
        StrictParser::source(source, &mut parser).is_err(),
        "expected `{source}` to be rejected"
    );
}

#[test]
fn source_unit_collects_documentation_for_arbitrary_annotated_terms() {
    let source = concat!(
        "--| Package heading\n",
        "--|\n",
        "--| Package details.\n",
        "@[doc(section,\"api\",render(compact))] begin\n",
        "  let value =\n",
        "    --| An integer example.\n",
        "    @[doc(example)] 1\n",
        "  that\n",
        "  value\n",
        "end\n",
    );
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let documentation = unit.documentation(&parser.arena, &parser.spans);
    let [package, example] = documentation.as_slice() else {
        panic!("expected documentation on the root and a nested term")
    };

    assert_eq!(
        package.directive.meta.arguments,
        [
            Meta::ident("section"),
            Meta::string("api"),
            Meta::apply("render", [Meta::ident("compact")]),
        ]
    );
    assert_eq!(
        package.directive.comment.as_ref().unwrap().text.as_ref(),
        "Package heading\n\nPackage details."
    );
    assert!(matches!(parser.arena.terms[&package.payload], Term::Block(_)));

    assert_eq!(example.directive.meta.arguments, [Meta::ident("example")]);
    assert_eq!(example.directive.comment.as_ref().unwrap().text.as_ref(), "An integer example.");
    assert!(matches!(
        parser.arena.terms[&example.payload],
        Term::Lit(Literal::Integer(IntegerLiteral::Unresolved(1)))
    ));
}

#[test]
fn source_unit_ignores_documentation_outside_its_returned_tree() {
    let mut parser = Parser::new();
    let unit = StrictParser::source("(\n--| Documented.\n@[doc] 1, 2)", &mut parser).unwrap();
    assert_eq!(unit.documentation(&parser.arena, &parser.spans).len(), 1);
    let root = parser
        .arena
        .terms
        .iter()
        .find_map(|(term, syntax)| {
            matches!(syntax, Term::Lit(Literal::Integer(value)) if value.value() == 2)
                .then_some(*term)
        })
        .unwrap();
    let retained = SourceUnit { root };
    assert!(retained.documentation(&parser.arena, &parser.spans).is_empty());
}

#[test]
fn documentation_annotation_does_not_reach_across_a_blank_or_ordinary_comment() {
    ["--| Detached\n\n@[doc] _", "--| Detached\n-- barrier\n@[doc] _"].into_iter().for_each(
        |source| {
            let mut parser = Parser::new();
            let unit = StrictParser::source(source, &mut parser).unwrap();
            let documentation = unit.documentation(&parser.arena, &parser.spans);
            let [site] = documentation.as_slice() else {
                panic!("the annotation must include its term even without attached prose")
            };
            assert!(site.directive.meta.arguments.is_empty());
            assert!(site.directive.comment.is_none());
            assert!(matches!(parser.arena.terms[&site.payload], Term::Hole(Hole)));
        },
    );
}

#[test]
fn text_blocks_without_an_annotation_remain_unattached() {
    let source = "--| Informational only\n_";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    assert!(unit.documentation(&parser.arena, &parser.spans).is_empty());
}

#[test]
fn warns_for_every_text_block_without_an_effective_attachment() {
    let source = concat!(
        "(\n",
        "  --| Attached\n",
        "  @[doc] _,\n",
        "  --| Separated by a blank line\n",
        "\n",
        "  @[doc] _,\n",
        "  --| Interrupted by an ordinary comment\n",
        "  -- barrier\n",
        "  @[doc] _,\n",
        "  --| Missing an annotation\n",
        "  --| Still the same block\n",
        "  _\n",
        ")\n",
        "--| Trailing documentation\n",
    );
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let comments = unit
        .unattached_text(&parser.arena, &parser.spans)
        .iter()
        .map(|warning| source[warning.range.clone()].trim_end().to_owned())
        .collect::<Vec<_>>();

    assert_eq!(
        comments,
        [
            "--| Separated by a blank line",
            "--| Interrupted by an ordinary comment",
            "--| Missing an annotation\n  --| Still the same block",
            "--| Trailing documentation",
        ]
    );
}

#[test]
fn documentation_annotation_accepts_an_explicit_empty_argument_list() {
    let source = "--| Empty argument list\n@[doc()] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let documentation = unit.documentation(&parser.arena, &parser.spans);
    let [site] = documentation.as_slice() else { panic!("expected one documentation attachment") };
    assert!(site.directive.meta.arguments.is_empty());
    assert_eq!(site.directive.comment.as_ref().unwrap().text.as_ref(), "Empty argument list");
}

#[test]
fn source_unit_decodes_literal_splices_with_attached_text() {
    let source = "--| First line\n--| Second line\n@[literal] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let literals = unit.literals(&parser.arena, &parser.spans).unwrap();
    let [site] = literals.as_slice() else { panic!("expected exactly one literal splice") };
    assert_eq!(site.directive.text.text.as_ref(), "First line\nSecond line");
    assert!(matches!(parser.arena.terms[&site.payload], Term::Hole(Hole)));
    assert!(
        unit.unattached_text(&parser.arena, &parser.spans).is_empty(),
        "a text block attached to `@[literal]` must not warn"
    );
}

#[test]
fn source_unit_rejects_literal_splices_without_an_attached_text_block() {
    let source = "@[literal] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    assert!(matches!(
        unit.literals(&parser.arena, &parser.spans).map_err(only_error),
        Err(LiteralDirectiveError::MissingText { .. })
    ));
}

#[test]
fn source_unit_rejects_literal_on_a_non_hole_term() {
    let source = "--| Text\n@[literal] 1";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    assert!(matches!(
        unit.literals(&parser.arena, &parser.spans).map_err(only_error),
        Err(LiteralDirectiveError::PayloadNotHole { .. })
    ));
}

#[test]
fn source_unit_rejects_literal_metadata_arguments() {
    let source = "--| Text\n@[literal(extra)] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    assert!(matches!(
        unit.literals(&parser.arena, &parser.spans).map_err(only_error),
        Err(LiteralDirectiveError::Invalid { .. })
    ));
}

#[test]
fn source_unit_decodes_relative_and_absolute_imports() {
    // `@(import(...))` is sugar for `@[import(...)] _`: both spellings decode
    // to the same import targets.
    for source in [
        r#"(@[import("../library.zy")] _, @[import("/opt/zydeco/core.zy")] _)"#,
        r#"(@(import("../library.zy")), @(import("/opt/zydeco/core.zy")))"#,
    ] {
        let mut parser = Parser::new();
        let unit = StrictParser::source(source, &mut parser).unwrap();

        let imports = unit.imports(&parser.arena, &parser.spans).unwrap();
        let targets = imports.iter().map(|site| &site.directive.target).collect::<Vec<_>>();

        assert_eq!(
            targets,
            [
                &ImportTarget::Source("../library.zy".parse().unwrap()),
                &ImportTarget::Source("/opt/zydeco/core.zy".parse().unwrap()),
            ],
            "spelling `{source}` decoded to different import targets"
        );
    }
}

#[test]
fn source_unit_decodes_a_numbered_input_import() {
    let source = "@[import(7)] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let imports = unit.imports(&parser.arena, &parser.spans).unwrap();
    let [site] = imports.as_slice() else { panic!("expected one import") };

    assert_eq!(site.directive.target, ImportTarget::Input(SourceNumber::new(7).unwrap()));
}

#[test]
fn source_unit_rejects_import_without_one_supported_target() {
    enum ExpectedImportError {
        TargetArity(usize),
        InvalidSource,
        EmptyPath,
        NonPositiveInput,
    }

    let cases = [
        ("@[import] _", ExpectedImportError::TargetArity(0), "import"),
        ("@[import(path())] _", ExpectedImportError::InvalidSource, "path()"),
        (
            r#"@[import("one.zy","two.zy")] _"#,
            ExpectedImportError::TargetArity(2),
            r#"import("one.zy","two.zy")"#,
        ),
        (r#"@[import("")] _"#, ExpectedImportError::EmptyPath, "\"\""),
        ("@[import(0)] _", ExpectedImportError::NonPositiveInput, "0"),
        ("@[import(-1)] _", ExpectedImportError::NonPositiveInput, "-1"),
    ];

    cases.into_iter().for_each(|(source, expected, highlighted)| {
        let mut parser = Parser::new();
        let unit = StrictParser::source(source, &mut parser).unwrap();
        let error = unit.imports(&parser.arena, &parser.spans).map_err(only_error).unwrap_err();

        assert_eq!(&source[error.span().range()], highlighted);
        match (error, expected) {
            | (
                ImportDirectiveError::TargetArity { found, .. },
                ExpectedImportError::TargetArity(expected),
            ) => assert_eq!(found, expected),
            | (ImportDirectiveError::InvalidSource { .. }, ExpectedImportError::InvalidSource) => {}
            | (ImportDirectiveError::EmptyPath { .. }, ExpectedImportError::EmptyPath) => {}
            | (
                ImportDirectiveError::NonPositiveInput { .. },
                ExpectedImportError::NonPositiveInput,
            ) => {}
            | (error, _) => panic!("unexpected import error: {error}"),
        }
    });
}

#[test]
fn source_unit_rejects_import_on_a_non_hole_term() {
    let source = r#"@[import("library.zy")] value"#;
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let error = unit.imports(&parser.arena, &parser.spans).map_err(only_error).unwrap_err();
    assert!(matches!(&error, ImportDirectiveError::PayloadNotHole { .. }));
    assert_eq!(&source[error.span().range()], "value");
}

#[test]
fn source_unit_decodes_builtin_operation_roles_on_terms() {
    let source = "@[builtin(memory_offset)] _";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let builtins = unit.builtins(&parser.arena, &parser.spans).unwrap();
    let [site] = builtins.as_slice() else { panic!("expected one Builtin role") };

    assert_eq!(site.directive.role, BuiltinRole::Value(BuiltinValueRole::MemoryOffset));
    let BuiltinLocation::Term { payload, .. } = site.location else {
        panic!("expected a term annotation")
    };
    assert!(matches!(parser.arena.terms[&payload], Term::Hole(Hole)));
}

#[test]
fn source_unit_decodes_typed_intrinsic_splices() {
    [
        ("vtype", IntrinsicRole::VType),
        ("ctype", IntrinsicRole::CType),
        ("thk", IntrinsicRole::Thk),
        ("ret", IntrinsicRole::Ret),
        ("unit", IntrinsicRole::Unit),
        ("i8", IntrinsicRole::Primitive(zydeco_syntax::PrimitiveType::Integer(IntegerType::Int8))),
        (
            "f64",
            IntrinsicRole::Primitive(zydeco_syntax::PrimitiveType::Float(
                zydeco_syntax::FloatType::Float64,
            )),
        ),
        ("string", IntrinsicRole::Primitive(zydeco_syntax::PrimitiveType::String)),
        ("byte_array", IntrinsicRole::Primitive(zydeco_syntax::PrimitiveType::ByteArray)),
        ("val/int/add", IntrinsicRole::ValueInt(zydeco_syntax::ValueIntOp::Add)),
        (
            "int/add",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::Integer(
                IntegerType::Int,
                zydeco_syntax::IntegerIntrinsicOp::Add,
            )),
        ),
        (
            "int8/to_string",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::Integer(
                IntegerType::Int8,
                zydeco_syntax::IntegerIntrinsicOp::ToString,
            )),
        ),
        (
            "float64/eq",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::Float(
                zydeco_syntax::FloatType::Float64,
                zydeco_syntax::FloatIntrinsicOp::Eq,
            )),
        ),
        ("char/codepoint", IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::CharCodepoint)),
        (
            "char/from_codepoint",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::CharFromCodepoint),
        ),
        (
            "string/byte_length",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::StringByteLength),
        ),
        (
            "string/as_byte_array",
            IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::StringAsByteArray),
        ),
        ("byte_array/get", IntrinsicRole::Operation(zydeco_syntax::IntrinsicOp::ByteArrayGet)),
    ]
    .into_iter()
    .for_each(|(name, expected)| {
        // `@(intrinsic(role))` is sugar for `@[intrinsic(role)] _`: both
        // spellings decode to the same splice with an implicit hole payload.
        for source in [format!("@(intrinsic({name}))"), format!("@[intrinsic({name})] _")] {
            let mut parser = Parser::new();
            let unit = StrictParser::source(&source, &mut parser).unwrap();

            let intrinsics = unit.intrinsics(&parser.arena, &parser.spans).unwrap();
            let [site] = intrinsics.as_slice() else {
                panic!("expected one intrinsic splice in `{source}`")
            };
            assert_eq!(
                site.directive.role, expected,
                "spelling `{source}` decoded to a different role"
            );
            assert!(
                matches!(parser.arena.terms[&site.payload], Term::Hole(Hole)),
                "expected a hole payload for `{source}`"
            );
        }
    });
}

#[test]
fn source_unit_rejects_ambiguous_or_malformed_intrinsic_splices() {
    enum ExpectedIntrinsicError {
        RoleArity(usize),
        RoleNotIdentifier,
        UnknownRole,
        PayloadNotHole,
    }

    let cases = [
        ("@[intrinsic] _", ExpectedIntrinsicError::RoleArity(0)),
        ("@(intrinsic)", ExpectedIntrinsicError::RoleArity(0)),
        ("@[intrinsic(vtype,ctype)] _", ExpectedIntrinsicError::RoleArity(2)),
        ("@(intrinsic(vtype,ctype))", ExpectedIntrinsicError::RoleArity(2)),
        (r#"@[intrinsic("vtype")] _"#, ExpectedIntrinsicError::RoleNotIdentifier),
        (r#"@(intrinsic("vtype"))"#, ExpectedIntrinsicError::RoleNotIdentifier),
        ("@[intrinsic(monad)] _", ExpectedIntrinsicError::UnknownRole),
        ("@(intrinsic(monad))", ExpectedIntrinsicError::UnknownRole),
        ("@[intrinsic(int_add)] _", ExpectedIntrinsicError::UnknownRole),
        ("@(intrinsic(int_add))", ExpectedIntrinsicError::UnknownRole),
        ("@[intrinsic(string/append)] _", ExpectedIntrinsicError::UnknownRole),
        ("@(intrinsic(char/to_string))", ExpectedIntrinsicError::UnknownRole),
        ("@[intrinsic(unit)] Unit", ExpectedIntrinsicError::PayloadNotHole),
    ];

    cases.into_iter().for_each(|(source, expected)| {
        let mut parser = Parser::new();
        let unit = StrictParser::source(source, &mut parser).unwrap();
        let error = unit.intrinsics(&parser.arena, &parser.spans).map_err(only_error).unwrap_err();

        match (error, expected) {
            | (
                IntrinsicDirectiveError::Invalid {
                    source: IntrinsicMetaError::RoleArity { found },
                    ..
                },
                ExpectedIntrinsicError::RoleArity(expected),
            ) => assert_eq!(found, expected),
            | (
                IntrinsicDirectiveError::Invalid {
                    source: IntrinsicMetaError::RoleNotIdentifier,
                    ..
                },
                ExpectedIntrinsicError::RoleNotIdentifier,
            ) => {}
            | (
                IntrinsicDirectiveError::Invalid {
                    source: IntrinsicMetaError::UnknownRole(_), ..
                },
                ExpectedIntrinsicError::UnknownRole,
            ) => {}
            | (
                IntrinsicDirectiveError::PayloadNotHole { .. },
                ExpectedIntrinsicError::PayloadNotHole,
            ) => {}
            | (error, _) => panic!("unexpected intrinsic error: {error}"),
        }
    });
}

#[test]
fn source_unit_rejects_malformed_builtin_roles() {
    enum ExpectedBuiltinError {
        RoleArity(usize),
        RoleNotIdentifier,
        UnknownRole,
    }

    let cases = [
        ("@[builtin] _", ExpectedBuiltinError::RoleArity(0)),
        ("@[builtin(int,char)] _", ExpectedBuiltinError::RoleArity(2)),
        (r#"@[builtin("int")] _"#, ExpectedBuiltinError::RoleNotIdentifier),
        ("@[builtin(number)] _", ExpectedBuiltinError::UnknownRole),
        ("@[builtin(vtype)] _", ExpectedBuiltinError::UnknownRole),
        ("@[builtin(thk)] _", ExpectedBuiltinError::UnknownRole),
        ("@[builtin(monad)] _", ExpectedBuiltinError::UnknownRole),
        ("@[builtin(int_add)] _", ExpectedBuiltinError::UnknownRole),
        ("@[builtin(str_append)] _", ExpectedBuiltinError::UnknownRole),
    ];

    cases.into_iter().for_each(|(source, expected)| {
        let mut parser = Parser::new();
        let unit = StrictParser::source(source, &mut parser).unwrap();
        let error = unit.builtins(&parser.arena, &parser.spans).map_err(only_error).unwrap_err();

        let BuiltinDirectiveError::Invalid { source, .. } = error else {
            panic!("expected an invalid Builtin role")
        };
        match (source.as_ref(), expected) {
            | (
                BuiltinMetaError::RoleArity { found },
                ExpectedBuiltinError::RoleArity(expected),
            ) => assert_eq!(*found, expected),
            | (BuiltinMetaError::RoleNotIdentifier, ExpectedBuiltinError::RoleNotIdentifier)
            | (BuiltinMetaError::UnknownRole(_), ExpectedBuiltinError::UnknownRole) => {}
            | (error, _) => panic!("unexpected Builtin error: {error}"),
        }
    });
}

#[test]
fn source_unit_wraps_exactly_one_complete_term() {
    let source = "begin let value = 1 that value end";
    let mut parser = Parser::new();
    let SourceUnit { root } = StrictParser::source(source, &mut parser).unwrap();

    assert!(matches!(parser.arena.terms[&root], Term::Block(_)));
}

#[test]
fn parses_uniform_term_composition_forms() {
    let source = "begin let answer = seed that param seed that ret answer end";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Block(Block(body)) = &parser.arena.terms[&term] else {
        panic!("expected a context-forming block")
    };
    let Term::ContextBind(ContextBind {
        mode: DefinitionMode::Transparent,
        placement: Placement::That,
        tail,
        ..
    }) = &parser.arena.terms[body]
    else {
        panic!("expected a mobile transparent definition")
    };
    let Term::Param(Param { placement: Placement::That, tail, .. }) = &parser.arena.terms[tail]
    else {
        panic!("expected a mobile parameter")
    };
    assert!(matches!(parser.arena.terms[tail], Term::Ret(_)));

    let nominal = "def Hidden = Int in Hidden";
    let nominal = StrictParser::source(nominal, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&nominal],
        Term::ContextBind(ContextBind {
            mode: DefinitionMode::Nominal,
            placement: Placement::In,
            ..
        })
    ));
}

#[test]
fn parses_value_pi_abstractions_and_bindings() {
    let pi_source = "val pi (A : VType) (value : A) . A";
    let mut parser = Parser::new();
    let pi = StrictParser::source(pi_source, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(parser.arena.terms[&pi], Term::ValPi(_)));

    let abstraction_source = "val (A : VType) (value : A) => value";
    let abstraction =
        StrictParser::source(abstraction_source, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(parser.arena.terms[&abstraction], Term::ValAbs(_)));

    let local_source = "let val identity (value : Int) : Int = value that 1 |> identity";
    let mut parser = Parser::new();
    let local = StrictParser::source(local_source, &mut parser).map(|unit| unit.root).unwrap();
    let Term::ContextBind(ContextBind { binding, placement: Placement::That, tail, .. }) =
        &parser.arena.terms[&local]
    else {
        panic!("expected a mobile value-function binding")
    };
    assert_eq!(binding.flavor, BindingFlavor::Value);
    assert!(matches!(
        parser.arena.terms[tail],
        Term::Pipeline(Pipeline { direction: PipelineDirection::Forward, .. })
    ));
}

#[test]
fn parses_lexical_and_block_value_parameters() {
    let mut parser = Parser::new();
    let lexical_source = "param val (value : Int) in value";
    let lexical = StrictParser::source(lexical_source, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&lexical],
        Term::Param(Param { flavor: ParameterFlavor::Value, placement: Placement::In, .. })
    ));

    let mobile_source = "param val (value : Int) that value";
    let mobile = StrictParser::source(mobile_source, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&mobile],
        Term::Param(Param { flavor: ParameterFlavor::Value, placement: Placement::That, .. })
    ));
}

#[test]
fn parses_both_pipeline_spellings_and_view_patterns() {
    let mut parser = Parser::new();
    let forward = "pair |> first Int String";
    let forward = StrictParser::source(forward, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&forward],
        Term::Pipeline(Pipeline { direction: PipelineDirection::Forward, .. })
    ));

    let backward = "first Int String <| pair";
    let backward = StrictParser::source(backward, &mut parser).map(|unit| unit.root).unwrap();
    assert!(matches!(
        parser.arena.terms[&backward],
        Term::Pipeline(Pipeline { direction: PipelineDirection::Backward, .. })
    ));

    let pattern_source = "let first[Int, String] ~> selected = pair in selected";
    let pattern_term =
        StrictParser::source(pattern_source, &mut parser).map(|unit| unit.root).unwrap();
    let Term::ContextBind(ContextBind { binding, .. }) = &parser.arena.terms[&pattern_term] else {
        panic!("expected a binding with a view pattern")
    };
    let Pattern::View(ViewPattern { function, .. }) = &parser.arena.pats[&binding.binder] else {
        panic!("expected a view pattern")
    };
    let Term::App(Appli(head)) = &parser.arena.terms[function] else {
        panic!("expected an instantiated view head")
    };
    assert_eq!(head.len(), 3);
}

#[test]
fn backward_application_accepts_a_full_right_operand() {
    for subject in [
        "fn (M : VType -> CType) => State M * Exception M",
        "fn value => transform <| value |> finish",
        "val value => value",
        "forall (A : VType) . A -> Ret A",
        "let value = initial in value",
        "param val value in value",
        "@[monadic] ret value",
    ] {
        let mut parser = Parser::new();
        let source = format!("apply <| {subject}");
        let term = StrictParser::source(&source, &mut parser).map(|unit| unit.root).unwrap();
        let Term::Pipeline(Pipeline {
            direction: PipelineDirection::Backward,
            subject: parsed_subject,
            ..
        }) = parser.arena.terms[&term]
        else {
            panic!("expected a backward application: {source}")
        };
        let expected_subject =
            StrictParser::source(subject, &mut parser).map(|unit| unit.root).unwrap();
        assert_eq!(
            SyntaxProjection::with_root(&parser, parsed_subject).0,
            SyntaxProjection::with_root(&parser, expected_subject).0
        );
    }
}

#[test]
fn backward_application_remains_right_associative() {
    let mut parser = Parser::new();
    let term = StrictParser::source("first <| second <| value", &mut parser)
        .map(|unit| unit.root)
        .unwrap();
    let Term::Pipeline(Pipeline { subject, function, .. }) = parser.arena.terms[&term] else {
        panic!("expected an outer backward application")
    };
    assert!(matches!(parser.arena.terms[&function], Term::Var(_)));
    assert!(matches!(
        parser.arena.terms[&subject],
        Term::Pipeline(Pipeline { direction: PipelineDirection::Backward, .. })
    ));
}

#[test]
fn backward_application_rejects_incomplete_operands() {
    for source in [
        "apply <|",
        "apply <| fn value",
        "apply <| fn value =>",
        "apply <| val value",
        "apply fn value => value",
        "value |> fn argument => argument",
    ] {
        let mut parser = Parser::new();
        assert!(StrictParser::source(source, &mut parser).is_err(), "source: {source}");
    }
}

#[test]
fn parses_manifest_existential_with_a_punned_field_binder() {
    let source = "exists (= Counter as Int : VType) . Counter";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Exists(Exists { parameters, body }) = &parser.arena.terms[&term] else {
        panic!("expected a manifest existential")
    };
    let [ExistentialParameter { annotations, binder }] = parameters.as_slice() else {
        panic!("expected one manifest parameter")
    };
    assert!(annotations.is_empty());
    let Pattern::Named(Named(field, payload)) = &parser.arena.pats[binder] else {
        panic!("expected a punned named binder")
    };
    let Pattern::Ann(Ann { tm: manifest, ty: kind }) = &parser.arena.pats[payload] else {
        panic!("expected the classifier to annotate the transparent payload")
    };
    let Pattern::Manifest(ManifestPattern { binder, definition }) = &parser.arena.pats[manifest]
    else {
        panic!("expected a transparent payload binder")
    };
    let Pattern::Var(binder) = &parser.arena.pats[binder] else {
        panic!("expected the field payload to be a type variable")
    };
    let Term::Var(definition) = &parser.arena.terms[definition] else {
        panic!("expected a manifest definition")
    };
    let Term::Var(kind) = &parser.arena.terms[kind] else { panic!("expected a binder kind") };
    let Term::Var(body) = &parser.arena.terms[body] else { panic!("expected a package body") };

    assert_eq!(field.plain(), "Counter");
    assert_eq!(parser.arena.defs[binder].plain(), "Counter");
    assert_eq!(definition.plain(), "Int");
    assert_eq!(kind.plain(), "VType");
    assert_eq!(body.plain(), "Counter");
}

#[test]
fn parses_manifest_existential_inside_an_explicit_named_pattern() {
    let source = "exists (#Counter = ((Representation as Int) : VType)) . Representation";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Exists(Exists { parameters, .. }) = &parser.arena.terms[&term] else {
        panic!("expected a manifest existential")
    };
    let [ExistentialParameter { binder, .. }] = parameters.as_slice() else {
        panic!("expected one manifest parameter")
    };
    let Pattern::Named(Named(field, payload)) = &parser.arena.pats[binder] else {
        panic!("expected an explicitly named binder")
    };
    let Pattern::Paren(Paren(payload)) = &parser.arena.pats[payload] else {
        panic!("expected the explicit grouping around the annotated payload")
    };
    let [payload] = payload.as_slice() else { panic!("expected one grouped payload") };
    let Pattern::Ann(Ann { tm: manifest, ty }) = &parser.arena.pats[payload] else {
        panic!("expected an annotated named payload")
    };
    let Pattern::Manifest(ManifestPattern { binder, definition }) = &parser.arena.pats[manifest]
    else {
        panic!("expected the transparent binder inside the named pattern")
    };
    let Pattern::Var(binder) = &parser.arena.pats[binder] else {
        panic!("expected a variable binder")
    };
    let Term::Var(definition) = &parser.arena.terms[definition] else {
        panic!("expected a transparent definition")
    };
    let Term::Var(ty) = &parser.arena.terms[ty] else { panic!("expected a payload classifier") };

    assert_eq!(field.plain(), "Counter");
    assert_eq!(parser.arena.defs[binder].plain(), "Representation");
    assert_eq!(definition.plain(), "Int");
    assert_eq!(ty.plain(), "VType");
}

#[test]
fn parses_manifest_existential_with_an_inferred_classifier() {
    let source = "exists (VType as @[intrinsic(vtype)] _) . VType";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Exists(Exists { parameters, body }) = &parser.arena.terms[&term] else {
        panic!("expected a manifest existential")
    };
    let [ExistentialParameter { annotations, binder }] = parameters.as_slice() else {
        panic!("expected one manifest parameter")
    };
    assert!(annotations.is_empty());
    let Pattern::Manifest(ManifestPattern { binder, definition }) = &parser.arena.pats[binder]
    else {
        panic!("expected a transparent binder without a classifier")
    };
    let Pattern::Var(binder) = &parser.arena.pats[binder] else {
        panic!("expected an ordinary kind-variable binder")
    };
    let Term::Meta(MetaTerm(meta, payload)) = &parser.arena.terms[definition] else {
        panic!("expected the intrinsic definition to retain its metadata")
    };
    let Term::Hole(_) = parser.arena.terms[payload] else {
        panic!("expected the intrinsic metadata to annotate a hole")
    };
    let Term::Var(body) = &parser.arena.terms[body] else {
        panic!("expected the package body to use the bound kind")
    };

    assert_eq!(parser.arena.defs[binder].plain(), "VType");
    assert_eq!(
        parser
            .arena
            .semantic_meta(*meta)
            .specialize::<IntrinsicMeta>()
            .unwrap()
            .map(|meta| meta.role),
        Some(IntrinsicRole::VType)
    );
    assert_eq!(body.plain(), "VType");
}

#[test]
fn parses_interleaved_abstract_and_manifest_existential_parameters() {
    let source = "exists (X : VType) (Y as X : VType) (value : Y) . X";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Exists(Exists { parameters, body }) = &parser.arena.terms[&term] else {
        panic!("expected an existential telescope")
    };
    let [abstract_type, manifest_type, value] = parameters.as_slice() else {
        panic!("expected three existential parameters")
    };
    assert!(matches!(parser.arena.pats[&abstract_type.binder], Pattern::Ann(_)));
    let Pattern::Ann(Ann { tm: manifest, .. }) = &parser.arena.pats[&manifest_type.binder] else {
        panic!("expected the manifest parameter to carry its classifier")
    };
    assert!(matches!(parser.arena.pats[manifest], Pattern::Manifest(_)));
    assert!(matches!(parser.arena.pats[&value.binder], Pattern::Ann(_)));
    let Term::Var(body) = &parser.arena.terms[body] else {
        panic!("expected the telescope body to be a type variable")
    };
    assert_eq!(body.plain(), "X");
}

#[test]
fn parses_pack_introduction_with_a_manifest_telescope() {
    let source = "pack (X as Int : VType) (Y as Char) where (0 : X), 'a' : Y, end";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Pack(Pack { parameters, body }) = &parser.arena.terms[&term] else {
        panic!("expected a package introduction")
    };
    let [classified, inferred] = parameters.as_slice() else {
        panic!("expected two manifest parameters")
    };
    assert!(classified.evidence.is_none() && inferred.evidence.is_none());
    let Pattern::Ann(Ann { tm: manifest, ty: kind }) =
        &parser.arena.pats[&classified.parameter.binder]
    else {
        panic!("expected the first parameter to carry its classifier")
    };
    assert!(matches!(parser.arena.pats[manifest], Pattern::Manifest(_)));
    let Term::Var(kind) = &parser.arena.terms[kind] else { panic!("expected a classifier") };
    let Pattern::Manifest(ManifestPattern { binder, .. }) =
        &parser.arena.pats[&inferred.parameter.binder]
    else {
        panic!("expected the second parameter to infer its classifier")
    };
    let Pattern::Var(inner) = &parser.arena.pats[binder] else {
        panic!("expected the inferred parameter to bind a type variable")
    };
    let Term::Paren(Paren(components)) = &parser.arena.terms[body] else {
        panic!("expected the payload to retain its comma sequence")
    };
    assert_eq!(components.len(), 2);
    assert_eq!(
        &source[parser.spans[&EntityId::Term(*body)].range()],
        "where (0 : X), 'a' : Y, end"
    );

    assert_eq!(kind.plain(), "VType");
    assert_eq!(parser.arena.defs[inner].plain(), "Y");
}

#[test]
fn rejects_an_empty_pack_payload() {
    let source = "pack (X as Int : VType) where end";
    let mut parser = Parser::new();
    assert!(
        StrictParser::source(source, &mut parser).is_err(),
        "a package payload must list at least one component"
    );
}

#[test]
fn parses_pack_introduction_with_sealed_evidence() {
    let source = "pack (= Bool : VType) is Bool (#Flag = Flag) is (List Bool) where 0 end";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Pack(Pack { parameters, .. }) = &parser.arena.terms[&term] else {
        panic!("expected a package introduction")
    };
    let [punned, named] = parameters.as_slice() else { panic!("expected two sealed parameters") };
    let Pattern::Named(Named(field, _)) = &parser.arena.pats[&punned.parameter.binder] else {
        panic!("expected the first parameter to pun its binder")
    };
    assert_eq!(field.plain(), "Bool");
    let Term::Var(evidence) = &parser.arena.terms[&punned.evidence.expect("sealed evidence")]
    else {
        panic!("expected atomic evidence")
    };
    assert_eq!(evidence.plain(), "Bool");
    let Term::Paren(Paren(components)) =
        &parser.arena.terms[&named.evidence.expect("sealed evidence")]
    else {
        panic!("expected parenthesized application evidence")
    };
    let Term::App(_) = &parser.arena.terms[&components[0]] else {
        panic!("expected an application inside the evidence parentheses")
    };
}

#[test]
fn parses_named_term_fields() {
    let source = "(#x = 1, #y = 2)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named tuple")
    };
    let fields = fields
        .iter()
        .map(|field| {
            let Term::Named(Named(name, body)) = &parser.arena.terms[field] else {
                panic!("expected a named term")
            };
            let Term::Lit(Literal::Integer(value)) = &parser.arena.terms[body] else {
                panic!("expected an integer payload")
            };
            (name.plain(), *value)
        })
        .collect::<Vec<_>>();

    assert_eq!(
        fields,
        vec![
            ("x".to_string(), IntegerLiteral::Unresolved(1)),
            ("y".to_string(), IntegerLiteral::Unresolved(2)),
        ]
    );
}

#[test]
fn parses_comma_separated_named_terms_without_early_sorting() {
    let source = "(#x = Int, #y = String)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named type")
    };
    let fields = fields
        .iter()
        .map(|field| {
            let Term::Named(Named(name, body)) = &parser.arena.terms[field] else {
                panic!("expected a named type field")
            };
            let Term::Var(payload) = &parser.arena.terms[body] else {
                panic!("expected a type payload")
            };
            (name.plain(), payload.plain())
        })
        .collect::<Vec<_>>();

    assert_eq!(
        fields,
        vec![("x".to_string(), "Int".to_string()), ("y".to_string(), "String".to_string()),]
    );
}

#[test]
fn parses_labeled_product_type() {
    let source = "(#x :: Int) * (#y :: String)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Prod(Prod(components)) = &parser.arena.terms[&term] else {
        panic!("expected a product type")
    };
    let [left, right] = components.as_slice() else { panic!("expected two product components") };
    let Term::Paren(Paren(left_fields)) = &parser.arena.terms[left] else {
        panic!("expected a parenthesized left component")
    };
    let [left_field] = left_fields.as_slice() else { panic!("expected one left component") };
    let Term::Label(Label(left_name, left_body)) = &parser.arena.terms[left_field] else {
        panic!("expected a labeled left component")
    };
    let Term::Var(left_type) = &parser.arena.terms[left_body] else {
        panic!("expected a left component type")
    };

    let Term::Paren(Paren(right_fields)) = &parser.arena.terms[right] else {
        panic!("expected a parenthesized right component")
    };
    let [right_field] = right_fields.as_slice() else { panic!("expected one right component") };
    let Term::Label(Label(right_name, right_body)) = &parser.arena.terms[right_field] else {
        panic!("expected a labeled right component")
    };
    let Term::Var(right_type) = &parser.arena.terms[right_body] else {
        panic!("expected a right component type")
    };

    assert_eq!(left_name.plain(), "x");
    assert_eq!(left_type.plain(), "Int");
    assert_eq!(right_name.plain(), "y");
    assert_eq!(right_type.plain(), "String");
}

#[test]
fn parses_chained_labels_right_associatively() {
    let source = "(#outer :: #inner :: Int)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized labeled term")
    };
    let [field] = fields.as_slice() else { panic!("expected one labeled term") };
    let Term::Label(Label(outer, body)) = &parser.arena.terms[field] else {
        panic!("expected an outer label")
    };
    let Term::Label(Label(inner, body)) = &parser.arena.terms[body] else {
        panic!("expected an inner label")
    };
    let Term::Var(payload) = &parser.arena.terms[body] else { panic!("expected a label payload") };

    assert_eq!(outer.plain(), "outer");
    assert_eq!(inner.plain(), "inner");
    assert_eq!(payload.plain(), "Int");
}

#[test]
fn annotation_binds_inside_a_named_classifier() {
    let source = "(#field :: A : K)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized labeled term")
    };
    let [field] = fields.as_slice() else { panic!("expected one labeled term") };
    let Term::Label(Label(name, body)) = &parser.arena.terms[field] else {
        panic!("expected a label")
    };
    let Term::Ann(Ann { tm, ty }) = &parser.arena.terms[body] else {
        panic!("expected the classifier payload to be annotated")
    };
    let Term::Var(payload) = &parser.arena.terms[tm] else {
        panic!("expected a classifier payload")
    };
    let Term::Var(kind) = &parser.arena.terms[ty] else { panic!("expected a kind annotation") };

    assert_eq!(name.plain(), "field");
    assert_eq!(payload.plain(), "A");
    assert_eq!(kind.plain(), "K");
}

#[test]
fn parses_mixed_named_and_labeled_terms_right_associatively() {
    let source = "(#outer = #inner :: Int)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named term")
    };
    let [field] = fields.as_slice() else { panic!("expected one named term") };
    let Term::Named(Named(outer, body)) = &parser.arena.terms[field] else {
        panic!("expected an outer named term")
    };
    let Term::Label(Label(inner, body)) = &parser.arena.terms[body] else {
        panic!("expected an inner label")
    };
    let Term::Var(payload) = &parser.arena.terms[body] else { panic!("expected a label payload") };

    assert_eq!(outer.plain(), "outer");
    assert_eq!(inner.plain(), "inner");
    assert_eq!(payload.plain(), "Int");
}

#[test]
fn parentheses_classify_the_whole_named_introduction() {
    let source = "((#field = value) : (#field :: classifier))";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(annotations)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized annotation")
    };
    let [annotation] = annotations.as_slice() else { panic!("expected one annotation") };
    let Term::Ann(Ann { tm, ty }) = &parser.arena.terms[annotation] else {
        panic!("expected an annotation around the named introduction")
    };
    let Term::Paren(Paren(introductions)) = &parser.arena.terms[tm] else {
        panic!("expected a parenthesized named introduction")
    };
    let [introduction] = introductions.as_slice() else {
        panic!("expected one named introduction")
    };
    let Term::Named(Named(introduced, value)) = &parser.arena.terms[introduction] else {
        panic!("expected a named introduction")
    };
    let Term::Var(value) = &parser.arena.terms[value] else {
        panic!("expected an introduced payload")
    };
    let Term::Paren(Paren(classifiers)) = &parser.arena.terms[ty] else {
        panic!("expected a parenthesized named classifier")
    };
    let [classifier] = classifiers.as_slice() else { panic!("expected one named classifier") };
    let Term::Label(Label(classified, classifier)) = &parser.arena.terms[classifier] else {
        panic!("expected a named classifier")
    };
    let Term::Var(classifier) = &parser.arena.terms[classifier] else {
        panic!("expected a classifier payload")
    };

    assert_eq!(introduced.plain(), "field");
    assert_eq!(value.plain(), "value");
    assert_eq!(classified.plain(), "field");
    assert_eq!(classifier.plain(), "classifier");
}

#[test]
fn parses_named_term_payload_annotation() {
    let source = "(#name = 1 : _)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named tuple")
    };
    let [field] = fields.as_slice() else { panic!("expected one named field") };
    let Term::Named(Named(name, body)) = &parser.arena.terms[field] else {
        panic!("expected a named term")
    };
    let Term::Ann(Ann { tm, ty }) = &parser.arena.terms[body] else {
        panic!("expected the field payload to be annotated")
    };

    assert_eq!(name.plain(), "name");
    assert!(matches!(
        parser.arena.terms[tm],
        Term::Lit(Literal::Integer(IntegerLiteral::Unresolved(1)))
    ));
    assert!(matches!(parser.arena.terms[ty], Term::Hole(Hole)));
}

#[test]
fn parses_punned_named_terms_and_payload_annotations() {
    let source = "(= left, middle, = right : Int)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized mixed tuple")
    };
    let [left, middle, right] = fields.as_slice() else {
        panic!("expected three tuple components")
    };

    let Term::Named(Named(left_name, left)) = &parser.arena.terms[left] else {
        panic!("expected a punned left component")
    };
    let Term::Var(left) = &parser.arena.terms[left] else {
        panic!("expected the left payload to be a variable")
    };
    let Term::Var(middle) = &parser.arena.terms[middle] else {
        panic!("expected an unnamed middle component")
    };
    let Term::Named(Named(right_name, right)) = &parser.arena.terms[right] else {
        panic!("expected a punned right component")
    };
    let Term::Ann(Ann { tm: right, ty }) = &parser.arena.terms[right] else {
        panic!("expected the right payload to be annotated")
    };
    let Term::Var(right) = &parser.arena.terms[right] else {
        panic!("expected the right payload to be a variable")
    };
    let Term::Var(ty) = &parser.arena.terms[ty] else { panic!("expected a variable annotation") };

    assert_eq!(left_name.plain(), "left");
    assert_eq!(left.plain(), "left");
    assert_eq!(middle.plain(), "middle");
    assert_eq!(right_name.plain(), "right");
    assert_eq!(right.plain(), "right");
    assert_eq!(ty.plain(), "Int");
}

#[test]
fn field_names_and_puns_accept_uppercase_variable_names() {
    let source = "(#Explicit = payload, = Inferred)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named tuple")
    };
    let [explicit, inferred] = fields.as_slice() else { panic!("expected two named components") };
    let Term::Named(Named(explicit_name, explicit)) = &parser.arena.terms[explicit] else {
        panic!("expected an explicit named component")
    };
    let Term::Var(explicit) = &parser.arena.terms[explicit] else {
        panic!("expected an explicit variable payload")
    };
    let Term::Named(Named(inferred_name, inferred)) = &parser.arena.terms[inferred] else {
        panic!("expected a punned named component")
    };
    let Term::Var(inferred) = &parser.arena.terms[inferred] else {
        panic!("expected a punned variable payload")
    };

    assert_eq!(explicit_name.plain(), "Explicit");
    assert_eq!(explicit.plain(), "payload");
    assert_eq!(inferred_name.plain(), "Inferred");
    assert_eq!(inferred.plain(), "Inferred");
}

#[test]
fn rejects_punning_a_non_variable_term() {
    let source = "(= 1)";
    let mut parser = Parser::new();
    let parsed = StrictParser::source(source, &mut parser).map(|unit| unit.root);

    assert!(parsed.is_err());
}

#[test]
fn parses_chained_named_terms() {
    let source = "(#outer = #inner = 1)";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Paren(Paren(fields)) = &parser.arena.terms[&term] else {
        panic!("expected a parenthesized named tuple")
    };
    let [field] = fields.as_slice() else { panic!("expected one named field") };
    let Term::Named(Named(outer, body)) = &parser.arena.terms[field] else {
        panic!("expected an outer named term")
    };
    let Term::Named(Named(inner, body)) = &parser.arena.terms[body] else {
        panic!("expected an inner named term")
    };

    assert_eq!(outer.plain(), "outer");
    assert_eq!(inner.plain(), "inner");
    assert!(matches!(
        parser.arena.terms[body],
        Term::Lit(Literal::Integer(IntegerLiteral::Unresolved(1)))
    ));
}

#[test]
fn parses_named_pattern_fields() {
    let source = "(#x = left, #y = right)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Paren(Paren(fields)) = &parser.arena.pats[&pattern] else {
        panic!("expected a parenthesized named tuple pattern")
    };
    let fields = fields
        .iter()
        .map(|field| {
            let Pattern::Named(Named(name, body)) = &parser.arena.pats[field] else {
                panic!("expected a named pattern")
            };
            let Pattern::Var(payload) = &parser.arena.pats[body] else {
                panic!("expected a variable payload")
            };
            (name.plain(), parser.arena.defs[payload].plain())
        })
        .collect::<Vec<_>>();

    assert_eq!(
        fields,
        vec![("x".to_string(), "left".to_string()), ("y".to_string(), "right".to_string()),]
    );
}

#[test]
fn parses_semicolon_pattern_aliases_in_source_order() {
    let source = "(whole; first; second)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Alias(Alias(patterns)) = &parser.arena.pats[&pattern] else {
        panic!("expected a pattern alias")
    };
    let names = patterns
        .iter()
        .map(|pattern| {
            let Pattern::Var(definition) = parser.arena.pats[pattern] else {
                panic!("expected a variable alias member")
            };
            parser.arena.defs[&definition].plain()
        })
        .collect::<Vec<_>>();

    assert_eq!(names, ["whole", "first", "second"]);
}

#[test]
fn parses_field_projection_patterns_as_alias_members() {
    let source = "(/x = left; /y = right; whole)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Alias(Alias(patterns)) = &parser.arena.pats[&pattern] else {
        panic!("expected a pattern alias")
    };
    let fields = patterns
        .iter()
        .take(2)
        .map(|pattern| {
            let Pattern::Project(ProjectionPattern(field, payload)) = &parser.arena.pats[pattern]
            else {
                panic!("expected a field projection pattern")
            };
            let Pattern::Var(payload) = &parser.arena.pats[payload] else {
                panic!("expected a variable projection payload")
            };
            (field.plain(), parser.arena.defs[payload].plain())
        })
        .collect::<Vec<_>>();

    assert_eq!(
        fields,
        [("x".to_string(), "left".to_string()), ("y".to_string(), "right".to_string())]
    );
}

#[test]
fn parses_punned_field_projection_patterns_and_payload_annotations() {
    let source = "(/left : Int; /Right; whole)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Alias(Alias(patterns)) = &parser.arena.pats[&pattern] else {
        panic!("expected a pattern alias")
    };
    let patterns = patterns.iter().copied().collect::<Vec<_>>();
    let [left, right, _whole] = patterns.as_slice() else { panic!("expected three alias members") };
    let Pattern::Project(ProjectionPattern(left_name, left)) = &parser.arena.pats[left] else {
        panic!("expected a punned left projection")
    };
    let Pattern::Ann(Ann { tm: left, ty }) = &parser.arena.pats[left] else {
        panic!("expected the left payload to be annotated")
    };
    let Pattern::Var(left) = &parser.arena.pats[left] else {
        panic!("expected a generated left binder")
    };
    let Term::Var(ty) = &parser.arena.terms[ty] else { panic!("expected a variable annotation") };
    let Pattern::Project(ProjectionPattern(right_name, right)) = &parser.arena.pats[right] else {
        panic!("expected a punned right projection")
    };
    let Pattern::Var(right) = &parser.arena.pats[right] else {
        panic!("expected a generated right binder")
    };

    assert_eq!(left_name.plain(), "left");
    assert_eq!(parser.arena.defs[left].plain(), "left");
    assert_eq!(ty.plain(), "Int");
    assert_eq!(right_name.plain(), "Right");
    assert_eq!(parser.arena.defs[right].plain(), "Right");
}

#[test]
fn parses_chained_field_projection_patterns_right_associatively() {
    let source = "(/outer = /inner = payload)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Paren(Paren(patterns)) = &parser.arena.pats[&pattern] else {
        panic!("expected a parenthesized projection pattern")
    };
    let [pattern] = patterns.as_slice() else { panic!("expected one pattern") };
    let Pattern::Project(ProjectionPattern(outer, inner)) = &parser.arena.pats[pattern] else {
        panic!("expected an outer projection pattern")
    };
    let Pattern::Project(ProjectionPattern(inner_name, payload)) = &parser.arena.pats[inner] else {
        panic!("expected an inner projection pattern")
    };

    assert_eq!(outer.plain(), "outer");
    assert_eq!(inner_name.plain(), "inner");
    assert!(matches!(parser.arena.pats[payload], Pattern::Var(_)));
}

#[test]
fn parses_named_pattern_payload_annotation() {
    let source = "(#name = payload : _)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Paren(Paren(fields)) = &parser.arena.pats[&pattern] else {
        panic!("expected a parenthesized named tuple pattern")
    };
    let [field] = fields.as_slice() else { panic!("expected one named field") };
    let Pattern::Named(Named(name, body)) = &parser.arena.pats[field] else {
        panic!("expected a named pattern")
    };
    let Pattern::Ann(Ann { tm, ty }) = &parser.arena.pats[body] else {
        panic!("expected the field payload to be annotated")
    };
    let Pattern::Var(payload) = &parser.arena.pats[tm] else {
        panic!("expected a variable payload")
    };

    assert_eq!(name.plain(), "name");
    assert_eq!(parser.arena.defs[payload].plain(), "payload");
    assert!(matches!(parser.arena.terms[ty], Term::Hole(Hole)));
}

#[test]
fn parses_punned_named_patterns_and_payload_annotations() {
    let source = "(= left : Int, middle, = right)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Paren(Paren(fields)) = &parser.arena.pats[&pattern] else {
        panic!("expected a parenthesized mixed tuple pattern")
    };
    let [left, middle, right] = fields.as_slice() else {
        panic!("expected three tuple pattern components")
    };

    let Pattern::Named(Named(left_name, left)) = &parser.arena.pats[left] else {
        panic!("expected a punned left pattern")
    };
    let Pattern::Ann(Ann { tm: left, ty }) = &parser.arena.pats[left] else {
        panic!("expected the left payload to be annotated")
    };
    let Pattern::Var(left) = &parser.arena.pats[left] else {
        panic!("expected the left payload to be a variable pattern")
    };
    let Term::Var(ty) = &parser.arena.terms[ty] else { panic!("expected a variable annotation") };
    let Pattern::Var(middle) = &parser.arena.pats[middle] else {
        panic!("expected an unnamed middle pattern")
    };
    let Pattern::Named(Named(right_name, right)) = &parser.arena.pats[right] else {
        panic!("expected a punned right pattern")
    };
    let Pattern::Var(right) = &parser.arena.pats[right] else {
        panic!("expected the right payload to be a variable pattern")
    };

    assert_eq!(left_name.plain(), "left");
    assert_eq!(parser.arena.defs[left].plain(), "left");
    assert_eq!(ty.plain(), "Int");
    assert_eq!(parser.arena.defs[middle].plain(), "middle");
    assert_eq!(right_name.plain(), "right");
    assert_eq!(parser.arena.defs[right].plain(), "right");
}

#[test]
fn parses_chained_named_patterns() {
    let source = "(#outer = #inner = payload)";
    let mut parser = Parser::new();
    let pattern = BoundPattern::parse(source, &mut parser);

    let Pattern::Paren(Paren(fields)) = &parser.arena.pats[&pattern] else {
        panic!("expected a parenthesized named tuple pattern")
    };
    let [field] = fields.as_slice() else { panic!("expected one named field") };
    let Pattern::Named(Named(outer, body)) = &parser.arena.pats[field] else {
        panic!("expected an outer named pattern")
    };
    let Pattern::Named(Named(inner, body)) = &parser.arena.pats[body] else {
        panic!("expected an inner named pattern")
    };
    let Pattern::Var(payload) = &parser.arena.pats[body] else {
        panic!("expected a variable payload")
    };

    assert_eq!(outer.plain(), "outer");
    assert_eq!(inner.plain(), "inner");
    assert_eq!(parser.arena.defs[payload].plain(), "payload");
}

#[test]
fn parses_chained_named_projection() {
    let source = "rectangle/top_left/x";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Proj(Proj(inner, x)) = &parser.arena.terms[&term] else {
        panic!("expected an outer named projection")
    };
    let Term::Proj(Proj(receiver, top_left)) = &parser.arena.terms[inner] else {
        panic!("expected an inner named projection")
    };
    let Term::Var(rectangle) = &parser.arena.terms[receiver] else {
        panic!("expected a variable projection receiver")
    };

    assert_eq!(rectangle.plain(), "rectangle");
    assert_eq!(top_left.plain(), "top_left");
    assert_eq!(x.plain(), "x");
}

#[test]
fn named_projection_binds_tighter_than_application() {
    let source = "service/inspect rectangle/top_left";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::App(Appli(items)) = &parser.arena.terms[&term] else {
        panic!("expected an application")
    };
    let [function, argument] = items.as_slice() else { panic!("expected a binary application") };
    let Term::Proj(Proj(function, function_field)) = &parser.arena.terms[function] else {
        panic!("expected the application function to be a projection")
    };
    let Term::Var(function) = &parser.arena.terms[function] else {
        panic!("expected a variable function receiver")
    };
    let Term::Proj(Proj(receiver, field)) = &parser.arena.terms[argument] else {
        panic!("expected the application argument to be a projection")
    };
    let Term::Var(receiver) = &parser.arena.terms[receiver] else {
        panic!("expected a variable projection receiver")
    };

    assert_eq!(function.plain(), "service");
    assert_eq!(function_field.plain(), "inspect");
    assert_eq!(receiver.plain(), "rectangle");
    assert_eq!(field.plain(), "top_left");
}

#[test]
fn named_projection_binds_tighter_than_undelimited_prefix_forms() {
    let force_source = "! package/action argument";
    let mut force_parser = Parser::new();
    let force =
        StrictParser::source(force_source, &mut force_parser).map(|unit| unit.root).unwrap();

    let Term::App(Appli(force_application)) = &force_parser.arena.terms[&force] else {
        panic!("expected forcing to bind tighter than application")
    };
    let [function, argument] = force_application.as_slice() else {
        panic!("expected a binary application")
    };
    let Term::Force(Force(projected)) = &force_parser.arena.terms[function] else {
        panic!("expected the projected operation to be forced")
    };
    let Term::Proj(Proj(receiver, field)) = &force_parser.arena.terms[projected] else {
        panic!("expected force to consume a projection")
    };
    assert!(matches!(force_parser.arena.terms[receiver], Term::Var(_)));
    assert_eq!(field.plain(), "action");
    assert!(matches!(force_parser.arena.terms[argument], Term::Var(_)));

    let return_source = "ret package/value";
    let mut return_parser = Parser::new();
    let returned =
        StrictParser::source(return_source, &mut return_parser).map(|unit| unit.root).unwrap();

    let Term::Ret(Return(projected)) = &return_parser.arena.terms[&returned] else {
        panic!("expected a return")
    };
    let Term::Proj(Proj(receiver, field)) = &return_parser.arena.terms[projected] else {
        panic!("expected return to consume a projection")
    };
    assert!(matches!(return_parser.arena.terms[receiver], Term::Var(_)));
    assert_eq!(field.plain(), "value");

    let constructor_source = "+Some package/value";
    let mut constructor_parser = Parser::new();
    let constructed = StrictParser::source(constructor_source, &mut constructor_parser)
        .map(|unit| unit.root)
        .unwrap();

    let Term::Ctor(Ctor(name, projected)) = &constructor_parser.arena.terms[&constructed] else {
        panic!("expected a constructor")
    };
    let Term::Proj(Proj(receiver, field)) = &constructor_parser.arena.terms[projected] else {
        panic!("expected constructor introduction to consume a projection")
    };
    assert_eq!(name, "+Some");
    assert!(matches!(constructor_parser.arena.terms[receiver], Term::Var(_)));
    assert_eq!(field.plain(), "value");
}

#[test]
fn parses_chained_dot_elimination() {
    let source = "rectangle .top_left .x";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();

    let Term::Dtor(Dtor(inner, x)) = &parser.arena.terms[&term] else {
        panic!("expected an outer dot elimination")
    };
    let Term::Dtor(Dtor(_, top_left)) = &parser.arena.terms[inner] else {
        panic!("expected an inner dot elimination")
    };

    assert_eq!(top_left.plain(), "top_left");
    assert_eq!(x.plain(), "x");
}

#[test]
fn default_parser_skips_format_prefixes_while_formatting_parser_retains_them() {
    let source = "exists @[builtin(os)] (OS : CType) . data | +C : Int end";

    let mut plain = Parser::new();
    StrictParser::source(source, &mut plain).unwrap();
    assert!(plain.format_prefixes().is_none());

    let mut formatting = Parser::for_formatting();
    StrictParser::source(source, &mut formatting).unwrap();
    let prefixes = formatting.format_prefixes().expect("formatting parser retains prefixes");
    assert!(!prefixes.arms.is_empty());
    assert!(!prefixes.existentials.is_empty());
    assert!(!prefixes.metadata.is_empty());
}

#[test]
fn ordinary_comments_without_text_blocks_do_not_allocate_text_blocks() {
    let source = "-- line comment\n/- nested /- block -/ -/\nret ()\n";
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();
    assert_eq!(parser.arena.text_blocks.iter().count(), 0);
    assert!(unit.unattached_text(&parser.arena, &parser.spans).is_empty());
}

#[test]
fn text_block_attachment_stops_at_blank_lines_comments_arms_and_eof() {
    let source = concat!(
        "(\n",
        "  --| Attached\n",
        "  @[doc] _,\n",
        "  --| Detached blank\n",
        "\n",
        "  @[doc] _,\n",
        "  --| Detached comment\n",
        "  -- barrier\n",
        "  @[doc] _,\n",
        "  data\n",
        "    --| Detached before arm\n",
        "    | +C : @[doc] Int\n",
        "  end\n",
        ")\n",
        "--| Trailing EOF\n",
    );
    let mut parser = Parser::new();
    let unit = StrictParser::source(source, &mut parser).unwrap();

    let docs = unit.documentation(&parser.arena, &parser.spans);
    assert_eq!(docs.len(), 4);
    assert_eq!(docs[0].directive.comment.as_ref().unwrap().text.as_ref(), "Attached");
    assert!(docs[1].directive.comment.is_none());
    assert!(docs[2].directive.comment.is_none());
    assert!(docs[3].directive.comment.is_none());

    let warnings = unit
        .unattached_text(&parser.arena, &parser.spans)
        .iter()
        .map(|warning| source[warning.range.clone()].trim_end().to_owned())
        .collect::<Vec<_>>();
    assert_eq!(
        warnings,
        [
            "--| Detached blank",
            "--| Detached comment",
            "--| Detached before arm",
            "--| Trailing EOF",
        ]
    );
}

#[test]
fn parses_seal_expression_with_existential_signature_and_binder_precedence() {
    let source = "val (x : Int) => seal (= T, x) : exists (= T : VType) . T";
    let mut parser = Parser::new();
    let term = StrictParser::source(source, &mut parser).map(|unit| unit.root).unwrap();
    let Term::ValAbs(Abs(_, body)) = &parser.arena.terms[&term] else {
        panic!("expected a value abstraction")
    };
    let Term::Seal(Seal { tm, ty }) = &parser.arena.terms[body] else {
        panic!("expected `seal` in binder position")
    };
    assert!(matches!(parser.arena.terms[tm], Term::Paren(_)));
    assert!(matches!(parser.arena.terms[ty], Term::Exists(_)));

    let in_let = "let s = seal pkg : exists (T : VType) . T in s";
    let mut parser = Parser::new();
    let term = StrictParser::source(in_let, &mut parser).map(|unit| unit.root).unwrap();
    let Term::ContextBind(ContextBind { binding, .. }) = &parser.arena.terms[&term] else {
        panic!("expected `let` binding")
    };
    assert!(matches!(parser.arena.terms[&binding.bindee], Term::Seal(_)));
}

#[test]
fn extend_product_flattens_chains_without_disturbing_parenthesized_left() {
    let long = (0..200).map(|idx| format!("T{idx}")).collect::<Vec<_>>().join(" * ");
    let mut parser = Parser::new();
    let root = StrictParser::source(&long, &mut parser).unwrap().root;
    let Term::Prod(Prod(components)) = &parser.arena.terms[&root] else {
        panic!("expected flat product");
    };
    assert_eq!(components.len(), 200);

    let mut nested_parser = Parser::new();
    let nested_root = StrictParser::source("(A * B) * C", &mut nested_parser).unwrap().root;
    let Term::Prod(Prod(outer)) = &nested_parser.arena.terms[&nested_root] else {
        panic!("expected outer product");
    };
    assert_eq!(outer.len(), 2);
    let Term::Paren(Paren(inner_terms)) = &nested_parser.arena.terms[&outer[0]] else {
        panic!("expected parenthesized left component to stay nested");
    };
    assert_eq!(inner_terms.len(), 1);
    assert!(matches!(nested_parser.arena.terms[&inner_terms[0]], Term::Prod(_)));
}

pub(super) fn only_error<E>(errors: crate::diagnostic::Diagnostics<E>) -> E {
    assert_eq!(errors.len(), 1);
    errors.into_iter().next().unwrap()
}
