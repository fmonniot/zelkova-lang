use super::support::*;
use zelkova_syntax::parser::*;

// Let's simplify how we build module for our type tests
fn module_custom_type(tpe: UnionType) -> Module {
    Module {
        name: name("Main"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![tpe],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![],
        failed: vec![],
    }
}

fn module_function_type(tpe: Type) -> Module {
    module_constrained_function_type("main", None, tpe)
}

fn module_constrained_function_type(
    function: &str,
    context: Option<Vec<Type>>,
    tpe: Type,
) -> Module {
    Module {
        name: name("Main"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        aliases: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: function.into(),
            tpe: Some(tpe),
            context: context.map(|constraints| Context {
                constraints,
                span: no_span(),
            }),
            marked_unsafe: false,
            bindings: vec![],
            positions: Positions {
                annotation: Some(0),
                bindings: vec![],
                placement: Placement::default(),
            },
            spans: no_span().into(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
        }],
        failed: vec![],
    }
}

// TODO At the moment we only have positive cases, we really
// need to test the invalid cases (they are a lot of them
// not covered !)

test_parse_ok!(
    custom_types_simple_union,
    r#"
    module Main exposing (..)

    type UserStatus = Regular | Visitor
    "#,
    module_custom_type(UnionType {
        span: no_span(),
        name: name("UserStatus"),
        type_arguments: vec![],
        variants: vec![
            type_unqualified(name("Regular")),
            type_unqualified(name("Visitor")),
        ],
    })
);

test_parse_ok!(
    custom_types_product_union,
    r#"
    module Main exposing (..)

    type User
        = Regular String Int
        | Visitor String
        | Anonymous
    "#,
    module_custom_type(UnionType {
        span: no_span(),
        name: name("User"),
        type_arguments: vec![],
        variants: vec![
            type_unqualified_with(
                name("Regular"),
                vec![
                    type_unqualified(name("String")),
                    type_unqualified(name("Int")),
                ],
            ),
            type_unqualified_with(name("Visitor"), vec![type_unqualified(name("String"))],),
            type_unqualified(name("Anonymous")),
        ],
    })
);

test_parse_ok!(
    custom_types_generic_union,
    r#"
    module Main exposing (..)

    type Maybe a
        = Just a
        | Nothing
    "#,
    module_custom_type(UnionType {
        span: no_span(),
        name: name("Maybe"),
        type_arguments: vec![name("a")],
        variants: vec![
            type_unqualified_with(name("Just"), vec![type_variable(name("a"))]),
            type_unqualified(name("Nothing")),
        ],
    })
);

/* TODO Once we have support for records
    type Msg = ReceivedMessage { user : User, message : String }
*/

test_parse_ok!(
    custom_types_simple_product,
    r#"
    module Main exposing (..)

    type Product = Product Int String
    "#,
    module_custom_type(UnionType {
        span: no_span(),
        name: name("Product"),
        type_arguments: vec![],
        variants: vec![type_unqualified_with(
            name("Product"),
            vec![
                type_unqualified(name("Int")),
                type_unqualified(name("String")),
            ]
        ),],
    })
);

test_parse_ok!(
    type_annotation_constant,
    r#"
    module Main exposing (..)

    main : Int
    "#,
    module_function_type(type_unqualified("Int".into()))
);

test_parse_ok!(
    type_annotation_function,
    r#"
    module Main exposing (..)

    main : String -> Int
    "#,
    module_function_type(type_arrow(
        type_unqualified("String".into()),
        type_unqualified("Int".into()),
    ))
);

test_parse_ok!(
    type_annotation_tuple_function,
    r#"
    module Main exposing (..)

    main : (a -> b, b -> c) -> a
    "#,
    module_function_type(type_arrow(
        type_tuple2(
            type_arrow(type_variable("a".into()), type_variable("b".into()),),
            type_arrow(type_variable("b".into()), type_variable("c".into()),),
        ),
        type_variable("a".into()),
    ))
);

test_parse_ok!(
    type_annotation_higher_function,
    r#"
    module Main exposing (..)

    main : (String -> Int) -> String -> Int
    "#,
    module_function_type(type_arrow(
        type_arrow(
            type_unqualified("String".into()),
            type_unqualified("Int".into()),
        ),
        type_arrow(
            type_unqualified("String".into()),
            type_unqualified("Int".into()),
        ),
    ))
);

test_parse_ok!(
    type_annotation_higher_two_function,
    r#"
    module Main exposing (..)

    main : (String -> Int) -> (Int -> String) -> Int
    "#,
    module_function_type(type_arrow(
        type_arrow(
            type_unqualified("String".into()),
            type_unqualified("Int".into()),
        ),
        type_arrow(
            type_arrow(
                type_unqualified("Int".into()),
                type_unqualified("String".into()),
            ),
            type_unqualified("Int".into()),
        ),
    ))
);

test_parse_ok!(
    type_annotation_polymorphic_function,
    r#"
    module Main exposing (..)

    main : a -> Maybe a -> a
    "#,
    module_function_type(type_arrow(
        type_variable(name("a")),
        type_arrow(
            type_unqualified_with(name("Maybe"), vec![type_variable(name("a"))]),
            type_variable(name("a")),
        ),
    ))
);

// A parenthesised type is an argument like any other (`LANG-9`). Each of the tests
// below is a syntax error when `AtomicType` has no parenthesised alternative: they
// were mutation-checked by restoring the grammar's previous shape — the three
// parenthesised productions in `Type`, none in `AtomicType` — and every one of them
// went red with an `UnexpectedToken` at the `(`.

test_parse_ok!(
    type_annotation_nested_application,
    r#"
    module Main exposing (..)

    main : Maybe (Maybe Int)
    "#,
    module_function_type(type_unqualified_with(
        name("Maybe"),
        vec![type_unqualified_with(
            name("Maybe"),
            vec![type_unqualified(name("Int"))],
        )],
    ))
);

test_parse_ok!(
    type_annotation_function_argument,
    r#"
    module Main exposing (..)

    main : Box (Int -> Int)
    "#,
    module_function_type(type_unqualified_with(
        name("Box"),
        vec![type_arrow(
            type_unqualified(name("Int")),
            type_unqualified(name("Int")),
        )],
    ))
);

test_parse_ok!(
    type_annotation_tuple_argument,
    r#"
    module Main exposing (..)

    main : Maybe (Int, Char)
    "#,
    module_function_type(type_unqualified_with(
        name("Maybe"),
        vec![type_tuple2(
            type_unqualified(name("Int")),
            type_unqualified(name("Char")),
        )],
    ))
);

// Nesting has no depth limit, and an application whose last argument is
// parenthesised is still an ordinary left operand of an arrow.
test_parse_ok!(
    type_annotation_deeply_nested_application_then_arrow,
    r#"
    module Main exposing (..)

    main : Result e (Maybe (Maybe a)) -> a
    "#,
    module_function_type(type_arrow(
        type_unqualified_with(
            name("Result"),
            vec![
                type_variable(name("e")),
                type_unqualified_with(
                    name("Maybe"),
                    vec![type_unqualified_with(
                        name("Maybe"),
                        vec![type_variable(name("a"))],
                    )],
                ),
            ],
        ),
        type_variable(name("a")),
    ))
);

test_parse_ok!(
    custom_types_recursive_variant,
    r#"
    module Main exposing (..)

    type Tree a
        = Node (Tree a) (Tree a)
        | Leaf a
    "#,
    module_custom_type(UnionType {
        span: no_span(),
        name: name("Tree"),
        type_arguments: vec![name("a")],
        variants: vec![
            type_unqualified_with(
                name("Node"),
                vec![
                    type_unqualified_with(name("Tree"), vec![type_variable(name("a"))]),
                    type_unqualified_with(name("Tree"), vec![type_variable(name("a"))]),
                ],
            ),
            type_unqualified_with(name("Leaf"), vec![type_variable(name("a"))]),
        ],
    })
);

// Constraint contexts (`Class a =>`)
//
// The context is carried beside the annotation's type on `FunType::context`, as a
// list of types; nothing here checks that each is shaped like a constraint, which
// is canonicalization's job. Every unconstrained annotation above pins the other
// half: `module_function_type` expects `context: None`.
//
// Verified to fail by making `ConstrainedType`'s `=>` alternative return
// `(None, t)`: both tests then see `context: None`. Deleting that alternative
// instead turns both into an `UnexpectedToken` at `=>`. And by making
// `Context::from_type` keep a tuple whole: the list test then sees one element.

test_parse_ok!(
    type_annotation_single_constraint,
    r#"
    module Main exposing (..)

    min : Comparable a => a -> a -> a
    "#,
    module_constrained_function_type(
        "min",
        Some(vec![type_unqualified_with(
            name("Comparable"),
            vec![type_variable(name("a"))],
        )]),
        type_arrow(
            type_variable(name("a")),
            type_arrow(type_variable(name("a")), type_variable(name("a"))),
        ),
    )
);

test_parse_ok!(
    type_annotation_constraint_list,
    r#"
    module Main exposing (..)

    lookup : (Comparable k, Eq v) => k -> v -> Bool
    "#,
    module_constrained_function_type(
        "lookup",
        Some(vec![
            type_unqualified_with(name("Comparable"), vec![type_variable(name("k"))]),
            type_unqualified_with(name("Eq"), vec![type_variable(name("v"))]),
        ]),
        type_arrow(
            type_variable(name("k")),
            type_arrow(type_variable(name("v")), type_unqualified(name("Bool"))),
        ),
    )
);

/// A context holds any number of constraints: four and five reach
/// `FunType::context` as four and five elements, each spanned at its own text, and
/// the context spanned from its `(` to its `)`.
///
/// Verified to fail by deleting `ConstrainedType`'s four-or-more production: both
/// annotations are then an `UnexpectedToken` at the fourth `,` and `parse` fails.
#[test]
fn a_context_of_four_or_five_constraints_is_a_list() {
    use codespan_reporting::files::SimpleFile;

    let source = indoc::indoc! {r#"
    module Main exposing (..)

    four : (Eq a, Eq b, Eq c, Eq d) => a -> b -> c -> d -> Bool

    five : (Eq e, Eq f, Eq g, Eq h, Show i) => e -> f -> g -> h -> i -> Bool
    "#}
    .to_string();
    let file = SimpleFile::new(
        "a_context_of_four_or_five_constraints_is_a_list".to_owned(),
        source.clone(),
    );
    let module = parse(&file).expect("a context of four or five constraints parses");

    let range_of = |needle: &str| {
        let start = source.find(needle).expect("source contains the needle");
        start..start + needle.len()
    };

    for (function, list, written) in [
        (
            "four",
            "(Eq a, Eq b, Eq c, Eq d)",
            vec!["Eq a", "Eq b", "Eq c", "Eq d"],
        ),
        (
            "five",
            "(Eq e, Eq f, Eq g, Eq h, Show i)",
            vec!["Eq e", "Eq f", "Eq g", "Eq h", "Show i"],
        ),
    ] {
        let context = module
            .functions
            .iter()
            .find(|f| f.name.as_str() == function)
            .and_then(|f| f.context.as_ref())
            .unwrap_or_else(|| panic!("`{}` has a context", function));

        assert_eq!(context.span.to_range(), Some(range_of(list)));
        assert_eq!(context.constraints.len(), written.len());

        for (constraint, text) in context.constraints.iter().zip(written) {
            let (class, variable) = text.split_once(' ').unwrap();
            assert_eq!(
                *constraint,
                type_unqualified_with(name(class), vec![type_variable(name(variable))])
            );
            assert_eq!(constraint.span.to_range(), Some(range_of(text)));
        }
    }
}

/// Parse `source` and return the union types it declares.
fn unions_of(source: &str) -> Vec<UnionType> {
    use codespan_reporting::files::SimpleFile;

    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    match parse(&file) {
        Ok(module) => module.types,
        Err(err) => panic!("expected `{}` to parse, got {:?}", source, err),
    }
}

/// Parse `source`, which must be rejected with `UnexpectedToken`, and return the token it
/// blames, the tokens it expected, and the byte range of the diagnostic's primary label.
fn unexpected_token(
    source: &str,
) -> (
    zelkova_syntax::parser::tokenizer::Token,
    Vec<String>,
    std::ops::Range<usize>,
) {
    use codespan_reporting::files::SimpleFile;

    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let err = match parse(&file) {
        Ok(module) => panic!("expected `{}` to be rejected, got {:?}", source, module),
        Err(err) => err,
    };
    let range = err
        .diagnostic(())
        .labels
        .first()
        .expect("the diagnostic has a primary label")
        .range
        .clone();
    match err {
        Error::UnexpectedToken {
            token, expected, ..
        } => (token.value, expected, range),
        other => panic!("expected `UnexpectedToken`, got {:?}", other),
    }
}

/// `LANG-10`: a variant list has one or more variants with `|` only between them, so a
/// single variant and a `|`-separated pair both parse, to exactly the variants written.
///
/// Mutation-checked by dropping `rest` from the `Union` production's variants: the pair
/// then has one variant and this goes red.
#[test]
fn a_variant_list_of_one_or_more_variants_parses() {
    let one = unions_of("module Main exposing (..)\n\ntype D = X\n");
    assert_eq!(one.len(), 1);
    assert_eq!(one[0].variants, vec![type_unqualified(name("X"))]);

    let two = unions_of("module Main exposing (..)\n\ntype C = X | Y\n");
    assert_eq!(two.len(), 1);
    assert_eq!(
        two[0].variants,
        vec![type_unqualified(name("X")), type_unqualified(name("Y"))]
    );

    let leading_separator_layout = unions_of("module Main exposing (..)\n\ntype C\n  = X\n  | Y\n");
    assert_eq!(leading_separator_layout[0].variants.len(), 2);
}

/// `LANG-10`: a `|` after the last variant is a syntax error, whether the declaration is
/// the last in the file or another follows. The parser wants a variant after the `|`, and
/// the layout pass ends the declaration at the next declaration's first token — or at the
/// end of the file — so that is where the zero-width label sits.
///
/// Mutation-checked by restoring the old `Pipe<Type>` production: all three sources then
/// parse and `unexpected_token` panics.
#[test]
fn a_trailing_pipe_is_rejected() {
    use zelkova_syntax::parser::tokenizer::Token;

    for source in [
        "module Main exposing (..)\n\ntype B = X |\n",
        "module Main exposing (..)\n\ntype B\n  = X\n  |\n",
        "module Main exposing (..)\n\ntype B\n  = X\n  | Y\n  |\n\nf = 1\n",
    ] {
        let (token, expected, range) = unexpected_token(source);
        assert_eq!(token, Token::CloseBlock, "{}", source);
        assert!(
            expected.iter().any(|e| e == "up_ident"),
            "a variant was expected after the `|`: {:?}",
            expected
        );
        let end = source.find("f = 1").unwrap_or(source.len());
        assert_eq!(range, end..end, "{}", source);
    }
}

/// `LANG-10`: a `type` declaration with nothing after its `=` is a syntax error, rather
/// than a type with no constructors.
///
/// Mutation-checked by restoring the old `Pipe<Type>` production: both sources then parse
/// to a union with no variants.
#[test]
fn a_type_with_no_variants_is_rejected() {
    use zelkova_syntax::parser::tokenizer::Token;

    for source in [
        "module Main exposing (..)\n\ntype T =\n",
        "module Main exposing (..)\n\ntype T\n  =\n\nf = 1\n",
    ] {
        let (token, expected, range) = unexpected_token(source);
        assert_eq!(token, Token::CloseBlock, "{}", source);
        assert!(
            expected.iter().any(|e| e == "up_ident"),
            "a variant was expected after the `=`: {:?}",
            expected
        );
        let end = source.find("f = 1").unwrap_or(source.len());
        assert_eq!(range, end..end, "{}", source);
    }
}

/// A `|` before the first variant is rejected on the `|` itself.
///
/// Mutation-checked by allowing a leading `|` (`("|")? <first: Type>`): the source then
/// parses and `unexpected_token` panics.
#[test]
fn a_leading_pipe_is_rejected_on_the_pipe() {
    use zelkova_syntax::parser::tokenizer::Token;

    let source = "module Main exposing (..)\n\ntype B\n  = | X\n";
    let (token, _, range) = unexpected_token(source);
    assert_eq!(token, Token::Pipe);
    let pipe = source.find("| X").unwrap();
    assert_eq!(range, pipe..pipe + 1);
}

/// Every syntax error of `body`, once it has a module header: its message, and the source
/// from its primary label to the end of that line.
fn rejections(body: &str) -> Vec<(String, String)> {
    use codespan_reporting::files::SimpleFile;

    let source = format!("module Main exposing (..)\n\n{body}");
    let file = SimpleFile::new("test".to_owned(), source.clone());
    parse_recovering(&file)
        .failures
        .iter()
        .map(|failure| {
            let diagnostic = failure.error.diagnostic(());
            let from = &source[diagnostic.labels[0].range.start..];
            let line = from.lines().next().unwrap_or_default();
            (diagnostic.message, line.to_owned())
        })
        .collect()
}

/// Assert that `body` has one syntax error, `message`, on the source `at` ends its line with.
fn assert_rejection(body: &str, message: &str, at: &str) {
    assert_eq!(
        rejections(body),
        vec![(message.to_owned(), at.to_owned())],
        "{body}"
    );
}

/// `ERR-21`: four or more types in parentheses with no `=>` after them are one error, on
/// the `,` before the fourth, wherever a context could have stood, and nothing after them
/// is read first.
///
/// Mutation-checked by deleting `ConstrainedType`'s `UnfollowedList` alternative: each is
/// then an unexpected token after the `)`. Moving the `AfterList?` beside
/// `UnfollowedList` to the end of it turns the case with a second long tuple red, and
/// deleting an alternative of `AfterList` the case where that token follows.
#[test]
fn a_long_tuple_type_where_a_context_could_stand_is_one_error_on_its_fourth_comma() {
    let four = "a tuple has two or three elements, this one has 4";

    for (body, at) in [
        ("f : (Int, Int, Int, Int)", ", Int)"),
        ("f : (Int, Int, Int, Int) Int\n", ", Int) Int"),
        ("f : (Int, Int, Int, Int)\n  -> Int\n", ", Int)"),
        ("f : (Int, Int, Int, Int) ->\n", ", Int) ->"),
        (
            "f : (Int, Int, Int, Int) -> (Int, Int, Int, Char)\n",
            ", Int) -> (Int, Int, Int, Char)",
        ),
        ("f : (Int, Int, Int, Int) -> 3\n", ", Int) -> 3"),
        ("f : (Int, Int, Int, Int) = 1\n", ", Int) = 1"),
        ("f : (Int, Int, Int, Int), Int\n", ", Int), Int"),
        ("f : (Int, Int, Int, Int)) -> Int\n", ", Int)) -> Int"),
        ("f : (Int, Int, Int, Int) | Int\n", ", Int) | Int"),
        (
            "f =\n  let\n    k : (Int, Int, Int, Int)\n    k = 1\n  in\n  k\n",
            ", Int)",
        ),
        (
            "class Foo a where\n  x : (Int, Int, Int, Int)\n  y : Int\n",
            ", Int)",
        ),
        ("class (A, B, C, D) where\n  y : Int\n", ", D) where"),
        ("instance (A, B, C, D) where\n  derived\n", ", D) where"),
        // One entry that is no constraint settles it.
        ("f : (Eq a, Eq b, Eq c, Int) -> Int\n", ", Int) -> Int"),
    ] {
        assert_rejection(body, four, at);
    }

    assert_rejection(
        "f : (Int, Int, Int, Int, Int) -> Int\n",
        "a tuple has two or three elements, this one has 5",
        ", Int, Int) -> Int",
    );
}

/// `ERR-21`: where no context can stand, a tuple type is rejected at the fourth element's
/// `,` as an unexpected token.
///
/// Mutation-checked by adding the `Type` alternative
/// `QualTypeIdent "(" Type "," Type "," Type "," Type ")"`, with which the constructor's
/// argument parses.
#[test]
fn a_long_tuple_type_where_no_context_can_stand_is_an_unexpected_comma() {
    for body in [
        "type U = U (Int, Int, Int, Int)\n",
        "type alias V = (Int, Int, Int, Int)\n",
        "f : Int -> (Int, Int, Int, Int)\n",
    ] {
        assert_rejection(body, "unexpected token: `,`", ", Int)");
    }
}

/// `ERR-21`: when every entry reads as a constraint, the list may be a context with its
/// `=>` forgotten or a tuple type, and the message does not pick one. With the `=>`, it
/// parses.
///
/// Mutation-checked by building every `Error::LongTypeList` with `maybe_constraints: false`.
#[test]
fn a_long_list_of_constraints_with_no_arrow_is_not_called_a_tuple() {
    let message = "a list of 4 is too long for a tuple, and no `=>` follows it";

    for (body, at) in [
        ("f : (Eq a, Eq b, Eq c, Eq d) a -> b\n", ", Eq d) a -> b"),
        ("f : (Eq a, Eq b, Eq c, Eq d) -> b\n", ", Eq d) -> b"),
        ("f : (Maybe a, Maybe b, Maybe c, Maybe d)\n", ", Maybe d)"),
        (
            "instance (Eq a, Eq b, Eq c, Eq d) Eq (F a) where\n  derived\n",
            ", Eq d) Eq (F a) where",
        ),
    ] {
        assert_rejection(body, message, at);
    }

    assert_eq!(
        rejections("f : (Eq a, Eq b, Eq c, Eq d) => a -> b\n"),
        vec![]
    );
}

/// `ERR-21`: a syntax error inside a long run is reported as what it is, and one in another
/// declaration is reported beside the long tuple's.
///
/// Mutation-checked by making `Error::from` turn every unexpected token into an
/// `Error::LongTypeList`.
#[test]
fn a_long_tuple_type_hides_no_other_syntax_error() {
    assert_rejection(
        "f : (Int, Int, Int, 3, Int) -> Int\n",
        "unexpected token: `3`",
        "3, Int) -> Int",
    );
    assert_rejection(
        "f : (Int, Int, Int, Int\nf = 1\n",
        "unexpected token: the end of the block",
        "f = 1",
    );

    assert_eq!(
        rejections("f : (Int, Int, Int, Int)\nf = 1\n\ng = 1 }\n"),
        vec![
            (
                "a tuple has two or three elements, this one has 4".to_owned(),
                ", Int)".to_owned()
            ),
            ("unexpected token: `}`".to_owned(), "}".to_owned()),
        ]
    );
}
