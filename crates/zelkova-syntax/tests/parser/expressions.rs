use super::support::*;
use zelkova_syntax::parser::*;
use zelkova_syntax::tuple::Tuple;

fn module(body: Expression) -> Module {
    Module {
        name: name("Main"),
        binding_foreign: false,
        exposing: Exposing::Open,
        exposing_span: no_span(),
        imports: vec![],
        infixes: vec![],
        types: vec![],
        classes: vec![],
        instances: vec![],
        functions: vec![Function {
            name: name("main"),
            tpe: None,
            context: None,
            marked_unsafe: false,
            bindings: vec![Match {
                patterns: vec![],
                body,
                span: no_span(),
            }],
            span: no_span(),
            annotation_span: no_span(),
        }],
        failed: vec![],
    }
}

test_parse_ok!(
    constant,
    r#"
    module Main exposing (..)

    main = 42
    "#,
    module(expr_lit(Literal::Int(42)))
);

test_parse_ok!(
    single_variable,
    r#"
    module Main exposing (..)

    main = myvar
    "#,
    module(expr_var(name("myvar")))
);

test_parse_ok!(
    function_application,
    r#"
    module Main exposing (..)

    main = map myfunction 2
    "#,
    module(expr_app(
        Box::new(expr_app(
            Box::new(expr_var("map".into())),
            Box::new(expr_var("myfunction".into())),
        )),
        Box::new(expr_lit(Literal::Int(2))),
    ))
);

test_parse_ok!(
    function_application_parenthesis,
    r#"
    module Main exposing (..)

    main = map (myfunction 2)
    "#,
    module(expr_app(
        Box::new(expr_var("map".into())),
        Box::new(expr_app(
            Box::new(expr_var("myfunction".into())),
            Box::new(expr_lit(Literal::Int(2))),
        )),
    ))
);

// The grammar has no operator table (an operator's `infix` declaration may
// live in another module), so `2 + 3` parses to a flat `InfixChain` rather
// than a nested `Application` — canonicalization re-associates it once the
// infix environment is in hand. See `ExpressionKind::InfixChain` and
// `canonical::reassociate_infix_chain`.
test_parse_ok!(
    operator_application,
    r#"
    module Main exposing (..)

    main = 2 + 3
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(2))),
        vec![(name("+"), expr_lit(Literal::Int(3)))],
    ))
);

test_parse_ok!(
    operator_application_chain,
    r#"
    module Main exposing (..)

    main = 2 + 3 * 4
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(2))),
        vec![
            (name("+"), expr_lit(Literal::Int(3))),
            (name("*"), expr_lit(Literal::Int(4))),
        ],
    ))
);

// An operator in parentheses is an expression of its own, and applies like any other
// atomic expression.
test_parse_ok!(
    operator_as_a_value,
    r#"
    module Main exposing (..)

    main = (+)
    "#,
    module(expr_operator(name("+")))
);

test_parse_ok!(
    operator_as_a_function_applied,
    r#"
    module Main exposing (..)

    main = (+) 1 2
    "#,
    module(expr_app(
        Box::new(expr_app(
            Box::new(expr_operator(name("+"))),
            Box::new(expr_lit(Literal::Int(1))),
        )),
        Box::new(expr_lit(Literal::Int(2))),
    ))
);

// `-` is an operator and the head of a prefix negation. After `(-` the token that
// follows decides: `)` is the subtraction function, anything else starts a negation.
test_parse_ok!(
    parenthesised_minus_is_the_subtraction_function,
    r#"
    module Main exposing (..)

    main = (-)
    "#,
    module(expr_operator(name("-")))
);

// A grouped negation is a grouping around the negation `0 - x`, which the grammar
// writes as a one-operator `InfixChain`, and not an operator node.
test_parse_ok!(
    parenthesised_negation_is_a_grouping,
    r#"
    module Main exposing (..)

    main = (-x)
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(0))),
        vec![(name("-"), expr_var(name("x")))],
    ))
);

// A negation with space after the `-` is the same negation, and a parenthesised operand
// before an infix `-` is a grouping and not an operator: neither is read as `(` Op `)`.
test_parse_ok!(
    parenthesised_negation_with_a_space_is_a_grouping,
    r#"
    module Main exposing (..)

    main = (- x)
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(0))),
        vec![(name("-"), expr_var(name("x")))],
    ))
);

test_parse_ok!(
    parenthesised_operand_before_infix_minus_is_a_grouping,
    r#"
    module Main exposing (..)

    main = (a) - b
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![(name("-"), expr_var(name("b")))],
    ))
);

test_parse_ok!(
    subtraction_function_applied_and_negation_side_by_side,
    r#"
    module Main exposing (..)

    main = ((-) 1 (-2))
    "#,
    module(expr_app(
        Box::new(expr_app(
            Box::new(expr_operator(name("-"))),
            Box::new(expr_lit(Literal::Int(1))),
        )),
        Box::new(expr_infix_chain(
            Box::new(expr_lit(Literal::Int(0))),
            vec![(name("-"), expr_lit(Literal::Int(2)))],
        )),
    ))
);

// Every operator spelling the tokenizer reads as an `Op` can be named, not only the
// ones the examples above use.
test_parse_ok!(
    longer_operator_as_a_value,
    r#"
    module Main exposing (..)

    main = (<|)
    "#,
    module(expr_operator(name("<|")))
);

/// An operator named as a value spans the parentheses as well as the symbol, which
/// is what a diagnostic about it underlines. `NodeSpan`'s `PartialEq` is blind, so the
/// span is asserted directly.
///
/// Mutation-checked by building the `(` Op `)` production's node with the operator's
/// own span (`@L`/`@R` taken inside the parentheses): the range loses its two
/// parentheses and this goes red.
#[test]
fn operator_span_covers_the_parentheses() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::position::{BytePos, Span};

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main = f (+) (-)
    "#};

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = zelkova_syntax::parser::parse(&file).expect("should parse");

    let at = |needle: &str| {
        let start = source.find(needle).expect("source contains the fragment");
        Some(Span {
            start: BytePos(start as u32),
            end: BytePos((start + needle.len()) as u32),
        })
    };

    let body = &module.functions[0].bindings[0].body;
    let ExpressionKind::Application(applied, minus) = &body.kind else {
        panic!("expected an application, got {:?}", body.kind);
    };
    let ExpressionKind::Application(_, plus) = &applied.kind else {
        panic!("expected an application, got {:?}", applied.kind);
    };

    assert!(matches!(&plus.kind, ExpressionKind::Operator(op) if op.as_str() == "+"));
    assert_eq!(plus.span.span(), at("(+)"));
    assert!(matches!(&minus.kind, ExpressionKind::Operator(op) if op.as_str() == "-"));
    assert_eq!(minus.span.span(), at("(-)"));
}

test_parse_ok!(
    tuple_declaration,
    r#"
    module Main exposing (..)

    main = (2, 3)
    "#,
    module(expr_tuple(Tuple::two(
        expr_lit(Literal::Int(2)),
        expr_lit(Literal::Int(3)),
    )))
);

test_parse_ok!(
    simple_if,
    r#"
    module Main exposing (..)

    main = if True then 2 else 3
    "#,
    module(expr_if(
        Box::new(expr_ctor(name("True"))),
        Box::new(expr_lit(Literal::Int(2))),
        Box::new(expr_lit(Literal::Int(3))),
    ))
);

// `BUG-23`: a `case` in the `then` arm of an `if` is closed by its `else`.
// Before the fix, the layout pass never emitted the `CloseBlock`s this needs
// (see `else_closes_case_block_opened_in_a_then_arm` in `layout.rs`'s own
// tests) and this source was rejected with a `LayoutError` on `Else` instead
// of parsing to the `If` node below.
test_parse_ok!(
    case_in_then_arm_closed_by_else,
    r#"
    module Main exposing (..)

    main =
      if v then
        case v of
          On ->
            Off

          Off ->
            On
      else
        On
    "#,
    module(expr_if(
        Box::new(expr_var(name("v"))),
        Box::new(expr_case(
            Box::new(expr_var(name("v"))),
            vec![
                case_branch(pattern_ctor(name("On")), expr_ctor(name("Off"))),
                case_branch(pattern_ctor(name("Off")), expr_ctor(name("On"))),
            ],
        )),
        Box::new(expr_ctor(name("On"))),
    ))
);

// Regression for a review finding on `BUG-23`'s first fix: the mirror shape
// of `case_in_then_arm_closed_by_else` above, where the `if` is nested
// *inside* a `case` branch's body instead of the `case` being nested inside
// the `if`'s `then` arm. The nested `if`'s own `else` must not be mistaken
// for something that closes the enclosing `case`'s branch — see
// `nested_if_else_inside_case_branch_does_not_close_case_block` in
// `layout.rs`'s own tests for the layout-only account of why the first,
// unconditional fix got this wrong.
test_parse_ok!(
    case_branch_with_nested_if_else_not_closed_by_inner_else,
    r#"
    module Main exposing (..)

    main =
      case v of
        On ->
          if w then
            Off
          else
            On

        Off ->
          On
    "#,
    module(expr_case(
        Box::new(expr_var(name("v"))),
        vec![
            case_branch(
                pattern_ctor(name("On")),
                expr_if(
                    Box::new(expr_var(name("w"))),
                    Box::new(expr_ctor(name("Off"))),
                    Box::new(expr_ctor(name("On"))),
                ),
            ),
            case_branch(pattern_ctor(name("Off")), expr_ctor(name("On"))),
        ],
    ))
);

test_parse_ok!(
    if_else_if_else,
    r#"
    module Main exposing (..)

    main = if False then 2 else if True then 3 else 4
    "#,
    module(expr_if(
        Box::new(expr_ctor(name("False"))),
        Box::new(expr_lit(Literal::Int(2))),
        Box::new(expr_if(
            Box::new(expr_ctor(name("True"))),
            Box::new(expr_lit(Literal::Int(3))),
            Box::new(expr_lit(Literal::Int(4))),
        )),
    ))
);

/// The message of the diagnostic `source` is rejected with.
fn rejection_message(source: &str) -> String {
    use codespan_reporting::files::SimpleFile;

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    match parse(&file) {
        Ok(module) => panic!("expected a syntax error, got {:?}", module),
        Err(error @ Error::UnexpectedToken { .. }) => error.diagnostic(()).message,
        Err(other) => panic!("expected an unexpected token, got {:?}", other),
    }
}

/// `ERR-18`: a stray `}` is named as the user wrote it, not as the tokenizer's `RBrace`.
/// Verified to fail by printing `{:?}` of the token in `Error::diagnostic` again.
#[test]
fn stray_close_brace_is_named_as_written() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nf = 1 }\n"),
        "unexpected token: `}`"
    );
}

/// `ERR-18`: a stray `{` after an import, which the grammar rejects, is quoted as written.
/// Verified to fail by changing the `LBrace` arm of `Token`'s `Display`.
#[test]
fn stray_open_brace_is_named_as_written() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nimport Foo {\n"),
        "unexpected token: `{`"
    );
}

/// `ERR-18`: the trailing-comma record `{ a = 1, }` is rejected at its `}`, and the message
/// quotes the `}`. Verified to fail the same way as the stray `}` above.
#[test]
fn trailing_comma_record_is_rejected_at_the_close_brace_as_written() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nf = { a = 1, }\n"),
        "unexpected token: `}`"
    );
}

/// `ERR-18`: a stray `,`, and a soft keyword's word in a position that wants a type name
/// (`type alias ...`, where `alias` is an ordinary lowercase name), print their text.
#[test]
fn stray_comma_and_name_are_named_as_written() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nf = (1,, 2)\n"),
        "unexpected token: `,`"
    );
    assert_eq!(
        rejection_message("module Main exposing (..)\n\ntype alias Pair = Int\n"),
        "unexpected token: `alias`"
    );
}

/// `ERR-18`: a token the layout pass injected has no spelling, so the message describes
/// it and does not quote it as source. `f : (Int, Int, Int, Int)` is rejected at the
/// `CloseBlock` before the next declaration (`ERR-21`).
/// Verified to fail by quoting every token in `describe_token`.
#[test]
fn injected_layout_token_is_described_not_quoted() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nf : (Int, Int, Int, Int)\nf = 1\n"),
        "unexpected token: the end of the block"
    );
}
