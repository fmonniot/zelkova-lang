//! The list literal (`docs/spec/lists.md`, *List literals*). Each test asserts the
//! `ExpressionKind` the source parses to, not only that it parsed; the one about position
//! reads the span directly, since `NodeSpan`'s `PartialEq` is blind.

use super::support::*;
use codespan_reporting::files::SimpleFile;
use indoc::indoc;
use zelkova_syntax::parser::tokenizer::Token;
use zelkova_syntax::parser::*;

fn expr_list(elements: Vec<Expression>) -> Expression {
    Expression::bare(ExpressionKind::List(elements))
}

fn int(value: i64) -> Expression {
    expr_lit(Literal::Int(value))
}

fn parsed(source: &str) -> Module {
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    parse(&file).unwrap_or_else(|error| panic!("expected the source to parse, got {:?}", error))
}

/// The body of the module's only function.
fn body(source: &str) -> Expression {
    let module = parsed(source);
    let [function] = module.functions.as_slice() else {
        panic!("expected one function, got {:?}", module.functions);
    };
    let [binding] = function.bindings.as_slice() else {
        panic!("expected one binding, got {:?}", function.bindings);
    };
    binding.body.clone()
}

/// The token `source` is rejected at, and where.
fn rejected_at(source: &str) -> (Token, u32) {
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    match parse(&file) {
        Ok(module) => panic!("expected a syntax error, got {:?}", module),
        Err(Error::UnexpectedToken { token, .. }) => (token.value, token.span.start.0),
        Err(other) => panic!("expected an unexpected token, got {:?}", other),
    }
}

/// `[]`, `[1]` and `[1, 2, 3]` are lists of zero, one and three elements, each element in
/// the order written.
///
/// Mutation-checked by reversing `elements` in the production: the three-element case
/// goes red.
#[test]
fn a_literal_holds_its_elements_in_order() {
    let cases = [
        ("[]", expr_list(vec![])),
        ("[1]", expr_list(vec![int(1)])),
        ("[1, 2, 3]", expr_list(vec![int(1), int(2), int(3)])),
    ];

    for (literal, expected) in cases {
        let source = format!("module Main exposing (..)\n\nf = {}\n", literal);
        assert_eq!(body(&source), expected, "{}", literal);
    }
}

/// An element is a whole expression, so a literal holds another literal, an application
/// and an infix chain without parentheses.
///
/// Mutation-checked by reading the elements as `AtomicExpr`: the source no longer parses.
#[test]
fn an_element_is_a_whole_expression() {
    let source = "module Main exposing (..)\n\nf = [[1], [], g 2, 3 + 4]\n";

    assert_eq!(
        body(source),
        expr_list(vec![
            expr_list(vec![int(1)]),
            expr_list(vec![]),
            expr_app(Box::new(expr_var(name("g"))), Box::new(int(2))),
            expr_infix_chain(Box::new(int(3)), vec![(name("+"), int(4))]),
        ])
    );
}

/// A literal written across lines with its commas leading parses as the one-line literal
/// does: a leading comma needs no layout rule of its own. Nothing in the production makes
/// this so, which is why there is no line of it to neutralise: the test pins the layout
/// pass.
#[test]
fn a_literal_may_lead_each_line_with_its_comma() {
    let source = indoc! {"
        module Main exposing (..)

        primes =
          [ 2
          , 3
          , 5
          ]
    "};

    assert_eq!(body(source), expr_list(vec![int(2), int(3), int(5)]));
}

/// A literal is delimited, so it is atomic: `f [1] [2]` applies `f` to two lists.
///
/// Mutation-checked by moving the production from `Accessible` to `OperandExpr`, beside
/// `AppExpr`: the source no longer parses.
#[test]
fn a_literal_is_an_argument_without_parentheses() {
    let source = "module Main exposing (..)\n\nh = f [1] [2]\n";

    assert_eq!(
        body(source),
        expr_app(
            Box::new(expr_app(
                Box::new(expr_var(name("f"))),
                Box::new(expr_list(vec![int(1)])),
            )),
            Box::new(expr_list(vec![int(2)])),
        )
    );
}

/// A trailing comma is an error, reported at the `]` after it, and a comma with no
/// element before it is one at the comma.
///
/// Mutation-checked by replacing `CommaZeroOrMore` with the `Comma` macro, which allows a
/// trailing comma: the first two sources then parse.
#[test]
fn a_trailing_comma_is_rejected_at_the_bracket() {
    let cases = [
        "module Main exposing (..)\n\nf = [1, 2,]\n",
        "module Main exposing (..)\n\nf = [1,]\n",
    ];

    for source in cases {
        let bracket = source.rfind(']').expect("the source has a closing bracket") as u32;
        assert_eq!(
            rejected_at(source),
            (Token::RBracket, bracket),
            "{}",
            source
        );
    }

    let source = "module Main exposing (..)\n\nf = [,]\n";
    let comma = source.find(',').expect("the source has a comma") as u32;
    assert_eq!(rejected_at(source), (Token::Comma, comma));
}

/// The literal's node spans its brackets, which is where an error about it is blamed.
///
/// Mutation-checked by giving the node `NodeSpan::none()`.
#[test]
fn a_literal_spans_its_brackets() {
    let source = "module Main exposing (..)\n\nf = [1, 2]\n";
    let start = source.find('[').expect("the source has a bracket");
    let end = source.find(']').expect("the source has a bracket") + 1;

    let span = body(source)
        .span
        .span()
        .expect("the parser gives a literal a span");
    assert_eq!((span.start.0 as usize, span.end.0 as usize), (start, end));
}

/// A `case` is an element of a list like any other expression. The `,` that separates the
/// next element ends the branches opened inside the brackets, and a `,` in a tuple in a
/// branch body does not.
///
/// Mutation-checked by making `Layout::bracket_step` ignore `[`: the `,` after the first
/// branch's body is then read against no bracket, and the source is rejected there.
#[test]
fn a_case_is_an_element() {
    let source = indoc! {r#"
        module Main exposing (..)

        main =
          [ case v of
              On ->
                (1, 2)
          , 3
          ]
    "#};
    let elements = match body(source).kind {
        ExpressionKind::List(elements) => elements,
        other => panic!("expected a list, got {:?}", other),
    };

    assert_eq!(elements.len(), 2);
    assert!(matches!(elements[0].kind, ExpressionKind::Case(..)));
    assert_eq!(elements[1], int(3));
}

/// A `case` that is the last element of a list ends on the `]`, on the line of its last
/// branch: the `]` closes the branches, as a dedent would.
///
/// Mutation-checked by removing `Token::RBracket` from the `matches!` in
/// `Layout::bracket_step`: the `]` is then read inside the open `case` block and the
/// source is rejected there.
#[test]
fn a_case_may_end_on_the_closing_bracket() {
    let source = indoc! {r#"
        module Main exposing (..)

        main =
          [ 3
          , case v of
              On -> 1]
    "#};
    let elements = match body(source).kind {
        ExpressionKind::List(elements) => elements,
        other => panic!("expected a list, got {:?}", other),
    };

    assert_eq!(elements.len(), 2);
    assert_eq!(elements[0], int(3));
    assert!(matches!(elements[1].kind, ExpressionKind::Case(..)));
}
