//! Lambdas, through `parser::parse`: the grammar's production for one, and the layout pass's
//! rule that one is written on a single line (`docs/spec/expressions.md`, *Lambdas*).
//!
//! `shown` parenthesises every node, so an assertion on it is one about where a lambda's body
//! ends.
use super::support::*;
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser::layout::LayoutError;
use zelkova_syntax::parser::*;

fn parsed(source: &str) -> Result<Module, Error> {
    parse(&SimpleFile::new("test".to_owned(), source.to_owned()))
}

/// The body of `f` in a module whose lines after the header are `source`.
fn body_of(source: &str) -> Expression {
    let source = format!("module Example exposing (f)\n\n{source}");
    let module = parsed(&source).unwrap_or_else(|error| panic!("{source}\n{error:?}"));

    module
        .functions
        .into_iter()
        .find(|function| function.name == name("f"))
        .and_then(|function| function.bindings.into_iter().next())
        .expect("the source binds `f`")
        .body
}

fn pattern(pattern: &Pattern) -> String {
    match &pattern.kind {
        PatternKind::Variable(name) => name.to_string(),
        PatternKind::Anything => "_".to_owned(),
        PatternKind::Constructor(name, arguments) => {
            let mut parts = vec![name.to_string()];
            parts.extend(arguments.iter().map(self::pattern));
            format!("({})", parts.join(" "))
        }
        PatternKind::Tuple(tuple) => {
            let parts: Vec<String> = tuple.iter().map(self::pattern).collect();
            format!("({})", parts.join(", "))
        }
        other => format!("{other:?}"),
    }
}

/// `term` with every node but a leaf in parentheses.
fn shown(term: &Expression) -> String {
    match &term.kind {
        ExpressionKind::Lit(Literal::Int(value)) => value.to_string(),
        ExpressionKind::Variable(name) => name.to_string(),
        ExpressionKind::Application(function, argument) => {
            format!("({} {})", shown(function), shown(argument))
        }
        ExpressionKind::InfixChain(first, rest) => {
            let mut text = shown(first);
            for (operator, _, operand) in rest {
                text += &format!(" {} {}", operator, shown(operand));
            }
            format!("({text})")
        }
        ExpressionKind::Lambda(parameter, body) => {
            format!("(\\{} -> {})", pattern(parameter), shown(body))
        }
        ExpressionKind::If(condition, yes, no) => format!(
            "(if {} then {} else {})",
            shown(condition),
            shown(yes),
            shown(no)
        ),
        ExpressionKind::Case(scrutinee, branches) => {
            let branches: Vec<String> = branches
                .iter()
                .map(|branch| {
                    format!(
                        "{} -> {}",
                        pattern(&branch.pattern),
                        shown(&branch.expression)
                    )
                })
                .collect();
            format!("(case {} of {})", shown(scrutinee), branches.join("; "))
        }
        other => format!("{other:?}"),
    }
}

/// One node per parameter, the first outermost, whichever way it is written.
///
/// Mutation-checked by dropping the `rev()` in `parser::lambda`: `x` and `y` trade places.
#[test]
fn several_parameters_are_one_lambda_each() {
    assert_eq!(shown(&body_of("f = \\x y -> x\n")), "(\\x -> (\\y -> x))");
    assert_eq!(
        body_of("f = \\x y -> x\n"),
        body_of("f = \\x -> \\y -> x\n")
    );
}

/// A parameter is what a declaration's is: a pattern of one atom.
///
/// Mutation-checked by reading `PatternAtom*` for `PatternAtom+` in `LambdaExpr`: a lambda of
/// no parameters parses. Dropping the `rev()` in `parser::lambda` turns the first line red.
#[test]
fn a_parameter_is_an_atom_pattern() {
    assert_eq!(
        shown(&body_of("f = \\(Point x y) (a, _) _ -> a\n")),
        "(\\(Point x y) -> (\\(a, _) -> (\\_ -> a)))"
    );
    assert!(parsed("module Example exposing (f)\n\nf = \\ -> 1\n").is_err());
}

/// The body takes everything to its right: an application, a run of operators, and an `if`
/// or a `case` that ends one. As the last operand of a run the lambda takes the rest of it.
///
/// Mutation-checked by reading the body as an `OperandExpr` for an `Expr` in `LambdaExpr`
/// (the second line no longer parses), and by taking `LambdaExpr` out of `TailExpr` (the
/// lines with a lambda after an operator do not).
#[test]
fn a_body_runs_to_the_right_as_far_as_it_can() {
    for (source, expected) in [
        ("f = \\x -> g x 1\n", "(\\x -> ((g x) 1))"),
        ("f = \\x -> x + 1 * y\n", "(\\x -> (x + 1 * y))"),
        ("f = a |> \\x -> x + 1\n", "(a |> (\\x -> (x + 1)))"),
        ("f = a <\\x -> x\n", "(a < (\\x -> x))"),
        (
            "f = \\x -> if x then 1 else y + 2\n",
            "(\\x -> (if x then 1 else (y + 2)))",
        ),
        (
            "f = \\x -> case x of A -> 1\n",
            "(\\x -> (case x of (A) -> 1))",
        ),
        ("f = g (\\x -> x) 1\n", "((g (\\x -> x)) 1)"),
    ] {
        assert_eq!(shown(&body_of(source)), expected, "{source}");
    }
}

/// An argument that is a lambda is parenthesised, and so is the operand of a prefix `-`.
///
/// Mutation-checked by giving `TailExpr` an alternative `"-" LambdaExpr`: the last source
/// parses.
#[test]
fn a_bare_lambda_is_no_argument() {
    for source in ["f = g \\x -> x\n", "f = -\\x -> x\n", "f = 1 + -\\x -> x\n"] {
        let source = format!("module Example exposing (f)\n\n{source}");
        assert!(
            matches!(parsed(&source), Err(Error::UnexpectedToken { .. })),
            "{source}"
        );
    }
}

/// A lambda's node spans from its `\` to the end of its body, and that of a later parameter
/// from the parameter.
///
/// Mutation-checked by dropping the assignment to `lambda.span` in `parser::lambda`: the outer
/// node starts at `x`.
#[test]
fn a_lambda_spans_from_its_backslash_to_the_end_of_its_body() {
    let source = "f = \\x y -> x + 1\n";
    let offset = "module Example exposing (f)\n\n".len();
    let text = |expression: &Expression| {
        let span = expression.span.span().expect("a parsed node has a span");
        &source[span.start.0 as usize - offset..span.end.0 as usize - offset]
    };

    let outer = body_of(source);
    assert_eq!(text(&outer), "\\x y -> x + 1");
    let ExpressionKind::Lambda(_, inner) = &outer.kind else {
        panic!("expected a lambda, got {outer:?}");
    };
    assert_eq!(text(inner), "y -> x + 1");
}

/// Whatever of a lambda is on a later line than its `\` is an error under that token: the
/// body, a later parameter, the `->`, the rest of an operator chain, an argument, and what is
/// inside a bracket, a `case` or an `if` the body opened.
///
/// Mutation-checked by returning `Ok(())` at the top of `Layout::lambda_step`: every source
/// parses or fails elsewhere. The `if` one is also mutation-checked by making a `Then` or an
/// `Else` always end a lambda, and the bracket ones by making any `)` or `,` do.
#[test]
fn a_token_of_a_lambda_on_a_later_line_is_an_error() {
    for (source, at) in [
        ("f =\n  \\x ->\n    here\n", "here"),
        ("f =\n  \\x\n    here -> x\n", "here"),
        ("f =\n  \\x\n    -> x\n", "->"),
        ("f =\n  \\x -> x\n    |> g\n", "|>"),
        ("f =\n  \\x -> g x\n    here\n", "here"),
        ("f =\n  g (\\x -> x\n    here) 1\n", "here"),
        ("f =\n  \\x -> (x\n    , 1)\n", ","),
        ("f =\n  \\x -> (x\n    )\n", ")"),
        ("f =\n  \\x -> if x\n    then 1 else 2\n", "then"),
        ("f =\n  \\x -> if x then 1\n    else 2\n", "else"),
        ("f =\n  \\x -> case x of\n            here -> 1\n", "here"),
    ] {
        let source = format!("module Example exposing (f)\n\n{source}");
        let (error, range) = layout_error(&source);

        assert!(
            matches!(error, LayoutError::LambdaSpansLines { lambda_line: 4, .. }),
            "{source}\n{error:?}"
        );
        assert_eq!(&source[range.clone()], at, "{source}");
        assert!(range.start > source.find('\\').unwrap());
    }
}

/// What a lambda sits in goes on, on whatever line it likes: the bracket, the `if`, the
/// operator chain and `let` around it, the next branch, binding or declaration. An inner
/// lambda ends where its own brackets do and leaves the outer one open.
///
/// Mutation-checked by making each arm of `lambda_step`'s `match` answer `false`, one at a
/// time: the source each arm is for is refused.
#[test]
fn what_is_around_a_lambda_may_be_on_later_lines() {
    for source in [
        "f =\n  g\n    (\\x -> x\n    )\n    (\\y -> y)\n    1\n",
        "f =\n  ( \\x -> x\n  , \\y -> (y, 1)\n  )\n",
        "f =\n  [ \\x -> x\n  , \\y -> y\n  ]\n",
        "f =\n  { a = \\x -> x\n  , b = 1\n  }\n",
        "f =\n  if (\\x -> x) a\n  then \\x -> x\n  else \\x -> if x then x else x\n",
        "f =\n  a |>\n    \\x -> x\n",
        "f a =\n  case a of\n    A -> \\x -> x\n    B -> \\x -> case x of A -> x\n    _ -> g\n",
        "f =\n  let\n    a = \\x -> x\n    b = \\x -> let y = x in y\n  in\n  a\n",
        "f =\n  \\x -> x\n\ng =\n  1\n",
        "f =\n  \\x -> g (\\y -> y) (\\z -> z) x\n",
    ] {
        body_of(source);
    }
}

/// The message, the notes, and the text and offset of the primary label of the error
/// `source`, the lines after the header, is refused with.
fn report(source: &str) -> (String, Vec<String>, String, usize) {
    let source = format!("module Example exposing (f)\n\n{source}");
    let diagnostic = parsed(&source).unwrap_err().diagnostic(());
    let range = diagnostic.labels[0].range.clone();

    (
        diagnostic.message,
        diagnostic.notes,
        source[range.clone()].to_owned(),
        range.start - "module Example exposing (f)\n\n".len(),
    )
}

/// An operator on a later line, after what could have ended an expression, is told to
/// parenthesise the lambda.
///
/// Mutation-checked by passing `operator_follows: false` in `lambda_step`: every source gets
/// the other note.
#[test]
fn an_operator_on_a_later_line_asks_for_parentheses() {
    for (source, at, offset) in [
        ("f a =\n  a\n    |> \\x -> x\n    |> \\y -> y\n", "|>", 29),
        ("f =\n  \\x -> x\n    + 1\n", "+", 18),
        ("f =\n  \\x -> x\n    - 1\n", "-", 18),
    ] {
        let line = source[..source.find('\\').unwrap()].matches('\n').count() + 3;
        assert_eq!(
            report(source),
            (
                "a lambda is written on one line".to_owned(),
                vec![format!(
                    "a lambda's body runs as far right as it can, over later lines too: if the \
                     lambda ends on line {line}, put parentheses round it; if its body goes on, \
                     write all of it on one line or move the body into a function with a name"
                )],
                at.to_owned(),
                offset,
            ),
            "{source}"
        );
    }
}

/// A body that goes on, and a line indented too far, are not told to add parentheses.
///
/// Mutation-checked by dropping `&& !self.unfinished` in `lambda_step`: the second source is
/// told to parenthesise. Passing `operator_follows: true` turns all of them red. The last
/// three are also mutation-checked in `Layout::misaligned_branch`, by dropping its
/// `lambda_body_begun` and its `inside_the_branch` conditions.
#[test]
fn a_body_on_a_later_line_is_asked_for_on_one_line() {
    let note = "a lambda's body runs as far right as it can, over later lines too: write all of \
                the lambda on one line, or move its body into a function with a name. A line \
                meant to start a `let` binding or a declaration is indented too far";

    for (source, at, offset) in [
        ("f =\n  \\x ->\n    x\n", "x", 16),
        ("f =\n  \\x ->\n    -x\n", "-", 16),
        ("f =\n  \\x -> x +\n    1\n", "1", 20),
        ("f =\n  \\x -> g\n    x\n", "x", 18),
        // A branch pattern under a lambda that has no body yet may be the lambda's own.
        ("f a =\n  case a of\n    1 -> \\x\n      y -> x\n", "y", 36),
        (
            "f a =\n  case a of\n    1 -> \\x ->\n      y -> x\n",
            "y",
            39,
        ),
        // The `->` after the deeper line is the next branch's.
        (
            "f a =\n  case a of\n    1 -> \\x -> x\n      y\n    2 -> 2\n",
            "y",
            41,
        ),
        // The lambda holds the `case`, so moving the branch would not be enough.
        (
            "f =\n  \\a -> case a of 1 -> 1\n                      2 -> 2\n",
            "2",
            51,
        ),
    ] {
        assert_eq!(
            report(source),
            (
                "a lambda is written on one line".to_owned(),
                vec![note.to_owned()],
                at.to_owned(),
                offset,
            ),
            "{source}"
        );
    }
}

/// An indented declaration under a lambda is reported as one.
///
/// Mutation-checked by removing `explain`'s `LambdaSpansLines` branch: each source is
/// reported as a lambda on two lines.
#[test]
fn an_indented_declaration_under_a_lambda_is_reported_as_one() {
    for (source, at, offset) in [
        ("f = \\x -> x\n  g = 2\n", "g", 14),
        ("f =\n  \\x -> x\n  g : Int\n", "g", 16),
        ("f = \\x -> x\n  g y = y\n", "g", 14),
        ("f = \\x -> x\n  type T = A\n", "type", 14),
    ] {
        let (message, notes, labelled, start) = report(source);

        assert_eq!(
            (message.as_str(), labelled.as_str(), start),
            (
                "this line is indented, so it continues the declaration above it",
                at,
                offset
            ),
            "{source}"
        );
        assert_eq!(
            notes,
            [
                "a top-level declaration begins in column 1; move this line there if it starts a \
              new declaration"
            ],
            "{source}"
        );
    }
}

/// A line that holds an `=` or a `:` inside brackets or behind a `let`, or that follows an
/// unfinished body, is no declaration.
///
/// Mutation-checked by dropping, in turn, the `brackets == 0` guard, the `Token::Let` arm and
/// the `complete_before` call in `explain`'s `LambdaSpansLines` branch.
#[test]
fn a_line_of_a_lambda_is_not_taken_for_a_declaration() {
    for source in [
        "f = \\x -> g\n  h { a = 1 }\n",
        "f = \\x -> g\n  h let y = 1 in y\n",
        "f = \\x ->\n  g = 2\n",
    ] {
        assert_eq!(
            report(source).0,
            "a lambda is written on one line",
            "{source}"
        );
    }
}
