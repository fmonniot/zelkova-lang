//! `let … in`, through `parser::parse`: the grammar's `let` production and the layout
//! rules `docs/spec/layout.md`'s *`let … in`* section states for it.
//!
//! The parsed tree is inspected by shape rather than compared whole: `NodeSpan`'s
//! `PartialEq` is blind, and what these tests pin is how the bindings are cut apart,
//! which a shape check says directly.
use super::support::*;
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser::layout::{Context, LayoutError};
use zelkova_syntax::parser::tokenizer::Token;
use zelkova_syntax::parser::*;

/// The body of the module's only declaration, `f`.
fn body_of(source: &str) -> Expression {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let module = match parse(&file) {
        Ok(module) => module,
        Err(err) => panic!("expected the source to parse, got {:?}", err),
    };

    let function = module
        .functions
        .into_iter()
        .find(|f| f.name == name("f"))
        .expect("the source declares `f`");

    function
        .bindings
        .into_iter()
        .next()
        .expect("`f` has a binding")
        .body
}

/// The bindings and the body of a `let`.
fn let_parts(expr: Expression) -> (Vec<LetBinding>, Expression) {
    match expr.kind {
        ExpressionKind::Let(bindings, body) => (bindings, *body),
        other => panic!("expected a `let`, got {:?}", other),
    }
}

/// The name of a binding that is a function binding.
fn function_name(binding: &LetBinding) -> &str {
    match binding {
        LetBinding::Function(f) => f.name.as_str(),
        other => panic!("expected a function binding, got {:?}", other),
    }
}

/// Every binding form a `let` takes, one block each, on the column the first fixes.
///
/// Neutralised by making `let_step` never open a second binding (dropping the
/// `start.column == top.indent` close in its `LetBinding` arm): the second line is then
/// read as part of the first binding's expression and the parse fails.
#[test]
fn each_binding_form_is_its_own_block() {
    let (bindings, body) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
            double : Int -> Int
            double x =
              x

            (lo, hi) =
              n

            Pair a b = n
          in
          double lo
    "}));

    assert_eq!(bindings.len(), 4, "{:#?}", bindings);
    assert!(matches!(&bindings[0], LetBinding::Annotation(t, _) if t.name == name("double")));
    assert_eq!(function_name(&bindings[1]), "double");
    assert!(matches!(
        &bindings[2],
        LetBinding::Destructure { pattern, .. } if matches!(pattern.kind, PatternKind::Tuple(_))
    ));
    assert!(matches!(
        &bindings[3],
        LetBinding::Destructure { pattern, .. }
            if matches!(&pattern.kind, PatternKind::Constructor(_, args) if args.len() == 2)
    ));
    assert!(matches!(body.kind, ExpressionKind::Application(_, _)));
}

/// A lone name on the left of `=` is a function binding with no parameters, not a
/// destructuring one: the grammar gives `x = e` one reading.
///
/// Neutralised by dropping `FunBinding` from `LetBinding`: the source no longer parses.
/// Letting `LetPattern` take a lone variable instead is a LALRPOP conflict, which is the
/// grammar refusing the second reading.
#[test]
fn a_lone_name_is_a_value_binding() {
    let (bindings, _) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
            x = n
          in
          x
    "}));

    assert_eq!(function_name(&bindings[0]), "x");
}

/// The spelling on one line: the first binding shares the `let`'s line, and so does
/// the `in`.
///
/// Neutralised by dropping `start.line == top.line` from `placed` in `let_step`: the
/// `in` is then misplaced.
#[test]
fn a_let_on_one_line_parses() {
    let (bindings, body) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let x = n in x
    "}));

    assert_eq!(function_name(&bindings[0]), "x");
    assert!(matches!(body.kind, ExpressionKind::Variable(ref v) if v == &name("x")));
}

/// A `let` inside a binding of another, and a `case` inside a binding: each is closed
/// by the ordinary rules before the binding around it is.
///
/// Neutralised by passing an `in` through `let_step`'s `LetBindings` arm instead of
/// popping the block: the inner `let` is then never closed.
#[test]
fn a_let_and_a_case_nest_in_a_binding() {
    let (bindings, _) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
            a =
              let
                b = n
              in
              b

            c =
              case n of
                x ->
                  x
          in
          a
    "}));

    assert_eq!(bindings.len(), 2, "{:#?}", bindings);
    assert_eq!(function_name(&bindings[0]), "a");
    assert_eq!(function_name(&bindings[1]), "c");
}

/// A binding left of the column the first one fixed is an indentation error, blamed on
/// the binding it breaks.
///
/// Neutralised by letting a token left of the column close the binding as one on it
/// does (`start.column <= top.indent` in `let_step`'s `LetBinding` arm): the error is
/// then blamed on the block of bindings, and the context assertion goes red.
#[test]
fn a_binding_left_of_the_first_is_rejected() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
              x = n
            y = n
          in
          x
    "};
    let (error, range) = layout_error(source);

    let LayoutError::LayoutError { offside, token, .. } = error else {
        panic!("expected an offside violation, got {:?}", error);
    };
    assert_eq!(token.value, Token::LowerIdentifier("y".to_string()));
    assert_eq!(offside.context(), Context::LetBinding);
    assert_eq!(offside.min_indent(), 7);
    let y = source.find("y =").unwrap();
    assert_eq!(range, y..y + 1);
}

/// The first binding has to clear the `let` keyword.
///
/// Neutralised by deleting the column check in `let_step`'s `Let` arm: the binding is
/// then accepted level with `let` and the source parses.
#[test]
fn a_first_binding_level_with_let_is_rejected() {
    let (error, _) = layout_error(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
          x = n
          in
          x
    "});

    assert!(
        matches!(&error, LayoutError::LayoutError { token, .. } if token.value == Token::LowerIdentifier("x".to_string())),
        "{:?}",
        error
    );
}

/// `in` on a line of its own may sit anywhere from right of the block the `let` is in up
/// to the `let`'s own column, and nowhere else. A `let` whose keyword stands on an odd
/// number of spaces cannot put it on its own column, which is the reason for the range.
///
/// Neutralised by restoring the old rule (`start.column == let_column` for `placed` in
/// `let_step`): the odd-column `let` and the shallower `in` are then rejected.
#[test]
fn an_in_between_the_enclosing_block_and_the_let_is_accepted() {
    for source in [
        // The `let` at an odd number of spaces: its own column is not one an `in` can have.
        indoc::indoc! {"
            module Example exposing (f)

            f n = let
                    x = n
                  in
              x
        "},
        // The `let` on a column of its own, and an `in` left of it.
        indoc::indoc! {"
            module Example exposing (f)

            f n =
                let
                  x = n
              in
              x
        "},
        // The `let` on its own column and the `in` on it.
        indoc::indoc! {"
            module Example exposing (f)

            f n =
              let
                x = n
              in
              x
        "},
    ] {
        let (bindings, _) = let_parts(body_of(source));

        assert_eq!(function_name(&bindings[0]), "x", "{}", source);
    }
}

/// `in` on a line of its own is misplaced when it is deeper than the `let`, or when it is
/// level with the block the `let` sits in or left of it. The error carries the column it has
/// to be right of.
///
/// Neutralised by dropping either bound from `placed` in `let_step`, or the `- 1` that
/// turns a branch's `indent` into its pattern's column in `enclosing_block_column`.
#[test]
fn an_in_outside_the_range_is_rejected() {
    for (source, enclosing) in [
        // Deeper than the `let`.
        (
            indoc::indoc! {"
                module Example exposing (f)

                f n =
                  let
                    x = n
                    in
                  x
            "},
            1,
        ),
        // On the column of the declaration, which would start another one.
        (
            indoc::indoc! {"
                module Example exposing (f)

                f n =
                  let
                    x = n
                in
                  x
            "},
            1,
        ),
        // Level with the pattern of the `case` branch the `let` is the body of.
        (
            indoc::indoc! {"
                module Example exposing (f)

                f n =
                  case n of
                    _ ->
                      let
                        x = n
                    in
                      x
            "},
            5,
        ),
    ] {
        let (error, range) = layout_error(source);

        let LayoutError::MisplacedIn {
            token,
            let_column,
            let_line,
            enclosing_column,
        } = error
        else {
            panic!("expected a misplaced `in`, got {:?}", error);
        };
        assert_eq!(token.value, Token::In);
        let (index, line) = source
            .lines()
            .enumerate()
            .find(|(_, line)| line.contains("let"))
            .unwrap();
        assert_eq!(let_line, index + 1);
        assert_eq!(let_column, line.find("let").unwrap() + 1);
        assert_eq!(enclosing_column, enclosing, "{}", source);
        let at = source.rfind("in\n").unwrap();
        assert_eq!(range, at..at + 2);
    }
}

/// An `in` on the `let`'s line closes the `case` still open inside the last binding, as
/// one on a later line does.
///
/// Neutralised by deleting the `CaseBranch | CaseBlock` arm of `let_step`: the `in` is then
/// an unexpected token.
#[test]
fn an_in_on_the_let_line_closes_an_open_case() {
    let (bindings, body) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let x = case n of _ -> 1 in x
    "}));

    assert_eq!(function_name(&bindings[0]), "x");
    assert!(matches!(body.kind, ExpressionKind::Variable(ref v) if v == &name("x")));
}

/// Several `case` blocks, one inside another, are all closed by the one `in`; and an `in` of
/// an inner `let` inside a branch ends the inner `let` only.
///
/// Neutralised like `an_in_on_the_let_line_closes_an_open_case`.
#[test]
fn an_in_closes_nested_cases_and_only_its_own_let() {
    let (bindings, _) = let_parts(body_of(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let a = case n of _ -> case n of _ -> let b = n in b in a
    "}));

    assert_eq!(function_name(&bindings[0]), "a");
}

/// `in` at the end of a binding's line, on a line other than the `let`'s, is the same
/// error: it is neither on the `let`'s line nor first on its own.
///
/// Neutralised, with `an_in_off_the_let_column_is_rejected`, by making `placed` always
/// true in `let_step`.
#[test]
fn an_in_after_a_binding_on_a_later_line_is_rejected() {
    let (error, _) = layout_error(indoc::indoc! {"
        module Example exposing (f)

        f n =
          let
            x = n in
          x
    "});

    assert!(
        matches!(error, LayoutError::MisplacedIn { .. }),
        "{:?}",
        error
    );
}

// A `let` as an operator's last right operand, which starts in the middle of a line, so
// that the columns of its bindings and `in` are measured from a keyword no line opens on.

/// The tree of `expr` with every run of operators and every `let` in parentheses, which
/// says what is inside what.
fn grouping(expr: &Expression) -> String {
    match &expr.kind {
        ExpressionKind::Lit(Literal::Int(n)) => n.to_string(),
        ExpressionKind::Variable(v) => v.as_str().to_owned(),
        ExpressionKind::Negate(_, operand) => format!("-{}", grouping(operand)),
        ExpressionKind::InfixChain(first, rest) => {
            let rest: String = rest
                .iter()
                .map(|(op, _, operand)| format!(" {} {}", op.as_str(), grouping(operand)))
                .collect();
            format!("({}{})", grouping(first), rest)
        }
        ExpressionKind::Let(bindings, body) => {
            let bindings: Vec<String> = bindings
                .iter()
                .map(|binding| match binding {
                    LetBinding::Function(f) => {
                        format!("{}={}", f.name.as_str(), grouping(&f.pattern.body))
                    }
                    other => panic!("expected a function binding, got {:?}", other),
                })
                .collect();
            format!("(let {} in {})", bindings.join("; "), grouping(body))
        }
        ExpressionKind::Case(scrutinee, branches) => {
            let branches: Vec<String> = branches
                .iter()
                .map(|branch| grouping(&branch.expression))
                .collect();
            format!("(case {} of {})", grouping(scrutinee), branches.join(" | "))
        }
        other => panic!("`grouping` has no rendering for {:?}", other),
    }
}

/// The grouping of the body of `f`, in a module whose lines after the header are `source`.
fn grouping_of(source: &str) -> String {
    grouping(&body_of(&format!(
        "module Example exposing (f)\n\n{source}"
    )))
}

// Deleting `LetExpr` from `TailExpr` in the grammar turns every test below red but
// `a_negated_let_is_rejected`: the `let` after the operator is an unexpected token.

/// A `let` ends a run of operators and takes everything after its `in`, whichever
/// operators the run holds and whatever stands before the last of them.
#[test]
fn a_let_ends_each_kind_of_run() {
    for (source, expected) in [
        ("f = 1 + let y = 2 in y + 3\n", "(1 + (let y=2 in (y + 3)))"),
        ("f = a + b * let y = 2 in y\n", "(a + b * (let y=2 in y))"),
        ("f = a - let y = 2 in y\n", "(a - (let y=2 in y))"),
        ("f = a - -b + let y = 2 in y\n", "(a - -b + (let y=2 in y))"),
        ("f = -a ^ let y = 2 in y\n", "(-a ^ (let y=2 in y))"),
        (
            "f = a :: b :: let y = c in y\n",
            "(a :: b :: (let y=c in y))",
        ),
        (
            "f = a |> g <| let y = 2 in y\n",
            "(a |> g <| (let y=2 in y))",
        ),
        (
            "f = 1 + let x = 2 in x + let y = x in y\n",
            "(1 + (let x=2 in (x + (let y=x in y))))",
        ),
        ("f =\n  1 +\n    let y = 2 in y\n", "(1 + (let y=2 in y))"),
    ] {
        assert_eq!(grouping_of(source), expected, "{source}");
    }
}

/// The first binding shares the line of a `let` that no line opens on, and the next one
/// is on its column, on the line below.
#[test]
fn a_mid_line_let_takes_bindings_below_its_first() {
    let source = indoc::indoc! {"
        f =
          1 + let y = 2
                  z = y
          in z
    "};

    assert_eq!(grouping_of(source), "(1 + (let y=2; z=y in z))");
}

/// The bindings of a mid-line `let` may all be on the lines below it, right of the
/// keyword, with `in` on a line of its own anywhere from the keyword's column back to the
/// declaration's.
#[test]
fn a_mid_line_let_takes_bindings_and_in_on_following_lines() {
    for source in [
        "f =\n  1 + let\n        y = 2\n        z = y\n      in\n      z\n",
        "f =\n  1 + let\n        y = 2\n        z = y\n  in z\n",
    ] {
        assert_eq!(grouping_of(source), "(1 + (let y=2; z=y in z))", "{source}");
    }
}

/// An `in` of its own line right of a mid-line `let` is as misplaced as right of any
/// other, so the keyword's own column is the bound and not the line's indentation.
///
/// Also neutralised by dropping `start.column <= let_column` from `placed` in `let_step`.
#[test]
fn an_in_right_of_a_mid_line_let_is_rejected() {
    let (error, _) = layout_error(indoc::indoc! {"
        module Example exposing (f)

        f =
          1 + let y = 2
                in y
    "});

    assert!(
        matches!(error, LayoutError::MisplacedIn { let_column: 7, .. }),
        "{:?}",
        error
    );
}

/// In a `case` branch the block around the `let` is the branch, and the next branch
/// still follows the `let`'s body.
#[test]
fn a_mid_line_let_nests_in_a_case_branch() {
    let source = indoc::indoc! {"
        f n =
          case n of
            10 -> 1 + let y = 2
                          z = y
              in z

            _ ->
              n * let
                    w = n
                  in
                  w
    "};

    assert_eq!(
        grouping_of(source),
        "(case n of (1 + (let y=2; z=y in z)) | (n * (let w=n in w)))"
    );
}

/// Inside another `let`'s binding the block around the `let` is that binding, and the
/// outer `let`'s next binding and `in` are read as its own.
#[test]
fn a_mid_line_let_nests_in_a_let_binding() {
    let source = indoc::indoc! {"
        f =
          let
            a =
              1 + let
                    b = 2
                  in
                  b

            c = a + let d = a
                        e = d
              in e
          in
          c + let g = c in g
    "};

    assert_eq!(
        grouping_of(source),
        "(let a=(1 + (let b=2 in b)); c=(a + (let d=a; e=d in e)) in (c + (let g=c in g)))"
    );
}

/// A negation takes one application, so a `let` cannot follow its `-` unparenthesised.
///
/// Neutralised by giving `TailExpr` an alternative `"-" LetExpr`: the source then parses.
#[test]
fn a_negated_let_is_rejected() {
    let file = SimpleFile::new(
        "test".to_owned(),
        "module Example exposing (f)\n\nf = 1 + -let y = 2 in y\n".to_owned(),
    );

    let error = format!("{:?}", parse(&file).expect_err("`-let` must not parse"));
    assert!(error.contains("UnexpectedToken"), "{error}");
}
