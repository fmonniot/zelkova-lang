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
        aliases: vec![],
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
            positions: Positions {
                annotation: None,
                bindings: vec![0],
                placement: Placement::default(),
            },
            span: no_span(),
            annotation_span: no_span(),
            repeated_annotations: vec![],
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

// A grouped negation is a grouping around the negation of `x`, a `Negate` node, and not
// an operator node.
test_parse_ok!(
    parenthesised_negation_is_a_grouping,
    r#"
    module Main exposing (..)

    main = (-x)
    "#,
    module(expr_negate(expr_var(name("x"))))
);

// A negation with space after the `-` is the same negation, and a parenthesised operand
// before an infix `-` is a grouping and not an operator: neither is read as `(` Op `)`.
test_parse_ok!(
    parenthesised_negation_with_a_space_is_a_grouping,
    r#"
    module Main exposing (..)

    main = (- x)
    "#,
    module(expr_negate(expr_var(name("x"))))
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
        Box::new(expr_negate(expr_lit(Literal::Int(2)))),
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

/// The source text the body of the module's one declaration spans. `NodeSpan`'s
/// `PartialEq` is blind, so a span is read as the text its byte range covers.
fn body_text(source: &str) -> &str {
    use codespan_reporting::files::SimpleFile;

    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = zelkova_syntax::parser::parse(&file).expect("should parse");
    let body = &module.functions[0].bindings[0].body;
    assert!(
        matches!(body.kind, ExpressionKind::InfixChain(..)),
        "expected an infix chain, got {:?}",
        body.kind
    );
    let span = body.span.span().expect("the run has a span");
    &source[span.start.0 as usize..span.end.0 as usize]
}

/// A run ending in an `if` spans from its first operand to the end of the `if`'s `else`
/// branch. The canonical pass hands this span to the outermost `Apply`, and a
/// diagnostic underlines it.
///
/// Mutation-checked by building the tail alternative's node with `NodeSpan::new(l, l)` in
/// `grammar.lalrpop`: the range collapses to the run's first byte and this goes red.
#[test]
fn a_run_ending_in_an_if_spans_to_the_end_of_the_if() {
    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main = 1 + if c then 2 else 3
    "#};

    assert_eq!(body_text(source), "1 + if c then 2 else 3");
}

/// A run ending in a `let` spans from its first operand to the end of the `let`'s body.
///
/// Mutation-checked as `a_run_ending_in_an_if_spans_to_the_end_of_the_if` is.
#[test]
fn a_run_ending_in_a_let_spans_to_the_end_of_its_body() {
    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main = 1 + let y = 2 in y
    "#};

    assert_eq!(body_text(source), "1 + let y = 2 in y");
}

/// A run ending in a `case`, as the last declaration of the file, ends at the end of the
/// last branch's body. An `@R` taken after the `case` would instead land past the layout
/// token that closes it (`CaseExpr` in the grammar says why).
///
/// Mutation-checked as `a_run_ending_in_an_if_spans_to_the_end_of_the_if` is.
#[test]
fn a_run_ending_in_a_case_spans_to_the_end_of_its_last_branch() {
    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main =
          1 +
            case v of
              On ->
                2

              Off ->
                3
    "#};

    assert_eq!(
        body_text(source),
        "1 +\n    case v of\n      On ->\n        2\n\n      Off ->\n        3"
    );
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

// `LANG-22`: an operator's right operand is read the way its left one is. The tests
// below assert the grouping — which node is inside which — and not only that the source
// parses. Each names what it was mutation-checked against; "widening" is
// `InfixExpr`'s `(<SpannedOp> <OperandExpr>)` repetition, which the production states in
// both of its alternatives and which has to be reverted in both at once (reverting one
// alone is a LALRPOP error, a build failure with no test to go red), and "tail" is the
// alternative ending in `TailExpr`, in `grammar.lalrpop`.

/// Prefix negation as the parser writes it: a `Negate` node around its operand.
fn negation(operand: Expression) -> Expression {
    expr_negate(operand)
}

// `a - -b` is `a` minus the negation of `b`: the second `-` has no left operand, so it
// negates. Mutation-checked by turning the widening, in both alternatives, back into
// `<AppExpr>`, which rejects the source with `UnexpectedToken` on the second `-` (red).
test_parse_ok!(
    negation_after_a_binary_minus,
    r#"
    module Main exposing (..)

    main = a - -b
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![(name("-"), negation(expr_var(name("b"))))],
    ))
);

// Any operator, not `-` alone, may be followed by a negation. Mutation-checked as
// `negation_after_a_binary_minus` is.
test_parse_ok!(
    negation_after_a_binary_plus,
    r#"
    module Main exposing (..)

    main = a + -b
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![(name("+"), negation(expr_var(name("b"))))],
    ))
);

// A negation in the middle of a run takes the one application after it and ends
// there: `a * -b + c` is the chain `a * (-b) + c`, with `+ c` still a member of the run
// and not swallowed by the negation (which is what reading it over a whole `Expr` would
// do). Mutation-checked as `negation_after_a_binary_minus` is.
test_parse_ok!(
    negation_in_the_middle_of_a_run_ends_at_its_operand,
    r#"
    module Main exposing (..)

    main = a * -b + c
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![
            (name("*"), negation(expr_var(name("b")))),
            (name("+"), expr_var(name("c"))),
        ],
    ))
);

// The run continues past a negation: `a - -b - c` is three operands and two operators.
// Mutation-checked as `negation_after_a_binary_minus` is.
test_parse_ok!(
    run_continues_after_a_negated_operand,
    r#"
    module Main exposing (..)

    main = a - -b - c
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![
            (name("-"), negation(expr_var(name("b")))),
            (name("-"), expr_var(name("c"))),
        ],
    ))
);

// A negation binds tighter than the operator after it: `-a ^ b` is `(-a) ^ b`. This
// parsed before `LANG-22` and still does, so it is green with the widening reverted;
// it is here to pin that the widening did not move it.
test_parse_ok!(
    leading_negation_binds_tighter_than_the_operator_after_it,
    r#"
    module Main exposing (..)

    main = -a ^ b
    "#,
    module(expr_infix_chain(
        Box::new(negation(expr_var(name("a")))),
        vec![(name("^"), expr_var(name("b")))],
    ))
);

// `1 + if c then 2 else 3` is `1 + (if c then 2 else 3)`. Mutation-checked by deleting
// the tail alternative, which rejects the source with `UnexpectedToken` on `if` (red).
test_parse_ok!(
    if_as_a_right_operand,
    r#"
    module Main exposing (..)

    main = 1 + if c then 2 else 3
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(1))),
        vec![(
            name("+"),
            expr_if(
                Box::new(expr_var(name("c"))),
                Box::new(expr_lit(Literal::Int(2))),
                Box::new(expr_lit(Literal::Int(3))),
            ),
        )],
    ))
);

// An `if` as a right operand extends as far right as it can, so the `+ 4` belongs to
// the `else` branch, and the outer run holds the `if` as its last and only operand.
// Mutation-checked as `if_as_a_right_operand` is.
test_parse_ok!(
    if_as_a_right_operand_swallows_what_follows,
    r#"
    module Main exposing (..)

    main = 1 + if c then 2 else 3 + 4
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(1))),
        vec![(
            name("+"),
            expr_if(
                Box::new(expr_var(name("c"))),
                Box::new(expr_lit(Literal::Int(2))),
                Box::new(expr_infix_chain(
                    Box::new(expr_lit(Literal::Int(3))),
                    vec![(name("+"), expr_lit(Literal::Int(4)))],
                )),
            ),
        )],
    ))
);

// The `if` is the last operand of a longer run, after operands of the ordinary kind:
// `a + b * if c then x else y` is `a + b * (if …)`, one run of three operands.
// Mutation-checked as `if_as_a_right_operand` is.
test_parse_ok!(
    if_ends_a_longer_run,
    r#"
    module Main exposing (..)

    main = a + b * if c then x else y
    "#,
    module(expr_infix_chain(
        Box::new(expr_var(name("a"))),
        vec![
            (name("+"), expr_var(name("b"))),
            (
                name("*"),
                expr_if(
                    Box::new(expr_var(name("c"))),
                    Box::new(expr_var(name("x"))),
                    Box::new(expr_var(name("y"))),
                ),
            ),
        ],
    ))
);

// An `if` on the left of an operator still swallows it: `if c then a else b + 1` is
// `if c then a else (b + 1)`. This parsed before `LANG-22` and still does (green with
// the tail alternative deleted); it pins that the new alternative did not change it.
test_parse_ok!(
    if_on_the_left_swallows_the_operator,
    r#"
    module Main exposing (..)

    main = if c then a else b + 1
    "#,
    module(expr_if(
        Box::new(expr_var(name("c"))),
        Box::new(expr_var(name("a"))),
        Box::new(expr_infix_chain(
            Box::new(expr_var(name("b"))),
            vec![(name("+"), expr_lit(Literal::Int(1)))],
        )),
    ))
);

// A `case` is the last right operand of a run the same way, with its branches indented
// past the `case`'s own line. It parses without parentheses. Mutation-checked by deleting the tail alternative: `UnexpectedToken`
// on `case` (red).
test_parse_ok!(
    case_as_a_right_operand,
    r#"
    module Main exposing (..)

    main =
      1 +
        case v of
          On ->
            2

          Off ->
            3
    "#,
    module(expr_infix_chain(
        Box::new(expr_lit(Literal::Int(1))),
        vec![(
            name("+"),
            expr_case(
                Box::new(expr_var(name("v"))),
                vec![
                    case_branch(pattern_ctor(name("On")), expr_lit(Literal::Int(2))),
                    case_branch(pattern_ctor(name("Off")), expr_lit(Literal::Int(3))),
                ],
            ),
        )],
    ))
);

// A `case` in parentheses is an expression like any other (`docs/spec/expressions.md`,
// *`case … of`*): the `)` ends the branches that are open inside the parentheses. Every
// test below is mutation-checked by making `Layout::bracket_step` return `Pass` for every
// token: each goes red with `UnexpectedToken` on the `)` or `,`.
test_parse_ok!(
    parenthesised_case_as_an_argument,
    r#"
    module Main exposing (..)

    main =
      g (case v of
          On ->
            Off

          Off ->
            On)
    "#,
    module(expr_app(
        Box::new(expr_var(name("g"))),
        Box::new(expr_case(
            Box::new(expr_var(name("v"))),
            vec![
                case_branch(pattern_ctor(name("On")), expr_ctor(name("Off"))),
                case_branch(pattern_ctor(name("Off")), expr_ctor(name("On"))),
            ],
        )),
    ))
);

test_parse_ok!(
    parenthesised_case_on_one_line_of_its_last_branch,
    r#"
    module Main exposing (..)

    main =
      g (case v of
          On -> Off)
    "#,
    module(expr_app(
        Box::new(expr_var(name("g"))),
        Box::new(expr_case(
            Box::new(expr_var(name("v"))),
            vec![case_branch(
                pattern_ctor(name("On")),
                expr_ctor(name("Off")),
            )],
        )),
    ))
);

test_parse_ok!(
    parenthesised_case_as_a_whole_body,
    r#"
    module Main exposing (..)

    main =
      (case v of
        On ->
          Off)
    "#,
    module(expr_case(
        Box::new(expr_var(name("v"))),
        vec![case_branch(
            pattern_ctor(name("On")),
            expr_ctor(name("Off")),
        )],
    ))
);

test_parse_ok!(
    case_as_a_tuple_element,
    r#"
    module Main exposing (..)

    main =
      (case v of
        On ->
          1

        Off ->
          2, 3)
    "#,
    module(expr_tuple(Tuple::two(
        expr_case(
            Box::new(expr_var(name("v"))),
            vec![
                case_branch(pattern_ctor(name("On")), expr_lit(Literal::Int(1))),
                case_branch(pattern_ctor(name("Off")), expr_lit(Literal::Int(2))),
            ],
        ),
        expr_lit(Literal::Int(3)),
    )))
);

test_parse_ok!(
    case_as_the_second_tuple_element,
    r#"
    module Main exposing (..)

    main =
      (3, case v of
            On ->
              1

            Off ->
              2)
    "#,
    module(expr_tuple(Tuple::two(
        expr_lit(Literal::Int(3)),
        expr_case(
            Box::new(expr_var(name("v"))),
            vec![
                case_branch(pattern_ctor(name("On")), expr_lit(Literal::Int(1))),
                case_branch(pattern_ctor(name("Off")), expr_lit(Literal::Int(2))),
            ],
        ),
    )))
);

test_parse_ok!(
    parenthesised_case_as_an_operand,
    r#"
    module Main exposing (..)

    main =
      (case v of
        On ->
          1) + (case w of
                  Off ->
                    2)
    "#,
    module(expr_infix_chain(
        Box::new(expr_case(
            Box::new(expr_var(name("v"))),
            vec![case_branch(
                pattern_ctor(name("On")),
                expr_lit(Literal::Int(1)),
            )],
        )),
        vec![(
            name("+"),
            expr_case(
                Box::new(expr_var(name("w"))),
                vec![case_branch(
                    pattern_ctor(name("Off")),
                    expr_lit(Literal::Int(2)),
                )],
            ),
        )],
    ))
);

test_parse_ok!(
    parenthesised_case_as_a_scrutinee,
    r#"
    module Main exposing (..)

    main =
      case (case v of
              On ->
                w) of
        Off ->
          1
    "#,
    module(expr_case(
        Box::new(expr_case(
            Box::new(expr_var(name("v"))),
            vec![case_branch(pattern_ctor(name("On")), expr_var(name("w")),)],
        )),
        vec![case_branch(
            pattern_ctor(name("Off")),
            expr_lit(Literal::Int(1)),
        )],
    ))
);

// A `)` ends the `case` blocks opened inside its own parentheses and no others: here it
// ends the inner `case`, whose last branch is a parenthesised tuple, and the outer
// `case`'s branches carry on. The `,` inside the tuple is read against the tuple's `(`,
// so it leaves the branch open. Mutation-checked by popping the `case` contexts down to
// zero instead of down to the innermost bracket's depth: red, with `UnexpectedToken`.
test_parse_ok!(
    a_close_paren_ends_only_the_cases_opened_inside_it,
    r#"
    module Main exposing (..)

    main =
      case a of
        On ->
          g (case b of
              On ->
                (1, 2))

        Off ->
          h
    "#,
    module(expr_case(
        Box::new(expr_var(name("a"))),
        vec![
            case_branch(
                pattern_ctor(name("On")),
                expr_app(
                    Box::new(expr_var(name("g"))),
                    Box::new(expr_case(
                        Box::new(expr_var(name("b"))),
                        vec![case_branch(
                            pattern_ctor(name("On")),
                            expr_tuple(Tuple::two(
                                expr_lit(Literal::Int(1)),
                                expr_lit(Literal::Int(2)),
                            )),
                        )],
                    )),
                ),
            ),
            case_branch(pattern_ctor(name("Off")), expr_var(name("h"))),
        ],
    ))
);

/// A parenthesised `case` spans from the `case` keyword to the end of its last branch's
/// body: the `)` is not part of it, and nor is the layout token the `)` closed the
/// branches with (`CaseExpr` in the grammar says why that one would be wrong).
///
/// Mutation-checked by taking the span of the `case` production from an `@R` after the
/// branches: the range then runs past the branch's body, and this goes red.
#[test]
fn a_parenthesised_case_spans_to_the_end_of_its_last_branch() {
    use codespan_reporting::files::SimpleFile;

    let source = indoc::indoc! {r#"
        module Main exposing (..)

        main =
          g (case v of
              On ->
                Off)
    "#};
    let file = SimpleFile::new("Main.zel".to_string(), source.to_string());
    let module = zelkova_syntax::parser::parse(&file).expect("should parse");
    let ExpressionKind::Application(_, argument) = &module.functions[0].bindings[0].body.kind
    else {
        panic!("expected an application");
    };
    let span = argument.span.span().expect("the case has a span");

    assert_eq!(
        &source[span.start.0 as usize..span.end.0 as usize],
        "case v of\n      On ->\n        Off"
    );
}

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
/// (`type derived ...`, where `derived` is an ordinary lowercase name), print their text.
#[test]
fn stray_comma_and_name_are_named_as_written() {
    assert_eq!(
        rejection_message("module Main exposing (..)\n\nf = (1,, 2)\n"),
        "unexpected token: `,`"
    );
    assert_eq!(
        rejection_message("module Main exposing (..)\n\ntype derived Pair = Int\n"),
        "unexpected token: `derived`"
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
