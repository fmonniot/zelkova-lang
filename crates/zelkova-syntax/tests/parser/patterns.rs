//! Patterns nested inside other patterns (`docs/spec/patterns.md`, *Patterns nest* and
//! *Where a pattern is parenthesised*): a constructor as a tuple element or a record
//! pattern's entry, an applied constructor as a constructor argument, and a parenthesised
//! constructor at the head of a `case` branch; and the two list patterns, the bracket
//! pattern `[a, b]` and the cons pattern `first :: rest`, in each of those positions
//! (*List patterns*). Each test asserts the
//! `PatternKind` the source parses to, not only that it parsed; the spans are read
//! directly, since `NodeSpan`'s `PartialEq` is blind.

use super::support::*;
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser::layout::LayoutError;
use zelkova_syntax::parser::tokenizer::Token;
use zelkova_syntax::parser::*;
use zelkova_syntax::position::{BytePos, Span};
use zelkova_syntax::tuple::Tuple;

fn pattern_var(variable: &str) -> Pattern {
    Pattern::bare(PatternKind::Variable(name(variable)))
}

fn pattern_ctor_with(constructor: &str, args: Vec<Pattern>) -> Pattern {
    Pattern::bare(PatternKind::Constructor(name(constructor), args))
}

fn pattern_list(elements: Vec<Pattern>) -> Pattern {
    Pattern::bare(PatternKind::List(elements))
}

fn pattern_cons(first: Pattern, rest: Pattern) -> Pattern {
    Pattern::bare(PatternKind::Cons(Box::new(first), Box::new(rest)))
}

/// The patterns of the parameters of the module's only function, in source order.
fn parameter_patterns(source: &str) -> Vec<Pattern> {
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    let module = parse(&file)
        .unwrap_or_else(|error| panic!("expected the source to parse, got {:?}", error));
    let [function] = module.functions.as_slice() else {
        panic!("expected one function, got {:?}", module.functions);
    };
    let [binding] = function.bindings.as_slice() else {
        panic!("expected one binding, got {:?}", function.bindings);
    };
    binding.patterns.clone()
}

/// The token `source` is rejected at, the position it starts at and the tokens the parser
/// said it expected there.
fn rejected_at(source: &str) -> (Token, u32, Vec<String>) {
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    match parse(&file) {
        Ok(module) => panic!("expected a syntax error, got {:?}", module),
        Err(Error::UnexpectedToken {
            token, expected, ..
        }) => (token.value, token.span.start.0, expected),
        Err(other) => panic!("expected an unexpected token, got {:?}", other),
    }
}

/// The patterns of the `case` branches in the body of the module's only function, in
/// source order.
fn branch_patterns(source: &str) -> Vec<Pattern> {
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    let module = parse(&file)
        .unwrap_or_else(|error| panic!("expected the source to parse, got {:?}", error));
    let [function] = module.functions.as_slice() else {
        panic!("expected one function, got {:?}", module.functions);
    };
    let [binding] = function.bindings.as_slice() else {
        panic!("expected one binding, got {:?}", function.bindings);
    };
    let ExpressionKind::Case(_, branches) = &binding.body.kind else {
        panic!(
            "expected the body to be a `case`, got {:?}",
            binding.body.kind
        );
    };
    branches
        .iter()
        .map(|branch| branch.pattern.clone())
        .collect()
}

/// Where `needle` first occurs in `source`, as the span a node written there carries.
fn at(source: &str, needle: &str) -> Option<Span<BytePos>> {
    word_at(source, needle, needle)
}

/// The span of `word` written at the start of the first occurrence of `context`, for a
/// word that also occurs earlier in `source` on its own.
fn word_at(source: &str, context: &str, word: &str) -> Option<Span<BytePos>> {
    assert!(context.starts_with(word), "`{}` starts `{}`", word, context);
    let start = source.find(context).expect("source contains the fragment");
    Some(Span {
        start: BytePos(start as u32),
        end: BytePos((start + word.len()) as u32),
    })
}

/// `(On, On)`: a nullary constructor as each element of a tuple pattern, each spanning
/// its own name.
///
/// Mutation-checked by deleting `NonVariablePatternAtom`'s nullary `QualTypeIdent` alternative from
/// `grammar.lalrpop`: the source no longer parses, and the test goes red.
#[test]
fn a_nullary_constructor_is_a_tuple_element() {
    let source = indoc::indoc! {"
        module Example exposing (Flag, both)

        both pair =
          case pair of
            (On, Off) ->
              On

            _ ->
              Off
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Tuple(Tuple::two(
            pattern_ctor(name("On")),
            pattern_ctor(name("Off"))
        ))
    );
    let PatternKind::Tuple(Tuple::Two(first, second)) = &patterns[0].kind else {
        panic!("expected a two-element tuple, got {:?}", patterns[0].kind);
    };
    assert_eq!(first.span.span(), word_at(source, "On,", "On"));
    assert_eq!(second.span.span(), word_at(source, "Off)", "Off"));
    assert_eq!(patterns[1].kind, PatternKind::Anything);
}

/// `Wrapper (Circle n)`: an applied constructor as the argument of a bare one at a
/// branch's head. The parentheses group and build no node, so the inner constructor
/// spans its name and its argument, `Circle n`, which is the text
/// `canonical::Error::VariantNotFound`'s caret sits under when `Circle` does not resolve.
///
/// Mutation-checked by making `NonVariablePatternAtom`'s `"(" <p: Pattern> ")"`
/// alternative build a node spanning its parentheses
/// (`Pattern::new(NodeSpan::new(l, r), p.kind)`): the span assertion goes red.
#[test]
fn an_applied_constructor_is_a_constructor_argument() {
    let source = indoc::indoc! {"
        module Example exposing (inner)

        inner w =
          case w of
            Wrapper (Circle n) ->
              n

            _ ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Constructor(
            name("Wrapper"),
            vec![pattern_ctor_with("Circle", vec![pattern_var("n")])],
        )
    );
    let PatternKind::Constructor(_, args) = &patterns[0].kind else {
        panic!("expected a constructor pattern, got {:?}", patterns[0].kind);
    };
    assert_eq!(args[0].span.span(), at(source, "Circle n"));
    assert_eq!(patterns[0].span.span(), at(source, "Wrapper (Circle n)"));
}

/// `(Circle n)` at a branch's head: a parenthesised applied constructor reads the same
/// as the bare one, with the span of the text `Circle n`, and `Dot` after it is still a
/// nullary constructor.
///
/// Mutation-checked by making `NonVariablePatternAtom`'s `"(" <p: Pattern> ")"`
/// alternative build a node spanning its parentheses
/// (`Pattern::new(NodeSpan::new(l, r), p.kind)`): the span assertion goes red.
#[test]
fn a_parenthesised_constructor_heads_a_case_branch() {
    let source = indoc::indoc! {"
        module Example exposing (describe)

        describe shape =
          case shape of
            (Circle n) ->
              n

            Dot ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Constructor(name("Circle"), vec![pattern_var("n")])
    );
    assert_eq!(patterns[0].span.span(), at(source, "Circle n"));
    assert_eq!(
        patterns[1].kind,
        PatternKind::Constructor(name("Dot"), vec![])
    );
}

/// A constructor nested two deep in a parameter, `Wrapper (Circle n)` itself
/// parenthesised, and a parenthesised nullary constructor beside it. Both parentheses
/// are grouping, so the parameters span `Wrapper (Circle n)` and `Dot`.
///
/// Mutation-checked by making `NonVariablePatternAtom`'s `"(" <p: Pattern> ")"`
/// alternative build a node spanning its parentheses
/// (`Pattern::new(NodeSpan::new(l, r), p.kind)`): the span assertion goes red.
#[test]
fn constructors_nest_in_a_parameter() {
    let source = indoc::indoc! {"
        module Example exposing (inner)

        inner (Wrapper (Circle n)) (Dot) =
          n
    "};

    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    let module = parse(&file)
        .unwrap_or_else(|error| panic!("expected the source to parse, got {:?}", error));
    let patterns = &module.functions[0].bindings[0].patterns;

    assert_eq!(
        patterns,
        &vec![
            pattern_ctor_with(
                "Wrapper",
                vec![pattern_ctor_with("Circle", vec![pattern_var("n")])],
            ),
            pattern_ctor(name("Dot")),
        ]
    );
    assert_eq!(patterns[0].span.span(), at(source, "Wrapper (Circle n)"));
    assert_eq!(patterns[1].span.span(), word_at(source, "Dot)", "Dot"));
}

/// `(Just x, y)`: an applied constructor as a tuple element is written without
/// parentheses, since the `,` ends it. The element is one `Constructor` holding one
/// argument, spanning `Just x`.
///
/// Mutation-checked by restoring the grammar from before the tiers were split, where a
/// tuple's element is read as an argument position is: the source is rejected with
/// ``unexpected token: `,` `` and the test goes red. (Pointing the *first* element at
/// `PatternAtom` alone is no mutation: LALRPOP reports a conflict and the build fails.
/// The other elements are pinned by
/// `an_applied_constructor_is_a_later_tuple_element`.)
#[test]
fn an_applied_constructor_is_a_tuple_element() {
    let source = indoc::indoc! {"
        module Example exposing (first)

        first pair =
          case pair of
            (Just x, y) ->
              x

            _ ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Tuple(Tuple::two(
            pattern_ctor_with("Just", vec![pattern_var("x")]),
            pattern_var("y"),
        ))
    );
    let PatternKind::Tuple(Tuple::Two(first, _)) = &patterns[0].kind else {
        panic!("expected a two-element tuple, got {:?}", patterns[0].kind);
    };
    assert_eq!(first.span.span(), at(source, "Just x"));
}

/// `{ taken = Celsius t }`: an applied constructor as a record pattern's entry is
/// written without parentheses, since the `}` ends it. The entry's value is one
/// `Constructor` holding one argument, spanning `Celsius t`.
///
/// Mutation-checked by pointing `PatternField`'s value at `PatternAtom` in
/// `grammar.lalrpop`: the source no longer parses, and the test goes red.
#[test]
fn an_applied_constructor_is_a_record_pattern_entry() {
    let source = indoc::indoc! {"
        module Example exposing (degrees)

        degrees reading =
          case reading of
            { taken = Celsius t } ->
              t
    "};

    let patterns = branch_patterns(source);

    let PatternKind::Record(fields) = &patterns[0].kind else {
        panic!("expected a record pattern, got {:?}", patterns[0].kind);
    };
    let [field] = fields.as_slice() else {
        panic!("expected one entry, got {:?}", fields);
    };
    assert_eq!(field.label, name("taken"));
    assert_eq!(
        field.value.kind,
        PatternKind::Constructor(name("Celsius"), vec![pattern_var("t")])
    );
    assert_eq!(field.value.span.span(), at(source, "Celsius t"));
}

/// `Wrapper Circle n` at a branch's head: a constructor's argument is an atom, so
/// juxtaposition separates the arguments and `Wrapper` has two, `Circle` and `n`.
///
/// This pins a position that does not change, so it passes before and after the tiers
/// are split. Mutation-checked by pointing `AppliedConstructorPattern`'s arguments at
/// `Pattern` in `grammar.lalrpop`: `Circle n` would then be one argument, LALRPOP reports
/// a conflict between that and two, and the build fails.
#[test]
fn a_constructor_argument_is_an_atom() {
    let source = indoc::indoc! {"
        module Example exposing (inner)

        inner w =
          case w of
            Wrapper Circle n ->
              n

            _ ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Constructor(
            name("Wrapper"),
            vec![pattern_ctor(name("Circle")), pattern_var("n")],
        )
    );
}

/// `(a, Just b)`, `(a, Just b, c)` and `(a, b, Just c)`: an applied constructor as the
/// second element of a pair, or the second or third of a triple, is written without
/// parentheses. Each is a `Tuple` whose element at that index is one `Constructor` with
/// one argument.
///
/// Mutation-checked by pointing the second element of the two-element tuple production,
/// and then the second and third elements of the three-element one, in
/// `NonVariablePatternAtom` at `PatternAtom`: the matching case goes red with
/// ``unexpected token: `,` `` or `)`. (Unlike the first element, these do not conflict, so
/// nothing but this test notices.)
#[test]
fn an_applied_constructor_is_a_later_tuple_element() {
    let source = indoc::indoc! {"
        module Example exposing (pick)

        pick pair =
          case pair of
            (a, Just b) ->
              b

            (a, Just b, c) ->
              b

            (a, b, Just c) ->
              c

            _ ->
              One
    "};

    let patterns = branch_patterns(source);
    let just = |name: &str| pattern_ctor_with("Just", vec![pattern_var(name)]);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Tuple(Tuple::two(pattern_var("a"), just("b")))
    );
    assert_eq!(
        patterns[1].kind,
        PatternKind::Tuple(Tuple::three(pattern_var("a"), just("b"), pattern_var("c")))
    );
    assert_eq!(
        patterns[2].kind,
        PatternKind::Tuple(Tuple::three(pattern_var("a"), pattern_var("b"), just("c")))
    );

    let PatternKind::Tuple(Tuple::Two(_, second)) = &patterns[0].kind else {
        panic!("expected a two-element tuple, got {:?}", patterns[0].kind);
    };
    assert_eq!(second.span.span(), at(source, "Just b"));
    let PatternKind::Tuple(Tuple::Three(_, second, _)) = &patterns[1].kind else {
        panic!("expected a three-element tuple, got {:?}", patterns[1].kind);
    };
    assert_eq!(second.span.span(), word_at(source, "Just b, c", "Just b"));
}

/// `[]`, `[a]`, `[_, b]` and `[Circle n, _]` at a branch's head: a bracket pattern holds
/// its elements in the order written, none for `[]`, and an element is a whole pattern, so
/// the applied constructor in the last needs no parentheses. Each pattern spans its
/// brackets, and an element spans its own text.
///
/// Mutation-checked by reversing `elements` in the production (a `.reverse()` on the
/// vector `PatternKind::List` is built from): the `[_, b]` and `[Circle n, _]` cases go
/// red.
#[test]
fn a_bracket_pattern_holds_its_elements_in_order() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            [] ->
              One

            [a] ->
              One

            [_, b] ->
              One

            [Circle n, _] ->
              One

            _ ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(patterns[0].kind, PatternKind::List(vec![]));
    assert_eq!(patterns[1].kind, PatternKind::List(vec![pattern_var("a")]));
    assert_eq!(
        patterns[2].kind,
        PatternKind::List(vec![Pattern::bare(PatternKind::Anything), pattern_var("b")])
    );
    assert_eq!(
        patterns[3].kind,
        PatternKind::List(vec![
            pattern_ctor_with("Circle", vec![pattern_var("n")]),
            Pattern::bare(PatternKind::Anything),
        ])
    );
    assert_eq!(patterns[2].span.span(), at(source, "[_, b]"));
    let PatternKind::List(elements) = &patterns[3].kind else {
        panic!("expected a bracket pattern, got {:?}", patterns[3].kind);
    };
    assert_eq!(elements[0].span.span(), at(source, "Circle n"));
}

/// `[a, b,]` is rejected at the `]`: a bracket pattern has no trailing comma, as a literal
/// has none, so a comma has to be followed by another element.
///
/// Mutation-checked by reading the elements with `Comma<Pattern>` in place of
/// `CommaZeroOrMore<Pattern>`, which accepts a trailing comma: the source parses and the
/// test goes red.
#[test]
fn a_bracket_pattern_has_no_trailing_comma() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            [a, b,] ->
              One
    "};

    let (token, position, _) = rejected_at(source);

    assert_eq!(token, Token::RBracket);
    assert_eq!(
        position as usize,
        source.find("]").expect("the source has a `]`")
    );
}

/// `first :: rest` and `_ :: rest` at a branch's head: a cons pattern holds the pattern
/// for the first element and the pattern for the rest, and spans the whole of them.
///
/// Mutation-checked by building the node with its two operands swapped
/// (`Cons(Box::new(rest), Box::new(first))`): the pattern comes back as `rest :: first`.
#[test]
fn a_cons_pattern_splits_a_first_element_from_the_rest() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            first :: rest ->
              One

            _ :: tail ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Cons(
            Box::new(pattern_var("first")),
            Box::new(pattern_var("rest"))
        )
    );
    assert_eq!(patterns[0].span.span(), at(source, "first :: rest"));
    assert_eq!(
        patterns[1].kind,
        PatternKind::Cons(
            Box::new(Pattern::bare(PatternKind::Anything)),
            Box::new(pattern_var("tail"))
        )
    );
}

/// `a :: b :: rest` groups to the right, `a :: (b :: rest)`: the second cons is the first's
/// rest and spans `b :: rest`.
///
/// Mutation-checked by reading the tail as `ConsOperand` in `ConsPattern` in place of
/// `ConsTier`: the second `::` is then unexpected and the source no longer parses. A
/// left-grouping chain is not a mutation LALRPOP lets through, since `ConsOperand` has no
/// cons to be the left operand of.
#[test]
fn a_cons_chain_groups_to_the_right() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            a :: b :: rest ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Cons(
            Box::new(pattern_var("a")),
            Box::new(pattern_cons(pattern_var("b"), pattern_var("rest"))),
        )
    );
    let PatternKind::Cons(_, rest) = &patterns[0].kind else {
        panic!("expected a cons pattern, got {:?}", patterns[0].kind);
    };
    assert_eq!(rest.span.span(), at(source, "b :: rest"));
}

/// `Circle n :: rest` is `(Circle n) :: rest`: a constructor's arguments bind tighter than
/// `::`, so the first element is a constructor pattern with one argument and `rest` is not
/// an argument of it.
///
/// Mutation-checked by reading the head as `PatternAtom` in `ConsPattern`: `Circle n` is
/// no longer a head, the source does not parse and the test goes red.
#[test]
fn a_constructors_arguments_bind_tighter_than_a_cons() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            Circle n :: rest ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Cons(
            Box::new(pattern_ctor_with("Circle", vec![pattern_var("n")])),
            Box::new(pattern_var("rest")),
        )
    );
    let PatternKind::Cons(first, _) = &patterns[0].kind else {
        panic!("expected a cons pattern, got {:?}", patterns[0].kind);
    };
    assert_eq!(first.span.span(), at(source, "Circle n"));
}

/// In a declaration's head a bracket pattern is delimited and needs no parentheses, and a
/// cons pattern is parenthesised, as is an applied constructor: `total [a, b] (first ::
/// rest) (Just c)`. The parentheses build no node, so the cons spans `first :: rest`.
///
/// Mutation-checked by moving the bracket alternative out of `NonVariablePatternAtom` into
/// `ConsOperand`, which makes `[a, b]` need parentheses in a head: the source no longer
/// parses and this goes red. Making `ConsPattern` an alternative of `PatternAtom` is a
/// LALRPOP conflict, so the cons half cannot be neutralised that way; see
/// `a_cons_parameter_is_parenthesised`.
#[test]
fn a_list_pattern_is_a_parameter() {
    let source = indoc::indoc! {"
        module Example exposing (total)

        total [a, b] (first :: rest) (Just c) =
          a
    "};

    let patterns = parameter_patterns(source);

    assert_eq!(
        patterns,
        vec![
            pattern_list(vec![pattern_var("a"), pattern_var("b")]),
            pattern_cons(pattern_var("first"), pattern_var("rest")),
            pattern_ctor_with("Just", vec![pattern_var("c")]),
        ]
    );
    assert_eq!(patterns[1].span.span(), at(source, "first :: rest"));
}

/// A cons is not an argument: without parentheses in a declaration's head, `total first ::
/// rest` is rejected at the `::`, which is read as the end of the parameters.
///
/// Mutation-checked by adding a `FunBinding` alternative that reads `PlainVarIdent
/// PatternAtom ConsSeparator ConsTier` and builds the cons as the one parameter: the source
/// parses and this goes red. (Making `ConsPattern` an alternative of `PatternAtom`, or
/// making the parameters `Pattern*`, is a LALRPOP conflict, which is the grammar refusing
/// the same reading.)
#[test]
fn a_cons_parameter_is_parenthesised() {
    let source = indoc::indoc! {"
        module Example exposing (total)

        total first :: rest =
          first
    "};

    let (token, position, _) = rejected_at(source);

    assert_eq!(token, Token::Operator("::".to_owned()));
    assert_eq!(
        position as usize,
        source.find("::").expect("the source has a `::`")
    );
}

/// A bracket pattern is an atom, so it is a constructor's argument without parentheses,
/// and the argument after it is still the next one: `Pair [a] b` is a constructor with
/// two arguments.
///
/// Mutation-checked by moving the bracket alternative from `NonVariablePatternAtom` to
/// `ConsOperand`: `[a]` is no longer an argument and the source does not parse.
#[test]
fn a_bracket_pattern_is_a_constructor_argument() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f p =
          case p of
            Pair [a] b ->
              a
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Constructor(
            name("Pair"),
            vec![pattern_list(vec![pattern_var("a")]), pattern_var("b")],
        )
    );
}

/// A cons is written bare where a token ends it: as a tuple's element, a record pattern's
/// entry and a bracket pattern's element, `(a :: b, c)`, `{ xs = a :: b }` and
/// `[a :: b, c]`; and it is parenthesised as a constructor's argument, `Just (a :: b)`.
///
/// Mutation-checked by pointing the record entry's value, and then the bracket's elements,
/// at `ConsOperand` instead of `Pattern`: that case no longer parses. (A tuple's first
/// element pointed there is a LALRPOP conflict, as `an_applied_constructor_is_a_tuple_element`
/// says of an atom.)
#[test]
fn a_cons_is_a_whole_pattern() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            (a :: b, c) ->
              One

            { xs = a :: b } ->
              One

            [a :: b, c] ->
              One

            Just (a :: b) ->
              One
    "};

    let patterns = branch_patterns(source);
    let cons = || pattern_cons(pattern_var("a"), pattern_var("b"));

    assert_eq!(
        patterns[0].kind,
        PatternKind::Tuple(Tuple::two(cons(), pattern_var("c")))
    );
    let PatternKind::Record(fields) = &patterns[1].kind else {
        panic!("expected a record pattern, got {:?}", patterns[1].kind);
    };
    assert_eq!(fields[0].value.kind, cons().kind);
    assert_eq!(
        patterns[2].kind,
        PatternKind::List(vec![cons(), pattern_var("c")])
    );
    assert_eq!(
        patterns[3].kind,
        PatternKind::Constructor(name("Just"), vec![cons()])
    );
    assert_eq!(patterns[3].span.span(), at(source, "Just (a :: b)"));
}

/// A cons is a head only when it is parenthesised: `(a :: b) :: rest` is a cons whose first
/// element is a cons, and the parentheses build no node.
///
/// Mutation-checked by reading a parenthesised pattern as `"(" <p: ConsOperand> ")"`: the
/// inner cons no longer parses and this goes red. (Letting the head of `ConsPattern` be
/// `ConsTier` is a LALRPOP conflict: `a :: b :: rest` would have two groupings.)
#[test]
fn a_cons_is_a_head_in_parentheses() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          case xs of
            (a :: b) :: rest ->
              One
    "};

    let patterns = branch_patterns(source);

    assert_eq!(
        patterns[0].kind,
        PatternKind::Cons(
            Box::new(pattern_cons(pattern_var("a"), pattern_var("b"))),
            Box::new(pattern_var("rest")),
        )
    );
}

/// An operator other than `::` after a pattern is rejected at that operator, as it is
/// when there is no cons form: `xs ++ ys ->` is not a pattern. `::` is the one operator the
/// pattern grammar reads, and is read by its spelling and not looked up.
///
/// The error lists what the position takes, with `::` for the operator: the `->` that ends
/// the branch, and what an argument of `Foo` may begin with.
///
/// Mutation-checked by dropping the comparison in `ConsSeparator` so that any operator is
/// accepted: `xs ++ ys` parses as a cons and the test goes red. And by having
/// `expecting_a_cons` leave the error it is given alone, or `with_the_cons` leave `op` in
/// the list: the lists go red.
#[test]
fn only_a_double_colon_is_a_cons() {
    for (head, operator, expected_there) in [
        ("first ++ rest", "++", vec!["::", "->"]),
        ("1 + 2", "+", vec!["::", "->"]),
        (
            "Foo ++ y",
            "++",
            [&BEGINS_AN_ATOM[..], &["::", ".", "->"]].concat(),
        ),
    ] {
        let source = branch_with_head(head);
        let (token, position, expected) = rejected_at(&source);

        assert_eq!(token, Token::Operator(operator.to_owned()), "{head}");
        assert_eq!(position as usize, offset(&source, operator), "{head}");
        assert_same_tokens(&expected, &expected_there, head);
    }
}

/// The terminals a pattern that is an argument may begin with.
const BEGINS_AN_ATOM: [&str; 18] = [
    "lo_ident", "up_ident", "integer", "float", "char", "string", "(", "{", "[", "_", "left",
    "right", "non", "foreign", "unsafe", "where", "derived", "alias",
];

/// A module whose only function is a `case` with one branch, headed by `head`.
fn branch_with_head(head: &str) -> String {
    format!("module Example exposing (f)\n\nf xs =\n  case xs of\n    {head} -> One\n")
}

/// Where `needle` first starts in `source`, past the module header.
fn offset(source: &str, needle: &str) -> usize {
    let body = source.find("\n\n").expect("the source has a header");
    body + source[body..].find(needle).expect("the source has it")
}

/// Assert that `actual` holds the terminals of `wanted`, in any order.
fn assert_same_tokens(actual: &[String], wanted: &[&str], context: &str) {
    let mut actual: Vec<&str> = actual.iter().map(String::as_str).collect();
    let mut wanted = wanted.to_vec();
    actual.sort_unstable();
    wanted.sort_unstable();
    assert_eq!(actual, wanted, "{context}");
}

/// The note under the error names `::` in the words of the source, and never "an operator".
///
/// Mutation-checked by having `with_the_cons` return its argument: both notes say
/// "an operator".
#[test]
fn the_note_after_a_pattern_names_the_double_colon() {
    let note = |head: &str| {
        let file = SimpleFile::new("Main.zel".to_owned(), branch_with_head(head));
        let error = parse(&file).expect_err("the branch has no valid head");
        error.diagnostic(()).notes
    };

    assert_eq!(
        note("1 + 2"),
        vec!["we were expecting one of the following tokens: `::`, `->`".to_owned()]
    );
    assert_eq!(
        note("Foo ++ y"),
        vec![
            "we were expecting one of the following tokens: a lowercase name, an uppercase name, \
             an integer, a decimal number, a character literal, a string literal, `::`, `(`, `{`, \
             `[`, `.` followed by a name, `->`, `_`"
                .to_owned()
        ]
    );
}

/// Wherever a cons may stand, an operator that is not `::` is reported with the tokens
/// that would have been read in its place, and with none that would not: each token listed
/// is tried there, and so is each token that can end a pattern and is not listed.
///
/// Mutation-checked by having `expecting_a_cons` answer `["::"]`, or keep the empty list,
/// for a rejected operator: the first row goes red.
#[test]
fn an_operator_in_a_pattern_is_reported_with_what_the_position_takes() {
    for (body, closers) in [
        ("f xs =\n  case xs of\n    a ++ b -> One\n", &["->"][..]),
        ("f xs =\n  case xs of\n    Just a ++ b -> One\n", &["->"]),
        ("f xs =\n  case xs of\n    a :: b ++ c -> One\n", &["->"]),
        // The operator starts a line, past the column of the branches and on it.
        ("f xs =\n  case xs of\n    a\n      ++ b -> One\n", &["->"]),
        ("f xs =\n  case xs of\n    a\n    ++ b -> One\n", &["->"]),
        ("f (a ++ b) = One\n", &[")", ","]),
        ("f (a, b ++ c) = One\n", &[")", ","]),
        // No tuple has a fourth element.
        ("f (a, b, c ++ d) = One\n", &[")"]),
        ("f [a, b ++ c] = One\n", &["]", ","]),
        ("f { l = a ++ b } = One\n", &["}", ","]),
        ("f = \\(a ++ b) -> One\n", &[")", ","]),
        ("f xs =\n  let\n    _ ++ b = xs\n  in\n    One\n", &["="]),
        // `a` may also be the name of the binding, and take parameters or a signature.
        (
            "f xs =\n  let\n    a ++ b = xs\n  in\n    One\n",
            &["=", ":"],
        ),
    ] {
        let source = format!("module Example exposing (f)\n\n{body}");
        let at = offset(&source, "++");
        let (token, position, expected) = rejected_at(&source);

        assert_eq!(token, Token::Operator("++".to_owned()), "{body}");
        assert_eq!(position as usize, at, "{body}");
        assert!(expected.iter().any(|terminal| terminal == "::"), "{body}");

        for closer in ["->", ")", "]", "}", ",", "=", ":"] {
            assert_eq!(
                expected.iter().any(|terminal| terminal == closer),
                closers.contains(&closer),
                "{closer} in {expected:?} for {body}"
            );
        }

        for terminal in expected
            .iter()
            .map(String::as_str)
            .chain(["=>", "|", "+", ")", "->"])
        {
            let written = match terminal {
                "lo_ident" => "name",
                "up_ident" => "Name",
                "integer" => "1",
                "float" => "1.5",
                "char" => "'c'",
                "string" => "\"s\"",
                spelled => spelled,
            };
            let instead = format!("{}{written}{}", &source[..at], &source[at + 2..]);
            let file = SimpleFile::new("Main.zel".to_owned(), instead);
            let read = match parse(&file) {
                Ok(_) => true,
                Err(Error::UnexpectedToken { token, .. }) => token.span.start.0 as usize > at,
                Err(other) => panic!("{terminal} for {body}: {other:?}"),
            };

            assert_eq!(
                read,
                expected.iter().any(|listed| listed == terminal),
                "{terminal} for {body}"
            );
        }
    }
}

/// A token that is not an operator is reported with `::` too where a pattern could go on
/// as a cons, and with any operator where an expression could.
///
/// Mutation-checked by dropping the second branch of `expecting_a_cons`: the patterns list
/// `op`. And by having it name `::` without asking what rejects the operator it tries: the
/// expressions list `::`.
#[test]
fn an_expected_operator_is_a_double_colon_only_in_a_pattern() {
    for (body, in_a_pattern) in [
        ("f xs =\n  case xs of\n    Just y => y\n", true),
        ("f xs =\n  case xs of\n    1 - 2 -> One\n", true),
        ("f xs =\n  case xs of\n    first\n", true),
        ("f (a => b) = One\n", true),
        ("f = (x => y)\n", false),
        ("f = \\x -> x = y\n", false),
        ("f xs =\n  case xs of\n    a -> b = c\n", false),
    ] {
        let source = format!("module Example exposing (f)\n\n{body}");
        let (_, _, expected) = rejected_at(&source);
        let lists = |wanted: &str| expected.iter().any(|terminal| terminal == wanted);

        assert_eq!(lists("::"), in_a_pattern, "{expected:?} for {body}");
        assert_eq!(lists("op"), !in_a_pattern, "{expected:?} for {body}");
    }
}

/// An operator with no pattern after it is rejected at the operator, with `::` and whatever
/// ends the pattern expected, in each position a pattern has: the token the grammar stops at
/// is a later one.
///
/// Mutation-checked by having `blaming_the_operator` return the error it is given: the first
/// row goes red. And by dropping `::` from `expecting_a_cons`'s answer
/// (`with_the_cons` returning its argument): the lists go red.
#[test]
fn an_operator_with_no_pattern_after_it_is_what_is_rejected() {
    for (body, operator, wanted) in [
        (
            "f xs =\n  case xs of\n    a ++ -> One\n",
            "++",
            &["::", "->"][..],
        ),
        ("f xs =\n  case xs of\n    a ++\n", "++", &["::", "->"]),
        (
            "f xs =\n  case xs of\n    a ++\n\ng = One\n",
            "++",
            &["::", "->"],
        ),
        (
            "f xs =\n  case xs of\n    a :: b ++ -> One\n",
            "++",
            &["::", "->"],
        ),
        (
            "f xs =\n  case xs of\n    a ++ - b -> One\n",
            "++",
            &["::", "->"],
        ),
        // `++` begins no pattern, so the `+` before it is the mistake.
        (
            "f xs =\n  case xs of\n    a + ++ b -> One\n",
            "+",
            &["::", "->"],
        ),
        ("f (a ++) = One\n", "++", &["::", ")", ","]),
        ("f (a, b ++) = One\n", "++", &["::", ")", ","]),
        ("f [a ++] = One\n", "++", &["::", "]", ","]),
        ("f { l = a ++ } = One\n", "++", &["::", "}", ","]),
        ("f = \\(a ++) -> One\n", "++", &["::", ")", ","]),
        (
            "f xs =\n  let\n    _ ++ = xs\n  in\n    One\n",
            "++",
            &["::", "="],
        ),
    ] {
        let source = format!("module Example exposing (f)\n\n{body}");
        let (token, position, expected) = rejected_at(&source);

        assert_eq!(token, Token::Operator(operator.to_owned()), "{body}");
        assert_eq!(position as usize, offset(&source, operator), "{body}");
        assert_same_tokens(&expected, wanted, body);
    }
}

/// A token rejected after an operator that stands for no cons is still what the error is at:
/// after `::`, after `-`, and after an operator in an expression, a type, an `infix`
/// declaration or an `exposing` list.
///
/// Mutation-checked by having `blaming_the_operator` move the error without asking what
/// rejects the operator: the expressions go red.
#[test]
fn a_token_after_an_operator_that_is_no_cons_is_what_is_rejected() {
    let arrow = Token::Arrow;
    for (body, token, at) in [
        (
            "f xs =\n  case xs of\n    a :: -> One\n",
            arrow.clone(),
            "->",
        ),
        (
            "f xs =\n  case xs of\n    a - -> One\n",
            Token::Minus,
            "- ->",
        ),
        ("f (a -) = One\n", Token::Minus, "-)"),
        ("f x = (x ++)\n", Token::RPar, ")\n"),
        ("f x = [x ++, x]\n", Token::Comma, ", x]"),
        ("f x = x ++ -> x\n", arrow.clone(), "->"),
        (
            "f x =\n  case x of\n    a -> a ++ = a\n",
            Token::Equal,
            "= a\n",
        ),
        (
            "f x =\n  let\n    y = x ++\n  in\n    y\n",
            Token::CloseBlock,
            "in\n",
        ),
        (
            "f : Int ++ -> Int\n",
            Token::Operator("++".to_owned()),
            "++",
        ),
        ("infix left 5 (++ =) = f\n", Token::Equal, "=) ="),
    ] {
        let source = format!("module Example exposing (f)\n\n{body}");
        let (rejected, position, _) = rejected_at(&source);

        assert_eq!(rejected, token, "{body}");
        assert_eq!(position as usize, offset(&source, at), "{body}");
    }

    let source = "module Example exposing ((++ ,), f)\n\nf = One\n";
    let (rejected, position, _) = rejected_at(source);
    assert_eq!(rejected, Token::Comma);
    assert_eq!(position as usize, source.find(",)").expect("it is there"));
}

/// Each operator in a pattern is one error, and the declarations around it are still read.
///
/// Mutation-checked by accepting any operator in `ConsSeparator`: nothing fails.
#[test]
fn an_operator_in_a_pattern_is_one_error() {
    let source = indoc::indoc! {"
        module Example exposing (..)

        f (a ++ b) = One

        g = One

        h xs =
          case xs of
            1 + 2 + 3 -> One
            a ++ b -> One
    "};
    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    let parsed = parse_recovering(&file);

    assert_eq!(parsed.failures.len(), 2, "{:?}", parsed.failures);
    let module = parsed.module.expect("the header parses");
    assert!(module.functions.iter().any(|f| f.name == name("g")));
}

/// A line that continues the one above it is still explained as the layout mistake it is
/// when it holds a cons pattern.
///
/// Mutation-checked by having `expecting_a_cons` keep only `::` of the list it returns:
/// the indented declaration is an unexpected `=`.
#[test]
fn a_line_with_a_cons_pattern_keeps_its_layout_explanation() {
    let error = |body: &str| {
        let source = format!("module Example exposing (f)\n\n{body}");
        parse(&SimpleFile::new("Main.zel".to_owned(), source)).expect_err("a layout mistake")
    };

    let declaration = error("f = One\n  g (a :: b) = a\n");
    assert!(
        matches!(
            declaration,
            Error::Layout(LayoutError::IndentedDeclaration { .. })
        ),
        "{declaration:?}"
    );

    let branch = error("f xs =\n  case xs of\n    [] -> One\n      a :: b -> a\n");
    assert!(
        matches!(branch, Error::Layout(LayoutError::MisalignedBranch { .. })),
        "{branch:?}"
    );
}

/// `let first :: rest = xs in first` reads the cons as a destructuring binding's
/// pattern, as a tuple or an applied constructor is: the grammar accepts it and whether it
/// can fail is canonicalization's question.
///
/// Mutation-checked by dropping `ConsPattern` from `LetPattern`: the source no longer parses.
#[test]
fn a_cons_is_a_let_pattern() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f xs =
          let
            first :: rest = xs
          in
            first
    "};

    let file = SimpleFile::new("Main.zel".to_owned(), source.to_owned());
    let module = parse(&file)
        .unwrap_or_else(|error| panic!("expected the source to parse, got {:?}", error));
    let ExpressionKind::Let(bindings, _) = &module.functions[0].bindings[0].body.kind else {
        panic!("expected a `let`");
    };
    let [LetBinding::Destructure { pattern, .. }] = bindings.as_slice() else {
        panic!("expected one destructuring binding, got {:?}", bindings);
    };

    assert_eq!(
        pattern.kind,
        PatternKind::Cons(
            Box::new(pattern_var("first")),
            Box::new(pattern_var("rest"))
        )
    );
}
