//! Patterns nested inside other patterns (`docs/spec/patterns.md`, *Patterns nest* and
//! *Where a pattern is parenthesised*): a constructor as a tuple element or a record
//! pattern's entry, an applied constructor as a constructor argument, and a parenthesised
//! constructor at the head of a `case` branch. Each test asserts the
//! `PatternKind` the source parses to, not only that it parsed; the spans are read
//! directly, since `NodeSpan`'s `PartialEq` is blind.

use super::support::*;
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser::*;
use zelkova_syntax::position::{BytePos, Span};
use zelkova_syntax::tuple::Tuple;

fn pattern_var(variable: &str) -> Pattern {
    Pattern::bare(PatternKind::Variable(name(variable)))
}

fn pattern_ctor_with(constructor: &str, args: Vec<Pattern>) -> Pattern {
    Pattern::bare(PatternKind::Constructor(name(constructor), args))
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
