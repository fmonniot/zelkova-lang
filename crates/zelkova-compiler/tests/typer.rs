//! Layer 2: Type checker expectation tests.
//!
//! These tests go through the full `check_module` pipeline (parse →
//! canonicalize → type_check → exhaustiveness), which is the same path that
//! Layer 3 pipeline tests use. The difference is that these tests assert on
//! *type-level* properties — a type mismatch should become an error, an
//! identity function should produce a polymorphic type, etc. A failure here
//! can implicate canonicalization or `typer::type_check`, since both run on
//! the way to the assertion.

use std::collections::HashMap;
use std::ops::Range;

use zelkova_compiler::dependencies::Outcome;
use zelkova_compiler::ir::{Solved, TypedTerm, TypedTermKind};
use zelkova_compiler::name::Name;
use zelkova_compiler::{
    CompilationError, PhaseError, SpanLabel, check_module, check_module_recovering, typer,
};

mod support;

use support::*;

fn run(
    source: &str,
) -> Result<zelkova_compiler::CheckedModule, zelkova_compiler::CompilationError> {
    let parsed = parse_source(source);
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    check_module(&test_package(), &interfaces, &parsed)
}

/// What the typer solved for `source`, one entry per declaration.
///
/// Goes through `canonicalize` and `typer::type_check` directly rather than through
/// [`run`], which reshapes what the typer solved into an `ir::Module` and keeps only
/// the declarations that have one — these tests are about the entries themselves,
/// including the ones that never become a declaration.
fn solved(source: &str) -> HashMap<Name, Solved> {
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    typer::type_check(&canonical, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to type check, got {:?}", errors))
}

/// `std/core`'s own `Basics`, with the modules under it, and the `Char` double: the
/// interfaces a test needs when what it checks reads a class of the real `Basics` —
/// a prefix negation, which applies `Basics.negate`, the `Number` member.
fn core_interfaces() -> HashMap<Name, zelkova_compiler::Interface> {
    let mut interfaces = core_basics_interfaces();
    let (name, interface) = char_interface();
    interfaces.insert(name, interface);
    interfaces
}

/// [`run`], against [`core_interfaces`].
fn run_with_core(
    source: &str,
) -> Result<zelkova_compiler::CheckedModule, zelkova_compiler::CompilationError> {
    check_module(&test_package(), &core_interfaces(), &parse_source(source))
}

/// [`one_type_error`], against [`core_interfaces`].
fn one_core_type_error(source: &str) -> typer::Error {
    match run_with_core(source) {
        Err(CompilationError::Type(mut errors, _)) => {
            assert_eq!(errors.len(), 1, "expected one type error, got {:?}", errors);
            errors.remove(0)
        }
        Ok(_) => panic!("expected a type error, but the module checked"),
        Err(other) => panic!("expected a type error, got {:?}", other),
    }
}

/// The one declaration named `name`, which the typer typed.
fn typed_declaration<'a>(solved: &'a HashMap<Name, Solved>, name: &str) -> &'a TypedTerm {
    solved
        .get(&Name::new(name))
        .unwrap_or_else(|| panic!("`{}` should be in the solved types, got {:?}", name, solved))
        .typed()
        .unwrap_or_else(|| panic!("`{}` should have been typed", name))
}

/// The type errors `source` produced, insisting that they *are* type errors.
///
/// `is_err()` on its own cannot tell "the type checker rejected this" from "it never
/// got that far": a source that fails to canonicalize — a misspelt constructor, an
/// import that does not resolve — also returns `Err`, and would keep a test green
/// while the phase it is about did nothing at all.
fn type_errors(source: &str) -> Vec<typer::Error> {
    match run(source) {
        Ok(_) => panic!("expected a type error, but the module checked"),
        Err(CompilationError::Type(errors, _)) => errors,
        Err(other) => panic!("expected a type error, got {:?}", other),
    }
}

/// Exactly one type error, which is what every source in this file is written to
/// produce: several would make "the first label" an accident of iteration order.
fn one_type_error(source: &str) -> typer::Error {
    let mut errors = type_errors(source);
    assert_eq!(errors.len(), 1, "expected one type error, got {:?}", errors);
    errors.remove(0)
}

/// The byte range of `needle` in `source`, which is what a label carries.
///
/// Computed from the source rather than written down, so editing a test's source
/// cannot leave a stale offset silently passing.
fn range_of(source: &str, needle: &str) -> Range<usize> {
    let start = source
        .find(needle)
        .unwrap_or_else(|| panic!("`{}` is not in the source", needle));
    assert_eq!(
        source[start + 1..].find(needle),
        None,
        "`{}` must occur once for the range to be unambiguous",
        needle
    );
    start..(start + needle.len())
}

/// The byte range of `needle` within the unique occurrence of `context`.
///
/// For text that is not unique in the file on its own — the `1` in a `case`'s
/// scrutinee, the `not` in `result = not 42` — but is unique inside a phrase that is.
fn range_within(source: &str, context: &str, needle: &str) -> Range<usize> {
    let outer = range_of(source, context);
    let inner = range_of(&source[outer.clone()], needle);

    (outer.start + inner.start)..(outer.start + inner.end)
}

fn ranges(labels: &[SpanLabel]) -> Vec<Range<usize>> {
    labels.iter().map(|l| l.span.to_range()).collect()
}

// ── Polymorphic identity ──────────────────────────────────────────────────────

/// An identity function with annotation `a -> a` should type-check.
#[test]
fn identity_function_types() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        identity : a -> a
        identity x = x
    "#};
    assert!(run(source).is_ok(), "identity : a -> a should type-check");
}

// ── An annotation's variables are rigid ───────────────────────────────────────

/// An annotation's variable stands for every type a caller may choose, so a body that
/// always returns one particular type does not honour `f : a -> a`: the error is the
/// variable's, names the type the body needed, and has the annotation as its explanation.
///
/// Mutation-checked by making `make_rigid` return its type unchanged in
/// `value_to_term_and_annotation`: `a` is solved to `T` and `one_type_error` panics.
#[test]
fn an_annotation_variable_cannot_be_solved_to_a_type() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type T
          = C

        f : a -> a
        f x =
          C
    "#};

    let error = one_type_error(source);
    assert_eq!(
        rigid_variable_of(&error),
        ("a".to_string(), "T".to_string())
    );
    assert_eq!(
        error.message(),
        "`a` stands for any type, but here it would have to be `T`"
    );
    // The caret is where the body disagrees, and the annotation is named beside it.
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "x =\n  C", "C"),
            range_of(source, "f : a -> a"),
        ]
    );
    assert_eq!(
        error.labels()[1].message,
        "expected because of this type annotation"
    );
    assert!(
        error.notes().contains(
            &"a declaration's body must have the type its annotation declares".to_string()
        ),
        "{:?}",
        error.notes()
    );
}

/// The honest polymorphic identity checks: its body works for any `a`, so the rigid
/// variable is never asked to be anything but itself.
///
/// Mutation-checked together with the test above: refusing to unify a rigid variable with
/// itself (deleting the `left == right` arm of `unify_one_constraint`) makes this one
/// fail with a `RigidVariable` error for `a` against `a`.
#[test]
fn an_honest_polymorphic_identity_checks() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : a -> a
        f x =
          x
    "#};

    let solved = solved(source);
    assert_eq!(format!("{}", typed_declaration(&solved, "f").tpe), "a -> a");
}

/// Two variables of one annotation are two rigid variables: a body that returns the second
/// where the first was promised is an error naming both.
///
/// Mutation-checked by letting `unify_one_constraint` solve one rigid variable to another:
/// `one_type_error` panics.
#[test]
fn two_annotation_variables_are_not_one() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        pick : a -> b -> a
        pick x y =
          y
    "#};

    let error = one_type_error(source);
    let (variable, tpe) = rigid_variable_of(&error);
    assert!(
        (variable.as_str(), tpe.as_str()) == ("a", "b")
            || (variable.as_str(), tpe.as_str()) == ("b", "a"),
        "got `{}` against `{}`",
        variable,
        tpe
    );
}

// ── Int literal type ──────────────────────────────────────────────────────────

/// A constant `42` should have type `Int`.
#[test]
fn int_literal_has_type_int() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        answer : Int
        answer = 42
    "#};
    assert!(run(source).is_ok(), "answer : Int = 42 should type-check");
}

// ── Function application ──────────────────────────────────────────────────────

/// Applying a `Bool -> Bool` function to a `Bool` should yield `Bool`.
#[test]
fn function_application_types() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        not : Bool -> Bool
        not b = b
        result : Bool
        result = not True
    "#};
    assert!(run(source).is_ok(), "not applied to Bool should type-check");
}

/// `true` and `false` are ordinary lowercase names: a top-level value, a parameter
/// and a reference to either, with no `Bool` anywhere.
///
/// Mutation-checked by restoring `"true"` and `"false"` to the tokenizer's `keyword`
/// table: the source no longer parses and `run` is never reached.
#[test]
fn true_and_false_are_ordinary_names() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        true : Int
        true = 1
        f : Int -> Int
        f false = false
        g : Int
        g = f true
    "#};
    assert!(run(source).is_ok(), "{:?}", run(source).err());

    let solved = solved(source);
    assert_eq!(format!("{}", typed_declaration(&solved, "true").tpe), "Int");
    assert_eq!(format!("{}", typed_declaration(&solved, "g").tpe), "Int");
}

/// `Basics.True` written qualified is the `Bool` an `if` asks for.
///
/// Mutation-checked by having `typer::bool_type` name a `Basics.Boolean` instead:
/// the condition is then a `Basics.Bool` that does not match it.
#[test]
fn if_condition_may_be_basics_true() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        answer : Int
        answer = if Basics.True then 1 else 2
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

// ── Type mismatch: annotation vs body ────────────────────────────────────────

/// A function annotated `Int -> Int` whose body returns a `Char` should fail, with
/// the caret under the body rather than across the declaration.
///
/// The parameter is what makes this different from the declaration-level example in
/// `annotation_mismatch_points_at_the_expression_and_the_annotation`: the annotation
/// is `Int -> Int`, so the type the body is held to is a *component* of it, reached
/// by decomposing the constraint that gives the function its shape. If that
/// decomposition dropped the origin, the caret would land on the whole function.
///
/// Mutation-checked by having the `Fun`/`Fun` arm of `unify_one_constraint` build
/// fresh constraints instead of `constraint.component(..)`: the primary label moves
/// off `'a'`.
#[test]
fn type_mismatch_annotation_vs_body() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : Int -> Int
        bad x = 'a'
    "#};
    let error = one_type_error(source);

    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "'a'"),
            range_of(source, "bad : Int -> Int")
        ],
        "expected a caret under the body and the annotation behind it"
    );
}

/// A body that is a bare constructor is blamed at the constructor, with the annotation
/// behind it, as a literal body is: `constraint::collect` writes no equation for a name, so
/// the annotation's own is what carries the name's span.
///
/// Mutation-checked by having `constraint::annotation_equations` always answer the one
/// equation blamed on the annotation: only `answer : Int` is labelled.
#[test]
fn a_mistyped_bare_constructor_body_is_blamed_on_the_constructor() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        answer : Int
        answer = True
    "#};
    let error = one_type_error(source);

    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(source, "True"), range_of(source, "answer : Int")],
        "expected a caret under the constructor and the annotation behind it"
    );
}

/// What a module of the tests below declares beside the declaration under test.
const BARE_BODY_PRELUDE: &str = indoc::indoc! {r#"
    module Test exposing ()
    import Maybe
    type Color = Red | Blue
    type Box a = Empty | Full a
    class Named a where
      named : a -> Int
      thing : a
    infix left 6 (+++) = plus
    plus : Int -> Int -> Int
    plus a b = 1
    other : Int
    other = 1
    inferred = Red
"#};

/// The one type error of `declaration` after [`BARE_BODY_PRELUDE`], and its labels as
/// whether each is primary, its message, and the text it is under.
fn bare_body_error(declaration: &str) -> (typer::Error, Vec<(bool, String, String)>) {
    let source = format!("{}{}\n", BARE_BODY_PRELUDE, declaration);
    let interfaces = HashMap::from([
        basics_interface(),
        char_interface(),
        list_interface(),
        maybe_interface(),
    ]);
    match check_module(&test_package(), &interfaces, &parse_source(&source)) {
        Err(CompilationError::Type(mut errors, _)) => {
            assert_eq!(errors.len(), 1, "{}: {:?}", declaration, errors);
            let error = errors.remove(0);
            let labels = error
                .labels()
                .into_iter()
                .map(|l| (l.primary, l.message, source[l.span.to_range()].to_string()))
                .collect();
            (error, labels)
        }
        Ok(_) => panic!("expected a type error, but `{}` checked", declaration),
        Err(other) => panic!(
            "expected a type error of `{}`, got {:?}",
            declaration, other
        ),
    }
}

/// Every kind of bare name a body can be, under every kind of binding that declares its
/// body's type, is blamed at the name, and what declared the type is behind it. The note
/// still states the rule the declared type stands for.
///
/// Mutation-checked, each red on its own: having `constraint::annotation_equations` always
/// answer the one equation blamed on the annotation (every row); having it take no parameter
/// off (the rows with a parameter); not calling `rewritten` in it (no secondary label);
/// drawing the name's side even under text already labelled (the rows with a parameter or a
/// `let` function);
/// answering the annotation's one equation in `constraint::let_binding_equations` (the `let`
/// rows).
#[test]
fn a_mistyped_bare_name_body_is_blamed_on_the_name() {
    let annotation = "a declaration's body must have the type its annotation declares";
    let instance = "an instance's binding must have the type its class gives the member, at the type the instance is for";
    let derivation = "a derivation's binding has the type its role gives it over the type the member answers with";

    // The declaration, the name, what is behind it, the message and the rule.
    let cases = [
        (
            "m : Int\nm = Empty",
            "Empty",
            "m : Int",
            "cannot match `Int` with `Box t",
            annotation,
        ),
        (
            "m : Color\nm = other",
            "other",
            "m : Color",
            "cannot match `Color` with `Int`",
            annotation,
        ),
        // A name whose own declaration has no annotation.
        (
            "m : Int\nm = inferred",
            "inferred",
            "m : Int",
            "cannot match `Int` with `Color`",
            annotation,
        ),
        (
            "m : Color\nm = Maybe.Nothing",
            "Maybe.Nothing",
            "m : Color",
            "cannot match `Color` with `Maybe t",
            annotation,
        ),
        (
            "m : Color\nm = Maybe.withDefault",
            "Maybe.withDefault",
            "m : Color",
            "cannot match `Color` with `t",
            annotation,
        ),
        (
            "m : Color\nm = (+++)",
            "(+++)",
            "m : Color",
            "cannot match `Color` with `Int -> Int -> Int`",
            annotation,
        ),
        // Parentheses are not part of what the caret is under, nor in its way.
        (
            "m : Int\nm = ((Red))",
            "Red",
            "m : Int",
            "cannot match `Int` with `Color`",
            annotation,
        ),
        // A member's use also requires an instance, which `Color` has none of: the
        // mismatch is the one error.
        (
            "m : Color -> Color\nm = named",
            "named",
            "m : Color -> Color",
            "cannot match `Color` with `Int`",
            annotation,
        ),
        // A parameter, and a name under parameters.
        (
            "f : Int -> Char\nf x = x",
            "x",
            "f : Int -> Char",
            "cannot match `Char` with `Int`",
            annotation,
        ),
        (
            "f : Int -> Color -> Int\nf x y = y",
            "y",
            "f : Int -> Color -> Int",
            "cannot match `Int` with `Color`",
            annotation,
        ),
        (
            "f : Int -> Int -> Int\nf x = x",
            "x",
            "f : Int -> Int -> Int",
            "cannot match `Int -> Int` with `Int`",
            annotation,
        ),
        (
            "f : Int -> Char\nf = \\x -> x",
            "x",
            "f : Int -> Char",
            "cannot match `Char` with `Int`",
            annotation,
        ),
        // A rigid variable, against another and against a type.
        (
            "f : a -> b\nf x = x",
            "x",
            "f : a -> b",
            "`b` stands for any type, but here it would have to be `a`",
            annotation,
        ),
        (
            "m : a\nm = Red",
            "Red",
            "m : a",
            "`a` stands for any type, but here it would have to be `Color`",
            annotation,
        ),
        // An annotated `let` binding.
        (
            "m =\n  let\n    g : Int\n    g = Red\n  in\n    g",
            "Red",
            "g : Int",
            "cannot match `Int` with `Color`",
            annotation,
        ),
        (
            "m =\n  let\n    g : Int -> Color\n    g x = x\n  in\n    g",
            "x",
            "g : Int -> Color",
            "cannot match `Color` with `Int`",
            annotation,
        ),
        // An instance's binding.
        (
            "instance Named Color where\n  named c = 1\n  thing = other",
            "other",
            "instance Named Color where",
            "cannot match `Color` with `Int`",
            instance,
        ),
        (
            "instance Named Color where\n  named c = c\n  thing = Red",
            "c",
            "instance Named Color where",
            "cannot match `Int` with `Color`",
            instance,
        ),
        // A derivation's binding.
        (
            "class Same a where\n  same : a -> a -> Int\n\n  derived same\n    matched = Red\n    differed _ _ = 0\n    combine first rest = rest",
            "Red",
            "derived same",
            "cannot match `Int` with `Color`",
            derivation,
        ),
    ];

    for (declaration, name, declared, message, rule) in cases {
        let (error, labels) = bare_body_error(declaration);

        let explains = if rule == annotation {
            "expected because of this type annotation"
        } else if rule == instance {
            "expected because this instance gives the member this type"
        } else {
            "expected because this derivation gives the binding this type"
        };
        assert_eq!(
            labels,
            vec![
                (true, "this value".to_string(), name.to_string()),
                (false, explains.to_string(), declared.to_string()),
            ],
            "{}",
            declaration
        );
        assert!(
            error.message().starts_with(message),
            "{}: {}",
            declaration,
            error.message()
        );
        assert!(
            error.notes().contains(&rule.to_string()),
            "{}: {:?}",
            declaration,
            error.notes()
        );
    }
}

/// `[]` is a constructor to the typer and a list to the user, who wrote no name: it is
/// blamed where a name is, in words that are true of a list.
///
/// Mutation-checked by having `constraint::annotation_equations` always answer the one
/// equation blamed on the annotation, and by having `Reason::Name` say `this name`.
#[test]
fn a_mistyped_empty_list_body_is_not_called_a_name() {
    for (declaration, declared) in [
        ("m : Int\nm = []", "m : Int"),
        ("f : Int -> Int\nf x = []", "f : Int -> Int"),
        (
            "m =\n  let\n    g : Int\n    g = []\n  in\n    g",
            "g : Int",
        ),
    ] {
        let (_, labels) = bare_body_error(declaration);
        assert_eq!(
            labels,
            vec![
                (true, "this value".to_string(), "[]".to_string()),
                (
                    false,
                    "expected because of this type annotation".to_string(),
                    declared.to_string()
                ),
            ],
            "{}",
            declaration
        );
    }
}

/// A name's type usually comes from other text than the annotation its body is held to,
/// and both are labelled: the annotation as what is expected, and what gave the name the
/// type that disagrees with it.
///
/// Mutation-checked by answering `None` in `typer::Origin::name_explanation`: each row
/// loses its last label.
#[test]
fn a_mistyped_bare_name_also_shows_where_its_type_came_from() {
    for (declaration, name, declared, from) in [
        (
            "f x =\n  let\n    a : Int\n    a = x\n    b : Char\n    b = x\n  in\n    a",
            "x",
            "b : Char",
            "a : Int",
        ),
        (
            "f : Int -> Char\nf x =\n  let\n    g : Char\n    g = x\n  in\n    g",
            "x",
            "g : Char",
            "f : Int -> Char",
        ),
        (
            "f x =\n  case x of\n    Red ->\n      let\n        b : Char\n        b = x\n      in\n        b\n    _ -> 'a'",
            "x",
            "b : Char",
            "Red",
        ),
    ] {
        let (_, labels) = bare_body_error(declaration);
        assert_eq!(
            labels,
            vec![
                (true, "this value".to_string(), name.to_string()),
                (
                    false,
                    "expected because of this type annotation".to_string(),
                    declared.to_string()
                ),
                (
                    false,
                    "its type comes from here".to_string(),
                    from.to_string()
                ),
            ],
            "{}",
            declaration
        );
    }
}

/// A bare accessor body of a type that is not a function is blamed at the accessor, under
/// every kind of binding that declares its body's type, and what declared the type is behind
/// it, with its rule.
///
/// Mutation-checked, each red on its own: having `constraint::annotation_equations` treat
/// only a name this way (every row), and answering the annotation's one equation in
/// `constraint::let_binding_equations` (the `let` rows).
#[test]
fn a_mistyped_bare_accessor_body_is_blamed_on_the_accessor() {
    let annotation = (
        "expected because of this type annotation",
        "a declaration's body must have the type its annotation declares",
    );
    let instance = (
        "expected because this instance gives the member this type",
        "an instance's binding must have the type its class gives the member, at the type the instance is for",
    );
    let derivation = (
        "expected because this derivation gives the binding this type",
        "a derivation's binding has the type its role gives it over the type the member answers with",
    );

    // The declaration, what is behind the accessor, the message, and how it is explained.
    let cases = [
        (
            "f : Int\nf = .x",
            "f : Int",
            "cannot match `Int` with `t",
            annotation,
        ),
        // Under a parameter, and under a lambda.
        (
            "f : Int -> Color\nf n = .x",
            "f : Int -> Color",
            "cannot match `Color` with `t",
            annotation,
        ),
        (
            "f : Int -> Color\nf = \\n -> .x",
            "f : Int -> Color",
            "cannot match `Color` with `t",
            annotation,
        ),
        // An annotated `let` binding, with and without a parameter.
        (
            "m =\n  let\n    g : Int\n    g = .x\n  in\n    g",
            "g : Int",
            "cannot match `Int` with `t",
            annotation,
        ),
        (
            "m =\n  let\n    g : Int -> Color\n    g n = .x\n  in\n    g",
            "g : Int -> Color",
            "cannot match `Color` with `t",
            annotation,
        ),
        // An instance's binding.
        (
            "instance Named Color where\n  named c = 1\n  thing = .x",
            "instance Named Color where",
            "cannot match `Color` with `t",
            instance,
        ),
        // A derivation's binding.
        (
            "class Same a where\n  same : a -> a -> Int\n\n  derived same\n    matched = .x\n    differed _ _ = 0\n    combine first rest = rest",
            "derived same",
            "cannot match `Int` with `t",
            derivation,
        ),
    ];

    for (declaration, declared, message, (explains, rule)) in cases {
        let (error, labels) = bare_body_error(declaration);
        assert_eq!(
            labels,
            vec![
                (true, "this value".to_string(), ".x".to_string()),
                (false, explains.to_string(), declared.to_string()),
            ],
            "{}",
            declaration
        );
        assert!(
            error.message().starts_with(message),
            "{}: {}",
            declaration,
            error.message()
        );
        assert!(
            error.notes().contains(&rule.to_string()),
            "{}: {:?}",
            declaration,
            error.notes()
        );
    }
}

/// A bare name that is a branch or a clause's body is blamed as that, by the construct
/// around it, and an unannotated declaration's bare body is not blamed for the uses of it.
///
/// Mutation-checked by having `constraint::walk` give an `if` and a `case` branch the
/// span of the whole expression: the branch rows go red.
#[test]
fn a_mistyped_bare_name_in_a_branch_is_blamed_as_the_branch() {
    for (declaration, message) in [
        (
            "m : Int\nm = if True then 1 else Red",
            "this branch of the `if`",
        ),
        (
            "f : Int -> Int\nf x =\n  case x of\n    1 -> Red\n    _ -> 2",
            "this branch of the `case`",
        ),
        (
            "f : Int -> Int\nf 1 = Red\nf _ = 2",
            "the body of this clause",
        ),
    ] {
        let (_, labels) = bare_body_error(declaration);
        let annotation = declaration.lines().next().unwrap_or_default();
        assert_eq!(
            labels,
            vec![
                (true, message.to_string(), "Red".to_string()),
                (
                    false,
                    "expected because of this type annotation".to_string(),
                    annotation.to_string()
                ),
            ],
            "{}",
            declaration
        );
    }

    let (_, labels) = bare_body_error("m = if inferred then 1 else 2");
    assert_eq!(
        labels,
        vec![(true, "this condition".to_string(), "inferred".to_string())]
    );
}

// ── Where a type error points ─────────────────────────────────────────────────

/// `ERR-4`'s worked example: the caret goes under `'a'`, and `Int` is explained by
/// the annotation on the line above.
///
/// Every part of this is a claim about a different link in the chain. The primary
/// range says the term language carried the canonical spans down into the
/// constraints. The secondary range says the substitution that solved the branch's
/// type remembered which constraint solved it, and that following that chain back
/// arrives at the annotation rather than at the `if` in between. The `primary` flags
/// say which of the two is the error and which is the context — codespan renders them
/// differently, and swapping them would tell the reader to go and change the
/// annotation.
///
/// The `1` in the true branch is deliberately not named anywhere: it is an `Int`,
/// which the declaration's annotation accepts, so only one of the two branches is
/// wrong and only one caret is right.
///
/// Mutation-checked three ways, each red on its own: giving every `Term` built by
/// `canonical_expr_to_term` a `NodeSpan::none()` (the labels fall back to the whole
/// declaration); pushing the annotation constraint after the body's in
/// `infer_annotated` (the primary lands on the `if` rather than on `'a'`); and
/// making `Substitution::apply_ranked` keep the constraint's origin unchanged (the secondary
/// label disappears).
#[test]
fn annotation_mismatch_points_at_the_expression_and_the_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        answer : Int
        answer = if True then 1 else 'a'
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![range_of(source, "'a'"), range_of(source, "answer : Int")],
        "expected a caret under `'a'` and the annotation behind it"
    );
    assert!(labels[0].primary, "`'a'` is what has to change");
    assert!(
        !labels[1].primary,
        "the annotation is context, not the error"
    );

    assert_eq!(error.message(), "cannot match `Int` with `Char`");
    assert!(
        error
            .notes()
            .iter()
            .any(|n| n.contains("declaration of `answer`")),
        "the declaration should still be named for a reader with no carets, got {:?}",
        error.notes()
    );
}

/// A `let` whose body is a name is blamed at the body, which is the text its label
/// describes. A name has no equation of its own, so the `let`'s is what fails.
///
/// Mutation-checked by giving the `Reason::LetBody` equation the `let`'s span: the primary
/// label runs from `let` to `Red`.
#[test]
fn let_body_mismatch_points_at_the_body() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Color = Red

        f : Int
        f =
          let
            y = 1
          in
            Red
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![
            range_within(source, "    Red", "Red"),
            range_of(source, "f : Int")
        ]
    );
    assert_eq!(labels[0].message, "the body of this `let`");
    assert!(labels[0].primary);
    assert!(!labels[1].primary);
    assert_eq!(error.message(), "cannot match `Int` with `Color`");
}

/// An argument of the wrong type is explained by the *function*, not by whatever
/// annotation happens to be in scope.
///
/// `42` has to be a `Bool` because `not : Bool -> Bool`. The annotation on `result`
/// is not load-bearing for it at all: change it to `Char` and the argument still has
/// to be a `Bool`. Pointing a reader at `result : Bool` sends them to edit a line
/// that will not help.
///
/// The proof that the annotation is not the answer is the same source without one —
/// `unannotated_application_mismatch_blames_the_function_too` below — which has
/// nothing else it could possibly name. The two must agree, and before the side
/// tracking in `Origin` they did not: the annotated form walked the chain of
/// substitutions one link too far and blamed the annotation.
///
/// Mutation-checked by making `Origin::cause_of` ignore the side it is given and
/// return `self.explanation()` whichever it was: the secondary label moves back onto
/// `result : Bool`, and it is the only test in the file that notices.
#[test]
fn application_mismatch_blames_the_function_not_the_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        not : Bool -> Bool
        not b = b
        result : Bool
        result = not 42
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![
            range_of(source, "42"),
            range_within(source, "result = not 42", "not")
        ],
        "expected a caret under `42` and the applied function behind it"
    );
    assert_eq!(
        labels[1].message, "expected because of this application",
        "the reason `Bool` was expected is `not`'s own type"
    );
}

/// The same shape with no annotation to be tempted by, which is what fixes the
/// expected answer for the test above: there is exactly one place `Bool` can have
/// come from, and it is `not`.
#[test]
fn unannotated_application_mismatch_blames_the_function_too() {
    let source = indoc::indoc! {r#"
        module Test exposing (not)
        not : Bool -> Bool
        not b = b
        result = not 42
    "#};
    let error = one_type_error(source);

    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "42"),
            range_within(source, "result = not 42", "not")
        ]
    );
}

/// A `case` whose scrutinee is a compound expression reports the mismatch inside that
/// expression, explained by the pattern that required the type.
///
/// This is what the ordering rule in `constraint::collect`'s doc buys, and the `Case`
/// arm used to be the one site that broke it by collecting the scrutinee's
/// constraints before its own. Solved in that order, the `if`'s inner branch and
/// literal constraints settle the scrutinee's type first, and the failure surfaces on
/// the `Red` pattern with a secondary caret pointing into the middle of the `if` —
/// the compiler's working rather than the user's mistake.
///
/// Mutation-checked by moving `collect(scrutinee)` back above the branch loop: the
/// two labels swap round.
#[test]
fn case_pattern_mismatch_points_into_the_scrutinee() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Color = Red | Blue
        bad : Int
        bad =
          case if True then 1 else 2 of
            Red -> 1
            Blue -> 2
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![
            range_within(source, "if True then 1 else 2", "1"),
            range_within(source, "Red -> 1", "Red")
        ],
        "expected a caret in the scrutinee and the pattern that required its type"
    );
    assert_eq!(labels[1].message, "expected because of this pattern");
}

// ── Unbound variable ──────────────────────────────────────────────────────────

/// A name that is not in scope is caught by *canonicalization*, not by the typer,
/// and this test asserts the error the user actually gets.
///
/// The typer has an `UnboundVariable` of its own and never reports it: its
/// environment is built from one module, so a perfectly valid cross-module reference
/// is missing from it, and `type_check` skips the variant rather than blaming the
/// source (its doc comment sets out both cases). What that leaves is
/// `canonical::Error::VariableNotFound`, one phase earlier, with the caret under the
/// name — so that is what there is to pin.
///
/// Asserting the phase and the caret rather than `is_err()` is the point. The old
/// form of this test conceded in a comment that canonicalization was what caught
/// this, then asserted something that could not tell the two phases apart; it stayed
/// green with `typer::type_check` deleted outright, which is exactly what `run` being
/// a whole-pipeline helper makes easy to do by accident.
#[test]
fn unbound_variable_is_a_canonicalization_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        oops : Int
        oops = nonExistentBinding
    "#};
    let error = match run(source) {
        Ok(_) => panic!("expected an error, but the module checked"),
        Err(CompilationError::Canonical(mut errors, _)) => {
            assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
            errors.remove(0)
        }
        Err(other) => panic!("expected a canonicalization error, got {:?}", other),
    };

    // Qualified with the module the name was written in — canonicalization has
    // already resolved it against `Test`'s own environment by the time it fails.
    assert_eq!(
        error.message(),
        "cannot find a value named `Test.nonExistentBinding`"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(source, "nonExistentBinding")],
        "the caret belongs under the name, not across the declaration"
    );
}

// ── Constructor usage ─────────────────────────────────────────────────────────

/// `Just 42` should have type `Maybe Int` once the type checker is integrated.
#[test]
fn constructor_usage_just_42() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        wrapped : Maybe Int
        wrapped = Just 42
    "#};
    assert!(run(source).is_ok(), "Just 42 : Maybe Int should type-check");
}

/// `BUG-17`'s acceptance case, the positive half: `Maybe Int`'s written argument
/// now survives canonicalization, so a body that agrees with it — `Just 1`, an
/// `Int` — still type-checks. Layer 1 (`crates/zelkova-compiler/tests/canonical.rs`) can only see
/// that the argument survives; this layer is what can tell that the annotation
/// actually constrains, because unification is what would reject a disagreement.
#[test]
fn type_application_argument_accepts_an_agreeing_body() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        f : Maybe Int
        f = Just 1
    "#};
    assert!(run(source).is_ok(), "Just 1 : Maybe Int should type-check");
}

/// `BUG-17`'s acceptance case, the negative half: before the fix, `Maybe Int`
/// canonicalized to `Maybe a` — the declaration's own type variable, not `Int` —
/// so this module type-checked with no error at all (verified by probing the
/// pre-fix tree). `Just 'c'` disagreeing with the `Int` actually written is what a
/// green run of `type_application_argument_accepts_an_agreeing_body` above cannot
/// distinguish from "the annotation was ignored entirely" — this is the test that
/// can.
///
/// Mutation-checked by reverting `Type::from_parser_type`'s `Some` arm to return
/// the environment's stored type verbatim instead of applying `args`: this test
/// goes green as `run(source).is_ok()` (no error), same as the pre-fix probe.
#[test]
fn type_application_argument_rejects_a_disagreeing_body() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        f : Maybe Int
        f = Just 'c'
    "#};
    let error = one_type_error(source);

    assert_eq!(
        error.message(),
        "cannot match `Int` with `Char`",
        "the annotation's `Int` argument should be what the body's `Char` disagrees with"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(source, "'c'"), range_of(source, "f : Maybe Int")]
    );
}

// ── Case expression: branches must return same type ───────────────────────────

/// Both branches of a `case` must have the same type.
#[test]
fn case_branches_must_match() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        extract : Maybe Int -> Int
        extract m =
          case m of
            Just x -> x
            Nothing -> 42
    "#};
    assert!(
        run(source).is_ok(),
        "case with matching branch types should type-check"
    );
}

/// Case branches returning different types should fail.
#[test]
fn case_branches_type_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        bad : Maybe Int -> Int
        bad m =
          case m of
            Just x -> x
            Nothing -> True
    "#};
    let error = one_type_error(source);

    // The `Nothing` branch is the one that disagrees with `Int`; `Just x -> x` does
    // not, and underlining the whole `case` would be underlining both.
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "True"),
            range_of(source, "bad : Maybe Int -> Int")
        ]
    );
}

/// The clauses of a declaration are one function, so their bodies have one type: the second
/// clause here disagrees with the annotation's `Int` and is the one underlined, as the
/// `Nothing` branch of the `case` above is.
///
/// Mutation-checked in `clauses_body` (`crates/zelkova-compiler/src/canonical/mod.rs`): dropping
/// every branch after the first leaves the declaration well typed, and this goes red.
#[test]
fn clauses_with_bodies_of_different_types_are_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        bad : Flag -> Int
        bad On = 1
        bad Off = True
    "#};
    let error = one_type_error(source);

    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "True"),
            range_of(source, "bad : Flag -> Int")
        ]
    );
}

/// The one type error of `source`, whose offending declaration is written as several
/// clauses, once nothing it says names what the clauses are canonicalized into.
fn one_clause_error(source: &str) -> typer::Error {
    let error = one_type_error(source);
    let said: Vec<String> = std::iter::once(error.message())
        .chain(error.notes())
        .chain(error.labels().into_iter().map(|label| label.message))
        .collect();
    for unwritten in ["case", "branch", "tuple", "$"] {
        assert!(
            !said.iter().any(|text| text.contains(unwritten)),
            "`{}` is not in the source, got {:?} for {}",
            unwritten,
            said,
            source
        );
    }
    error
}

const CLAUSE_PATTERN_NOTE: &str =
    "in every clause of a declaration, a parameter's pattern must match the type of that parameter";
const CLAUSE_BODY_NOTE: &str =
    "the body of every clause of a declaration must have the type the declaration returns";

/// What the clause tests below write in front of their declaration.
const CLAUSES_HEADER: &str = "module Test exposing ()\ntype Flag = On | Off\n";

/// What [`clause_error`] reads off an error.
type ClauseError = (typer::Reason, Vec<(Range<usize>, String)>, Vec<String>);

/// The error of `clauses`, under [`CLAUSES_HEADER`]: its reason, its labels with ranges into
/// `clauses`, and its notes past the first, which names the declaration.
fn clause_error(clauses: &str) -> ClauseError {
    let error = one_clause_error(&format!("{}{}\n", CLAUSES_HEADER, clauses));
    let reason = match &error.kind {
        typer::ErrorKind::UnificationFailed { origin, .. }
        | typer::ErrorKind::RigidVariable { origin, .. }
        | typer::ErrorKind::CircularType { origin, .. } => origin.reason,
        other => panic!("expected two types to disagree, got {:?}", other),
    };
    let labels = error
        .labels()
        .into_iter()
        .map(|label| {
            let range = label.span.to_range();
            let start = range.start - CLAUSES_HEADER.len();
            (start..start + range.len(), label.message)
        })
        .collect();

    (reason, labels, error.notes().split_off(1))
}

/// A clause's pattern that does not have its parameter's type is underlined itself, and what
/// decided the parameter's type is the secondary label: the annotation, or the pattern of the
/// earlier clause. The number of parameters and the place of the one that disagrees change
/// nothing, past the three a tuple holds too.
///
/// Mutation-checked by not calling `annotate::type_clause_parameters`: the carets of two
/// parameters and more leave the pattern.
#[test]
fn a_clauses_pattern_of_the_wrong_type_is_blamed_on_that_pattern() {
    let by_annotation = "expected because of this type annotation";
    let by_pattern = "expected because of this pattern";
    // The clauses, the pattern that disagrees, what decided its parameter's type, and why.
    let cases = [
        (
            "bad : Int -> Int\nbad 0 = 1\nbad On = 2",
            "On",
            "bad : Int -> Int",
            by_annotation,
        ),
        ("bad On = 1\nbad 'x' = 2", "'x'", "On", by_pattern),
        // The first clause is the one that disagrees with an annotation.
        (
            "bad : Int -> Flag -> Int\nbad On Off = 1\nbad 0 _ = 2",
            "On",
            "bad : Int -> Flag -> Int",
            by_annotation,
        ),
        (
            "bad : Int -> Flag -> Int\nbad 0 Off = 1\nbad 1 'x' = 2",
            "'x'",
            "bad : Int -> Flag -> Int",
            by_annotation,
        ),
        ("bad 0 On = 1\nbad 1 'x' = 2", "'x'", "On", by_pattern),
        ("bad 0 1 On = 1\nbad 2 3 'x' = 2", "'x'", "On", by_pattern),
        (
            "bad 0 1 2 On = 1\nbad 3 4 5 'x' = 2",
            "'x'",
            "On",
            by_pattern,
        ),
        (
            "bad 0 1 On 2 3 4 = 1\nbad 5 6 'x' 7 8 9 = 2",
            "'x'",
            "On",
            by_pattern,
        ),
        (
            "bad 0 1 2 3 4 On = 1\nbad 5 6 7 8 9 'x' = 2",
            "'x'",
            "On",
            by_pattern,
        ),
        // A clause that names the parameter decides nothing about it, and is not blamed.
        (
            "bad x 0 = 1\nbad On 1 = 2\nbad 'x' 2 = 3",
            "'x'",
            "On",
            by_pattern,
        ),
    ];

    for (clauses, pattern, because, why) in cases {
        assert_eq!(
            clause_error(clauses),
            (
                typer::Reason::ClausePattern,
                vec![
                    (range_of(clauses, pattern), "this pattern".to_string()),
                    (range_of(clauses, because), why.to_string()),
                ],
                vec![CLAUSE_PATTERN_NOTE.to_string()]
            ),
            "{}",
            clauses
        );
    }
}

/// A clause's body that does not have the type the declaration returns is underlined, beside
/// the annotation or the body of the earlier clause.
///
/// Mutation-checked by giving `CaseForm::Clauses` `Reason::CaseBranch` in
/// `constraint::walk`: the label says "this branch of the `case`".
#[test]
fn a_clauses_body_of_the_wrong_type_is_blamed_on_that_body() {
    let by_annotation = "expected because of this type annotation";
    let by_body = "expected because of this clause's body";
    let cases = [
        (
            "bad : Int -> Flag\nbad 0 = On\nbad _ = True",
            "True",
            "bad : Int -> Flag",
            by_annotation,
        ),
        (
            "bad : Int -> Int -> Flag\nbad 0 _ = On\nbad _ _ = True",
            "True",
            "bad : Int -> Int -> Flag",
            by_annotation,
        ),
        ("bad 0 = On\nbad _ = True", "True", "On", by_body),
        ("bad 0 1 = On\nbad _ _ = True", "True", "On", by_body),
        (
            "bad 0 1 2 3 = On\nbad _ _ _ _ = True",
            "True",
            "On",
            by_body,
        ),
    ];

    for (clauses, body, because, why) in cases {
        assert_eq!(
            clause_error(clauses),
            (
                typer::Reason::ClauseBody,
                vec![
                    (
                        range_of(clauses, body),
                        "the body of this clause".to_string()
                    ),
                    (range_of(clauses, because), why.to_string()),
                ],
                vec![CLAUSE_BODY_NOTE.to_string()]
            ),
            "{}",
            clauses
        );
    }
}

/// Whatever error a declaration of several clauses has, it speaks of nothing the source did
/// not write ([`one_clause_error`]), and its caret is under what it is about. Each clause
/// here takes two parameters or more, so there is a packed tuple to be spoken of.
///
/// Mutation-checked by building the match of clauses as `CaseForm::Expression` in
/// `canonical_expr_to_term`: the first error speaks of a `case`.
#[test]
fn no_error_about_clauses_speaks_of_what_they_become() {
    type Expected = fn(&typer::ErrorKind) -> bool;
    let cases: [(&str, &str, Expected); 12] = [
        // A rigid variable needed to be a type, by a pattern and by a body.
        (
            "bad : a -> Int -> Int\nbad _ 0 = 1\nbad On _ = 2",
            "On",
            |kind| matches!(kind, typer::ErrorKind::RigidVariable { .. }),
        ),
        (
            "bad : Int -> Int -> a\nbad 0 _ = On\nbad _ _ = Off",
            "On",
            |kind| matches!(kind, typer::ErrorKind::RigidVariable { .. }),
        ),
        // A parameter that would be its own argument.
        ("bad 0 _ = 0\nbad n f = f f", "f", |kind| {
            matches!(kind, typer::ErrorKind::CircularType { .. })
        }),
        ("bad 0 f = f\nbad n f = bad n", "bad", |kind| {
            matches!(kind, typer::ErrorKind::CircularType { .. })
        }),
        // Records: no type, an absent label and no record.
        ("bad { a } 0 = 0\nbad _ n = n", "{ a }", |kind| {
            matches!(kind, typer::ErrorKind::RecordTypeUnknown { .. })
        }),
        (
            "bad : { a : Int } -> Int -> Int\nbad { a } 0 = a\nbad { b } n = n",
            "b",
            |kind| matches!(kind, typer::ErrorKind::MissingField { .. }),
        ),
        (
            "bad : { a : Int } -> Int -> Int\nbad _ 0 = 0\nbad r n = r.b",
            "b",
            |kind| matches!(kind, typer::ErrorKind::MissingField { .. }),
        ),
        (
            "bad : Int -> Int -> Int\nbad 0 0 = 0\nbad { b } n = n",
            "b",
            |kind| matches!(kind, typer::ErrorKind::NotARecord { .. }),
        ),
        // A class: no instance, a constraint the annotation lacks, and one it needs.
        (
            "class Shown a where\n  shown : a -> Int\nbad : Flag -> Int -> Int\nbad _ 0 = 0\nbad f _ = shown f",
            "shown",
            |kind| matches!(kind, typer::ErrorKind::NoInstance { .. }),
        ),
        (
            "class Shown a where\n  shown : a -> Int\nbad : a -> Int -> Int\nbad _ 0 = 0\nbad f _ = shown f",
            "shown",
            |kind| matches!(kind, typer::ErrorKind::MissingConstraint { .. }),
        ),
        (
            "class Shown a where\n  shown : a -> Int\nbad _ 0 = 0\nbad f _ = shown f",
            "shown",
            |kind| matches!(kind, typer::ErrorKind::ConstraintNeedsAnnotation { .. }),
        ),
        // A clause that uses the declaration itself at another type.
        ("bad 0 _ = On\nbad n _ = bad On n", "bad", |kind| {
            matches!(kind, typer::ErrorKind::UnificationFailed { .. })
        }),
    ];

    for (clauses, about, expected) in cases {
        let error = one_clause_error(&format!("{}{}\n", CLAUSES_HEADER, clauses));
        assert!(
            expected(&error.kind),
            "got {:?} for {}",
            error.kind,
            clauses
        );
        assert_eq!(
            &format!("{}{}", CLAUSES_HEADER, clauses)[primary_range(&error)],
            about,
            "{}",
            clauses
        );
    }
}

/// The clauses of a `let` function are worded as a declaration's are, wherever the `let` is:
/// in a value, or in the binding of an instance.
///
/// Mutation-checked by building the match of clauses as `CaseForm::Expression` in
/// `canonical_expr_to_term`: both speak of a `case`.
#[test]
fn an_error_in_a_let_functions_clauses_speaks_of_clauses() {
    for source in [
        indoc::indoc! {r#"
            module Test exposing ()
            type Flag = On | Off
            outer =
              let
                inner 0 On = 1
                inner 1 'x' = 2
              in
                inner 0
        "#},
        indoc::indoc! {r#"
            module Test exposing ()
            type Flag = On | Off
            class Shown a where
              shown : a -> Int
            instance Shown Flag where
              shown flag =
                let
                  inner 0 Off = 1
                  inner 1 'x' = 2
                in
                  inner 0 flag
        "#},
    ] {
        let error = one_clause_error(source);
        let first = if source.contains("inner 0 On") {
            range_within(source, "inner 0 On", "On")
        } else {
            range_within(source, "inner 0 Off", "Off")
        };
        assert_eq!(
            ranges(&error.labels()),
            vec![range_of(source, "'x'"), first],
            "{}",
            source
        );
        assert_eq!(error.notes()[1], CLAUSE_PATTERN_NOTE);
    }
}

/// A tuple pattern the source wrote as a clause's parameter is one pattern, blamed as such
/// and shown as the tuple type it has, and an element of it that disagrees is blamed alone.
///
/// Mutation-checked by not calling `annotate::type_clause_parameters`: the caret of the
/// first leaves the pattern.
#[test]
fn a_tuple_pattern_in_a_clause_is_the_parameters_own() {
    let whole = "bad : Int -> Int -> Int\nbad 0 0 = 1\nbad _ (a, 'x') = 2";
    let (reason, labels, _) = clause_error(whole);
    assert_eq!(reason, typer::Reason::ClausePattern);
    assert_eq!(labels[0].0, range_of(whole, "(a, 'x')"));

    // One parameter, whose tuple is the source's and not a packing.
    for element in [
        "bad (0, On) = 1\nbad (1, 'x') = 2",
        "bad 0 (0, On) = 1\nbad 1 (1, 'x') = 2",
    ] {
        // What decided the parameter's type is the pattern before, whole.
        let (reason, labels, _) = clause_error(element);
        assert_eq!(reason, typer::Reason::ClausePattern);
        assert_eq!(
            labels
                .into_iter()
                .map(|(range, _)| range)
                .collect::<Vec<_>>(),
            vec![range_of(element, "'x'"), range_of(element, "(0, On)")]
        );
    }

    // A tuple expression in a clause's body is the source's, and is spoken of as one.
    let written = one_type_error(&format!(
        "{}bad : Int -> Int -> Int\nbad 0 _ = 0\nbad a b = (a, b)\n",
        CLAUSES_HEADER
    ));
    assert_eq!(written.labels()[0].message, "this tuple");
}

/// A `case` the source wrote keeps its wording, alone or in a clause's body.
///
/// Mutation-checked by building every match as `CaseForm::Clauses` in
/// `canonical_expr_to_term`: both speak of clauses.
#[test]
fn a_case_the_source_wrote_is_still_spoken_of_as_one() {
    let sources = [
        "bad n =\n  case n of\n    0 -> On\n    {} -> {}\n",
        "bad 0 m = On\nbad n m =\n  case (n, m) of\n    (0, 1) -> On\n    ({}, _) -> {}\n",
    ];
    for template in sources {
        for (blamed, pattern, body, label, note) in [
            (
                "'x'",
                "'x'",
                "Off",
                "this pattern",
                "every pattern of a `case` must match the type of the expression it matches on",
            ),
            (
                "True",
                "3",
                "True",
                "this branch of the `case`",
                "every branch of a `case` must have the same type",
            ),
        ] {
            let source = format!(
                "{}{}",
                CLAUSES_HEADER,
                template.replacen("{}", pattern, 1).replacen("{}", body, 1)
            );
            let error = one_type_error(&source);
            assert_eq!(error.labels()[0].message, label, "{}", source);
            assert_eq!(error.notes()[1], note, "{}", source);
            assert_eq!(
                primary_range(&error),
                range_of(&source, blamed),
                "{}",
                source
            );
        }
    }
}

/// Every arity types as the declaration it is, each name at its own parameter's type, with
/// and without an annotation.
///
/// Mutation-checked in `annotate::type_clause_parameters` by giving each position the type of
/// the first parameter: `two` is an error.
#[test]
fn clauses_of_any_arity_are_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        type Flag = On | Off
        two On x = x
        two Off y = 'y'
        three 0 On x = x
        three n _ _ = n
        four On (a, b) 0 x = b
        four _ ('c', b) n 1 = n
        six On 1 x 'x' y z = y
        six _ n 'c' _ 2 On = n
        swap : a -> b -> Flag -> Int -> (a, b)
        swap x y On 0 = (x, y)
        swap x y _ _ = (x, y)
    "#};
    let solved = solved(source);

    for (name, tpe) in [
        ("two", "Flag -> Char -> Char"),
        ("three", "Int -> Flag -> Int -> Int"),
        ("four", "Flag -> ( Char, Int ) -> Int -> Int -> Int"),
        ("six", "Flag -> Int -> Char -> Char -> Int -> Flag -> Int"),
        ("swap", "a -> b -> Flag -> Int -> ( a, b )"),
    ] {
        assert_eq!(
            typed_declaration(&solved, name).tpe.to_string(),
            tpe,
            "{}",
            name
        );
    }
}

/// Clauses whose bodies share a type are well typed, whatever the number of parameters.
#[test]
fn clauses_with_bodies_of_one_type_type_check() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        both : Flag -> Flag -> Int
        both On On = 1
        both On _ = 2
        both Off _ = 3
    "#};
    assert!(
        run(source).is_ok(),
        "{:?}",
        run(source).err().map(|e| e.as_diagnostic())
    );
}

/// A pattern variable that shadows an outer name ends with its branch, and the outer name is
/// bound again in the branches after it: `False`'s `n` is the parameter, not the `n` the
/// `True` branch's inner `case` bound.
///
/// Mutation-checked by making `Types::restore_binder` remove the name whatever it shadowed:
/// `g` is then `Solved::UnboundName` and the `Solved::Typed` match fails.
#[test]
fn a_pattern_variable_shadowing_an_outer_name_restores_it_when_its_branch_ends() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Pair = Pair Int

        g : Bool -> Pair -> Int
        g b n =
          case b of
            True ->
              case n of
                Pair n ->
                  n

            False ->
              case n of
                Pair m ->
                  m
    "#};
    let solved = solved(source);

    assert!(
        matches!(solved.get(&Name::new("g")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("g"))
    );
}

// ── If expression ─────────────────────────────────────────────────────────────

/// `if` condition must be `Bool` and both branches must have matching types.
#[test]
fn if_expression_types() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        max : Int -> Int -> Int
        max a b = if True then a else b
    "#};
    assert!(
        run(source).is_ok(),
        "if/then/else with matching types should type-check"
    );
}

/// An `if` condition is a `Basics.Bool`, which is what an annotation naming `Bool`
/// resolves to once `Basics` is in scope.
///
/// `if_expression_types` above reaches the same constraint from the constructor `True`; this
/// one comes at it from the annotation, so the two sides of the `Bool` question — the
/// type the typer produces on its own and the type a source spells — are both pinned.
///
/// Mutation-checked by giving `scalar_literal` back a `scalars::BOOL` row: the
/// annotation is then a literal `Bool` and the condition an `Adt`, and the module
/// fails with *cannot match `Bool` with `Bool`*.
#[test]
fn if_condition_may_be_an_annotated_bool() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        pick : Bool -> Int -> Int -> Int
        pick c a b = if c then a else b
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A module's own `type Bool` is not the `Bool` an `if` asks for.
///
/// `Bool` is a scalar, and a scalar is `Basics`' declaration and no other
/// (`DEC-15` decisions 1 and 5), so the condition of an `if` is `Basics.Bool`
/// whatever else a module chooses to call `Bool`. The message names the module on
/// both sides, because one word for two declarations would say nothing.
///
/// Mutation-checked by comparing the two names' unqualified halves in the unifier's
/// `Adt`/`Adt` arm (`n1.unqualified_name() == n2.unqualified_name()`): the two
/// `Bool`s then unify, the module checks clean, and `one_type_error` panics.
#[test]
fn if_condition_is_not_a_modules_own_bool() {
    let source = indoc::indoc! {r#"
        module Test exposing (Bool, pick)

        type Bool
          = True
          | False

        pick : Bool -> Int -> Int -> Int
        pick c a b =
          if c then a else b
    "#};

    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "expected a unification failure, got {:?}",
        error
    );
    assert_eq!(
        error.message(),
        "cannot match `Test.Bool` with `Basics.Bool`"
    );
}

/// `if` with non-Bool condition should fail, pointing at the condition and saying
/// which rule it broke.
///
/// This is the one shape where the explanation and the failure are the same piece of
/// text — `42` is both the literal that has the wrong type and the condition that
/// required a `Bool` — so there is only one label, and the rule that was broken has
/// to arrive as a note instead. Drawing the secondary label anyway would put two
/// carets under the same two characters.
///
/// Mutation-checked by dropping the `Reason::IfCondition` arm of `Reason::note` (the
/// note disappears) and by removing the `span != primary.span` guard in
/// `Error::labels` (a second, identical label appears).
#[test]
fn if_non_bool_condition() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : Int
        bad = if 42 then 1 else 2
    "#};
    let error = one_type_error(source);

    assert_eq!(ranges(&error.labels()), vec![range_of(source, "42")]);
    assert!(
        error
            .notes()
            .iter()
            .any(|n| n.contains("condition of an `if` must be a `Bool`")),
        "the broken rule should be named, got {:?}",
        error.notes()
    );
}

// ── Char and Float literals ───────────────────────────────────────────────────

/// A `Char` literal `'a'` should have type `Char`.
#[test]
fn char_literal_has_type_char() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        myChar : Char
        myChar = 'a'
    "#};
    assert!(run(source).is_ok(), "myChar : Char = 'a' should type-check");
}

/// A `Float` literal `3.14` should have type `Float`.
#[test]
fn float_literal_has_type_float() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        myFloat : Float
        myFloat = 3.14
    "#};
    assert!(
        run(source).is_ok(),
        "myFloat : Float = 3.14 should type-check"
    );
}

/// A `Char` literal used where `Int` is expected should fail, and the message should
/// name both types the way the source spells them.
#[test]
fn char_type_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : Int
        bad = 'x'
    "#};
    let error = one_type_error(source);

    assert_eq!(
        error.message(),
        "cannot match `Int` with `Char`",
        "the headline names both types, in declared-then-inferred order"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(source, "'x'"), range_of(source, "bad : Int")]
    );
}

// ── String literals ───────────────────────────────────────────────────────────

/// An unannotated binding to a string literal infers `String`, and its body is the
/// literal's value.
///
/// Verified by constraining `TypedTermKind::String` to `TypeLiteral::Char` in
/// `constraint::collect`: the type assertion goes red, reading `Char`.
#[test]
fn string_literal_infers_string() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        greeting = "hello"
    "#};

    let solved = solved(source);
    let term = typed_declaration(&solved, "greeting");

    assert_eq!(format!("{}", term.tpe), "String");
    assert!(
        matches!(&term.kind, TypedTermKind::String(value) if value == "hello"),
        "got {:?}",
        term.kind
    );
}

/// `String` in an annotation is the type a string literal has, so the two agree.
///
/// Verified by removing `STRING`'s entry from `scalar_literal`: the annotation then
/// reads as the union `String.String` and the literal's `String` does not match it.
#[test]
fn string_literal_agrees_with_a_string_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        greeting : String
        greeting = "hello"
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface(), string_interface()]);

    let result = check_module(&test_package(), &interfaces, &parse_source(source));

    assert!(result.is_ok(), "got {:?}", result.err());
}

/// A string literal where an `Int` is expected is a mismatch naming `String`.
#[test]
fn string_type_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : Int
        bad = "x"
    "#};
    let error = one_type_error(source);

    assert_eq!(error.message(), "cannot match `Int` with `String`");
    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(source, "\"x\""), range_of(source, "bad : Int")]
    );
}

// ── Tuple types and expressions ───────────────────────────────────────────────

/// A pair `(Int, Bool)` should type-check.
#[test]
fn tuple_pair_typechecks() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        pair : (Int, Bool)
        pair = (42, True)
    "#};
    assert!(run(source).is_ok(), "(Int, Bool) tuple should type-check");
}

/// Using `(Int, Char)` where `(Int, Int)` is expected should fail.
#[test]
fn tuple_type_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : (Int, Int)
        bad = (42, 'a')
    "#};
    let error = one_type_error(source);

    // Not the whole tuple: the first element agrees with the annotation and only the
    // second does not.
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "'a'"),
            range_of(source, "bad : (Int, Int)")
        ]
    );
}

/// A triple `(Int, Bool, Char)` should type-check. AST-3 replaced the typer's
/// `Type::Tuple`/`Term::Tuple`/`TypedTerm::Tuple` `(a, b, Option<c>)` shape
/// with `Tuple<T>`, and `tuple_pair_typechecks` above only exercises the
/// `Tuple::Two` arm on every changed site (annotate, constraint generation,
/// unification, substitution, the `canonical_*_to_typer_*` conversions) — this
/// pins the `Tuple::Three` arm on the same sites.
#[test]
fn tuple_triple_typechecks() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        triple : (Int, Bool, Char)
        triple = (42, True, 'a')
    "#};
    assert!(
        run(source).is_ok(),
        "(Int, Bool, Char) tuple should type-check"
    );
}

/// Using `(Int, Bool, Int)` where `(Int, Bool, Char)` is expected should fail:
/// the third element's type must be unified too, not ignored.
#[test]
fn tuple_triple_type_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : (Int, Bool, Char)
        bad = (42, True, 7)
    "#};
    // `type_errors` rather than `is_err`: these are about which `unify` arm the two
    // arities reach, so a failure raised by an earlier phase would not exercise them.
    assert_eq!(type_errors(source).len(), 1);
}

/// A pair used where a triple is expected should fail. Unification has one arm
/// per arity (`Two` against `Two`, `Three` against `Three`), so a mixed pair
/// matches neither and has to reach the generic `Type`-mismatch arm at the
/// bottom of `unify_one_constraint`. Nothing else in the suite exercises that
/// fallthrough: every other tuple test agrees on arity and differs only in
/// element types.
#[test]
fn tuple_pair_against_triple_annotation_is_a_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : (Int, Bool, Char)
        bad = (42, True)
    "#};
    // `type_errors` rather than `is_err`: these are about which `unify` arm the two
    // arities reach, so a failure raised by an earlier phase would not exercise them.
    assert_eq!(type_errors(source).len(), 1);
}

/// The other direction of `tuple_pair_against_triple_annotation_is_a_mismatch`:
/// the fallthrough must be reached whichever side of the constraint carries the
/// larger arity, since `unify_one_constraint` matches on the pair `(a, b)` and
/// the two arity arms are not symmetric on their own.
#[test]
fn tuple_triple_against_pair_annotation_is_a_mismatch() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : (Int, Bool)
        bad = (42, True, 'a')
    "#};
    // `type_errors` rather than `is_err`: these are about which `unify` arm the two
    // arities reach, so a failure raised by an earlier phase would not exercise them.
    assert_eq!(type_errors(source).len(), 1);
}

// ── A module's own type spelled like a scalar ─────────────────────────────────

/// `BUG-26`'s module: declaring `Bool` and annotating with it type checks.
///
/// A scalar is known by the qualified name of its declaration, so this `Bool` is
/// `Test.Bool` — an ordinary union, the same type its constructors `True` and
/// `False` are registered at.
///
/// Mutation-checked by restoring both halves of a literal `Bool` — a
/// `TypeLiteral::Bool` with a `scalar_literal` row, *and* the match on the
/// unqualified half in `scalars::Scalar::declares` — so this `Bool` is taken for the
/// scalar: the module then fails with "cannot match `Bool` with `Bool`".
#[test]
fn a_module_declaring_its_own_bool_annotates_with_it() {
    let source = indoc::indoc! {r#"
        module Test exposing (Bool, not)

        type Bool
          = True
          | False

        not : Bool -> Bool
        not b =
          case b of
            True ->
              False

            False ->
              True
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// The negative half: the same module's `case` still rejects a branch of the wrong
/// type, so the positive half above is not passing because the annotation stopped
/// constraining anything.
///
/// An integer literal is an `Int`, which is the type the message names.
///
/// Mutation-checked by the same restoration: the annotation is then the literal
/// `Bool`, which the `True` pattern already fails to match, so the one error is no
/// longer about the branch.
#[test]
fn a_module_declaring_its_own_bool_still_rejects_a_wrong_branch() {
    let source = indoc::indoc! {r#"
        module Test exposing (Bool, not)

        type Bool
          = True
          | False

        not : Bool -> Bool
        not b =
          case b of
            True ->
              False

            False ->
              1
    "#};

    assert_eq!(
        one_type_error(source).message(),
        "cannot match `Bool` with `Int`"
    );
}

/// A module's own `Int` and `Basics`' `Int` are two types: an integer literal can
/// be the second and is never the first.
///
/// That they are two types is mutation-checked by restoring the match on the
/// unqualified half in `scalars::Scalar::declares`: the local `Int` becomes the
/// literal `Int` and the module checks clean.
///
/// The message names the module on both sides, because the module's `Int` and
/// `Basics`' share a spelling and one word for two declarations says nothing.
///
/// Mutation-checked by removing the scalar's name from `Type::collect_adt_names`
/// (the `Type::Literal` arm): `AdtNames::collide` no longer sees the pair, neither
/// side is qualified, and the message is *cannot match `Int` with `Int`* again.
#[test]
fn a_module_declaring_its_own_int_does_not_get_the_scalar() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Int = MkInt
        answer : Int
        answer = 42
    "#};

    assert_eq!(
        one_type_error(source).message(),
        "cannot match `Test.Int` with `Basics.Int`"
    );
}

/// Every scalar the typer holds as a literal is told from a module's own type of the
/// same name the way `Int` is, and written by the module that declares it: `Char`
/// and `String` by their own modules, not `Basics`.
///
/// Mutation-checked with the one above: removing the `Type::Literal` arm of
/// `Type::collect_adt_names` leaves each of the three bare.
#[test]
fn a_module_declaring_its_own_float_char_or_string_does_not_get_the_scalar() {
    let cases = [
        (
            "Float",
            "1.5",
            "cannot match `Test.Float` with `Basics.Float`",
        ),
        ("Char", "'a'", "cannot match `Test.Char` with `Char.Char`"),
        (
            "String",
            "\"a\"",
            "cannot match `Test.String` with `String.String`",
        ),
    ];

    for (name, literal, message) in cases {
        let source = format!(
            "module Test exposing (..)\ntype {name} = Mk{name}\nanswer : {name}\nanswer = {literal}\n"
        );

        assert_eq!(one_type_error(&source).message(), message, "for `{}`", name);
    }
}

// ── `Bool` inside `Basics` ────────────────────────────────────────────────────

/// `Basics`' `Bool` is the union `True` and `False` build, and an annotation naming
/// it is that same union.
///
/// `Bool` is a scalar *and* an ordinary union (`DEC-15` decision 5): the compiler
/// knows its representation and nothing about its structure, so every use of it goes
/// through the ordinary union machinery — the annotation, the constructors it
/// registers, and a `case` over them. `Basics` is the module where that has to hold,
/// since it is the only one that both declares the type and can name its
/// constructors.
///
/// Mutation-checked by giving `scalar_literal` back a `scalars::BOOL` row: `yes` then
/// fails with *cannot match `Bool` with `Bool`*.
#[test]
fn basics_own_bool_is_the_union_its_constructors_build() {
    let source = indoc::indoc! {r#"
        module Basics exposing (Bool, yes, not)

        type Bool
          = True
          | False

        yes : Bool
        yes = True

        not : Bool -> Bool
        not b =
          case b of
            True ->
              False

            False ->
              True
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// The negative half: `Basics`' `Bool` still rejects a value of another type, so the
/// test above is not passing because the annotation stopped constraining anything.
///
/// An integer literal is an `Int`, which is the type the message names.
#[test]
fn basics_own_bool_still_rejects_a_wrong_value() {
    let source = indoc::indoc! {r#"
        module Basics exposing (Bool, yes)

        type Bool
          = True
          | False

        yes : Bool
        yes = 1
    "#};

    assert_eq!(
        one_type_error(source).message(),
        "cannot match `Bool` with `Int`"
    );
}

// ── What the typer hands back ─────────────────────────────────────────────────

/// A declaration the typer checked comes back with the type it solved, and so does
/// every node inside it.
///
/// The interior is the half that matters. `annotate` gives each node a fresh inference
/// variable and unification solves those somewhere else entirely, so a term whose root
/// alone had the substitution applied would answer `Bool -> Char` here and `t14` for
/// the `if` — enough to say what a declaration's type is, and not enough to generate
/// code from.
///
/// Mutation-checked by having `infer_annotated` rebuild the root alone —
/// `TypedTerm { tpe: substitution.apply_type(&typed_term.tpe), ..typed_term }` — instead
/// of calling `Substitution::apply_term`: the declaration's own type still passes and
/// both interior assertions go red, naming a `t`-number.
#[test]
fn a_typed_declaration_carries_the_types_of_its_interior() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        pick : Bool -> Char
        pick c = if c then 'a' else 'b'
    "#};

    let solved = solved(source);
    let term = typed_declaration(&solved, "pick");

    assert_eq!(format!("{}", term.tpe), "Bool -> Char");

    // The body of the function is the `if`, whose own type is the `Char` its two
    // branches agree on — a type the annotation never spells at that node.
    let body = match &term.kind {
        TypedTermKind::Fun { body, .. } => body,
        other => panic!("expected a function, got {:?}", other),
    };
    assert_eq!(format!("{}", body.tpe), "Char");

    // And one level deeper again: the condition is the parameter, which the annotation
    // says is a `Bool`.
    let cond = match &body.kind {
        TypedTermKind::If { cond, .. } => cond,
        other => panic!("expected an `if`, got {:?}", other),
    };
    assert_eq!(format!("{}", cond.tpe), "Bool");
}

/// A declaration that mentions one that does not type check is present in what comes back,
/// marked as un-typed, and is not blamed: the one error is the helper's.
///
/// `helper` has no annotation and its body does not check, so it has no type. `answer` also
/// holds a mistake of its own, `'c'` where its annotation says `Int`, which is not reported
/// either: nothing about it was checked. What `answer` may not be is missing, or typed,
/// because a backend would take either for a declaration that checked. `through` mentions
/// it only by way of `between`, which is walked past in its turn.
///
/// Mutation-checked by putting a rejected declaration in the environment at a fresh
/// variable: `answer` is then checked and reports its `'c'`.
#[test]
fn a_declaration_naming_one_that_does_not_check_comes_back_marked() {
    let source = indoc::indoc! {r#"
        module Test exposing (answer, through)
        helper = if 1 then 2 else 3
        answer : Int
        answer = if True then helper else 'c'
        between = helper
        through : Int
        through = between
    "#};

    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let typer::TypeCheck { solved, errors, .. } =
        typer::type_check_recovering(&canonical, &interfaces);

    match errors.as_slice() {
        [error] => assert_eq!(error.declaration.as_str(), "helper"),
        other => panic!("expected `helper`'s error alone, got {:?}", other),
    }
    assert!(matches!(
        solved.get(&Name::new("helper")),
        Some(Solved::Rejected)
    ));
    for (user, named) in [
        ("answer", "test-project:Test.helper"),
        ("between", "test-project:Test.helper"),
        ("through", "test-project:Test.between"),
    ] {
        match solved.get(&Name::new(user)) {
            Some(Solved::UnboundName { name, .. }) => assert_eq!(name, named),
            other => panic!("expected `{}` to be marked un-typed, got {:?}", user, other),
        }
    }
}

// ── BUG-55: declarations written without an annotation ───────────────────────

/// A declaration that uses an unannotated helper of its own module is checked: the mistake
/// in it is reported, under `Just` in `a + Just 2`, with the annotation that asked for the
/// `Int` as its explanation.
///
/// Mutation-checked by not inserting an inferred declaration's type in the environment: `f`
/// is then `Solved::UnboundName` and the module checks.
#[test]
fn a_mistake_beside_an_unannotated_helper_is_reported() {
    let source = indoc::indoc! {r#"
        module Main exposing (f)

        import Maybe exposing (Maybe(..))

        k a b =
          a

        f : Int -> Int
        f a =
          k (a + Just 2) a
    "#};
    let mut interfaces = core_interfaces();
    let (name, maybe) = maybe_interface();
    interfaces.insert(name, maybe);

    let errors = match check_module(&test_package(), &interfaces, &parse_source(source)) {
        Err(CompilationError::Type(errors, _)) => errors,
        other => panic!("expected a type error, got {:?}", other),
    };
    let [error] = errors.as_slice() else {
        panic!("expected one type error, got {:?}", errors);
    };
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(error.declaration.as_str(), "f");
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "a + Just 2", "Just"),
            range_of(source, "f : Int -> Int"),
        ]
    );
}

/// An unannotated helper is as general as its body allows, so one declaration may use it at
/// two types, and it is inferred before the helpers that use it whatever their names: `a`
/// needs `b`'s type and `b` needs `c`'s.
///
/// Mutation-checked by reversing the groups `inference_groups` returns (`a` is inferred
/// first and is `UnboundName`), and by checking each use at the inferred type itself instead
/// of an instance of it, which `Types::by_name` does for a binder.
#[test]
fn an_unannotated_helper_is_general_and_inferred_before_its_users() {
    let source = indoc::indoc! {r#"
        module Test exposing (both)
        a x = b x
        b x = c x
        c x = x
        both : Int -> Bool -> (Int, Bool)
        both n p = (a n, a p)
    "#};
    let solved = solved(source);

    for helper in ["a", "b", "c"] {
        match &typed_declaration(&solved, helper).tpe {
            typer::Type::Fun {
                param_tpe,
                return_tpe,
            } => {
                assert!(matches!(**param_tpe, typer::Type::Variable(_)));
                assert_eq!(param_tpe, return_tpe, "`{}`", helper);
            }
            other => panic!("expected `{}` to be a function, got {}", helper, other),
        }
    }
    typed_declaration(&solved, "both");
}

/// Unannotated declarations that mention each other are inferred together, so a use of one
/// is held to what the other's body says: `odd` is a function of an `Int` only because `even`
/// passes it one.
///
/// Mutation-checked by inferring each member of a group on its own: `even` is then
/// `UnboundName`, and so is `f`.
#[test]
fn unannotated_declarations_that_mention_each_other_are_inferred_together() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)
        even n p = if p then 0 else odd n p
        odd n p = if p then n else even n p
        f : Bool -> Int
        f b =
          odd 'c' b
    "#};
    let error = one_type_error(source);

    assert_eq!(error.declaration.as_str(), "f");
    assert_eq!(ranges(&error.labels())[0], range_of(source, "'c'"));
}

/// Two members of one group that disagree are one error, at the member whose text the
/// failing constraint is about, and none of the group has a type.
///
/// Mutation-checked by blaming the group's first member for every such error: the
/// declaration named is `p`.
#[test]
fn a_disagreement_inside_a_group_is_blamed_on_one_member() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)
        p b = if b then 1 else q b
        q b = if b then p b else 'c'
        f : Bool -> Bool
        f b = p b
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(error.declaration.as_str(), "q");
    assert_eq!(ranges(&error.labels())[0], range_of(source, "'c'"));
}

/// Each member of a group with a mistake of its own is reported, in the order of the names,
/// and one member's mistake does not hide another's.
///
/// Mutation-checked by returning at the first member `infer_group` finds an error in.
#[test]
fn every_member_of_a_group_with_a_mistake_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        p b = if 1 then b else q b
        q b = if 2 then b else r b
        r b = p b
    "#};
    let errors = type_errors(source);

    assert_eq!(
        errors
            .iter()
            .map(|error| error.declaration.as_str())
            .collect::<Vec<_>>(),
        vec!["p", "q"]
    );
}

/// The errors of a module's values come out in the order of their names, although the
/// unannotated ones are checked first.
///
/// Mutation-checked by leaving out the sort in `type_check_recovering`: `z` comes first.
#[test]
fn errors_of_unannotated_and_annotated_declarations_are_in_name_order() {
    let source = indoc::indoc! {r#"
        module Test exposing (a)
        z = if 1 then 2 else 3
        a : Int
        a = 'c'
    "#};

    assert_eq!(
        type_errors(source)
            .iter()
            .map(|error| error.declaration.as_str())
            .collect::<Vec<_>>(),
        vec!["a", "z"]
    );
}

/// A reference to an annotated declaration reads its annotation, so a cycle through one is
/// not a group: `h` is inferred alone, against `f : a -> Int`, and may use `f` at a type
/// `f`'s own use of `h` does not.
///
/// Mutation-checked by keeping the annotated declarations in `inference_groups`' graph and
/// dropping them from what it returns: `h` and `k` are then one group, `k` is one type
/// throughout it, and `h`'s two uses of `k` disagree.
#[test]
fn an_annotated_declaration_breaks_a_cycle() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)
        h x = f (k 1, k 'c')
        k x = if True then x else keep x (f x)
        keep a b = a
        f : a -> Int
        f a = h (h a)
    "#};

    assert_eq!(
        format!("{}", typed_declaration(&solved(source), "f").tpe.clone())
            .split(" -> ")
            .last(),
        Some("Int")
    );
}

/// A use of a declaration from another one does not supply its record type, members of one
/// group included: `q` passes `p` a record, and `r.x` in `p` is an error all the same.
///
/// Mutation-checked by solving the group's members together only: `r` is then `{ x : Int }`
/// and the module checks.
#[test]
fn a_member_of_a_group_does_not_supply_anothers_record_type() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)
        p b r = if b then r.x else q b
        q b = p b { x = 1 }
        f : Bool -> Int
        f b = q b
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::RecordTypeUnknown { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(error.declaration.as_str(), "p");
    assert_eq!(ranges(&error.labels())[0], range_of(source, "r.x"));
}

/// The note for a record type a member of a group reads from another member says that an
/// annotation breaks the cycle, which `rd : Int -> Int` does here.
///
/// Mutation-checked by leaving the supplier at `Body` in `infer_group`: the note then says
/// no annotation on `rd` could supply the type.
#[test]
fn a_record_type_missing_in_a_cycle_says_an_annotation_breaks_it() {
    let source = indoc::indoc! {r#"
        module Test exposing (o1)

        mk n = if True then { x = 3 } else { x = rd n }

        rd n = (mk n).x

        o1 : Int
        o1 = rd 3
    "#};
    let error = one_type_error(source);

    assert_eq!(error.declaration.as_str(), "rd");
    assert_eq!(ranges(&error.labels()), vec![range_of(source, "(mk n).x")]);
    assert_eq!(
        error.notes().last().map(String::as_str),
        Some(
            "`rd` is in a cycle of declarations without annotations, and none of them supplies the type of a record another one reads; a type annotation takes a declaration out of the cycle"
        )
    );
}

/// In a group, a record pattern's entry is read at its place among all the members'
/// equations: what `p`, solved before `q`, says of `r` gives `x` its type before `q`'s
/// branch is solved, so the disagreement is reported at `if x`.
///
/// Mutation-checked by not moving `read_at` along in `placed_after`: the entry of `q`, the
/// second member, waits for the late read and the error is elsewhere.
#[test]
fn a_record_pattern_in_a_later_member_of_a_group_is_read_in_place() {
    let source = indoc::indoc! {r#"
        module Test exposing (mk, same)
        mk : a -> { x : a }
        mk a = { x = a }
        same : a -> a -> a
        same a b = a
        p b = q b (mk 'c')
        q b r =
          case r of
            { x } -> if x then same r (mk x) else p b
    "#};
    let error = one_type_error(source);

    assert_eq!(error.declaration.as_str(), "q");
    assert_eq!(
        ranges(&error.labels())[0],
        range_within(source, "if x then", "x")
    );
}

/// A constraint is not inferred for a helper another declaration uses: the helper is
/// reported once, and neither the use that could have decided its type nor the one that is
/// wrong adds an error.
///
/// Mutation-checked by not discharging a group's obligations: `same` then checks, and the
/// error is `wrong`'s `'c'`.
#[test]
fn a_helper_needing_a_constraint_is_reported_once() {
    let source = with_eq(indoc::indoc! {r#"
        same x y = eq x y

        right : Int -> Bool
        right n = same n n

        wrong : Int -> Bool
        wrong n = same n 'c'
    "#});
    let error = one_type_error(&source);

    assert!(
        matches!(
            error.kind,
            typer::ErrorKind::ConstraintNeedsAnnotation { .. }
        ),
        "{:?}",
        error.kind
    );
    assert_eq!(error.declaration.as_str(), "same");
}

/// The class obligations of a group are read against what the whole group solved. `p`'s `eq`
/// is on a variable its own body leaves open and `q` makes an `Int`, so nothing is left to
/// ask an annotation for. In the second module nothing makes it anything, and the error is at
/// `p`, whose `eq` it is, and not at `q`.
///
/// Mutation-checked by discharging each member's obligations against its own solution: the
/// first module is rejected.
#[test]
fn a_groups_obligations_are_read_against_the_whole_group() {
    let decided = with_eq(indoc::indoc! {r#"
        p n m = if eq n m then True else q n m
        q n m = if eq n 1 then True else p m n
    "#});
    assert!(run(&decided).is_ok(), "{:?}", run(&decided).err());

    let open = with_eq(indoc::indoc! {r#"
        p n m = if eq n m then True else q n m
        q n m = p m n
    "#});
    let error = one_type_error(&open);
    assert!(
        matches!(
            error.kind,
            typer::ErrorKind::ConstraintNeedsAnnotation { .. }
        ),
        "{:?}",
        error.kind
    );
    assert_eq!(error.declaration.as_str(), "p");
}

/// A name that did not resolve explains a field read from it in a group of several members
/// as it does in one declaration, so the group reports nothing beside the name's own error.
///
/// Mutation-checked by handing the group's joint solve no holes: `missing.x` is then
/// reported as a record type nothing supplies.
#[test]
fn a_hole_explains_a_field_read_from_it_in_a_group() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        p b = if b then missing.x else q b
        q b = p b
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let zelkova_compiler::canonical::Canonicalized {
        module: canonical, ..
    } = canonicalize_recovering_with_interfaces(source, &interfaces);
    let typer::TypeCheck { errors, .. } = typer::type_check_recovering(&canonical, &interfaces);

    assert!(errors.is_empty(), "{:?}", errors);
}

/// A declaration the term language cannot express is an error, not a skip: it comes back
/// [`Solved::Rejected`], and the error says what the typer was not given.
///
/// Canonicalization is given an interface that declares `Maybe` and the typer is not, so
/// `Just` names a union the typer holds no declaration of and `translate_pattern` has no
/// case to translate it to: nothing about `unwrap` is checked, including its annotation.
/// A parameter's pattern goes through `translate_pattern` as a `case` branch's does. No
/// source checked against the interfaces it was canonicalized with reaches this, which is
/// why the mismatch has to be built by hand.
///
/// The error is asserted by variant, and its caret on the pattern that names the union:
/// the construct that stopped the translation is what the span points at, not the whole
/// declaration.
///
/// Mutation-checked twice: restoring the old skip in `type_check` (inserting
/// `Solved::Rejected` and `continue`-ing without pushing the error) leaves `unwrap` marked
/// and the error list empty, so the `NotInReach` assertion goes red; handing `NodeSpan::none()`
/// to the variant in `translate_pattern` instead of `pattern.span` leaves the variant
/// assertion passing and turns the range red.
#[test]
fn a_declaration_the_typer_cannot_translate_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        unwrap : Maybe Int -> Int
        unwrap (Just k) = k
    "#};

    let canonicalized_against =
        HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let canonical = canonicalize_with_interfaces(source, &canonicalized_against)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let typed_against = HashMap::from([basics_interface(), char_interface()]);
    let typer::TypeCheck { solved, errors, .. } =
        typer::type_check_recovering(&canonical, &typed_against);

    assert!(
        matches!(solved.get(&Name::new("unwrap")), Some(Solved::Rejected)),
        "expected `unwrap` to be marked rejected, got {:?}",
        solved.get(&Name::new("unwrap"))
    );

    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    assert_eq!(error.declaration, Name::new("unwrap"));
    match &error.kind {
        typer::ErrorKind::NotInReach {
            missing: typer::Missing::Union(name),
            ..
        } => assert_eq!(name.unqualified_name(), Name::new("Maybe")),
        other => panic!("expected the union to be missing, got {:?}", other),
    }

    assert!(error.message().contains("`Maybe`"), "{}", error.message());

    // `NodeSpan`'s `PartialEq` always answers `true`, so the range is what proves the
    // position: the pattern that names the union.
    let labels = error.labels();
    assert_eq!(ranges(&labels), vec![range_of(source, "Just k")]);
}

/// The same mismatch inside an instance's binding is an error on that binding, named as
/// an instance's binding is, and the binding is [`Solved::Rejected`] like a declaration.
///
/// The binding's body names `Nothing`, a constructor of the union the typer is not
/// given; the translation fails there and `InstanceCheck::of` pushes the error, with the
/// instance's head line in its note.
///
/// Mutation-checked by restoring the old arm of `InstanceCheck::of` that skipped a binding
/// it could not translate without an error: the error list is empty and the assertion on
/// it goes red.
#[test]
fn an_instance_binding_the_typer_cannot_translate_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        class Pick a where
          pick : a -> Int
        instance Pick Int where
          pick n =
            case Nothing of
              _ -> n
    "#};

    let canonicalized_against =
        HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let canonical = canonicalize_with_interfaces(source, &canonicalized_against)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let typed_against = HashMap::from([basics_interface(), char_interface()]);
    let typer::TypeCheck {
        instances, errors, ..
    } = typer::type_check_recovering(&canonical, &typed_against);

    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    match &error.kind {
        typer::ErrorKind::NotInReach {
            missing: typer::Missing::Constructor(name),
            ..
        } => assert_eq!(name.unqualified_name(), Name::new("Nothing")),
        other => panic!("expected the constructor to be missing, got {:?}", other),
    }
    assert_eq!(error.declaration, Name::new("pick"));
    assert_eq!(
        error.notes()[0],
        "in the binding of `pick` in the instance `Pick Int`"
    );
    assert_eq!(ranges(&error.labels()), vec![range_of(source, "Nothing")]);

    let [instance] = instances.as_slice() else {
        panic!("expected one instance, got {:?}", instances);
    };
    assert!(
        matches!(
            instance.bindings.as_slice(),
            [(name, Solved::Rejected)] if name == &Name::new("pick")
        ),
        "got {:?}",
        instance.bindings
    );
}

/// A module with one ill-typed declaration still answers for every declaration:
/// `type_check_recovering` hands back the well-typed one's term beside the error, and
/// marks the ill-typed one rejected rather than leaving it out.
///
/// Mutation-checked by making `type_check_recovering` return an empty `solved` when it
/// has errors: `ok` is then missing and its assertion goes red. Dropping the
/// `Solved::Rejected` insert instead turns the `bad` assertion red.
#[test]
fn a_module_with_a_type_error_still_answers_for_every_declaration() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        ok : Int
        ok = 1
        bad : Int
        bad = 'a'
    "#};

    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    let typer::TypeCheck { solved, errors, .. } =
        typer::type_check_recovering(&canonical, &interfaces);

    match solved.get(&Name::new("ok")) {
        Some(Solved::Typed { term, .. }) => assert_eq!(format!("{}", term.tpe), "Int"),
        other => panic!("expected `ok` to be typed, got {:?}", other),
    }
    assert!(
        matches!(solved.get(&Name::new("bad")), Some(Solved::Rejected)),
        "expected `bad` to be marked rejected, got {:?}",
        solved.get(&Name::new("bad"))
    );

    assert_eq!(errors.len(), 1, "got {:?}", errors);
    assert_eq!(errors[0].declaration, Name::new("bad"));
}

// ── Float and String literal patterns ────────────────────────────────────────

/// A float pattern holds the scrutinee to `Float`, so a `case` over an `Int` that writes
/// one is a type error, with the pattern among the carets.
///
/// Mutation-checked by removing the `Float` arm from `translate_pattern`: the declaration
/// is then unchecked, no error is raised, and `type_errors` panics on the module
/// checking.
#[test]
fn a_float_pattern_over_an_int_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (label)

        label : Int -> Int
        label n =
          case n of
            1.5 ->
              1

            _ ->
              0
    "#};

    let error = one_type_error(source);

    match &error.kind {
        typer::ErrorKind::UnificationFailed { left, right, .. } => {
            let sides = [left.to_string(), right.to_string()];
            assert!(
                sides.contains(&"Int".to_string()) && sides.contains(&"Float".to_string()),
                "expected `Int` against `Float`, got {:?}",
                sides
            );
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    // The caret is under the pattern, not under the scrutinee.
    let labels = error.labels();
    let primary: Vec<_> = labels
        .iter()
        .filter(|label| label.primary)
        .cloned()
        .collect();
    assert_eq!(ranges(&primary), vec![range_of(source, "1.5")]);
}

/// The ticket's own example: a string pattern holds the scrutinee to `String`, so
/// `case 1 of "a" -> …` is a type error.
///
/// Mutation-checked by removing the `String` arm from `translate_pattern`: the
/// declaration is then unchecked, no error is raised, and `type_errors` panics on the
/// module checking.
#[test]
fn a_string_pattern_over_an_int_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (label)

        label : Int
        label =
          case 1 of
            "a" ->
              1

            _ ->
              0
    "#};

    let error = one_type_error(source);

    match &error.kind {
        typer::ErrorKind::UnificationFailed { left, right, .. } => {
            let sides = [left.to_string(), right.to_string()];
            assert!(
                sides.contains(&"Int".to_string()) && sides.contains(&"String".to_string()),
                "expected `Int` against `String`, got {:?}",
                sides
            );
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    let labels = error.labels();
    // The scrutinee is what is blamed, and the pattern is what it is held to.
    let scrutinee = range_of(source, "case 1 of");
    let literal = scrutinee.start + "case ".len()..scrutinee.start + "case 1".len();
    assert_eq!(ranges(&labels), vec![literal, range_of(source, "\"a\"")]);
}

/// A float or string pattern is what types an unannotated scrutinee, at any depth: here
/// as a `case` branch's pattern, a parameter's, and a tuple's element.
///
/// Mutation-checked by removing either arm from `translate_pattern`: the declaration that
/// writes that pattern is rejected with an error and `typed_declaration` panics.
#[test]
fn float_and_string_patterns_type_what_they_match() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        isHalf x =
          case x of
            0.5 ->
              1

            _ ->
              0

        isHello s =
          case s of
            "hello" ->
              1

            _ ->
              0

        unwrap : (Float, Int) -> Int
        unwrap (1.5, k) = k

        pair p =
          case p of
            ("a", k) ->
              k

            _ ->
              0
    "#});

    assert_eq!(
        format!("{}", typed_declaration(&solved, "isHalf").tpe),
        "Float -> Int"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "isHello").tpe),
        "String -> Int"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "unwrap").tpe),
        "( Float, Int ) -> Int"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "pair").tpe),
        "( String, Int ) -> Int"
    );
}

// ── Patterns in parameters ────────────────────────────────────────────────────

/// A parameter written as a tuple pattern is typed, and its type is read off the
/// pattern: `first` is never annotated, so the tuple it takes and the element it
/// returns are everything inference had to go on.
///
/// Mutation-checked by restoring `wrap_with_patterns`'s `_ => None` for every pattern
/// other than a variable or `_`: `first` is rejected and the lookup panics.
#[test]
fn a_tuple_pattern_parameter_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (answer)
        answer : Int
        answer = 1
        first (x, _) = x
    "#};

    let solved = solved(source);

    // The variables' numbering is inference's business, so the shape is what is
    // compared: a pair, whose first element is what comes back.
    let rendered = format!("{}", typed_declaration(&solved, "first").tpe);
    let shape = rendered
        .strip_prefix("( ")
        .and_then(|rest| rest.split_once(", "))
        .and_then(|(first, rest)| rest.split_once(" ) -> ").map(|(_, back)| (first, back)));
    match shape {
        Some((first, back)) => assert_eq!(
            first, back,
            "`first` returns the first element: {}",
            rendered
        ),
        None => panic!("expected `( a, b ) -> a`, got {}", rendered),
    }
}

/// A tuple pattern heading a `case` branch is typed the way one in a parameter is: the
/// translation is `translate_pattern`'s, which both positions share.
///
/// Mutation-checked by removing `translate_pattern`'s `PatternKind::Tuple` arm, so a
/// tuple pattern falls through to the catch-all again: `swap` is rejected and the lookup
/// panics.
#[test]
fn a_tuple_pattern_in_a_case_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (swap)
        swap : (Int, Char) -> (Char, Int)
        swap pair =
          case pair of
            (a, b) -> (b, a)
    "#};

    let solved = solved(source);

    assert_eq!(
        format!("{}", typed_declaration(&solved, "swap").tpe),
        "( Int, Char ) -> ( Char, Int )"
    );
}

/// A parameter written as a constructor pattern over a union of the same module is
/// typed — `Basics.never`'s shape, where the union is recursive and the function calls
/// itself on what the pattern bound.
///
/// Mutation-checked by restoring `wrap_with_patterns`'s `_ => None`: `never` comes back
/// rejected and the lookup panics.
#[test]
fn a_constructor_pattern_parameter_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Never = JustOneMore Never
        never : Never -> a
        never (JustOneMore nvr) = never nvr
    "#};

    let solved = solved(source);

    let rendered = format!("{}", typed_declaration(&solved, "never").tpe);
    assert_eq!(rendered, "Never -> a");
}

/// A parameter's pattern is checked against the type the annotation gives that
/// parameter, and the mismatch is reported as the parameter's: the caret is under the
/// pattern, and the rule the note states is about a parameter, not about a `case` the
/// source never wrote.
///
/// Mutation-checked by handing `constraint::collect` `Reason::CasePattern` for a
/// `CaseForm::Parameter` match as well: the note then speaks of a `case` and the last
/// assertion goes red.
#[test]
fn a_parameter_pattern_that_does_not_match_its_annotation_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        bad : Int -> Int
        bad (x, y) = x
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels).first(),
        Some(&range_of(source, "(x, y)")),
        "expected the caret under the pattern, got {:?}",
        labels
    );
    assert_eq!(labels[0].message, "this pattern");
    assert!(
        error
            .notes()
            .iter()
            .any(|n| n == "a parameter's pattern must match the type of the argument it takes"),
        "the note should state the parameter's rule, got {:?}",
        error.notes()
    );
}

/// A body of the wrong type under a patterned parameter is blamed on the body, and
/// reported as the declaration's: the pattern matches its argument, so neither the
/// caret nor the note may say it does not, and there is no `case` in the source for
/// either to name.
///
/// The tuple is the shape that used to misblame: its elements are fresh variables that
/// only the pattern's constraint ties to the argument, so a branch constraint solved
/// before it settled them from the declared result instead. The constructor has
/// concrete arguments and was always blamed on the body, but as a `case` branch.
///
/// Mutation-checked two ways, each red on its own: pushing the branch constraint in
/// `constraint::collect` before the pattern's (the tuple's caret moves onto `(x, _)`),
/// and handing it `Reason::CaseBranch` for a `CaseForm::Parameter` match as well (the
/// label says "this branch of the `case`").
#[test]
fn a_parameter_patterns_body_of_the_wrong_type_is_blamed_on_the_body() {
    let sources = [
        (
            indoc::indoc! {r#"
                module Test exposing (..)
                f : (Int, Int) -> Char
                f (x, _) = x
            "#},
            "f : (Int, Int) -> Char",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing (..)
                type W = W Int
                f : W -> Char
                f (W x) = x
            "#},
            "f : W -> Char",
        ),
    ];

    for (source, annotation) in sources {
        let error = one_type_error(source);
        let labels = error.labels();

        assert_eq!(
            ranges(&labels),
            vec![
                range_within(source, ") = x", "x"),
                range_of(source, annotation)
            ],
            "expected the caret under the body and the annotation behind it in {}",
            source
        );
        assert_eq!(labels[0].message, "the body of this declaration");
        assert!(
            error
                .notes()
                .iter()
                .any(|n| n == "a declaration's body must have the type its annotation declares"),
            "the note should state the body's rule, got {:?}",
            error.notes()
        );
        assert!(
            !labels.iter().any(|l| l.message.contains("case"))
                && !error.notes().iter().any(|n| n.contains("case")),
            "the source wrote no `case`, got {:?} and {:?}",
            labels,
            error.notes()
        );
    }
}

/// A `case` branch of the wrong type under a tuple pattern is blamed on the branch.
/// The pattern matches the scrutinee; what disagrees with the annotation is `x`.
///
/// Mutation-checked by pushing the branch constraint in `constraint::collect` before
/// the pattern's: the tuple's element variables are then settled from the annotation's
/// `Char`, and the caret moves onto `(x, _)` with the pattern's note.
#[test]
fn a_case_branch_of_the_wrong_type_is_blamed_on_the_branch_not_its_pattern() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : (Int, Int) -> Char
        f p =
          case p of
            (x, _) -> x
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![
            range_within(source, "-> x", "x"),
            range_of(source, "f : (Int, Int) -> Char")
        ],
        "expected the caret under the branch and the annotation behind it, got {:?}",
        labels
    );
    assert_eq!(labels[0].message, "this branch of the `case`");
}

/// A patterned parameter after a plain one, and a plain one after it, are each bound
/// where they were written: `pick`'s body reads the element its second parameter bound
/// and the parameter after that, and the annotation holds only if each is the type its
/// position says.
///
/// Mutation-checked by nesting each parameter's match directly inside its own `Fun`
/// rather than inside all of them: the declaration's type is unchanged, but the typed
/// term's first three nodes are no longer the three parameters, and the depth
/// assertion goes red.
#[test]
fn a_pattern_parameter_between_plain_ones_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        pick : Int -> (Char, Int) -> Char -> (Int, Char)
        pick n (c, _) d = (n, c)
    "#};

    let solved = solved(source);
    let pick = typed_declaration(&solved, "pick");

    assert_eq!(
        format!("{}", pick.tpe),
        "Int -> ( Char, Int ) -> Char -> ( Int, Char )"
    );

    let mut depth = 0;
    let mut term = pick;
    while let TypedTermKind::Fun { body, .. } = &term.kind {
        depth += 1;
        term = body;
    }
    assert_eq!(
        depth, 3,
        "one `Fun` per parameter, outside every match: {:?}",
        pick
    );
    assert!(
        matches!(term.kind, TypedTermKind::Case { .. }),
        "inside the parameters is the match on the patterned one, got {:?}",
        term
    );
}

/// Every declaration of a `module foreign` facade comes back, each saying it has no
/// body.
///
/// A facade declares signatures and nothing else, and canonicalization gives each one a
/// synthetic placeholder body, so there is nothing for inference to do — but the
/// entries still have to be there. An empty map would read, to whatever consumes it, as
/// a facade that declares nothing, which is exactly the confusion [`Solved`] exists to
/// prevent: `ir::build` emits a declaration per facade signature.
///
/// Mutation-checked by returning `Ok(HashMap::new())` from `type_check`'s
/// `binding_foreign` branch: the count and both lookups go red. `cargo run` and
/// `stdlib_package_compiles` both stay green under that same change, which is why this
/// test is here — they walk `Js.Bitwise` but read only whether the pass errored.
#[test]
fn a_facade_declaration_comes_back_with_no_body() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (and, complement)

        unsafe and : Int -> Int -> Int
        unsafe complement : Int -> Int
    "#};

    let solved = solved(source);

    assert_eq!(solved.len(), 2, "got {:?}", solved);
    for name in ["and", "complement"] {
        match solved.get(&Name::new(name)) {
            Some(Solved::NoBody) => (),
            other => panic!("expected `{}` to have no body, got {:?}", name, other),
        }
    }
}

/// An integer literal larger than a `u32` survives translation with its value.
///
/// [`Int` is 64 bits](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#numbers) (`DEC-16`), and the
/// typed term is what code is generated from, so a literal that arrives at the backend
/// narrowed is a program that computes a different number than the one written.
/// Inference cannot notice: every integer literal is an `Int` whatever its value, so
/// the module type checks either way.
///
/// Mutation-checked by putting the old truncation back in `canonical_expr_to_term`
/// (`TermKind::Int(*i as u32 as i64)`, the widened variant's spelling of what
/// `TermKind::Int(*i as u32)` did): the literal comes back as 705032704.
#[test]
fn an_int_literal_wider_than_u32_keeps_its_value() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        big : Int
        big = 5000000000
    "#};

    let solved = solved(source);

    match &typed_declaration(&solved, "big").kind {
        TypedTermKind::Int(value) => assert_eq!(*value, 5_000_000_000),
        other => panic!("expected an integer literal, got {:?}", other),
    }
}

// ── The unit type (LANG-72) ───────────────────────────────────────────────────

/// `()` has the unit type, annotated as in [the chapter's own
/// example](https://francois.monniot.eu/zelkova-lang/spec/types.html#the-unit-type) or not. The unannotated
/// declaration is the one that pins the value's own constraint: under an annotation
/// the body's fresh variable would be solved to `()` by the annotation alone.
///
/// Mutation-checked by deleting the constraint `constraint::collect` pushes for
/// `TypedTermKind::Unit`: `unit` then renders as an unsolved variable.
#[test]
fn unit_value_has_the_unit_type() {
    let source = indoc::indoc! {r#"
        module Test exposing (nothingUseful)
        nothingUseful : ()
        nothingUseful = ()
        unit = ()
    "#};

    let solved = solved(source);

    let annotated = typed_declaration(&solved, "nothingUseful");
    assert_eq!(format!("{}", annotated.tpe), "()");
    assert!(
        matches!(annotated.kind, TypedTermKind::Unit),
        "expected the unit value, got {:?}",
        annotated.kind
    );
    assert_eq!(format!("{}", typed_declaration(&solved, "unit").tpe), "()");
}

/// A parameter written `()` is typed, as in [the patterns chapter's
/// example](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#the-unit-pattern). Without an annotation, the
/// pattern is the only thing saying what the parameter's type is.
///
/// Mutation-checked by making `pattern_constraints` place no constraint for a
/// `TermPatternKind::Unit`: `ignore` then renders with an unsolved parameter.
#[test]
fn a_unit_pattern_parameter_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, always)
        type Flag
          = On
          | Off
        always : () -> Flag
        always () =
          On
        ignore () =
          Off
    "#};

    let solved = solved(source);

    assert_eq!(
        format!("{}", typed_declaration(&solved, "always").tpe),
        "() -> Flag"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "ignore").tpe),
        "() -> Flag"
    );
}

/// `()` where an `Int` is expected is a type error, and the caret sits under the
/// `()` with the annotation behind it.
///
/// Mutation-checked two ways, each red on its own: deleting the constraint
/// `constraint::collect` pushes for `TypedTermKind::Unit` (the module then checks),
/// and giving that constraint `NodeSpan::none()` instead of the term's span (the
/// primary label falls back to the whole declaration).
#[test]
fn unit_where_an_int_is_expected_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (x)
        x : Int
        x = ()
    "#};
    let error = one_type_error(source);

    assert_eq!(error.message(), "cannot match `Int` with `()`");

    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![range_of(source, "()"), range_of(source, "x : Int")],
        "expected a caret under `()` and the annotation behind it"
    );
    assert!(labels[0].primary, "`()` is what has to change");
    assert_eq!(labels[0].message, "this unit value");
}

/// A `()` pattern where the argument is an `Int` is the parameter's mismatch.
///
/// Mutation-checked by making `pattern_constraints` place no constraint for a
/// `TermPatternKind::Unit`: the module then checks.
#[test]
fn a_unit_pattern_against_an_int_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (bad)
        bad : Int -> Int
        bad () = 1
    "#};
    let error = one_type_error(source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels).first(),
        Some(&range_of(source, "()")),
        "expected the caret under the pattern, got {:?}",
        labels
    );
    assert_eq!(labels[0].message, "this pattern");
}

/// A `()` written as a tuple's element is typed, as `_` there is. Without an
/// annotation, the nested `()` is the only thing saying what the second element's type
/// is.
///
/// Mutation-checked two ways, each red on its own: making `translate_sub_pattern`
/// answer `None` for a `()` (neither declaration is typed), and making
/// `pattern_constraints` place no constraint for a `TermPatternKind::Unit` (`second`
/// then renders with an unsolved element).
#[test]
fn a_nested_unit_pattern_is_typed() {
    let source = indoc::indoc! {r#"
        module Test exposing (first)
        first : (Int, ()) -> Int
        first (x, ()) = x
        second (c, ()) = 'a'
    "#};

    let solved = solved(source);

    assert_eq!(
        format!("{}", typed_declaration(&solved, "first").tpe),
        "( Int, () ) -> Int"
    );
    // `c`'s type is left free, and a free variable renders under its numeric id.
    let second = format!("{}", typed_declaration(&solved, "second").tpe);
    assert!(second.ends_with(", () ) -> Char"), "got {}", second);
}

/// A `()` written as a tuple's element, where that element is an `Int`, is a type error
/// with the caret under the nested `()` — reported by the typer, rather than the
/// declaration going untyped and surfacing only at code generation.
///
/// Mutation-checked two ways, each red on its own: making `translate_sub_pattern`
/// answer `None` for a `()` (the declaration is then skipped and no type error is
/// reported), and making `pattern_constraints` place no constraint for a
/// `TermPatternKind::Unit` (the module then checks).
#[test]
fn a_nested_unit_pattern_against_an_int_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (bad)
        bad : (Int, Int) -> Int
        bad (x, ()) = x
    "#};
    let error = one_type_error(source);
    // `()` also occurs inside `(x, ())`'s own parentheses, so the needle is the nested
    // `()` and the tuple's closing parenthesis after it.
    let nested = range_of(source, "())");
    let nested = nested.start..nested.start + 2;

    let labels = error.labels();
    assert_eq!(
        ranges(&labels).first(),
        Some(&nested),
        "expected the caret under the nested `()`, got {:?}",
        labels
    );
}

// ── Nested constructor patterns ──────────────────────────────────────────────

/// The unions the nested-pattern tests below match on.
///
/// The module exposes only them, so that a declaration below can be left unannotated
/// and have its type inferred from its patterns alone.
const NESTED_UNIONS: &str = indoc::indoc! {r#"
    module Test exposing (Flag, Count, Shape, Boxed, Wrapper)
    type Flag = On | Off
    type Count = One | Many
    type Shape = Dot | Circle Count
    type Boxed = Boxed Count
    type Wrapper = Wrapper Shape
"#};

/// The first branch's pattern of the `case` that `term`'s body is, under however many
/// parameters it takes.
fn first_branch_pattern(term: &TypedTerm) -> &zelkova_compiler::ir::TermPattern {
    match &term.kind {
        TypedTermKind::Fun { body, .. } => first_branch_pattern(body),
        TypedTermKind::Case { branches, .. } => &branches[0].0,
        other => panic!("expected a `case` under the parameters, got {:?}", other),
    }
}

/// Every name `pattern` binds below its top, with the solved type of the position it is
/// bound at, in source order.
fn nested_bindings(pattern: &zelkova_compiler::ir::TermPattern) -> Vec<(String, String)> {
    use zelkova_compiler::ir::TermPatternKind;

    let subs: Vec<_> = match &pattern.kind {
        TermPatternKind::Constructor { args, .. } | TermPatternKind::Hole { args } => {
            args.iter().collect()
        }
        TermPatternKind::Tuple { elements } => elements.iter().collect(),
        _ => vec![],
    };
    subs.into_iter()
        .flat_map(|sub| match &sub.pattern.kind {
            TermPatternKind::Bind(name) => vec![(name.clone(), sub.tpe.to_string())],
            _ => nested_bindings(&sub.pattern),
        })
        .collect()
}

/// A `case` over a tuple with a constructor in each element: `On` and `(Circle n)` are
/// the only things saying what the two elements' types are, and `n` is bound at the
/// type `Circle` declares for its argument.
///
/// Mutation-checked two ways, each red on its own: restoring the refusal in
/// `translate_sub_pattern` (anything but a variable, `_` or `()` answers an `Err`), so
/// `pick` comes back rejected and `typed_declaration` panics; and making
/// `pattern_constraints` stop at the top of a pattern rather than recurse into its
/// sub-patterns, so nothing says what the elements are and the type comes out with two
/// unsolved variables.
#[test]
fn a_constructor_in_a_tuple_element_is_typed() {
    let source = format!(
        "{}{}",
        NESTED_UNIONS,
        indoc::indoc! {r#"
            pick pair =
              case pair of
                (On, (Circle n)) ->
                  n
        "#}
    );

    let solved = solved(&source);
    let pick = typed_declaration(&solved, "pick");

    assert_eq!(format!("{}", pick.tpe), "( Flag, Shape ) -> Count");
    assert_eq!(
        nested_bindings(first_branch_pattern(pick)),
        vec![("n".to_string(), "Count".to_string())]
    );
}

/// A `case` over a constructor holding an applied constructor: `Wrapper (Circle n)`
/// binds `n` two levels down, at `Circle`'s argument type, and `Wrapper` alone says what
/// the scrutinee is.
///
/// Mutation-checked by restoring the refusal in `translate_sub_pattern`: `inner` comes
/// back rejected, and `typed_declaration` panics.
#[test]
fn an_applied_constructor_in_a_constructor_argument_is_typed() {
    let source = format!(
        "{}{}",
        NESTED_UNIONS,
        indoc::indoc! {r#"
            inner w =
              case w of
                Wrapper (Circle n) ->
                  n
        "#}
    );

    let solved = solved(&source);
    let inner = typed_declaration(&solved, "inner");

    assert_eq!(format!("{}", inner.tpe), "Wrapper -> Count");
    assert_eq!(
        nested_bindings(first_branch_pattern(inner)),
        vec![("n".to_string(), "Count".to_string())]
    );
}

/// A nested constructor of a union other than the one its position holds is a type
/// error, with the caret under the nested pattern — its name and argument, the span the
/// grammar gives it, since the parentheses around it group and build no node — rather than
/// under `Wrapper` or the whole branch.
///
/// Mutation-checked three ways, each red on its own: restoring the refusal in
/// `translate_sub_pattern` (the declaration is skipped and the module checks), making
/// `pattern_constraints` stop at the top of a pattern rather than recurse into its
/// sub-patterns (the module checks), and restoring the grammar's
/// `"(" QualTypeIdent Pattern+ ")"` alternative, whose span includes the parentheses
/// (the range assertion fails).
#[test]
fn a_nested_constructor_of_the_wrong_type_is_a_type_error() {
    let source = format!(
        "{}{}",
        NESTED_UNIONS,
        indoc::indoc! {r#"
            bad : Wrapper -> Count
            bad w =
              case w of
                Wrapper (Boxed n) ->
                  n
        "#}
    );

    let error = one_type_error(&source);

    let labels = error.labels();
    assert_eq!(
        ranges(&labels).first(),
        Some(&range_of(&source, "Boxed n")),
        "expected the caret under the nested pattern, got {:?}",
        labels
    );
    assert_eq!(labels[0].message, "this pattern");
}

// ── `Task`, as `std/core/src/Task.zel` declares it ───────────────────────────

/// The interfaces a module outside `zelkova-core` sees when the real `Task.zel` is in
/// the build: `Basics`, `Char`, and `Task` itself, checked from `std/core`'s source
/// rather than the hand-built double `task_interface` supplies.
fn interfaces_with_task() -> HashMap<Name, zelkova_compiler::Interface> {
    let source = include_str!("../../../std/core/src/Task.zel");
    let core = zelkova_compiler::PackageName::new("zelkova-core").unwrap();
    let mut interfaces = core_basics_interfaces();
    let task = check_module(&core, &interfaces, &parse_source(source))
        .unwrap_or_else(|error| panic!("expected Task.zel to check, got {:?}", error));

    interfaces.insert(char_interface().0, char_interface().1);
    interfaces.insert(task.canonical.name.name().clone(), task.to_interface(None));
    interfaces
}

/// `source`, a module of an ordinary package, checked against [`interfaces_with_task`].
fn run_with_task(
    source: &str,
) -> Result<zelkova_compiler::CheckedModule, zelkova_compiler::CompilationError> {
    check_module(
        &test_package(),
        &interfaces_with_task(),
        &parse_source(source),
    )
}

/// `Task.succeed`, `Task.map` and `Task.andThen` have the types the
/// [chapter](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#sequencing) writes, and a module with
/// no `import` reaches `Task` through the default imports.
///
/// Each annotation is an instance of the whole signature, so a function whose type is
/// narrower or of another shape (`map` with its arguments swapped, say) does not unify with
/// it. One typed more loosely does, which is what
/// [`and_then_gives_the_task_its_function_returns`] rules out for `andThen`.
///
/// Mutation-checked by narrowing `map`'s annotation in `Task.zel` to
/// `(a -> a) -> Task a -> Task a`, which keeps `Task.zel` itself valid: the `mapped` line
/// below then fails to type. (Swapping `map`'s parameters instead breaks `Task.zel`, and
/// every test here goes red at load.) Narrowing `andThen`'s annotation to
/// `(a -> Task a) -> Task a -> Task a` makes the `sequenced` line fail the same way.
#[test]
fn task_functions_have_the_documented_signatures() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        one : Task Int
        one = Task.succeed 1

        wrap : Int -> Task Int
        wrap = Task.succeed

        mapped : (Int -> Bool) -> Task Int -> Task Bool
        mapped = Task.map

        sequenced : (Int -> Task Bool) -> Task Int -> Task Bool
        sequenced = Task.andThen
    "#};

    if let Err(error) = run_with_task(source) {
        panic!("expected the module to type check, got {:?}", error);
    }
}

/// `Task.andThen`'s result is the `Task` its function returns, not the one it was handed: a
/// function returning a `Task Bool`, handed a `Task Int`, does not give a `Task Int`.
///
/// Mutation-checked by annotating `andThen` in `Task.zel` as
/// `(a -> Task b) -> Task a -> Task c`, with its helpers removed and a body that satisfies
/// any `c`: the module then checks.
#[test]
fn and_then_gives_the_task_its_function_returns() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        yes : Int -> Task Bool
        yes _ = Task.succeed True

        sequenced : Task Int
        sequenced = Task.andThen yes (Task.succeed 1)
    "#};

    match run_with_task(source) {
        Err(CompilationError::Type(errors, _)) => {
            assert_eq!(errors.len(), 1, "expected one type error, got {:?}", errors)
        }
        other => panic!("expected a type error, got {:?}", other.map(|_| ())),
    }
}

/// A `Task Int` where a `Task Bool` is expected is a type error, so `Task`'s parameter
/// is a real one and not something the checker ignores.
///
/// Mutation-checked by making `unify_one_constraint`'s ADT arm compare no arguments
/// (`.filter(|_| false)` before its `collect`): `bools = ints` then checks.
#[test]
fn a_task_int_where_a_task_bool_is_expected_is_a_type_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        ints : Task Int
        ints = Task.succeed 1

        bools : Task Bool
        bools = ints
    "#};

    match run_with_task(source) {
        Err(CompilationError::Type(errors, _)) => {
            assert_eq!(errors.len(), 1, "expected one type error, got {:?}", errors)
        }
        other => panic!("expected a type error, got {:?}", other.map(|_| ())),
    }
}

/// Outside `zelkova-core`, neither `Task`'s constructor nor `Done` can be named: the
/// type is exposed opaquely, and `Done` not at all. Naming either is a canonicalization
/// error, not a type error, so the checker never sees the source.
///
/// Mutation-checked by exposing `Task(..)` in `Task.zel`'s header (the constructor line
/// then checks) and, separately, by adding `Done` to it (the `Done` line then checks).
#[test]
fn outside_core_the_task_constructor_and_done_cannot_be_named() {
    let constructor = indoc::indoc! {r#"
        module Test exposing (..)
        forged : Task Int
        forged = Task.Task
    "#};
    let done = indoc::indoc! {r#"
        module Test exposing (..)
        stop : Task.Done -> Int
        stop _ = 1
    "#};

    for source in [constructor, done] {
        match run_with_task(source) {
            Err(CompilationError::Canonical(_, _)) => {}
            other => panic!(
                "expected a canonicalization error, got {:?}",
                other.map(|_| ())
            ),
        }
    }
}

// ── Records (`LANG-51`) ───────────────────────────────────────────────────────

/// The label sets of `labels`, in order — what a record term's fields are written in.
fn field_labels(fields: &[zelkova_compiler::ir::Field<TypedTerm>]) -> Vec<&str> {
    fields.iter().map(|field| field.label.as_str()).collect()
}

/// The body of a declaration of `arity` parameters: the term under its `Fun`s.
fn body_of(term: &TypedTerm, arity: usize) -> &TypedTerm {
    let mut term = term;
    for _ in 0..arity {
        match &term.kind {
            TypedTermKind::Fun { body, .. } => term = body,
            other => panic!("expected a parameter, got {:?}", other),
        }
    }
    term
}

/// The primary label's range, which every error below has exactly one of.
fn primary_range(error: &typer::Error) -> Range<usize> {
    let primary: Vec<_> = error.labels().into_iter().filter(|l| l.primary).collect();
    assert_eq!(
        primary.len(),
        1,
        "expected one primary label, got {:?}",
        primary
    );
    primary[0].span.to_range()
}

/// A record's type is the record type its fields spell out, and the term keeps the
/// fields in the order they were written while the type writes them in label order —
/// only the type is a set.
///
/// Mutation-checked by dropping the `Reason::RecordFields` equation from
/// `constraint::collect`'s record arm: `point`'s type is then an unsolved `t…` and the
/// first assertion goes red.
#[test]
fn a_record_has_the_record_type_of_its_fields() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        point =
          { y = 'c', x = True }
    "#});

    let point = typed_declaration(&solved, "point");
    assert_eq!(format!("{}", point.tpe), "{ x : Bool, y : Char }");
    match &point.kind {
        TypedTermKind::Record(fields) => assert_eq!(field_labels(fields), vec!["y", "x"]),
        other => panic!("expected a record, got {:?}", other),
    }
}

/// `{ low : Int, high : Char }` and `{ high : Char, low : Int }` are one type, so either
/// declaration satisfies either annotation.
///
/// Mutation-checked by pairing the two records' field types in opposite orders in the
/// `Record`/`Record` arm of `unify_one_constraint` (`fields2.values().rev()` zipped with
/// `fields1`'s): `Int` meets `Char` and `swapped` is rejected.
#[test]
fn the_two_spellings_of_one_record_type_unify() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        taken : { low : Int, high : Char }
        taken =
          { low = 1, high = 'c' }

        swapped : { high : Char, low : Int }
        swapped =
          taken
    "#});

    assert_eq!(
        format!("{}", typed_declaration(&solved, "swapped").tpe),
        "{ high : Char, low : Int }"
    );
}

/// Two record types with different labels do not unify, and the diagnostic names the
/// labels each has that the other lacks, in the headline's order.
///
/// Mutation-checked by dropping the label-set guard of the `Record`/`Record` arm of
/// `unify_one_constraint`, which then unifies the labels the two share and nothing else:
/// `point` checks and `one_type_error` panics.
#[test]
fn two_record_types_of_different_labels_do_not_unify() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        point : { x : Int, z : Int }
        point =
          { y = 1, z = 2 }
    "#};

    let error = one_type_error(source);
    match &error.kind {
        // The fields' own types are not solved yet when the record's equation fails —
        // a term's equations come before its children's — so the labels are what is
        // compared.
        typer::ErrorKind::UnificationFailed { left, right, .. } => {
            let labels = |tpe: &typer::Type| match tpe {
                typer::Type::Record(fields) => fields
                    .keys()
                    .map(|label| label.as_str().to_string())
                    .collect::<Vec<_>>(),
                other => panic!("expected a record type, got {:?}", other),
            };
            assert_eq!(labels(left), vec!["x", "z"]);
            assert_eq!(labels(right), vec!["y", "z"]);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert!(
        error.notes().contains(
            &"the first record type has a field `x` that the second does not, and the second has a field `y` that the first does not"
                .to_string()
        ),
        "got {:?}",
        error.notes()
    );
}

/// Two record types whose label sets differ on one side only: the note names that side
/// alone, by the headline's order, and says "fields" for more than one.
///
/// Mutation-checked twice, once per one-sided arm of `label_difference`: swapping
/// "first" and "second" in the `(false, true)` arm turns `missing`'s note red, and in the
/// `(true, false)` arm `extra`'s.
#[test]
fn a_label_set_differing_on_one_side_names_that_side() {
    let extra = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        extra : { x : Int }
        extra =
          { x = 1, y = 2 }
    "#});
    assert!(
        extra.notes().contains(
            &"the second record type has a field `y` that the first does not".to_string()
        ),
        "got {:?}",
        extra.notes()
    );

    let missing = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        missing : { x : Int, y : Int, z : Int }
        missing =
          { x = 1 }
    "#});
    assert!(
        missing.notes().contains(
            &"the first record type has fields `y`, `z` that the second does not".to_string()
        ),
        "got {:?}",
        missing.notes()
    );
}

/// The occurs check goes into a record's fields: a record holding the value it is the
/// type of would be the infinite type `a = { x : a }`. Neither declaration is annotated,
/// because an annotation's variable is rigid and a rigid variable is not solved to a record
/// at all (`an_annotation_variable_cannot_be_solved_to_a_type`).
///
/// Mutation-checked by giving `occurs` the arm `Type::Record(_fields) => false`: `wrapped`
/// and `rewrapped` then both type check, and `one_type_error` panics.
#[test]
fn a_record_cannot_hold_its_own_type() {
    for source in [
        indoc::indoc! {r#"
            module Test exposing ()

            same : a -> a -> a
            same x y =
              x

            wrapped r =
              same r { x = r }
        "#},
        indoc::indoc! {r#"
            module Test exposing ()

            same : a -> a -> a
            same x y =
              x

            rewrapped r =
              same { x = r } r
        "#},
    ] {
        let error = one_type_error(source);
        assert!(
            matches!(&error.kind, typer::ErrorKind::CircularType { .. }),
            "got {:?}",
            error.kind
        );
    }
}

/// An annotation's variable is not solved to a record either: `a` would have to be `{ x : a }`,
/// and that is a rigid variable the body cannot make something of its own, not a circular
/// type.
///
/// Mutation-checked by not making an annotation's variables rigid in
/// `value_to_term_and_annotation` (leaving out its `make_rigid`): the error is then a
/// `CircularType` and `rigid_variable_of` panics.
#[test]
fn an_annotation_variable_is_not_solved_to_a_record_holding_it() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        loop : a -> a
        loop r =
          { x = r }
    "#};
    let error = one_type_error(source);

    assert_eq!(
        rigid_variable_of(&error),
        ("a".to_string(), "{ x : a }".to_string())
    );
}

/// An access has the type of the field it reads, and a field read at another type is
/// an error under the access, explained by the annotation the record type came from.
///
/// Mutation-checked by having `FieldConstraint::read` answer an equation between the
/// field's type and itself, which skips the lookup's equation: `wrong` then checks and
/// `one_type_error` panics, and `nameOf`'s body is an unsolved `t…`.
#[test]
fn a_field_access_has_the_type_of_its_field() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        nameOf : { name : Char, age : Int } -> Char
        nameOf person =
          person.name
    "#});
    let body = body_of(typed_declaration(&solved, "nameOf"), 1);
    assert!(
        matches!(body.kind, TypedTermKind::Access { .. }),
        "got {:?}",
        body
    );
    assert_eq!(format!("{}", body.tpe), "Char");

    let source = indoc::indoc! {r#"
        module Test exposing ()

        wrong : { name : Char } -> Int
        wrong person =
          person.name
    "#};
    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed { origin, .. } => {
            assert_eq!(origin.reason, typer::Reason::Access)
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "person.name"),
            range_of(source, "wrong : { name : Char } -> Int"),
        ]
    );
}

/// An update has the type of the record it updates, whatever its fields' new values are
/// written as.
///
/// Mutation-checked by dropping the `Reason::Update` equation from
/// `constraint::collect`'s update arm: `bump`'s body is then free to be a `Bool`, `bump`
/// checks, and `one_type_error` panics.
#[test]
fn an_update_keeps_the_type_of_its_record() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        correct : { a : Int, b : Char } -> { a : Int, b : Char }
        correct r =
          { r | a = 1 }
    "#});
    let body = body_of(typed_declaration(&solved, "correct"), 1);
    match &body.kind {
        TypedTermKind::Update { record, fields } => {
            assert_eq!(format!("{}", record.tpe), "{ a : Int, b : Char }");
            assert_eq!(field_labels(fields), vec!["a"]);
        }
        other => panic!("expected an update, got {:?}", other),
    }
    assert_eq!(format!("{}", body.tpe), "{ a : Int, b : Char }");

    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        bump : { a : Int } -> Bool
        bump r =
          { r | a = 1 }
    "#});
    assert!(
        matches!(&error.kind, typer::ErrorKind::UnificationFailed { origin, .. } if origin.reason == typer::Reason::Update),
        "got {:?}",
        error.kind
    );
}

/// An update naming a label its record type lacks is the update that adds a field, and
/// is an error under that label, with a secondary label under the annotation the record
/// type came from.
///
/// Mutation-checked by giving `FieldConstraint`'s update arm `label_span: span` (the
/// whole update): the range assertion goes red. The secondary label is mutation-checked
/// by having `FieldConstraint::read` give `MissingField` `because: None`: the labels
/// assertion goes red.
#[test]
fn an_update_naming_an_absent_field_fails_under_that_field() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        added : { taken : Int } -> { taken : Int }
        added r =
          { r | expected = 1 }
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingField {
            record,
            label,
            form,
            ..
        } => {
            assert_eq!(format!("{}", record), "{ taken : Int }");
            assert_eq!(label.as_str(), "expected");
            assert_eq!(*form, typer::RecordUse::Update);
        }
        other => panic!("expected a missing field, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "the record type `{ taken : Int }` has no field `expected`"
    );
    assert_eq!(primary_range(&error), range_of(source, "expected"));
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "expected"),
            range_of(source, "added : { taken : Int } -> { taken : Int }"),
        ]
    );
}

/// An update giving a field a value of another type is an error under that value, and
/// the record type it was held to is explained by the annotation.
///
/// Mutation-checked twice: by giving the update's `FieldConstraint` `field_span: span`
/// (the whole update), and the range assertion goes red; and by having
/// `unifier::read_fields` drop the equation a decided field constraint becomes instead of
/// solving it, so that the new value is never unified with the field: `retyped` checks
/// and `one_type_error` panics.
#[test]
fn an_update_retyping_a_field_fails_under_its_new_value() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        retyped : { x : Int } -> { x : Int }
        retyped r =
          { r | x = 'c' }
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Int");
            assert_eq!(format!("{}", right), "Char");
            assert_eq!(origin.reason, typer::Reason::UpdateField);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(primary_range(&error), range_of(source, "'c'"));
}

/// An accessor written as an argument takes its record type from the parameter it is
/// passed to, annotated or not, one written as a declaration's whole body takes it from
/// the annotation, and a label that type lacks is an error under the accessor.
///
/// Mutation-checked by giving `annotate`'s accessor arm a plain fresh variable for its
/// type, so that `constraint::collect` finds no arrow to read a field constraint off:
/// `.age` is then never looked up, `misread` checks, and `one_type_error` panics.
#[test]
fn an_accessor_is_typed_from_its_argument_position() {
    let helpers = indoc::indoc! {r#"
        module Test exposing ()

        apply : ({ name : Char } -> Char) -> { name : Char } -> Char
        apply f r =
          f r
    "#};

    let solved = solved(&format!(
        "{}{}",
        helpers,
        indoc::indoc! {r#"

            nameOf : { name : Char } -> Char
            nameOf person =
              apply .name person

            unannotated person =
              apply .name person

            direct : { name : Char } -> Char
            direct =
              .name
        "#}
    ));
    for name in ["unannotated", "direct"] {
        assert_eq!(
            format!("{}", typed_declaration(&solved, name).tpe),
            "{ name : Char } -> Char"
        );
    }
    let body = body_of(typed_declaration(&solved, "nameOf"), 1);
    let TypedTermKind::Apply { fun, .. } = &body.kind else {
        panic!("expected an application, got {:?}", body);
    };
    let TypedTermKind::Apply { arg: accessor, .. } = &fun.kind else {
        panic!("expected an application, got {:?}", fun);
    };
    assert!(
        matches!(accessor.kind, TypedTermKind::Accessor { .. }),
        "got {:?}",
        accessor
    );
    assert_eq!(format!("{}", accessor.tpe), "{ name : Char } -> Char");

    let source = format!(
        "{}{}",
        helpers,
        indoc::indoc! {r#"

            misread : { name : Char } -> Char
            misread person =
              apply .age person
        "#}
    );
    let error = one_type_error(&source);
    assert!(
        matches!(
            &error.kind,
            typer::ErrorKind::MissingField {
                form: typer::RecordUse::Accessor,
                ..
            }
        ),
        "got {:?}",
        error.kind
    );
    assert_eq!(primary_range(&error), range_of(&source, ".age"));
}

/// An accessor nothing fixes the record type of is an error naming it, under the whole
/// accessor.
///
/// Mutation-checked by having `unifier::read_fields` answer `Ok(substitution)` when a
/// pass decides nothing: `pick` then checks and `one_type_error` panics.
#[test]
fn an_accessor_nothing_fixes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        pick =
          .name
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::RecordTypeUnknown { label, form: typer::RecordUse::Accessor, .. } if label.as_str() == "name"),
        "got {:?}",
        error.kind
    );
    assert_eq!(
        error.message(),
        "cannot type the accessor `.name`: nothing in this declaration says which record type it reads"
    );
    assert_eq!(primary_range(&error), range_of(source, ".name"));
}

/// `f person = person.name` and `f r = { r | x = 1 }` are each an error with the caret
/// across the form, saying an annotation would supply the type — the use does not decide
/// the record's type — and each checks once annotated.
///
/// Mutation-checked by letting a field constraint solve its record type: in
/// `FieldConstraint::read`, a record type still a variable answered with the equation
/// between it and `{ label : field }`. Both unannotated declarations then check, as the
/// one-field record their use touches, and `one_type_error` panics.
#[test]
fn a_use_does_not_decide_a_records_type() {
    let access = indoc::indoc! {r#"
        module Test exposing ()

        f person =
          person.name
    "#};
    let update = indoc::indoc! {r#"
        module Test exposing ()

        f r =
          { r | x = 1 }
    "#};

    for (source, form, text) in [
        (access, typer::RecordUse::Access, "person.name"),
        (update, typer::RecordUse::Update, "{ r | x = 1 }"),
    ] {
        let error = one_type_error(source);
        assert!(
            matches!(&error.kind, typer::ErrorKind::RecordTypeUnknown { form: found, .. } if *found == form),
            "got {:?}",
            error.kind
        );
        assert_eq!(primary_range(&error), range_of(source, text));
        assert!(
            error
                .notes()
                .contains(&"a type annotation on `f` would supply it".to_string()),
            "got {:?}",
            error.notes()
        );
    }

    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        f : { name : Char } -> Char
        f person =
          person.name

        g : { x : Int } -> { x : Int }
        g r =
          { r | x = 1 }
    "#});
    assert_eq!(
        format!("{}", typed_declaration(&solved, "f").tpe),
        "{ name : Char } -> Char"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "g").tpe),
        "{ x : Int } -> { x : Int }"
    );
}

/// A record type supplied by a record expression written *after* the access in the
/// same declaration counts: the access is read once the whole declaration is solved.
///
/// Mutation-checked by reading the field constraints in `infer_annotated` against the
/// substitution of the annotation alone, before the body's equations are solved:
/// `r.a`'s record type is then still a variable, and `read` is rejected.
#[test]
fn a_record_written_after_an_access_supplies_its_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        first : a -> b -> a
        first x y =
          x

        same : a -> a -> a
        same x y =
          x

        read r =
          first r.a (same r { a = 'c' })
    "#});

    assert_eq!(
        format!("{}", typed_declaration(&solved, "read").tpe),
        "{ a : Char } -> Char"
    );
}

/// A field read off a field: `r.a.b` and `(.a r).b` each read the record type the first
/// read solved, and an access whose record type is only solved by a read written *after*
/// it waits for that one.
///
/// Mutation-checked by reading the field constraints in one pass only, a constraint
/// whose record type is still a variable being an error at once (`unifier::read_fields`
/// returning `field.unknown()` instead of keeping it): `later` is then rejected, since
/// `x.b` is collected before the `.a` that solves `x`.
#[test]
fn a_field_of_a_field_is_read_in_turn() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        first : a -> b -> a
        first x y =
          x

        same : a -> a -> a
        same x y =
          x

        chained : { a : { b : Int } } -> Int
        chained r =
          r.a.b

        accessed : { a : { b : Int } } -> Int
        accessed r =
          (.a r).b

        later r x =
          first x.b (same x (same r { a = { b = 'c' } }).a)
    "#});

    for name in ["chained", "accessed"] {
        assert_eq!(
            format!("{}", typed_declaration(&solved, name).tpe),
            "{ a : { b : Int } } -> Int"
        );
    }
    assert_eq!(
        format!("{}", typed_declaration(&solved, "later").tpe),
        "{ a : { b : Char } } -> { b : Char } -> Char"
    );
}

/// An unannotated chain is reported at its root, the access whose record type the rest
/// wait on, in whichever order the two are collected: `r.a.b` collects `r.a` first, and
/// `.b r.a` collects `.b` first, since an application walks its function before its
/// argument.
///
/// Mutation-checked by having `unifier::unknown` blame the first constraint left instead
/// of the first root (`unexplained.first()` alone): `.b r.a` is then reported at `.b`,
/// and its label assertion goes red.
#[test]
fn an_unannotated_chain_is_reported_at_its_root() {
    for (source, root) in [
        (
            indoc::indoc! {r#"
                module Test exposing ()

                g r =
                  r.a.b
            "#},
            "r.a.b",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing ()

                g r =
                  .b r.a
            "#},
            ".b r.a",
        ),
    ] {
        let error = one_type_error(source);
        assert!(
            matches!(&error.kind, typer::ErrorKind::RecordTypeUnknown { label, .. } if label.as_str() == "a"),
            "in {:?}, got {:?}",
            root,
            error.kind
        );
        assert_eq!(primary_range(&error), range_within(source, root, "r.a"));
    }
}

/// A type variable inside a record type is instantiated afresh at each use, like one
/// anywhere else in a declared type, so one declaration may read `{ x : a }` at two
/// field types, and a use at the wrong one is an error.
///
/// Mutation-checked by having `Types::instantiate` return a record type unchanged: the
/// two uses in `both` then share `a`, which cannot be both `Int` and `Char`, and the
/// solve panics; and `wrong`'s result is a fresh variable unrelated to its argument, so
/// it checks.
#[test]
fn a_record_type_holding_a_variable_is_instantiated_at_each_use() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        get : { x : a } -> a
        get r =
          r.x

        both : (Int, Char)
        both =
          (get { x = 1 }, get { x = 'c' })
    "#});
    let get = typed_declaration(&solved, "get");
    let a = variable_of(get);
    assert_eq!(format!("{}", get.tpe), format!("{{ x : {} }} -> {}", a, a));
    assert_eq!(
        format!("{}", typed_declaration(&solved, "both").tpe),
        "( Int, Char )"
    );

    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        get : { x : a } -> a
        get r =
          r.x

        wrong : Char
        wrong =
          get { x = 1 }
    "#});
    assert_eq!(error.declaration.as_str(), "wrong");
}

/// The text of the single type variable `term`'s type ends in — `get`'s `a`, whose
/// number is the typer's business.
fn variable_of(term: &TypedTerm) -> String {
    match &term.tpe {
        typer::Type::Fun { return_tpe, .. } => format!("{}", return_tpe),
        other => panic!("expected a function, got {:?}", other),
    }
}

/// A field read off a type that is not a record is an error under the label, with a
/// secondary label under the annotation the type came from.
///
/// Mutation-checked by answering `Ok(None)` from `FieldConstraint::read` for a type of
/// any other form: the access then waits forever and is reported as
/// `RecordTypeUnknown`, and the variant assertion goes red. The secondary label is
/// mutation-checked by having `FieldConstraint::read` give `NotARecord` `because: None`:
/// the labels assertion goes red.
#[test]
fn a_field_of_a_type_that_is_not_a_record_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Int -> Int
        f n =
          n.x
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::NotARecord { tpe, .. } if format!("{}", tpe) == "Int"),
        "got {:?}",
        error.kind
    );
    assert_eq!(primary_range(&error), range_within(source, "n.x", "x"));
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "n.x", "x"),
            range_of(source, "f : Int -> Int"),
        ]
    );
}

/// An annotation's own type variable written for the record supplies no record type:
/// `r.x` against `a` is as unknown as against no annotation at all, and the note says
/// the annotation writes a type variable there rather than asking for one.
///
/// Mutation-checked as [`a_use_does_not_decide_a_records_type`] is: letting a field
/// constraint solve its record type makes `f` check. The note is mutation-checked by
/// having `infer_annotated` pass `annotated: false` to `unifier::read_fields`: the
/// supplier is then `Annotation`, and the variant assertion goes red.
#[test]
fn a_type_variable_is_not_a_record_type() {
    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        f : a -> Int
        f r =
          r.x
    "#});
    assert!(
        matches!(
            &error.kind,
            typer::ErrorKind::RecordTypeUnknown {
                supplier: typer::Supplier::AnnotationVariable,
                ..
            }
        ),
        "got {:?}",
        error.kind
    );
    let notes = error.notes();
    assert!(
        notes.contains(&"the annotation on `f` does not say which record type this is: it writes a type variable where the record type would be spelled out".to_string()),
        "got {:?}",
        notes
    );
    assert!(
        !notes.iter().any(|note| note.contains("would supply it")),
        "got {:?}",
        notes
    );
}

/// A record type that is not part of the declaration's type — an accessor handed to a
/// parameter that takes any value — is one no annotation on the declaration could
/// supply, annotated or not, and the note says so instead of asking for one.
///
/// Mutation-checked by having `unifier::unknown` take every record type as part of the
/// declaration's (`declared.contains(&record) || true`): `annotated`'s supplier is then
/// `AnnotationVariable`, and the variant assertion goes red.
#[test]
fn a_record_type_outside_the_declarations_type_is_the_bodys_to_supply() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        first : a -> b -> a
        first x y =
          x

        annotated : Int -> Int
        annotated n =
          first n .x

        unannotated n =
          first n .x
    "#};

    let errors = type_errors(source);
    assert_eq!(errors.len(), 2, "got {:?}", errors);
    for error in &errors {
        let name = error.declaration.as_str();
        assert!(
            matches!(
                &error.kind,
                typer::ErrorKind::RecordTypeUnknown {
                    supplier: typer::Supplier::Body,
                    ..
                }
            ),
            "for {}, got {:?}",
            name,
            error.kind
        );
        assert!(
            error.notes().contains(&format!(
                "it is not part of `{}`'s type, so no annotation on `{}` could supply it",
                name, name
            )),
            "for {}, got {:?}",
            name,
            error.notes()
        );
    }
}

/// A constructor whose argument is a record is typed like any other, so a `case` on it
/// reads the record's fields.
///
/// Mutation-checked by having `canonical_type_to_typer_type` leave a record type out of the
/// environment again: `Link` then drops out of it, `value` comes back rejected, and
/// `typed_declaration` panics.
#[test]
fn a_constructor_holding_a_record_is_typed() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        type Chain
          = End
          | Link { value : Int, next : Chain }

        value : Chain -> Int
        value c =
          case c of
            Link r ->
              r.value

            End ->
              0

        link : Chain
        link =
          Link { value = 1, next = End }
    "#});

    assert_eq!(
        format!("{}", typed_declaration(&solved, "value").tpe),
        "Chain -> Int"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "link").tpe),
        "Chain"
    );
}

/// A field read off a name that did not resolve raises no type error of its own when
/// the name's real type could have supplied its record type — the record is the name
/// (`f`), the result of applying it (`h`), or a field read off either (`chained`,
/// `accessed`) — because the name's own error, the one to fix, is reported already
/// ([`DEC-23` decisions 3 and 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)). A record type
/// nothing the name could be would supply is still reported beside it (`g`).
///
/// Mutation-checked three ways, in `unifier`, each turning the first assertion red: by
/// passing `&[]` for the holes in `unknown`, at `f`; by having `reach` return its seeds'
/// variables without the rounds, at `chained`; and by seeding it with only those holes'
/// types that are a bare variable (the hole's type, not its variables), at `h`.
#[test]
fn a_field_of_an_unresolved_name_is_not_reported_again() {
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_recovering_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            f : Int
            f =
              missing.x

            h : Int -> Int
            h z =
              (missing z).x

            chained : Int
            chained =
              missing.x.y

            accessed : Int
            accessed =
              (.x missing).y

            g person =
              first missing person.name

            first : a -> b -> a
            first x y =
              x
        "#},
        &interfaces,
    );
    assert!(!canonical.errors.is_empty(), "`missing` does not resolve");

    let check = typer::type_check_recovering(&canonical.module, &interfaces);
    for name in ["f", "h", "chained", "accessed"] {
        assert!(
            matches!(
                check.solved.get(&Name::new(name)),
                Some(Solved::Typed { .. })
            ),
            "for {}, got {:?}",
            name,
            check.solved.get(&Name::new(name))
        );
    }
    let declarations: Vec<&str> = check
        .errors
        .iter()
        .map(|e| e.declaration.as_str())
        .collect();
    assert_eq!(declarations, vec!["g"], "got {:?}", check.errors);
    assert!(matches!(
        check.errors[0].kind,
        typer::ErrorKind::RecordTypeUnknown { .. }
    ));
}

// ── Record patterns (`LANG-84`) ───────────────────────────────────────────────

/// The first branch's pattern of the `case` a declaration of `arity` parameters has for
/// its body — which, for a parameter written as a pattern, is the match it became.
fn first_pattern(term: &TypedTerm, arity: usize) -> &zelkova_compiler::ir::TermPattern {
    match &body_of(term, arity).kind {
        TypedTermKind::Case { branches, .. } => &branches[0].0,
        other => panic!("expected a match, got {:?}", other),
    }
}

/// The entries of a record pattern, each label beside the type its field was solved to.
fn entry_types(pattern: &zelkova_compiler::ir::TermPattern) -> Vec<(String, String)> {
    match &pattern.kind {
        zelkova_compiler::ir::TermPatternKind::Record { fields } => fields
            .iter()
            .map(|field| {
                (
                    field.label.as_str().to_string(),
                    format!("{}", field.value.tpe),
                )
            })
            .collect(),
        other => panic!("expected a record pattern, got {:?}", other),
    }
}

/// A parameter annotated with a record type and written `{ name }` binds `name` at the
/// field's type, and the declaration's type is the annotation's. `name`'s type is also
/// the body's, which the annotation fixes, so `ageless` binds `age` too, whose type
/// nothing but its field gives.
///
/// Mutation-checked by having `FieldConstraint::read` answer, for a decided entry, an
/// equation between the entry's type and itself, so that the field's type is never
/// unified with it: `age`'s type is then an unsolved `t…`, and the last assertion goes
/// red.
#[test]
fn a_record_pattern_parameter_binds_its_field_at_the_fields_type() {
    let named = solved(indoc::indoc! {r#"
        module Test exposing ()

        nameOf : { name : Char } -> Char
        nameOf { name } =
          name
    "#});

    let name_of = typed_declaration(&named, "nameOf");
    assert_eq!(format!("{}", name_of.tpe), "{ name : Char } -> Char");
    assert_eq!(
        entry_types(first_pattern(name_of, 1)),
        vec![("name".to_string(), "Char".to_string())]
    );
    match &body_of(name_of, 1).kind {
        TypedTermKind::Case { branches, .. } => {
            assert_eq!(format!("{}", branches[0].1.tpe), "Char")
        }
        other => panic!("expected a match, got {:?}", other),
    }

    let ageless = solved(indoc::indoc! {r#"
        module Test exposing ()

        ageless : { name : Char, age : Int } -> Char
        ageless { name, age } =
          name
    "#});
    assert_eq!(
        entry_types(first_pattern(typed_declaration(&ageless, "ageless"), 1)),
        vec![
            ("name".to_string(), "Char".to_string()),
            ("age".to_string(), "Int".to_string())
        ]
    );
}

/// A record pattern names a subset of a record's fields: two of three check, each bound
/// at its own field's type, and the third is neither matched nor bound.
///
/// Mutation-checked by having `constraint::pattern_constraints` give a record pattern the
/// own equation a tuple has — the record type of its entries' types, held to `against` —
/// on top of its field constraints: `{ x : Int, y : Char }` then fails to unify with the
/// annotation's three fields, and `solved` panics.
#[test]
fn a_record_pattern_names_a_subset_of_the_fields() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        pair : { x : Int, y : Char, z : Bool } -> (Int, Char)
        pair { x, y } =
          (x, y)
    "#});

    let pair = typed_declaration(&solved, "pair");
    assert_eq!(
        format!("{}", pair.tpe),
        "{ x : Int, y : Char, z : Bool } -> ( Int, Char )"
    );
    assert_eq!(
        entry_types(first_pattern(pair, 1)),
        vec![
            ("x".to_string(), "Int".to_string()),
            ("y".to_string(), "Char".to_string())
        ]
    );
}

/// A record pattern naming a label the matched record type lacks is an error under that
/// label, with a secondary label under the annotation the record type came from.
///
/// Mutation-checked by giving the record pattern's `FieldConstraint` `label_span:
/// pattern.span` (the whole pattern) in `constraint::pattern_constraints`: the range
/// assertions go red. And by having `FieldConstraint::read` skip the label lookup,
/// answering a field of a record type with the equation between the entry's type and
/// itself whether or not the label is there: `absent` checks and `one_type_error` panics.
#[test]
fn a_record_pattern_naming_an_absent_label_fails_under_it() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        absent : { x : Int, y : Int } -> Int
        absent { x, wide } =
          x
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingField {
            record,
            label,
            form,
            ..
        } => {
            assert_eq!(format!("{}", record), "{ x : Int, y : Int }");
            assert_eq!(label.as_str(), "wide");
            assert_eq!(*form, typer::RecordUse::Pattern);
        }
        other => panic!("expected a missing field, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "the record type `{ x : Int, y : Int }` has no field `wide`"
    );
    assert_eq!(primary_range(&error), range_of(source, "wide"));
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_of(source, "wide"),
            range_of(source, "absent : { x : Int, y : Int } -> Int"),
        ]
    );
    assert!(
        error.notes().contains(
            &"a record pattern names some of the fields of the record it matches, and each label it names must be one of them"
                .to_string()
        ),
        "got {:?}",
        error.notes()
    );
}

/// When two entries of a record pattern both name an absent label, the one written first
/// is reported, even when it is nested in an earlier entry: in `{ a = { b }, d }` that is
/// `b`, as in the tuple `({ b }, { d })`. The field constraints are collected pre-order,
/// each entry just before the entries nested in it, and the first failed read is the
/// error.
///
/// Mutation-checked by moving the recursion in `constraint::pattern_constraints`'
/// `Record` arm back after the loop that pushes the entries, so that `d` is collected
/// before `b`: the error is then `d`'s, and the label assertion goes red.
#[test]
fn a_record_pattern_reports_the_absent_label_written_first_at_any_depth() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : { a : { x : Int }, c : Int } -> Int
        f { a = { b }, d } =
          1
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingField { record, label, .. } => {
            assert_eq!(label.as_str(), "b");
            assert_eq!(format!("{}", record), "{ x : Int }");
        }
        other => panic!("expected a missing field, got {:?}", other),
    }
    assert_eq!(primary_range(&error), range_within(source, "{ b }", "b"));
}

/// `{ centre = { x, y } }` against a record holding a record binds `x` and `y` at the
/// inner fields' types: the inner pattern's record type is the outer entry's field type,
/// read in turn. `x` is also the body, so `y` is the one only its field types.
///
/// Mutation-checked by having `constraint::pattern_constraints` not recurse into a
/// record pattern's entries (no sub-patterns for the `Record` arm): the inner `{ x, y }`
/// is then never read, `y` is an unsolved `t…`, and the assertion on the inner entries
/// goes red.
#[test]
fn a_record_pattern_in_a_field_binds_at_the_inner_fields_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        centreX : { centre : { x : Char, y : Int }, radius : Int } -> Char
        centreX { centre = { x, y } } =
          x
    "#});

    let centre_x = typed_declaration(&solved, "centreX");
    let pattern = first_pattern(centre_x, 1);
    assert_eq!(
        entry_types(pattern),
        vec![("centre".to_string(), "{ x : Char, y : Int }".to_string())]
    );
    let zelkova_compiler::ir::TermPatternKind::Record { fields } = &pattern.kind else {
        panic!("expected a record pattern, got {:?}", pattern);
    };
    assert_eq!(
        entry_types(&fields[0].value.pattern),
        vec![
            ("x".to_string(), "Char".to_string()),
            ("y".to_string(), "Int".to_string())
        ]
    );
}

/// A record pattern inside a constructor pattern takes its record type from the
/// constructor's argument, at a branch head and in a parameter alike, and a label that
/// argument's record type lacks is an error.
///
/// Mutation-checked by having `translate_pattern` give each constructor argument a fresh
/// type variable instead of the constructor's declared parameter type: the record
/// pattern's type is then unknown, both declarations are `RecordTypeUnknown`, and
/// `solved` panics.
#[test]
fn a_record_pattern_in_a_constructor_takes_the_arguments_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        type Reading
          = Reading { taken : Char, depth : Int }
          | Missing

        taken : Reading -> Char
        taken r =
          case r of
            Reading { taken } ->
              taken

            Missing ->
              'c'

        depth : Reading -> Int
        depth (Reading { depth }) =
          depth
    "#});

    let taken = typed_declaration(&solved, "taken");
    assert_eq!(format!("{}", taken.tpe), "Reading -> Char");
    let zelkova_compiler::ir::TermPatternKind::Constructor { args, .. } =
        &first_pattern(taken, 1).kind
    else {
        panic!("expected a constructor pattern");
    };
    assert_eq!(format!("{}", args[0].tpe), "{ depth : Int, taken : Char }");
    assert_eq!(
        entry_types(&args[0].pattern),
        vec![("taken".to_string(), "Char".to_string())]
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "depth").tpe),
        "Reading -> Int"
    );

    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Reading
          = Reading { taken : Char }

        other : Reading -> Char
        other (Reading { expected }) =
          expected
    "#};
    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::MissingField { record, label, .. } if format!("{}", record) == "{ taken : Char }" && label.as_str() == "expected"),
        "got {:?}",
        error.kind
    );
    assert_eq!(
        primary_range(&error),
        range_within(source, "{ expected }", "expected")
    );
}

/// `{ taken = Celsius, expected = e }` checks, `e` bound at the field's type, and a
/// constructor of the wrong type in a field is an error under that constructor — the
/// entry's own pattern — explained by the annotation the record type came from.
///
/// Mutation-checked by giving the record pattern's `FieldConstraint` `field_span:
/// pattern.span` (the whole pattern) in `constraint::pattern_constraints`: the range
/// assertion goes red.
#[test]
fn a_constructor_in_a_field_is_checked_against_the_fields_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        type Celsius
          = Celsius

        describe : { taken : Celsius, expected : Celsius } -> Celsius
        describe reading =
          case reading of
            { taken = Celsius, expected = e } ->
              e
    "#});
    let describe = typed_declaration(&solved, "describe");
    assert_eq!(
        format!("{}", describe.tpe),
        "{ expected : Celsius, taken : Celsius } -> Celsius"
    );
    assert_eq!(
        entry_types(first_pattern(describe, 1)),
        vec![
            ("taken".to_string(), "Celsius".to_string()),
            ("expected".to_string(), "Celsius".to_string())
        ]
    );

    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Celsius
          = Celsius

        type Kelvin
          = Kelvin

        describe : { taken : Celsius, expected : Celsius } -> Celsius
        describe reading =
          case reading of
            { taken = Kelvin, expected = e } ->
              e
    "#};
    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Celsius");
            assert_eq!(format!("{}", right), "Kelvin");
            assert_eq!(origin.reason, typer::Reason::RecordPatternEntry);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "taken = Kelvin", "Kelvin"),
            range_of(
                source,
                "describe : { taken : Celsius, expected : Celsius } -> Celsius"
            ),
        ]
    );
}

/// An unannotated `nameOf { name } = name` is an error with the caret on the whole
/// pattern, saying an annotation would supply the record type — the pattern does not
/// decide it — and the same declaration annotated checks.
///
/// Mutation-checked by letting a record pattern's field constraint solve its record type:
/// in `FieldConstraint::read`, a record type still a variable answered, for
/// `RecordUse::Pattern`, with the equation between it and `{ label : field }`. `nameOf`
/// then checks as the one-field record its pattern names, and `one_type_error` panics.
#[test]
fn a_record_pattern_does_not_decide_its_record_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        nameOf { name } =
          name
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(
            &error.kind,
            typer::ErrorKind::RecordTypeUnknown {
                label,
                form: typer::RecordUse::Pattern,
                supplier: typer::Supplier::Annotation,
                ..
            } if label.as_str() == "name"
        ),
        "got {:?}",
        error.kind
    );
    assert_eq!(
        error.message(),
        "cannot type this record pattern: nothing in this declaration says which record type it matches"
    );
    assert_eq!(primary_range(&error), range_of(source, "{ name }"));
    assert!(
        error
            .notes()
            .contains(&"a type annotation on `nameOf` would supply it".to_string()),
        "got {:?}",
        error.notes()
    );

    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        nameOf : { name : Char } -> Char
        nameOf { name } =
          name
    "#});
    assert_eq!(
        format!("{}", typed_declaration(&solved, "nameOf").tpe),
        "{ name : Char } -> Char"
    );
}

/// A record pattern is checked wherever a pattern is written: at a `case` branch head
/// whose scrutinee is a tuple element, and as an element of a parameter's tuple pattern.
///
/// Mutation-checked by translating a record pattern as `TermPatternKind::Anything` in
/// `translate_pattern`: neither tuple pattern then holds a record pattern, and the search
/// for one panics.
#[test]
fn a_record_pattern_nests_in_a_tuple_and_heads_a_branch() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        swap : ({ x : Char }, Int) -> Char
        swap ({ x }, _) =
          x

        branch : (Int, { x : Char }) -> Char
        branch pair =
          case pair of
            (_, { x }) ->
              x
    "#});

    for name in ["swap", "branch"] {
        let term = typed_declaration(&solved, name);
        let zelkova_compiler::ir::TermPatternKind::Tuple { elements } =
            &first_pattern(term, 1).kind
        else {
            panic!("expected a tuple pattern in `{}`", name);
        };
        let record = elements
            .iter()
            .find(|element| {
                matches!(
                    element.pattern.kind,
                    zelkova_compiler::ir::TermPatternKind::Record { .. }
                )
            })
            .unwrap_or_else(|| panic!("expected a record pattern in `{}`", name));
        assert_eq!(format!("{}", record.tpe), "{ x : Char }");
        assert_eq!(
            entry_types(&record.pattern),
            vec![("x".to_string(), "Char".to_string())]
        );
    }
}

/// A record pattern matched against a type that is not a record is an error under the
/// label of its first entry, with a secondary label under the annotation the type came
/// from.
///
/// Mutation-checked by having `FieldConstraint::read` answer `Ok(None)` for a type of any
/// other form: the entry then waits forever, is reported as `RecordTypeUnknown`, and the
/// variant assertion goes red.
#[test]
fn a_record_pattern_against_a_type_that_is_not_a_record_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Int -> Int
        f { x } =
          x
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::NotARecord { tpe, form: typer::RecordUse::Pattern, .. } if format!("{}", tpe) == "Int"),
        "got {:?}",
        error.kind
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "{ x }", "x"),
            range_of(source, "f : Int -> Int"),
        ]
    );
    assert_eq!(
        error.labels()[0].message,
        "`x` is matched against a type that is not a record"
    );
}

/// What supplies a record pattern's type may be written after it: the record the
/// branch's body builds decides the scrutinee's type, and the pattern is read once the
/// whole declaration is solved.
///
/// Mutation-checked by reading the field constraints in `infer_annotated` against the
/// substitution of the annotation alone, before the body's equations are solved: the
/// pattern's record type is then still a variable, and `read` is rejected.
#[test]
fn a_record_written_after_a_record_pattern_supplies_its_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        first : a -> b -> a
        first x y =
          x

        same : a -> a -> a
        same x y =
          x

        read r =
          case r of
            { a } ->
              first a (same r { a = 'c', b = 1 })
    "#});

    assert_eq!(
        format!("{}", typed_declaration(&solved, "read").tpe),
        "{ a : Char, b : Int } -> Char"
    );
}

/// A field read off a name a record pattern bound reads the type the pattern's entry was
/// solved to: the entry is read first, then the access whose record type it decided.
///
/// Mutation-checked by having `unifier::read_fields` drop the equation a decided field
/// constraint becomes instead of solving it, so that `centre` is never bound at its
/// field's type: `centre.x` then waits forever, and `solved` panics on its
/// `RecordTypeUnknown`.
#[test]
fn a_field_of_a_name_a_record_pattern_binds_is_read_in_turn() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        centreX : { centre : { x : Char } } -> Char
        centreX { centre } =
          centre.x
    "#});

    let centre_x = typed_declaration(&solved, "centreX");
    assert_eq!(
        format!("{}", centre_x.tpe),
        "{ centre : { x : Char } } -> Char"
    );
    assert_eq!(
        entry_types(first_pattern(centre_x, 1)),
        vec![("centre".to_string(), "{ x : Char }".to_string())]
    );
}

/// A record pattern whose record type a name that did not resolve would have supplied
/// raises no type error of its own: written as the argument of a constructor that did
/// not resolve (`f`), or matched against an unresolved value (`g`). The unresolved
/// name's own error is the one reported ([`DEC-23` decisions 3 and
/// 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)). One nothing the name could be would supply is
/// still reported beside it (`h`).
///
/// Mutation-checked by having `constraint::pattern_constraints` leave a hole pattern's
/// argument types out of `Constraints::holes`: `f` is then `RecordTypeUnknown`, and the
/// declarations assertion goes red.
#[test]
fn a_record_pattern_an_unresolved_name_explains_is_not_reported_again() {
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_recovering_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            f : Int -> Int
            f (Missing { x }) =
              x

            g : Int
            g =
              case missing of
                { x } ->
                  x

            h n =
              case n of
                ((Missing _), { y }) ->
                  y
        "#},
        &interfaces,
    );
    assert!(
        !canonical.errors.is_empty(),
        "`Missing` and `missing` do not resolve"
    );

    let check = typer::type_check_recovering(&canonical.module, &interfaces);
    for name in ["f", "g"] {
        assert!(
            matches!(
                check.solved.get(&Name::new(name)),
                Some(Solved::Typed { .. })
            ),
            "for {}, got {:?}",
            name,
            check.solved.get(&Name::new(name))
        );
    }
    let declarations: Vec<&str> = check
        .errors
        .iter()
        .map(|e| e.declaration.as_str())
        .collect();
    assert_eq!(declarations, vec!["h"], "got {:?}", check.errors);
    assert!(matches!(
        check.errors[0].kind,
        typer::ErrorKind::RecordTypeUnknown {
            form: typer::RecordUse::Pattern,
            ..
        }
    ));
}

/// A body using a name a record pattern binds at another type than its field's is
/// reported at the body, as a tuple pattern's is: the annotation has given the record
/// type by the time the pattern is reached, so the entry is read there and the name is
/// bound at the field's type before the body is solved. The caret is under the use, and
/// the annotation is the secondary label.
///
/// Mutation-checked by giving `FieldConstraint::read_at` of a record pattern's entry
/// `None` in `constraint::pattern_constraints`, which defers every entry to the late read:
/// the reason assertion goes red, `RecordPatternBinding` at the pattern's name.
#[test]
fn a_body_using_a_bound_field_at_another_type_is_reported_at_the_body() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        nameOf : { name : Char, age : Int } -> Int
        nameOf { name } =
          name
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Char");
            assert_eq!(format!("{}", right), "Int");
            assert_eq!(origin.reason, typer::Reason::DeclarationBody);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "=\n  name", "name"),
            range_of(source, "nameOf : { name : Char, age : Int } -> Int"),
        ]
    );
    assert_eq!(
        error.notes(),
        vec![
            "in the declaration of `nameOf`".to_string(),
            "a declaration's body must have the type its annotation declares".to_string(),
        ]
    );
}

/// An entry whose pattern binds a name without being one, `Box x`, is read once its own
/// pattern has been held to the entry's type, and before the body: `x` is bound at the
/// field's `Char`, and the body returning it as an `Int` is the body's error.
///
/// Mutation-checked as the test above is: with every entry read late, the reason is
/// `RecordPatternEntryWithBindings` at `Box x`.
#[test]
fn an_entry_binding_a_name_inside_another_pattern_is_blamed_on_the_body() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Box a
          = Box a

        unbox : { content : Box Char } -> Int
        unbox { content = Box x } =
          x
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Char");
            assert_eq!(format!("{}", right), "Int");
            assert_eq!(origin.reason, typer::Reason::DeclarationBody);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(primary_range(&error), range_within(source, "=\n  x", "x"));
    assert_eq!(
        error.notes(),
        vec![
            "in the declaration of `unbox`".to_string(),
            "a declaration's body must have the type its annotation declares".to_string(),
        ]
    );
}

/// A name bound by an entry of a record pattern nested in another's has the field's type
/// as well: `{ centre = { x } }` reads `centre`, which gives the inner pattern its record
/// type, and then `x`, before the body is solved.
///
/// Mutation-checked by reading every entry one place later, `Some(start + 1)` in
/// `constraint::pattern_constraints`: the body's equation is solved first and the reason
/// assertion goes red.
#[test]
fn a_name_bound_in_a_nested_record_pattern_is_blamed_on_the_body() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        centreX : { centre : { x : Char } } -> Int
        centreX { centre = { x } } =
          x
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed { origin, .. } => {
            assert_eq!(origin.reason, typer::Reason::DeclarationBody);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(primary_range(&error), range_within(source, "=\n  x", "x"));
}

/// A declaration with an absent label in its record pattern and a body of the wrong type
/// reports the label: the entry is read at its place, before the body's equations are
/// solved, so its `MissingField` comes first. Before entries were read at their place the
/// body's literal was the error. A tuple pattern of the wrong shape, whose equation also
/// comes before the body's, has always been reported first.
///
/// Mutation-checked by giving `FieldConstraint::read_at` of a record pattern's entry
/// `None` in `constraint::pattern_constraints`: the error is then the literal's
/// `UnificationFailed`, and the variant assertion goes red.
#[test]
fn an_absent_label_is_reported_before_a_body_of_the_wrong_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : { name : Char } -> Int
        f { nam } =
          'a'
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingField { label, form, .. } => {
            assert_eq!(label.as_str(), "nam");
            assert_eq!(*form, typer::RecordUse::Pattern);
        }
        other => panic!("expected a missing field, got {:?}", other),
    }
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "{ nam }", "nam"),
            range_of(source, "f : { name : Char } -> Int"),
        ]
    );
}

/// The same for a record pattern against a type that is not a record: `NotARecord` under
/// the entry, and not the body's literal.
///
/// Mutation-checked as the test above is: with `read_at` `None` the error is the
/// literal's `UnificationFailed`.
#[test]
fn a_pattern_against_a_non_record_is_reported_before_a_body_of_the_wrong_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Int -> Int
        f { x } =
          'a'
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::NotARecord { tpe, form: typer::RecordUse::Pattern, .. } if format!("{}", tpe) == "Int"),
        "got {:?}",
        error.kind
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "{ x }", "x"),
            range_of(source, "f : Int -> Int"),
        ]
    );
}

/// A record pattern in the head of a declaration of several clauses is read at its place
/// when the annotation says which record type it matches, as the one-clause form's is, so
/// the body's use of `a` at another type is blamed on the body.
///
/// Mutation-checked by giving a record pattern's entry a `read_at` of `None` in
/// `constraint::pattern_constraints`: the reason is then `RecordPatternBinding`.
#[test]
fn a_record_pattern_in_a_multi_clause_head_is_read_at_its_place() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : { a : Char } -> Int -> Int
        f { a } 0 =
          0
        f { a } n =
          a
    "#};

    let error = one_clause_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed { origin, .. } => {
            assert_eq!(origin.reason, typer::Reason::ClauseBody);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "=\n  a", "a"),
            range_of(source, "f : { a : Char } -> Int -> Int"),
        ]
    );
}

/// An entry is read at its place only when its record type is known there. The scrutinee
/// of this `case` is the result of an application, whose equation comes after the
/// branches', so the record type is a variable at the entry's place and the entry waits
/// for the late read: the body is solved first and the mismatch is reported at the entry,
/// with the note that a use is what failed, as it always was.
///
/// Mutation-checked by having `unifier::unify_reading` answer a record type still a
/// variable at the entry's place with `RecordTypeUnknown`: this test goes red with it. By
/// giving the record pattern's `FieldConstraint` `field_span: pattern.span`: the primary
/// range goes red. By having `entry_reason` in `constraint.rs` answer
/// `Reason::RecordPatternEntry` for a `Bind`: the reason assertion goes red. And by
/// deleting `Reason::RecordPatternBinding`'s arm of `Reason::note`: the notes assertion
/// goes red.
#[test]
fn an_entry_whose_record_type_is_not_known_yet_is_read_late() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        same : a -> a
        same value =
          value

        nameOf : { name : Char, age : Int } -> Int
        nameOf person =
          case same person of
            { name } ->
              name
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Char");
            assert_eq!(format!("{}", right), "Int");
            assert_eq!(origin.reason, typer::Reason::RecordPatternBinding);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(
        primary_range(&error),
        range_within(source, "{ name }", "name")
    );
    assert_eq!(
        error.notes(),
        vec![
            "in the declaration of `nameOf`".to_string(),
            "a name a record pattern binds has the type of the field it names, and the body uses this one at another type"
                .to_string(),
        ]
    );
}

/// The same for an entry that binds a name inside another pattern: read late, it is
/// blamed on the entry's pattern, and the note names both causes.
///
/// Mutation-checked by having `entry_reason` in `constraint.rs` answer
/// `Reason::RecordPatternEntry` for every entry that is not a `Bind`: the reason assertion
/// goes red. And by deleting `Reason::RecordPatternEntryWithBindings`' arm of
/// `Reason::note`: the notes assertion goes red.
#[test]
fn a_late_entry_binding_a_name_inside_another_pattern_names_both_causes() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Box a
          = Box a

        same : a -> a
        same value =
          value

        unbox : { content : Box Char } -> Int
        unbox boxed =
          case same boxed of
            { content = Box x } ->
              x
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::UnificationFailed {
            left,
            right,
            origin,
        } => {
            assert_eq!(format!("{}", left), "Char");
            assert_eq!(format!("{}", right), "Int");
            assert_eq!(origin.reason, typer::Reason::RecordPatternEntryWithBindings);
        }
        other => panic!("expected a unification failure, got {:?}", other),
    }
    assert_eq!(primary_range(&error), range_of(source, "Box x"));
    assert_eq!(
        error.notes(),
        vec![
            "in the declaration of `unbox`".to_string(),
            "either this entry does not match the type of the field it names, or the body uses a name it binds at another type than that field gives the name"
                .to_string(),
        ]
    );
}

// ── A literal's type is its spelling ──────────────────────────────────────────

/// A literal written without a point is an `Int`, and one written with a point is a
/// `Float`; nothing else decides either.
///
/// Mutation-checked twice: deleting the integer-literal arm's equation in
/// `constraint::walk` leaves `x` an inference variable, and giving it `Float` makes `x`
/// a `Float`; each turns the first assertion red.
#[test]
fn a_literal_is_typed_by_its_spelling() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()
        x = 1
        y = 1.5
    "#});

    assert_eq!(format!("{}", typed_declaration(&solved, "x").tpe), "Int");
    assert_eq!(format!("{}", typed_declaration(&solved, "y").tpe), "Float");
}

/// An integer literal is not a `Float`: a declaration annotated `Float` with a body of
/// `1` is a type error, and `1.0` is what it means.
///
/// Mutation-checked by giving the integer-literal arm of `constraint::walk` `Float`
/// in place of `Int`, which an annotation of `Float` then accepts: the first assertion
/// goes red.
#[test]
fn an_integer_literal_is_not_a_float() {
    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing (..)
        x : Float
        x = 1
    "#});
    assert_eq!(error.message(), "cannot match `Float` with `Int`");

    assert!(
        run(indoc::indoc! {r#"
        module Test exposing (..)
        x : Float
        x = 1.0
    "#})
        .is_ok()
    );
}

/// The error for an integer literal at the wrong type names `Int`, a spelling no
/// annotation can read as a type variable.
///
/// Mutation-checked by deleting the integer-literal arm's equation: nothing then
/// constrains the literal, the declaration checks, and `one_type_error` goes red.
#[test]
fn a_literal_mismatch_names_no_type_variable() {
    let message = one_type_error(indoc::indoc! {r#"
        module Test exposing (..)
        x : Char
        x = 1
    "#})
    .message();

    assert_eq!(message, "cannot match `Char` with `Int`");
}

// ── Class obligations ─────────────────────────────────────────────────────────
//
// A use of a name whose type has a context asks an instance of each of the context's
// classes at the type the use gave it, and the answer is read once the declaration's
// equations are solved (`typer::classes`). Each source below declares the classes and
// instances it needs, because nothing in `std/core` does yet.

/// `Eq`, a union to use it at, and a second union with no instance, which every source
/// below that wants them starts from. It exposes nothing, so a declaration appended to it
/// may go without an annotation.
const EQ: &str = indoc::indoc! {r#"
    module Test exposing ()

    type Colour
      = Red
      | Blue

    type Plain
      = Plain

    type Box a
      = Box a

    class Eq a where
      eq : a -> a -> Bool

    instance Eq Colour where
      eq a b =
        True

    instance Eq a => Eq (Box a) where
      eq (Box left) (Box right) =
        eq left right

    instance Eq Int where
      eq a b =
        True
"#};

/// `EQ`, followed by `declarations`.
fn with_eq(declarations: &str) -> String {
    format!("{}\n{}", EQ, declarations)
}

/// The class and the type a [`typer::ErrorKind::NoInstance`] names, written the way the
/// message does, or a panic for any other kind.
fn no_instance_of(error: &typer::Error) -> (String, String) {
    match &error.kind {
        typer::ErrorKind::NoInstance { class, tpe, .. } => {
            (class.unqualified_name().to_string(), format!("{}", tpe))
        }
        other => panic!("expected `NoInstance`, got {:?}", other),
    }
}

/// The variable and the type a [`typer::ErrorKind::RigidVariable`] names, written the way the
/// message does, or a panic for any other kind.
fn rigid_variable_of(error: &typer::Error) -> (String, String) {
    match &error.kind {
        typer::ErrorKind::RigidVariable { variable, tpe, .. } => {
            (variable.clone(), format!("{}", tpe))
        }
        other => panic!("expected `RigidVariable`, got {:?}", other),
    }
}

/// A use whose obligation an instance discharges checks, and so does a use through an
/// instance with a context when the context's own obligation is discharged in turn.
///
/// Mutation-checked by making the instance lookup in `entail` find nothing: every use is
/// then a `NoInstance` and `run(..).is_ok()` goes red.
#[test]
fn a_use_an_instance_discharges_checks() {
    let source = with_eq(indoc::indoc! {r#"
        same : Colour -> Colour -> Bool
        same x y =
          eq x y

        boxed : Bool
        boxed =
          eq (Box Red) (Box Blue)

        nested : Bool
        nested =
          eq (Box (Box 1)) (Box (Box 2))
    "#});

    assert!(
        run(&source).is_ok(),
        "every use is at a type with an instance"
    );
}

/// An instance's context is asked of the type's arguments: `Eq (Box Plain)` needs `Eq
/// Plain`, which has no instance, and the error names the inner class and type, with the
/// caret under the use.
///
/// Mutation-checked by skipping the context loop in `entail`: the use is then answered by
/// `Eq (Box a)` alone, the module checks and `one_type_error` goes red.
#[test]
fn an_instance_context_is_asked_of_the_arguments() {
    let source = with_eq(indoc::indoc! {r#"
        boxed : Bool
        boxed =
          eq (Box Plain) (Box Plain)
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Plain".to_string())
    );
    assert_eq!(error.message(), "there is no instance of `Eq` for `Plain`");

    // What asked for it is named: the use needed `Eq (Box Plain)`.
    let typer::ErrorKind::NoInstance { needed_by, .. } = &error.kind else {
        panic!("expected `NoInstance`");
    };
    let needed_by = needed_by
        .as_ref()
        .expect("it was asked through an instance");
    assert_eq!(format!("{}", needed_by.tpe), "Box Plain");

    let at = range_within(&source, "eq (Box Plain) (Box Plain)", "eq");
    assert_eq!(ranges(&error.labels()), vec![at]);
}

/// A use at a type with no instance is an error naming the class and the type, with the
/// caret under the use and not under the declaration.
///
/// Mutation-checked by having `entail` answer `Ok(())` where the lookup finds no instance:
/// the declaration checks and `one_type_error` goes red.
#[test]
fn a_use_at_a_type_with_no_instance_is_an_error_at_the_use() {
    let source = with_eq(indoc::indoc! {r#"
        same : Plain -> Plain -> Bool
        same x y =
          eq x y
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Plain".to_string())
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq x y", "eq")],
        "the caret is under the use, not across the declaration"
    );
}

/// A use at a function type is the same error: no instance can be declared for one.
///
/// Mutation-checked by having the `Type::Fun` arm of `entail` answer `Ok(())`: the
/// declaration checks and `one_type_error` goes red.
#[test]
fn a_use_at_a_function_type_has_no_instance() {
    let source = with_eq(indoc::indoc! {r#"
        flip : Colour -> Colour
        flip c =
          c

        funs : Bool
        funs =
          eq flip flip
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Colour -> Colour".to_string())
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("a function type has no instances")),
        "got {:?}",
        error.notes()
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq flip flip", "eq")]
    );
}

/// A constrained declaration's body may use a member of its context's class, and a member
/// of that class's superclass, transitively.
///
/// Mutation-checked twice: with `provide` not following `superclasses`, the second and
/// third declarations fail with `MissingConstraint`; with it following one level only, the
/// third does.
#[test]
fn a_context_provides_its_class_and_every_superclass() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

        class Comparable a => Ordered a where
          gt : a -> a -> Bool

        own : Eq a => a -> a -> Bool
        own x y =
          eq x y

        superclass : Comparable a => a -> a -> Bool
        superclass x y =
          eq x y

        grandparent : Ordered a => a -> a -> Bool
        grandparent x y =
          eq x y
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A class the context does not provide is the missing-constraint error, naming the
/// constraint to add, with the caret under the use.
///
/// Mutation-checked by making `entail` treat any given of a *different* class as
/// providing the obligation: the declaration checks and `one_type_error` goes red.
#[test]
fn a_class_the_context_does_not_provide_is_a_missing_constraint() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

        notProvided : Eq a => a -> a -> Bool
        notProvided x y =
          lt x y
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class,
            variable,
            written,
            ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Comparable");
            assert_eq!(variable, "a");
            assert_eq!(*written, typer::Written::Annotation);
        }
        other => panic!("expected `MissingConstraint`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "`Comparable a` is required here, and the annotation does not provide it"
    );
    assert!(error.notes().contains(
        &"add `Comparable a` to the constraints of the annotation on `notProvided`".to_string()
    ));
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(source, "lt x y", "lt")]
    );
}

/// A given is on its own variable: `Eq a` does not provide `Eq b`, and the error names the
/// variable that is missing it.
///
/// Mutation-checked by having `entail` answer a variable of any given's class whatever the
/// variable: the declaration checks and `one_type_error` goes red.
#[test]
fn a_given_provides_its_own_variable_and_no_other() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        other : Eq a => a -> b -> Bool
        other x y =
          eq y y
    "#};

    let error = one_type_error(source);
    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class, variable, ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(variable, "b");
        }
        other => panic!("expected `MissingConstraint`, got {:?}", other),
    }
}

/// A declaration with no annotation whose body needs a class of an undetermined type is
/// the needs-annotation error, which says what the declaration has to state; one whose
/// body pins the type down checks.
///
/// Mutation-checked by making `discharge` answer `MissingConstraint` whether or not the
/// declaration is annotated: the first assertion goes red.
#[test]
fn an_unannotated_declaration_needing_a_class_needs_an_annotation() {
    let source = with_eq(indoc::indoc! {r#"
        same x y =
          eq x y
    "#});

    let error = one_type_error(&source);
    match &error.kind {
        typer::ErrorKind::ConstraintNeedsAnnotation { class, stated, .. } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(stated, "Eq a => a -> a -> Bool");
        }
        other => panic!("expected `ConstraintNeedsAnnotation`, got {:?}", other),
    }
    assert!(error.notes().contains(
        &"`same` is what the declaration has to state: `same : Eq a => a -> a -> Bool`".to_string()
    ));
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq x y", "eq")]
    );

    // The type is determined, and `Eq Int` is discharged where it stands.
    assert!(
        run(&with_eq(indoc::indoc! {r#"
        isZero n =
          eq n 0
    "#}))
        .is_ok()
    );
}

/// A declaration with no annotation states every constraint it needs, each once and over
/// the variables its type holds.
///
/// Mutation-checked by listing only the first residual: the `stated` text loses `Eq b`.
#[test]
fn what_an_unannotated_declaration_has_to_state_is_every_constraint() {
    let source = with_eq(indoc::indoc! {r#"
        both x y u v =
          (eq x y, eq u v)
    "#});

    match one_type_error(&source).kind {
        typer::ErrorKind::ConstraintNeedsAnnotation { stated, .. } => {
            assert_eq!(stated, "(Eq a, Eq b) => a -> a -> b -> b -> ( Bool, Bool )")
        }
        other => panic!("expected `ConstraintNeedsAnnotation`, got {:?}", other),
    }
}

/// A class needed at a type nothing determines — one that is not part of the
/// declaration's type, so that no annotation on it could name it — is the third error.
///
/// Mutation-checked by classifying a variable outside the declaration's type as
/// `MissingConstraint`: the kind assertion goes red.
#[test]
fn a_class_needed_at_a_type_nothing_determines_is_undetermined() {
    let source = with_eq(indoc::indoc! {r#"
        read : Int -> a
        read n =
          read n

        undetermined : Int -> Bool
        undetermined n =
          eq (read n) (read n)
    "#});

    let error = one_type_error(&source);
    match &error.kind {
        typer::ErrorKind::UndeterminedConstraint { class, .. } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq")
        }
        other => panic!("expected `UndeterminedConstraint`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "`Eq` is required of a type nothing in this declaration determines"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq (read n) (read n)", "eq")]
    );
}

/// When several obligations fail, the one whose use comes first is named, on every run.
///
/// Mutation-checked by discharging the obligations in reverse order, which names
/// `Comparable`.
#[test]
fn the_first_failing_obligation_in_order_is_the_one_reported() {
    let source = with_eq(indoc::indoc! {r#"
        class Comparable a where
          lt : a -> a -> Bool

        twice : ( Bool, Bool )
        twice =
          ( eq Plain Plain, lt Plain Plain )
    "#});

    for _ in 0..8 {
        let error = one_type_error(&source);
        assert_eq!(no_instance_of(&error).0, "Eq");
    }
}

/// An instance's binding is checked against the member's signature at the instance's
/// type: a binding of the wrong type is an error, blamed on the binding, with the head
/// line as the second label where an annotation would be.
///
/// Mutation-checked by skipping `InstanceCheck::binding` for every binding: the module
/// checks, and `type_errors` panics.
#[test]
fn an_instance_binding_of_the_wrong_type_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Colour
          = Red

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Colour where
          eq a b =
            1
    "#};

    let error = one_type_error(source);
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "got {:?}",
        error.kind
    );
    assert_eq!(error.message(), "cannot match `Bool` with `Int`");
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("in the binding of `eq` in the instance `Eq Colour`"))
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "eq a b =\n    1", "1"),
            range_of(source, "instance Eq Colour where"),
        ]
    );
}

/// An instance binding can use the instance's own context, as a function can use its
/// annotation's: `EQ`'s `Eq (Box a)` compares its contents through the `Eq a` it was given.
///
/// Mutation-checked by passing the instance's givens to its bindings as an empty list:
/// the `Box` instance of `EQ` then fails with `MissingConstraint` and `run(..).is_ok()`
/// goes red.
#[test]
fn an_instance_binding_is_given_the_instance_context() {
    assert!(run(&with_eq("")).is_ok(), "{:?}", run(&with_eq("")).err());
}

/// An instance of a class with a superclass needs the superclass's instance at the same
/// head, and for a type with parameters the superclass's context has to be provided:
/// `instance Comparable (Box a)` beside `instance Eq a => Eq (Box a)` is an error naming
/// `Eq a`, and it checks with `Eq a` in its own context.
///
/// Mutation-checked by discharging the superclass obligations with no givens: the second
/// source fails too.
#[test]
fn an_instance_has_to_provide_its_superclass_context() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

        instance Eq a => Eq (Box a) where
          eq (Box left) (Box right) =
            eq left right

    "#};

    let without = format!(
        "{}{}",
        declarations,
        indoc::indoc! {r#"
            instance Comparable (Box a) where
              lt (Box left) (Box right) =
                False
        "#}
    );
    let error = one_type_error(&without);
    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class,
            variable,
            written,
            ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(variable, "a");
            assert_eq!(*written, typer::Written::InstanceContext);
        }
        other => panic!("expected `MissingConstraint`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "`Eq a` is required here, and the instance's context does not provide it"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_of(&without, "instance Comparable (Box a) where")]
    );

    let with = format!(
        "{}{}",
        declarations,
        indoc::indoc! {r#"
            instance Eq a => Comparable (Box a) where
              lt (Box left) (Box right) =
                False
        "#}
    );
    assert!(run(&with).is_ok(), "{:?}", run(&with).err());
}

/// A derived instance is an instance that exists: a use at its type is answered by it,
/// whatever it derives.
///
/// Mutation-checked by leaving a `derived` instance out of `ClassTable::of`: the use then
/// has no instance and `run(..).is_ok()` goes red.
#[test]
fn a_derived_instance_is_an_instance_that_exists() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Colour
          = Red
          | Blue

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        instance Eq Colour where
          derived

        same : Bool
        same =
          eq Red Blue
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A derived instance's superclasses are held to the context it was inferred, as a written
/// instance's are. `Comparable (Box a)` beside `Eq a => Eq (Box a)` needs `Eq a`, which the
/// `Comparable a` its derivation infers provides; `Comparable (Phantom a)` holds no `a`, so it
/// infers nothing, and `Eq a => Eq (Phantom a)` is not provided: the error names `Eq a`.
///
/// Mutation-checked by discharging no superclass obligation in `InstanceCheck::of`: the
/// `Phantom` source checks and `one_type_error` panics; and by inferring no constraint for a
/// variable in `derivation::reduce`: `Comparable (Box a)` then infers none and the first
/// source is a `MissingConstraint`.
#[test]
fn a_derived_instance_is_held_to_its_superclass_context() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        type Box a
          = Box a

        type Phantom a
          = Phantom Int

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

          derived lt
            matched = False
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        instance Eq Int where
          eq a b =
            True

        instance Comparable Int where
          lt a b =
            True

        instance Eq a => Eq (Box a) where
          eq (Box left) (Box right) =
            eq left right

        instance Eq a => Eq (Phantom a) where
          eq a b =
            True

    "#};

    let boxed = format!(
        "{}instance Comparable (Box a) where\n  derived\n",
        declarations
    );
    assert!(run(&boxed).is_ok(), "{:?}", run(&boxed).err());

    let phantom = format!(
        "{}instance Comparable (Phantom a) where\n  derived\n",
        declarations
    );
    let error = one_type_error(&phantom);
    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class,
            variable,
            written,
            ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(variable, "a");
            assert_eq!(*written, typer::Written::InstanceContext);
        }
        other => panic!("expected MissingConstraint, got {:?}", other),
    }

    // The same instance written out is the same error, so the derived one is held to
    // nothing a written one is not.
    let written = format!(
        "{}instance Comparable (Phantom a) where\n  lt a b =\n    True\n",
        declarations
    );
    assert!(matches!(
        one_type_error(&written).kind,
        typer::ErrorKind::MissingConstraint { .. }
    ));
}

/// A context written on a derived instance is the one its superclasses are held to: the bare
/// `Comparable (Phantom a)` of the test above infers no context and is a `MissingConstraint`
/// for the `Eq a` its superclass instance needs, and `Eq a => Comparable (Phantom a)` with the
/// same `derived` is accepted.
///
/// Mutation-checked by returning the inferred context from `derive_all` whatever the candidate
/// writes: the written form infers nothing, and the `is_ok` assertion goes red with the same
/// `MissingConstraint` as the bare form.
#[test]
fn a_written_context_provides_a_derived_instances_superclass_context() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        type Phantom a
          = Phantom Int

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

          derived lt
            matched = False
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        instance Eq Int where
          eq a b =
            True

        instance Comparable Int where
          lt a b =
            True

        instance Eq a => Eq (Phantom a) where
          eq a b =
            True

    "#};

    let bare = format!(
        "{}instance Comparable (Phantom a) where\n  derived\n",
        declarations
    );
    assert!(matches!(
        one_type_error(&bare).kind,
        typer::ErrorKind::MissingConstraint { .. }
    ));

    let written = format!(
        "{}instance Eq a => Comparable (Phantom a) where\n  derived\n",
        declarations
    );
    assert!(run(&written).is_ok(), "{:?}", run(&written).err());
}

/// In an instance's binding, a constraint on a variable the member's signature binds is a
/// `MissingConstraint` written as `MemberSignature`, and the note does not tell the user to
/// put it in the instance's context: the head does not bind the variable, so canonicalization
/// would reject that. The head's own variable is still the instance's context to fix.
///
/// Mutation-checked by giving the solver no member variables: the constraint on `b` is then
/// written as `InstanceContext` and the `written` assertion goes red.
#[test]
fn a_constraint_on_a_member_signature_variable_cannot_be_added_to_the_instance() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        class Container a where
          has : a -> b -> b -> Bool

    "#};

    let source = format!(
        "{}{}",
        declarations,
        indoc::indoc! {r#"
            instance Container (Box a) where
              has c x y =
                eq x y
        "#}
    );
    let error = one_type_error(&source);
    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class,
            variable,
            written,
            ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(variable, "b");
            assert_eq!(*written, typer::Written::MemberSignature);
        }
        other => panic!("expected `MissingConstraint`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "`Eq b` is required here, and the member's signature does not provide it"
    );
    assert!(
        error
            .notes()
            .iter()
            .all(|note| !note.contains("to the context of the instance")),
        "{:?}",
        error.notes()
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("no context of the instance can constrain it"))
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq x y", "eq")]
    );

    // A variable of the head is the instance's context to fix, as before.
    let head = format!(
        "{}{}",
        declarations,
        indoc::indoc! {r#"
            instance Container (Box a) where
              has (Box inner) x y =
                eq inner inner
        "#}
    );
    let error = one_type_error(&head);
    assert!(
        matches!(
            error.kind,
            typer::ErrorKind::MissingConstraint {
                written: typer::Written::InstanceContext,
                ..
            }
        ),
        "{:?}",
        error.kind
    );
}

/// An instance's context is asked of the type's arguments in position: with `instance (Eq
/// a, Eq b) => Eq (Pair a b)`, a use at `Pair Colour Plain` fails on `Plain` and a use at
/// `Pair Plain Colour` on `Plain` too, each with the caret under the use and the use's own
/// obligation named. The same holds for a tuple head.
///
/// Mutation-checked by having the context loop in `entail` always take the first argument:
/// `Pair Colour Plain` and `( Colour, Plain )` are then answered by `Eq Colour` twice and
/// check, and `one_type_error` goes red. Taking the last one instead goes red on the other
/// order.
#[test]
fn an_instance_context_is_instantiated_at_each_argument_in_position() {
    // The head the instance is declared for, and a use at each order of the two arguments.
    let heads = [
        (
            "(Pair a b)",
            [
                "eq (Pair Red Plain) (Pair Red Plain)",
                "eq (Pair Plain Red) (Pair Plain Red)",
            ],
        ),
        (
            "( a, b )",
            [
                "eq ( Red, Plain ) ( Red, Plain )",
                "eq ( Plain, Red ) ( Plain, Red )",
            ],
        ),
    ];

    for (head, expressions) in heads {
        for expression in expressions {
            let source = with_eq(&format!(
                indoc::indoc! {r#"
                    type Pair a b
                      = Pair a b

                    instance (Eq a, Eq b) => Eq {} where
                      eq x y =
                        True

                    pair : Bool
                    pair =
                      {}
                "#},
                head, expression
            ));

            let error = one_type_error(&source);
            assert_eq!(
                no_instance_of(&error),
                ("Eq".to_string(), "Plain".to_string()),
                "{}",
                expression
            );
            let typer::ErrorKind::NoInstance { needed_by, .. } = &error.kind else {
                panic!("expected `NoInstance`");
            };
            assert!(needed_by.is_some(), "{}", expression);
            assert_eq!(
                ranges(&error.labels()),
                vec![range_within(&source, expression, "eq")],
                "{}",
                expression
            );
        }
    }
}

/// A variable met before a missing instance wins over it, and a missing instance met before
/// any variable wins over one after: the first failure in order is reported, but a
/// `MissingConstraint` is not given up for the `NoInstance` that follows it.
///
/// Mutation-checked by returning the missing instance's error at once whatever came before:
/// the first source is then `NoInstance` and the `MissingConstraint` match goes red.
#[test]
fn a_variable_met_before_a_missing_instance_is_reported_first() {
    let variable_first = with_eq(indoc::indoc! {r#"
        both : a -> ( Bool, Bool )
        both x =
          ( eq x x, eq Plain Plain )
    "#});
    let error = one_type_error(&variable_first);
    assert!(
        matches!(error.kind, typer::ErrorKind::MissingConstraint { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&variable_first, "eq x x", "eq")]
    );

    let instance_first = with_eq(indoc::indoc! {r#"
        both : a -> ( Bool, Bool )
        both x =
          ( eq Plain Plain, eq x x )
    "#});
    let error = one_type_error(&instance_first);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Plain".to_string())
    );
}

/// A class that says how it is derived, the unions `EQ` has and an `Eq Int`, which every source of
/// the record tests below starts from. The class carries the derivation a record is walked with,
/// and `Plain` has no instance.
const DERIVED_EQ: &str = indoc::indoc! {r#"
    module Test exposing ()

    type Plain
      = Plain

    type Box a
      = Box a

    class Eq a where
      eq : a -> a -> Bool

      derived eq
        matched = True
        differed _ _ = False
        combine x y =
          case x of
            True ->
              y

            False ->
              False

    instance Eq Int where
      eq a b =
        True

    instance Eq a => Eq (Box a) where
      derived
"#};

/// What a [`typer::ErrorKind::NoInstance`] found in a record names: the class, the type with no
/// instance, and the field the walk was at, with the type that field has.
fn no_instance_in_field(error: &typer::Error) -> (String, String, String, String) {
    match &error.kind {
        typer::ErrorKind::NoInstance {
            class,
            tpe,
            field: Some(field),
            ..
        } => (
            class.unqualified_name().to_string(),
            format!("{}", tpe),
            field.label.to_string(),
            format!("{}", field.tpe),
        ),
        other => panic!("expected `NoInstance` in a field, got {:?}", other),
    }
}

/// An obligation at a record is answered by the fields: `eq` at a record whose fields have
/// instances checks, one that is a record in a record included, and so does a constrained
/// function called at one.
///
/// Mutation-checked by making the `Type::Record` arm of `entail` return `NoRecordInstance` for
/// every record: `run(..).is_ok()` goes red. The tests after it are what pin that the fields are
/// read at all.
#[test]
fn an_obligation_at_a_record_is_answered_by_its_fields() {
    let source = format!(
        "{}\n{}",
        DERIVED_EQ,
        indoc::indoc! {r#"
        same : { x : Int, y : Box Int } -> { x : Int, y : Box Int } -> Bool
        same r s =
          eq r s

        nested : { inner : { x : Int } } -> { inner : { x : Int } } -> Bool
        nested r s =
          eq r s

        both : Eq a => a -> a -> Bool
        both x y =
          eq x y

        through : { x : Int } -> { x : Int } -> Bool
        through r s =
          both r s
    "#}
    );

    assert!(run(&source).is_ok(), "{:?}", run(&source).err());
}

/// A field whose type has no instance is the error, and it names the field's label and type.
///
/// Mutation-checked by dropping the `field` the recursive `entail` is handed in the `Type::Record`
/// arm (`None` for `Some(&of)`): the error is still a `NoInstance` and the destructuring panics.
#[test]
fn a_record_field_without_an_instance_is_named() {
    let source = format!(
        "{}\n{}",
        DERIVED_EQ,
        indoc::indoc! {r#"
        same : { count : Int, flag : Plain } -> { count : Int, flag : Plain } -> Bool
        same r s =
          eq r s
    "#}
    );

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_in_field(&error),
        (
            "Eq".to_string(),
            "Plain".to_string(),
            "flag".to_string(),
            "Plain".to_string()
        )
    );
    assert_eq!(
        error.message(),
        "the field `flag` has type `Plain`, which has no instance of `Eq`"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq r s", "eq")]
    );
}

/// A field of a function type is that error, and the note says no instance can fix it.
///
/// Mutation-checked by making the `Type::Fun` arm of `entail` accept: the declaration checks and
/// `one_type_error` goes red.
#[test]
fn a_function_typed_record_field_has_no_instance() {
    let source = format!(
        "{}\n{}",
        DERIVED_EQ,
        indoc::indoc! {r#"
        same : { run : Int -> Int } -> { run : Int -> Int } -> Bool
        same r s =
          eq r s
    "#}
    );

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_in_field(&error),
        (
            "Eq".to_string(),
            "Int -> Int".to_string(),
            "run".to_string(),
            "Int -> Int".to_string()
        )
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("a function type has no instances")),
        "{:?}",
        error.notes()
    );
}

/// What a field's instance asks in turn is the field's too: `Box Plain` asks `Eq Plain`, and the
/// error names the field and the type it has, beside the type with no instance.
///
/// Mutation-checked by passing `None` for `field` where the instance's own constraints are
/// asked in `entail`: the error then names no field and the destructuring panics.
#[test]
fn what_a_fields_instance_asks_is_blamed_on_the_field() {
    let source = format!(
        "{}\n{}",
        DERIVED_EQ,
        indoc::indoc! {r#"
        same : { held : Box Plain } -> { held : Box Plain } -> Bool
        same r s =
          eq r s
    "#}
    );

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_in_field(&error),
        (
            "Eq".to_string(),
            "Plain".to_string(),
            "held".to_string(),
            "Box Plain".to_string()
        )
    );
    assert_eq!(
        error.message(),
        "the field `held` has type `Box Plain`, and there is no instance of `Eq` for `Plain`"
    );
}

/// A record in a record is walked in turn, and the field that fails is the inner one.
///
/// Mutation-checked by walking only the outermost record's fields (accepting the obligation at a
/// field whose type is a record): the declaration checks and `one_type_error` goes red.
#[test]
fn a_record_in_a_record_names_the_inner_field() {
    let source = format!(
        "{}\n{}",
        DERIVED_EQ,
        indoc::indoc! {r#"
        same : { outer : { inner : Plain } } -> { outer : { inner : Plain } } -> Bool
        same r s =
          eq r s
    "#}
    );

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_in_field(&error),
        (
            "Eq".to_string(),
            "Plain".to_string(),
            "inner".to_string(),
            "Plain".to_string()
        )
    );
}

/// A class that carries no derivation has nothing to walk a record with, whatever the fields
/// are: the error names the class and the record.
///
/// Mutation-checked by treating every class as derivable in the `Type::Record` arm of `entail`:
/// `eq r s` checks and `one_type_error` goes red.
#[test]
fn a_class_with_no_derivation_has_no_instance_at_a_record() {
    let source = with_eq(indoc::indoc! {r#"
        same : { x : Int } -> { x : Int } -> Bool
        same r s =
          eq r s
    "#});

    let error = one_type_error(&source);
    match &error.kind {
        typer::ErrorKind::NoRecordInstance { class, record, .. } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(format!("{}", record), "{ x : Int }");
        }
        other => panic!("expected `NoRecordInstance`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "there is no instance of `Eq` for the record type `{ x : Int }`"
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "eq r s", "eq")]
    );
}

/// A class a module does not expose carries its derivation across the module boundary: an
/// exposed constrained function that names it is used at a record from another module, and
/// the record is walked.
///
/// Mutation-checked by not reading `imported_derivable` in `ClassTable::derivable`:
/// `Hid.h { a = 1 } { a = 1 }` is then a `NoRecordInstance` and the first assertion goes
/// red. A class with no derivation, also
/// unexposed, stays an error with the note that says so (second half).
#[test]
fn an_unexposed_class_with_a_derivation_discharges_a_record() {
    let hid = indoc::indoc! {r#"
        module Hid exposing (h)

        class Hidden a where
          hid : a -> a -> Bool

          derived hid
            matched = True
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        instance Hidden Int where
          hid a b = True

        h : Hidden a => a -> a -> Bool
        h x y =
          hid x y
    "#};

    let main = indoc::indoc! {r#"
        module Main exposing (..)

        import Hid

        int : Bool
        int =
          Hid.h 1 1

        record : Bool
        record =
          Hid.h { a = 1 } { a = 1 }
    "#};

    let declaring = check_package_module(&[hid, main], "Hid");
    assert!(declaring.is_ok(), "{:?}", declaring.err());
    let checked = check_package_module(&[hid, main], "Main");
    assert!(checked.is_ok(), "{:?}", checked.err());

    let bare = indoc::indoc! {r#"
        module Hid exposing (h)

        class Hidden a where
          hid : a -> a -> Bool

        instance Hidden Int where
          hid a b = True

        h : Hidden a => a -> a -> Bool
        h x y =
          hid x y
    "#};

    let errors = check_package_module(&[bare, main], "Main").expect_err("no derivation");
    match errors.as_slice() {
        [CompilationError::Type(type_errors, _)] => {
            let [error] = type_errors.as_slice() else {
                panic!("expected one type error, got {:?}", type_errors);
            };
            match &error.kind {
                typer::ErrorKind::NoRecordInstance { class, record, .. } => {
                    assert_eq!(class.unqualified_name().as_str(), "Hidden");
                    assert_eq!(format!("{}", record), "{ a : Int }");
                }
                other => panic!("expected `NoRecordInstance`, got {:?}", other),
            }
            assert_eq!(
                ranges(&error.labels()),
                vec![range_within(main, "Hid.h { a = 1 } { a = 1 }", "Hid.h")]
            );
        }
        other => panic!("expected one type error, got {:?}", other),
    }
}

/// A use through an operator whose `infix` declaration names a member raises the
/// obligation the member does, at the operator.
///
/// Mutation-checked by not registering a class's members in the environment: the operator
/// then names a value the typer does not know and the declaration is `UnboundName`, so
/// `one_type_error` panics.
#[test]
fn an_operator_naming_a_member_raises_its_obligation() {
    let source = with_eq(indoc::indoc! {r#"
        infix left 4 (==) = eq

        same : Plain -> Plain -> Bool
        same x y =
          x == y
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Plain".to_string())
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![range_within(&source, "x == y", "==")]
    );

    assert!(
        run(&with_eq(indoc::indoc! {r#"
        infix left 4 (==) = eq

        same : Colour -> Colour -> Bool
        same x y =
          x == y
    "#}))
        .is_ok()
    );
}

/// An annotation's variable is rigid, so a constrained one cannot be solved to a type to
/// make the body check: `min : Comparable a => a -> a -> a` whose body makes `a` an `Int` is
/// an error whether or not `Comparable Int` exists, because `Comparable a` is a promise
/// about every `a` and the body only works for one.
///
/// Mutation-checked by making `make_rigid` return its type unchanged in
/// `value_to_term_and_annotation`: the declaration is solved at `Int`, `Comparable Int` is
/// proved by the instance, and the first half goes red.
#[test]
fn an_annotation_variable_forced_to_int_is_an_error() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          lt : a -> a -> Bool

        min : Comparable a => a -> a -> a
        min x y =
          if lt x 0 then
            x

          else
            y
    "#};

    let with_instances = format!(
        "{}\n{}",
        declarations,
        indoc::indoc! {r#"
            instance Eq Int where
              eq a b =
                True

            instance Comparable Int where
              lt a b =
                True
        "#}
    );

    for source in [with_instances.as_str(), declarations] {
        let error = one_type_error(source);
        assert_eq!(
            rigid_variable_of(&error),
            ("a".to_string(), "Int".to_string())
        );
        assert_eq!(
            error.message(),
            "`a` stands for any type, but here it would have to be `Int`"
        );
        assert_eq!(
            ranges(&error.labels()),
            vec![
                range_within(source, "lt x 0", "0"),
                range_of(source, "min : Comparable a => a -> a -> a"),
            ]
        );
    }
}

/// An instance's bindings are checked with the head's variables rigid: `instance Eq a => Eq
/// (Box a)` whose `eq` only works when `a` is an `Int` is an error, though `Eq Int` exists,
/// and the caret is under the use that needs the `Int`.
///
/// Mutation-checked by not making the head rigid in `InstanceCheck::of`: `a` is solved to
/// `Int`, `Eq Int` answers, and `one_type_error` panics.
#[test]
fn an_instance_binding_cannot_force_a_head_variable_to_a_type() {
    let source = with_eq(indoc::indoc! {r#"
        type Wrapper a
          = Wrapper a

        instance Eq a => Eq (Wrapper a) where
          eq (Wrapper left) (Wrapper right) =
            eq left 0
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        rigid_variable_of(&error),
        ("a".to_string(), "Int".to_string())
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(&source, "eq left 0", "0"),
            range_of(&source, "instance Eq a => Eq (Wrapper a) where"),
        ]
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.starts_with("a type variable of an instance stands for every type")),
        "{:?}",
        error.notes()
    );
}

/// The variables a class member's signature binds beyond the class's are rigid in an
/// instance's binding too: `has : a -> b -> b -> Bool` is held to every `b`.
///
/// Mutation-checked by not making the member's signature rigid in `InstanceCheck::binding`:
/// `b` is solved to `Int` and `one_type_error` panics.
#[test]
fn an_instance_binding_cannot_force_a_member_signature_variable_to_a_type() {
    let source = with_eq(indoc::indoc! {r#"
        class Container a where
          has : a -> b -> b -> Bool

        instance Container (Box a) where
          has c x y =
            eq x 0
    "#});

    let error = one_type_error(&source);
    assert_eq!(
        rigid_variable_of(&error),
        ("b".to_string(), "Int".to_string())
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(&source, "eq x 0", "0"),
            range_of(&source, "instance Container (Box a) where"),
        ]
    );
    assert_eq!(
        error.message(),
        "`b` stands for any type, but here it would have to be `Int`"
    );
    assert!(
        error.notes().iter().any(|note| note.starts_with(
            "a type variable of a member's signature stands for every type a caller of the member may choose"
        )),
        "{:?}",
        error.notes()
    );
}

/// An instance's head and the member signature its binding is held to may write a variable
/// alike, and the message says whose each is: without it, `b` would have to be `b`. The note
/// is the one for the variable the message is about, here the head's.
///
/// Mutation-checked by reading no other variable of the same spelling in `ErrorKind::message`
/// (`let other = None`): the message reads "`b` stands for any type, but here it would have
/// to be `b`" and the first assertion goes red.
#[test]
fn two_rigid_variables_written_alike_are_told_apart() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Holder a where
          hold : a -> b -> b

        type Box c
          = Box c

        instance Holder (Box b) where
          hold bx y =
            case bx of
              Box z ->
                z
    "#};
    let error = one_type_error(source);

    assert_eq!(
        error.message(),
        "`b` of the instance head stands for any type, but here it would have to be `b`, where `b` is the member signature's"
    );
    assert!(
        error.notes().iter().any(|note| note.starts_with(
            "a type variable of an instance stands for every type the instance may be used at"
        )),
        "{:?}",
        error.notes()
    );
}

/// A constrained declaration whose body uses only what its context provides checks, and is
/// checked at a rigid variable: the type it is solved to still has `a` in it, written as
/// the annotation wrote it, and the context it publishes is on that variable.
///
/// Mutation-checked by not making `make_rigid` rename the variable it keeps: the type is
/// written `t10001 -> t10001 -> Bool` and the first assertion goes red.
#[test]
fn a_constrained_declaration_using_only_its_context_checks_at_a_rigid_variable() {
    let source = with_eq(indoc::indoc! {r#"
        same : Eq a => a -> a -> Bool
        same x y =
          eq x y
    "#});

    let solved = solved(&source);
    let declaration = typed_declaration(&solved, "same");
    assert_eq!(format!("{}", declaration.tpe), "a -> a -> Bool");

    let Some(Solved::Typed { context, .. }) = solved.get(&Name::new("same")) else {
        panic!("`same` should be typed, got {:?}", solved);
    };
    assert_eq!(context.len(), 1);
    assert_eq!(context[0].class.unqualified_name().as_str(), "Eq");
    assert_eq!(format!("{}", context[0].tpe), "a");
}

// ── Class obligations across modules ──────────────────────────────────────────

const EQS: &str = indoc::indoc! {r#"
    module Eqs exposing (Eq, same)

    class Eq a where
      eq : a -> a -> Bool

    same : Eq a => a -> a -> Bool
    same x y =
      eq x y
"#};

const COLOURS: &str = indoc::indoc! {r#"
    module Colours exposing (Colour(..))

    import Eqs exposing (Eq)

    type Colour
      = Red
      | Blue

    instance Eq Colour where
      eq a b =
        True
"#};

/// A member and a constrained function imported from another module are checked against
/// the context in that module's `Interface`, and an instance declared in a third module
/// discharges the obligation.
///
/// Mutation-checked two ways: reading an interface's value with an empty context makes
/// `same 1 2` check, so the second assertion goes red; and leaving `imported_instances`
/// out of `ClassTable::of` makes the first use fail with `NoInstance`. The member half is
/// `an_imported_member_is_checked_against_its_class`'s.
#[test]
fn an_imported_constrained_name_is_checked_against_its_interface() {
    let main = indoc::indoc! {r#"
        module Main exposing (..)

        import Colours exposing (Colour(..))
        import Eqs exposing (Eq, same)

        good : Bool
        good =
          same Red Blue

        member : Bool
        member =
          eq Red Blue
    "#};

    let checked = check_package_module(&[EQS, COLOURS, main], "Main");
    assert!(checked.is_ok(), "{:?}", checked.err());

    let bad = indoc::indoc! {r#"
        module Main exposing (..)

        import Eqs exposing (Eq, same)

        bad : Bool
        bad =
          same 1 2
    "#};

    let errors = check_package_module(&[EQS, COLOURS, bad], "Main").expect_err("no `Eq Int`");
    match errors.as_slice() {
        [CompilationError::Type(type_errors, _)] => {
            let [error] = type_errors.as_slice() else {
                panic!("expected one type error, got {:?}", type_errors);
            };
            assert_eq!(no_instance_of(error), ("Eq".to_string(), "Int".to_string()));
            assert_eq!(
                ranges(&error.labels()),
                vec![range_within(bad, "same 1 2", "same")]
            );
        }
        other => panic!("expected one type error, got {:?}", other),
    }
}

/// A member imported from another module is checked against its class: used at a type no
/// instance is declared for, it is an error at the use. A member nothing declares a type
/// for would be left unchecked, and this is what tells the two apart.
///
/// Mutation-checked by leaving imported interfaces' classes out of the environment: `eq`
/// is then a name the typer does not know, the declaration is left unchecked, and
/// `expect_err` panics.
#[test]
fn an_imported_member_is_checked_against_its_class() {
    let main = indoc::indoc! {r#"
        module Main exposing (..)

        import Eqs exposing (Eq)

        bad : Bool
        bad =
          eq 1 2
    "#};

    let errors = check_package_module(&[EQS, COLOURS, main], "Main").expect_err("no `Eq Int`");
    match errors.as_slice() {
        [CompilationError::Type(type_errors, _)] => {
            let [error] = type_errors.as_slice() else {
                panic!("expected one type error, got {:?}", type_errors);
            };
            assert_eq!(no_instance_of(error), ("Eq".to_string(), "Int".to_string()));
            assert_eq!(
                ranges(&error.labels()),
                vec![range_within(main, "eq 1 2", "eq")]
            );
        }
        other => panic!("expected one type error, got {:?}", other),
    }
}

/// The instance declared in `Colours` reaches `Main` although `Main` names nothing in it
/// but the type: an instance is in scope wherever its class and its type are.
///
/// Mutation-checked with the one above.
#[test]
fn an_instance_of_a_third_module_is_in_scope_through_imports() {
    let main = indoc::indoc! {r#"
        module Main exposing (..)

        import Colours exposing (Colour(..))
        import Eqs exposing (same)

        good : Bool
        good =
          same Red Blue
    "#};

    let checked = check_package_module(&[EQS, COLOURS, main], "Main");
    assert!(checked.is_ok(), "{:?}", checked.err());
}

// ── Derivations ───────────────────────────────────────────────────────────────
//
// A class's derivation is checked where it is written, and a derived instance is checked
// like any other once canonicalization has given it its members.

/// `Order`, and `Comparable` over it, with a derivation whose `differed` compares the two
/// positions: the `Comparable Position` it needs is the one thing the class has to provide.
const COMPARABLE_DERIVED: &str = indoc::indoc! {r#"
    module Test exposing ()

    type Order
      = LT
      | EQ
      | GT

    class Comparable a where
      compare : a -> a -> Order

      derived compare
        matched = EQ
        differed i j =
          compare i j

        combine x y =
          case x of
            EQ ->
              y

            _ ->
              x

"#};

/// A `combine` of the wrong type is a type error at the class, where it was written: the
/// caret is under the body that disagrees, and the note says which binding of which
/// derivation it is.
///
/// Mutation-checked by running no `DerivationCheck` in `type_check_recovering`: the module
/// checks and `one_type_error` panics.
#[test]
fn a_combine_of_the_wrong_type_is_a_type_error_at_the_class() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              1
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "combine x y =\n      1", "1"),
            range_of(source, "derived eq"),
        ]
    );
    assert!(
        error
            .notes()
            .contains(&"in the binding `combine` of the derivation of `eq`".to_owned()),
        "{:?}",
        error.notes()
    );
}

/// A derivation's bindings are given no context, so one that needs a class of the member's
/// own type variable is a `MissingConstraint` written as `Derivation`, at the use, and the note
/// says the binding holds for every `b`.
///
/// Mutation-checked by writing the kind as `InstanceContext` in `DerivationCheck::binding`: the
/// `written` assertion and the message go red.
#[test]
fn a_derivation_that_needs_a_class_of_a_variable_it_is_not_given_is_missing_a_constraint() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Maybe2 a
          = Nothing2
          | Just2 a

        class Eq a where
          eq : a -> a -> Bool

        class Pick a where
          pick : a -> a -> Maybe2 b

          derived pick
            matched = Nothing2
            differed _ _ = Nothing2
            combine x y =
              case x of
                Just2 v ->
                  case eq v v of
                    True ->
                      y

                    False ->
                      y

                Nothing2 ->
                  y
    "#};
    let error = one_type_error(source);

    match &error.kind {
        typer::ErrorKind::MissingConstraint {
            class,
            variable,
            written,
            ..
        } => {
            assert_eq!(class.unqualified_name().as_str(), "Eq");
            assert_eq!(variable, "b");
            assert_eq!(*written, typer::Written::Derivation);
        }
        other => panic!("expected `MissingConstraint`, got {:?}", other),
    }
    assert_eq!(
        error.message(),
        "`Eq b` is required here, and the derivation, which is given no context, does not provide it"
    );
    assert_eq!(
        ranges(&error.labels())[0],
        range_within(source, "case eq v v of", "eq")
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("a derivation's bindings carry no context")),
        "{:?}",
        error.notes()
    );
}

/// A derivation whose pattern variable shadows another is checked all the same: the `1` is
/// a `Bool` where the class wants one, and the `y` of the `False` branch is the parameter the
/// inner `case`'s `y` shadowed only inside its own branch.
///
/// Mutation-checked by making `Types::restore_binder` remove the name whatever it shadowed:
/// the `y` is unbound, `combine` is recorded unchecked with no error, the class checks and
/// `one_type_error` panics.
#[test]
fn a_derivation_that_shadows_a_binder_is_still_checked() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  case y of
                    y ->
                      1

                False ->
                  y
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(ranges(&error.labels())[0], range_of(source, "1"),);
}

/// A derivation binding is checked against the type inferred for an unannotated value it
/// names, and one that names a value that does not check is walked past, as a declaration
/// naming one is: the value's error is the only one, the class is not rejected for it, and
/// the binding is accounted for as unchecked, with that error behind it, rather than dropped.
///
/// Mutation-checked by answering `continue` for `Ok(_)` in `DerivationCheck::of`: nothing is
/// recorded and the first `unchecked_derivations` assertion goes red; and by doing so at the
/// end of the `Err(kind)` arm: the rejected binding is not recorded and the second goes red.
#[test]
fn a_derivation_binding_naming_a_value_that_does_not_check_is_recorded_unchecked() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        helper = if 1 then 2 else 3

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              helper
    "#};

    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let typer::TypeCheck {
        errors,
        rejected_derivations,
        unchecked_derivations,
        ..
    } = typer::type_check_recovering(&canonical, &interfaces);

    match errors.as_slice() {
        [error] => assert_eq!(error.declaration.as_str(), "helper"),
        other => panic!("expected `helper`'s error alone, got {:?}", other),
    }
    assert!(
        rejected_derivations.is_empty(),
        "{:?}",
        rejected_derivations
    );
    match unchecked_derivations.as_slice() {
        [unchecked] => {
            assert_eq!(unchecked.class.as_str(), "Eq");
            assert_eq!(unchecked.member.as_str(), "eq");
            assert_eq!(unchecked.binding.name.as_str(), "combine");
            assert!(unchecked.binding.reported);
            assert_eq!(
                unchecked
                    .binding
                    .spans
                    .first()
                    .span()
                    .map(|span| span.to_range().start),
                Some(range_of(source, "combine x y").start)
            );
        }
        other => panic!("expected `combine` alone to be unchecked, got {:?}", other),
    }

    // With a `helper` that checks, `combine` is rejected for answering its `Int`, and a
    // rejected binding is recorded too, with its error reported.
    let sound = source.replace("helper = if 1 then 2 else 3", "helper = 1");
    let canonical = canonicalize_with_interfaces(&sound, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let typer::TypeCheck {
        errors,
        unchecked_derivations,
        ..
    } = typer::type_check_recovering(&canonical, &interfaces);
    match errors.as_slice() {
        [error] => assert!(
            matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
            "{:?}",
            error.kind
        ),
        other => panic!("expected one type error, got {:?}", other),
    }
    match unchecked_derivations.as_slice() {
        [unchecked] => {
            assert_eq!(unchecked.binding.name.as_str(), "combine");
            assert!(unchecked.binding.reported);
        }
        other => panic!("expected `combine` alone to be unchecked, got {:?}", other),
    }
}

/// A variable the member's signature binds beyond the class's is in the answer type `R` too,
/// and a derivation's binding is held to every type it may stand for: `Just 0` is not a
/// `Maybe b` for every `b`. The error is at the class, under the use that needs the `Int`, and
/// it is there whether or not any instance derives the class.
///
/// Mutation-checked by not making the answer's variables rigid in `DerivationCheck::binding`:
/// `b` is solved to `Int`, the class checks and `one_type_error` panics.
#[test]
fn a_derivation_cannot_force_a_member_signature_variable_to_a_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Maybe2 a
          = Nothing2
          | Just2 a

        class Tag a where
          tag : a -> a -> Maybe2 b

          derived tag
            matched = Just2 0
            differed _ _ = Nothing2
            combine x y = x
    "#};
    let error = one_type_error(source);

    assert_eq!(
        rigid_variable_of(&error),
        ("b".to_string(), "Int".to_string())
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "matched = Just2 0", "0"),
            range_of(source, "derived tag"),
        ]
    );
    assert!(
        error
            .notes()
            .contains(&"in the binding `matched` of the derivation of `tag`".to_owned()),
        "{:?}",
        error.notes()
    );

    // An instance derived from the class has nothing to add: the class has the error.
    let derived = format!(
        "{}\ntype Colour\n  = Red\n  | Green\n\ninstance Tag Colour where\n  derived\n",
        source
    );
    assert_eq!(
        type_errors(&derived).len(),
        1,
        "{:?}",
        type_errors(&derived)
    );
}

/// A `combine` of the wrong type is reported once, at the class, and not again in the members
/// of an instance derived from it: the members are generated out of the binding that is wrong, so
/// an error in one only restates it. A written instance of the same class is still held to its
/// own errors.
///
/// Mutation-checked by reporting a derived instance's binding errors whatever the class's
/// derivations did (`let restated = false` in `InstanceCheck::of`): the second error, at the
/// word `derived`, is reported and `one_type_error` panics.
#[test]
fn an_instance_derived_from_a_wrong_derivation_does_not_repeat_the_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              1

        type Colour
          = Red Int
          | Green

        instance Eq Int where
          eq a b =
            True

        instance Eq Colour where
          derived
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error.kind
    );
    assert_eq!(
        ranges(&error.labels()),
        vec![
            range_within(source, "combine x y =\n      1", "1"),
            range_of(source, "derived eq"),
        ]
    );

    // An instance written out is held to its own bindings.
    let written = source.replace(
        "instance Eq Colour where\n  derived\n",
        "instance Eq Colour where\n  eq a b =\n    1\n",
    );
    let errors = type_errors(&written);
    assert_eq!(errors.len(), 2, "{:?}", errors);
}

/// The same holds across modules: the class's module is where the derivation is wrong, and a
/// module deriving an instance of the class has nothing to add, because the class's interface
/// says its derivations were rejected.
///
/// Mutation-checked by not recording the rejected classes on the canonical module in
/// `check_module_recovering` (dropping the `derivations_rejected = true`): the importer reports
/// the same mistake and the assertion on its errors goes red.
#[test]
fn an_instance_derived_in_another_module_from_a_wrong_derivation_does_not_repeat_the_error() {
    let classes = indoc::indoc! {r#"
        module Classes exposing (Eq)

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              1
    "#};
    let mut interfaces = HashMap::from([basics_interface(), char_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(declared, errors) =
        zelkova_compiler::check_module_recovering(
            &test_package(),
            &interfaces,
            &parse_source(classes),
        )
    else {
        panic!("the class module came back whole");
    };
    assert_eq!(errors.len(), 1, "{:?}", errors);
    interfaces.insert(
        declared.canonical.name.name().clone(),
        declared.to_interface(None),
    );

    let importer = indoc::indoc! {r#"
        module Types exposing (Box(..))

        import Classes exposing (Eq)

        type Box a
          = Box a

        instance Eq (Box a) where
          derived
    "#};
    let checked = check_module(&test_package(), &interfaces, &parse_source(importer));
    assert!(checked.is_ok(), "{:?}", checked.err());
}

/// `differed i j = compare i j` needs `Comparable Position`, so it checks only where that
/// instance is in scope. The error is `NoInstance`, at the use, and the class is told so
/// where it was written.
///
/// Mutation-checked by running no `DerivationCheck`: the first source checks and
/// `one_type_error` panics; and by giving `differed` the answer type in place of `Position` in
/// `DerivationCheck::binding`: the obligation is then at `Order` and the assertion on the type
/// goes red.
#[test]
fn a_differed_that_compares_positions_needs_a_comparable_position() {
    let without = COMPARABLE_DERIVED;
    let error = one_type_error(without);
    assert_eq!(
        no_instance_of(&error),
        ("Comparable".to_string(), "Position".to_string())
    );
    assert_eq!(
        ranges(&error.labels())[0],
        range_within(without, "compare i j", "compare")
    );

    let with = format!(
        "{}{}",
        COMPARABLE_DERIVED,
        indoc::indoc! {r#"
            instance Comparable Position where
              compare a b =
                EQ
        "#}
    );
    assert!(run(&with).is_ok(), "{:?}", run(&with).err());
}

/// A derived `Eq` and `Comparable`, on a union with arguments, a recursive type and a tuple
/// type, check: each instance is checked as written, against the context it was inferred.
/// A use at a type whose argument has no instance is an error, at the use.
///
/// None of the derived instances writes a context, so `List`'s and the tuple's are the ones
/// inferred: `Eq a` and `Comparable a` on `List a`, and one constraint per element on a tuple.
///
/// Mutation-checked by adding no constraint for a variable in `derivation::reduce`: the `List`
/// and tuple instances are then generated over `a` and `b` with nothing given, and
/// `run(..).is_ok()` goes red.
#[test]
fn derived_instances_on_a_union_a_recursive_type_and_a_tuple_check() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (..)

        type Order
          = LT
          | EQ
          | GT

        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        class Eq a => Comparable a where
          compare : a -> a -> Order

          derived compare
            matched = EQ
            differed i j =
              compare i j

            combine x y =
              case x of
                EQ ->
                  y

                _ ->
                  x

        instance Eq Int where
          eq a b =
            True

        instance Comparable Int where
          compare a b =
            EQ

        instance Eq Position where
          eq a b =
            True

        instance Comparable Position where
          compare a b =
            EQ

        type Shape
          = Circle Int
          | Rect Int Int
          | Empty

        type List a
          = Nil
          | Cons a (List a)

        type Plain
          = Plain

        instance Eq Shape where
          derived

        instance Comparable Shape where
          derived

        instance Eq (List a) where
          derived

        instance Comparable (List a) where
          derived

        instance Eq (a, b) where
          derived

        instance Comparable (a, b) where
          derived

    "#};

    let uses = indoc::indoc! {r#"
        same : Bool
        same =
          eq (Cons 1 (Cons 2 Nil)) (Cons 1 Nil)

        order : Order
        order =
          compare (Rect 1 2) (Circle 3)

        paired : Order
        paired =
          compare (Circle 1, Cons 1 Nil) (Empty, Nil)
    "#};
    let source = format!("{}{}", declarations, uses);
    assert!(run(&source).is_ok(), "{:?}", run(&source).err());

    // A list of a type with no instance is not equal to anything.
    let plain = format!(
        "{}same : Bool\nsame =\n  eq (Cons Plain Nil) Nil\n",
        declarations
    );
    let error = one_type_error(&plain);
    assert_eq!(
        no_instance_of(&error),
        ("Eq".to_string(), "Plain".to_string())
    );
    assert_eq!(
        ranges(&error.labels())[0],
        range_within(&plain, "eq (Cons Plain Nil) Nil", "eq")
    );
}

// ── A `case` has to cover its type (`LANG-19`) ────────────────────────────────

/// The exhaustiveness errors `source` produced, insisting that they *are* those and that
/// the module has no other: a `case` that fails to canonicalize or to type check would
/// otherwise stand in for one, and `check_module` hands back the first error only.
fn coverage_errors(source: &str) -> Vec<zelkova_compiler::exhaustiveness::Error> {
    let parsed = parse_source(source);
    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(_, errors) =
        zelkova_compiler::check_module_recovering(&test_package(), &interfaces, &parsed)
    else {
        panic!("the module should come back");
    };

    let mut found = Vec::new();
    for error in errors {
        match error {
            CompilationError::Exhaustiveness(errors, _) => found.extend(errors),
            other => panic!("expected only exhaustiveness errors, got {:?}", other),
        }
    }
    found
}

/// What the one uncovered `case` of `source` was reported as: the value it sits in, the
/// range it covers, and what no branch matches.
fn one_uncovered_case(source: &str) -> (String, Range<usize>, Vec<String>) {
    let mut errors = coverage_errors(source);
    assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
    let error = errors.remove(0);

    let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch {
        value,
        span,
        missing,
        ..
    } = &error;
    let range = span
        .span()
        .unwrap_or_else(|| panic!("the error should have a span, got {:?}", error))
        .to_range();
    (value.to_string(), range, missing.clone())
}

/// `prelude`, which ends at the `of` of a `case` written two columns in, then `branches`
/// indented to sit under it.
fn with_branches(prelude: &str, branches: &str) -> String {
    let indented: String = branches
        .lines()
        .map(|line| {
            if line.is_empty() {
                "\n".to_string()
            } else {
                format!("    {}\n", line)
            }
        })
        .collect();
    format!("{}{}", prelude, indented)
}

/// A `case` is covered by its branches, and a branch the source does not have is a value
/// that reaches none: `Off` here. The caret is under the whole `case`, from its keyword
/// to the end of its last branch, and the error names the missing constructor.
///
/// Mutation-checked by making `exhaustiveness::check` return `Ok(())` before it walks
/// anything, which is the stub it replaced: `coverage_errors` is empty and the length
/// assertion goes red.
#[test]
fn a_case_missing_a_variant_is_not_exhaustive() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, ignore)

        type Flag
          = On
          | Off

        ignore : Flag -> Flag
        ignore flag =
          case flag of
            On ->
              Off
    "#};

    let (value, range, missing) = one_uncovered_case(source);

    assert_eq!(value, "ignore");
    // From the `case` keyword to the end of its last branch, which is the end of the file.
    assert_eq!(
        range,
        source.find("case flag of").unwrap()..source.trim_end().len()
    );
    assert_eq!(missing, vec!["Off".to_string()]);

    let error = &coverage_errors(source)[0];
    assert_eq!(
        error.message(),
        "the `case` expression in `ignore` does not cover every value of the type it matches"
    );
    assert_eq!(error.notes()[0], "no branch matches: Off");
    assert_eq!(ranges(&error.labels()), vec![range]);
}

/// Every missing constructor is named, not just the first.
///
/// Mutation-checked by having the incomplete-signature arm answer for `absent[0]` alone:
/// the `missing` list loses `Triangle` and the assertion goes red.
#[test]
fn every_missing_variant_is_named() {
    let source = indoc::indoc! {r#"
        module Test exposing (Shape, area)

        type Shape
          = Dot
          | Square
          | Triangle

        area : Shape -> Int
        area shape =
          case shape of
            Dot ->
              0
    "#};

    let (_, _, missing) = one_uncovered_case(source);

    assert_eq!(missing, vec!["Square".to_string(), "Triangle".to_string()]);
}

/// A branch for each variant covers the type, in any order, and so does a wildcard or a
/// variable, which matches whatever is left.
///
/// Mutation-checked by reading every variant as one no row names, in `Checker::uncovered`:
/// all four declarations are reported and the assertion goes red.
#[test]
fn a_case_that_covers_its_type_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, both, wildcard, variable, reversed)

        type Flag
          = On
          | Off

        both : Flag -> Flag
        both flag =
          case flag of
            On ->
              Off

            Off ->
              On

        reversed : Flag -> Flag
        reversed flag =
          case flag of
            Off ->
              On

            On ->
              Off

        wildcard : Flag -> Flag
        wildcard flag =
          case flag of
            On ->
              Off

            _ ->
              On

        variable : Flag -> Flag
        variable flag =
          case flag of
            On ->
              Off

            other ->
              other
    "#};

    assert_eq!(coverage_errors(source), vec![]);
}

/// A literal covers only itself, so a `case` over a type of literals needs a variable or a
/// wildcard however many it lists; what no branch matches is every other value, which
/// can only be written `_`.
///
/// Mutation-checked by letting a literal row count with the wildcard rows in
/// `without_first_column`: the first source is accepted and the assertion goes red.
#[test]
fn a_case_over_literals_needs_a_catch_all() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, isZero)

        type Flag
          = On
          | Off

        isZero : Int -> Flag
        isZero n =
          case n of
            0 ->
              On

            1 ->
              Off
    "#};

    let (value, _, missing) = one_uncovered_case(source);
    assert_eq!(value, "isZero");
    assert_eq!(missing, vec!["_".to_string()]);

    for catch_all in ["_", "other"] {
        let covered = format!("{}\n    {} ->\n      Off\n", source, catch_all);
        assert_eq!(coverage_errors(&covered), vec![], "with `{}`", catch_all);
    }
}

/// A character and a string are literals the same way, though both types are finite or
/// nearly so.
#[test]
fn a_case_over_characters_needs_a_catch_all() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, isVowel)

        type Flag
          = On
          | Off

        isVowel : Char -> Flag
        isVowel c =
          case c of
            'a' ->
              On

            'e' ->
              On
    "#};

    let (_, _, missing) = one_uncovered_case(source);
    assert_eq!(missing, vec!["_".to_string()]);
}

/// A constructor nested in another is a column of its own once the outer one is
/// specialised, so covering `Wrapper` is not covering what is inside it: `Wrapper Dot`
/// is what no branch matches here, and is named whole.
///
/// Mutation-checked two ways. Specialising a constructor's rows to wildcards in place of
/// its arguments — the nested `Circle` is never looked at — accepts the first source and
/// goes red on it. Dropping a wildcard row from the rows a constructor is specialised
/// over reports `Wrapper (Circle Many)` for the last source, and goes red there.
#[test]
fn a_nested_constructor_is_covered_all_the_way_down() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (Count, Shape, Wrapper, inner)

        type Count
          = One
          | Many

        type Shape
          = Dot
          | Circle Count

        type Wrapper
          = Wrapper Shape

        inner : Wrapper -> Count
        inner w =
          case w of
    "#};

    let missing_dot = with_branches(
        declarations,
        indoc::indoc! {r#"
            Wrapper (Circle n) ->
              n
        "#},
    );
    let (_, _, missing) = one_uncovered_case(&missing_dot);
    assert_eq!(missing, vec!["Wrapper Dot".to_string()]);

    let missing_many = with_branches(
        declarations,
        indoc::indoc! {r#"
            Wrapper (Circle One) ->
              One

            Wrapper Dot ->
              One
        "#},
    );
    let (_, _, missing) = one_uncovered_case(&missing_many);
    assert_eq!(missing, vec!["Wrapper (Circle Many)".to_string()]);

    let covered = with_branches(
        declarations,
        indoc::indoc! {r#"
            Wrapper (Circle One) ->
              One

            Wrapper (Circle Many) ->
              Many

            Wrapper Dot ->
              One
        "#},
    );
    assert_eq!(coverage_errors(&covered), vec![]);

    let by_wildcard = with_branches(
        declarations,
        indoc::indoc! {r#"
            Wrapper (Circle n) ->
              n

            Wrapper _ ->
              One
        "#},
    );
    assert_eq!(coverage_errors(&by_wildcard), vec![]);

    // A wildcard row after every constructor has been named still matches what the
    // named ones leave, so `Wrapper (Circle Many)` is not missing.
    let wildcard_row = with_branches(
        declarations,
        indoc::indoc! {r#"
            Wrapper (Circle One) ->
              One

            Wrapper Dot ->
              One

            _ ->
              Many
        "#},
    );
    assert_eq!(coverage_errors(&wildcard_row), vec![]);
}

/// A tuple is covered when the product of its elements is: `(On, On)` and `(Off, _)`
/// leave `(On, Off)`, and adding a branch for it covers the pair. The elements here are
/// nullary.
///
/// Mutation-checked by specialising a tuple column to its first element only: the first
/// source is accepted and the assertion goes red.
#[test]
fn a_tuple_is_covered_when_the_product_of_its_elements_is() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (Flag, both)

        type Flag
          = On
          | Off

        both : (Flag, Flag) -> Flag
        both pair =
          case pair of
    "#};

    let source = with_branches(
        declarations,
        indoc::indoc! {r#"
            (On, On) ->
              On

            (Off, _) ->
              Off
        "#},
    );
    let (_, _, missing) = one_uncovered_case(&source);
    assert_eq!(missing, vec!["(On, Off)".to_string()]);

    let covered = with_branches(
        declarations,
        indoc::indoc! {r#"
            (On, On) ->
              On

            (On, Off) ->
              On

            (Off, _) ->
              Off
        "#},
    );
    assert_eq!(coverage_errors(&covered), vec![]);

    let by_variables = with_branches(
        declarations,
        indoc::indoc! {r#"
            (a, _) ->
              a
        "#},
    );
    assert_eq!(coverage_errors(&by_variables), vec![]);
}

/// A record pattern is covered when the product of its entries' patterns is, and a field
/// it does not name is covered. So `{ flag }` covers a record whatever else it holds, and
/// `{ flag = On }` does not: it is refutable because its one entry is, which is the
/// reading nothing may skip for the pattern being a record.
///
/// Mutation-checked by treating a record pattern as irrefutable in `Cell::shape` — as
/// `Shape::Wild` — which accepts the second source and goes red on the assertion over
/// it.
#[test]
fn a_record_pattern_is_refutable_exactly_when_one_of_its_entries_is() {
    let declarations = indoc::indoc! {r#"
        module Test exposing (Flag, Count, pick)

        type Flag
          = On
          | Off

        type Count
          = One
          | Many

        pick : { flag : Flag, count : Count } -> Flag
        pick r =
          case r of
    "#};

    let shorthand = with_branches(
        declarations,
        indoc::indoc! {r#"
            { flag } ->
              flag
        "#},
    );
    assert_eq!(coverage_errors(&shorthand), vec![]);

    let refutable = with_branches(
        declarations,
        indoc::indoc! {r#"
            { flag = On } ->
              On
        "#},
    );
    let (_, _, missing) = one_uncovered_case(&refutable);
    assert_eq!(missing, vec!["{ flag = Off }".to_string()]);

    // Two fields are two columns, and a field a branch does not name is covered by it.
    let uncovered_pair = with_branches(
        declarations,
        indoc::indoc! {r#"
            { flag = On, count = One } ->
              On

            { flag = Off } ->
              Off
        "#},
    );
    let (_, _, missing) = one_uncovered_case(&uncovered_pair);
    assert_eq!(missing, vec!["{ flag = On, count = Many }".to_string()]);

    let covered_pair = with_branches(
        declarations,
        indoc::indoc! {r#"
            { flag = On, count = One } ->
              On

            { flag = Off } ->
              Off

            { count = Many } ->
              Off
        "#},
    );
    assert_eq!(coverage_errors(&covered_pair), vec![]);
}

/// A union an import declares is read from the import's interface: `Nothing` is the
/// variant of `Maybe` that no branch matches.
///
/// Mutation-checked by leaving the interfaces' unions out of `exhaustiveness::check`'s
/// map: the union is then not in reach, the `case` is declined, and the length assertion
/// goes red.
#[test]
fn a_union_an_import_declares_is_covered_too() {
    let source = indoc::indoc! {r#"
        module Test exposing (orZero)

        import Maybe exposing (Maybe(..))

        orZero : Maybe Int -> Int
        orZero m =
          case m of
            Just n ->
              n
    "#};

    let (_, _, missing) = one_uncovered_case(source);
    assert_eq!(missing, vec!["Nothing".to_string()]);
}

/// Every `case` is reported, a nested one and one in another declaration included; the
/// first does not hide the next.
///
/// Mutation-checked by having `check` stop after the first declaration that reported
/// anything: the second declaration's error is missing and the assertion goes red.
#[test]
fn every_uncovered_case_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, first, second)

        type Flag
          = On
          | Off

        first : Flag -> Flag -> Flag
        first a b =
          case a of
            On ->
              case b of
                On ->
                  On

            Off ->
              Off

        second : Flag -> Flag
        second a =
          case a of
            Off ->
              On
    "#};

    let errors = coverage_errors(source);
    let found: Vec<(String, Vec<String>)> = errors
        .iter()
        .map(|error| {
            let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch {
                value, missing, ..
            } = error;
            (value.to_string(), missing.clone())
        })
        .collect();

    assert_eq!(
        found,
        vec![
            ("first".to_string(), vec!["Off".to_string()]),
            ("second".to_string(), vec!["On".to_string()]),
        ]
    );
}

/// A constructor pattern whose argument count is not the one its constructor was
/// declared with is not something the checker can read — which argument is the missing
/// one? — so it says nothing about the `case`, and does not index past either list.
/// Canonicalization rejects such a pattern (`Error::ConstructorArityMismatch`) and hands
/// over a hole, so the hand-built tree here is the only way one reaches the checker; it is
/// what keeps the guards from going unexercised.
///
/// Mutation-checked by deleting the argument-count guard in `pattern_is_readable` and
/// the one in `Checker::uncovered`: the short pattern is specialised with the arguments
/// it has, and the first assertion goes red (or indexing fails).
#[test]
fn a_constructor_pattern_of_the_wrong_arity_is_not_guessed_at() {
    use zelkova_compiler::canonical::{ExpressionKind, PatternKind, Value};

    let source = indoc::indoc! {r#"
        module Test exposing (Count, Shape, width)

        type Count
          = One
          | Many

        type Shape
          = Dot
          | Rect Count Count

        width : Shape -> Count
        width shape =
          case shape of
            Rect w h ->
              w
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let mut module = canonicalize_with_interfaces(source, &interfaces).expect("canonicalizes");

    // As written, `Dot` is missing, and the checker says so.
    let errors = zelkova_compiler::exhaustiveness::check(&module, &interfaces)
        .expect_err("`Dot` is missing from the `case`");
    assert_eq!(errors.len(), 1);

    let shorten = |module: &mut zelkova_compiler::canonical::Module, keep: usize| {
        let Some(Value::TypedValue { body, .. }) = module.values.get_mut(&Name::new("width"))
        else {
            panic!("`width` should be a typed value");
        };
        let ExpressionKind::Case(_, branches) = &mut body.kind else {
            panic!("`width` should be a `case`");
        };
        let PatternKind::Constructor { args, .. } = &mut branches[0].pattern.kind else {
            panic!("the branch should be a constructor pattern");
        };
        args.truncate(keep);
    };

    shorten(&mut module, 1);
    assert_eq!(
        zelkova_compiler::exhaustiveness::check(&module, &interfaces),
        Ok(()),
        "a pattern of one argument for a constructor of two"
    );
}

/// A constructor that does not resolve is a hole whose own error has been reported, so
/// the `case` holding it gets no second, speculative one about what its branches cover:
/// here `Off` has no branch, unless `Onn` was meant to be it, which nothing can say.
///
/// Mutation-checked by having `check_case` drop an unreadable branch from the matrix in
/// place of declining the whole `case`: `Off` is then reported beside the canonical
/// error, and the assertion that only the canonical error came back goes red.
#[test]
fn a_constructor_that_did_not_resolve_is_not_a_second_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, f)

        type Flag
          = On
          | Off

        f : Flag -> Flag
        f flag =
          case flag of
            On ->
              Off

            Onn ->
              On
    "#};
    let parsed = parse_source(source);
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(_, errors) =
        zelkova_compiler::check_module_recovering(&test_package(), &interfaces, &parsed)
    else {
        panic!("the module should come back");
    };

    assert!(
        errors
            .iter()
            .all(|error| matches!(error, CompilationError::Canonical(_, _))),
        "expected only the canonical error, got {:?}",
        errors
    );
    assert!(!errors.is_empty());
}

/// A `case` the typer found ill-typed is left to the type error: the module reports it, and
/// no second error tells the user to add a `Nothing` branch to a `case` whose scrutinee is a
/// `Flag`. A `case` in another declaration of the same module is still held to the rule.
///
/// Mutation-checked by dropping the `rejected` filter in `check_module_recovering`: the
/// exhaustiveness error for `ill` comes back beside the type error and the assertion that
/// only `other` has one goes red.
#[test]
fn a_case_the_typer_rejected_is_not_a_second_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, ill, other)

        import Maybe exposing (Maybe(..))

        type Flag
          = On
          | Off

        ill : Flag -> Flag
        ill m =
          case m of
            Just f ->
              On

        other : Flag -> Flag
        other flag =
          case flag of
            On ->
              Off
    "#};
    let parsed = parse_source(source);
    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(_, errors) =
        zelkova_compiler::check_module_recovering(&test_package(), &interfaces, &parsed)
    else {
        panic!("the module should come back");
    };

    let mut type_declarations = Vec::new();
    let mut coverage_values = Vec::new();
    for error in &errors {
        match error {
            CompilationError::Type(errors, _) => {
                type_declarations.extend(errors.iter().map(|e| e.declaration.to_string()))
            }
            CompilationError::Exhaustiveness(errors, _) => {
                for zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, .. } in
                    errors
                {
                    coverage_values.push(value.to_string());
                }
            }
            other => panic!("unexpected error {:?}", other),
        }
    }

    assert_eq!(type_declarations, vec!["ill".to_string()]);
    assert_eq!(coverage_values, vec!["other".to_string()]);
}

/// What `exhaustiveness::check` says of `Test.f`, a `case` with no branch for `Off`, once
/// `wrap` has put that `case` in the position under test. The wrapped tree is built by
/// hand, so that each position the checker reads is named directly.
fn check_with_case_wrapped(
    wrap: impl FnOnce(
        zelkova_compiler::canonical::Expression,
    ) -> zelkova_compiler::canonical::ExpressionKind,
) -> Result<(), Vec<zelkova_compiler::exhaustiveness::Error>> {
    use zelkova_compiler::canonical::{Expression, ExpressionKind, Value};

    let source = indoc::indoc! {r#"
        module Test exposing (Flag, f)

        type Flag
          = On
          | Off

        f : Flag -> Flag
        f flag =
          case flag of
            On ->
              Off
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let mut module = canonicalize_with_interfaces(source, &interfaces).expect("canonicalizes");

    let Some(Value::TypedValue { body, .. }) = module.values.get_mut(&Name::new("f")) else {
        panic!("`f` should be a typed value");
    };
    let case = std::mem::replace(body, Expression::bare(ExpressionKind::Unit));
    *body = Expression::bare(wrap(case));

    zelkova_compiler::exhaustiveness::check(&module, &interfaces)
}

/// Every position an expression has is read for a `case`: a condition and both arms of an
/// `if`, either side of an application, an element of a tuple, a `case`'s scrutinee, a
/// field access, and the fields of a record and of an update. Each is checked by wrapping the
/// same uncovered `case` there and expecting the one error.
///
/// Mutation-checked one arm at a time, by deleting the walk of that position in
/// `Checker::walk`: the position's line below reports `Ok(())` and goes red.
#[test]
fn a_case_is_found_in_every_position_an_expression_has() {
    use zelkova_compiler::canonical::{
        CaseBranch, Expression, ExpressionKind, Field, Pattern, PatternKind,
    };
    use zelkova_syntax::position::NodeSpan;
    use zelkova_syntax::tuple::Tuple;

    let unit = || Expression::bare(ExpressionKind::Unit);
    let boxed = |e: Expression| Box::new(e);

    type Wrap = Box<dyn Fn(Expression) -> ExpressionKind>;
    let positions: Vec<(&str, Wrap)> = vec![
        ("the body itself", Box::new(|case| case.kind)),
        (
            "an `if` condition",
            Box::new(move |case| ExpressionKind::If(boxed(case), boxed(unit()), boxed(unit()))),
        ),
        (
            "an `if` then arm",
            Box::new(move |case| ExpressionKind::If(boxed(unit()), boxed(case), boxed(unit()))),
        ),
        (
            "an `if` else arm",
            Box::new(move |case| ExpressionKind::If(boxed(unit()), boxed(unit()), boxed(case))),
        ),
        (
            "the function of an application",
            Box::new(move |case| {
                ExpressionKind::Apply(
                    boxed(case),
                    boxed(unit()),
                    zelkova_compiler::canonical::ApplyForm::Call,
                )
            }),
        ),
        (
            "the argument of an application",
            Box::new(move |case| {
                ExpressionKind::Apply(
                    boxed(unit()),
                    boxed(case),
                    zelkova_compiler::canonical::ApplyForm::Call,
                )
            }),
        ),
        (
            "the first element of a tuple",
            Box::new(move |case| ExpressionKind::Tuple(Tuple::two(case, unit()))),
        ),
        (
            "the second element of a tuple",
            Box::new(move |case| ExpressionKind::Tuple(Tuple::two(unit(), case))),
        ),
        (
            "a `case`'s scrutinee",
            Box::new(move |case| {
                ExpressionKind::Case(
                    boxed(case),
                    vec![CaseBranch {
                        pattern: Pattern {
                            span: NodeSpan::none(),
                            kind: PatternKind::Anything,
                        },
                        expression: unit(),
                        span: NodeSpan::none(),
                        of_clause: false,
                    }],
                )
            }),
        ),
        (
            "a field access",
            Box::new(move |case| {
                ExpressionKind::Access(boxed(case), Name::new("x"), NodeSpan::none())
            }),
        ),
        (
            "a record field",
            Box::new(move |case| {
                ExpressionKind::Record(vec![Field {
                    label: Name::new("x"),
                    label_span: NodeSpan::none(),
                    value: case,
                }])
            }),
        ),
        (
            "the record of an update",
            Box::new(move |case| ExpressionKind::Update(boxed(case), vec![])),
        ),
        (
            "a field of an update",
            Box::new(move |case| {
                ExpressionKind::Update(
                    boxed(unit()),
                    vec![Field {
                        label: Name::new("x"),
                        label_span: NodeSpan::none(),
                        value: case,
                    }],
                )
            }),
        ),
    ];

    for (position, wrap) in positions {
        let errors = check_with_case_wrapped(wrap)
            .expect_err(&format!("a `case` in {} should be found", position));
        assert_eq!(errors.len(), 1, "{}: {:?}", position, errors);
        let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { missing, .. } =
            &errors[0];
        assert_eq!(missing, &vec!["Off".to_string()], "{}", position);
    }
}

/// An uncovered `case` is found in either arm of an `if` as the source writes it, which is
/// the one wrapped position besides a declaration's body and a branch's that the grammar
/// admits.
///
/// Mutation-checked by deleting the `then` walk, then the `otherwise` walk, of
/// `ExpressionKind::If` in `Checker::walk`: each leaves one declaration unreported and the
/// assertion goes red.
#[test]
fn a_case_in_an_if_arm_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, inThen, inElse)

        type Flag
          = On
          | Off

        inThen : Bool -> Flag -> Flag
        inThen b flag =
          if b then
            case flag of
              On ->
                Off
          else
            On

        inElse : Bool -> Flag -> Flag
        inElse b flag =
          if b then
            On
          else
            case flag of
              On ->
                Off
    "#};

    let found: Vec<String> = coverage_errors(source)
        .iter()
        .map(|error| {
            let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, .. } = error;
            value.to_string()
        })
        .collect();

    assert_eq!(found, vec!["inThen".to_string(), "inElse".to_string()]);
}

/// An uncovered `case` is found in a `let` binding's body, in a destructuring binding's body,
/// and in the `let`'s own body.
///
/// Mutation-checked by deleting each of the three walks of `ExpressionKind::Let` in
/// `Checker::walk`: each leaves one declaration unreported and the assertion goes red.
#[test]
fn a_case_in_a_let_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, inBinding, inDestructure, inBody)

        type Flag
          = On
          | Off

        inBinding : Flag -> Flag
        inBinding flag =
          let
            x =
              case flag of
                On ->
                  Off
          in
          x

        inDestructure : Flag -> Flag
        inDestructure flag =
          let
            (x, y) =
              case flag of
                On ->
                  (Off, Off)
          in
          x

        inBody : Flag -> Flag
        inBody flag =
          let
            x = flag
          in
          case x of
            On ->
              Off
    "#};

    let found: Vec<String> = coverage_errors(source)
        .iter()
        .map(|error| {
            let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, .. } = error;
            value.to_string()
        })
        .collect();

    assert_eq!(
        found,
        vec![
            "inBinding".to_string(),
            "inDestructure".to_string(),
            "inBody".to_string()
        ]
    );
}

/// The bindings of a written instance are read: its `case` is uncovered, and the error is
/// found in the member the binding defines.
///
/// Mutation-checked by deleting the `values.extend(&instance.bindings)` line in
/// `exhaustiveness::check`: the instance's `case` goes unreported and the assertion goes red.
#[test]
fn a_written_instances_bindings_are_checked() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Flag
          = On
          | Off

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Flag where
          eq a b =
            case a of
              On ->
                True
    "#};

    let (value, _, missing) = one_uncovered_case(source);

    assert_eq!(value, "eq");
    assert_eq!(missing, vec!["Off".to_string()]);
}

/// The bindings a class writes for a derivation are read, in each of the five places one can
/// be written: `matched`, `differed` and `combine` of a derivation over two values, and
/// `atConstructor` and `combine` of one over a single value. A derived instance's own
/// generated bindings are not read a second time, so each is reported once.
///
/// Mutation-checked by deleting each element of the two `values.extend([..])` lists of
/// `exhaustiveness::check` in turn: that binding's source below reports nothing and its
/// assertion goes red.
#[test]
fn a_derivations_bindings_are_checked() {
    let pair = |binding: &str| {
        let matched = if binding == "matched" {
            "matched =\n      case True of\n        True ->\n          True"
        } else {
            "matched = True"
        };
        let differed = if binding == "differed" {
            "differed _ _ =\n      case True of\n        True ->\n          False"
        } else {
            "differed _ _ = False"
        };
        let combine = if binding == "combine" {
            "combine x y =\n      case x of\n        True ->\n          y"
        } else {
            "combine x y = y"
        };
        format!(
            "module Test exposing (..)\n\ntype Flag\n  = On\n  | Off\n\n\
             class Eq a where\n  eq : a -> a -> Bool\n\n  derived eq\n    {}\n    {}\n    {}\n\n\
             instance Eq Flag where\n  derived\n",
            matched, differed, combine
        )
    };
    let single = |binding: &str| {
        let at_constructor = if binding == "atConstructor" {
            "atConstructor p =\n      case True of\n        True ->\n          0"
        } else {
            "atConstructor p = 0"
        };
        let combine = if binding == "combine" {
            "combine x y =\n      case True of\n        True ->\n          x"
        } else {
            "combine x y = x"
        };
        format!(
            "module Test exposing (..)\n\ntype Flag\n  = On\n  | Off\n\n\
             class Hashable a where\n  hash : a -> Int\n\n  derived hash\n    {}\n    {}\n\n\
             instance Hashable Flag where\n  derived\n",
            at_constructor, combine
        )
    };

    let sources = [
        ("matched", pair("matched")),
        ("differed", pair("differed")),
        ("combine", pair("combine")),
        ("atConstructor", single("atConstructor")),
        ("combine", single("combine")),
    ];
    for (binding, source) in sources {
        let errors = coverage_errors(&source);
        assert_eq!(errors.len(), 1, "{}: {:?}", binding, errors);
        let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, missing, .. } =
            &errors[0];
        assert_eq!(value.to_string(), binding, "{}", source);
        assert_eq!(missing, &vec!["False".to_string()], "{}", binding);
    }
}

/// The unit pattern is a column of one shape: a `case` over `((), Flag)` that names `On`
/// alone misses `((), Off)`, and one that covers both is accepted.
///
/// Mutation-checked by having the `Shape::Unit` arm of `Checker::uncovered` return
/// `Err(Uninterpretable)`: the `case` is declined, the error is missing and the first
/// assertion goes red, and so does the second, which then reads a `case` it should accept
/// as one nothing covers.
#[test]
fn a_unit_pattern_is_read() {
    let uncovered = indoc::indoc! {r#"
        module Test exposing (Flag, f)

        type Flag
          = On
          | Off

        f : ((), Flag) -> Int
        f p =
          case p of
            ((), On) ->
              1
    "#};
    let (_, _, missing) = one_uncovered_case(uncovered);
    assert_eq!(missing, vec!["((), Off)".to_string()]);

    let covered = indoc::indoc! {r#"
        module Test exposing (Flag, f)

        type Flag
          = On
          | Off

        f : ((), Flag) -> Int
        f p =
          case p of
            ((), On) ->
              1

            ((), Off) ->
              2
    "#};
    assert_eq!(coverage_errors(covered), vec![]);
}

/// Errors come back in the order the declarations were written, not in the order of the
/// map they are held in or the order of their names. Six declarations written in no
/// alphabetical order leave a chance of matching by accident of one in 720 per run, where
/// two declarations left a coin flip.
///
/// Mutation-checked by replacing the sort key in `exhaustiveness::check` with a constant,
/// and then by keying it on the name alone: the order then differs from the source's and the
/// assertion goes red, in each of six runs.
#[test]
fn errors_come_back_in_the_order_the_declarations_were_written() {
    let mut source = String::from("module Test exposing (..)\n\ntype Flag\n  = On\n  | Off\n");
    let names = ["mu", "zeta", "beta", "omega", "alpha", "kappa"];
    for name in names {
        source.push_str(&format!(
            "\n{name} : Flag -> Flag\n{name} flag =\n  case flag of\n    On ->\n      Off\n"
        ));
    }

    let found: Vec<String> = coverage_errors(&source)
        .iter()
        .map(|error| {
            let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, .. } = error;
            value.to_string()
        })
        .collect();

    assert_eq!(found, names.map(String::from).to_vec());
}

// ── A declaration's clauses have to cover its parameters (`LANG-93`) ──────────

/// Everything the one coverage error of `source` says: its message, its notes, its label's
/// text and the range under it.
fn one_coverage_diagnostic(source: &str) -> (String, Vec<String>, String, Range<usize>) {
    let errors = coverage_errors(source);
    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    let labels = error.labels();
    let [label] = labels.as_slice() else {
        panic!("expected one label, got {:?}", labels);
    };
    assert!(label.primary);
    (
        error.message(),
        error.notes(),
        label.message.clone(),
        label.span.to_range(),
    )
}

/// What no clause matches in each error of `source`, in the order reported.
fn uncovered(source: &str) -> Vec<Vec<String>> {
    coverage_errors(source)
        .into_iter()
        .map(|error| {
            let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { missing, .. } = error;
            missing
        })
        .collect()
}

/// A declaration of one clause has to cover its type with its parameters alone. The error
/// speaks of the declaration and its clause, writes `Off` as the call that has no value,
/// and has its caret under the parameters of the head.
///
/// Mutation-checked by returning from `exhaustiveness::Checker::check_clauses` at its top:
/// there is no error to read.
#[test]
fn a_head_that_leaves_a_value_out_is_not_exhaustive() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, ignoreHead)
        type Flag = On | Off
        ignoreHead : Flag -> Flag
        ignoreHead On = Off
    "#};

    let (message, notes, label, range) = one_coverage_diagnostic(source);

    assert_eq!(
        message,
        "the only clause of `ignoreHead` does not cover every value it can be called with"
    );
    assert_eq!(
        notes,
        vec![
            "no clause matches: ignoreHead Off".to_string(),
            "add a clause for what is missing, or a clause that matches anything, like `ignoreHead _ = …`"
                .to_string(),
        ]
    );
    assert_eq!(label, "some values match no clause");
    assert_eq!(range, range_within(source, "ignoreHead On = Off", "On"));
}

/// Several clauses cover the type between them, and one error names every value they leave
/// out. Its caret runs from the first clause's parameters to the end of the last clause.
///
/// Mutation-checked by keeping only the first of `check_clauses`' branches (`Red` alone is
/// read, and `next Green` joins what is missing), and by giving the error the span of the
/// first branch alone (the range goes red).
#[test]
fn clauses_that_leave_a_value_out_are_not_exhaustive() {
    let source = indoc::indoc! {r#"
        module Test exposing (Light, next)
        type Light = Red | Amber | Green | Off
        next : Light -> Light
        next Red = Green
        next Green = Amber
    "#};

    let (message, notes, label, range) = one_coverage_diagnostic(source);

    assert_eq!(
        message,
        "the clauses of `next` do not cover every value it can be called with"
    );
    assert_eq!(notes[0], "no clause matches: next Amber, next Off");
    assert_eq!(label, "some values match no clause");
    assert_eq!(
        range,
        range_within(
            source,
            "Red = Green\nnext Green = Amber",
            "Red = Green\nnext Green = Amber"
        )
    );
}

/// Clauses whose patterns cover each parameter on its own can still leave a combination
/// out, which is written with an argument for each parameter, however many there are:
/// canonicalization packs more than three parameters into nested tuples, and none of that
/// shows. The clause that would match anything is suggested with as many wildcards.
///
/// Mutation-checked in `CaseBranch::clause_patterns` by dropping the last of the three
/// elements of a tuple of three in place of reading on into it: every width from three on
/// is declined and reports nothing.
#[test]
fn a_combination_no_clause_matches_is_written_as_a_call() {
    // The first and the last parameter are the ones named, so that the witness has to reach
    // the last one: `pick On _ On` and `pick Off _ Off`.
    let source = |parameters: usize| {
        let between = " _".repeat(parameters - 2);
        format!(
            "module Test exposing (Flag, pick)\ntype Flag = On | Off\npick : {}Flag\npick On{between} On = On\npick Off{between} Off = Off\n",
            "Flag -> ".repeat(parameters),
        )
    };

    for parameters in 2..=7 {
        let (_, notes, _, _) = one_coverage_diagnostic(&source(parameters));
        assert_eq!(
            notes,
            vec![
                format!(
                    "no clause matches: pick On{} Off",
                    " _".repeat(parameters - 2)
                ),
                format!(
                    "add a clause for what is missing, or a clause that matches anything, like `pick{} = …`",
                    " _".repeat(parameters)
                ),
            ]
        );
    }

    // One clause of two parameters is read as a whole too.
    assert_eq!(
        uncovered(indoc::indoc! {r#"
            module Test exposing (Flag, both)
            type Flag = On | Off
            both : Flag -> Flag -> Flag
            both x On = x
        "#}),
        vec![vec!["both _ Off".to_string()]]
    );
}

/// A head is accepted when its patterns cover its parameters, by whatever means: a
/// variable, a wildcard, a constructor with no siblings, a tuple, `()`, a record of
/// shorthand entries, every constructor in its own clause, or a last clause that takes the
/// rest. A declaration with no parameter has nothing to cover.
///
/// Mutation-checked by reading only the first clause of each declaration (`rest`, `each`
/// and `overlapping` are reported).
#[test]
fn a_head_that_covers_its_parameters_is_exhaustive() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, none)
        type Flag = On | Off
        type Pair = Pair Flag Flag
        none : Flag
        none = On
        variable : Flag -> Flag
        variable x = x
        wildcard : Flag -> Flag
        wildcard _ = On
        only : Pair -> Flag
        only (Pair a _) = a
        pair : (Flag, Flag) -> () -> Flag
        pair (a, _) () = a
        record : { on : Flag, off : Flag } -> Flag
        record { on } = on
        each : Flag -> Flag
        each On = Off
        each Off = On
        rest : Int -> Flag -> Flag
        rest 0 On = On
        rest _ _ = Off
        overlapping : Flag -> Flag -> Flag
        overlapping On _ = On
        overlapping _ On = On
        overlapping Off Off = Off
        unannotated On = Off
        unannotated Off = On
    "#};

    assert_eq!(coverage_errors(source), vec![]);
}

/// Every form of pattern is read in a head as it is in a `case`, and the missing value is
/// written as an argument is: a constructor with arguments of its own is parenthesised.
///
/// Mutation-checked by writing the witness's arguments with spaces between them and no
/// parentheses, in place of a `Witness::Constructor` (the nested one goes red), and by
/// returning from `check_clauses` at its top (all do).
#[test]
fn a_missing_argument_is_written_as_the_source_writes_one() {
    let with = |declarations: &str| {
        format!(
            "module Test exposing (..)\nimport Maybe exposing (Maybe(..))\ntype Flag = On | Off\n{}",
            declarations
        )
    };
    let cases = [
        ("f : Int -> Flag\nf 0 = On\nf 1 = Off\n", vec!["f _"]),
        ("f : Char -> Flag\nf 'a' = On\n", vec!["f _"]),
        (
            "f : Int -> Flag -> Flag\nf 0 On = On\nf _ Off = On\n",
            vec!["f _ On"],
        ),
        (
            "f : (Flag, Flag) -> Flag\nf (On, _) = On\nf (_, On) = On\n",
            vec!["f (Off, Off)"],
        ),
        (
            "f : { on : Flag } -> Flag\nf { on = On } = On\n",
            vec!["f { on = Off }"],
        ),
        (
            "f : Maybe Flag -> Flag -> Flag\nf Nothing _ = On\nf (Just On) _ = On\n",
            vec!["f (Just Off) _"],
        ),
        ("f : () -> Flag -> Flag\nf () On = On\n", vec!["f () Off"]),
    ];
    for (declarations, missing) in cases {
        assert_eq!(
            uncovered(&with(declarations)),
            vec![missing],
            "{}",
            declarations
        );
    }

    // A list, whose two constructors no program can name.
    let lists = |clauses: &str| {
        list_coverage(&format!(
            "module Test exposing ()\n\nf : List Int -> Int\n{}",
            clauses
        ))
    };
    let f = |missing: &str| vec![("f".to_string(), vec![missing.to_string()])];
    assert_eq!(lists("f [] = 0\n"), f("f (_ :: _)"));
    assert_eq!(lists("f (x :: _) = x\n"), f("f []"));
    assert_eq!(lists("f [] = 0\nf (x :: _) = x\n"), vec![]);
}

/// A function a `let` binds is a declaration of the same form and is held to the same rule,
/// whether it has one clause or several and however deep the `let`. The error names the
/// function and the declaration around it, and is that declaration's to the caller, which is
/// what drops it when the typer rejected the declaration.
///
/// Mutation-checked by walking a `let` binding's body in `Checker::walk` without checking its
/// clauses: every one is unreported.
#[test]
fn a_function_a_let_binds_has_to_cover_its_parameters() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, f)

        type Flag = On | Off

        f : Flag -> Flag
        f flag =
          let
            one On = Off

            several On On = Off
            several Off _ = On

            fine On = Off
            fine Off = On

            outer x =
              let
                inner Off = x
              in
              inner x
          in
          one (several flag (fine (outer flag)))
    "#};

    let errors = coverage_errors(source);
    let said: Vec<(String, String)> = errors
        .iter()
        .map(|error| (error.message(), error.notes()[0].clone()))
        .collect();
    let expected = [
        (
            "the only clause of `one`, bound in `f`, does not cover every value it can be called with",
            "no clause matches: one Off",
        ),
        (
            "the clauses of `several`, bound in `f`, do not cover every value it can be called with",
            "no clause matches: several On Off",
        ),
        (
            "the only clause of `inner`, bound in `f`, does not cover every value it can be called with",
            "no clause matches: inner On",
        ),
    ]
    .map(|(message, note)| (message.to_string(), note.to_string()));
    assert_eq!(said, expected.to_vec());

    for error in &errors {
        let zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { value, .. } = error;
        assert_eq!(value.as_str(), "f");
    }
}

/// The binding of a member in an instance is held to the rule, and its error names the
/// member and the instance. An instance binds a member once, so the way out is a `case` in
/// the body and not a second clause.
///
/// Mutation-checked by passing `Owner::Module` for an instance's bindings in
/// `exhaustiveness::check`: the instance is not named and a second clause is suggested.
#[test]
fn an_instances_binding_has_to_cover_its_parameters() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        type Box a = Box a | Empty
        class Eq a where
          eq : a -> a -> Bool
        instance Eq Flag where
          eq _ On = True
        instance Eq a => Eq (Box a) where
          eq (Box x) (Box y) = eq x y
    "#};

    let errors = coverage_errors(source);
    let said: Vec<(String, Vec<String>)> = errors
        .iter()
        .map(|error| (error.message(), error.notes()))
        .collect();

    let message = "the only clause of `eq` does not cover every value it can be called with";
    let way_out = "`eq` has one clause here, so name what it is given and match on it with a `case` in the body";
    let expected = [
        ("Eq Flag", "eq _ Off"),
        ("Eq a => Eq (Box a)", "eq Empty _"),
    ]
    .map(|(instance, missing)| {
        (
            message.to_string(),
            vec![
                format!("in the binding of `eq` in the instance `{}`", instance),
                format!("no clause matches: {}", missing),
                way_out.to_string(),
            ],
        )
    });
    assert_eq!(said, expected.to_vec());
}

/// The binding of a derivation is held to the rule where it is written, and its error names
/// the member the derivation is for. An instance derived from it, whose members are
/// generated out of that binding and hold its patterns, reports nothing of its own.
///
/// Mutation-checked by reading the bindings of a `derived` instance in
/// `exhaustiveness::check` too, and by passing `Owner::Module` for a derivation's.
#[test]
fn a_derivations_binding_has_to_cover_its_parameters() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        type Pair = Pair Flag Flag
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine True y = y
        instance Eq Flag where
          derived
        instance Eq Pair where
          derived
    "#};

    let (message, notes, _, range) = one_coverage_diagnostic(source);

    assert_eq!(
        message,
        "the only clause of `combine` does not cover every value it can be called with"
    );
    assert_eq!(
        notes,
        vec![
            "in the binding `combine` of the derivation of `eq`".to_string(),
            "no clause matches: combine False _".to_string(),
            "`combine` has one clause here, so name what it is given and match on it with a `case` in the body"
                .to_string(),
        ]
    );
    assert_eq!(range, range_within(source, "combine True y = y", "True y"));
}

/// A `case` the source wrote in a clause's body is held to the rule, once, beside the
/// clauses' own error and after it. A `case` that is the whole body of a one-clause
/// declaration is not taken for that declaration's clauses.
///
/// Mutation-checked by making `walk` not descend into a clause `case`'s branches (the
/// `case` of `pick` is unreported), by removing `check_case`'s `of_clause` early return (the
/// clauses are reported a second time, as a `case`), and by having `check_clauses` read any
/// `case` body as clauses (`flip`'s own head is declined).
#[test]
fn a_case_in_a_clauses_body_is_checked_once() {
    use zelkova_compiler::exhaustiveness::{Error::NonExhaustiveMatch, Position};

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        pick : Flag -> Flag -> Flag
        pick On y =
          case y of
            On -> On
        pick Off On = On
        flip : Flag -> Flag -> Flag
        flip On y =
          case y of
            Off -> On
    "#};

    let found: Vec<(String, bool, Vec<String>)> = coverage_errors(source)
        .into_iter()
        .map(|error| {
            let NonExhaustiveMatch {
                value,
                position,
                missing,
                ..
            } = error;
            (value.to_string(), position == Position::Case, missing)
        })
        .collect();

    assert_eq!(
        found,
        vec![
            ("pick".to_string(), false, vec!["pick Off Off".to_string()]),
            ("pick".to_string(), true, vec!["Off".to_string()]),
            ("flip".to_string(), false, vec!["flip Off _".to_string()]),
            ("flip".to_string(), true, vec!["On".to_string()]),
        ]
    );
}

/// The clauses of a declaration another error is about are left to that error: one the typer
/// rejected, one with a constructor that did not resolve in a head, and one with a clause
/// that did not parse, whose absence is not a value left out.
///
/// Mutation-checked by dropping the `rejected` filter in `check_module_recovering`
/// (`Nothing` is reported beside the type error), and by having `pattern_is_readable` accept
/// a `PatternKind::Hole` while `Cell::shape` reads one as a literal (the second source is).
#[test]
fn clauses_another_error_is_about_are_not_a_second_error() {
    let sources = [
        "f : Flag -> Flag\nf (Just x) = x\n",
        "f : Flag -> Flag\nf Nope = On\n",
        "f : Flag -> Flag\nf On = On\nf Off = = On\n",
    ];
    for declarations in sources {
        let source = format!(
            "module Test exposing (..)\nimport Maybe exposing (Maybe(..))\ntype Flag = On | Off\n{}",
            declarations
        );
        let file = codespan_reporting::files::SimpleFile::new("Test.zel".to_string(), source);
        let parsed = zelkova_syntax::parser::parse_recovering(&file);
        let module = parsed.module.expect("the header parses");
        let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
        let zelkova_compiler::dependencies::Outcome::Module(_, errors) =
            zelkova_compiler::check_module_recovering(&test_package(), &interfaces, &module)
        else {
            panic!("the module should come back");
        };

        assert!(
            !parsed.failures.is_empty() || !errors.is_empty(),
            "{}",
            declarations
        );
        assert!(
            !errors
                .iter()
                .any(|error| matches!(error, CompilationError::Exhaustiveness(..))),
            "{}: {:?}",
            declarations,
            errors
        );
    }
}

// ── `let … in` ────────────────────────────────────────────────────────────────
//
// A `let` group is solved before the body is annotated and generalised over every
// variable nothing outside it can still decide (`typer/annotate.rs`, `generalise`).

/// The generalisation question itself: a `let`-bound identity used at `Int` and at `Char`
/// in one body checks, because each use is at a fresh instance of `a -> a`.
///
/// Mutation-checked by making `generalise` quantify over nothing: both uses then share
/// one variable, `Int` meets `Char`, and the declaration is rejected.
#[test]
fn a_let_bound_identity_is_used_at_two_types() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> (Int, Char)
        f n =
          let
            identity x =
              x
          in
          (identity n, identity 'c')
    "#});

    assert!(
        matches!(solved.get(&Name::new("f")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("f"))
    );
}

/// A binding whose type shares a variable with a parameter of the enclosing function is
/// not generalised over it: `y` is `x`, so its two uses decide one type, and `Char`
/// against `Int` is an error.
///
/// Mutation-checked by making `Types::shared_variables` return no variable: `y` is then
/// generalised over `x`'s type, each use gets its own, and the module checks.
#[test]
fn a_let_binding_is_not_generalised_over_a_parameter_s_type() {
    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        f x =
          let
            y = x

            a =
              case y of
                'c' -> 1
                _ -> 2

            b =
              case y of
                1 -> 1
                _ -> 2
          in
          a
    "#});

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error
    );
}

/// A variable a class is required of is not generalised: the constraint is never inferred,
/// and the use of the binding decides the type the class is required of.
///
/// Mutation-checked by dropping the obligations from `generalise`'s `undecided`: `same` is
/// then generalised over its argument type, the obligation stays on a variable nothing
/// decides, and the declaration is rejected.
#[test]
fn a_let_binding_s_class_variable_is_decided_by_its_use() {
    let source = with_eq(indoc::indoc! {r#"
        f : Colour -> Bool
        f c =
          let
            same x y =
              eq x y
          in
          same c Red
    "#});

    assert!(run(&source).is_ok(), "{:?}", run(&source).err());
}

/// A variable a field constraint waits on is not generalised: `get`'s record type is
/// decided by its use on `{ x = 1 }`, inside the declaration that wrote the constraint,
/// as *A use does not decide a record's type* allows.
///
/// Mutation-checked by dropping the field constraints from `generalise`'s `undecided`:
/// `get` is then generalised over its record type, the use decides a copy, and the
/// constraint, waiting on the original, is never decided.
#[test]
fn a_let_binding_s_field_constraint_is_decided_by_its_use() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        f : Int
        f =
          let
            get r =
              r.x
          in
          get { x = 1 }
    "#});

    assert!(
        matches!(solved.get(&Name::new("f")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("f"))
    );
}

/// A `let` that binds a name an enclosing scope binds ends with the `let`, and the outer
/// binder is in scope again: the second `n` is the `Int` parameter, not the `Char` the
/// `let` bound.
///
/// Mutation-checked by dropping the `restore_binder` loop in `annotate`'s `Let` arm: the
/// second `n` is then the `let`'s `Char`, and the annotation rejects it.
#[test]
fn a_let_shadowing_an_outer_name_restores_it_when_the_let_ends() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        g : Int -> Char -> (Char, Int)
        g n c =
          (let n = c in n, n)
    "#});

    assert!(
        matches!(solved.get(&Name::new("g")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("g"))
    );
}

/// The parameter of a `let`-bound function ends with that function's body: after the
/// binding, `n` is the enclosing function's `Int` again, not `h`'s `Char`.
///
/// Mutation-checked by dropping the `restore_binder` in `annotate`'s `Fun` arm: the body's
/// `n` then reads `h`'s parameter, and `Char` meets the annotation's `Int`.
#[test]
fn a_let_bound_function_s_parameter_ends_with_its_body() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> Int
        f n =
          let
            h n =
              case n of
                'c' -> 1
                _ -> 2
          in
          n
    "#});

    assert!(
        matches!(solved.get(&Name::new("f")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("f"))
    );
}

/// A destructuring binding binds each variable of its pattern at the type its position
/// carries.
///
/// Mutation-checked by giving every variable's `Case` in `translate_let` the first
/// variable as its body: `b` is then the `Int`, and the annotation rejects it.
#[test]
fn a_destructuring_let_binds_each_variable_at_its_position_s_type() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        f : (Int, Char) -> Char
        f p =
          let
            (a, b) = p
          in
          b
    "#});

    assert!(
        matches!(solved.get(&Name::new("f")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("f"))
    );
}

/// A destructuring pattern that binds no variable is held to its value's type all the same,
/// and the error points at the pattern: a tuple, a unit, a constructor, one in a `let`
/// inside a `let`, and one inside an instance's member.
///
/// Mutation-checked by dropping the `matches.is_empty()` arm of `translate_let`: every
/// module here then checks.
#[test]
fn a_let_pattern_with_no_variable_must_have_its_value_s_type() {
    for (source, pattern) in [
        (
            indoc::indoc! {r#"
                module Test exposing (..)

                f : Int -> Int
                f n =
                  let
                    (_, _) = n
                  in
                  n
            "#},
            "(_, _)",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing (..)

                f : Int -> Int
                f n =
                  let
                    () = 4
                  in
                  n
            "#},
            "()",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing (..)

                type Box
                  = Box Int

                make : Int -> Int
                make n =
                  n

                f : Int -> Int
                f n =
                  let
                    Box _ = make n
                  in
                  n
            "#},
            "Box _",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing (..)

                f : Int -> Int
                f n =
                  let
                    a =
                      let
                        (_, _, _) = (n, n)
                      in
                      n
                  in
                  a
            "#},
            "(_, _, _)",
        ),
        (
            indoc::indoc! {r#"
                module Test exposing (..)

                class Sized a where
                  size : a -> Int

                instance Sized Int where
                  size n =
                    let
                      (_, _) = n
                    in
                    n
            "#},
            "(_, _)",
        ),
    ] {
        let error = one_type_error(source);

        assert!(
            ranges(&error.labels()).contains(&range_of(source, pattern)),
            "{}: {:?}",
            pattern,
            error
        );
    }
}

/// A record pattern that binds no variable asks its value for its fields.
///
/// Mutation-checked by dropping the `matches.is_empty()` arm of `translate_let`: the module
/// then checks.
#[test]
fn a_let_record_pattern_with_no_variable_needs_a_record() {
    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> Int
        f n =
          let
            { x = _ } = n
          in
          n
    "#});

    assert!(
        matches!(error.kind, typer::ErrorKind::NotARecord { .. }),
        "{:?}",
        error
    );
}

/// A pattern with no variable that has its value's type is accepted.
///
/// Mutation-checked by giving the match of a pattern with no variable a `()` for its
/// scrutinee in `translate_let`: the tuple is then rejected.
#[test]
fn a_let_pattern_with_no_variable_of_its_value_s_type_is_accepted() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing (..)

        type Box a
          = Box a

        f : Int -> Int
        f n =
          let
            _ = n
            (_, _) = (n, 'c')
            () = ()
            Box _ = Box 'c'
            { x = _ } = { x = n }
          in
          n
    "#});

    assert!(
        matches!(solved.get(&Name::new("f")), Some(Solved::Typed { .. })),
        "{:?}",
        solved.get(&Name::new("f"))
    );
}

/// A `let` binding's annotation is what its value is held to, and the error says so: the
/// secondary label is the annotation.
///
/// Mutation-checked by giving an annotated binding a fresh variable as its binder in
/// `annotate_let`: the module then checks.
#[test]
fn a_let_annotation_its_value_contradicts_is_an_error_at_the_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> Int
        f n =
          let
            c : Char
            c = n
          in
          1
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error
    );
    assert!(
        ranges(&error.labels()).contains(&range_of(source, "c : Char")),
        "{:?}",
        error.labels()
    );
}

// ── A type variable in a `let` annotation ────────────────────────────────────

/// A variable no enclosing annotation writes is the binding's own: the binding is used at
/// two types.
///
/// Mutation-checked by leaving `own` empty in `translate_let`: the two uses then share one
/// rigid variable and the module is rejected.
#[test]
fn an_annotated_let_binding_is_used_at_two_types() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> Char -> (Int, Char)
        f n c =
          let
            same : a -> a
            same x =
              x
          in
          (same n, same c)
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A variable an enclosing annotation writes is that one, not the binding's own: `y` has
/// the type of `x`, and a use of `g` cannot choose another type for it.
///
/// Mutation-checked by translating each annotation from an empty map in
/// `value_to_term_and_annotation`: `y`'s `a` is then its own and `y = x` is an error.
#[test]
fn a_variable_of_the_enclosing_annotation_is_that_variable_in_a_let() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : a -> (a, a)
        f x =
          let
            y : a
            y = x

            g : a -> a
            g z = z
          in
          (y, g x)
    "#};
    assert!(run(source).is_ok(), "{:?}", run(source).err());

    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : a -> Int
        f x =
          let
            g : a -> a
            g z = z
          in
          g 1
    "#};
    let error = one_type_error(source);
    assert!(
        matches!(&error.kind, typer::ErrorKind::RigidVariable { variable, .. } if variable == "a"),
        "{:?}",
        error
    );
}

/// An inner annotation sees the variables of an outer `let` binding's annotation, the
/// binding's own included, and the enclosing declaration needs no annotation for that.
///
/// Mutation-checked by translating a `let` binding's body with `enclosing` in place of
/// `var_map` in `value_to_term_and_annotation`: the inner `b` is then another variable
/// and `inner = y` is an error.
#[test]
fn an_inner_let_annotation_sees_an_outer_binding_s_own_variable() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f n c =
          let
            outer : b -> b
            outer y =
              let
                inner : b
                inner = y
              in
              inner
          in
          (outer n, outer c)
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A variable of the binding's own cannot be the type of something around the binding: a
/// parameter of the declaration here, annotated or not. The error names the variable as
/// written and points at the annotation.
///
/// Mutation-checked by returning early from `Types::check_let_variables`, which turns
/// the test red, and by dropping each of its calls after a whole declaration is solved,
/// which the last two sources turn red. The fourth source alone turns red without the
/// call in `generalise`: its error is then `RigidVariable`.
#[test]
fn a_let_annotation_s_own_variable_may_not_reach_the_enclosing_scope() {
    for (annotation, source) in [
        (
            "g : a -> a",
            indoc::indoc! {r#"
            module Test exposing ()

            f x =
              let
                g : a -> a
                g y = x
              in
              g 1
        "#},
        ),
        (
            "k : a",
            indoc::indoc! {r#"
            module Test exposing ()

            f : Int -> Int
            f x =
              let
                g : a -> Int
                g y = 1

                h z =
                  let
                    k : a
                    k = z
                  in
                  k
              in
              g x
        "#},
        ),
        (
            "g : a",
            indoc::indoc! {r#"
            module Test exposing ()

            f x =
              let
                g : a
                g = x
              in
              g
        "#},
        ),
        // What escapes is a parameter of an annotated declaration. The check after the
        // group names the escape; the declaration's own would say `a` is not `Int`.
        (
            "g : a -> a",
            indoc::indoc! {r#"
            module Test exposing ()

            f : Int -> Int
            f x =
              let
                g : a -> a
                g y = x
              in
              g 1
        "#},
        ),
        // Only the field read, after every equation, connects `a` to `r`.
        (
            "g : a -> a",
            indoc::indoc! {r#"
            module Test exposing ()

            take : { v : b } -> b
            take p = p.v

            f r =
              let
                g : a -> a
                g y = r.v
              in
              (g 1, take r)
        "#},
        ),
        // The same, under a declaration that has an annotation.
        (
            "g : a -> a",
            indoc::indoc! {r#"
            module Test exposing ()

            take : { v : b } -> b
            take p = p.v

            f : Int -> Int
            f n =
              let
                k r =
                  let
                    g : a -> a
                    g y = r.v
                  in
                  (g 1, take r)
              in
              n
        "#},
        ),
    ] {
        let errors = type_errors(source);
        let error = &errors[0];
        assert!(
            matches!(&error.kind, typer::ErrorKind::LetVariableEscapes { variable, .. } if variable == "a"),
            "{}\n{:?}",
            source,
            errors
        );
        assert!(
            ranges(&error.labels()).contains(&range_of(source, annotation)),
            "{}\n{:?}",
            source,
            error.labels()
        );
    }
}

/// A name that did not resolve could have resolved to a binding that works at any type,
/// so the binding it is the value of does not make a variable escape: the missing name is
/// the one error.
///
/// Mutation-checked by dropping `of_holes` from the filter in `check_let_variables`, and
/// by not extending `Types::holes` in `generalise`: either way a type error joins the
/// canonical one.
#[test]
fn a_name_that_did_not_resolve_makes_no_variable_escape() {
    for value in ["missing", "missing x"] {
        let source = indoc::formatdoc! {r#"
            module Test exposing ()

            f x =
              let
                m = {value}

                g : a -> a
                g y = m
              in
              x
        "#};
        let interfaces = HashMap::from([basics_interface(), char_interface()]);
        let outcome = check_module_recovering(&test_package(), &interfaces, &parse_source(&source));
        let Outcome::Module(_, errors) = outcome else {
            panic!("expected a module");
        };

        assert!(
            matches!(errors.as_slice(), [CompilationError::Canonical(errors, _)] if errors.len() == 1),
            "{}\n{:?}",
            source,
            errors
        );
    }
}

/// An instance's head writes a variable a reader can see, so the note on an escape inside
/// a binding of the instance says a head is not an annotation. It does not say what the
/// annotation of a declaration must do, which is not what went wrong.
///
/// Mutation-checked by giving `Within::Binding` the empty `head`, and by dropping the
/// `LetVariableEscapes` test ahead of the rule's note in `notes`.
#[test]
fn an_escape_in_an_instance_says_its_head_is_not_an_annotation() {
    let source = with_eq(indoc::indoc! {r#"
        type Wrap a = Wrap a

        instance Eq a => Eq (Wrap a) where
          eq (Wrap x) r =
            let
              z : a
              z = x
            in
            True
    "#});
    let error = one_type_error(&source);
    let notes = error.notes();

    assert!(
        matches!(error.kind, typer::ErrorKind::LetVariableEscapes { .. }),
        "{:?}",
        error
    );
    assert!(
        notes
            .iter()
            .any(|note| note.ends_with("an instance's head is not an annotation")),
        "{:?}",
        notes
    );
    assert!(
        !notes
            .iter()
            .any(|note| note.contains("a declaration's body")),
        "{:?}",
        notes
    );
}

/// An annotation more general than its body is an error at the annotation.
///
/// Mutation-checked by skipping `make_rigid` for a `let` binding's annotation in
/// `value_to_term_and_annotation`: `a` is then solved to `Int`.
#[test]
fn a_let_annotation_more_general_than_its_body_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        f : Int
        f =
          let
            g : a -> a
            g x = 1
          in
          g 2
    "#};
    let error = one_type_error(source);

    assert!(
        matches!(&error.kind, typer::ErrorKind::RigidVariable { variable, .. } if variable == "a"),
        "{:?}",
        error
    );
    assert!(
        ranges(&error.labels()).contains(&range_of(source, "g : a -> a")),
        "{:?}",
        error.labels()
    );
}

/// An annotated binding is used at any type by its own body and by the bindings it is in a
/// cycle with, as an annotated declaration is.
///
/// Mutation-checked by having `inference_order` return its group whole: `h` then takes
/// `g`'s rigid `a`, and `g`'s variable reaches it. Neutralised also by adding an annotated
/// binder with no quantified variable in `add_annotated_binder`.
#[test]
fn an_annotated_let_binding_is_polymorphic_within_its_cycle() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        f : Int -> Int
        f n =
          let
            g : Flag -> a -> a
            g flag x =
              case flag of
                On -> x
                Off -> h (g On x) (g On n)

            h y m =
              case g On m of
                1 -> y
                _ -> g Off y
          in
          h (g On n) n
    "#};

    assert!(run(source).is_ok(), "{:?}", run(source).err());
}

/// A class required of a variable of the binding's own has nowhere to be written.
///
/// Mutation-checked by dropping the `LetVariableConstrained` arm in `discharge`: the error
/// is then `UndeterminedConstraint`.
#[test]
fn a_class_required_of_a_let_annotation_s_own_variable_is_an_error() {
    let source = with_eq(indoc::indoc! {r#"
        f : Colour -> Bool
        f c =
          let
            same : a -> Bool
            same x =
              eq x x
          in
          same c
    "#});
    let error = one_type_error(&source);

    assert!(
        matches!(&error.kind, typer::ErrorKind::LetVariableConstrained { variable, .. } if variable == "a"),
        "{:?}",
        error
    );
}

/// A constraint on the declaration's variable answers for a `let` binding annotated with
/// that variable.
///
/// Mutation-checked as `a_variable_of_the_enclosing_annotation_is_that_variable_in_a_let`
/// is: `b`'s `a` is then its own, and `eq` is required of it.
#[test]
fn a_declaration_s_constraint_holds_of_its_variable_inside_a_let() {
    let source = with_eq(indoc::indoc! {r#"
        f : Eq a => a -> Bool
        f v =
          let
            same : a -> Bool
            same x =
              eq x v
          in
          same v
    "#});

    assert!(run(&source).is_ok(), "{:?}", run(&source).err());
}

/// A field read from a variable of the binding's own says so, and not that the
/// declaration's annotation could supply the record type.
///
/// Mutation-checked by dropping the `is_rigid` arm in `unknown`: the supplier is `Body`.
#[test]
fn a_field_read_from_a_let_annotation_s_variable_names_that_annotation() {
    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing (..)

        f : Int
        f =
          let
            get : a -> Int
            get r = r.x
          in
          1
    "#});

    assert!(
        matches!(
            error.kind,
            typer::ErrorKind::RecordTypeUnknown {
                supplier: typer::Supplier::LetAnnotationVariable,
                ..
            }
        ),
        "{:?}",
        error
    );
}

// ── A binding with fewer parameters than its annotation has arrows ────────────

/// `apply : Flag -> Flag -> Flag` written `apply a = swap a` is a function of one
/// parameter whose body is itself a function, and it has the annotated type.
///
/// Mutation-checked by restoring the exact-count test in canonicalization's
/// `value_declaration`: `apply a` is rejected there and `solved` panics.
#[test]
fn a_binding_with_fewer_parameters_than_arrows_has_the_annotated_type() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On
        swap : Flag -> Flag -> Flag
        swap a b = b
        apply : Flag -> Flag -> Flag
        apply a = swap a
    "#};
    let solved = solved(source);
    assert_eq!(
        format!("{}", typed_declaration(&solved, "apply").tpe),
        "Flag -> Flag -> Flag"
    );
}

/// The body of such a binding is still held to what the arrows leave over.
///
/// Mutation-checked the same way: the declaration is rejected in canonicalization,
/// which `type_errors` insists is not a type error, so it panics.
#[test]
fn a_binding_with_fewer_parameters_than_arrows_has_its_body_checked_against_the_rest() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On
        swap : Flag -> Flag -> Flag
        swap a b = b
        apply : Flag -> Flag -> Flag
        apply a = a
    "#};
    let error = one_type_error(source);
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "`apply a = a` produces a Flag where a Flag -> Flag is owed, got {:?}",
        error
    );
}

/// An operator named in parentheses has the type of the function it is bound to: a
/// declaration annotated with that type checks, and one annotated with another is a type
/// error.
///
/// Mutation-checked by making the canonical `Operator` arm yield `ExpressionKind::Hole`:
/// the first half stops checking and goes red. The mismatch half goes red with the
/// grammar alternative removed, which leaves the module unparseable.
#[test]
fn an_operator_in_parentheses_has_its_functions_type() {
    let declarations = |annotation: &str| {
        format!(
            indoc::indoc! {r#"
                module Test exposing (..)

                add : Int -> Int -> Int
                add a _ =
                  a

                infix left 6 (+) = add

                plus : {}
                plus = (+)
            "#},
            annotation
        )
    };

    assert!(
        run(&declarations("Int -> Int -> Int")).is_ok(),
        "{:?}",
        run(&declarations("Int -> Int -> Int")).err()
    );

    let source = declarations("Int -> Bool");
    let error = one_type_error(&source);
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error
    );
}

/// `LANG-22`: an operator's right operand may be a negation or an `if`, and each is
/// checked as the expression it is. `a - -b` is `sub a (negate b)`, so `b` has to be an
/// `Int`; `1 + if d then c else 3` has the `if`'s type as its right operand's, so its
/// condition has to be a `Bool`. A negation applies `Basics.negate`, so these sources
/// are checked against `std/core`'s own `Basics`.
///
/// Mutation-checked twice: turning both of `InfixExpr`'s right-operand repetitions back
/// into `AppExpr` (one alone is a LALRPOP error, a build failure) makes the negation
/// sources parse errors, and deleting its `TailExpr` alternative does the same for the
/// `if` ones. `parse_source` reports a parse error as a panic (red).
#[test]
fn a_negation_and_an_if_as_right_operands_are_checked_as_such() {
    let declarations = |signature: &str, body: &str| {
        format!(
            indoc::indoc! {r#"
                module Test exposing (..)

                sub : Int -> Int -> Int
                sub a _ =
                  a

                infix left 6 (-) = sub

                add : Int -> Int -> Int
                add a _ =
                  a

                infix left 6 (+) = add

                f : {}
                f a b =
                  {}
            "#},
            signature, body
        )
    };

    for body in ["a - -b", "a + -b"] {
        let source = declarations("Int -> Int -> Int", body);
        assert!(
            run_with_core(&source).is_ok(),
            "{}: {:?}",
            body,
            run_with_core(&source).err()
        );
    }

    let source = declarations("Int -> Bool -> Int", "1 + if b then a else 3");
    assert!(
        run_with_core(&source).is_ok(),
        "{:?}",
        run_with_core(&source).err()
    );

    let source = declarations("Int -> Float -> Int", "a - -b");
    let error = one_core_type_error(&source);
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error
    );

    let source = declarations("Int -> Int -> Int", "1 + if b then a else 3");
    let error = one_core_type_error(&source);
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "{:?}",
        error
    );
}

// ── LANG-44: a list literal's type ───────────────────────────────────────────

/// The scalars' interfaces and `std/core`'s `List`, which a list literal is read against.
fn interfaces_with_list() -> HashMap<Name, zelkova_compiler::Interface> {
    HashMap::from([basics_interface(), char_interface(), list_interface()])
}

/// What the typer solved for `source`, checked against [`interfaces_with_list`].
fn solved_with_list(source: &str) -> HashMap<Name, Solved> {
    let interfaces = interfaces_with_list();
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    typer::type_check(&canonical, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to type check, got {:?}", errors))
}

/// A literal is a `List` of its elements' type, inferred with no annotation, and `[]` is
/// a `List` of any type: one `[]` is used at two element types below.
///
/// `List`'s constructors are exposed by no module, so the typer finds them in the whole
/// declaration `List`'s interface carries beside its opaque entry.
///
/// Mutation-checked by reading `interface.unions` in place of `declared_unions()` in
/// `Translation::of`: no constructor of `List` is known, every declaration here is left
/// unchecked and `typed_declaration` panics.
#[test]
fn a_list_literal_has_the_type_of_its_elements() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        ints = [1, 2, 3]

        nested = [['a'], []]

        empty = []
    "#};
    let solved = solved_with_list(source);

    assert_eq!(
        format!("{}", typed_declaration(&solved, "ints").tpe),
        "List Int"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "nested").tpe),
        "List (List Char)"
    );
    let empty = format!("{}", typed_declaration(&solved, "empty").tpe);
    assert!(
        empty.starts_with("List ") && !empty.contains("Int") && !empty.contains("Char"),
        "`[]` should be a list of any type, got {}",
        empty
    );
}

/// A list holds one type, so `[1, 'a']` is a type error, blamed on the element that
/// disagrees with the one before it, and neither label names an application (`ERR-34`).
///
/// Mutation-checked by reading `interface.unions` in place of `declared_unions()` in
/// `Translation::of`: the declaration is left unchecked and the module type checks. And,
/// for the wording, by making `walk`'s `Apply` arm in `typer/constraint.rs` ignore `form`
/// and always choose `Reason::Application`: the secondary label reads "expected because of
/// this application" and the assertions on it go red.
#[test]
fn a_list_of_two_types_is_a_type_error_at_the_element() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        mixed = [1, 'a']
    "#};
    let parsed = parse_source(source);
    let errors = match check_module(&test_package(), &interfaces_with_list(), &parsed) {
        Ok(_) => panic!("expected a type error, but the module checked"),
        Err(CompilationError::Type(errors, _)) => errors,
        Err(other) => panic!("expected a type error, got {:?}", other),
    };
    let [error] = errors.as_slice() else {
        panic!("expected one type error, got {:?}", errors);
    };

    assert_eq!(error.message(), "cannot match `Int` with `Char`");
    let labels = error.labels();
    assert_eq!(labels[0].span.to_range(), range_of(source, "'a'"));
    assert!(labels[0].primary, "the disagreeing element is the error");

    // Neither label speaks of an application, which the source never wrote (`ERR-34`):
    // the secondary one, under the `1` that fixed the element type, says why.
    let [_, why] = labels.as_slice() else {
        panic!("expected two labels, got {:?}", labels);
    };
    assert_eq!(why.span.to_range(), range_of(source, "1"));
    assert!(!why.primary);
    assert_eq!(
        why.message,
        "expected because of the other elements of this list"
    );
    for label in &labels {
        assert!(
            !label.message.contains("application"),
            "{:?} speaks of an application",
            label
        );
    }
}

/// An element that is not itself a literal is blamed as the literal's own element, not
/// the whole list: `[1, flag, 3]` underlines `flag`, and so does `[[1], [flag]]`.
///
/// Mutation-checked by giving the `Cons` of an element the literal's span in
/// `list_literal`: the caret covers the whole list and the span assertion goes red. And by
/// making `walk`'s `Apply` arm in `typer/constraint.rs` ignore `form` and always choose
/// `Reason::Application`: the primary label reads "the expression being applied" and the
/// message assertions go red (`ERR-34`).
#[test]
fn a_non_literal_element_that_disagrees_is_blamed_not_the_whole_list() {
    for (literal, element) in [("[1, flag, 3]", "flag"), ("[[1], [flag]]", "flag")] {
        let source = format!(
            "module Test exposing ()\n\nflag : Bool\nflag = True\n\nmixed = {}\n",
            literal
        );
        let parsed = parse_source(&source);
        let errors = match check_module(&test_package(), &interfaces_with_list(), &parsed) {
            Ok(_) => panic!("expected a type error for `{}`", literal),
            Err(CompilationError::Type(errors, _)) => errors,
            Err(other) => panic!("expected a type error, got {:?}", other),
        };
        let [error] = errors.as_slice() else {
            panic!(
                "expected one type error for `{}`, got {:?}",
                literal, errors
            );
        };

        let labels = error.labels();
        // A literal is not an application, and its labels do not speak of one
        // (`ERR-34`): the caret is under the element, which is "this element", and the
        // other label says what required its type.
        assert_eq!(labels[0].message, "this element", "{}", literal);
        for label in &labels {
            assert!(
                !label.message.contains("application"),
                "{}: {:?} speaks of an application",
                literal,
                label
            );
        }
        assert!(
            labels.iter().any(|label| !label.primary
                && label.message == "expected because of the other elements of this list"),
            "{}: {:?}",
            literal,
            labels
        );
        let primary: Vec<_> = labels.iter().filter(|label| label.primary).collect();
        assert_eq!(primary.len(), 1, "{}: {:?}", literal, labels);
        assert_eq!(
            primary[0].span.to_range(),
            range_within(&source, literal, element),
            "{}: the element is the error",
            literal
        );
    }
}

/// The reason a list literal's elements carry is the literal's alone: an application the
/// source did write, one that has a literal for its argument, keeps the application's
/// wording. `f [1]` with `f : Int -> Int` is rejected, and the label that says why `Int` was
/// expected is under `f` and speaks of an application.
///
/// Mutation-checked by making the canonical `Apply` that `Expression::from_parser` builds
/// for a written application `ApplyForm::ListElement`: the secondary label reads "expected
/// because of the other elements of this list" and the assertion goes red.
#[test]
fn an_application_with_a_list_argument_keeps_the_applications_wording() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Int -> Int
        f n = n

        bad = f [1]
    "#};
    let errors = check_with_list(source).expect_err("expected a type error");
    let [error] = errors.as_slice() else {
        panic!("expected one type error, got {:?}", errors);
    };

    let labels = error.labels();
    let [_, why] = labels.as_slice() else {
        panic!("expected two labels, got {:?}", labels);
    };
    assert!(!why.primary);
    assert_eq!(why.span.to_range(), range_within(source, "f [1]", "f"));
    assert_eq!(why.message, "expected because of this application");
}

/// A list literal that disagrees with its *context* as a whole keeps the note of the
/// constraint that says so, and is given no rule note of its own (`ERR-34`). `bad : Int` /
/// `bad = [1]` says a declaration's body must have the type its annotation declares; `f [1]`
/// and `[1, 2] 3` say nothing of the elements of a list. Nor does `bad : List Char` /
/// `bad = [flag]`, whose one element disagrees with the annotation and with no other element.
///
/// Mutation-checked by giving `Reason::ListElement` the note "every element of a list must
/// have the same type" in `Reason::note`: `[flag]` reads that note in place of the
/// annotation's. The same note on `Reason::Literal` turns the literal's own cases red.
#[test]
fn a_literal_that_disagrees_with_its_context_gets_no_list_element_note() {
    let element_note = "every element of a list must have the same type";
    let annotation_note = "a declaration's body must have the type its annotation declares";
    let cases = [
        ("bad : Int\nbad = [1]\n", vec![annotation_note.to_owned()]),
        (
            "flag : Bool\nflag = True\n\nbad : List Char\nbad = [flag]\n",
            vec![annotation_note.to_owned()],
        ),
        ("f : Int -> Int\nf n = n\n\nbad = f [1]\n", Vec::new()),
        ("f : Int -> Int\nf n = n\n\nbad = f [1, 2]\n", Vec::new()),
        ("bad = [1, 2] 3\n", Vec::new()),
    ];
    for (body, expected_notes) in cases {
        let source = format!("module Test exposing ()\n\n{}", body);
        let errors = check_with_list(&source).expect_err("expected a type error");
        let [error] = errors.as_slice() else {
            panic!("expected one type error for {:?}, got {:?}", body, errors);
        };
        // The note that names the declaration is the same on every one; the rule is the
        // other.
        let notes: Vec<String> = error
            .notes()
            .into_iter()
            .filter(|note| !note.starts_with("in the declaration of"))
            .collect();
        assert!(
            !notes.contains(&element_note.to_owned()),
            "{:?}: a list's elements are not what disagrees: {:?}",
            body,
            notes
        );
        assert_eq!(notes, expected_notes, "{:?}", body);
    }
}

/// The type the context wants is named first, and the literal's second (`ERR-42`).
///
/// Mutation-checked by swapping the two sides of the equation in `constraint::list_literal`.
#[test]
fn a_list_literal_that_disagrees_is_named_after_what_is_wanted() {
    let source = "module Test exposing ()\n\nflag : Bool\nflag = True\n\nbad : Int\nbad = [flag]\n";
    let errors = check_with_list(source).expect_err("expected a type error");
    assert_eq!(errors.len(), 1, "{:?}", errors);
    assert_eq!(errors[0].message(), "cannot match `Int` with `List Bool`");
}

/// The labels of the one type error of `declarations`, each as its text, its message and
/// whether it is primary. The module it is checked in has `std/core`'s `Basics` and `List`
/// in reach, and declares `flag : Bool`, `f : Int -> Int` and `cs : List Char -> Int`.
fn list_literal_labels(declarations: &str) -> Vec<(String, String, bool)> {
    let source = format!(
        "{}\n{}\n",
        indoc::indoc! {r#"
            module Test exposing ()

            import List exposing (List, (::))

            flag : Bool
            flag = True

            f : Int -> Int
            f n = n

            cs : List Char -> Int
            cs n = 1
        "#},
        declarations
    );
    let mut interfaces = core_interfaces();
    let (name, list) = list_interface();
    interfaces.insert(name, list);
    let errors = match check_module(&test_package(), &interfaces, &parse_source(&source)) {
        Err(CompilationError::Type(errors, _)) => errors,
        other => panic!("{:?}: not a type error: {:?}", declarations, other.err()),
    };
    let [error] = errors.as_slice() else {
        panic!(
            "expected one type error for {:?}, got {:?}",
            declarations, errors
        );
    };
    error
        .labels()
        .into_iter()
        .map(|label| {
            (
                source[label.span.to_range()].to_owned(),
                label.message,
                label.primary,
            )
        })
        .collect()
}

/// The text a label is under, and what it says of it.
type TextAndMessage = (&'static str, &'static str);

/// Hold [`list_literal_labels`] of each source to a primary label and, when there is one, a
/// secondary one, each given as its text and its message.
fn assert_list_literal_labels(cases: &[(&str, TextAndMessage, Option<TextAndMessage>)]) {
    for (declarations, primary, because) in cases {
        let mut expected = vec![(primary.0.to_owned(), primary.1.to_owned(), true)];
        expected
            .extend(because.map(|(text, message)| (text.to_owned(), message.to_owned(), false)));
        assert_eq!(
            list_literal_labels(declarations),
            expected,
            "{}",
            declarations
        );
    }
}

/// A list literal where something that is not a list is wanted disagrees as a whole: the
/// caret covers the literal and says "this literal", wherever it is written, and the other
/// label says what wanted something else (`ERR-42`).
///
/// Mutation-checked in `constraint::list_literal` by dropping the literal's own equation and
/// building the outermost application out of `literal.tpe`, which blames the first element of
/// every case, as "this element"; and by pushing the equation after the applications'.
#[test]
fn a_list_literal_that_disagrees_with_its_context_is_blamed_whole() {
    let literal = "this literal";
    let applied = "expected because of this application";
    let annotated = "expected because of this type annotation";
    let siblings = "expected because of the other elements of this list";
    assert_list_literal_labels(&[
        // An argument, a body, and a literal in the place of a function.
        ("bad = f [1]", ("[1]", literal), Some(("f", applied))),
        (
            "bad = f [flag, True]",
            ("[flag, True]", literal),
            Some(("f", applied)),
        ),
        (
            "bad : Int\nbad = [1]",
            ("[1]", literal),
            Some(("bad : Int", annotated)),
        ),
        ("bad = [1, 2] 3", ("[1, 2]", literal), None),
        // An operand.
        ("bad = 1 + [1]", ("[1]", literal), Some(("+", applied))),
        // A branch, with and without an annotation, and a condition.
        (
            "bad : Int\nbad = if flag then [1] else 3",
            ("[1]", literal),
            Some(("bad : Int", annotated)),
        ),
        ("bad = if flag then 3 else [1]", ("[1]", literal), None),
        ("bad = if [1] then 1 else 2", ("[1]", literal), None),
        (
            "bad x =\n  case x of\n    True -> 3\n    False -> [1]",
            ("[1]", literal),
            None,
        ),
        // What a `case` matches on, a clause's body and a `let` binding's.
        (
            "bad =\n  case [1] of\n    True -> 3\n    False -> 1",
            ("[1]", literal),
            Some(("True", "expected because of this pattern")),
        ),
        (
            "bad : Bool -> Int\nbad True = 2\nbad False = [1]",
            ("[1]", literal),
            Some(("bad : Bool -> Int", annotated)),
        ),
        (
            "bad =\n  let\n    x : Int\n    x = [1]\n  in\n  x",
            ("[1]", literal),
            Some(("x : Int", annotated)),
        ),
        // A nested literal beside elements that are not lists, or not lists of lists.
        (
            "bad = [flag, [1]]",
            ("[1]", literal),
            Some(("flag", siblings)),
        ),
        (
            "bad = [['a'], [[1]]]",
            ("[1]", literal),
            Some(("['a']", siblings)),
        ),
        // A type variable of the annotation, which is no more a list than `Int` is.
        (
            "bad : a\nbad = [1]",
            ("[1]", literal),
            Some(("bad : a", annotated)),
        ),
    ]);
}

/// A list literal where a list of something else is wanted disagrees at an element, and the
/// caret is under that element, not the literal: the first one that is not what is wanted,
/// whether it is the literal's first or not (`ERR-42`).
///
/// Mutation-checked by leaving `Origin::component` unset in `constraint::list_literal`: each
/// `[flag]` is blamed whole. A literal element is blamed by its own equation either way.
#[test]
fn a_list_literal_of_the_wrong_elements_is_blamed_on_the_element() {
    let element = "this element";
    let annotated = "expected because of this type annotation";
    let applied = "expected because of this application";
    assert_list_literal_labels(&[
        (
            "bad : List Char\nbad = [flag]",
            ("flag", element),
            Some(("bad : List Char", annotated)),
        ),
        (
            "bad : List Char\nbad = [1]",
            ("1", "this literal"),
            Some(("bad : List Char", annotated)),
        ),
        (
            "bad : List Char\nbad = ['a', flag]",
            ("flag", element),
            Some(("bad : List Char", annotated)),
        ),
        ("bad = cs [flag]", ("flag", element), Some(("cs", applied))),
        ("bad = cs [1]", ("1", "this literal"), Some(("cs", applied))),
    ]);
}

/// What a list literal gives its own elements is still explained by the element that fixed
/// it, and what it gives anything else by the literal (`ERR-42`).
///
/// Mutation-checked by building the outermost application out of `literal.tpe` in
/// `constraint::list_literal`: the first is explained by the whole literal, and the
/// second by the branch the literal is. With the literal's own equation dropped as well, the
/// `==` one is explained by `==`. Without the `rewritten` in `Constraint::component`, the
/// `push` and `hd` ones are explained by the element, as one of a list the blamed text is
/// not in.
#[test]
fn a_list_literal_explains_its_elements_by_an_element_and_the_rest_whole() {
    let siblings = "expected because of the other elements of this list";
    assert_list_literal_labels(&[
        (
            "bad = [[1], 'a']",
            ("'a'", "this literal"),
            Some(("[1]", siblings)),
        ),
        (
            "bad = if flag then [flag, 1] else []",
            ("1", "this literal"),
            Some(("flag", siblings)),
        ),
        (
            "bad = [1] == 1",
            ("1", "this literal"),
            Some(("[1]", "expected because of this literal")),
        ),
        (
            "push : List a -> a -> List a\npush xs x = xs\n\nbad = push [flag] 1",
            ("1", "this literal"),
            Some(("[flag]", "expected because of this literal")),
        ),
        (
            "push : List a -> a -> List a\npush xs x = xs\n\nbad = push [[1]] [flag]",
            ("flag", "this element"),
            Some(("[[1]]", "expected because of this literal")),
        ),
        (
            "hd : List a -> a\nhd xs = hd xs\n\nr : { x : Int }\nr = { x = 1 }\n\nbad = (hd [r]).z",
            ("z", "the record has no field `z`"),
            Some(("[r]", "expected because of this literal")),
        ),
    ]);
}

/// A `::` the source wrote is an operator and not a literal: where its list is not what is
/// wanted, the operator is what is blamed, as an application (`ERR-42`).
///
/// Mutation-checked by making the operators `Expression::from_parser` builds
/// `ApplyForm::ListElement`: each is blamed as "this element".
#[test]
fn a_written_cons_is_not_worded_as_a_list_literal() {
    assert_list_literal_labels(&[
        (
            "bad : Int\nbad = 1 :: [2]",
            ("::", "the expression being applied"),
            Some(("bad : Int", "expected because of this type annotation")),
        ),
        (
            "bad = 1 :: flag",
            ("::", "the expression being applied"),
            None,
        ),
    ]);
}

/// A type error in an ordinary application is worded as before: the caret under the
/// applied expression says it is "the expression being applied". `flag 1` applies a `Bool`.
///
/// Mutation-checked by making `walk`'s `Apply` arm in `typer/constraint.rs` choose
/// `Reason::ListElement` for every application: the label reads "this element" and the
/// assertion goes red.
#[test]
fn an_ordinary_application_is_still_the_expression_being_applied() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        flag : Bool
        flag = True

        bad = flag 1
    "#};
    let errors = check_with_list(source).expect_err("expected a type error");
    let [error] = errors.as_slice() else {
        panic!("expected one type error, got {:?}", errors);
    };

    let labels = error.labels();
    let primary: Vec<_> = labels.iter().filter(|label| label.primary).collect();
    let [primary] = primary.as_slice() else {
        panic!("expected one primary label, got {:?}", labels);
    };
    assert_eq!(
        primary.span.to_range(),
        range_within(source, "flag 1", "flag")
    );
    assert_eq!(primary.message, "the expression being applied");
}

// ── LANG-45: a list pattern's type ───────────────────────────────────────────

/// What `check_module` says of `source` against [`interfaces_with_list`]: `Ok` when the
/// module checks, else the type errors, insisting that they are type errors.
fn check_with_list(source: &str) -> Result<(), Vec<typer::Error>> {
    match check_module(
        &test_package(),
        &interfaces_with_list(),
        &parse_source(source),
    ) {
        Ok(_) => Ok(()),
        Err(CompilationError::Type(errors, _)) => Err(errors),
        Err(other) => panic!(
            "expected the module to check or be a type error, got {:?}",
            other
        ),
    }
}

/// The one type error `source` is rejected with, as its message and the range of its primary
/// label.
fn one_list_type_error(source: &str) -> (String, Range<usize>) {
    let errors = check_with_list(source).expect_err("expected a type error");
    let [error] = errors.as_slice() else {
        panic!("expected one type error, got {:?}", errors);
    };
    let primary: Vec<_> = error.labels().into_iter().filter(|l| l.primary).collect();
    let [label] = primary.as_slice() else {
        panic!("expected one primary label, got {:?}", error.labels());
    };
    (error.message(), label.span.to_range())
}

/// A module with one function, `f`, from a `List Int` to `result`: a `case` on it with
/// the branch `pattern -> body` and a wildcard branch giving `default`.
fn list_case(result: &str, default: &str, pattern: &str, body: &str) -> String {
    format!(
        "module Test exposing ()\n\nf : List Int -> {}\nf xs =\n  case xs of\n    {} ->\n      {}\n\n    _ ->\n      {}\n",
        result, pattern, body, default
    )
}

/// `first :: rest` against a `List Int` binds `first` at `Int` and `rest` at `List Int`:
/// each is returned at its own type, and returning one as the other is the error, blamed
/// on the branch's body.
///
/// Mutation-checked by building `cons_pattern`'s arguments as `vec![rest, first]`: `first`
/// is then the list, and the first two assertions go red.
#[test]
fn a_cons_pattern_binds_the_first_element_and_the_rest() {
    let pattern = "first :: rest";

    check_with_list(&list_case("Int", "0", pattern, "first"))
        .unwrap_or_else(|errors| panic!("`first` is an `Int`, got {:?}", errors));
    check_with_list(&list_case("List Int", "xs", pattern, "rest"))
        .unwrap_or_else(|errors| panic!("`rest` is a `List Int`, got {:?}", errors));

    let source = list_case("Int", "0", pattern, "rest");
    let (message, range) = one_list_type_error(&source);
    assert_eq!(message, "cannot match `List Int` with `Int`");
    assert_eq!(range, source.find("rest\n").map(|at| at..at + 4).unwrap());

    let source = list_case("List Int", "xs", pattern, "first");
    let (message, range) = one_list_type_error(&source);
    assert_eq!(message, "cannot match `Int` with `List Int`");
    assert_eq!(range, source.find("first\n").map(|at| at..at + 5).unwrap());
}

/// Each element of a bracket pattern is bound at the element type: `[_, b]` makes `b` an
/// `Int`, and a pattern that does not fit it, `[a, True]` or `1 :: 'c' :: _`, is a type error
/// blamed on the element written wrong, at its own text, with the message a constructor
/// pattern's argument would get.
///
/// Mutation-checked by building the chain's `Cons` as a `PatternKind::Hole` in `list_pattern`,
/// which constrains nothing about the elements: `[a, True]` is no longer an error and the
/// loop goes red.
#[test]
fn a_bracket_pattern_binds_each_element_at_the_element_type() {
    check_with_list(&list_case("Int", "0", "[_, b]", "b"))
        .unwrap_or_else(|errors| panic!("`b` is an `Int`, got {:?}", errors));
    check_with_list(&list_case("Int", "0", "[]", "1"))
        .unwrap_or_else(|errors| panic!("`[]` matches any list, got {:?}", errors));

    for (pattern, wrong, message) in [
        ("[a, True]", "True", "cannot match `Bool` with `Int`"),
        ("[True]", "True", "cannot match `Bool` with `Int`"),
        ("1 :: 'c' :: _", "'c'", "cannot match `Char` with `Int`"),
    ] {
        let source = list_case("Int", "0", pattern, "1");
        let (actual, range) = one_list_type_error(&source);

        assert_eq!(actual, message, "for `{}`", pattern);
        assert_eq!(
            range,
            source.find(wrong).map(|at| at..at + wrong.len()).unwrap(),
            "for `{}`",
            pattern
        );
    }
}

/// A list pattern against a value that is no list is blamed on the whole pattern as
/// written, `first :: rest` or `[a, b]`, and not on one element of it.
///
/// Mutation-checked by giving the outermost `Cons` of `list_pattern` the span of its first
/// element: the `[a, b]` case blames `a`.
#[test]
fn a_list_pattern_against_a_non_list_is_blamed_as_a_whole() {
    for pattern in ["first :: rest", "[a, b]"] {
        let source = format!(
            "module Test exposing ()\n\nf : Bool -> Int\nf xs =\n  case xs of\n    {} ->\n      1\n\n    _ ->\n      0\n",
            pattern
        );
        let (message, range) = one_list_type_error(&source);

        assert!(
            message.starts_with("cannot match `List ") && message.ends_with("` with `Bool`"),
            "got {}",
            message
        );
        assert_eq!(
            range,
            source
                .find(pattern)
                .map(|at| at..at + pattern.len())
                .unwrap(),
            "for `{}`",
            pattern
        );
    }
}

/// What `exhaustiveness::check` says of `source` read against [`interfaces_with_list`]: the
/// value each uncovered `case` sits in, beside what no branch matches. The module has to
/// canonicalize and type check, so that a `case` another phase rejected cannot stand in for
/// an uncovered one.
fn list_coverage(source: &str) -> Vec<(String, Vec<String>)> {
    let mut interfaces = interfaces_with_list();
    interfaces.extend([maybe_interface()]);
    let module = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    typer::type_check(&module, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to type check, got {:?}", errors));

    match zelkova_compiler::exhaustiveness::check(&module, &interfaces) {
        Ok(()) => Vec::new(),
        Err(errors) => errors
            .into_iter()
            .map(
                |zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch {
                     value,
                     missing,
                     ..
                 }| { (value.to_string(), missing) },
            )
            .collect(),
    }
}

/// A module with one function, `f`, from a `List Int` to an `Int`, whose `case` has
/// `branches`, each written `pattern -> 0`.
fn list_branches(patterns: &[&str]) -> String {
    let branches: Vec<String> = patterns
        .iter()
        .map(|pattern| format!("    {} ->\n      0\n", pattern))
        .collect();
    format!(
        "module Test exposing ()\n\nf : List Int -> Int\nf xs =\n  case xs of\n{}",
        branches.join("\n")
    )
}

/// `List` is a two-constructor union to the checker, so a `case` over a list is covered by
/// `[]` and a cons between them, and by nothing short of both: `[]` alone leaves out a list
/// with a first element, written `_ :: _`, and a cons alone leaves out `[]`. A bracket
/// pattern of one element is a constructor pattern like any other, so `[a]` with a cons is
/// still missing `[]`.
///
/// Mutation-checked by reading `interface.unions` in place of `declared_unions()` in
/// `exhaustiveness::check`: `List` has no constructors there, every one of these `case`s is
/// declined, and the first assertion goes red.
#[test]
fn a_case_over_a_list_is_covered_by_nil_and_cons() {
    let missing = |patterns: &[&str]| list_coverage(&list_branches(patterns));
    let uncovered =
        |what: &[&str]| vec![("f".to_owned(), what.iter().map(|s| s.to_string()).collect())];

    assert_eq!(missing(&["[]"]), uncovered(&["_ :: _"]));
    assert_eq!(missing(&["first :: rest"]), uncovered(&["[]"]));
    assert_eq!(missing(&["[a]", "first :: rest"]), uncovered(&["[]"]));
    assert_eq!(missing(&["[]", "first :: rest"]), vec![]);
    assert_eq!(missing(&["[]", "_ :: _"]), vec![]);
    assert_eq!(missing(&["[]", "[a]", "a :: b :: rest"]), vec![]);
}

/// A bracket pattern fixes a length and no finite set of lengths covers a list: the lengths
/// up to two leave out every list of three or more, written `_ :: _ :: _ :: _`, and a
/// variable or a wildcard branch is what completes the `case`.
///
/// Mutation-checked by making `Witness::of_constructor` return `Witness::Constructor`
/// for `List`'s constructors: the witnesses read `Cons _ (Cons _ (Cons _ _))`, a constructor
/// no program names, and the first assertion goes red.
#[test]
fn bracket_patterns_of_fixed_lengths_leave_a_longer_list_uncovered() {
    assert_eq!(
        list_coverage(&list_branches(&["[]", "[a]", "[a, b]"])),
        vec![("f".to_owned(), vec!["_ :: _ :: _ :: _".to_owned()])]
    );
    assert_eq!(
        list_coverage(&list_branches(&["[]", "[a]", "[a, b]", "_"])),
        vec![]
    );
}

/// What is missing is written as a pattern in the user's vocabulary, whatever the list is
/// inside of: a list that ends is a bracket pattern, and a first element that is a
/// constructor pattern keeps its argument.
///
/// Mutation-checked by writing every `Witness::Cons` as a chain of `::` and never as a
/// bracket pattern: `[_]` is written `_ :: []` and the first assertion goes red. A first
/// element that is itself a cons is parenthesised, since `::` groups to the right:
/// writing it without its parentheses, in the `Display` of `Witness::Cons`, turns the last
/// assertion red.
#[test]
fn a_missing_list_is_written_as_a_pattern() {
    assert_eq!(
        list_coverage(&list_branches(&["[]", "_ :: _ :: _"])),
        vec![("f".to_owned(), vec!["[_]".to_owned()])]
    );

    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Maybe exposing (Maybe(..))

        f : Maybe (List Int) -> Int
        f m =
          case m of
            Just [] ->
              0

            Nothing ->
              0
    "#};
    assert_eq!(
        list_coverage(source),
        vec![("f".to_owned(), vec!["Just (_ :: _)".to_owned()])]
    );

    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : List (List Int) -> Int
        f xss =
          case xss of
            [] ->
              0

            [] :: _ ->
              0
    "#};
    assert_eq!(
        list_coverage(source),
        vec![("f".to_owned(), vec!["(_ :: _) :: _".to_owned()])]
    );
}

// ── Prefix negation (LANG-4) ─────────────────────────────────────────────────
//
// `-e` is `Basics.negate e`, the `Number` member, named by its declaration: it is not
// a subtraction from an implied `0`, so a negated `Float` meets no `Int`, and a type
// error in a negation is blamed on the `-` the user wrote rather than on a literal they
// did not. Every test below checks against `std/core`'s own `Basics`.
//
// Unless a test says otherwise, each is mutation-checked by building the old desugaring
// back in `negation` (`canonical/mod.rs`) — `Basics.sub` applied to an `Int` literal `0`,
// spanned at the `-`, and then to the operand — which turns it red.

/// A negated `Float` is a `Float`: `-3.14` and `neg x = -x` under `Float -> Float` both
/// check, and an unannotated `-3.14` is inferred `Float`, which it could not be if the
/// negation met an `Int` anywhere.
#[test]
fn negating_a_float_involves_no_int() {
    let source = indoc::indoc! {r#"
        module Test exposing (neg, ratio)

        neg : Float -> Float
        neg x =
          -x

        ratio : Float
        ratio = -3.14

        inferred = -3.14
    "#};
    let interfaces = core_interfaces();
    let canonical = canonicalize_with_interfaces(source, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let solved = typer::type_check(&canonical, &interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to type check, got {:?}", errors));

    assert_eq!(
        format!("{}", typed_declaration(&solved, "neg").tpe),
        "Float -> Float"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "ratio").tpe),
        "Float"
    );
    assert_eq!(
        format!("{}", typed_declaration(&solved, "inferred").tpe),
        "Float"
    );
}

/// A negation whose type disagrees with what is wanted is blamed on the `-`, the
/// reference to `negate` the user wrote, with the annotation behind it.
///
/// Mutation-checked by giving the reference to `negate` the span of the whole negation
/// in `negation` (`canonical/mod.rs`): the caret moves to `-x` (red).
#[test]
fn a_mistyped_negation_is_blamed_on_the_minus() {
    let source = indoc::indoc! {r#"
        module Test exposing (bad)

        bad : Float -> Int
        bad x =
          -x
    "#};
    let error = one_core_type_error(source);

    assert_eq!(error.message(), "cannot match `Float` with `Int`");
    let minus = range_of(source, "-x");
    assert_eq!(
        ranges(&error.labels()),
        vec![
            minus.start..minus.start + 1,
            range_of(source, "bad : Float -> Int")
        ],
        "expected a caret under the `-` and the annotation behind it"
    );
}

/// A type error beside a negated `Float` is blamed on the literal the user wrote, and
/// on no literal at the `-`: `-x + 1` adds an `Int` to the `Float` that `-x` is, and the
/// `1` is what has to change.
///
/// Mutation-checked by building the old desugaring back in `negation`, as the section
/// comment says: the caret lands on the `-`, labelled "this literal" (red).
#[test]
fn a_type_error_beside_a_negation_blames_no_invented_literal() {
    let source = indoc::indoc! {r#"
        module Test exposing (bad)

        bad : Float -> Float
        bad x =
          -x + 1
    "#};
    let error = one_core_type_error(source);

    assert_eq!(error.message(), "cannot match `Float` with `Int`");
    let labels = error.labels();
    assert_eq!(
        ranges(&labels),
        vec![
            range_of(source, "1"),
            range_of(source, "bad : Float -> Float")
        ],
        "expected a caret under the `1` and the annotation behind it"
    );
    let minus = range_of(source, "-x").start;
    assert!(
        labels
            .iter()
            .all(|label| label.span.start.0 as usize != minus),
        "no label may sit on the `-`, got {:?}",
        labels
    );
}

/// A negation asks for `Number` of its operand's type, the class `negate` is a member
/// of, and says so at the `-`.
#[test]
fn negating_a_type_with_no_number_instance_is_an_instance_error_at_the_minus() {
    let source = indoc::indoc! {r#"
        module Test exposing (bad)

        bad : Bool -> Bool
        bad x =
          -x
    "#};
    let error = one_core_type_error(source);

    assert_eq!(
        error.message(),
        "there is no instance of `Number` for `Bool`"
    );
    let minus = range_of(source, "-x");
    assert_eq!(ranges(&error.labels()), vec![minus.start..minus.start + 1]);
}

// ── Lambdas (LANG-34) ─────────────────────────────────────────────────────────

/// A lambda has a function type, one arrow per parameter, whether its parameter is a name, a
/// pattern or nothing, and it is checked against the type wanted where it stands.
///
/// Mutation-checked by translating a `Lambda` as its body alone in `canonical_expr_to_term`:
/// nothing checks.
#[test]
fn a_lambda_is_a_function_of_its_parameters() {
    let solved = solved(indoc::indoc! {r#"
        module Test exposing ()

        pick : Int -> Bool -> Int
        pick a b =
          a

        apply : (Int -> Bool) -> Int -> Bool
        apply f x =
          f x

        first = \x y -> pick x y

        swap = \(a, b) -> (b, pick a b)

        used = apply (\_ -> True) 1
    "#});

    for (name, tpe) in [
        ("first", "Int -> Bool -> Int"),
        ("swap", "( Int, Bool ) -> ( Bool, Int )"),
        ("used", "Bool"),
    ] {
        assert_eq!(
            typed_declaration(&solved, name).tpe.to_string(),
            tpe,
            "{name}"
        );
    }
}

/// A mismatch under a lambda is blamed on what is wrong inside it: the pattern its parameter
/// is written as, or its body, and neither is called a `case` or a declaration's.
///
/// Mutation-checked by translating a lambda's pattern under `CaseForm::Expression`, and under
/// `CaseForm::Parameter`, in `canonical_expr_to_term`: the first speaks of a `case`, and the
/// second of the declaration's body.
#[test]
fn a_mismatch_in_a_lambda_is_blamed_inside_it() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        apply : (Int -> Bool) -> Int -> Bool
        apply f x =
          f x

        used = apply (\(a, b) -> True) 1
    "#};
    let error = one_type_error(source);
    let labels = error.labels();
    assert_eq!(labels[0].span.to_range(), range_of(source, "(a, b)"));
    assert_eq!(labels[0].message, "this pattern");

    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Wrapped
          = Wrapped Int

        only : (Wrapped -> Bool) -> Bool
        only f =
          f (Wrapped 1)

        used = only (\(Wrapped a) -> a)
    "#};
    let labels = one_type_error(source).labels();
    assert_eq!(
        labels[0].span.to_range(),
        range_within(source, "-> a)", "a")
    );
    assert_eq!(labels[0].message, "the body of this lambda");
}

/// The parameter of a lambda has one type in its body, so one applied to itself has none.
///
/// Mutation-checked with the first test above: the parameter is then no name at all.
#[test]
fn a_parameter_applied_to_itself_is_a_circular_type() {
    let error = one_type_error("module Test exposing ()\n\nf = \\x -> x x\n");
    assert!(
        matches!(&error.kind, typer::ErrorKind::CircularType { .. }),
        "got {:?}",
        error.kind
    );
}

/// A `case` in a lambda's body has to cover its type like any other.
///
/// Mutation-checked by making the `Lambda` arm of `exhaustiveness::Checker::walk` walk
/// nothing: no error is found.
#[test]
fn a_case_in_a_lambda_is_checked_for_coverage() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off
        invert : Flag -> Flag
        invert = \flag -> case flag of On -> Off
    "#};
    let (value, range, missing) = one_uncovered_case(source);

    assert_eq!(value, "invert");
    assert_eq!(&source[range], "case flag of On -> Off");
    assert_eq!(missing, vec!["Off".to_string()]);
}

/// A type alias introduces no new type: a value annotated with one is accepted where its
/// expansion is wanted, and the reverse.
///
/// Mutation-checked by building `Type::Type` for an alias in `Type::from_parser_type`.
#[test]
fn an_alias_and_what_it_names_are_one_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type alias Pair = (Int, Int)

        aliased : Pair
        aliased = (1, 2)

        written : (Int, Int)
        written = aliased

        back : Pair
        back = written

        takes : Pair -> (Int, Int)
        takes pair = pair

        given : (Int, Int)
        given = takes (3, 4)
    "#};
    run(source).expect("the alias and its expansion are interchangeable");

    let error = one_type_error(indoc::indoc! {r#"
        module Test exposing ()

        type alias Size = Int

        size : Size
        size = 'a'
    "#});
    assert!(
        matches!(error.kind, typer::ErrorKind::UnificationFailed { .. }),
        "got {:?}",
        error
    );
}

/// The arguments of an alias replace its parameters all at once: `Swap b a` is `(a, b)`,
/// where one parameter at a time would capture `b` and make it `(a, a)` or `(b, b)`.
///
/// Mutation-checked by substituting one parameter after the other in `aliases::expand`.
#[test]
fn an_alias_argument_is_not_captured_by_a_later_parameter() {
    run(indoc::indoc! {r#"
        module Test exposing ()

        type alias Swap a b = (b, a)

        keep : Swap b a -> (a, b)
        keep pair = pair
    "#})
    .expect("`Swap b a` is `(a, b)`");
}

// ── The size of a declaration ─────────────────────────────────────────────────

/// A declaration's constraints are solved in a loop, so how many it holds is not bounded
/// by the stack. A `case` of many branches is flat to every walk of its term and raises
/// several constraints for each branch.
///
/// The thread is given its stack here so that `RUST_MIN_STACK` cannot widen it.
///
/// Mutation-checked by having `unifier::unify` solve the first constraint, apply its
/// solution to the rest and call itself on them: the test binary aborts with a stack
/// overflow.
#[test]
fn a_declaration_of_many_constraints_type_checks() {
    let branches: String = (0..5_000)
        .map(|n| format!("    {n} ->\n      {n}\n\n"))
        .collect();
    let source = format!(
        "module Test exposing (..)\nf : Int -> Int\nf n =\n  case n of\n{branches}    _ ->\n      0\n"
    );

    std::thread::Builder::new()
        .stack_size(2 * 1024 * 1024)
        .spawn(move || {
            run(&source).expect("every branch is an `Int`");
        })
        .expect("the thread starts")
        .join()
        .expect("the module checks");
}

// ── How a missing constructor is written ──────────────────────────────────────

const TREE_LIB: &str = indoc::indoc! {r#"
    module Lib exposing (Tree(..))

    type Tree a
      = Leaf
      | Node a (Tree a)
"#};

/// Another union with a constructor `Node`.
const GRAPH_LIB: &str = indoc::indoc! {r#"
    module Other exposing (Graph(..))

    type Graph
      = Node
"#};

/// The head of a module `Test` that declares `Flag`, after `imports`.
fn test_header(imports: &str) -> String {
    format!("module Test exposing (Flag)\n\n{imports}\n\ntype Flag\n  = On\n  | Off\n")
}

/// What `Test`, after `TREE_LIB` and `GRAPH_LIB`, has no branch or clause for, or the
/// empty list when it checks.
fn missing_in_package(source: &str) -> Vec<String> {
    match check_package_module(&[TREE_LIB, GRAPH_LIB, source], "Test") {
        Ok(_) => Vec::new(),
        Err(errors) => errors
            .into_iter()
            .flat_map(|error| match error {
                CompilationError::Exhaustiveness(errors, _) => errors,
                other => panic!("expected only exhaustiveness errors, got {:?}", other),
            })
            .flat_map(
                |zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch {
                     missing, ..
                 }| missing,
            )
            .collect(),
    }
}

/// A `case` and a declaration of clauses over `tree`, a type naming `Lib`'s `Tree Flag`,
/// each covering `covered` alone, both report `missing`, and each with the suggestion
/// added to it checks.
fn assert_suggested(header: &str, tree: &str, covered: &str, missing: &str) {
    let case =
        format!("{header}\nf : {tree} -> Flag\nf t =\n  case t of\n    {covered} ->\n      On\n");
    assert_eq!(
        missing_in_package(&case),
        vec![missing.to_string()],
        "{case}"
    );
    let case = format!("{case}\n    {missing} ->\n      Off\n");
    assert_eq!(missing_in_package(&case), Vec::<String>::new(), "{case}");

    // A clause's parameter that is more than one word is parenthesised.
    let parameter = |pattern: &str| {
        if pattern.contains(' ') && !pattern.starts_with('(') {
            format!("({pattern})")
        } else {
            pattern.to_string()
        }
    };
    let clause = format!("leaf {}", parameter(missing));
    let clauses = format!(
        "{header}\nleaf : {tree} -> Flag\nleaf {} = On\n",
        parameter(covered)
    );
    assert_eq!(
        missing_in_package(&clauses),
        vec![clause.clone()],
        "{clauses}"
    );
    let clauses = format!("{clauses}{clause} = Off\n");
    assert_eq!(
        missing_in_package(&clauses),
        Vec::<String>::new(),
        "{clauses}"
    );
}

/// A constructor that only an import's qualifier reaches is suggested with it: under an
/// alias, under the module's own name, and when the `exposing` list names the type
/// without its constructors.
///
/// Mutation-checked by having `Checker::witness` use `name` in place of the spelling: each
/// is suggested as `Node _ _`.
#[test]
fn a_missing_constructor_is_written_with_the_qualifier_that_reaches_it() {
    assert_suggested(
        &test_header("import Lib as L"),
        "L.Tree Flag",
        "L.Leaf",
        "L.Node _ _",
    );
    assert_suggested(
        &test_header("import Lib"),
        "Lib.Tree Flag",
        "Lib.Leaf",
        "Lib.Node _ _",
    );
    assert_suggested(
        &test_header("import Lib exposing (Tree)"),
        "Tree Flag",
        "Lib.Leaf",
        "Lib.Node _ _",
    );
    // Nullary, where the constructor is the whole suggestion.
    assert_suggested(
        &test_header("import Lib as L"),
        "L.Tree Flag",
        "L.Node _ _",
        "L.Leaf",
    );
}

/// An exposed constructor is suggested by its bare name, whether or not a qualifier
/// reaches it too.
///
/// Mutation-checked by ordering a qualified spelling before the bare one in
/// `constructor_spellings`: the suggestion is `L.Node _ _` for the second.
#[test]
fn an_exposed_constructor_is_written_bare() {
    assert_suggested(
        &test_header("import Lib exposing (Tree(..))"),
        "Tree Flag",
        "Leaf",
        "Node _ _",
    );
    assert_suggested(
        &test_header("import Lib as L exposing (Tree(..))"),
        "L.Tree Flag",
        "Leaf",
        "Node _ _",
    );
}

/// A bare name that resolves to another union's constructor, or to none because two
/// imports expose it, is not suggested.
///
/// Mutation-checked, the first by having `Checker::witness` use `name` in place of the
/// spelling, the second by having `constructor_spellings` read the first entry of a
/// `Provided::Many` rather than skip it: each is suggested as `Node _ _`.
#[test]
fn a_bare_name_that_is_not_the_missing_constructor_is_not_suggested() {
    let own = format!("{}\ntype Own\n  = Node\n", test_header("import Lib as L"));
    assert_suggested(&own, "L.Tree Flag", "L.Leaf", "L.Node _ _");

    assert_suggested(
        &test_header("import Lib as L exposing (Tree(..))\nimport Other exposing (Graph(..))"),
        "L.Tree Flag",
        "Leaf",
        "L.Node _ _",
    );
}

/// A qualified constructor with arguments is parenthesised where it is itself an argument,
/// and a tuple holds it as it is.
///
/// Mutation-checked by having `Checker::witness` use `name` in place of the spelling.
#[test]
fn a_qualified_constructor_nests() {
    let header = format!(
        "{}\ntype Box\n  = Box (L.Tree Flag)\n",
        test_header("import Lib as L")
    );
    assert_suggested(&header, "Box", "Box L.Leaf", "Box (L.Node _ _)");
    assert_suggested(
        &test_header("import Lib as L"),
        "( L.Tree Flag, Flag )",
        "( L.Leaf, _ )",
        "(L.Node _ _, _)",
    );
}

/// A constructor of a default import, written out with no `exposing` list, is qualified as
/// any other: the line replaces the default one.
///
/// Mutation-checked by having `Checker::witness` use `name` in place of the spelling.
#[test]
fn a_default_import_written_without_exposing_is_qualified() {
    let source = indoc::indoc! {r#"
        module Test exposing (ignore)

        import Maybe

        ignore : Maybe.Maybe Int -> Int
        ignore m =
          case m of
            Maybe.Nothing ->
              0
    "#};

    let (_, _, missing) = one_uncovered_case(source);
    assert_eq!(missing, vec!["Maybe.Just _".to_string()]);
}

/// One module under two keys of the interface map is reached by two qualifiers, and the
/// first qualifier in alphabetical order is the one written: `A` before `A.B`, though
/// `A.B.Node` sorts before `A.Node`.
///
/// Mutation-checked by keeping the later qualifier in `constructor_spellings`, and by
/// comparing the whole spellings there: each writes `A.B.Node _ _`.
#[test]
fn of_several_qualifiers_the_first_is_written() {
    let lib = check_package_modules(&[TREE_LIB])
        .remove(0)
        .to_interface(None);
    let mut interfaces = HashMap::from([basics_interface(), char_interface()]);
    interfaces.insert(Name::new("A"), lib.clone());
    interfaces.insert(Name::new("A.B"), lib);

    let source = indoc::indoc! {r#"
        module Test exposing ()

        import A.B
        import A

        f : A.Tree Int -> Int
        f t =
          case t of
            A.Leaf ->
              0
    "#};
    let module = canonicalize_with_interfaces(source, &interfaces).expect("canonicalizes");

    let errors = zelkova_compiler::exhaustiveness::check(&module, &interfaces)
        .expect_err("`Node` has no branch");
    let [zelkova_compiler::exhaustiveness::Error::NonExhaustiveMatch { missing, .. }] =
        errors.as_slice()
    else {
        panic!("expected one error, got {:?}", errors);
    };
    assert_eq!(missing, &vec!["A.Node _ _".to_string()]);
}

/// `useTop` constrained by `Top`, under the classes `above` declares between `Top` and
/// `Base`, and `h`, which calls it at a record. `Base` is derived only when
/// `base_derivation` says so.
fn record_under_superclasses(base_derivation: &str, above: &[(&str, &str, &str)]) -> String {
    let above: String = above
        .iter()
        .map(|(class, superclass, member)| {
            format!(
                "class {superclass} a => {class} a where\n  {member} : a -> Bool\n\n  derived {member}\n    atConstructor _ = True\n    combine x y =\n      y\n\ninstance {class} Bool where\n  {member} _ =\n    True\n\n"
            )
        })
        .collect();

    format!(
        "module Test exposing ()\n\nclass Base a where\n  base : a -> Bool\n{base_derivation}\ninstance Base Bool where\n  base _ =\n    True\n\n{above}useTop : Top a => a -> Bool\nuseTop x =\n  top x\n\nh : Bool\nh =\n  useTop {{ x = True }}\n"
    )
}

const BASE_DERIVATION: &str =
    "\n  derived base\n    atConstructor _ = True\n    combine x y =\n      y\n";

/// A record satisfies a class only if it satisfies the class's superclasses, so one that
/// carries no derivation refuses it, at the use that asked for the subclass.
///
/// Mutation-checked by not asking about superclasses in the `Type::Record` arm of
/// `entail`: the module checks.
#[test]
fn a_record_has_no_instance_for_a_class_whose_superclass_carries_no_derivation() {
    for above in [
        &[("Top", "Base", "top")][..],
        &[("Mid", "Base", "mid"), ("Top", "Mid", "top")][..],
    ] {
        let source = record_under_superclasses("", above);

        let error = one_type_error(&source);
        match &error.kind {
            typer::ErrorKind::NoRecordInstance {
                class,
                record,
                superclass_of,
                ..
            } => {
                assert_eq!(class.unqualified_name().as_str(), "Base");
                assert_eq!(format!("{}", record), "{ x : Bool }");
                assert_eq!(
                    superclass_of
                        .as_ref()
                        .map(|class| class.unqualified_name().to_string()),
                    Some("Top".to_string())
                );
            }
            other => panic!("expected `NoRecordInstance`, got {:?}", other),
        }
        assert_eq!(
            error.notes()[1],
            "`Base` is a superclass of `Top`, which is required of the record"
        );
        let start = range_of(&source, "useTop {").start;
        assert_eq!(ranges(&error.labels()), vec![start..start + "useTop".len()]);
    }
}

/// With a derivation on every superclass the record is accepted.
///
/// Mutation-checked by reporting the first superclass in
/// `ClassTable::underivable_superclass` whether or not it is derivable: the module does
/// not check.
#[test]
fn a_record_satisfies_a_class_whose_superclasses_all_carry_a_derivation() {
    let source = record_under_superclasses(
        BASE_DERIVATION,
        &[("Mid", "Base", "mid"), ("Top", "Mid", "top")],
    );

    assert!(run(&source).is_ok(), "got {:?}", run(&source).err());
}

/// The labels of the one type error of `declarations`, the primary one first, each as the
/// line of `declarations` it starts on, counted from 1, its text and its message; and the
/// error's notes. The module it is checked in declares `type Color = Red`, `idc : Color ->
/// Color` and `n : Int`.
fn branch_error(declarations: &str) -> (Vec<(usize, String, String)>, Vec<String>) {
    let preamble = indoc::indoc! {r#"
        module Test exposing ()

        type Color
          = Red

        idc : Color -> Color
        idc c = c

        n : Int
        n = 1
    "#};
    let source = format!("{}\n{}\n", preamble, declarations);
    let start = preamble.len() + 1;
    let error = one_core_type_error(&source);
    let mut labels = error.labels();
    labels.sort_by_key(|label| !label.primary);
    let labels = labels
        .into_iter()
        .map(|label| {
            let range = label.span.to_range();
            (
                source[start..range.start].matches('\n').count() + 1,
                source[range].to_owned(),
                label.message,
            )
        })
        .collect();
    (labels, error.notes())
}

/// A source, the primary label of its error, and the secondary one if it has one, each as
/// [`branch_error`] gives them.
type BranchCase = (
    &'static str,
    (usize, &'static str, &'static str),
    Option<(usize, &'static str, &'static str)>,
);

fn assert_branch_labels(cases: &[BranchCase]) {
    for (declarations, primary, because) in cases {
        let expected: Vec<_> = std::iter::once(*primary)
            .chain(*because)
            .map(|(line, text, message)| (line, text.to_owned(), message.to_owned()))
            .collect();
        assert_eq!(branch_error(declarations).0, expected, "{}", declarations);
    }
}

const LITERAL: &str = "expected because of this literal";

/// A branch whose failure is inside it is explained by what supplied the type, in another
/// branch, and not by the branch's own equation.
///
/// Mutation-checked by dropping the assignment to `self.cause` in `Solution::rewrite`
/// (`typer/mod.rs`): the secondary label of each row is gone.
#[test]
fn a_type_that_reaches_a_branch_through_a_link_is_explained_by_what_supplied_it() {
    assert_branch_labels(&[
        (
            "f =\n  if True then\n    2\n  else\n    let\n      y = 1\n    in\n      Red",
            (8, "Red", "the body of this `let`"),
            Some((3, "2", LITERAL)),
        ),
        (
            "f =\n  if True then\n    2\n  else\n    idc Red",
            (5, "idc", "the expression being applied"),
            Some((3, "2", LITERAL)),
        ),
        (
            "f =\n  case Red of\n    Red -> 2\n    _ -> idc Red",
            (4, "idc", "the expression being applied"),
            Some((3, "2", LITERAL)),
        ),
        (
            "f Red =\n  2\nf _ =\n  idc Red",
            (4, "idc", "the expression being applied"),
            Some((2, "2", LITERAL)),
        ),
        // The link is a lambda's body and its result, and a value and its binder.
        (
            "f p =\n  ((\\Red -> p), p == 1, idc p)",
            (2, "idc", "the expression being applied"),
            Some((2, "1", LITERAL)),
        ),
        (
            "f p =\n  let\n    v = p\n  in\n    (v == 1, idc p)",
            (5, "idc", "the expression being applied"),
            Some((5, "1", LITERAL)),
        ),
        // The supplier is a later branch, a name.
        (
            "f =\n  if True then\n    idc Red\n  else\n    n",
            (3, "idc", "the expression being applied"),
            Some((5, "n", "expected because of this branch")),
        ),
    ]);
}

/// The rule note is the one of the constraint that linked the failing text to the source of
/// the type, which the literal that supplied it has none of.
///
/// Mutation-checked by answering `self.reason` in `typer::Cause::rule`: the note is gone.
#[test]
fn a_supplied_type_keeps_the_rule_of_the_link_it_went_through() {
    let (_, notes) = branch_error("f =\n  if True then\n    2\n  else\n    idc Red");

    assert_eq!(
        notes,
        vec![
            "in the declaration of `f`".to_owned(),
            "every branch of an `if` must have the same type".to_owned(),
        ]
    );
}

/// Where a whole branch is what disagrees with another, there is no secondary label, and
/// the branch written first still explains the one after it.
///
/// Mutation-checked by answering `false` for `failed_whole` in
/// `typer::Cause::explains_beside`: the first two rows gain a label on `Red`.
#[test]
fn a_whole_branch_is_not_explained_by_the_branch_after_it() {
    assert_branch_labels(&[
        (
            "f =\n  if True then\n    2\n  else\n    Red",
            (3, "2", "this literal"),
            None,
        ),
        (
            "f =\n  case Red of\n    Red -> 2\n    _ -> Red",
            (3, "2", "this literal"),
            None,
        ),
        (
            "f =\n  if True then\n    Red\n  else\n    2",
            (5, "2", "this literal"),
            Some((3, "Red", "expected because of this branch")),
        ),
    ]);
}

/// A secondary label is never drawn under text that holds the failure: the second branch's
/// tuple is not what says its own `p` is an `Int`.
///
/// Mutation-checked by comparing `span == primary` in place of `holds_the_failure` in
/// `typer::Cause::explains_beside`: the tuple is labelled.
#[test]
fn a_secondary_label_is_not_drawn_around_the_failure() {
    assert_branch_labels(&[(
        "f p =\n  if True then\n    (p, 1)\n  else\n    (2, idc p)",
        (5, "idc", "the expression being applied"),
        None,
    )]);
}

/// An `if` condition and an applied lambda are what require the type of what is inside them,
/// so a failure inside one is explained by it.
///
/// Mutation-checked by answering `true` in `typer::Reason::gives_type_by_content`: every
/// secondary label is gone.
#[test]
fn a_text_that_requires_a_type_explains_a_failure_inside_it() {
    let condition = "expected because this is an `if` condition";
    let applied = "expected because of this application";
    assert_branch_labels(&[
        (
            "f x =\n  if x == 1 && Red then 1 else 2",
            (2, "&&", "the expression being applied"),
            Some((2, "x == 1 && Red", condition)),
        ),
        (
            "f x =\n  if x + 1 then 1 else 2",
            (2, "1", "this literal"),
            Some((2, "x + 1", condition)),
        ),
        (
            "f =\n  (\\x -> x + 1) Red",
            (2, "1", "this literal"),
            Some((2, "\\x -> x + 1", applied)),
        ),
    ]);

    assert_branch_labels(&[(
        "ci : Color -> Int\nci c = 1\n\nf = if ci Red then 1 else 2",
        (4, "ci", "the expression being applied"),
        Some((4, "ci Red", condition)),
    )]);
}

/// A link that has no type yet brought none into the text it links, so a type read beside it
/// is credited to the constraint that reads it: the `+` that takes the `Int`, and not the
/// branch the link is.
///
/// Mutation-checked by dropping the replacement of an untyped cause in `unify_variable`
/// (`typer/unifier.rs`): the first label lands on `x` or is gone.
#[test]
fn a_type_read_beside_a_link_is_not_credited_to_the_link() {
    let applied = "expected because of this application";
    assert_branch_labels(&[
        (
            "f c x y =\n  if c then x else if c then x + n else idc y",
            (2, "idc", "the expression being applied"),
            Some((2, "+", applied)),
        ),
        (
            "f c x =\n  if c then x else if c then n + 1 else idc Red",
            (2, "idc", "the expression being applied"),
            Some((2, "+", applied)),
        ),
        (
            "f c x =\n  (if c then x else x + n, idc x)",
            (2, "idc", "the expression being applied"),
            Some((2, "+", applied)),
        ),
    ]);
}

/// A sibling inside the failing branch that did supply the type is what is labelled: the `2`
/// that `pair` is given first.
///
/// Mutation-checked twice in `typer/unifier.rs` and `typer/mod.rs`: answering `true` in
/// `brings_a_type`, and dropping `solution.cause.untyped ||` in `apply_ranked`. The first
/// labels `pair 2`; the second is caught by
/// `a_type_read_beside_a_link_is_not_credited_to_the_link`.
#[test]
fn a_sibling_in_the_failing_branch_that_supplied_the_type_is_labelled() {
    let pair = "pair : a -> a -> a\npair x y = x\n\nf c x =\n  if c then x else pair 2 (idc Red)";
    assert_branch_labels(&[(
        pair,
        (5, "idc", "the expression being applied"),
        Some((5, "2", LITERAL)),
    )]);
}
