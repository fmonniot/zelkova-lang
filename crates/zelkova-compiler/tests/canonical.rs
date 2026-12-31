//! Integration tests for the canonicalization phase.
//!
//! Each test parses a source string, runs it through `canonical::canonicalize`,
//! and then asserts on the exact structure of the resulting `canonical::Module` —
//! the pattern bindings, expression bodies, and types — not just that the value
//! key is present.
use std::collections::HashMap;

use zelkova_compiler::canonical;
use zelkova_compiler::name::QualName;
use zelkova_compiler::{Interface, PackageName};
use zelkova_syntax::position::{DeclarationSpans, NodeSpan};
use zelkova_syntax::tuple::Tuple;

mod support;

use support::*;

// ── Helpers ──────────────────────────────────────────────────────────────────

/// `Type::Type("Basics.Int", [])` — a bare `Int` in a module that can see
/// `Basics`.
///
/// A canonical type names the module that declared it, so the three scalar
/// helpers here are only what a source spelling `Int`, `Char` or `Bool`
/// canonicalizes to when something in scope declares that name. That is what
/// [`canonicalize_with_scalars`] arranges; a module handed an empty interface
/// map has no `Int` at all and is rejected for naming one.
fn int_t() -> canonical::Type {
    canonical::Type::Type(core_qual("Basics.Int"), vec![])
}

fn char_t() -> canonical::Type {
    canonical::Type::Type(core_qual("Char.Char"), vec![])
}

fn bool_t() -> canonical::Type {
    canonical::Type::Type(core_qual("Basics.Bool"), vec![])
}

/// Canonicalize `source` with `Basics` and `Char` available, so a bare `Int`,
/// `Float`, `Bool` or `Char` in it resolves to the scalar it names.
///
/// Neither module is imported by the sources below: the default imports bring
/// both in unqualified as soon as their interfaces exist, which is exactly what
/// a module of a real package gets.
fn canonicalize_with_scalars(source: &str) -> Result<canonical::Module, Vec<canonical::Error>> {
    canonicalize_with_interfaces(source, &scalar_interfaces())
}

/// The interface map [`canonicalize_with_scalars`] uses, for a test that needs
/// to add an interface of its own beside it.
fn scalar_interfaces() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = HashMap::new();
    let (name, interface) = basics_interface();
    interfaces.insert(name, interface);
    let (name, interface) = char_interface();
    interfaces.insert(name, interface);
    interfaces
}

// `canonical::Expression` and `canonical::Pattern` are each a `NodeSpan` beside a
// `…Kind`, so a hand-built literal would otherwise read
// `Expression::bare(ExpressionKind::Int(42))` at every node. One function per
// variant keeps the whole-value comparisons below readable. They all use
// `NodeSpan::none()`, which compares equal to the span the canonicalizer computed —
// see `NodeSpan`'s documentation for that trade and its cost.

fn c_int(i: i64) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::Int(i))
}

fn c_char(c: char) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::Char(c))
}

fn c_var_local(name: &str) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::VarLocal(name.into()))
}

fn c_var_ctor(name: QualName, tpe: canonical::Type) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::VarConstructor(name, tpe))
}

fn c_if(
    cond: canonical::Expression,
    then: canonical::Expression,
    els: canonical::Expression,
) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::If(
        Box::new(cond),
        Box::new(then),
        Box::new(els),
    ))
}

fn c_tuple(tuple: Tuple<canonical::Expression>) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::Tuple(tuple))
}

fn p_var(name: &str) -> canonical::Pattern {
    canonical::Pattern::bare(canonical::PatternKind::Variable(name.into()))
}

fn p_tuple(tuple: Tuple<canonical::Pattern>) -> canonical::Pattern {
    canonical::Pattern::bare(canonical::PatternKind::Tuple(tuple))
}

fn p_ctor(ctor: canonical::TypeConstructor, args: Vec<canonical::Pattern>) -> canonical::Pattern {
    canonical::Pattern::bare(canonical::PatternKind::Constructor { ctor, args })
}

// ── Scenario 1: Simple constant, no type annotation ─────────────────────────

#[test]
fn simple_constant_no_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        answer = 42
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"answer".into()).unwrap(),
        &canonical::Value::Value {
            spans: DeclarationSpans::none(),
            name: "answer".into(),
            patterns: vec![],
            body: c_int(42),
        }
    );
}

// ── Scenario 2: Typed function with single parameter ────────────────────────

#[test]
fn typed_identity_function() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        identity : a -> a
        identity x = x
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"identity".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "identity".into(),
            // Pattern `x` is paired with the first arrow-arm type `a`
            patterns: vec![(p_var("x"), canonical::Type::Variable("a".into()),)],
            // The body `x` is a reference to the local binding
            body: c_var_local("x"),
            tpe: canonical::Type::Arrow(
                Box::new(canonical::Type::Variable("a".into())),
                Box::new(canonical::Type::Variable("a".into())),
            ),
        }
    );
}

// ── Scenario 3: Function with multiple parameters ────────────────────────────

#[test]
fn function_multiple_parameters() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        add : Int -> Int -> Int
        add a b = a
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"add".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "add".into(),
            patterns: vec![(p_var("a"), int_t()), (p_var("b"), int_t()),],
            // Body refers to the first pattern binding `a`
            body: c_var_local("a"),
            tpe: canonical::Type::Arrow(
                Box::new(int_t()),
                Box::new(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()))),
            ),
        }
    );
}

// ── Scenario 4: Union type definition + constructor usage ────────────────────

#[test]
fn union_type_definition_and_constructor() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Color = Red | Green | Blue
        favorite : Color
        favorite = Red
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    // ── Union type structure ────────────────────────────────────────────────
    let color = module.types.get(&"Color".into()).unwrap();
    assert_eq!(color.variables, Vec::<zelkova_compiler::name::Name>::new());
    assert_eq!(color.variants.len(), 3);

    let variant_names: Vec<_> = color.variants.iter().map(|v| v.name.clone()).collect();
    assert_eq!(
        variant_names,
        vec!["Red".into(), "Green".into(), "Blue".into()]
    );

    for v in &color.variants {
        assert_eq!(v.type_parameters, vec![], "Color variants take no params");
        assert_eq!(
            v.tpe,
            test_qual("Test.Color"),
            "variant tpe points back to Test's Color"
        );
    }

    // ── Value using the constructor ─────────────────────────────────────────
    // `Color` is in env so `Type::from_parser_type` returns
    // `Type::Type("Test.Color", [])` for the annotation — the head names the
    // module that declared it.
    let color_t = canonical::Type::Type(test_qual("Test.Color"), vec![]);

    // `Red` as a TypeConstructor expression:
    //   - no type params → tpe = Type::Type("Test.Color", [])
    //   - unqualified name → falls back to env.module_name().qualify_name("Red")
    //     = QualName { module: ["Test"], name: "Red" }
    assert_eq!(
        module.values.get(&"favorite".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "favorite".into(),
            patterns: vec![],
            body: c_var_ctor(test_qual("Test.Red"), color_t.clone()),
            tpe: color_t,
        }
    );
}

// ── Scenario 5: Case expression with locally-defined Maybe ───────────────────

#[test]
fn case_expression_local_maybe() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        isJust : Maybe a -> Maybe a
        isJust maybe =
          case maybe of
            Just x -> Just x
            Nothing -> Nothing
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    // `Maybe a` in the env after do_types: `insert_union_type` records the
    // declaration as `Test.Maybe`, and `Type::from_parser_type` applies the
    // written argument to that head.
    let maybe_a = canonical::Type::Type(
        test_qual("Test.Maybe"),
        vec![canonical::Type::Variable("a".into())],
    );

    let value = module.values.get(&"isJust".into()).unwrap();
    let (patterns, body) = match value {
        canonical::Value::TypedValue {
            patterns,
            body,
            tpe,
            ..
        } => {
            assert_eq!(
                tpe,
                &canonical::Type::Arrow(Box::new(maybe_a.clone()), Box::new(maybe_a.clone()))
            );
            (patterns, body)
        }
        other => panic!("expected TypedValue, got {:?}", other),
    };

    // Single pattern `maybe` bound to the first arrow arm
    assert_eq!(patterns, &vec![(p_var("maybe"), maybe_a.clone())]);

    // Body is a case expression on VarLocal("maybe")
    let (scrutinee, branches) = match &body.kind {
        canonical::ExpressionKind::Case(s, b) => (s.as_ref(), b),
        other => panic!("expected Case, got {:?}", other),
    };
    assert_eq!(scrutinee, &c_var_local("maybe"));
    assert_eq!(branches.len(), 2);

    // Branch 0: `Just x` pattern — Constructor with one Variable arg
    let just_ctor = canonical::TypeConstructor {
        name: "Just".into(),
        type_parameters: vec![canonical::Type::Variable("a".into())],
        tpe: test_qual("Test.Maybe"),
    };
    assert_eq!(branches[0].pattern, p_ctor(just_ctor, vec![p_var("x")]));
    // Expression is Apply(VarConstructor("Test.Just", _), VarLocal("x"))
    assert!(
        matches!(
            &branches[0].expression.kind,
            canonical::ExpressionKind::Apply(_, _, _)
        ),
        "Just x branch expression should be Apply, got {:?}",
        branches[0].expression
    );

    // Branch 1: `Nothing` pattern — Constructor with no args
    let nothing_ctor = canonical::TypeConstructor {
        name: "Nothing".into(),
        type_parameters: vec![],
        tpe: test_qual("Test.Maybe"),
    };
    assert_eq!(branches[1].pattern, p_ctor(nothing_ctor, vec![]));
    // Expression is VarConstructor("Test.Nothing", _)
    assert!(
        matches!(
            &branches[1].expression.kind,
            canonical::ExpressionKind::VarConstructor(_, _)
        ),
        "Nothing branch expression should be VarConstructor, got {:?}",
        branches[1].expression
    );
}

// ── Scenario 6: If/then/else expression ─────────────────────────────────────

#[test]
fn if_then_else_expression() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        max : Int -> Int -> Int
        max a b = if True then a else b
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"max".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "max".into(),
            patterns: vec![(p_var("a"), int_t()), (p_var("b"), int_t()),],
            body: c_if(
                c_var_ctor(core_qual("Basics.True"), bool_t()),
                c_var_local("a"),
                c_var_local("b"),
            ),
            tpe: canonical::Type::Arrow(
                Box::new(int_t()),
                Box::new(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()))),
            ),
        }
    );
}

// ── Scenario 7: Export validation — exporting a name that doesn't exist ──────

/// `BUG-8`: a module's own `exposing (...)` header naming a value it never
/// declares is `Error::ExportNotFound`, underlined at the exposed name alone —
/// not the whole header.
///
/// Mutation-checked by reverting the `Lower` arm of `do_exports` to accept the
/// name unconditionally (the pre-fix behaviour): this test goes red because
/// `canonicalize_standalone` starts returning `Ok` again.
#[test]
fn export_nonexistent_value_is_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (nonexistent)
        x = 42
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("exposing an undeclared value must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ExportNotFound(name, kind, _, _) => {
            assert_eq!(name.as_str(), "nonexistent");
            assert_eq!(*kind, canonical::ExportType::Value);
        }
        other => panic!("expected ExportNotFound, got {:?}", other),
    }

    let identifier = "nonexistent";
    let start = source
        .find(identifier)
        .expect("source names it in the header");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + identifier.len()),
        "the caret must sit under the exposed name alone, not the whole header"
    );
}

/// The same check for a type named in `exposing (...)` that the module never
/// declares. `Upper`'s two `Privacy` arms both check existence with
/// `find_type` — this covers the private (bare) spelling.
///
/// Mutation-checked by reverting the `Upper` arms of `do_exports` to accept
/// the name unconditionally: this test goes red because `canonicalize_standalone`
/// starts returning `Ok` again.
#[test]
fn export_nonexistent_type_is_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (Missing)
        x = 42
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("exposing an undeclared type must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ExportNotFound(name, kind, _, _) => {
            assert_eq!(name.as_str(), "Missing");
            assert_eq!(*kind, canonical::ExportType::UnionPrivate);
        }
        other => panic!("expected ExportNotFound, got {:?}", other),
    }

    let identifier = "Missing";
    let start = source
        .find(identifier)
        .expect("source names it in the header");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + identifier.len()),
        "the caret must sit under the exposed name alone, not the whole header"
    );
}

// ── Scenario 7a: re-exporting an imported name (`BUG-31`) ───────────────────

const REEXPORT_WIDGET: &str = indoc::indoc! {r#"
    module Widget exposing (Size(..), label)

    type Size
      = Small

    label : Size
    label = Small
"#};

/// The interfaces a module importing `Widget` is checked against.
fn interfaces_with_widget() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    publish(REEXPORT_WIDGET, &mut interfaces);
    interfaces
}

/// A value an `import ... exposing (...)` brought in is not one the importing module
/// declares, so exposing it is `ExportNotFound`, underlined at the exposed name. A value
/// the module declares itself, beside it in the same header, is still exposed.
///
/// Mutation-checked by accepting `ValueType::Foreign(..)` in `do_exports`' `Lower` arm
/// (the check the arm made before this, `find_value(..).is_some()`): the module
/// canonicalizes without an error and this goes red.
#[test]
fn exposing_an_imported_value_is_an_error() {
    let source = indoc::indoc! {r#"
        module Facade exposing (label, own)

        import Widget exposing (label)

        own : Int
        own = 1
    "#};
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let [error @ canonical::Error::ExportNotFound(name, canonical::ExportType::Value, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a value, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "label");
    assert_eq!(sole_label(error), nth_range(source, "label", 0));

    let interface = module.to_interface(None);
    assert!(interface.values.contains_key(&"own".into()));
    assert!(!interface.values.contains_key(&"label".into()));
}

/// The same for a name two unqualified imports both bring in, which the environment holds
/// as `ValueType::Foreigns`.
///
/// Mutation-checked by accepting `ValueType::Foreigns(..)` in `do_exports`' `Lower` arm:
/// the module canonicalizes without an error and this goes red.
#[test]
fn exposing_a_value_two_imports_bring_in_is_an_error() {
    let mut interfaces = interfaces_with_widget();
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (label)

            label : Int
            label = 1
        "#},
        &mut interfaces,
    );

    let source = indoc::indoc! {r#"
        module Facade exposing (label)

        import Widget exposing (label)
        import Gadget exposing (label)
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ExportNotFound(name, canonical::ExportType::Value, _, _)]
                if name.as_str() == "label"
        ),
        "got {:?}",
        errors
    );
}

/// A type an import brought in is not one the importing module declares, with either
/// spelling of the entry: the error names the entry's own `ExportType`, and underlines
/// the whole entry, `(..)` included.
///
/// Mutation-checked by making `declares_type` answer `find_type(name).is_some()` (the
/// check `do_exports` made before this): both modules canonicalize and this goes red.
#[test]
fn exposing_an_imported_type_is_an_error() {
    let interfaces = interfaces_with_widget();

    let private = indoc::indoc! {r#"
        module Facade exposing (Size)

        import Widget exposing (Size)
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(private, &interfaces);
    let [error @ canonical::Error::ExportNotFound(name, canonical::ExportType::UnionPrivate, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a type, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Size");
    assert_eq!(sole_label(error), nth_range(private, "Size", 0));

    let public = indoc::indoc! {r#"
        module Facade exposing (Size(..))

        import Widget exposing (Size(..))
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(public, &interfaces);
    let [error @ canonical::Error::ExportNotFound(name, canonical::ExportType::UnionPublic, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a type, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Size");
    assert_eq!(sole_label(error), nth_range(public, "Size(..)", 0));
}

// ── A declaration against an unqualified import (`LANG-29`) ─────────────────

/// The one `DeclarationClashesWithImport` in `errors`, as its name, kind, the declaration's
/// span and the imports it names. Anything else in `errors` is a failure: a clash is the
/// only thing wrong with each module below.
fn sole_clash(
    errors: &[canonical::Error],
) -> (
    &str,
    canonical::ClashKind,
    NodeSpan,
    &[canonical::ImportedName],
) {
    match errors {
        [
            canonical::Error::DeclarationClashesWithImport {
                name,
                kind,
                declaration,
                imports,
            },
        ] => (name.as_str(), *kind, *declaration, imports.as_slice()),
        other => panic!("expected one DeclarationClashesWithImport, got {:?}", other),
    }
}

/// The byte range a span covers.
fn range_of_span(span: NodeSpan) -> std::ops::Range<usize> {
    span.span().expect("the span has a position").to_range()
}

/// A value an `exposing` entry imports and the module also declares is an error, at the
/// declaration, with the entry as the secondary label — and the declaration is the one a
/// reference resolves to, so the clash is the only error. `label` is never used, which is
/// what the check being made before any body is read is for.
///
/// Mutation-checked by emptying `import_clashes`' result in `canonicalize_recovering`: the
/// module canonicalizes without an error, which is what it did before `LANG-29`.
#[test]
fn declaring_a_value_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (x)

        import Widget exposing (label)

        label : Int
        label = 1

        x : Int
        x = 2
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "label");
    assert_eq!(kind, canonical::ClashKind::Value);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "label : Int", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Entry(entry) = import.via else {
        panic!("expected the entry, got {:?}", import.via);
    };
    assert_eq!(range_of_span(entry), nth_range(source, "label", 0));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        errors[0].message(),
        "`label` is declared in this module and also imported unqualified"
    );
    assert_eq!(
        label_ranges(&errors[0]),
        vec![
            (true, nth_range(source, "label : Int", 0)),
            (false, nth_range(source, "label", 0)),
        ]
    );
}

/// A type an `exposing` entry imports and the module also declares is the same error, as a
/// type, with the declaration as the primary label.
///
/// Mutation-checked by dropping the `ClashKind::Type` arm of `import_clashes`' providers
/// (making it return no provider): the module canonicalizes without an error.
#[test]
fn declaring_a_type_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Size)

        import Widget exposing (Size)

        type Size
          = Big
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "Size");
    assert_eq!(kind, canonical::ClashKind::Type);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "type Size\n  = Big", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    assert!(matches!(import.via, canonical::ImportedVia::Entry(_)));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        errors[0].message(),
        "the type `Size` is declared in this module and also imported unqualified"
    );
    assert_eq!(
        label_ranges(&errors[0]),
        vec![
            (true, nth_range(source, "type Size\n  = Big", 0)),
            // The first `Size` is the header's; the second is the `exposing` entry.
            (false, nth_range(source, "Size", 1)),
        ]
    );
}

/// `exposing (..)` collides the same way, and with no entry to point at the secondary label
/// is the `import` line. The message names the colliding name, which is the only thing that
/// says which of the module's declarations it is.
///
/// Mutation-checked by making `via` return `None` for `Exposing::Open`: the open import is
/// not reported and the module canonicalizes.
#[test]
fn declaring_a_value_an_open_import_exposes_is_an_error_at_the_import_line() {
    let source = indoc::indoc! {r#"
        module Main exposing (y)

        import Widget exposing (..)

        label : Size
        label = Small

        y : Size
        y = label
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "label");
    assert_eq!(kind, canonical::ClashKind::Value);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "label : Size", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    let canonical::ImportedVia::Line(line) = import.via else {
        panic!("expected the import line, got {:?}", import.via);
    };
    assert_eq!(
        range_of_span(line),
        nth_range(source, "import Widget exposing (..)", 0)
    );

    use zelkova_compiler::PhaseError;
    assert!(
        errors[0].message().contains("`label`"),
        "{}",
        errors[0].message()
    );
    assert_eq!(
        label_ranges(&errors[0]),
        vec![
            (true, nth_range(source, "label : Size", 0)),
            (false, nth_range(source, "import Widget exposing (..)", 0)),
        ]
    );
}

/// A value two imports expose is one clash naming both, so the module is told about every
/// provider of the name at once.
///
/// Mutation-checked by returning only the first candidate of `ValueType::Foreigns` in
/// `value_providers`: one import is named and this goes red.
#[test]
fn a_clash_with_a_value_two_imports_expose_names_both() {
    let mut interfaces = interfaces_with_widget();
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (label)

            label : Int
            label = 1
        "#},
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Main exposing (x)

        import Widget exposing (label)
        import Gadget exposing (label)

        label : Int
        label = 2

        x : Int
        x = 3
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let (name, _, _, imports) = sole_clash(&errors);
    assert_eq!(name, "label");
    let mut modules: Vec<_> = imports
        .iter()
        .map(|import| import.module.name().as_str().to_owned())
        .collect();
    modules.sort();
    assert_eq!(modules, vec!["Gadget", "Widget"]);
}

/// A class member is a top-level value of its module, so it clashes with an import as a
/// function does.
///
/// Mutation-checked by dropping `members` from the chain in `import_clashes`: the module
/// canonicalizes without a clash.
#[test]
fn declaring_a_class_member_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Named(..))

        import Widget exposing (label)

        class Named a where
          label : a -> Int
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let clashes: Vec<_> = errors
        .iter()
        .filter(|error| matches!(error, canonical::Error::DeclarationClashesWithImport { .. }))
        .collect();
    assert_eq!(clashes.len(), 1, "got {:?}", errors);
    let canonical::Error::DeclarationClashesWithImport { name, kind, .. } = clashes[0] else {
        unreachable!()
    };
    assert_eq!(name.as_str(), "label");
    assert_eq!(*kind, canonical::ClashKind::Value);
}

/// A class member an import brings in with its class, because the list names the class and
/// not the member, is a clash at the `import` line, and the note says to drop the class: the
/// line never lists the member, so leaving it out of the list cannot help.
///
/// Mutation-checked by making `via` return `None` for an `exposing` list with no entry for
/// the name: no clash is reported and this goes red. Mapping the case back to
/// `ImportedVia::Line` turns the note assertion red.
#[test]
fn declaring_a_member_an_imported_class_brings_in_is_an_error_at_the_import_line() {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (Named)

            class Named a where
              label : a -> Int
        "#},
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Main exposing (label)

        import Gadget exposing (Named)

        label : Int
        label = 1
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let (name, kind, _, imports) = sole_clash(&errors);
    assert_eq!(name, "label");
    assert_eq!(kind, canonical::ClashKind::Value);
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    let canonical::ImportedVia::Class(line) = import.via else {
        panic!("expected the import line, got {:?}", import.via);
    };
    assert_eq!(
        range_of_span(line),
        nth_range(source, "import Gadget exposing (Named)", 0)
    );

    use zelkova_compiler::PhaseError;
    let notes = errors[0].notes();
    assert!(
        notes.iter().any(|note| note.contains("drop that class")),
        "{:?}",
        notes
    );
    assert!(
        !notes.iter().any(|note| note.contains("leaving out")),
        "{:?}",
        notes
    );
}

/// The scalar interfaces with a value `not` added to `Basics`, which the hand-built
/// `Basics` of `support` does not declare.
fn interfaces_with_basics_not() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut donor = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Donor exposing (not)

            not : Int -> Int
            not n = n
        "#},
        &mut donor,
    );
    let not: zelkova_compiler::name::Name = "not".into();
    let signature = donor[&"Donor".into()].values[&not].clone();
    let mut interfaces = scalar_interfaces();
    if let Some(basics) = interfaces.get_mut(&"Basics".into()) {
        basics.values.insert(not, signature);
    }
    interfaces
}

/// A name the default imports supply is not in the scope a declaration clashes with: a
/// module declaring its own `Int` and its own `not` is accepted, as
/// [*Scalar types*](https://francois.monniot.eu/zelkova-lang/spec/types.html#scalar-types) says of the type.
///
/// Mutation-checked by treating a `via` of no line as `ImportedVia::Line` of the default
/// import's span: both declarations are reported.
#[test]
fn declaring_a_name_the_default_imports_supply_is_not_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Int, answer, not)

        type Int
          = Answer

        answer : Int
        answer = Answer

        not : Int -> Int
        not n = n
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_basics_not());

    assert!(errors.is_empty(), "got {:?}", errors);
}

/// A written import of a default module is an ordinary import for the clash rule: it
/// replaces the implicit entry, so declaring a name it exposes is an error where the same
/// declaration under the implicit import is not.
///
/// Mutation-checked by having `via` return `None` for the modules of the default import
/// list: the written line is not named, no clash is reported and this goes red.
#[test]
fn declaring_a_name_a_written_import_of_a_default_module_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (not)

        import Basics exposing (..)

        not : Int -> Int
        not n = n
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_basics_not());

    let (name, kind, _, imports) = sole_clash(&errors);
    assert_eq!(name, "not");
    assert_eq!(kind, canonical::ClashKind::Value);
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Basics");
    assert!(matches!(import.via, canonical::ImportedVia::Line(_)));
}

/// A value an import brings in only qualified is not in the scope a declaration clashes
/// with: `import Widget` makes `Widget.label` and leaves `label` free.
///
/// Mutation-checked by having `value_providers` match a name on its last dotted segment:
/// `Widget.label` is found under `label` and the module is rejected.
#[test]
fn declaring_a_name_an_import_only_exposes_qualified_is_not_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (label)

        import Widget

        label : Int
        label = 1
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    assert!(errors.is_empty(), "got {:?}", errors);
}

/// A module that both imports a name unqualified and declares it is rejected, so the
/// facade it would have exposed is not built. The declaration still takes the name — a
/// reference resolves to it — so the clash is the only error, and `exposing` finds the
/// declaration where it looks for one.
///
/// Mutation-checked by making `insert_top_level_value` and `insert_declared_type` keep
/// an entry an import already put under the name (`entry(..).or_insert(..)`): the import
/// wins, both entries become `ExportNotFound` beside the clashes, and this goes red.
#[test]
fn a_clash_leaves_the_declaration_as_the_name() {
    let source = indoc::indoc! {r#"
        module Facade exposing (Size(..), label)

        import Widget exposing (Size(..), label)

        type Size
          = Big

        label : Size
        label = Big
    "#};
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget());

    let mut clashes: Vec<_> = errors
        .iter()
        .map(|error| match error {
            canonical::Error::DeclarationClashesWithImport { name, kind, .. } => {
                (name.as_str().to_owned(), *kind)
            }
            other => panic!("expected only clashes, got {:?}", other),
        })
        .collect();
    clashes.sort_by(|a, b| a.0.cmp(&b.0));
    assert_eq!(
        clashes,
        vec![
            ("Size".to_owned(), canonical::ClashKind::Type),
            ("label".to_owned(), canonical::ClashKind::Value),
        ]
    );

    let interface = module.to_interface(None);
    let facade_size = interface
        .unions
        .get(&"Size".into())
        .expect("the declared `Size` is exposed");
    assert_eq!(facade_size.variants.len(), 1);
    assert_eq!(facade_size.variants[0].name.as_str(), "Big");
    assert!(interface.values.contains_key(&"label".into()));
}

/// The interfaces a module importing an operator from `Widget` is checked against: a
/// `Widget` that declares `(+++)` and exposes only the operator.
fn interfaces_with_infix_widget() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Widget exposing ((+++))

            join : Int -> Int -> Int
            join a _ = a

            infix left 5 (+++) = join
        "#},
        &mut interfaces,
    );
    interfaces
}

/// An operator an import brought in is not one the importing module declares, whether the
/// import names it (`exposing ((+++))`) or opens the module (`exposing (..)`): exposing
/// it is `ExportNotFound` for an `Infix`, underlined at the entry, and it is not in the
/// module's interface.
///
/// Mutation-checked by making `declared_infix` answer `find_infix(name)` unfiltered (the
/// check `do_exports`' `Operator` arm made before this): both modules canonicalize
/// without an error and this goes red.
#[test]
fn exposing_an_imported_operator_is_an_error() {
    let interfaces = interfaces_with_infix_widget();

    for import in ["exposing ((+++))", "exposing (..)"] {
        let source = format!(
            "module Facade exposing ((+++))\n\nimport Widget {}\n",
            import
        );
        let canonical::Canonicalized { module, errors } =
            canonicalize_recovering_with_interfaces(&source, &interfaces);

        let [error @ canonical::Error::ExportNotFound(name, canonical::ExportType::Infix, _, _)] =
            errors.as_slice()
        else {
            panic!(
                "`import Widget {}`: expected one ExportNotFound for an operator, got {:?}",
                import, errors
            );
        };
        assert_eq!(name.as_str(), "+++");
        assert_eq!(sole_label(error), nth_range(&source, "(+++)", 0));
        assert!(
            !module
                .to_interface(None)
                .infixes
                .contains_key(&"+++".into())
        );
    }
}

/// An operator the module declares itself, beside an import of another, is still exposed,
/// and is the one in the interface.
///
/// Mutation-checked by making `declared_infix` answer `None`: the declared operator
/// becomes `ExportNotFound` and this goes red.
#[test]
fn exposing_a_declared_operator_is_still_accepted() {
    let source = indoc::indoc! {r#"
        module Facade exposing ((+++), (<+>))

        import Widget exposing ((+++))

        join : Int -> Int -> Int
        join a _ = a

        infix left 5 (<+>) = join
    "#};
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_infix_widget());

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ExportNotFound(name, canonical::ExportType::Infix, _, _)]
                if name.as_str() == "+++"
        ),
        "only the imported operator is refused, got {:?}",
        errors
    );
    assert!(
        module
            .to_interface(None)
            .infixes
            .contains_key(&"<+>".into())
    );
}

/// The notes of `error`, which for an `ExportNotFound` is the one line naming the modules an
/// import took the name from, or none.
fn export_notes(error: &canonical::Error) -> Vec<String> {
    use zelkova_compiler::PhaseError;

    error.notes()
}

/// A name an import brought in is refused with a note naming the module it came from
/// (`ERR-24`): the label alone, "not declared anywhere in this module", reads as wrong
/// beside the `import` line. One entry of each kind: a value named by the import, a value
/// an open import brings in, both spellings of a type, a class and an operator.
///
/// Mutation-checked by deleting the `ExportNotFound` arm of `notes()`: every assertion on
/// the note goes red. Making the raise sites pass `None` goes red the same way.
#[test]
fn exposing_an_imported_name_says_where_it_came_from() {
    let interfaces = interfaces_with_widget();
    let note = |name: &str| {
        vec![format!(
            "`{}` is imported from `Widget`; a module exposes only what it declares itself",
            name
        )]
    };

    let cases = [
        // (header entry, import, name, kind)
        (
            "label",
            "exposing (label)",
            "label",
            canonical::ExportType::Value,
        ),
        (
            "label",
            "exposing (..)",
            "label",
            canonical::ExportType::Value,
        ),
        (
            "Size",
            "exposing (Size)",
            "Size",
            canonical::ExportType::UnionPrivate,
        ),
        (
            "Size",
            "exposing (..)",
            "Size",
            canonical::ExportType::UnionPrivate,
        ),
        (
            "Size(..)",
            "exposing (Size(..))",
            "Size",
            canonical::ExportType::UnionPublic,
        ),
    ];
    for (entry, import, name, kind) in cases {
        let source = format!(
            "module Facade exposing ({})\n\nimport Widget {}\n",
            entry, import
        );
        let canonical::Canonicalized { errors, .. } =
            canonicalize_recovering_with_interfaces(&source, &interfaces);
        let [error @ canonical::Error::ExportNotFound(found, found_kind, modules, _)] =
            errors.as_slice()
        else {
            panic!(
                "`import Widget {}` exposing `{}`: got {:?}",
                import, entry, errors
            );
        };
        assert_eq!(found.as_str(), name);
        assert_eq!(*found_kind, kind);
        let [(module, origin)] = modules.as_slice() else {
            panic!(
                "`{}` via `{}`: expected one module, got {:?}",
                entry, import, modules
            );
        };
        assert_eq!(module.name().to_string(), "Widget");
        assert_eq!(*origin, canonical::ImportOrigin::Written);
        assert_eq!(
            export_notes(error),
            note(name),
            "`{}` via `{}`",
            entry,
            import
        );
    }

    // An operator is imported from the module that wrote its `infix`.
    for import in ["exposing ((+++))", "exposing (..)"] {
        let source = format!(
            "module Facade exposing ((+++))\n\nimport Widget {}\n",
            import
        );
        let canonical::Canonicalized { errors, .. } =
            canonicalize_recovering_with_interfaces(&source, &interfaces_with_infix_widget());
        let [error @ canonical::Error::ExportNotFound(_, canonical::ExportType::Infix, modules, _)] =
            errors.as_slice()
        else {
            panic!("`import Widget {}`: got {:?}", import, errors);
        };
        assert_eq!(modules.len(), 1, "`import Widget {}`", import);
        assert_eq!(
            export_notes(error),
            note("+++"),
            "`import Widget {}`",
            import
        );
    }
}

/// A class an import brought in carries the same note, naming the module that declares it.
///
/// Mutation-checked by passing `None` for the module at the `Class` raise site in
/// `do_exports`: the note disappears and this goes red.
#[test]
fn exposing_an_imported_class_says_where_it_came_from() {
    let mut interfaces = scalar_interfaces();
    publish(EQ, &mut interfaces);

    let source = indoc::indoc! {r#"
        module K exposing (Eq)

        import E exposing (Eq)
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    let [error @ canonical::Error::ExportNotFound(_, canonical::ExportType::Class, modules, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a class, got {:?}", errors);
    };
    assert_eq!(modules.len(), 1);
    assert_eq!(
        export_notes(error),
        vec!["`Eq` is imported from `E`; a module exposes only what it declares itself"]
    );
}

/// A name nothing brought in has no module to name, so it gets no note: the label says all
/// there is to say. A value two imports both bring in is refused with a note naming both,
/// in the order of their names (`ERR-30`), because the label alone, "not declared
/// anywhere in this module", reads as wrong beside two `import` lines that name the value;
/// three or more are listed with the last joined by "and". The imports are written out of
/// name order, so a note that followed the order the environment keeps them in goes red.
///
/// Mutation-checked by making `imported_value_modules` answer an empty list for
/// `ValueType::Foreigns`: the ambiguous cases lose their note and go red; by having it
/// answer a module for a name no import brought in: the undeclared half grows a note and
/// goes red; and by having `name_list` join the candidates with ", " alone, which turns
/// the wording of both ambiguous cases red.
#[test]
fn exposing_a_name_names_every_import_that_brought_it_in() {
    let undeclared = indoc::indoc! {r#"
        module Test exposing (nonexistent)
        x = 42
    "#};
    let errors = canonicalize_standalone(undeclared).expect_err("an undeclared name");
    let [error @ canonical::Error::ExportNotFound(_, _, modules, _)] = errors.as_slice() else {
        panic!("expected one ExportNotFound, got {:?}", errors);
    };
    assert!(modules.is_empty());
    assert!(export_notes(error).is_empty());

    let mut interfaces = interfaces_with_widget();
    for module in ["Gadget", "Trinket"] {
        publish(
            &format!(
                "module {} exposing (label)\n\nlabel : Int\nlabel = 1\n",
                module
            ),
            &mut interfaces,
        );
    }

    let cases = [
        (
            "import Widget exposing (label)\nimport Gadget exposing (label)\n",
            "`label` is imported from `Gadget` and `Widget`; a module exposes only what it declares itself",
        ),
        (
            "import Widget exposing (label)\nimport Gadget exposing (label)\nimport Trinket exposing (label)\n",
            "`label` is imported from `Gadget`, `Trinket` and `Widget`; a module exposes only what it declares itself",
        ),
    ];
    for (imports, note) in cases {
        let source = format!("module Facade exposing (label)\n\n{}", imports);
        let canonical::Canonicalized { errors, .. } =
            canonicalize_recovering_with_interfaces(&source, &interfaces);
        let [error @ canonical::Error::ExportNotFound(_, canonical::ExportType::Value, _, _)] =
            errors.as_slice()
        else {
            panic!("expected one ExportNotFound for a value, got {:?}", errors);
        };
        assert_eq!(export_notes(error), vec![note], "{}", imports);
    }
}

/// A value one `exposing` list names twice reaches the environment as two entries of the
/// same module, which is no reason to name that module twice: `import Widget exposing
/// (label, label)` beside `import Gadget exposing (label)` is imported from `Gadget` and
/// `Widget`, each once (`ERR-30`).
///
/// Mutation-checked by removing the `dedup()` in `imported_value_modules`: the note reads
/// "`Gadget`, `Widget` and `Widget`" and this goes red.
#[test]
fn a_repeated_exposing_entry_names_its_module_once() {
    let mut interfaces = interfaces_with_widget();
    publish(
        "module Gadget exposing (label)\n\nlabel : Int\nlabel = 1\n",
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Facade exposing (label)

        import Widget exposing (label, label)
        import Gadget exposing (label)
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    let [error @ canonical::Error::ExportNotFound(_, canonical::ExportType::Value, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a value, got {:?}", errors);
    };
    assert_eq!(
        export_notes(error),
        vec![
            "`label` is imported from `Gadget` and `Widget`; a module exposes only what it declares itself"
        ]
    );
}

/// An import the default list supplied is not one the file wrote, so the note says so
/// rather than send the reader looking for the line: "imported from `Widget`, and
/// implicitly from `Basics`" for a value `Widget` and the default `Basics` both expose,
/// "imported implicitly from `Char`" for a type only a default import brought in, and no
/// "implicitly" for what the file imported itself (`ERR-30`, the split `SPEC-32` makes
/// for an ambiguous name).
///
/// Mutation-checked by having `imported_from` treat every origin as written: the first
/// case loses its "implicitly" and this goes red.
#[test]
fn a_name_a_default_import_brought_in_is_called_implicit() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    publish(
        "module Basics exposing (identity)\n\nidentity : a -> a\nidentity x = x\n",
        &mut interfaces,
    );
    publish(
        "module Widget exposing (identity)\n\nidentity : a -> a\nidentity x = x\n",
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Facade exposing (identity)

        import Widget exposing (identity)
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    let [error @ canonical::Error::ExportNotFound(_, canonical::ExportType::Value, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound for a value, got {:?}", errors);
    };
    assert_eq!(
        error.notes(),
        vec![
            "`identity` is imported from `Widget`, and implicitly from `Basics`; a module exposes only what it declares itself"
        ]
    );

    let source = indoc::indoc! {r#"
        module Facade exposing (Char)

        x : Int
        x = 1
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    let [error @ canonical::Error::ExportNotFound(_, _, _, _)] = errors.as_slice() else {
        panic!("expected one ExportNotFound, got {:?}", errors);
    };
    assert_eq!(
        error.notes(),
        vec![
            "`Char` is imported implicitly from `Char`; a module exposes only what it declares itself"
        ]
    );
}

// ── Scenario 7b: an exposed value with no annotation (`BUG-14`) ─────────────

/// `SPEC-5`: a value named in the `exposing` list must carry a type
/// annotation. `label` has none, so exposing it is rejected at the
/// declaration rather than silently dropped from the interface.
///
/// Mutation-checked: dropping the `values.get(name)` match arm in
/// `do_exports`'s `Lower` case (falling straight through to
/// `Ok((name.clone(), ExportType::Value))`, the pre-fix behaviour) turns this
/// red — `canonicalize_standalone` starts returning `Ok` again.
#[test]
fn exposed_value_without_annotation_is_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (label)
        label = 1
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("exposing an unannotated value must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ExportedValueNotAnnotated(name, _, _) => {
            assert_eq!(name.as_str(), "label");
        }
        other => panic!("expected ExportedValueNotAnnotated, got {:?}", other),
    }

    // Primary label under the name in the `exposing` list; secondary under
    // the declaration itself, which is `Value::span()` — the whole
    // `label = 1` line, annotation and body together (there is none of the
    // former here), not just the name.
    let identifier = "label";
    let header_start = source
        .find(identifier)
        .expect("source names it in the header");
    let declaration = "label = 1";
    let declaration_start = source
        .find(declaration)
        .expect("source declares it on its own line");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 2, "expected two labels, got {:?}", labels);
    assert!(labels[0].primary, "the first label must be the primary one");
    assert_eq!(
        labels[0].span.to_range(),
        header_start..(header_start + identifier.len()),
        "the primary caret must sit under the name in the exposing list"
    );
    assert!(!labels[1].primary, "the second label must be secondary");
    assert_eq!(
        labels[1].span.to_range(),
        declaration_start..(declaration_start + declaration.len()),
        "the secondary caret must sit under the declaration itself"
    );
}

/// The same declaration, kept private: `SPEC-5` only constrains what crosses
/// the module boundary, so an unannotated value that nothing exposes still
/// compiles.
#[test]
fn private_value_without_annotation_compiles() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        label = 1
    "#};

    let module = canonicalize_standalone(source)
        .expect("a private, unannotated declaration must still compile");
    assert_eq!(
        module.values.get(&"label".into()).unwrap(),
        &canonical::Value::Value {
            spans: DeclarationSpans::none(),
            name: "label".into(),
            patterns: vec![],
            body: c_int(1),
        }
    );
}

/// `exposing (..)` exposes every top-level declaration, so `SPEC-5` applies
/// to all of them — not just a name written out individually. There is no
/// per-name span to blame here (`Exposing::Open` carries none), so the
/// declaration itself is the error's only label.
///
/// Mutation-checked: replacing the `Open` arm's `collect_accumulate` check
/// with a bare `Ok(Exports::Everything)` (the pre-fix behaviour) turns this
/// red.
#[test]
fn open_exposing_with_unannotated_declaration_is_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        label = 1
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("exposing (..) over an unannotated declaration must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ExportedValueNotAnnotated(name, exposed_span, declared_span) => {
            assert_eq!(name.as_str(), "label");
            assert_eq!(
                exposed_span.span(),
                None,
                "exposing (..) names nothing individually, so there is no exposing-list span"
            );
            assert!(
                declared_span.span().is_some(),
                "the declaration's own span must still be real"
            );
        }
        other => panic!("expected ExportedValueNotAnnotated, got {:?}", other),
    }
}

// ── An exposed operator's backing function must be annotated (`BUG-32`) ─────

/// The one `ExportedValueNotAnnotated` in `errors`: the function it names, and the byte
/// ranges of its labels, primary first.
fn unannotated_function(
    errors: &[canonical::Error],
) -> (String, Vec<(bool, std::ops::Range<usize>)>) {
    let [error @ canonical::Error::ExportedValueNotAnnotated(name, _, _)] = errors else {
        panic!("expected one ExportedValueNotAnnotated, got {:?}", errors);
    };
    (name.as_str().to_owned(), label_ranges(error))
}

/// `exposing ((+++))` publishes the backing function's type beside the operator, so a
/// function with no annotation is refused where the operator is exposed: the error names
/// the function, the primary label sits under the operator in the `exposing` list, and
/// the secondary one under the function's declaration.
///
/// Mutation-checked by making the `Operator` arm of `do_exports` answer
/// `Ok((name.clone(), ExportType::Infix))` once `declared_infix` finds the entry (the arm
/// before this check): `add` is dropped from the interface with no error, and
/// `canonicalize_standalone` returns `Ok`.
#[test]
fn exposed_operator_with_unannotated_function_is_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ((+++))

        add a b = a

        infix left 6 (+++) = add
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("exposing an operator over an unannotated function must not compile");

    let (function, labels) = unannotated_function(&errors);
    assert_eq!(function, "add");
    assert_eq!(
        labels,
        vec![
            (true, nth_range(source, "(+++)", 0)),
            (false, nth_range(source, "add a b = a", 0)),
        ]
    );
}

/// The operator's entry is the one refused: it is not in the interface the module still
/// publishes, and neither is the function.
///
/// Mutation-checked together with the test above, by the same change.
#[test]
fn an_operator_refused_for_its_function_is_left_out_of_the_interface() {
    let source = indoc::indoc! {r#"
        module Test exposing ((+++))

        add a b = a

        infix left 6 (+++) = add
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    unannotated_function(&errors);

    let interface = module.to_interface(None);
    assert!(!interface.infixes.contains_key(&"+++".into()));
    assert!(!interface.infix_functions.contains_key(&"add".into()));
    assert!(!interface.values.contains_key(&"add".into()));
}

/// A backing function that is unannotated and whose body also failed to canonicalize is
/// as unannotated as a sound one, and is refused the same way.
///
/// Mutation-checked by removing the `unannotated_broken` lookup from
/// `unannotated_declaration`: the declaration is neither in `values` nor annotated, the
/// operator is accepted, and the `ExportedValueNotAnnotated` assertion goes red.
#[test]
fn exposed_operator_with_unannotated_broken_function_is_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ((+++))

        add a b = a <+> b

        infix left 6 (+++) = add
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());

    // The body's own error is reported too; the one under test is the annotation's.
    let error = errors
        .iter()
        .find(|error| matches!(error, canonical::Error::ExportedValueNotAnnotated(..)))
        .unwrap_or_else(|| panic!("expected ExportedValueNotAnnotated, got {:?}", errors));
    assert!(matches!(
        error,
        canonical::Error::ExportedValueNotAnnotated(name, _, _) if name.as_str() == "add"
    ));
    assert_eq!(
        label_ranges(error)[0],
        (true, nth_range(source, "(+++)", 0))
    );
}

/// An annotated function beside an exposed operator is accepted, and its type reaches the
/// interface as the operator's.
#[test]
fn exposed_operator_with_annotated_function_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing ((+++))

        add : Int -> Int -> Int
        add a _ = a

        infix left 6 (+++) = add
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    assert!(errors.is_empty(), "got {:?}", errors);

    let interface = module.to_interface(None);
    assert!(interface.infixes.contains_key(&"+++".into()));
    assert!(interface.infix_functions.contains_key(&"add".into()));
}

/// An operator the module keeps to itself needs its function annotated too: one error,
/// labelled on the function and on the `infix` declaration. The operator is kept.
///
/// Mutation-checked by not pushing `InfixFunctionNotAnnotated` in `do_infixes`: no error
/// is reported and the pattern fails.
#[test]
fn private_operator_with_unannotated_function_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (answer)

        add a b = a

        infix left 6 (+++) = add

        answer : Int
        answer = 1 +++ 2
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    let [error @ canonical::Error::InfixFunctionNotAnnotated(operator, function, ..)] =
        errors.as_slice()
    else {
        panic!("expected one InfixFunctionNotAnnotated, got {:?}", errors);
    };
    assert_eq!(operator.as_str(), "+++");
    assert_eq!(function.as_str(), "add");
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "add a b = a")),
            (false, range_of(source, "infix left 6 (+++) = add")),
        ]
    );
    assert!(module.infixes.contains_key(&"+++".into()));
}

/// A function of fewer than two arguments cannot be an operator's: the error is on the
/// annotation, the operator is dropped, and a use of it adds no second error.
///
/// Mutation-checked by changing `arguments < 2` in `do_infixes` to `arguments < 0`, which
/// reports nothing, and by calling `env.insert_local_infix` before the error is returned,
/// which lets the header export `(+)`.
#[test]
fn an_operator_over_a_function_of_fewer_than_two_arguments_is_an_error() {
    for (annotation, takes) in [("Flag", "none"), ("Flag -> Flag", "one")] {
        let source = format!(
            "module Test exposing ((+))\n\ntype Flag\n  = On\n\ninfix left 6 (+) = zero\n\n\
             zero : {annotation}\nzero = On\n\nuse = On + On\n"
        );

        let canonical::Canonicalized { module, errors } =
            canonicalize_recovering_with_interfaces(&source, &HashMap::new());
        let [error @ canonical::Error::InfixFunctionNotBinary(..)] = errors.as_slice() else {
            panic!("expected one InfixFunctionNotBinary, got {:?}", errors);
        };
        use zelkova_compiler::PhaseError;
        assert_eq!(
            error.message(),
            format!(
                "the infix operator `+` needs a function of two arguments, \
                 but the type of `zero` takes {takes}"
            )
        );
        assert_eq!(
            label_ranges(error),
            vec![
                (true, range_of(&source, &format!("zero : {annotation}"))),
                (false, range_of(&source, "infix left 6 (+) = zero")),
            ]
        );
        assert!(module.infixes.is_empty());
        let canonical::Exports::Specifics(exports) = &module.exports else {
            panic!("the header lists what it exposes");
        };
        assert!(exports.is_empty(), "got {:?}", exports);
    }
}

/// A member of a class is judged by its signature in the class body.
///
/// Mutation-checked by dropping the `member` branch of `do_infixes`' `annotation`: the
/// member then has no annotation and nothing is reported.
#[test]
fn an_operator_over_a_member_of_fewer_than_two_arguments_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Zero a where
          zero : a -> a

        infix left 6 (+) = zero
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let [error @ canonical::Error::InfixFunctionNotBinary(_, _, 1, ..)] = errors.as_slice() else {
        panic!("expected one InfixFunctionNotBinary, got {:?}", errors);
    };
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "zero : a -> a")),
            (false, range_of(source, "infix left 6 (+) = zero")),
        ]
    );
}

/// A function whose annotation did not parse is not also reported as having none.
///
/// Mutation-checked by dropping the `unparsed` test before `InfixFunctionNotAnnotated` is
/// pushed: it is then reported for `add`.
#[test]
fn a_function_with_an_unparsed_annotation_is_not_reported_as_unannotated() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = add

        add : ->
        add a b = a
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_partly_parsed(source, &HashMap::new());
    assert!(
        !errors
            .iter()
            .any(|error| matches!(error, canonical::Error::InfixFunctionNotAnnotated(..))),
        "got {:?}",
        errors
    );
}

/// `exposing (..)` reaches the same function through `values`, which the `Open` arm
/// already checks: one error, naming the function, with no exposing-list position.
#[test]
fn open_exposing_with_an_operator_over_an_unannotated_function_is_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        add a b = a

        infix left 6 (+++) = add
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("exposing (..) over an unannotated function must not compile");

    let (function, labels) = unannotated_function(&errors);
    assert_eq!(function, "add");
    assert_eq!(labels, vec![(true, nth_range(source, "add a b = a", 0))]);
}

// ── Scenario 8: `module foreign` facade ──────────────────────────────────────

#[test]
fn foreign_facade_module() {
    // `add` is `unsafe` — LANG-68 holds an *unmarked* facade to a
    // `Task (Result Failure a)` result, and this scenario is about the
    // placeholder `Value::TypedValue` a facade builds, not that check.
    let source = indoc::indoc! {r#"
        module foreign Test exposing (add)
        unsafe add : Int -> Int -> Int
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    // A facade's values get a placeholder body of `Unit` (see TODO in
    // canonical/mod.rs — the compiler doesn't yet have a dedicated binding
    // expression variant).
    assert_eq!(
        module.values.get(&"add".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: true,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "add".into(),
            patterns: vec![],
            body: canonical::Expression::bare(canonical::ExpressionKind::Unit),
            tpe: canonical::Type::Arrow(
                Box::new(int_t()),
                Box::new(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()))),
            ),
        }
    );
}

// ── Scenario 9: Unknown constructor in a pattern is a diagnostic, not a panic ─

#[test]
fn unknown_constructor_pattern_is_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Color = Red | Green | Blue
        isRed : Color -> Bool
        isRed c =
          case c of
            Purple -> true
            _ -> false
    "#};

    let errors = canonicalize_standalone(source).expect_err("unknown constructor should error");
    // It is one error among several: nothing is imported, so `Bool`, `true` and `false`
    // do not resolve either.
    assert!(
        format!("{:?}", errors).contains("VariantNotFound"),
        "expected a VariantNotFound error, got {:?}",
        errors
    );
}

// ── Scenario 10: A declaration of several clauses ───────────────────────────
//
// `docs/spec/declarations.md#clauses`. The clauses become one `case` over fresh
// parameters, which is what these tests read back: `$clause$0`, `$clause$1`, … are the
// parameters, and the `case`'s branches are the clauses in the order written.

fn p_int(i: i64) -> canonical::Pattern {
    canonical::Pattern::bare(canonical::PatternKind::Int(i))
}

/// The `case` a declaration's clauses become, each branch marked as a clause.
fn c_case(
    scrutinee: canonical::Expression,
    branches: Vec<(canonical::Pattern, canonical::Expression)>,
) -> canonical::Expression {
    canonical::Expression::bare(canonical::ExpressionKind::Case(
        Box::new(scrutinee),
        branches
            .into_iter()
            .map(|(pattern, expression)| canonical::CaseBranch {
                pattern,
                expression,
                span: NodeSpan::none(),
                of_clause: true,
            })
            .collect(),
    ))
}

/// The parameter patterns and the body of the declaration `name`.
fn parameters_and_body(
    module: &canonical::Module,
    name: &str,
) -> (Vec<canonical::Pattern>, canonical::Expression) {
    match module.values.get(&name.into()) {
        Some(canonical::Value::Value { patterns, body, .. }) => (patterns.clone(), body.clone()),
        Some(canonical::Value::TypedValue { patterns, body, .. }) => (
            patterns
                .iter()
                .map(|(pattern, _)| pattern.clone())
                .collect(),
            body.clone(),
        ),
        None => panic!("no declaration `{}` in {:?}", name, module.values),
    }
}

/// The clauses of a declaration are the branches of one `case`, in the order they were
/// written, over one parameter a clause with one pattern is read against.
///
/// Mutation-checked in `clauses_body`: building the branches from `read.into_iter().rev()`
/// reverses the two branches below and the comparison goes red.
#[test]
fn the_clauses_of_a_declaration_are_the_branches_of_a_case_in_the_order_written() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int
        f 0 = 10
        f n = n
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        parameters_and_body(&module, "f"),
        (
            vec![p_var("$clause$0")],
            c_case(
                c_var_local("$clause$0"),
                vec![(p_int(0), c_int(10)), (p_var("n"), c_var_local("n"))],
            )
        )
    );
}

/// The same clauses written the other way round are the same branches the other way round:
/// the order is the source's and nothing is sorted.
#[test]
fn the_order_of_the_clauses_is_the_order_of_the_branches() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int
        f n = n
        f 0 = 10
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        parameters_and_body(&module, "f").1,
        c_case(
            c_var_local("$clause$0"),
            vec![(p_var("n"), c_var_local("n")), (p_int(0), c_int(10))],
        )
    );
}

/// Two or three parameters are matched as a tuple of fresh parameters, each clause's
/// patterns as the tuple pattern of the same size.
#[test]
fn the_parameters_of_two_and_three_are_matched_as_a_tuple() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        two : Int -> Int -> Int
        two 0 b = b
        two a _ = a

        three : Int -> Int -> Int -> Int
        three 0 b c = b
        three a _ _ = a
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    let (parameters, body) = parameters_and_body(&module, "two");
    assert_eq!(parameters, vec![p_var("$clause$0"), p_var("$clause$1")]);
    assert_eq!(
        body,
        c_case(
            c_tuple(Tuple::two(
                c_var_local("$clause$0"),
                c_var_local("$clause$1")
            )),
            vec![
                (p_tuple(Tuple::two(p_int(0), p_var("b"))), c_var_local("b")),
                (
                    p_tuple(Tuple::two(
                        p_var("a"),
                        canonical::Pattern::bare(canonical::PatternKind::Anything)
                    )),
                    c_var_local("a")
                ),
            ],
        )
    );

    let (parameters, body) = parameters_and_body(&module, "three");
    assert_eq!(
        parameters,
        vec![p_var("$clause$0"), p_var("$clause$1"), p_var("$clause$2")]
    );
    let canonical::ExpressionKind::Case(scrutinee, branches) = body.kind else {
        panic!("expected a case, got {:?}", body);
    };
    assert_eq!(
        *scrutinee,
        c_tuple(Tuple::three(
            c_var_local("$clause$0"),
            c_var_local("$clause$1"),
            c_var_local("$clause$2")
        ))
    );
    assert_eq!(branches.len(), 2);
}

/// More than three parameters are more than a tuple holds, so the third element of the
/// tuple is the tuple of the rest, in the scrutinee and in every branch alike.
///
/// Mutation-checked in `pack`: replacing the recursive call with `third` leaves the fourth
/// parameter out of the scrutinee, and the comparison goes red.
#[test]
fn more_than_three_parameters_nest_in_the_third_place_of_the_tuple() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        four : Int -> Int -> Int -> Int -> Int
        four 0 b c d = d
        four a b c d = a

        five : Int -> Int -> Int -> Int -> Int -> Int
        five 0 b c d e = e
        five a b c d e = a
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    let var = |i: usize| c_var_local(&format!("$clause${}", i));

    let (parameters, body) = parameters_and_body(&module, "four");
    assert_eq!(parameters.len(), 4);
    let canonical::ExpressionKind::Case(scrutinee, branches) = body.kind else {
        panic!("expected a case, got {:?}", body);
    };
    assert_eq!(
        *scrutinee,
        c_tuple(Tuple::three(
            var(0),
            var(1),
            c_tuple(Tuple::two(var(2), var(3)))
        ))
    );
    assert_eq!(
        branches[0].pattern,
        p_tuple(Tuple::three(
            p_int(0),
            p_var("b"),
            p_tuple(Tuple::two(p_var("c"), p_var("d")))
        ))
    );

    let (parameters, body) = parameters_and_body(&module, "five");
    assert_eq!(parameters.len(), 5);
    let canonical::ExpressionKind::Case(scrutinee, _) = body.kind else {
        panic!("expected a case, got {:?}", body);
    };
    assert_eq!(
        *scrutinee,
        c_tuple(Tuple::three(
            var(0),
            var(1),
            c_tuple(Tuple::three(var(2), var(3), var(4)))
        ))
    );
}

/// A declaration of no parameters has exactly one clause: each clause after the first is a
/// [`canonical::Error::ParameterlessClauseRepeated`], with the repeated clause as the primary
/// label and the first as the secondary one, and a repeated bare binding is the same error in
/// a `let`.
///
/// Mutation-checked in `clauses_body`: deleting the `first.patterns.is_empty()` branch lets
/// the declaration canonicalize (the unit `case` it was before this rule) and the first
/// assertion goes red; dropping the `unresolved.extend` line leaves one error where there
/// are two.
#[test]
fn a_declaration_of_no_parameters_has_one_clause() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        x : Int
        x = 1
        x = 2
        x = 3
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`x` is written three times");

    assert_eq!(errors.len(), 2, "{:?}", errors);
    let repeats: Vec<_> = errors
        .iter()
        .map(|error| {
            let canonical::Error::ParameterlessClauseRepeated(name, ..) = error else {
                panic!("expected ParameterlessClauseRepeated, got {:?}", error);
            };
            assert_eq!(name.as_str(), "x");
            let labels = error.labels();
            assert_eq!(labels.len(), 2, "{:?}", labels);
            assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);
            // A clause's span starts after its name, so the text under a label is the
            // `=` and the body, whatever whitespace leads it.
            let text = |label: &zelkova_compiler::SpanLabel| {
                source[label.span.to_range()].trim().to_owned()
            };
            (text(&labels[0]), text(&labels[1]))
        })
        .collect();
    assert_eq!(
        repeats,
        vec![
            ("= 2".to_owned(), "= 1".to_owned()),
            ("= 3".to_owned(), "= 1".to_owned()),
        ]
    );
    assert!(
        errors[0].message().contains("`x`"),
        "{}",
        errors[0].message()
    );

    let in_a_let = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int
        f =
          let
            y = 1
            y = 2
          in
            y
    "#};
    let errors = canonicalize_with_scalars(in_a_let).expect_err("`y` is written twice");
    assert!(
        errors.iter().any(|e| matches!(
            e,
            canonical::Error::ParameterlessClauseRepeated(name, ..) if name.as_str() == "y"
        )),
        "{:?}",
        errors
    );
}

/// A clause written apart from its siblings is a [`canonical::Error::ClauseStandsApart`],
/// one for each clause that does not directly follow the one before it, with that clause as
/// the primary label and each of the declaration's other clauses as a secondary one. A clause
/// that does follow its sibling is not blamed, whatever it follows.
///
/// Mutation-checked: replacing the `positions[i] != positions[i - 1] + 1` filter in
/// `stray_clauses` with one that never holds lets the declaration canonicalize and the
/// `expect_err` goes red; so does numbering a binding by how many bindings came before it, in
/// `Module::from_declarations`, in place of its place among all the declarations.
#[test]
fn a_clause_apart_from_its_siblings_is_an_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (Flag, invert)
        type Flag = On | Off

        invert : Flag -> Flag
        invert On =
          Off

        other =
          On

        invert Off =
          On

        also =
          Off

        invert x =
          x
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`invert` is split in two");

    let text = |range: std::ops::Range<usize>| source[range].trim().to_owned();
    let mut found = Vec::new();
    for error in &errors {
        let canonical::Error::ClauseStandsApart(name, stray, others) = error else {
            panic!("expected ClauseStandsApart, got {:?}", error);
        };
        assert_eq!(name.as_str(), "invert");

        let labels = error.labels();
        assert_eq!(labels.len(), 3, "{:?}", labels);
        assert!(labels[0].primary, "{:?}", labels);
        assert!(labels[1..].iter().all(|label| !label.primary));
        assert_eq!(Some(labels[0].span.to_range()), stray.to_range());
        assert_eq!(others.len(), 2);

        found.push((
            text(stray.to_range().unwrap()),
            labels[1..]
                .iter()
                .map(|label| text(label.span.to_range()))
                .collect::<Vec<_>>(),
        ));
    }

    // `invert Off` stands apart from `invert On`, and `invert x` from `invert Off`; the
    // third clause is blamed once, not also for the first.
    assert_eq!(
        found,
        vec![
            (
                "Off =\n  On".to_owned(),
                vec!["On =\n  Off".to_owned(), "x =\n  x".to_owned()]
            ),
            (
                "x =\n  x".to_owned(),
                vec!["On =\n  Off".to_owned(), "Off =\n  On".to_owned()]
            ),
        ]
    );
    assert!(
        errors[0].message().contains("`invert`"),
        "{}",
        errors[0].message()
    );
}

/// Blank lines and comments between a declaration's clauses leave them together, and so do
/// clauses that follow one another with nothing between.
///
/// Mutation-checked: comparing `positions[i] != positions[i - 1]` in `stray_clauses`, which
/// blames every clause, turns this red.
#[test]
fn blank_lines_and_comments_between_clauses_leave_them_together() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        invert : Flag -> Flag
        invert On =
          Off


        -- the other way round

        {- and back -}
        invert Off =
          On
    "#};

    canonicalize_with_scalars(source).expect("comments and blank lines are not declarations");
}

/// A clause of a `let` binding written apart from its siblings is a
/// [`canonical::Error::ClauseStandsApart`], as a declaration's is: another binding of the
/// `let` between them, or the binding's own annotation, makes the clause after it stand apart,
/// with that clause as the primary label and the binding's other clause as a secondary one.
///
/// Mutation-checked: dropping the `stray_clauses` check from `canonicalize_let` lets both
/// sources canonicalize, `g` read as one binding of two clauses, and the `expect_err`s go red;
/// numbering an annotation after every binding in `canonicalize_let`, so that it takes no place
/// between two, turns the second red alone; running the stray check only for bindings with
/// parameters turns the third red alone, `ParameterlessClauseRepeated` taking its place.
#[test]
fn a_let_clause_apart_from_its_siblings_is_an_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        f : Int -> Int
        f n =
          let
            g On = Off
            z = 2
            g Off = On
          in
          z
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`z` stands between `g`'s clauses");

    let [error @ canonical::Error::ClauseStandsApart(name, stray, others)] = errors.as_slice()
    else {
        panic!("expected one ClauseStandsApart, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "g");
    let text = |range: std::ops::Range<usize>| source[range].trim().to_owned();
    assert_eq!(text(stray.to_range().unwrap()), "Off = On");
    assert_eq!(
        others
            .iter()
            .map(|other| text(other.to_range().unwrap()))
            .collect::<Vec<_>>(),
        vec!["On = Off".to_owned()]
    );
    let labels = error.labels();
    assert_eq!(labels.len(), 2, "{:?}", labels);
    assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);

    let annotated_between = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        f : Int -> Int
        f n =
          let
            g On = Off
            g : Flag -> Flag
            g Off = On
          in
          n
    "#};
    let errors = canonicalize_with_scalars(annotated_between)
        .expect_err("the annotation stands between `g`'s clauses");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ClauseStandsApart(name, ..)] if name.as_str() == "g"
        ),
        "{:?}",
        errors
    );

    // A name of no parameters repeated with another binding between is a clause apart too,
    // not a `ParameterlessClauseRepeated`: the stray check runs before the binding is read.
    let parameterless = indoc::indoc! {r#"
        module Test exposing (..)

        f : Int -> Int
        f n =
          let
            x = 1
            z = 2
            x = 3
          in
          z
    "#};
    let errors = canonicalize_with_scalars(parameterless)
        .expect_err("`z` stands between `x`'s two definitions");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ClauseStandsApart(name, ..)] if name.as_str() == "x"
        ),
        "{:?}",
        errors
    );
}

/// Blank lines and comments between a `let` binding's clauses leave them together, as they
/// do a declaration's, and so does the binding's annotation written above its clauses.
///
/// Mutation-checked: comparing `positions[i] != positions[i - 1]` in `stray_clauses`, which
/// blames every clause, turns this red.
#[test]
fn blank_lines_and_comments_between_let_clauses_leave_them_together() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        f : Flag -> Flag
        f n =
          let
            g : Flag -> Flag
            g On =
              Off


            -- the other way round

            {- and back -}
            g Off =
              On
          in
          g n
    "#};

    canonicalize_with_scalars(source).expect("comments and blank lines are not bindings");
}

/// The declaration's own annotation, written between its clauses, is a declaration between
/// them: the clause after it stands apart.
///
/// Mutation-checked: numbering a binding in `Module::from_declarations` by how many bindings
/// came before it, so that the annotation takes no place, makes the clauses consecutive and
/// this goes red.
#[test]
fn an_annotation_between_clauses_stands_between_them() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        invert On =
          Off

        invert : Flag -> Flag

        invert Off =
          On
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the annotation stands between");

    assert!(
        errors.iter().any(|error| matches!(
            error,
            canonical::Error::ClauseStandsApart(name, ..) if name.as_str() == "invert"
        )),
        "{:?}",
        errors
    );
}

/// An `infix` declaration or a type declaration between a declaration's clauses is a
/// declaration between them too, as a function is: the clause after it stands apart.
///
/// Mutation-checked with the one `an_annotation_between_clauses_stands_between_them` names:
/// numbering a binding in `Module::from_declarations` by how many bindings came before it
/// makes the clauses consecutive and both assertions go red.
#[test]
fn an_infix_or_a_type_between_clauses_stands_between_them() {
    let between = |declaration: &str| {
        let source = format!(
            "module Test exposing (..)\n\
             type Flag = On | Off\n\
             \n\
             both : Flag -> Flag -> Flag\n\
             both On y = y\n\
             \n\
             {}\n\
             \n\
             both Off y = Off\n",
            declaration
        );
        canonicalize_with_scalars(&source)
    };

    for declaration in ["infix left 6 (&&&) = both", "type Other = Only"] {
        let errors = between(declaration).expect_err(declaration);
        assert!(
            errors.iter().any(|error| matches!(
                error,
                canonical::Error::ClauseStandsApart(name, ..) if name.as_str() == "both"
            )),
            "{}: {:?}",
            declaration,
            errors
        );
    }
}

/// A name annotated twice is a [`canonical::Error::AnnotationRepeated`] naming the name, with
/// the repeated annotation as the primary label and the first as a secondary one: a caret
/// under each. A third annotation is a second error, each naming the first.
///
/// Mutation-checked: replacing `parts.repeated_annotations.push(annotation.span)` in
/// `Module::from_declarations` with nothing (so a repeat is dropped silently) lets the module
/// canonicalize and the `expect_err` goes red; returning `Vec::new()` from
/// `annotations_repeated` does the same.
#[test]
fn a_repeated_annotation_is_an_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (Flag, Other, f)
        type Flag = On | Off
        type Other = Other

        f : Flag
        f : Other
        f : Flag
        f = On
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`f` is annotated three times");

    let text = |range: std::ops::Range<usize>| source[range].trim().to_owned();
    let mut found = Vec::new();
    for error in &errors {
        let canonical::Error::AnnotationRepeated(name, ..) = error else {
            panic!("expected AnnotationRepeated, got {:?}", error);
        };
        assert_eq!(name.as_str(), "f");
        assert!(error.message().contains("`f`"), "{}", error.message());

        let labels = error.labels();
        assert_eq!(labels.len(), 2, "{:?}", labels);
        assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);
        found.push((
            text(labels[0].span.to_range()),
            text(labels[1].span.to_range()),
        ));
    }

    assert_eq!(
        found,
        vec![
            ("f : Other".to_owned(), "f : Flag".to_owned()),
            ("f : Flag".to_owned(), "f : Flag".to_owned()),
        ]
    );
    // The second error's primary label is the third annotation, not the first.
    let canonical::Error::AnnotationRepeated(_, third, first) = &errors[1] else {
        unreachable!("checked above");
    };
    assert!(third.to_range().unwrap().start > first.to_range().unwrap().start);
}

/// The ways an annotation can stand apart from the declaration it annotates, each a
/// [`canonical::Error::AnnotationApart`] naming the declaration, with the annotation as the
/// primary label and the declaration's first clause as the secondary one. The clause is the
/// whole of it, name included: the caret that blames it has the declaration's name under it.
///
/// Mutation-checked: building the error from `function.bindings[0].span`, which starts after
/// the name, in `annotation_misplaced` fails the text comparison below.
fn assert_annotation_apart(source: &str) {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_with_scalars(source).expect_err("the annotation stands apart");
    assert_eq!(errors.len(), 1, "{:?}", errors);
    let canonical::Error::AnnotationApart(name, annotation, clause) = &errors[0] else {
        panic!("expected AnnotationApart, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "first");
    assert_eq!(
        source[annotation.to_range().unwrap()].trim(),
        "first : Flag"
    );
    // The clause as written, name included: the caret is under the whole declaration.
    assert_eq!(source[clause.to_range().unwrap()].trim(), "first =\n  On");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 2, "{:?}", labels);
    assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);
}

/// Another declaration between an annotation and the declaration it annotates.
///
/// Mutation-checked: making the condition in `annotation_misplaced` always accept lets this
/// canonicalize, and the `expect_err` goes red.
#[test]
fn a_declaration_between_an_annotation_and_its_declaration_is_an_error() {
    assert_annotation_apart(indoc::indoc! {r#"
        module Test exposing (Flag, first)
        type Flag = On | Off

        first : Flag
        second =
          Off
        first =
          On
    "#});
}

/// A blank line between an annotation and the declaration it annotates. Declaration order
/// cannot see it: the two are consecutive among the module's declarations.
///
/// Mutation-checked: replacing the condition in `annotation_misplaced` with one on
/// declaration order, `function.positions.bindings[0] == annotation + 1`, lets this
/// canonicalize, and the `expect_err` goes red.
#[test]
fn a_blank_line_between_an_annotation_and_its_declaration_is_an_error() {
    assert_annotation_apart(indoc::indoc! {r#"
        module Test exposing (Flag, first)
        type Flag = On | Off

        first : Flag

        first =
          On
    "#});
}

/// A comment between an annotation and the declaration it annotates, whether on a line of its
/// own or after the annotation on its own last line, and whether a line comment or a block
/// one.
///
/// Mutation-checked: a condition on declaration order in `annotation_misplaced` (the first
/// binding's position being the annotation's plus one) lets every source here canonicalize,
/// and the `expect_err` goes red. The single-line trailing ones also go red when
/// `TokenizedText::directly_above` ignores whatever stands before the first newline of the
/// gap (reading `split_once('\n')` in place of `strip_prefix('\n')`).
#[test]
fn a_comment_between_an_annotation_and_its_declaration_is_an_error() {
    for comment_line in [
        "-- the first flag\nfirst =",
        "{- the first flag -}\nfirst =",
        "{- the first\n   flag -}\nfirst =",
    ] {
        assert_annotation_apart(&format!(
            "module Test exposing (Flag, first)\ntype Flag = On | Off\n\nfirst : Flag\n{}\n  On\n",
            comment_line
        ));
    }
    // A comment on the annotation's own line is still between the two.
    for trailing in [
        "-- the first flag",
        " -- the first flag, two spaces on",
        "{- the first flag -}",
        "{- the first\n   flag -}",
    ] {
        assert_annotation_apart(&format!(
            "module Test exposing (Flag, first)\ntype Flag = On | Off\n\nfirst : Flag {}\nfirst =\n  On\n",
            trailing
        ));
    }
}

/// An annotation written below the declaration it annotates is not above it, though the two
/// are on consecutive lines.
///
/// Mutation-checked: weakening the condition in `annotation_misplaced` to
/// `*starts_on <= ends_on + 1`, which only rejects a clause too far below, lets this
/// canonicalize, and the `expect_err` goes red.
#[test]
fn an_annotation_below_its_declaration_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, first)
        type Flag = On | Off

        first = On
        first : Flag
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the annotation is below");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::AnnotationApart(name, ..)] if name.as_str() == "first"
        ),
        "{:?}",
        errors
    );
}

/// An annotation directly above its declaration canonicalize: one carried onto several
/// lines, one above a declaration of several clauses, and one under a comment that sits
/// above it.
///
/// Mutation-checked: making `TokenizedText::directly_above` demand `"\n\n"` in place of
/// `"\n"` rejects every one of these, and the `expect` goes red.
#[test]
fn an_annotation_directly_above_its_declaration_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, combine, invert, first)
        type Flag = On | Off

        combine :
          Flag
          -> Flag
          -> Flag
        combine a b =
          a

        invert : Flag -> Flag
        invert On =
          Off
        invert Off =
          On

        -- The first flag.
        first : Flag
        first = On
    "#};

    canonicalize_with_scalars(source).expect("each annotation is directly above");
}

/// Spaces that trail an annotation's line put nothing between it and its declaration.
///
/// Mutation-checked: dropping the `trim_start_matches(' ')` from
/// `TokenizedText::directly_above` makes each source an `AnnotationApart`, and the `expect`
/// goes red.
#[test]
fn a_trailing_space_after_an_annotation_is_accepted() {
    // Written with escapes, so that an editor trimming trailing spaces cannot empty the test.
    for source in [
        "module Test exposing (one)\none : Int \none =\n  1\n",
        "module Test exposing (one)\none : Int   \none =\n  1\n",
        "module Test exposing (one)\r\none : Int \r\none =\r\n  1\r\n",
    ] {
        canonicalize_with_scalars(source).expect("the annotation is directly above");
    }
}

/// An annotation written between two clauses of its declaration is one mistake, reported
/// once, as the clause it separates: [`canonical::Error::ClauseStandsApart`], and no
/// [`canonical::Error::AnnotationApart`] beside it.
///
/// Mutation-checked: passing `true` for `clauses_together` in `value_body` adds an
/// `AnnotationApart`, and the `matches!` goes red.
#[test]
fn an_annotation_between_clauses_is_reported_once() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Flag = On | Off

        invert On =
          Off
        invert : Flag -> Flag
        invert Off =
          On
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the annotation stands between");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ClauseStandsApart(name, ..)] if name.as_str() == "invert"
        ),
        "{:?}",
        errors
    );
}

/// A `module foreign` facade is signatures with no declarations under them, which the
/// placement rule leaves alone, blank lines and all; a repeated signature in one is still
/// [`canonical::Error::AnnotationRepeated`].
///
/// Mutation-checked: removing the `annotations_repeated` check from the facade branch of
/// `canonicalize_recovering` lets the second source canonicalize, and its `expect_err` goes
/// red.
#[test]
fn a_facade_keeps_its_signatures_and_holds_them_to_one_each() {
    let facade = indoc::indoc! {r#"
        module foreign Test exposing (add, sub)

        unsafe add : Int -> Int -> Int

        unsafe sub : Int -> Int -> Int
    "#};
    canonicalize_with_scalars(facade).expect("a facade's signatures stand alone");

    let repeated = indoc::indoc! {r#"
        module foreign Test exposing (add)

        unsafe add : Int -> Int -> Int
        unsafe add : Int -> Int
    "#};
    let errors = canonicalize_with_scalars(repeated).expect_err("`add` is annotated twice");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::AnnotationRepeated(name, ..)] if name.as_str() == "add"
        ),
        "{:?}",
        errors
    );
}

/// A repeated signature in a facade does not hide what is wrong with the first one: the
/// first is held to the facade rules (here, no type variable) and the repeat is reported
/// beside it, in that order.
///
/// Mutation-checked: returning `repeated` alone from the facade branch of
/// `canonicalize_recovering` (leaving out the `check_facade_signature` call before it) leaves
/// the `AnnotationRepeated` alone, and the `matches!` goes red.
#[test]
fn a_repeated_facade_signature_does_not_hide_the_first_one_s_error() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (same)

        unsafe same : a -> a
        unsafe same : a -> a
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`same` is annotated twice");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::FacadeTypeNotAdmitted(first, ..),
                canonical::Error::AnnotationRepeated(second, ..),
            ] if first.as_str() == "same" && second.as_str() == "same"
        ),
        "{:?}",
        errors
    );
}

/// A facade signature written twice with a body is reported for both: the repeat, then the
/// body, so the body is not found only after the repeat is removed.
///
/// Mutation-checked: removing the `errors.extend(binding)` of the `Some(Ok(..))` arm of the
/// `!repeated.is_empty()` block in `canonicalize_recovering` leaves the `AnnotationRepeated`
/// alone, and the `matches!` goes red.
#[test]
fn a_repeated_facade_signature_does_not_hide_the_body_s_error() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (k)

        unsafe k : Int -> Int
        unsafe k : Int -> Int
        k x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`k` is repeated and has a body");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::AnnotationRepeated(first, ..),
                canonical::Error::FacadeBindingDeclared(second, ..),
            ] if first.as_str() == "k" && second.as_str() == "k"
        ),
        "{:?}",
        errors
    );
}

/// A declaration that is repeated, has a body and has a signature the facade rules reject
/// reports all three: the signature's own error, the repeat, then the body.
///
/// Mutation-checked: removing the `errors.extend(binding)` of the `Some(Ok(..))` arm of the
/// `!repeated.is_empty()` block in `canonicalize_recovering` drops the last error, and the
/// `matches!` goes red.
#[test]
fn a_repeated_facade_signature_with_a_body_reports_all_three_errors() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (same)

        unsafe same : a -> a
        unsafe same : a -> a
        same x = x
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`same` has three faults");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::FacadeTypeNotAdmitted(first, ..),
                canonical::Error::AnnotationRepeated(second, ..),
                canonical::Error::FacadeBindingDeclared(third, ..),
            ] if first.as_str() == "same" && second.as_str() == "same" && third.as_str() == "same"
        ),
        "{:?}",
        errors
    );
}

/// A declaration that is repeated, has a body and has a signature that fails to canonicalize
/// reports the signature's own error, the repeat, then the body.
///
/// Mutation-checked: removing the `errors.extend(binding)` of the `Some(Err(..))` arm of the
/// `!repeated.is_empty()` block in `canonicalize_recovering` drops the last error, and the
/// `matches!` goes red.
#[test]
fn a_repeated_facade_signature_that_fails_to_resolve_still_reports_the_body() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (k)

        unsafe k : Missing -> Int
        unsafe k : Missing -> Int
        k x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`k` has three faults");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::TypeNotFound(..),
                canonical::Error::AnnotationRepeated(first, ..),
                canonical::Error::FacadeBindingDeclared(second, ..),
            ] if first.as_str() == "k" && second.as_str() == "k"
        ),
        "{:?}",
        errors
    );
}

/// A repeated signature of a name whose binding failed to parse is still reported: the
/// failed chunk keeps the name from being judged for a missing body, not for a repeat.
///
/// Mutation-checked: dropping `repeated` from the `unparsed` branch of the facade path in
/// `canonicalize_recovering` leaves no error, and the `matches!` goes red.
#[test]
fn a_repeated_facade_signature_is_reported_beside_a_failed_chunk() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (f)

        unsafe f : Int -> Int
        unsafe f : Int
        f x = = x
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_partly_parsed(source, &scalar_interfaces());

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::AnnotationRepeated(name, ..)] if name.as_str() == "f"
        ),
        "{:?}",
        errors
    );
}

/// A facade declaration with a body is a [`canonical::Error::FacadeBindingDeclared`], not
/// a mismatch between its arguments and its annotation: the primary label is the body and
/// the secondary one the signature, in either order of writing. A declaration of several
/// clauses is one error, and its primary label is the first clause. The message and the
/// note are pinned too.
///
/// Mutation-checked: raising `Error::BindingPatternsInvalidLen(function.span)` in the
/// facade branch of `canonicalize_recovering` again, in place of the new variant, turns the
/// `matches!` red.
#[test]
fn a_facade_declaration_with_a_body_is_not_an_argument_count_mismatch() {
    use zelkova_compiler::PhaseError;

    let signature_first = indoc::indoc! {r#"
        module foreign Test exposing (f)

        unsafe f : Int -> Int
        f x = x
    "#};
    let errors = canonicalize_with_scalars(signature_first).expect_err("a facade declares no body");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::FacadeBindingDeclared(name, ..)] if name.as_str() == "f"
        ),
        "{:?}",
        errors
    );
    let labels = errors[0].labels();
    let [body, signature] = labels.as_slice() else {
        panic!(
            "expected a body label and a signature label, got {:?}",
            labels
        );
    };
    assert!(body.primary && !signature.primary, "{:?}", labels);
    assert_eq!(body.span.to_range(), range_of(signature_first, "x = x"));
    assert_eq!(
        errors[0].message(),
        "`f` has a body, and a facade declares signatures only"
    );
    let notes = errors[0].notes();
    let [note] = notes.as_slice() else {
        panic!("expected one note, got {:?}", notes);
    };
    assert!(note.contains("write the code the signature describes in the facade's companion file"));
    assert_eq!(
        signature.span.to_range(),
        range_of(signature_first, "unsafe f : Int -> Int")
    );

    // Written in the other order the body is still the primary label.
    let body_first = indoc::indoc! {r#"
        module foreign Test exposing (f)

        f x = x
        unsafe f : Int -> Int
    "#};
    let errors = canonicalize_with_scalars(body_first).expect_err("a facade declares no body");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::FacadeBindingDeclared(name, ..)] if name.as_str() == "f"
        ),
        "{:?}",
        errors
    );
    let labels = errors[0].labels();
    let [body, signature] = labels.as_slice() else {
        panic!(
            "expected a body label and a signature label, got {:?}",
            labels
        );
    };
    assert!(body.primary && !signature.primary, "{:?}", labels);
    assert_eq!(body.span.to_range(), range_of(body_first, "x = x"));
    assert_eq!(
        signature.span.to_range(),
        range_of(body_first, "unsafe f : Int -> Int")
    );

    // With no signature, the missing signature is reported first, and the body has no
    // signature to point at.
    let unannotated = indoc::indoc! {r#"
        module foreign Test exposing (f)

        f x = x
    "#};
    let errors = canonicalize_with_scalars(unannotated).expect_err("a facade declares no body");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::NoTypeInBinding(first, ..),
                canonical::Error::FacadeBindingDeclared(second, ..),
            ] if first.as_str() == "f" && second.as_str() == "f"
        ),
        "{:?}",
        errors
    );
    let labels = errors[1].labels();
    let [body] = labels.as_slice() else {
        panic!("expected only a body label, got {:?}", labels);
    };
    assert!(body.primary);
    assert_eq!(body.span.to_range(), range_of(unannotated, "x = x"));

    // A declaration of several clauses is one error, not one per clause, and its primary
    // label is the first clause.
    let clauses = indoc::indoc! {r#"
        module foreign Test exposing (f)

        unsafe f : Int -> Int
        f 0 = 1
        f n = n
    "#};
    let errors = canonicalize_with_scalars(clauses).expect_err("a facade declares no body");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::FacadeBindingDeclared(name, ..)] if name.as_str() == "f"
        ),
        "{:?}",
        errors
    );
    let labels = errors[0].labels();
    let [body, signature] = labels.as_slice() else {
        panic!(
            "expected a body label and a signature label, got {:?}",
            labels
        );
    };
    assert!(body.primary && !signature.primary, "{:?}", labels);
    assert_eq!(body.span.to_range(), range_of(clauses, "0 = 1"));
}

/// A facade declaration with a body is reported with what is wrong with its signature, the
/// signature's error first, so the author does not fix the body only to be told about the
/// signature on the next compile.
///
/// Mutation-checked: removing the `check_facade_signature` call from the `Some(Ok(tpe))` arm
/// of the body check in the facade branch of `canonicalize_recovering` leaves
/// `[FacadeBindingDeclared]` and turns the `matches!` red.
#[test]
fn a_facade_declaration_with_a_body_reports_its_signature_error_first() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (j, k)

        unsafe j : a -> Int
        unsafe k : a -> Int
        k x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("a facade declares no body");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::FacadeTypeNotAdmitted(j, ..),
                canonical::Error::FacadeTypeNotAdmitted(k, ..),
                canonical::Error::FacadeBindingDeclared(body, ..),
            ] if j.as_str() == "j" && k.as_str() == "k" && body.as_str() == "k"
        ),
        "{:?}",
        errors
    );
}

/// A source written with `\r\n` line ends is judged for where its annotations stand as the
/// same source with `\n` is. The tokenizer reads each `\r\n` as one `\n`, so a byte offset is
/// into that text, and a count of lines over the raw source drifts one byte per line above
/// the declaration until the clause is taken to start on the annotation's own line.
///
/// Mutation-checked: building `TokenizedText` from the raw source, in place of
/// `tokenizer::collapse_newlines(source)`, makes the first source an `AnnotationApart` and the
/// `expect` goes red.
#[test]
fn a_crlf_source_is_judged_as_the_same_source_with_lf() {
    let placed = indoc::indoc! {r#"
        module Test exposing (Flag, first, second)
        type Flag = On | Off

        -- The first flag.
        first : Flag
        first = On

        second : Flag
        second = first
    "#};
    canonicalize_with_scalars(&placed.replace('\n', "\r\n"))
        .expect("each annotation is directly above");

    // The offsets of the error are into the collapsed text, so only its variant is read.
    let apart = indoc::indoc! {r#"
        module Test exposing (Flag, first)
        type Flag = On | Off

        first : Flag

        first =
          On
    "#};
    let trailing = "module Test exposing (Flag, first)\r\ntype Flag = On | Off\r\n\r\nfirst : Flag -- note\r\nfirst =\r\n  On\r\n";
    for source in [apart.replace('\n', "\r\n"), trailing.to_owned()] {
        let errors = canonicalize_with_scalars(&source).expect_err("the annotation stands apart");
        assert!(
            matches!(
                errors.as_slice(),
                [canonical::Error::AnnotationApart(name, ..)] if name.as_str() == "first"
            ),
            "{:?}",
            errors
        );
    }
}

/// Every clause is read, so an error in each of several clauses is reported for each: a later
/// clause is not skipped because an earlier one failed. The first is the one `clauses_body`
/// returns and the rest go to the accumulator. The mistake is an operator no `infix`
/// declares, in a body, which ends that clause's reading rather than leaving a hole.
///
/// Mutation-checked in `clauses_body`: replacing the second `Err(error) => unresolved.push(error)`
/// arm with `Err(_) => {}` leaves only the first clause's error, and this goes red.
#[test]
fn an_error_in_each_of_several_clauses_is_reported_for_each() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int
        f 0 = 1 +++ 2
        f 1 = 3 *** 4
        f n = 5 /// 6
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("no operator is declared");

    let mut named: Vec<&str> = errors
        .iter()
        .filter_map(|error| match error {
            canonical::Error::VariableNotFound(name, ..) => Some(name.as_str()),
            _ => None,
        })
        .collect();
    named.sort();
    assert_eq!(
        named,
        vec!["Test.***", "Test.+++", "Test.///"],
        "{:?}",
        errors
    );
}

/// Each fresh parameter, and the reference to it the `case` matches, is blamed on the pattern
/// the first clause wrote in that place; the tuple the references are packed into is the
/// declaration's. `NodeSpan`'s equality is blind, so the ranges are read.
///
/// No diagnostic carries a parameter's span today, so this reads the canonical nodes. Mutation-
/// checked in `clauses_body`: replacing `written.span` with `span` gives every parameter the
/// declaration's range and this goes red.
#[test]
fn a_parameter_is_blamed_on_the_pattern_the_first_clause_wrote() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int -> Int
        f 10 20 = 1
        f 30 40 = 2
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");
    let (parameters, body) = parameters_and_body(&module, "f");
    let range = |span: NodeSpan| span.to_range().expect("the node has a position");

    assert_eq!(
        parameters
            .iter()
            .map(|parameter| range(parameter.span))
            .collect::<Vec<_>>(),
        vec![range_of(source, "10"), range_of(source, "20")]
    );

    let canonical::ExpressionKind::Case(scrutinee, _) = body.kind else {
        panic!("expected a case");
    };
    let canonical::ExpressionKind::Tuple(tuple) = scrutinee.kind else {
        panic!("expected a tuple, got {:?}", scrutinee.kind);
    };
    assert_eq!(
        tuple
            .iter()
            .map(|element| range(element.span))
            .collect::<Vec<_>>(),
        vec![range_of(source, "10"), range_of(source, "20")]
    );
    // The tuple is the declaration's, which holds both clauses.
    let whole = range(scrutinee.span);
    assert!(
        whole.contains(&range_of(source, "10").start)
            && whole.contains(&range_of(source, "40").start),
        "{:?}",
        whole
    );
}

/// A clause's names are in scope in that clause's body and in no other: `b` is bound by the
/// second clause only, so the first clause's reference to it is not a name in scope, and
/// each clause's own `a` is its own.
///
/// Mutation-checked in `clauses_body`: reading every clause in a scope that already holds
/// `b` leaves the first clause's `b` resolved, and the `VariableNotFound` goes missing.
#[test]
fn a_clauses_names_are_in_scope_in_its_own_body_only() {
    let leaks = indoc::indoc! {r#"
        module Test exposing (..)
        g : Int -> Int -> Int
        g a 0 = b
        g 0 b = b
    "#};
    let errors = canonicalize_with_scalars(leaks).expect_err("`b` is not in scope");
    assert!(
        errors
            .iter()
            .any(|e| matches!(e, canonical::Error::VariableNotFound(name, ..) if name.as_str() == "Test.b")),
        "expected VariableNotFound for `b`, got {:?}",
        errors
    );

    let apart = indoc::indoc! {r#"
        module Test exposing (..)
        g : Int -> Int -> Int
        g a 0 = a
        g 0 a = a
    "#};
    let module = canonicalize_with_scalars(apart).expect("each clause binds its own `a`");
    let canonical::ExpressionKind::Case(_, branches) = parameters_and_body(&module, "g").1.kind
    else {
        panic!("expected a case");
    };
    assert_eq!(
        branches
            .iter()
            .map(|branch| branch.expression.clone())
            .collect::<Vec<_>>(),
        vec![c_var_local("a"), c_var_local("a")]
    );
}

/// A name bound twice by one clause is an error, one clause at a time: `f a a` repeats `a`,
/// and the same name bound by two different clauses does not.
///
/// Mutation-checked in `clauses_body`: reading the clauses as one binding position (the
/// patterns of every clause given to a single `repeated_binders`) reports the second
/// clause's `a` as a repeat, and the second half goes red.
#[test]
fn a_name_repeated_in_one_clause_is_an_error_and_across_clauses_is_not() {
    let repeated = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int -> Int
        f 0 b = b
        f a a = a
    "#};
    let errors = canonicalize_with_scalars(repeated).expect_err("`a` is bound twice");
    assert!(
        errors.iter().any(
            |e| matches!(e, canonical::Error::PatternNameRepeated(name, ..) if name.as_str() == "a")
        ),
        "{:?}",
        errors
    );

    let across = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int -> Int
        f a 0 = a
        f 0 a = a
        f a b = b
    "#};
    canonicalize_with_scalars(across).expect("one name per clause is not a repeat");
}

/// A clause that names more parameters than the annotation has arrows is rejected as a
/// declaration of one clause is, and so are clauses that disagree about how many they name.
///
/// Mutation-checked in `clauses_body` (the arity check removed): the clauses that disagree
/// with each other no longer report `BindingPatternsInvalidLen`. The first source is
/// `value_declaration`'s check against the annotation, which the desugaring leaves where it
/// was.
#[test]
fn clauses_must_agree_with_each_other_and_with_the_annotation() {
    let beyond_annotation = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int
        f 0 y = 1
        f n y = 2
    "#};
    let errors = canonicalize_with_scalars(beyond_annotation)
        .expect_err("two parameters is more than the annotation has");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::BindingPatternsInvalidLen(..)]
        ),
        "{:?}",
        errors
    );

    let disagree = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int -> Int
        f 0 = 1
        f a b = b
    "#};
    let errors = canonicalize_with_scalars(disagree).expect_err("the clauses disagree");
    assert!(
        errors
            .iter()
            .any(|e| matches!(e, canonical::Error::BindingPatternsInvalidLen(..))),
        "{:?}",
        errors
    );
}

/// A function of a `let` may be written as several clauses, and is read as a declaration is.
#[test]
fn a_let_function_may_be_written_as_several_clauses() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> Int
        f x =
          let
            g 0 = 1
            g n = n
          in
            g x
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    let canonical::ExpressionKind::Let(bindings, _) = parameters_and_body(&module, "f").1.kind
    else {
        panic!("expected a let");
    };
    let canonical::LetBinding::Value(canonical::Value::Value { patterns, body, .. }) = &bindings[0]
    else {
        panic!("expected a value, got {:?}", bindings);
    };
    assert_eq!(patterns, &vec![p_var("$clause$0")]);
    assert_eq!(
        body,
        &c_case(
            c_var_local("$clause$0"),
            vec![(p_int(0), c_int(1)), (p_var("n"), c_var_local("n"))]
        )
    );
}

// ── Scenario 11: Tuples ──────────────────────────────────────────────────────
//
// `Tuple` is the single representation of a tuple in both ASTs and the grammar
// has one production per arity, so these tests cover the whole rule: the two
// legal sizes survive canonicalization through all three sites (type,
// expression, pattern), and any other size is rejected by the parser at each of
// those three sites.

/// Verified by mutating the two-element `AtomicExpr` production in
/// `grammar.lalrpop` to `Tuple::two(b, a)` and the two-element `Type`
/// production to `Tuple::two(b, a)` — each turns this test red.
#[test]
fn tuple_of_two_canonicalizes() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        pair : (Int, Char)
        pair = (1, 'a')
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"pair".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "pair".into(),
            patterns: vec![],
            body: c_tuple(Tuple::two(c_int(1), c_char('a'),)),
            tpe: canonical::Type::Tuple(Tuple::two(int_t(), char_t())),
        }
    );
}

/// The three type elements are all distinct so that the assertion pins their
/// order: `(Int, Char, Int)` would be a palindrome and survive a reversal.
///
/// Verified by mutating the three-element `AtomicExpr` production in
/// `grammar.lalrpop` to `Tuple::three(c, b, a)` and the three-element
/// `AtomicType` production to `Tuple::three(c, b, a)` — each turns this test red.
#[test]
fn tuple_of_three_canonicalizes() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        triple : (Int, Char, Bool)
        triple = (1, 'a', 3)
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"triple".into()).unwrap(),
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "triple".into(),
            patterns: vec![],
            body: c_tuple(Tuple::three(c_int(1), c_char('a'), c_int(3),)),
            tpe: canonical::Type::Tuple(Tuple::three(int_t(), char_t(), bool_t())),
        }
    );
}

/// The pattern conversion used to read the third element with `c.first()` on a
/// rest-vector, silently dropping anything past it; `Tuple` removes the vector.
///
/// Verified by mutating the two-element tuple production of
/// `NonVariablePatternAtom` in `grammar.lalrpop` to `Tuple::two(b, a)` — the test goes
/// red.
#[test]
fn tuple_pattern_canonicalizes() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        first : (Int, Char) -> Int
        first (a, b) = a
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    let value = module.values.get(&"first".into()).unwrap();
    let patterns = match value {
        canonical::Value::TypedValue { patterns, .. } => patterns,
        other => panic!("expected TypedValue, got {:?}", other),
    };

    assert_eq!(
        patterns,
        &vec![(
            p_tuple(Tuple::two(p_var("a"), p_var("b"),)),
            canonical::Type::Tuple(Tuple::two(int_t(), char_t())),
        )]
    );
}

/// The three-element tuple pattern production is the one the ticket was filed
/// against: the old conversion read the third element off a rest-vector with
/// `c.first()` and truncated anything past it. The three annotated types are
/// distinct so the assertion pins element order on both the `Pattern` and the
/// `Type` side.
///
/// Verified by mutating the three-element tuple production of
/// `NonVariablePatternAtom` in `grammar.lalrpop` to `Tuple::three(c, b, a)`, and
/// separately by deleting that production outright — the first turns this test red, the
/// second makes the source stop parsing.
#[test]
fn tuple_pattern_of_three_canonicalizes() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        first : (Int, Char, Bool) -> Int
        first (a, b, c) = a
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    let value = module.values.get(&"first".into()).unwrap();
    let patterns = match value {
        canonical::Value::TypedValue { patterns, .. } => patterns,
        other => panic!("expected TypedValue, got {:?}", other),
    };

    assert_eq!(
        patterns,
        &vec![(
            p_tuple(Tuple::three(p_var("a"), p_var("b"), p_var("c"),)),
            canonical::Type::Tuple(Tuple::three(int_t(), char_t(), bool_t())),
        )]
    );
}

/// Parses `source` and returns the `parser::Error` it must fail with.
///
/// These cases go through `parser::parse` directly because
/// `canonicalize_standalone` expects the parse to succeed.
fn expect_parse_error(source: &str, why: &str) -> zelkova_syntax::parser::Error {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::parser;

    let file = SimpleFile::new("Test.zel".to_string(), source.to_string());

    parser::parse(&file).expect_err(why)
}

/// Asserts `error` is an `UnexpectedToken` on `expected_token`.
fn assert_rejected_token(
    error: zelkova_syntax::parser::Error,
    expected_token: zelkova_syntax::parser::tokenizer::Token,
    why: &str,
) {
    use zelkova_syntax::parser;

    match error {
        parser::Error::UnexpectedToken { token, .. } => {
            assert_eq!(token.value, expected_token, "{}", why);
        }
        other => panic!("expected an UnexpectedToken error, got {:?}", other),
    }
}

/// A four-element tuple is rejected by the grammar, not by
/// `canonical::Error::InvalidTupleSize` — the arity rule lives in exactly one
/// place now, and that place is upstream of canonicalization.
///
/// Verified by adding a four-element production to `AtomicExpr` in
/// `grammar.lalrpop`, which makes the parse succeed and the test go red.
#[test]
fn tuple_of_four_is_a_parse_error() {
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        quad = (1, 2, 3, 4)
    "#};

    let error = expect_parse_error(source, "a four-element tuple should not parse");

    assert_rejected_token(
        error,
        Token::Comma,
        "the comma introducing the fourth element is what the parser rejects",
    );
}

/// The arity rule moved into three grammar sites; this pins the `Pattern` one.
///
/// Verified by adding a four-element production to `Pattern` in
/// `grammar.lalrpop`, which makes the parse succeed and the test go red.
#[test]
fn tuple_pattern_of_four_is_a_parse_error() {
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f (a, b, c, d) = a
    "#};

    let error = expect_parse_error(source, "a four-element tuple pattern should not parse");

    assert_rejected_token(
        error,
        Token::Comma,
        "the comma introducing the fourth element is what the parser rejects",
    );
}

/// The arity rule moved into three grammar sites; this pins the `Type` one.
///
/// The tuple is a function's result rather than the whole annotation, which
/// `tuple_type_of_four_leading_an_annotation_is_a_parse_error` covers: there the same
/// tokens may be a four-constraint context, and the error is a different one.
///
/// Adding a four-element tuple production to `AtomicType` no longer guards this:
/// beside `ConstrainedType`'s four-or-more production it is a shift/reduce conflict
/// on `"=>"`, so the grammar does not build and this test never runs. Verified by
/// adding `<tpe1:ArgType> "->" "(" <a:Type> "," <b:Type> "," <c:Type> "," <t:Type> ")"`
/// to `Type`'s arrow productions, which builds, makes the parse succeed and turns
/// this test red.
#[test]
fn tuple_type_of_four_is_a_parse_error() {
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f : Int -> (Int, Int, Int, Int)
        f = 1
    "#};

    let error = expect_parse_error(source, "a four-element tuple type should not parse");

    assert_rejected_token(
        error,
        Token::Comma,
        "the comma introducing the fourth element is what the parser rejects",
    );
}

/// `ERR-21`: a four-element tuple type at the front of an annotation, being the whole of
/// it or the argument of its arrow, is reported as a tuple that is too long, at the `,`
/// before its fourth element and with no mention of `=>`.
///
/// Verified by making `UnfollowedList`'s `AfterList` in `grammar.lalrpop` required, which
/// turns the first case red, and by removing its `"->"`, which turns the second red.
#[test]
fn tuple_type_of_four_leading_an_annotation_is_a_parse_error() {
    for annotation in [
        "f : (Int, Int, Int, Int)",
        "f : (Int, Int, Int, Int) -> Int",
    ] {
        let source = format!("module Test exposing (..)\n{annotation}\nf = 1\n");
        let error = expect_parse_error(&source, "a four-element tuple type should not parse");

        let diagnostic = error.diagnostic(());
        assert_eq!(
            diagnostic.message, "a tuple has two or three elements, this one has 4",
            "{annotation}"
        );
        assert!(diagnostic.notes.is_empty(), "{annotation}");

        let comma = source.find(", Int)").expect("the fourth element's comma");
        assert_eq!(diagnostic.labels.len(), 1, "{annotation}");
        assert_eq!(diagnostic.labels[0].range, comma..comma + 1, "{annotation}");
    }
}

/// Dropping `Comma<T>` from the tuple productions also dropped trailing-comma
/// support. Elm rejects `(1, 2,)` too and nothing under `std/core/src` used it,
/// so this pins the narrowing rather than treating it as a regression.
///
/// Verified by adding a `"(" <a:Expr> "," <b:Expr> "," ")"` production to
/// `AtomicExpr` in `grammar.lalrpop`, which makes the parse succeed and the
/// test go red.
#[test]
fn tuple_with_a_trailing_comma_is_a_parse_error() {
    use zelkova_syntax::parser::tokenizer::Token;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        f = (1, 2,)
    "#};

    let error = expect_parse_error(source, "a trailing comma in a tuple should not parse");

    assert_rejected_token(
        error,
        Token::RPar,
        "the closing parenthesis after the trailing comma is what the parser rejects",
    );
}

// ── Extra: Module with imported Maybe interface ───────────────────────────────

#[test]
fn module_using_imported_maybe() {
    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Maybe exposing (Maybe(..))
        safeHead : Maybe a -> Maybe a
        safeHead m =
          case m of
            Just x -> Just x
            Nothing -> Nothing
    "#};
    let module = canonicalize_with_interfaces(source, &interfaces).expect("should canonicalize");

    // `Maybe`'s interface declares one type variable (`maybe_interface`'s `unions`
    // entry), so `Maybe a` resolves to a one-argument application — `BUG-17` — with
    // the written argument (`a`, the variable in this annotation) surviving rather
    // than being replaced by the declaration's own.
    let maybe_t = canonical::Type::Type(
        core_qual("Maybe.Maybe"),
        vec![canonical::Type::Variable("a".into())],
    );

    let value = module.values.get(&"safeHead".into()).unwrap();
    let (patterns, body) = match value {
        canonical::Value::TypedValue {
            patterns,
            body,
            tpe,
            ..
        } => {
            assert_eq!(
                tpe,
                &canonical::Type::Arrow(Box::new(maybe_t.clone()), Box::new(maybe_t.clone()))
            );
            (patterns, body)
        }
        other => panic!("expected TypedValue, got {:?}", other),
    };

    // Single parameter `m` bound to the first arrow-arm type
    assert_eq!(patterns, &vec![(p_var("m"), maybe_t)]);

    // Body is `case m of ...`
    let (scrutinee, branches) = match &body.kind {
        canonical::ExpressionKind::Case(s, b) => (s.as_ref(), b),
        other => panic!("expected Case, got {:?}", other),
    };
    assert_eq!(scrutinee, &c_var_local("m"));
    assert_eq!(branches.len(), 2);

    // Patterns come from the imported interface's TypeConstructor records
    let just_ctor = canonical::TypeConstructor {
        name: "Just".into(),
        type_parameters: vec![canonical::Type::Variable("a".into())],
        tpe: core_qual("Maybe.Maybe"),
    };
    assert_eq!(branches[0].pattern, p_ctor(just_ctor, vec![p_var("x")]));

    let nothing_ctor = canonical::TypeConstructor {
        name: "Nothing".into(),
        type_parameters: vec![],
        tpe: core_qual("Maybe.Maybe"),
    };
    assert_eq!(branches[1].pattern, p_ctor(nothing_ctor, vec![]));
}

// ── Extra: a type application's arity is checked ──────────────────────────────
//
// `BUG-17`: once `Type::from_parser_type`'s `Some` arm applies the written
// arguments instead of discarding them, there is something to count them against
// — the declaration's own arity — and a mismatch is an error rather than silently
// accepted.

/// `Maybe` takes exactly one argument; writing none is rejected.
///
/// Mutation-checked by reverting the `Some` arm of `Type::from_parser_type` to
/// `Ok(t.clone())` (the pre-fix behaviour, which returns the environment's stored
/// `Maybe a` verbatim and never looks at `args`): this test goes red because
/// `canonicalize_standalone` starts returning `Ok` again.
#[test]
fn type_application_with_too_few_arguments_is_an_arity_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        bare : Maybe
        bare = Nothing
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("Maybe with no argument should be an error");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::TypeArityMismatch(name, declared, written, _) => {
            assert_eq!(name.as_str(), "Maybe");
            assert_eq!(*declared, 1, "Maybe declares one type variable");
            assert_eq!(*written, 0, "bare : Maybe supplies none");
        }
        other => panic!("expected TypeArityMismatch, got {:?}", other),
    }

    let annotation = "bare : Maybe";
    let start = source.find(annotation).expect("source declares `bare`") + "bare : ".len();

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + "Maybe".len()),
        "the caret must sit under the application, not the whole annotation"
    );
}

/// `Maybe` takes exactly one argument; writing two is rejected the same way as
/// writing none.
#[test]
fn type_application_with_too_many_arguments_is_an_arity_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a = Just a | Nothing
        type Size = Small
        tooMany : Maybe Size Size
        tooMany = Nothing
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("Maybe applied to two arguments should be an error");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::TypeArityMismatch(name, declared, written, _) => {
            assert_eq!(name.as_str(), "Maybe");
            assert_eq!(*declared, 1, "Maybe declares one type variable");
            assert_eq!(*written, 2, "Maybe Size Size supplies two");
        }
        other => panic!("expected TypeArityMismatch, got {:?}", other),
    }

    let application = "Maybe Size Size";
    let start = source
        .find(application)
        .expect("source annotates `tooMany` with it");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + application.len()),
        "the caret must cover the whole application, both extra arguments included"
    );
}

/// An *opaque* import — the type without its constructors — still carries the
/// declaration's arity, so applying it to the argument it declares is not an error.
///
/// `import Maybe exposing (Maybe)` goes through the `Privacy::Private` arm of
/// `process_import`, which is the only arm that does not read the union out of the
/// interface. Recording zero variables there would make every later use of the name
/// be measured against arity 0, and `Maybe a` — a perfectly ordinary annotation —
/// would be rejected as an arity mismatch.
///
/// Mutation-checked by putting `variables: vec![]` back in the `TypeArity` that
/// arm builds: this test goes red with `TypeArityMismatch(Maybe, 0, 1)`.
#[test]
fn opaque_import_of_a_parameterised_type_keeps_its_arity() {
    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Maybe exposing (Maybe)
        f : Maybe a -> Maybe a
        f m = m
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces)
        .expect("an opaque `Maybe` applied to one argument should canonicalize");

    let maybe_a = canonical::Type::Type(
        core_qual("Maybe.Maybe"),
        vec![canonical::Type::Variable("a".into())],
    );

    match module.values.get(&"f".into()).unwrap() {
        canonical::Value::TypedValue { tpe, .. } => assert_eq!(
            *tpe,
            canonical::Type::Arrow(Box::new(maybe_a.clone()), Box::new(maybe_a))
        ),
        other => panic!("expected a TypedValue, got {:?}", other),
    }
}

/// A qualified and an unqualified spelling of one type are one type.
///
/// The environment inserts a union under every name an import makes available for
/// it — `Maybe.Maybe` and `Maybe` here — and `Type::from_parser_type` builds the
/// canonical head out of the *declaration's* name rather than the one written. Were
/// it to keep the written name, `Maybe.Maybe Int` and `Maybe Int` would be two
/// distinct types and would not unify downstream.
///
/// Mutation-checked by building the head out of the written name — the
/// `name.to_qual().unwrap_or_else(|| env.module_name().qualify_name(name))` the
/// `None` arm uses — instead of `declared.name`: this test goes red, the two arms
/// coming back as `Maybe.Maybe` and `Test.Maybe`.
#[test]
fn qualified_and_unqualified_spellings_canonicalize_to_one_head() {
    let mut interfaces = scalar_interfaces();
    let (iface_name, iface) = maybe_interface();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Maybe exposing (Maybe(..))
        f : Maybe.Maybe Int -> Maybe Int
        f m = m
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces)
        .expect("both spellings of `Maybe` should canonicalize");

    let maybe_int = canonical::Type::Type(core_qual("Maybe.Maybe"), vec![int_t()]);

    match module.values.get(&"f".into()).unwrap() {
        canonical::Value::TypedValue { tpe, .. } => assert_eq!(
            *tpe,
            canonical::Type::Arrow(Box::new(maybe_int.clone()), Box::new(maybe_int)),
            "the qualified spelling must normalize to the declaration's own name"
        ),
        other => panic!("expected a TypedValue, got {:?}", other),
    }
}

// ── AST-4: a canonical type names the module that declared it ────────────────

/// A type reached through an import alias records the module that declared it.
///
/// `import Maybe as M` makes `M.Maybe` a spelling; the declaration behind it is
/// still `Maybe`'s, so that is the head. An alias names a route to a declaration
/// rather than a second declaration, which is the rule name resolution already
/// states for values.
///
/// Mutation-checked by having `insert_foreign_union_type` record
/// `env.module_name.qualify_name(union_name)` — the *importing* module — in place
/// of the declaring one: this test goes red with a head of `Test.Maybe`.
#[test]
fn a_type_imported_under_an_alias_records_the_declaring_module() {
    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Maybe as M
        f : M.Maybe a -> M.Maybe a
        f m = m
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces)
        .expect("an aliased `Maybe` should canonicalize");

    let maybe_a = canonical::Type::Type(
        core_qual("Maybe.Maybe"),
        vec![canonical::Type::Variable("a".into())],
    );

    match module.values.get(&"f".into()).unwrap() {
        canonical::Value::TypedValue { tpe, .. } => assert_eq!(
            *tpe,
            canonical::Type::Arrow(Box::new(maybe_a.clone()), Box::new(maybe_a)),
            "the alias `M` names a route to `Maybe`, not a module of its own"
        ),
        other => panic!("expected a TypedValue, got {:?}", other),
    }
}

/// Two modules declaring one type name declare two types.
///
/// `Widget.Size` and the module under check's own `Size` share four letters and
/// nothing else: each `type` declaration introduces a genuinely new type, and a
/// canonical type that held only the spelling made these one value. The interface
/// here is built by canonicalizing `Widget` for real, so what is asserted is that
/// the declaring module survives the interface boundary as well as the annotation.
///
/// Mutation-checked by throwing the resolved module away again in
/// `Type::from_parser_type`'s `Some` arm —
/// `env.module_name().qualify_name(&declared.name.unqualified_name())`, which is
/// the old bare-`Name` behaviour spelled in the new type: both sides of the arrow
/// come back `Test.Size` and this test goes red.
#[test]
fn two_modules_declaring_one_type_name_are_two_types() {
    let widget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Size(..))
        type Size = Small
    "#})
    .expect("Widget should canonicalize");

    let mut interfaces = HashMap::new();
    interfaces.insert(widget.name.name().clone(), widget.to_interface(None));

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Widget
        type Size = Big
        resize : Size -> Widget.Size
        resize s = s
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces)
        .expect("a module declaring its own `Size` alongside `Widget`'s should canonicalize");

    let own = canonical::Type::Type(test_qual("Test.Size"), vec![]);
    let widgets = canonical::Type::Type(test_qual("Widget.Size"), vec![]);

    match module.values.get(&"resize".into()).unwrap() {
        canonical::Value::TypedValue { tpe, .. } => assert_eq!(
            *tpe,
            canonical::Type::Arrow(Box::new(own), Box::new(widgets)),
            "each side of the arrow names the module that declared its type"
        ),
        other => panic!("expected a TypedValue, got {:?}", other),
    }
}

/// A qualified type name that resolves to nothing is reported, and the name the
/// error carries is the whole written spelling.
///
/// `import Widget as W` followed by `W.Thing` names no declaration — `Widget`
/// declares no `Thing` — and `W` is a route rather than a module, so there is no
/// module half to peel off and report separately. Quoting the spelling back is
/// what lets the reader find it in their own source.
///
/// Mutation-checked by restoring the `None` arm's
/// `Ok(Type::Type(env.module_name().qualify_name(name), args))`: the module
/// canonicalizes cleanly again and `expect_err` panics.
#[test]
fn an_unresolved_qualified_type_name_is_reported_as_written() {
    let widget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Size(..))
        type Size = Small
    "#})
    .expect("Widget should canonicalize");

    let mut interfaces = HashMap::new();
    interfaces.insert(widget.name.name().clone(), widget.to_interface(None));

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        import Widget as W
        f : W.Thing -> W.Thing
        f x = x
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`W.Thing` names no declaration");
    // `from_parser_type` walks the annotation with `?`, so one annotation
    // yields one error however many times it names the type.
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::TypeNotFound(name, _, _) => assert_eq!(
            name.as_str(),
            "W.Thing",
            "the alias is part of the spelling, not a module to be peeled off"
        ),
        other => panic!("expected TypeNotFound, got {:?}", other),
    }
}

// ── ERR-15: "did you mean …?" on an unresolved type name ─────────────────────

/// `Error::TypeNotFound` for a type the module declares itself: `Widgt` is one edit
/// from `Widget`, so the error carries `Widget` and the label says so.
///
/// Mutation-checked by building `Error::TypeNotFound(.., None)` unconditionally at the
/// `None` arm of `Type::from_parser_type` (skipping `suggest_name`): the first assertion
/// goes red because `suggestion` becomes `None`.
#[test]
fn an_unresolved_type_suggests_a_near_miss_declared_here() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (label)
        type Widget = Widget
        label : Widgt
        label = Widget
    "#};

    let errors = canonicalize_standalone(source).expect_err("`Widgt` is declared nowhere");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "Widgt");
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("Widget"));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(
        labels[0].message.contains("did you mean `Widget`?"),
        "the label should carry the suggestion, got {:?}",
        labels[0].message
    );
}

/// `Error::TypeNotFound` for a type an import exposes: the candidates are every type
/// name in scope, not only the module's own.
///
/// Mutation-checked the same way as
/// [`an_unresolved_type_suggests_a_near_miss_declared_here`].
#[test]
fn an_unresolved_type_suggests_a_near_miss_that_is_imported() {
    let widget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Widget(..))
        type Widget = Widget
    "#})
    .expect("Widget should canonicalize");
    let mut interfaces = HashMap::new();
    interfaces.insert(widget.name.name().clone(), widget.to_interface(None));

    let source = indoc::indoc! {r#"
        module Test exposing (label)
        import Widget exposing (Widget(..))
        label : Widgt
        label = Widget
    "#};

    let errors =
        canonicalize_with_interfaces(source, &interfaces).expect_err("`Widgt` is declared nowhere");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "Widgt");
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("Widget"));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
}

/// `Error::TypeNotFound` with nothing near it in scope carries no suggestion, and the
/// label says no more than it did before.
///
/// Mutation-checked by filling the suggestion with the first candidate whatever its
/// distance: `Widget` is suggested for `Nope` and the first assertion goes red.
#[test]
fn an_unresolved_type_with_no_near_miss_has_no_suggestion() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (label)
        type Widget = Widget
        label : Nope
        label = Widget
    "#};

    let errors = canonicalize_standalone(source).expect_err("`Nope` is declared nowhere");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "Nope");
            assert_eq!(suggestion, &None);
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].message, "no type of this name is in scope");
}

/// A `let` binding's annotation is read through a `ScopedEnvironment`, so its misspelt type
/// reaches `type_names` on the scope rather than on the root, and the suggestion has to
/// survive the delegation.
///
/// Mutation-checked by replacing the body of `ScopedEnvironment::type_names` with
/// `Vec::new()`: `suggestion` becomes `None` and the assertion goes red.
#[test]
fn an_unresolved_type_in_a_let_annotation_suggests_a_near_miss() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        type Widget = Widget
        f n =
          let
            w : Widgt
            w = Widget
          in
          w
    "#};

    let errors = canonicalize_with_scalars(source).expect_err("`Widgt` is declared nowhere");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "Widgt");
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("Widget"));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
}

/// A qualified spelling is suggested in its own qualifier: `W.Sizee` under
/// `import Widget as W` is one edit from `W.Size`, and the suggestion keeps the alias. The
/// prefix is live, so this stays a missing type and not a missing import (`ERR-26`).
///
/// Mutation-checked by making `RootEnvironment::type_names` return only the keys with no
/// `.` in them: `suggestion` becomes `None` and the assertion goes red. Also by making
/// `unimported_prefix` return `Some` unconditionally: the error becomes `ModuleNotImported`
/// and the `match` goes red.
#[test]
fn an_unresolved_qualified_type_suggests_a_near_miss_under_its_own_prefix() {
    use zelkova_compiler::PhaseError;

    let widget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Size(..))
        type Size = Size
    "#})
    .expect("Widget should canonicalize");
    let mut interfaces = scalar_interfaces();
    interfaces.insert(widget.name.name().clone(), widget.to_interface(None));

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget as W
        f : W.Sizee -> Int
        f x = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`W.Sizee` names no declaration");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "W.Sizee");
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("W.Size"));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
    assert!(
        errors[0].labels()[0]
            .message
            .contains("did you mean `W.Size`?"),
        "got {:?}",
        errors[0].labels()
    );
}

/// The inverse: a qualified spelling is never corrected to a bare name. With only `Size`
/// in scope unqualified, `W.Sizee` is not suggested `Size`, because that would send the
/// reader to a different module's type than the one the `W.` says they meant. `W` is a
/// live qualifier here, so the miss is a missing type and not a missing import.
///
/// Mutation-checked by dropping the `rsplit_once('.')` split in `suggest_name` so that
/// every target is measured over the bare candidates: `Size` is suggested and the
/// assertion goes red.
#[test]
fn an_unresolved_qualified_type_is_not_suggested_a_bare_name() {
    let gadget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Gadget(..))
        type Gadget = Gadget
    "#})
    .expect("Widget should canonicalize");
    let mut interfaces = scalar_interfaces();
    interfaces.insert(gadget.name.name().clone(), gadget.to_interface(None));

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget as W
        type Size = Size
        f : W.Sizee -> Int
        f x = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`W.Sizee` names no declaration");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "W.Sizee");
            assert_eq!(suggestion, &None);
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
}

/// The head of an `instance` goes through the same lookup, so a misspelt type there
/// carries the suggestion too.
///
/// Mutation-checked by passing `None` in `instance_head_type`'s `TypeNotFound`: the
/// assertion on `suggestion` goes red.
#[test]
fn an_unresolved_instance_head_type_suggests_a_near_miss() {
    let source = with_instance("instance Eq (Pairr a b) where\n  eq x y =\n    True\n");

    match class_errors(&source).as_slice() {
        [canonical::Error::TypeNotFound(name, _, suggestion)] => {
            assert_eq!(name.as_str(), "Pairr");
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("Pair"));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
}

// ── ERR-26: a qualified type whose prefix qualifies no import ────────────────

/// The interfaces a test of a qualified type needs: the scalars, and a `Widget` module
/// declaring `Size`.
fn widget_size_interfaces() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let widget = canonicalize_standalone(indoc::indoc! {r#"
        module Widget exposing (Size(..))
        type Size = Size
    "#})
    .expect("Widget should canonicalize");
    let mut interfaces = scalar_interfaces();
    interfaces.insert(widget.name.name().clone(), widget.to_interface(None));
    interfaces
}

/// The messages of the errors that `source` canonicalizes with against `Widget`, which
/// exposes `Size(..)` and no value.
fn messages_against_widget(source: &str) -> Vec<String> {
    use zelkova_compiler::PhaseError;

    canonicalize_with_interfaces(source, &widget_size_interfaces())
        .expect_err("the source names something `Widget` does not expose")
        .iter()
        .map(|e| e.message())
        .collect()
}

/// A qualified value that an imported module does not expose is reported under the spelling
/// written, `Widget.label`, and not under the module being checked (`BUG-47`). An unqualified
/// miss is looked up in the module itself and is still reported under it.
///
/// Mutation-checked by building the `VariableNotFound` in `Expression::from_parser` with
/// `env.module_name().qualify_name(name).to_name()` again: the qualified assertion goes red,
/// naming `Test.Widget.label`.
#[test]
fn qualified_value_an_import_does_not_expose_is_reported_as_written() {
    let qualified = indoc::indoc! {r#"
        module Test exposing (x)
        import Widget
        x : Int
        x = Widget.label
    "#};
    assert_eq!(
        messages_against_widget(qualified),
        vec!["cannot find a value named `Widget.label`".to_string()]
    );

    let unqualified = indoc::indoc! {r#"
        module Test exposing (x)
        import Widget
        x : Int
        x = label
    "#};
    assert_eq!(
        messages_against_widget(unqualified),
        vec!["cannot find a value named `Test.label`".to_string()]
    );
}

/// The same for a constructor, in an expression and in a pattern: `Widget.Missing` is
/// reported as written, `Missing` under the module being checked.
///
/// Mutation-checked by restoring `env.module_name().qualify_name(name).to_name()` in the
/// expression arm, and then in the pattern arm, of `from_parser`: each turns the matching
/// assertion red.
#[test]
fn qualified_constructor_an_import_does_not_expose_is_reported_as_written() {
    let in_expression = indoc::indoc! {r#"
        module Test exposing (x)
        import Widget
        x : Widget.Size
        x = Widget.Missing
    "#};
    assert_eq!(
        messages_against_widget(in_expression),
        vec!["cannot find a type constructor named `Widget.Missing`".to_string()]
    );

    let in_pattern = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget
        f : Widget.Size -> Int
        f s =
          case s of
            Widget.Missing -> 1
            _ -> 2
    "#};
    assert_eq!(
        messages_against_widget(in_pattern),
        vec!["cannot find a type constructor named `Widget.Missing`".to_string()]
    );

    let unqualified = indoc::indoc! {r#"
        module Test exposing (x)
        import Widget
        x : Widget.Size
        x = Missing
    "#};
    assert_eq!(
        messages_against_widget(unqualified),
        vec!["cannot find a type constructor named `Test.Missing`".to_string()]
    );
}

// ── ERR-23: an unknown constructor in a pattern is underlined alone ──────────

/// The source text each error of `source` underlines with its first label, in the order the
/// errors come, for a module canonicalized against `Widget` (`Size(..)`, no value).
fn carets_against_widget(source: &str) -> Vec<String> {
    use zelkova_compiler::PhaseError;

    canonicalize_with_interfaces(source, &widget_size_interfaces())
        .expect_err("the source names a constructor that does not resolve")
        .iter()
        .map(|e| {
            let labels = e.labels();
            assert!(!labels.is_empty(), "no label on {:?}", e);
            source[labels[0].span.to_range()].to_string()
        })
        .collect()
}

fn assert_carets(source: &str, expected: &[&str]) {
    assert_eq!(carets_against_widget(source), expected, "source:\n{source}");
}

/// A constructor that does not resolve is underlined by its name, whatever the pattern
/// holds after it. The span of such a pattern covers the arguments too; the label's is the
/// name's prefix of it. Here: an applied constructor in a `case` branch.
///
/// Mutation-checked by passing `p.span` in place of `name_span` to `Error::VariantNotFound`
/// in `Pattern::from_parser`: the caret reads `Circl n` and this goes red, as do each of
/// the next three and the tests after them.
#[test]
fn an_unknown_constructor_in_a_branch_is_underlined_without_its_arguments() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Int
            f : Shape -> Int
            f s =
              case s of
                Circl n -> 1
                _ -> 2
        "#},
        &["Circl"],
    );
}

/// The same, nested as the argument of a constructor that does resolve.
#[test]
fn an_unknown_constructor_nested_in_a_pattern_is_underlined_without_its_arguments() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Shape
            f : Shape -> Int
            f s =
              case s of
                Circle (Circl m) -> 1
                _ -> 2
        "#},
        &["Circl"],
    );
}

/// The same, qualified by an alias: the caret covers the whole dotted spelling and none of
/// the arguments.
#[test]
fn an_unknown_aliased_constructor_is_underlined_without_its_arguments() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            import Widget as S
            f : S.Size -> Int
            f s =
              case s of
                S.Circl n -> 1
                _ -> 2
        "#},
        &["S.Circl"],
    );
}

/// The same, qualified by the module's own name.
#[test]
fn an_unknown_module_qualified_constructor_is_underlined_without_its_arguments() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            import Widget
            f : Widget.Size -> Int
            f s =
              case s of
                Widget.Circl n -> 1
                _ -> 2
        "#},
        &["Widget.Circl"],
    );
}

/// Every position a constructor pattern can occupy underlines the name alone: a
/// declaration's parameter, parenthesised and doubly so, a later parameter, an argument of
/// a constructor that resolves, a tuple's element, a branch head in parentheses, and an
/// applied pattern whose arguments are on later lines or after a comment. The span of a
/// parenthesised pattern is the inner one's, so none of these starts before the name. A
/// record pattern's entry and a `let` binding's head are the next test's.
///
/// Mutation-checked with the same revert as the test above: every case goes red.
#[test]
fn an_unknown_constructor_pattern_is_underlined_alone_in_every_position() {
    let in_context = |pattern_site: &str| {
        indoc::formatdoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Int
            {pattern_site}
        "#}
    };

    // A declaration's head pattern.
    assert_carets(&in_context("f : Shape -> Int\nf (Circl n) = 1"), &["Circl"]);
    assert_carets(
        &in_context("f : Shape -> Int\nf ((Circl n)) = 1"),
        &["Circl"],
    );
    // A parameter after another, and an argument of a constructor that does resolve.
    assert_carets(
        &in_context("f : Int -> Shape -> Int\nf k (Circl n) = 1"),
        &["Circl"],
    );
    assert_carets(
        &in_context("f : Shape -> Int\nf (Circle (Circl n)) = 1"),
        &["Circl"],
    );
    // A tuple's elements, bare and parenthesised.
    assert_carets(
        &in_context("f : (Shape, Int) -> Int\nf (Circl n, k) = 1"),
        &["Circl"],
    );
    assert_carets(
        &in_context("f : (Int, Shape) -> Int\nf (k, (Circl n)) = 1"),
        &["Circl"],
    );
    // A `case` branch head in parentheses, beside a second unknown constructor.
    assert_carets(
        &in_context(
            "f : Shape -> Int\nf s =\n  case s of\n    (Circl n) -> 1\n    Squar a b -> 2\n    _ -> 3",
        ),
        &["Circl", "Squar"],
    );
    // Arguments on the lines after the name, and a comment between name and argument.
    assert_carets(
        &in_context("f : Shape -> Int\nf s =\n  case s of\n    Circl\n      n -> 1\n    _ -> 2"),
        &["Circl"],
    );
    assert_carets(
        &in_context("f : Shape -> Int\nf s =\n  case s of\n    Circl {- why -} n -> 1\n    _ -> 2"),
        &["Circl"],
    );
}

/// A record pattern's entry and a `let` binding's head are positions of their own in the
/// grammar.
///
/// Mutation-checked with the same revert: it goes red.
#[test]
fn an_unknown_constructor_pattern_is_underlined_alone_in_a_record_and_a_let() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Int
            f : { a : Shape } -> Int
            f { a = Circl n } = 1
        "#},
        &["Circl"],
    );

    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Int
            f : Shape -> Int
            f s =
              let
                Circl n = s
              in
                1
        "#},
        &["Circl"],
    );
}

/// A name that is not ASCII is measured in bytes, as a span is: `Çircl` is five characters
/// and six bytes, and the qualified `Ü.Çircl`, under an alias that is not ASCII either, is
/// seven characters and nine.
///
/// Mutation-checked by taking the prefix's length from `name.as_str().chars().count()`: the
/// caret then stops a byte short (`Çirc`) and this goes red at its first assertion. The
/// same revert as the first of these tests turns it red too.
#[test]
fn an_unknown_constructor_pattern_with_a_non_ascii_name_is_underlined_whole() {
    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            type Shape = Dot | Circle Int
            f : Shape -> Int
            f s =
              case s of
                Çircl n -> 1
                _ -> 2
        "#},
        &["Çircl"],
    );

    assert_carets(
        indoc::indoc! {r#"
            module Test exposing (f)
            import Widget as Ü
            f : Ü.Size -> Int
            f s =
              case s of
                Ü.Çircl n -> 1
                _ -> 2
        "#},
        &["Ü.Çircl"],
    );
}

/// A constructor two unqualified imports expose is underlined by its name alone when it is
/// applied, as it is in an expression, and not with its arguments.
///
/// Mutation-checked by passing `p.span` in place of `name_span` to `Error::AmbiguousVariants`
/// in `Pattern::from_parser`: the caret reads `Circle n` and this goes red.
#[test]
fn an_ambiguous_applied_constructor_pattern_is_underlined_without_its_arguments() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    for module in ["Widget", "Gadget"] {
        publish(
            &format!("module {module} exposing (Shape(..))\ntype Shape = Circle Int\n"),
            &mut interfaces,
        );
    }
    let source = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget exposing (Shape(..))
        import Gadget exposing (Shape(..))
        f : Widget.Shape -> Int
        f s =
          case s of
            Circle n -> 1
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    let [error @ canonical::Error::AmbiguousVariants(..)] = errors.as_slice() else {
        panic!("expected one AmbiguousVariants, got {:?}", errors);
    };
    assert_eq!(
        error.labels()[0].span.to_range(),
        nth_range(source, "Circle", 0)
    );
    assert_eq!(&source[error.labels()[0].span.to_range()], "Circle");
}

/// An applied constructor under a prefix that is not imported is underlined by its whole
/// dotted name and none of its arguments, in each of the three forms of the miss: a module
/// never imported, the module's own name, and a module's name where it is imported under
/// an alias.
///
/// Mutation-checked by passing `p.span` in place of `name_span` to `Error::ModuleNotImported`
/// in `Pattern::from_parser`: each caret reads `... n` with its argument and this goes red
/// at its first assertion. Each case's `PrefixMiss` is asserted too, and goes red when the arm
/// raises `VariantNotFound` in place of `ModuleNotImported` for that case (mutation-checked by
/// making the `ModuleNotImported` arm push `VariantNotFound`).
#[test]
fn an_applied_constructor_under_an_unimported_prefix_is_underlined_without_its_arguments() {
    let in_context = |imports: &str, constructor: &str| {
        indoc::formatdoc! {r#"
            module Test exposing (f)
            {imports}
            type Shape = Dot | Circle Int
            f : Shape -> Int
            f s =
              case s of
                {constructor} n -> 1
                _ -> 2
        "#}
    };

    // The kind of miss each case reports, read off the error itself: the caret text alone
    // would read the same had the name fallen through to `VariantNotFound`.
    let miss_of = |source: &str| {
        let errors = canonicalize_with_interfaces(source, &widget_size_interfaces())
            .expect_err("the source names a constructor under a prefix that is not imported");
        match errors.as_slice() {
            [canonical::Error::ModuleNotImported(_, _, miss)] => miss.clone(),
            other => panic!("expected one ModuleNotImported, got {:?}", other),
        }
    };

    // Never imported: `NotImported`.
    let source = in_context("", "Widgt.Circle");
    assert_carets(&source, &["Widgt.Circle"]);
    assert_eq!(miss_of(&source), canonical::PrefixMiss::NotImported(None));
    // The module being checked: `OwnModule`.
    let source = in_context("", "Test.Circle");
    assert_carets(&source, &["Test.Circle"]);
    assert_eq!(miss_of(&source), canonical::PrefixMiss::OwnModule);
    // Imported under an alias, written by its own name: `ImportedAs`.
    let source = in_context("import Widget as W", "Widget.Circle");
    assert_carets(&source, &["Widget.Circle"]);
    assert_eq!(
        miss_of(&source),
        canonical::PrefixMiss::ImportedAs("W".into())
    );
}

/// Under `import Widget as W` the spelling reported is the alias the user wrote, `W.label` and
/// `W.Missing`, and not the module's own name: the reason the payload is a spelling (a `Name`)
/// and not a resolved module.
///
/// Mutation-checked by making `reported_name` skip its qualified branch (the value assertion
/// goes red, naming `Test.W.label`), and by restoring
/// `env.module_name().qualify_name(name).to_name()` in the pattern arm alone (the pattern
/// assertion goes red, naming `Test.W.Missing`).
#[test]
fn qualified_miss_under_an_alias_is_reported_with_the_alias() {
    let value = indoc::indoc! {r#"
        module Test exposing (x)
        import Widget as W
        x : Int
        x = W.label
    "#};
    assert_eq!(
        messages_against_widget(value),
        vec!["cannot find a value named `W.label`".to_string()]
    );

    let in_pattern = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget as W
        f : W.Size -> Int
        f s =
          case s of
            W.Missing -> 1
            _ -> 2
    "#};
    assert_eq!(
        messages_against_widget(in_pattern),
        vec!["cannot find a type constructor named `W.Missing`".to_string()]
    );
}

/// A qualified type whose module the file never imports is reported as the missing
/// import, with the caret under the whole dotted name, and not as a missing type called
/// `Widget.Size`.
///
/// Mutation-checked by deleting the `unimported_prefix` call from `Type::from_parser_type`'s
/// `Unqualified` arm: the error comes back as `TypeNotFound` and this test goes red.
#[test]
fn qualified_type_of_an_unimported_module_reports_the_missing_import() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : Widget.Size -> Int
        f x = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &widget_size_interfaces())
        .expect_err("`Widget` is not imported, so `Widget.Size` names nothing");

    match errors.as_slice() {
        [canonical::Error::ModuleNotImported(module, span, miss)] => {
            assert_eq!(module.as_str(), "Widget");
            assert_eq!(*miss, canonical::PrefixMiss::NotImported(None));
            let start = source.find("Widget.Size").unwrap();
            assert_eq!(
                span.span().map(|s| s.to_range()),
                Some(start..start + "Widget.Size".len())
            );
        }
        other => panic!("expected one ModuleNotImported, got {:?}", other),
    }

    assert_eq!(errors[0].message(), "no module named `Widget` is imported");
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "got {:?}", labels);
    assert_eq!(labels[0].message, "the module `Widget` is not imported");
    assert!(
        errors[0]
            .notes()
            .iter()
            .any(|n| n.contains("import Widget")),
        "the note should name the import to add, got {:?}",
        errors[0].notes()
    );
}

/// A misspelt qualifier on a type suggests the qualifier in scope that was probably meant.
///
/// Mutation-checked by passing an empty candidate set to `suggest` in `unimported_prefix`:
/// the suggestion becomes `None` and this test goes red.
#[test]
fn misspelt_module_prefix_on_a_type_suggests_the_imported_module() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget
        f : Widgt.Size -> Int
        f x = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &widget_size_interfaces())
        .expect_err("`Widgt` is no qualifier");

    match errors.as_slice() {
        [canonical::Error::ModuleNotImported(module, _, miss)] => {
            assert_eq!(module.as_str(), "Widgt");
            assert_eq!(
                *miss,
                canonical::PrefixMiss::NotImported(Some("Widget".into()))
            );
        }
        other => panic!("expected one ModuleNotImported, got {:?}", other),
    }
    assert!(
        errors[0].labels()[0]
            .message
            .contains("did you mean `Widget`?"),
        "got {:?}",
        errors[0].labels()
    );
}

/// A type written with the real name of a module that is imported under an alias is
/// told to use the alias.
///
/// Mutation-checked by deleting the `unimported_prefix` call from `Type::from_parser_type`'s
/// `Unqualified` arm: the error comes back as `TypeNotFound` and this test goes red.
#[test]
fn qualified_type_written_with_the_module_name_under_an_alias_is_told_the_alias() {
    use zelkova_compiler::PhaseError;

    let aliased = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget as W
        f : W.Size -> Int
        f x = 1
    "#};
    canonicalize_with_interfaces(aliased, &widget_size_interfaces()).expect("`W` is the qualifier");

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        import Widget as W
        f : Widget.Size -> Int
        f x = 1
    "#};
    let errors = canonicalize_with_interfaces(source, &widget_size_interfaces())
        .expect_err("`Widget` is not a qualifier once the import is aliased");

    match errors.as_slice() {
        [
            canonical::Error::ModuleNotImported(
                module,
                span,
                canonical::PrefixMiss::ImportedAs(alias),
            ),
        ] => {
            assert_eq!(module.as_str(), "Widget");
            assert_eq!(alias.as_str(), "W");
            let start = source.find("Widget.Size").unwrap();
            assert_eq!(
                span.span().map(|s| s.to_range()),
                Some(start..start + "Widget.Size".len())
            );
        }
        other => panic!(
            "expected one ModuleNotImported(ImportedAs), got {:?}",
            other
        ),
    }
    assert_eq!(
        errors[0].message(),
        "`Widget` is imported as `W`, not as `Widget`"
    );
    assert_eq!(
        errors[0].labels()[0].message,
        "write `W` where `Widget` is written"
    );
}

/// A type written with the name of the module being checked is not a missing import: a
/// module's own types are written unqualified.
///
/// Mutation-checked by deleting the `unimported_prefix` call from `Type::from_parser_type`'s
/// `Unqualified` arm: the error comes back as `TypeNotFound` and this test goes red.
#[test]
fn qualified_type_with_the_modules_own_name_is_not_a_missing_import() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        type Size = Size
        f : Test.Size -> Int
        f x = 1
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a module does not import itself, so `Test.Size` names nothing");

    match errors.as_slice() {
        [canonical::Error::ModuleNotImported(module, span, canonical::PrefixMiss::OwnModule)] => {
            assert_eq!(module.as_str(), "Test");
            let start = source.find("Test.Size").unwrap();
            assert_eq!(
                span.span().map(|s| s.to_range()),
                Some(start..start + "Test.Size".len())
            );
        }
        other => panic!("expected one ModuleNotImported(OwnModule), got {:?}", other),
    }
    assert!(
        errors[0]
            .notes()
            .iter()
            .any(|n| n.contains("without `Test.`")),
        "got {:?}",
        errors[0].notes()
    );
}

/// An instance head goes through the same split: a qualified type of a module the file
/// never imports is the missing import, with the caret under the written name.
///
/// Mutation-checked by deleting the `unimported_prefix` call from `instance_head_type`: the
/// error comes back as `TypeNotFound` and this test goes red.
#[test]
fn qualified_instance_head_type_of_an_unimported_module_reports_the_missing_import() {
    use zelkova_compiler::PhaseError;

    let source = with_instance("instance Eq (Widget.Size) where\n  eq x y =\n    True\n");

    let errors = class_errors(&source);
    match errors.as_slice() {
        [canonical::Error::ModuleNotImported(module, span, miss)] => {
            assert_eq!(module.as_str(), "Widget");
            assert_eq!(*miss, canonical::PrefixMiss::NotImported(None));
            assert_eq!(
                span.span().map(|s| s.to_range()),
                Some(nth_range(&source, "Widget.Size", 0))
            );
        }
        other => panic!("expected one ModuleNotImported, got {:?}", other),
    }
    assert_eq!(
        errors[0].labels()[0].message,
        "the module `Widget` is not imported"
    );
}

// ── BUG-16: a type name that resolves to nothing is an error ─────────────────

/// An annotation naming a type nothing in scope declares is rejected, and the
/// caret sits under the name.
///
/// Mutation-checked by restoring the `None` arm's
/// `Ok(Type::Type(env.module_name().qualify_name(name), args))`: the module
/// canonicalizes cleanly again and `expect_err` panics.
#[test]
fn an_undeclared_type_name_in_an_annotation_is_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (label)
        label : Nope
        label = 1
    "#};

    let errors = canonicalize_standalone(source).expect_err("`Nope` is declared nowhere");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::TypeNotFound(name, _, _) => assert_eq!(name.as_str(), "Nope"),
        other => panic!("expected TypeNotFound, got {:?}", other),
    }

    let start = source.find("Nope").expect("source names `Nope`");
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + "Nope".len()),
        "the caret must sit under the name that resolved to nothing"
    );
}

/// A type *variable* resolves through nothing and is not an unresolved type
/// name: it is bound by the annotation it appears in.
///
/// Mutation-checked by raising `TypeNotFound` from `from_parser_type`'s
/// `TypeKind::Variable` arm as well: this test goes red and
/// `typed_identity_function` with it.
#[test]
fn a_type_variable_is_not_an_undeclared_type_name() {
    let source = indoc::indoc! {r#"
        module Test exposing (label)
        label : a -> a
        label x = x
    "#};

    canonicalize_standalone(source).expect("a type variable resolves to nothing by design");
}

/// A `type` declaration may name any type its own module declares, itself
/// included — `type Never = JustOneMore Never` is `Basics`' own.
///
/// Mutation-checked by deleting the `insert_declared_type` loop `canonicalize`
/// runs before `do_types`: both declarations are then canonicalized against an
/// environment that has not heard of either, and each variant's argument is a
/// `TypeNotFound`.
#[test]
fn a_type_declaration_may_name_its_own_module_s_types() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Never = JustOneMore Never
        type Chain = Link Never
    "#};

    let module = canonicalize_standalone(source)
        .expect("a declaration names the types its own module declares");

    let never = canonical::Type::Type(test_qual("Test.Never"), vec![]);

    let argument_of = |type_name: &str, variant: usize| {
        module.types.get(&type_name.into()).unwrap().variants[variant]
            .type_parameters
            .clone()
    };

    assert_eq!(
        argument_of("Never", 0),
        vec![never.clone()],
        "a declaration names itself"
    );
    assert_eq!(
        argument_of("Chain", 0),
        vec![never],
        "a declaration names a sibling written above it"
    );
}

/// The same, for a sibling declared *below* the one naming it — a file's
/// declarations are one scope rather than a sequence.
///
/// Mutation-checked the same way: with the pre-registration loop gone, `Flag`
/// is unknown at the point `Holder` is canonicalized and this goes red while
/// the test above keeps passing on its `Chain` half only by accident of order.
#[test]
fn a_type_declaration_may_name_a_type_declared_below_it() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Holder = Holds Flag
        type Flag = Up | Down
    "#};

    let module =
        canonicalize_standalone(source).expect("a declaration names a sibling written below it");

    assert_eq!(
        module.types.get(&"Holder".into()).unwrap().variants[0].type_parameters,
        vec![canonical::Type::Type(test_qual("Test.Flag"), vec![])]
    );
}

/// A second `type` declaration of one name is an error under the second declaration, with
/// the first labelled beside it. The second used to replace the first in silence.
///
/// Mutation-checked by deleting the `declared.get` early return in `do_types`: the module
/// canonicalizes with one type `Size` built by `Big`, and `expect_err` panics.
#[test]
fn a_type_declared_twice_is_an_error_under_the_second_with_the_first_labelled() {
    let source = indoc::indoc! {r#"
        module Test exposing (Size)

        type Size
          = Small

        type Size
          = Big
    "#};

    let errors = canonicalize_with_interfaces(source, &HashMap::new())
        .expect_err("two declarations of one type are an error");
    let [error @ canonical::Error::TypeDeclaredTwice(name, second, first)] = errors.as_slice()
    else {
        panic!("expected one TypeDeclaredTwice, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Size");

    let first_declaration = nth_range_of(source, "type Size\n  = Small", 0);
    let second_declaration = nth_range_of(source, "type Size\n  = Big", 0);
    // The spans on the variant itself, not only the ones the labels render.
    assert_eq!(
        second.span().map(|span| span.to_range()),
        Some(second_declaration.clone())
    );
    assert_eq!(
        first.span().map(|span| span.to_range()),
        Some(first_declaration.clone())
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, second_declaration), (false, first_declaration)]
    );
}

/// Every repeat is reported, each naming the first declaration, and a repeat of one name does
/// not hide another's.
///
/// Mutation-checked by recording every declaration in `do_types`'s `declared` map rather than
/// only the first of a name: the third `Size` then names the second as its first, and the
/// range assertion goes red.
#[test]
fn every_repeated_type_declaration_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Size = Small
        type Colour = Red
        type Size = Big
        type Colour = Blue
        type Size = Huge
    "#};

    let errors = canonicalize_with_interfaces(source, &HashMap::new())
        .expect_err("repeated types are an error");
    let repeats: Vec<_> = errors
        .iter()
        .map(|error| match error {
            canonical::Error::TypeDeclaredTwice(name, _, _) => {
                (name.as_str().to_owned(), label_ranges(error))
            }
            other => panic!("expected only TypeDeclaredTwice, got {:?}", other),
        })
        .collect();

    assert_eq!(
        repeats,
        vec![
            (
                "Size".to_owned(),
                vec![
                    (true, range_of(source, "type Size = Big")),
                    (false, range_of(source, "type Size = Small")),
                ]
            ),
            (
                "Colour".to_owned(),
                vec![
                    (true, range_of(source, "type Colour = Blue")),
                    (false, range_of(source, "type Colour = Red")),
                ]
            ),
            (
                "Size".to_owned(),
                vec![
                    (true, range_of(source, "type Size = Huge")),
                    (false, range_of(source, "type Size = Small")),
                ]
            ),
        ]
    );
}

/// A repeat whose arity differs from the first declaration's is the only error the module
/// reports: the first declaration's use of itself is checked against the first's arity, and
/// its constructor `Nil` still resolves in a use below.
///
/// Mutation-checked by registering every declaration in `canonicalize`'s arity pre-pass
/// (dropping the `registered.insert` guard): the repeat's arity replaces the first's, and a
/// `TypeArityMismatch` (`List` takes 0 type arguments) joins the `TypeDeclaredTwice`.
#[test]
fn a_repeat_of_a_different_arity_does_not_disturb_the_first_declaration() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type List a
          = Cons a (List a)
          | Nil

        type List
          = X

        empty : List a
        empty = Nil
    "#};

    let errors = canonicalize_with_interfaces(source, &HashMap::new())
        .expect_err("two declarations of one type are an error");
    let [error @ canonical::Error::TypeDeclaredTwice(name, second, first)] = errors.as_slice()
    else {
        panic!("expected only one TypeDeclaredTwice, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "List");

    let first_declaration = nth_range_of(source, "type List a", 0);
    let second_declaration = nth_range_of(source, "type List\n  = X", 0);
    assert_eq!(
        second.span().map(|span| span.to_range()),
        Some(second_declaration.clone())
    );
    assert_eq!(
        first.span().map(|span| span.to_range()).map(|r| r.start),
        Some(first_declaration.start)
    );
    assert_eq!(label_ranges(error).len(), 2);
}

/// A second `infix` declaration of one operator is an error under the second declaration,
/// with the first labelled beside it, and the module keeps the first. The second used to
/// replace the first in silence.
///
/// Mutation-checked by deleting the `declared.get` early return in `do_infixes`: no error is
/// reported and the `[error]` pattern fails on an empty list.
#[test]
fn an_operator_declared_twice_is_an_error_under_the_second_with_the_first_labelled() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = add

        infix right 7 (+) = mul

        add : a -> b -> a
        add a b =
          a

        mul : a -> b -> a
        mul a b =
          a
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let [error @ canonical::Error::InfixDeclaredTwice(operator, second, first)] = errors.as_slice()
    else {
        panic!("expected one InfixDeclaredTwice, got {:?}", errors);
    };
    assert_eq!(operator.as_str(), "+");

    let first_declaration = range_of(source, "infix left 6 (+) = add");
    let second_declaration = range_of(source, "infix right 7 (+) = mul");
    // The spans on the variant itself, not only the ones the labels render.
    assert_eq!(
        second.span().map(|span| span.to_range()),
        Some(second_declaration.clone())
    );
    assert_eq!(
        first.span().map(|span| span.to_range()),
        Some(first_declaration.clone())
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, second_declaration), (false, first_declaration)]
    );

    // The first declaration is the one the module keeps.
    let kept = module
        .infixes
        .get(&zelkova_compiler::name::Name::from("+"))
        .expect("the first declaration of `+` is kept");
    assert_eq!(kept.function_name.as_str(), "add");
    assert_eq!(kept.precedence, 6);
}

/// Every repeat is reported, each naming the first declaration, and a repeat of one operator
/// does not hide another's.
///
/// Mutation-checked by recording every declaration in `do_infixes`'s `declared` map rather
/// than only the first of an operator: the third `(+)` then names the second as its first,
/// and the range assertion goes red.
#[test]
fn every_repeated_infix_declaration_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = add
        infix left 7 (*) = mul
        infix right 6 (+) = add
        infix right 7 (*) = mul
        infix non 6 (+) = add

        add : a -> b -> a
        add a b =
          a

        mul : a -> b -> a
        mul a b =
          a
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let repeats: Vec<_> = errors
        .iter()
        .map(|error| match error {
            canonical::Error::InfixDeclaredTwice(operator, _, _) => {
                (operator.as_str().to_owned(), label_ranges(error))
            }
            other => panic!("expected only InfixDeclaredTwice, got {:?}", other),
        })
        .collect();

    assert_eq!(
        repeats,
        vec![
            (
                "+".to_owned(),
                vec![
                    (true, range_of(source, "infix right 6 (+) = add")),
                    (false, range_of(source, "infix left 6 (+) = add")),
                ]
            ),
            (
                "*".to_owned(),
                vec![
                    (true, range_of(source, "infix right 7 (*) = mul")),
                    (false, range_of(source, "infix left 7 (*) = mul")),
                ]
            ),
            (
                "+".to_owned(),
                vec![
                    (true, range_of(source, "infix non 6 (+) = add")),
                    (false, range_of(source, "infix left 6 (+) = add")),
                ]
            ),
        ]
    );
}

/// A repeat of an operator is the only error of a module whose first declaration is
/// invalid beside it: the first names a function that does not exist and is reported as
/// such, and the repeat is reported against it. The first counts as the first whether or not
/// its function exists.
///
/// Mutation-checked by moving `declared.insert` in `do_infixes` into the `function_exist`
/// branch, so that an invalid first is forgotten: the repeat is then registered instead and
/// the `InfixDeclaredTwice` is missing.
#[test]
fn a_first_infix_declaration_naming_a_missing_function_still_counts_as_the_first() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = nope

        infix right 7 (+) = mul

        mul : a -> b -> a
        mul a b =
          a
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let [
        canonical::Error::InfixReferenceInvalidValue(operator, function, invalid),
        repeat @ canonical::Error::InfixDeclaredTwice(repeated, second, first),
    ] = errors.as_slice()
    else {
        panic!(
            "expected InfixReferenceInvalidValue then InfixDeclaredTwice, got {:?}",
            errors
        );
    };
    assert_eq!(operator.as_str(), "+");
    assert_eq!(function.as_str(), "nope");
    assert_eq!(repeated.as_str(), "+");

    let first_declaration = range_of(source, "infix left 6 (+) = nope");
    let second_declaration = range_of(source, "infix right 7 (+) = mul");
    assert_eq!(
        invalid.span().map(|span| span.to_range()),
        Some(first_declaration.clone())
    );
    assert_eq!(
        second.span().map(|span| span.to_range()),
        Some(second_declaration.clone())
    );
    assert_eq!(
        first.span().map(|span| span.to_range()),
        Some(first_declaration.clone())
    );
    assert_eq!(
        label_ranges(repeat),
        vec![(true, second_declaration), (false, first_declaration)]
    );
}

/// An expression using a repeated operator groups by the first declaration: the repeat is
/// not entered into the environment that resolves it. `a + b + c` under `infix left 6 (+)
/// = add` then `infix right 7 (+) = mul` is `(a + b) + c` over `add`, not `a + (b + c)`
/// over `mul`.
///
/// Mutation-checked by calling `env.insert_local_infix` with the repeat before `do_infixes`
/// returns its `InfixDeclaredTwice`: the shape becomes `mul(a, mul(b, c))` and the
/// assertion goes red.
#[test]
fn an_expression_using_a_repeated_operator_groups_by_the_first_declaration() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = add

        infix right 7 (+) = mul

        add : a -> b -> a
        add a b =
          a

        mul : a -> b -> a
        mul a b =
          a

        chain a b c =
          a + b + c
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::InfixDeclaredTwice(..)]
        ),
        "expected only InfixDeclaredTwice, got {:?}",
        errors
    );

    let body = match module.values.get(&"chain".into()) {
        Some(canonical::Value::Value { body, .. }) => body,
        other => panic!("expected an untyped Value for `chain`, got {:?}", other),
    };
    assert_eq!(
        infix_shape(body),
        op("add", op("add", var("a"), var("b")), var("c")),
    );
}

/// A repeat does not hide an unrelated not-found: it leaves the first declaration in the
/// scope, so it does not mark the module incomplete, and `foo = missing` is still reported
/// beside it.
///
/// Mutation-checked by restoring the unconditional `env.set_incomplete()` after `do_infixes`
/// in `canonicalize`: the `VariableNotFound` is dropped as restated and the second pattern
/// element is missing.
#[test]
fn a_repeated_infix_declaration_does_not_hide_an_unrelated_not_found() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 6 (+) = add

        infix right 7 (+) = add

        add : a -> b -> a
        add a b =
          a

        foo =
          missing
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let [
        canonical::Error::InfixDeclaredTwice(operator, ..),
        canonical::Error::VariableNotFound(missing, ..),
    ] = errors.as_slice()
    else {
        panic!(
            "expected InfixDeclaredTwice then VariableNotFound, got {:?}",
            errors
        );
    };
    assert_eq!(operator.as_str(), "+");
    assert_eq!(missing.as_str(), "Test.missing");
}

/// A repeated `type` declaration does not hide an unrelated not-found: it leaves the first
/// declaration in the scope, so it does not mark the module incomplete, and `foo = missing`
/// is still reported beside it.
///
/// Mutation-checked by restoring the unconditional `env.set_incomplete()` after `do_types`
/// in `canonicalize`: the `VariableNotFound` is dropped as restated and the second pattern
/// element is missing.
#[test]
fn a_repeated_type_declaration_does_not_hide_an_unrelated_not_found() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type T = A

        type T = B

        foo =
          missing
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());
    let [
        canonical::Error::TypeDeclaredTwice(name, ..),
        canonical::Error::VariableNotFound(missing, ..),
    ] = errors.as_slice()
    else {
        panic!(
            "expected TypeDeclaredTwice then VariableNotFound, got {:?}",
            errors
        );
    };
    assert_eq!(name.as_str(), "T");
    assert_eq!(missing.as_str(), "Test.missing");
}

// ── Extra: an annotation with no body points at the annotation ───────────────

/// `ERR-3`: `NoBindings` renders a caret under the annotation it is about.
///
/// "This declaration has a type annotation but no body" is precisely the message
/// where the reader needs to know *which* annotation, and the construction site in
/// `value_body` has `function.span` in hand — it is the same span the sibling
/// `BindingPatternsInvalidLen` uses just above it. The range is asserted rather
/// than mere non-emptiness, for the usual reason: a span taken around the layout
/// pass's zero-width block tokens would satisfy `!labels.is_empty()` while pointing
/// at nothing.
///
/// Mutation-checked by dropping the `NoBindings` arm from `canonical::Error::labels`
/// so it falls through to the catch-all: `labels` comes back empty.
#[test]
fn annotation_without_a_body_labels_the_annotation() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        answer : Int
    "#};

    // `Int` has to resolve, or the annotation's own `TypeNotFound` is reported too.
    let errors = canonicalize_with_interfaces(source, &HashMap::from([basics_interface()]))
        .expect_err("an annotation with no body is an error");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    let annotation = "answer : Int";
    let start = source.find(annotation).expect("source declares `answer`");

    match &errors[0] {
        canonical::Error::NoBindings(_) => (),
        other => panic!("expected NoBindings, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + annotation.len()),
        "the caret must sit under the annotation"
    );
}

// ── ERR-7: "did you mean …?" on unresolved names ─────────────────────────────
//
// A typo'd name that is one edit away from something in scope gets a suggestion
// hung off the same label the caret already sits under (`labels[0].message`); a
// name resembling nothing in scope gets none — a wrong suggestion is worse than
// silence, since it sends the reader to check something irrelevant.

/// `Error::VariableNotFound`: a one-character typo of an unqualified, explicitly
/// exposed import suggests the name it is one edit away from.
///
/// Mutation-checked by reverting `Expression::from_parser`'s `Variable` arm to
/// build `Error::VariableNotFound(.., e.span, None)` unconditionally (skipping the
/// `suggest_name` call): this test goes red because `suggestion` becomes `None`.
#[test]
fn unresolved_variable_suggests_a_near_miss() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe exposing (withDefault)
        answer = widthDefault
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("a typo'd variable should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::VariableNotFound(name, _, suggestion) => {
            assert_eq!(name.last_segment(), "widthDefault".into());
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("withDefault"));
        }
        other => panic!("expected VariableNotFound, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(
        labels[0].message.contains("did you mean `withDefault`?"),
        "the label should carry the suggestion, got {:?}",
        labels[0].message
    );
}

/// `Error::VariableNotFound`: a name resembling nothing in scope — not the
/// imported `withDefault`, not the module's own `answer` — gets no suggestion.
///
/// Mutation-checked by widening `utils::suggest`'s threshold to always accept
/// (e.g. `usize::MAX`): this test goes red because `suggestion` stops being
/// `None`.
#[test]
fn unresolved_variable_with_no_near_miss_has_no_suggestion() {
    // Nothing is exposed, so that the unannotated declarations are not also reported
    // as exposed without an annotation.
    let source = indoc::indoc! {r#"
        module Test exposing ()
        answer = 42
        mystery = zzzzzzzzzzzz
    "#};

    let errors = canonicalize_standalone(source).expect_err("an undefined name should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::VariableNotFound(_, _, suggestion) => {
            assert_eq!(
                *suggestion, None,
                "an unrelated name must not produce a suggestion"
            );
        }
        other => panic!("expected VariableNotFound, got {:?}", other),
    }
}

/// `Error::VariantNotFound`: a one-character typo of a locally declared
/// constructor suggests the name it is one edit away from.
///
/// Mutation-checked by reverting `Pattern::from_parser`'s `Constructor` arm to
/// build `Error::VariantNotFound(.., p.span, None)` unconditionally: this test
/// goes red because `suggestion` becomes `None`.
#[test]
fn unresolved_constructor_suggests_a_near_miss() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        type Color = Red | Green | Blue
        isRed Reed = 1
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("a typo'd constructor pattern should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::VariantNotFound(name, _, suggestion, _) => {
            assert_eq!(name.last_segment(), "Reed".into());
            assert_eq!(suggestion.as_ref().map(|n| n.as_str()), Some("Red"));
        }
        other => panic!("expected VariantNotFound, got {:?}", other),
    }
}

/// `Error::VariantNotFound`: a constructor name resembling none of `Red`,
/// `Green` or `Blue` gets no suggestion.
#[test]
fn unresolved_constructor_with_no_near_miss_has_no_suggestion() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        type Color = Red | Green | Blue
        isRed Zzzzzzzzzzzz = 1
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("an undeclared constructor pattern should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::VariantNotFound(_, _, suggestion, _) => {
            assert_eq!(
                *suggestion, None,
                "an unrelated name must not produce a suggestion"
            );
        }
        other => panic!("expected VariantNotFound, got {:?}", other),
    }
}

/// `Error::ModuleNotImported`: a qualified value whose module the file never imports is
/// reported as the missing import, with the caret under the whole dotted name, and not as
/// a missing value called `Widget.label`.
///
/// Mutation-checked by deleting the `unimported_prefix` branch from `Expression::from_parser`'s
/// `Variable` arm: the error comes back as `VariableNotFound` and this test goes red.
#[test]
fn qualified_value_of_an_unimported_module_reports_the_missing_import() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()
        answer = Widget.label
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("a value of a module that is not imported should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ModuleNotImported(module, span, miss) => {
            assert_eq!(module.as_str(), "Widget");
            assert_eq!(
                *miss,
                canonical::PrefixMiss::NotImported(None),
                "nothing imported is near `Widget`"
            );
            let start = source.find("Widget.label").unwrap();
            assert_eq!(
                span.span().map(|s| s.to_range()),
                Some(start..start + "Widget.label".len())
            );
        }
        other => panic!("expected ModuleNotImported, got {:?}", other),
    }

    assert_eq!(errors[0].message(), "no module named `Widget` is imported");
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "got {:?}", labels);
    assert_eq!(labels[0].message, "the module `Widget` is not imported");
    assert!(
        errors[0]
            .notes()
            .iter()
            .any(|n| n.contains("import Widget")),
        "the note should name the import to add, got {:?}",
        errors[0].notes()
    );
}

/// `Error::VariableNotFound` is what a qualified name gets when its module *is* imported
/// and exposes nothing of that name, and its suggestion stays inside that module.
///
/// Mutation-checked by making `unimported_prefix` return `Some` unconditionally: the error
/// becomes `ModuleNotImported` and this test goes red.
#[test]
fn qualified_value_missing_from_an_imported_module_is_still_a_missing_value() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe
        answer = Maybe.widthDefault
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("a value the imported module lacks should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::VariableNotFound(name, _, suggestion) => {
            assert_eq!(name.as_str(), "Maybe.widthDefault");
            assert_eq!(
                suggestion.as_ref().map(|n| n.as_str()),
                Some("Maybe.withDefault")
            );
        }
        other => panic!("expected VariableNotFound, got {:?}", other),
    }
    assert!(
        errors[0].labels()[0]
            .message
            .contains("did you mean `Maybe.withDefault`?"),
        "got {:?}",
        errors[0].labels()
    );
}

/// A misspelt prefix is a near-miss over the qualifiers in scope, so the missing import
/// is reported with the module that was probably meant.
///
/// Mutation-checked by passing an empty candidate set to `suggest` in `unimported_prefix`:
/// the suggestion becomes `None` and this test goes red.
#[test]
fn misspelt_module_prefix_suggests_the_imported_module() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe
        answer = Mabye.withDefault
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("a misspelt module prefix should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ModuleNotImported(module, _, miss) => {
            assert_eq!(module.as_str(), "Mabye");
            assert_eq!(
                *miss,
                canonical::PrefixMiss::NotImported(Some("Maybe".into()))
            );
        }
        other => panic!("expected ModuleNotImported, got {:?}", other),
    }
    assert!(
        errors[0].labels()[0]
            .message
            .contains("did you mean `Maybe`?"),
        "got {:?}",
        errors[0].labels()
    );
}

/// An import's alias replaces the module's own name as the qualifier: the alias resolves,
/// and the module's own name, which the import no longer registers, is the unimported
/// prefix.
///
/// Mutation-checked by registering the module's name rather than `prefix` in
/// `process_import`: the aliased use stops resolving and this test goes red.
#[test]
fn an_import_alias_is_the_qualifier_and_the_module_name_is_not() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let aliased = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe as M
        answer = M.withDefault
    "#};
    canonicalize_with_interfaces(aliased, &interfaces).expect("`M` is the qualifier");

    let by_module_name = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe as M
        answer = Maybe.withDefault
    "#};
    let errors = canonicalize_with_interfaces(by_module_name, &interfaces)
        .expect_err("`Maybe` is not a qualifier once the import is aliased");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::ModuleNotImported(m, _, canonical::PrefixMiss::ImportedAs(a))] if m.as_str() == "Maybe" && a.as_str() == "M"),
        "got {:?}",
        errors
    );
    // The message and the note do not claim the module is unimported, and do not tell
    // the user to import it a second time.
    assert_eq!(
        errors[0].message(),
        "`Maybe` is imported as `M`, not as `Maybe`"
    );
    assert!(
        errors[0].notes().iter().all(|n| !n.contains("add `import")),
        "got {:?}",
        errors[0].notes()
    );
    assert!(
        errors[0].notes().iter().any(|n| n.contains("write `M.`")),
        "got {:?}",
        errors[0].notes()
    );
}

/// A module's own name is not a qualifier for its own names, and no import fixes that, so
/// the report does not tell the user to add one.
///
/// Mutation-checked by deleting the `OwnModule` arm of `unimported_prefix`: the prefix
/// is reported as `NotImported`, with the `import Test` note, and this test goes red.
#[test]
fn a_module_name_prefix_inside_that_module_is_not_a_missing_import() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()
        a = 1
        b = Test.a
    "#};
    let errors = canonicalize_standalone(source)
        .expect_err("a module does not import itself, so `Test.a` names nothing");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::ModuleNotImported(m, _, canonical::PrefixMiss::OwnModule)] if m.as_str() == "Test"),
        "got {:?}",
        errors
    );
    assert!(
        errors[0].notes().iter().all(|n| !n.contains("import")),
        "the note must not name an import the module cannot have, got {:?}",
        errors[0].notes()
    );
    assert!(
        errors[0]
            .notes()
            .iter()
            .any(|n| n.contains("without `Test.`")),
        "got {:?}",
        errors[0].notes()
    );
}

/// The default imports register their qualifiers like a written import does: a typo in a
/// default-imported module's member stays a missing member, and a misspelt default
/// prefix suggests the module.
///
/// Mutation-checked by registering a prefix only for `ImportOrigin::Written` imports in
/// `process_import`: `Maybe.Nothin` becomes `ModuleNotImported` and the first assertion
/// goes red, and the misspelt prefixes lose their suggestion.
#[test]
fn default_imports_register_their_qualifiers() {
    let (maybe_name, maybe) = maybe_interface();
    let (basics_name, basics) = basics_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(maybe_name, maybe);
    interfaces.insert(basics_name, basics);

    let member_typo = indoc::indoc! {r#"
        module Test exposing ()
        a = Maybe.Nothin
        b = Basics.Tru
    "#};
    let errors = canonicalize_with_interfaces(member_typo, &interfaces)
        .expect_err("neither constructor exists");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::VariantNotFound(..),
                canonical::Error::VariantNotFound(..)
            ]
        ),
        "a member typo on a default-imported module is a missing member, got {:?}",
        errors
    );

    let prefix_typo = indoc::indoc! {r#"
        module Test exposing ()
        a = Mabye.withDefault
        b = Basic.True
    "#};
    let errors = canonicalize_with_interfaces(prefix_typo, &interfaces)
        .expect_err("neither prefix is a qualifier");
    // The two errors come back in no order the test relies on.
    let mut misses: Vec<(String, canonical::PrefixMiss)> = errors
        .iter()
        .map(|e| match e {
            canonical::Error::ModuleNotImported(m, _, miss) => (m.to_string(), miss.clone()),
            other => panic!("expected ModuleNotImported, got {:?}", other),
        })
        .collect();
    misses.sort_by(|a, b| a.0.cmp(&b.0));
    assert_eq!(
        misses,
        vec![
            (
                "Basic".to_string(),
                canonical::PrefixMiss::NotImported(Some("Basics".into()))
            ),
            (
                "Mabye".to_string(),
                canonical::PrefixMiss::NotImported(Some("Maybe".into()))
            ),
        ]
    );
}

/// `EnvError::InterfaceNotFound`, reached through `canonicalize` rather than
/// `new_environment` directly, so the label carries a real span and the
/// suggestion is asserted the same way as the parser-backed tests above.
#[test]
fn unresolved_import_module_suggests_a_near_miss() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Mabye
        answer = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("an unknown module import should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(
        labels[0].message.contains("did you mean `Maybe`?"),
        "expected a suggestion naming `Maybe`, got {:?}",
        labels[0].message
    );
}

/// `EnvError::ValueNotFound`, through `canonicalize`: an exposing-list typo of a
/// value the imported module does declare.
#[test]
fn unresolved_import_exposed_value_suggests_a_near_miss() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe exposing (widthDefault)
        answer = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("an unknown exposed value should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(
        labels[0].message.contains("did you mean `withDefault`?"),
        "expected a suggestion naming `withDefault`, got {:?}",
        labels[0].message
    );
}

/// `EnvError::UnionNotFound`, through `canonicalize`, for a *bare* type entry —
/// the opaque form, which asks for the type without its constructors (`BUG-16`).
///
/// `Size` and `Size(..)` are one entry differing only in whether the constructors
/// come along, so both check the name against the interface and both point the
/// caret at the entry rather than at the `import` line (`ERR-9`).
///
/// Mutation-checked by restoring the arm's old body in `process_import` — reading
/// the variables with `.map(..).unwrap_or_default()` and inserting regardless:
/// the module then canonicalizes and `expect_err` panics.
#[test]
fn unresolved_opaque_import_exposed_type_suggests_a_near_miss() {
    use zelkova_compiler::PhaseError;

    let (iface_name, iface) = maybe_interface();
    let mut interfaces = HashMap::new();
    interfaces.insert(iface_name, iface);

    let source = indoc::indoc! {r#"
        module Test exposing ()
        import Maybe exposing (Mayeb)
        answer = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("an unknown opaquely exposed type should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    assert_eq!(
        errors[0].message(),
        "the imported module does not expose a type named `Mayeb`"
    );

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(
        labels[0].message.contains("did you mean `Maybe`?"),
        "expected a suggestion naming `Maybe`, got {:?}",
        labels[0].message
    );

    // The caret covers `Mayeb` alone, not the `import` line it sits on.
    let start = source.find("Mayeb").unwrap();
    assert_eq!(labels[0].span.to_range(), start..(start + "Mayeb".len()));
}

/// `Lib`, canonicalized for real so its interface comes out of `to_interface`: it
/// exposes `Opaque` bare and `Clear` with its constructors.
fn opaque_and_clear_lib() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let lib = canonicalize_standalone(indoc::indoc! {r#"
        module Lib exposing (Opaque, Clear(..), wrap)
        type Opaque a = Wrapped a
        type Clear = Shown
        wrap : a -> Opaque a
        wrap x = Wrapped x
    "#})
    .expect("Lib should canonicalize");

    let mut interfaces = HashMap::new();
    interfaces.insert(lib.name.name().clone(), lib.to_interface(None));
    interfaces
}

/// A `Opaque(..)` import entry for a type its module exposes only as a bare
/// `Opaque` is an error at that entry, not a constructor-less type that surfaces
/// later as an unresolved constructor.
///
/// Mutation-checked by deleting the `opaque_unions.contains` early return in
/// `process_import`'s `Privacy::Public` arm: the import then succeeds and
/// `expect_err` panics. Deleting only the `opaque_unions.insert` in
/// `Module::to_interface` does the same.
#[test]
fn a_constructor_entry_for_an_opaquely_exposed_type_is_rejected() {
    use zelkova_compiler::PhaseError;

    let interfaces = opaque_and_clear_lib();
    let source = indoc::indoc! {r#"
        module Main exposing ()
        import Lib exposing (Opaque(..))
        answer = 1
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("asking for constructors `Lib` does not expose should not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);
    assert!(
        matches!(errors[0], canonical::Error::EnvironmentErrors(..)),
        "got {:?}",
        errors[0]
    );

    assert_eq!(
        errors[0].message(),
        "`Lib` exposes the type `Opaque` but not its constructors"
    );
    assert_eq!(
        errors[0].notes(),
        vec!["write `Opaque` without `(..)` to import the type alone".to_string()]
    );

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(labels[0].primary);
    assert_eq!(
        labels[0].message,
        "`Opaque(..)` asks for constructors `Lib` does not expose"
    );

    // The caret covers the whole `Opaque(..)` entry, not the `import` line.
    let start = source.find("Opaque(..)").unwrap();
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + "Opaque(..)".len())
    );
}

/// The legitimate cases beside the one above stay accepted: `Clear(..)` for a
/// type `Lib` exposes with its constructors brings `Shown` into scope, and a bare
/// `Opaque` asks for no constructors, so the same opacity does not reject it.
///
/// Mutation-checked by making that early return unconditional, rejecting every
/// `(..)` entry: `Clear(..)` is then refused and `expect` panics.
#[test]
fn a_constructor_entry_for_a_transparently_exposed_type_still_resolves() {
    let interfaces = opaque_and_clear_lib();
    let source = indoc::indoc! {r#"
        module Main exposing (..)
        import Lib exposing (Clear(..), Opaque)
        shown : Clear
        shown = Shown
        wrapped : Opaque Clear
        wrapped = Lib.wrap Shown
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces)
        .expect("`Clear(..)` and a bare `Opaque` should both resolve");

    assert!(module.values.contains_key(&"shown".into()));
}

// ── Scenario 12: Infix re-association (BUG-22) ───────────────────────────────
//
// `InfixExpr` parses a flat run of operator applications (`a * b + c` is one
// node, not a tree); canonicalization re-associates it into nested
// `Application` nodes using each operator's declared precedence and
// associativity. The precedences and associativities below mirror
// `Basics.zel`'s own: `*` at 7 binds tighter than `+`/`-` at 6, `+`/`-` are
// `infix left`, `++` is `infix right`, `==` is `infix non`.

/// A trimmed-down view of a canonicalized infix expression, asserting nesting
/// only — which grouping re-association produced is what BUG-22 is about. `Op`
/// recognizes the `Apply(Apply(operator, lhs, _), rhs)` shape re-association
/// builds for one step, and carries the name in that operator position: the
/// *function* the operator's `infix` declaration points at (`sub` for `-`), not
/// the symbol, since that is what an operator resolves to as a value. `Var` is
/// a `VarLocal` leaf — every operand in these tests is a bare function
/// parameter — and `Neg` is a prefix negation, the one-argument application of
/// `Basics.negate` that canonicalization reads `-e` as.
#[derive(Debug, PartialEq)]
enum Shape {
    Var(String),
    Neg(Box<Shape>),
    Op(String, Box<Shape>, Box<Shape>),
}

fn infix_shape(e: &canonical::Expression) -> Shape {
    match &e.kind {
        canonical::ExpressionKind::VarLocal(n) => Shape::Var(n.to_string()),
        canonical::ExpressionKind::Apply(f, operand, _) if matches!(&f.kind, canonical::ExpressionKind::VarForeign(q, _, _) if q == &core_qual("Basics.negate")) => {
            Shape::Neg(Box::new(infix_shape(operand)))
        }
        canonical::ExpressionKind::Apply(f, rhs, _) => match &f.kind {
            canonical::ExpressionKind::Apply(op, lhs, _) => {
                let op_name = match &op.kind {
                    canonical::ExpressionKind::VarTopLevel(q) => q.unqualified_name().to_string(),
                    canonical::ExpressionKind::VarLocal(n) => n.to_string(),
                    other => panic!(
                        "expected the operator to resolve to a value, got {:?}",
                        other
                    ),
                };
                Shape::Op(
                    op_name,
                    Box::new(infix_shape(lhs)),
                    Box::new(infix_shape(rhs)),
                )
            }
            other => panic!(
                "expected a partial application (the operator applied to its left operand), got {:?}",
                other
            ),
        },
        other => panic!(
            "expected a variable or an infix application, got {:?}",
            other
        ),
    }
}

fn op(name: &str, lhs: Shape, rhs: Shape) -> Shape {
    Shape::Op(name.to_string(), Box::new(lhs), Box::new(rhs))
}

fn var(name: &str) -> Shape {
    Shape::Var(name.to_string())
}

/// `-x`: `Basics.negate` applied to `x`, whatever `-` is bound to as an operator.
fn neg(operand: Shape) -> Shape {
    Shape::Neg(Box::new(operand))
}

/// Canonicalizes `chain a b c = <chain_body>` against the `infix` declarations
/// in `preamble`, and returns the re-associated shape of `chain`'s body.
fn infix_chain_shape(preamble: &str, chain_body: &str) -> Shape {
    // `exposing ()`, not `(..)`: every function these preambles declare (the
    // infix-backing ones, `chain` itself) is left without a type annotation on
    // purpose, to keep `chain_shape`'s `Value::Value` match below meaningful —
    // `exposing (..)` would expose them unannotated, which `SPEC-5` now rejects.
    let source = format!(
        "module Test exposing ()\n{}\nchain a b c =\n  {}\n",
        preamble, chain_body
    );

    chain_shape(&source)
}

/// The same, for a body that has to be written on the declaration's own line.
fn infix_chain_shape_one_line(preamble: &str, chain_body: &str) -> Shape {
    let source = format!(
        "module Test exposing ()\n{}\nchain a b c = {}\n",
        preamble, chain_body
    );

    chain_shape(&source)
}

/// The re-associated shape of `chain`'s body in an already-assembled module, compiled
/// against `std/core`'s `Basics`, which is what a negation names.
fn chain_shape(source: &str) -> Shape {
    let module = canonicalize_with_interfaces(source, &core_basics_interfaces())
        .unwrap_or_else(|errors| panic!("should canonicalize, got {:?}", errors));
    let body = match module.values.get(&"chain".into()).unwrap() {
        canonical::Value::Value { body, .. } => body,
        other => panic!("expected an untyped Value, got {:?}", other),
    };
    infix_shape(body)
}

/// `+`/`-` at precedence 6, `*` at precedence 7, all `infix left` — matching
/// `Basics.zel`.
const ADD_SUB_MUL: &str = indoc::indoc! {r#"
    infix left 6 (+) = add
    infix left 6 (-) = sub
    infix left 7 (*) = mul

    add : a -> b -> a
    add a b = a
    sub : a -> b -> a
    sub a b = a
    mul : a -> b -> a
    mul a b = a
"#};

#[test]
fn higher_precedence_groups_first() {
    // `*` (7) binds tighter than `+` (6): `a * b + c` is `(a * b) + c`, not
    // `a * (b + c)` — the exact grouping `BUG-22` describes as wrong.
    //
    // Mutation-checked: making `reassociate_infix_chain`'s "strictly lower
    // precedence" arm (`next_op.infix.precedence < op.infix.precedence`)
    // return `Some(0)` instead of `None` — folding `+` into `*`'s right operand
    // regardless, the pre-fix behaviour — turned this red, producing
    // `a * (b + c)`.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a * b + c"),
        op("add", op("mul", var("a"), var("b")), var("c")),
    );
}

#[test]
fn lower_precedence_on_the_left_still_yields_to_the_higher_one_on_the_right() {
    // The same table, mixed the other way: `a + b * c` is `a + (b * c)`, not
    // `(a + b) * c`. `higher_precedence_groups_first` alone cannot catch a
    // mutation that always folds left-to-right — that mutation happens to
    // produce the right shape for `a * b + c` — so this is the one that does.
    //
    // Mutation-checked: forcing `reassociate_infix_chain`'s inner loop to
    // always `break` (never recurse into a tighter-binding `rhs`) turned this
    // red, producing `(a + b) * c` instead.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a + b * c"),
        op("add", var("a"), op("mul", var("b"), var("c"))),
    );
}

#[test]
fn infix_left_groups_leftward() {
    // `-` is `infix left`: `a - b - c` is `(a - b) - c`, not `a - (b - c)`.
    //
    // Mutation-checked: changing the `(Left, Left)` arm of the equal-precedence
    // match to return `Some(op.infix.precedence)` (the `(Right, Right)`
    // treatment) instead of `None` turned this red, producing `a - (b - c)`.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a - b - c"),
        op("sub", op("sub", var("a"), var("b")), var("c")),
    );
}

#[test]
fn infix_right_groups_rightward() {
    // `++` is `infix right`: `a ++ b ++ c` is `a ++ (b ++ c)`, not
    // `(a ++ b) ++ c`.
    //
    // Mutation-checked: changing the `(Right, Right)` arm to return `None` (the
    // `(Left, Left)` treatment) turned this red, producing `(a ++ b) ++ c`.
    let preamble = indoc::indoc! {r#"
        infix right 5 (++) = append

        append : a -> b -> a
        append a b = a
    "#};
    assert_eq!(
        infix_chain_shape(preamble, "a ++ b ++ c"),
        op("append", var("a"), op("append", var("b"), var("c"))),
    );
}

#[test]
fn infix_non_chained_with_itself_is_an_ambiguous_precedence_error() {
    // `==` is `infix non`: two of them in a row, `a == b == c`, has no
    // unambiguous grouping and is rejected rather than guessed at.
    //
    // Mutation-checked: adding a `(Associativity::None, Associativity::None) =>
    // None` arm ahead of the catch-all (falling back to `(Left, Left)`'s
    // "just fold left" treatment) turned this green when it should stay red —
    // confirming the catch-all, not a missing case, is what rejects this.
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix non 4 (==) = eq

        eq : a -> b -> a
        eq a b = a

        chain a b c =
          a == b == c
    "#};

    assert_ambiguous_pair(source, "==", "==");
}

/// Canonicalizes `source`, and asserts it was rejected with exactly one
/// `AmbiguousOperatorPrecedence` naming `left` and `right` in that order.
///
/// Each `source` exposes nothing, so that its unannotated declarations are not also
/// reported as exposed without an annotation.
fn assert_ambiguous_pair(source: &str, left: &str, right: &str) {
    let errors = canonicalize_standalone(source).expect_err("should reject");
    assert_eq!(errors.len(), 1, "got {:?}", errors);
    match &errors[0] {
        canonical::Error::AmbiguousOperatorPrecedence(l, r, _) => {
            assert_eq!(l.name, zelkova_compiler::name::Name::from(left));
            assert_eq!(r.name, zelkova_compiler::name::Name::from(right));
        }
        other => panic!("expected AmbiguousOperatorPrecedence, got {:?}", other),
    }
}

#[test]
fn infix_left_against_infix_right_at_equal_precedence_is_rejected() {
    // The case the *Equal precedence, disagreeing associativity* rule is
    // actually named after, and the one reachable from `Basics`: `<<` is
    // `infix left 9` and `>>` is `infix right 9`, so `a << b >> c` groups
    // neither way and is rejected rather than guessed at.
    //
    // This is a different arm of the catch-all from
    // `infix_non_chained_with_itself_is_an_ambiguous_precedence_error`, which
    // only reaches `(None, None)`. Mutation-checked: adding an
    // `(Associativity::Left, Associativity::Right) => None` arm ahead of the
    // catch-all — the "fold left and carry on" guess — turned this red while
    // leaving the `infix non` test green, which is exactly the mutation the
    // `non` test alone cannot see.
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix left 9 (<<) = composeL

        infix right 9 (>>) = composeR

        composeL : a -> b -> a
        composeL a b = a

        composeR : a -> b -> a
        composeR a b = a

        chain a b c =
          a << b >> c
    "#};

    assert_ambiguous_pair(source, "<<", ">>");
}

#[test]
fn two_different_infix_non_operators_are_rejected_and_say_why() {
    // `Basics` declares `<`, `>`, `==`, `/=`, `<=` and `>=` all at `infix non
    // 4`, so `a < b > c` is the everyday way to reach this error — two
    // *different* operators that agree completely (neither chains) rather than
    // disagreeing about which side groups first.
    //
    // Mutation-checked on the message: restoring the single `left != right`
    // branch ("have the same precedence but disagree on which side groups
    // first") turned the message assertion red.
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix non 4 (<) = lt

        infix non 4 (>) = gt

        lt : a -> b -> a
        lt a b = a

        gt : a -> b -> a
        gt a b = a

        chain a b c =
          a < b > c
    "#};

    use zelkova_compiler::PhaseError;

    assert_ambiguous_pair(source, "<", ">");

    let errors = canonicalize_standalone(source).expect_err("should reject");
    let message = errors[0].message();
    assert!(
        message.contains("both declared `infix non`"),
        "the message must say neither operator chains, not that they disagree; got {:?}",
        message
    );
    assert!(
        !message.contains("disagree"),
        "`<` and `>` do not disagree — both are `infix non`; got {:?}",
        message
    );
}

#[test]
fn prefix_negation_does_not_swallow_the_rest_of_the_chain() {
    // `-a + b` is `(-a) + b`, not `-(a + b)`. The two are different values —
    // `-(a + b)` is `-a - b` — so this is a miscompile and not a matter of
    // taste.
    //
    // Prefix negation used to be built over a whole `Expr` in the grammar: the
    // negation therefore took the entire run to its right as its operand and never
    // became part of the `InfixChain`, so re-association never saw it. It is now an operand of the chain
    // (`OperandExpr`), which is what makes it bind tighter than `+`.
    //
    // Mutation-checked: moving the `"-" <e>` production back onto `Expr` (taking
    // `Expr` rather than `OperandExpr` as its operand) turns this red with
    // `-(a + b)`.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "-a + b"),
        op("add", neg(var("a")), var("b")),
    );
}

#[test]
fn prefix_negation_binds_tighter_than_any_operator() {
    // The same rule where it is visible against a *higher* precedence: `*` is
    // `infix left 7`, above `-`'s 6, and negation still takes only `a`.
    // `-a * b` is `(-a) * b`.
    //
    // Mutation-checked alongside the test above: with the production back on
    // `Expr` this reads `-(a * b)`.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "-a * b"),
        op("mul", neg(var("a")), var("b")),
    );
}

#[test]
fn repeated_prefix_negation_nests() {
    // `- -a` is the negation of the negation, `negate (negate a)`, and not one
    // negation of `a` that folding the two `-` together would produce, dropping one
    // of the two negations. Nothing above would catch it: both `-a + b` tests have a single
    // `-`.
    assert_eq!(
        infix_chain_shape_one_line(ADD_SUB_MUL, "- -a + b"),
        op("add", neg(neg(var("a"))), var("b")),
    );
}

// `LANG-22`: a negation is an operand wherever an operand may stand, so it is
// re-associated like one: `-e` binds as tightly to the operator after it as any
// other operand does.
//
// The three tests below are mutation-checked by turning both of `InfixExpr`'s
// `(<SpannedOp> <OperandExpr>)` repetitions back into `(<SpannedOp> <AppExpr>)` (one
// alone is a LALRPOP error, a build failure, not a red test): each source is then a
// parse error, which `canonicalize_standalone`'s `expect` reports as a panic (red).

#[test]
fn negation_after_an_operator_is_that_operators_right_operand() {
    // `a - -b` is `a - (negate b)`: subtraction of a negation, and not a run of two
    // subtractions with an operand missing.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a - -b"),
        op("sub", var("a"), neg(var("b"))),
    );
}

#[test]
fn negation_in_the_middle_of_a_run_binds_to_the_operator_before_it() {
    // `a * -b + c` is `(a * (-b)) + c`: the negation takes `b` only, and `*` (7)
    // still binds tighter than `+` (6).
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a * -b + c"),
        op("add", op("mul", var("a"), neg(var("b"))), var("c")),
    );
}

#[test]
fn negation_as_a_right_operand_binds_tighter_than_the_next_operator() {
    // `a + -b * c` is `a + ((-b) * c)`: the negation is `b`'s alone, so the `*` after it
    // takes the negation as its left operand, not `b`. And `a - -b - c` keeps folding
    // leftward past a negated operand: `(a - (-b)) - c`.
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a + -b * c"),
        op("add", var("a"), op("mul", neg(var("b")), var("c"))),
    );
    assert_eq!(
        infix_chain_shape(ADD_SUB_MUL, "a - -b - c"),
        op("sub", op("sub", var("a"), neg(var("b"))), var("c")),
    );
}

// ── A variant is a constructor name and its arguments ─────────────────────────
//
// `BUG-18`: the grammar parses a `type` declaration's variants with the general
// `Type` production, so a tuple, an arrow or a bare name all reach `do_types`.
// Every one of the four tests below asserts on the `InvalidVariantKind` and on
// the caret's range, because "it is an error" is the cheap half of the claim —
// the message the user reads and the text it underlines are the other half.
//
// All four are mutation-checked the same way: put the pre-fix `filter_map` back
// in `do_types` — the one that kept `TypeKind::Unqualified` and answered `None`
// for everything else — and each goes red on `expect_err`, because the
// declaration canonicalizes with the variant gone. The fifth test guards the
// complement, so it needs the opposite mutation; its own comment says which.

/// The span a single-variant declaration's variant occupies in `source`, as the
/// byte range a label under it must have.
fn variant_range(source: &str, variant: &str) -> std::ops::Range<usize> {
    let start = source
        .find(variant)
        .unwrap_or_else(|| panic!("source should contain `{}`", variant));
    start..(start + variant.len())
}

/// The one label an `InvalidVariant` renders, for a source with exactly one error.
fn only_invalid_variant_label(errors: &[canonical::Error]) -> zelkova_compiler::SpanLabel {
    use zelkova_compiler::PhaseError;

    assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    labels.into_iter().next().unwrap()
}

/// A lowercase name in variant position — the mistyped constructor — is rejected,
/// and says that a constructor name is capitalised.
#[test]
fn lowercase_name_in_variant_position_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Colour
          = red
    "#};

    let errors = canonicalize_standalone(source).expect_err("`red` is not a constructor name");

    match &errors[0] {
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::LowercaseName(n), _) => {
            assert_eq!(n.as_str(), "red")
        }
        other => panic!("expected InvalidVariant(LowercaseName), got {:?}", other),
    }

    assert!(
        errors[0].message().contains("uppercase"),
        "a lowercase name deserves the capitalisation message, got {:?}",
        errors[0].message()
    );

    assert_eq!(
        only_invalid_variant_label(&errors).span.to_range(),
        variant_range(source, "red"),
        "the caret must sit under the variant, not the whole declaration"
    );
}

/// A type variable in variant position is the same failure as any other lowercase
/// name, even when the declaration does bind that variable.
#[test]
fn type_variable_in_variant_position_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Bad a
          = a
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("`a` is a type variable, not a variant");

    match &errors[0] {
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::LowercaseName(n), _) => {
            assert_eq!(n.as_str(), "a")
        }
        other => panic!("expected InvalidVariant(LowercaseName), got {:?}", other),
    }

    // `a` alone appears in `type Bad a` first, so the search anchors on the `=`.
    let start = source.find("= a").expect("source declares `Bad`") + "= ".len();
    assert_eq!(
        only_invalid_variant_label(&errors).span.to_range(),
        start..(start + "a".len()),
        "the caret must sit under the variant"
    );
}

/// A tuple type in variant position is rejected, with the caret over the
/// parenthesised type.
#[test]
fn tuple_in_variant_position_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Pair
          = (Int, Int)
    "#};

    let errors = canonicalize_standalone(source).expect_err("a tuple is not a variant");

    match &errors[0] {
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::Tuple, _) => (),
        other => panic!("expected InvalidVariant(Tuple), got {:?}", other),
    }

    assert_eq!(
        only_invalid_variant_label(&errors).span.to_range(),
        variant_range(source, "(Int, Int)"),
        "the caret must cover the whole tuple"
    );
}

/// A function type in variant position is rejected, and the caret covers the
/// constructor on the arrow's left too: `Wrap Int -> Int` is one `Arrow` node with
/// `Wrap Int` as its left operand, so there is no variant here to keep.
#[test]
fn function_type_in_variant_position_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Wrapper
          = Wrap Int -> Int
    "#};

    let errors = canonicalize_standalone(source).expect_err("an arrow is not a variant");

    match &errors[0] {
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::Arrow, _) => (),
        other => panic!("expected InvalidVariant(Arrow), got {:?}", other),
    }

    assert_eq!(
        only_invalid_variant_label(&errors).span.to_range(),
        variant_range(source, "Wrap Int -> Int"),
        "the caret must cover the whole function type, `Wrap` included"
    );
}

/// A declaration whose variants are constructor applications still canonicalizes:
/// the check rejects the other shapes and leaves this one alone.
///
/// Mutation-checked in the other direction from the four above — the pre-fix
/// `filter_map` keeps this green. Making the `TypeKind::Unqualified` arm of
/// `do_types` return an `InvalidVariant` too turns it red on `Just`.
#[test]
fn constructor_applications_remain_valid_variants() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Maybe a
          = Just a
          | Nothing
    "#};

    let module =
        canonicalize_standalone(source).expect("constructor applications are valid variants");

    let union = module
        .types
        .get(&"Maybe".into())
        .expect("Maybe should be declared");
    let names: Vec<_> = union
        .variants
        .iter()
        .map(|v| v.name.as_str().to_owned())
        .collect();
    assert_eq!(names, vec!["Just".to_owned(), "Nothing".to_owned()]);
}

/// Every bad variant of one declaration is reported, not only the first: `c` and the
/// tuple each get an `InvalidVariant`, each under its own variant.
///
/// Mutation-checked by making `do_types` stop at its first bad variant again.
#[test]
fn every_invalid_variant_of_a_declaration_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type T
          = c
          | (Int, Int)
    "#};

    let errors = canonicalize_standalone(source).expect_err("neither variant is valid");

    fn walk<'a>(error: &'a canonical::Error, into: &mut Vec<&'a canonical::Error>) {
        match error {
            canonical::Error::Many(inner) => inner.iter().for_each(|e| walk(e, into)),
            other => into.push(other),
        }
    }
    let mut flat = Vec::new();
    errors.iter().for_each(|e| walk(e, &mut flat));

    assert_eq!(flat.len(), 2, "got {:?}", flat);
    assert!(matches!(
        flat[0],
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::LowercaseName(n), _)
            if n.as_str() == "c"
    ));
    assert!(matches!(
        flat[1],
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::Tuple, _)
    ));
}

// ── A variant may use the type variables its declaration binds, and no others ──
//
// `LANG-31`. Every test but the last two is mutation-checked by deleting the
// `unbound` check from `do_types`' `TypeKind::Unqualified` arm: the declarations
// then canonicalize and each `expect_err` panics. The last two pin what must stay
// accepted, and are checked the other way: making the check reject every variable
// turns them red.

/// Each `VariantVariableUnbound` in `errors`, looking through a group: the variable,
/// the type it was used in, and the byte range its label sits under.
fn unbound_variant_variables(
    errors: &[canonical::Error],
) -> Vec<(String, String, std::ops::Range<usize>)> {
    use zelkova_compiler::PhaseError;

    fn walk(error: &canonical::Error, into: &mut Vec<(String, String, std::ops::Range<usize>)>) {
        match error {
            canonical::Error::Many(inner) => inner.iter().for_each(|e| walk(e, into)),
            canonical::Error::VariantVariableUnbound(variable, tpe, _) => {
                let labels = error.labels();
                assert_eq!(labels.len(), 1, "one label per error, got {:?}", labels);
                into.push((
                    variable.as_str().to_owned(),
                    tpe.as_str().to_owned(),
                    labels[0].span.to_range(),
                ));
            }
            other => panic!("expected only VariantVariableUnbound, got {:?}", other),
        }
    }

    let mut found = Vec::new();
    errors.iter().for_each(|e| walk(e, &mut found));
    found
}

/// The case `docs/spec/name-resolution.md` pins: a type with no parameters whose
/// variant uses `a`. The caret is under the variant, not the declaration.
#[test]
fn a_variant_using_an_unbound_variable_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Box
          = Box a
    "#};

    let errors = canonicalize_standalone(source).expect_err("`a` is not bound by `Box`");

    assert_eq!(
        unbound_variant_variables(&errors),
        vec![(
            "a".to_owned(),
            "Box".to_owned(),
            variant_range(source, "Box a")
        )]
    );
}

/// A variable bound by the declaration is fine beside one it does not bind: only the
/// unbound one is named.
#[test]
fn only_the_unbound_variable_is_named() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Pair a
          = Pair a b
    "#};

    let errors = canonicalize_standalone(source).expect_err("`b` is not bound by `Pair`");

    assert_eq!(
        unbound_variant_variables(&errors),
        vec![(
            "b".to_owned(),
            "Pair".to_owned(),
            variant_range(source, "Pair a b")
        )]
    );
}

/// Every unbound variable of a variant is reported, once each in the order written —
/// a repeated one is one report — and so is one in each of several variants.
#[test]
fn every_unbound_variable_is_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Box a
          = Two b c b
          | Fine a
          | Other d
    "#};

    let errors = canonicalize_standalone(source).expect_err("`b`, `c` and `d` are unbound");

    assert_eq!(
        unbound_variant_variables(&errors),
        vec![
            (
                "b".to_owned(),
                "Box".to_owned(),
                variant_range(source, "Two b c b")
            ),
            (
                "c".to_owned(),
                "Box".to_owned(),
                variant_range(source, "Two b c b")
            ),
            (
                "d".to_owned(),
                "Box".to_owned(),
                variant_range(source, "Other d")
            ),
        ]
    );
}

/// The walk reaches a variable under a function type, a tuple, a record and another
/// type's arguments, each written inside a parenthesised argument of the variant.
#[test]
fn an_unbound_variable_is_found_in_every_nested_position() {
    let cases = [
        ("Box (a -> a)", "a function type"),
        ("Box (Tok, a)", "a tuple"),
        ("Box { field : a }", "a record"),
        ("Box (Wrap a)", "another type's arguments"),
        (
            "Box (Wrap (Tok -> (Tok, { field : Wrap a })))",
            "all of them at once",
        ),
    ];

    for (variant, position) in cases {
        let source = format!(
            "module Test exposing (..)\ntype Tok\n  = Tok\ntype Wrap x\n  = Wrap x\ntype Box\n  = {}\n",
            variant
        );

        let errors =
            canonicalize_standalone(&source).expect_err(&format!("`a` is unbound in {}", position));

        let found = unbound_variant_variables(&errors);
        assert_eq!(found.len(), 1, "{}: got {:?}", position, found);
        assert_eq!(found[0].0, "a", "{}", position);
        assert_eq!(found[0].2, variant_range(&source, variant), "{}", position);
    }
}

/// The message names the variable and the type, and the note says how to bind it.
#[test]
fn the_unbound_variable_error_says_what_to_do() {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_standalone("module Test exposing (..)\ntype Box\n  = Box a\n")
        .expect_err("`a` is not bound by `Box`");

    assert_eq!(
        errors[0].message(),
        "the type variable `a` is used by a variant of `Box`, but the declaration does not bind it"
    );
    assert_eq!(errors[0].notes().len(), 1, "got {:?}", errors[0].notes());
    assert!(errors[0].notes()[0].contains("add it to that list of `Box`"));
}

/// The note must not spell a declaration head, because it cannot know the parameters
/// the declaration already binds: for `type Wrap a = Wrap (a -> b)` a suggested
/// `type Wrap b = …` would drop `a`. It names the variable and the type and leaves
/// the list alone, whatever the declaration already binds.
#[test]
fn the_unbound_variable_note_does_not_misstate_a_partially_bound_head() {
    use zelkova_compiler::PhaseError;

    let errors =
        canonicalize_standalone("module Test exposing (..)\ntype Wrap a\n  = Wrap (a -> b)\n")
            .expect_err("`b` is not bound by `Wrap`");

    let notes = errors[0].notes();
    assert_eq!(notes.len(), 1, "got {:?}", notes);
    assert!(notes[0].contains("to use `b`, add it to that list of `Wrap`"));
    assert!(
        !notes[0].contains("type Wrap b"),
        "a head naming only `b` drops `a`: {}",
        notes[0]
    );
}

/// A declaration with several unbound variables, across several variants, is one flat
/// group: no member is itself a group, which would print an `N errors while
/// canonicalizing this module` note of its own.
#[test]
fn several_unbound_variables_are_one_flat_group() {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_standalone(indoc::indoc! {r#"
        module Test exposing (..)
        type Wrap a
          = Wrap (a -> b)
          | Other c d
    "#})
    .expect_err("`b`, `c` and `d` are unbound");

    assert_eq!(errors.len(), 1, "one declaration, got {:?}", errors);
    match &errors[0] {
        canonical::Error::Many(members) => {
            assert_eq!(members.len(), 3, "got {:?}", members);
            for member in members {
                assert!(
                    matches!(member, canonical::Error::VariantVariableUnbound(..)),
                    "a member must not be a group: {:?}",
                    member
                );
            }
        }
        other => panic!("expected one group of three, got {:?}", other),
    }
    assert!(
        errors[0]
            .notes()
            .iter()
            .all(|note| !note.contains("errors while canonicalizing")),
        "got {:?}",
        errors[0].notes()
    );
}

/// An argument that does not resolve and a variable that is unbound are both
/// reported from one variant: the unbound check reads the type as parsed, so it does
/// not wait on the arguments.
#[test]
fn an_unresolved_argument_does_not_hide_an_unbound_variable() {
    let errors = canonicalize_standalone(indoc::indoc! {r#"
        module Test exposing (..)
        type Box
          = Box Nope a
    "#})
    .expect_err("`Nope` does not resolve and `a` is unbound");

    let mut flat = Vec::new();
    fn walk<'a>(error: &'a canonical::Error, into: &mut Vec<&'a canonical::Error>) {
        match error {
            canonical::Error::Many(inner) => inner.iter().for_each(|e| walk(e, into)),
            other => into.push(other),
        }
    }
    errors.iter().for_each(|e| walk(e, &mut flat));

    assert!(
        flat.iter()
            .any(|e| matches!(e, canonical::Error::VariantVariableUnbound(..))),
        "got {:?}",
        flat
    );
    assert!(
        flat.iter()
            .any(|e| !matches!(e, canonical::Error::VariantVariableUnbound(..))),
        "the unresolved `Nope` is reported too: {:?}",
        flat
    );
}

/// A declaration that fails here is left out of the module like any other that did not
/// canonicalize, and its sibling is kept.
#[test]
fn a_declaration_with_an_unbound_variable_does_not_cost_its_sibling() {
    let source = indoc::indoc! {r#"
        module Example exposing (Size, Box)

        type Size
          = Small

        type Box
          = Box a
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());

    assert_eq!(
        unbound_variant_variables(&errors).len(),
        1,
        "got {:?}",
        errors
    );
    assert!(module.types.contains_key(&"Size".into()));
    assert!(!module.types.contains_key(&"Box".into()));
}

/// Variables the declaration binds are accepted, in any position and any number.
#[test]
fn a_variant_using_only_bound_variables_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Tok
          = Tok
        type Box a
          = Box a
        type Pair a b
          = Pair a b
        type Nested a b
          = Fn (a -> b)
          | Tup (a, b)
          | Rec { field : a }
          | App (Box (Pair a Tok))
          | Plain
    "#};

    let module = canonicalize_standalone(source).expect("every variable is bound");

    assert_eq!(module.types.len(), 4);
    let nested = &module.types[&"Nested".into()];
    assert_eq!(nested.variants.len(), 5);
}

/// A variable that is bound is still bound when it is nested: `type Box a = Box (a -> a)`
/// is the nested form of the rejected declaration, with the binder written.
#[test]
fn a_nested_variable_the_declaration_binds_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Box a
          = Box (a -> a)
    "#};

    canonicalize_standalone(source).expect("`a` is bound by `Box`");
}

// ── Scenario 13: `unsafe` on a facade signature ──────────────────────────────

/// The modifier survives the parser and canonicalization, landing on the value
/// the facade declares. `fdiv` is unmarked, so its result is `Task (Result
/// Failure Int)` — the shape LANG-68 holds an unmarked signature to — rather
/// than the plain `Int -> Int -> Int` this scenario predates that check with.
///
/// Verified to fail by pinning `marked_unsafe: false` at the facade branch's
/// `Value::TypedValue` in `canonical/mod.rs`.
#[test]
fn unsafe_facade_signature_is_marked() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (idiv, fdiv)

        import Task exposing (Task, Failure)

        unsafe idiv : Int -> Int -> Int
        fdiv : Int -> Int -> Task (Result Failure Int)
    "#};
    let module = canonicalize_with_effects(source).expect("should canonicalize");

    let marked = |name: &str| match module.values.get(&name.into()) {
        Some(canonical::Value::TypedValue { marked_unsafe, .. }) => *marked_unsafe,
        other => panic!("expected a TypedValue for `{}`, got {:?}", name, other),
    };

    assert!(marked("idiv"), "`unsafe idiv` declares a plain function");
    assert!(
        !marked("fdiv"),
        "an unmarked signature declares the effect a facade declares by default"
    );
}

/// The word only means something in front of a facade signature, so one written
/// on an ordinary declaration is rejected rather than ignored. The caret starts
/// on `unsafe` itself, which is why `FunType`'s span is taken from the modifier.
///
/// Verified to fail by deleting the `!source.binding_foreign` guard in
/// `canonicalize`: the module then canonicalizes cleanly and `expect_err` panics.
#[test]
fn unsafe_outside_a_facade_is_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (twice)
        unsafe twice : Int -> Int
        twice x = x
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("`unsafe` outside a `module foreign` facade must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::UnsafeOutsideFacade(name, _) => assert_eq!(name.as_str(), "twice"),
        other => panic!("expected UnsafeOutsideFacade, got {:?}", other),
    }

    let annotation = "unsafe twice : Int -> Int";
    let start = source.find(annotation).expect("source has the annotation");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + annotation.len()),
        "the caret must start on the `unsafe` that is being rejected"
    );
}

/// `unsafe : Int` names a facade constant; it is not a modifier with its name
/// missing, and it is not rejected as a stray `unsafe`. The constant is
/// unmarked, so its type is `Task (Result Failure Int)` rather than the bare
/// `Int` this scenario predates LANG-68's effect-shape check with.
///
/// Verified to fail by making `FunType`'s `"unsafe" ":" Type` alternative set
/// `marked_unsafe: true`, which turns the value into a marked one.
#[test]
fn unsafe_is_a_facade_constant_name() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (unsafe)

        import Task exposing (Task, Failure)

        unsafe : Task (Result Failure Int)
    "#};
    let module = canonicalize_with_effects(source).expect("should canonicalize");

    match module.values.get(&"unsafe".into()) {
        Some(canonical::Value::TypedValue {
            name,
            marked_unsafe,
            ..
        }) => {
            assert_eq!(name.as_str(), "unsafe");
            assert!(!marked_unsafe, "the word is the constant's name here");
        }
        other => panic!("expected a TypedValue for `unsafe`, got {:?}", other),
    }
}

// ── Scenario 14: a facade signature naming an inadmissible type ──────────────
//
// `docs/spec/interop.md#which-types-may-cross-the-boundary` admits the
// primitives, tuples, records and union types applied to admitted types, and rejects a
// bare type variable and a function type wherever either appears
// (`docs/spec/interop.md#what-a-facade-signature-may-not-name`, `LANG-43`).

/// A type variable at the top of a facade signature — the simplest shape the
/// walk rejects.
///
/// Verified to fail by neutralising `facade_rejection` to always
/// return `None`: the module then canonicalizes cleanly and `expect_err`
/// panics.
#[test]
fn facade_signature_over_bare_variable_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module foreign Test exposing (equal)
        equal : a -> a -> Bool
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a facade signature over a bare type variable must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::FacadeTypeNotAdmitted(name, kind, ..) => {
            assert_eq!(name.as_str(), "equal");
            assert_eq!(*kind, canonical::FacadeRejectedKind::Variable);
        }
        other => panic!("expected FacadeTypeNotAdmitted, got {:?}", other),
    }

    let annotation = "equal : a -> a -> Bool";
    let start = source.find(annotation).expect("source has the annotation");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + annotation.len()),
        "the caret must cover the whole annotation, the finest span in hand"
    );
}

/// A function type taken as a parameter, nested under the top-level arrows a
/// facade's own parameter list contributes — the shape the ticket's own
/// example (`count`) names, and the one that proves the walk descends past
/// the first arrow rather than stopping at it.
///
/// Verified to fail by neutralising `facade_rejection`'s
/// `Type::Arrow` arm to `None`:
/// the module then canonicalizes cleanly and `expect_err` panics.
#[test]
fn facade_signature_over_function_type_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (count)
        count : (Int -> Bool) -> Int -> Int
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a facade signature taking a function must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::FacadeTypeNotAdmitted(name, kind, ..) => {
            assert_eq!(name.as_str(), "count");
            assert_eq!(*kind, canonical::FacadeRejectedKind::Function);
        }
        other => panic!("expected FacadeTypeNotAdmitted, got {:?}", other),
    }
}

/// A tuple of admitted types is not what either rejection is about, so it
/// canonicalizes cleanly — the same `rgb` signature
/// `docs/spec/interop.md#which-types-may-cross-the-boundary` shows as
/// `expect=ok`. This is the counterpart the mutation check above needs: a
/// walk that rejected everything would also make the two tests above pass.
#[test]
fn facade_signature_over_admitted_tuple_is_accepted() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (rgb)
        unsafe rgb : Int -> (Int, Int, Int)
    "#};

    canonicalize_with_scalars(source).expect("a tuple of admitted types must canonicalize");
}

// ── LANG-68: an unmarked facade's result must be `Task (Result Failure a)`,
//    and `Task` may appear nowhere else ────────────────────────────────────
//
// `docs/spec/interop.md#an-effectful-facade` settles the shape: a facade
// declares an effect by default, so an unmarked signature's result must be
// exactly `Task (Result Failure a)`; `unsafe` is what removes that
// requirement (`DEC-12` decisions 1 and 7). The same chapter section confines
// `Task` to that one position — never an argument, never nested inside
// another type — whether or not the signature is `unsafe`.
//
// These fixtures are checked without `std/core`, so every fixture below hands
// `canonicalize_with_interfaces` the synthetic `task_interface`/`result_interface`
// built for exactly this, beside the scalars `canonicalize_with_scalars` already
// supplies.

/// The interface map every test below uses: [`scalar_interfaces`] plus
/// `Task`, `Result` and `String` — the three `zelkova-core` modules an
/// unmarked facade's required result shape can name.
fn effect_interfaces() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    for (name, interface) in [task_interface(), result_interface(), string_interface()] {
        interfaces.insert(name, interface);
    }
    interfaces
}

fn canonicalize_with_effects(source: &str) -> Result<canonical::Module, Vec<canonical::Error>> {
    canonicalize_with_interfaces(source, &effect_interfaces())
}

/// An interface for a module named `Widgets`, declaring its own union spelled
/// `Task` — the fixture [`facade_naming_a_user_declared_task_is_an_ordinary_union`]
/// needs to show that `Task` is recognised by the qualified name of its
/// declaration and never by spelling: `Widgets.Task` shares four letters with
/// `Task.Task` and nothing else.
fn widgets_task_interface() -> (zelkova_compiler::name::Name, Interface) {
    let mut unions = HashMap::new();
    unions.insert(
        "Task".into(),
        canonical::UnionType {
            span: NodeSpan::none(),
            variables: vec![],
            variants: vec![canonical::TypeConstructor {
                name: "Noop".into(),
                type_parameters: vec![],
                tpe: qual_in(&test_package(), "Widgets.Task"),
            }],
        },
    );

    let interface = Interface {
        module_name: zelkova_compiler::ModuleName::new(test_package(), "Widgets".into()),
        values: HashMap::new(),
        unions,
        opaque_declarations: Default::default(),
        uncrossable_unions: Default::default(),
        aliases: Default::default(),
        opaque_unions: Default::default(),
        infixes: HashMap::new(),
        infix_functions: HashMap::new(),
        derivation_values: HashMap::new(),
        derivation_classes: HashMap::new(),
        derivation_imports: Default::default(),
        superclasses: HashMap::new(),
        derivable_classes: HashMap::new(),
        classes: HashMap::new(),
        instances: Vec::new(),
        file: None,
        incomplete: false,
    };

    ("Widgets".into(), interface)
}

/// `Task (Result Failure String)`, unmarked — the shape
/// [`docs/spec/interop.md`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)'s
/// own `read` example writes, and the first of the two payload types the
/// ticket's test list asks for.
///
/// Verified to fail by neutralising the new `is_task_applied(result)` branch
/// to always fall through to the `else` arm: this then reports
/// `FacadeResultNotEffect` instead of canonicalizing, and `expect` panics.
#[test]
fn unmarked_facade_over_task_result_failure_string_is_accepted() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (read)

        import Task exposing (Task, Failure)

        read : String -> Task (Result Failure String)
    "#};

    canonicalize_with_effects(source)
        .expect("`Task (Result Failure String)` is exactly the required shape");
}

/// `Task (Result Failure Int)`, unmarked — the second payload type the
/// ticket's test list asks for, and a facade constant rather than a function.
#[test]
fn unmarked_facade_over_task_result_failure_int_is_accepted() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (now)

        import Task exposing (Task, Failure)

        now : Task (Result Failure Int)
    "#};

    canonicalize_with_effects(source)
        .expect("`Task (Result Failure Int)` is exactly the required shape");
}

/// A bare `Int` result on an unmarked facade — no `Task` in sight — is the
/// simplest shape mismatch there is.
///
/// Verified to fail by neutralising the new checks — commenting out the
/// `else if is_task_applied(result) ... else if contains_task(result) ...
/// else` chain that follows the existing `FacadeTypeNotAdmitted` check: the
/// module then canonicalizes cleanly and `expect_err` panics.
#[test]
fn unmarked_facade_over_bare_int_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (now)

        now : Int
    "#};

    let errors = canonicalize_with_effects(source)
        .expect_err("an unmarked facade's result must be `Task (Result Failure a)`");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::FacadeResultNotEffect(name, _) => {
            assert_eq!(name.as_str(), "now");
        }
        other => panic!("expected FacadeResultNotEffect, got {:?}", other),
    }

    let annotation = "now : Int";
    let start = source.find(annotation).expect("source has the annotation");

    use zelkova_compiler::PhaseError;
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + annotation.len()),
        "the caret must cover the whole annotation, the finest span in hand"
    );
}

/// `Task Int`, unmarked — `Task` is in the one position it may occupy, but
/// what it wraps is not `Result Failure a`. This is what tells
/// `is_task_applied` apart from a plain shape check: the outer shape is
/// right and the inner one is wrong, which is still `FacadeResultNotEffect`
/// and not `FacadeTaskMisplaced`.
#[test]
fn unmarked_facade_over_task_int_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (now)

        now : Task Int
    "#};

    let errors =
        canonicalize_with_effects(source).expect_err("`Task Int` is not `Task (Result Failure a)`");

    match errors.as_slice() {
        [canonical::Error::FacadeResultNotEffect(name, _)] => {
            assert_eq!(name.as_str(), "now");
        }
        other => panic!("expected one FacadeResultNotEffect, got {:?}", other),
    }
}

/// `unsafe` removes the effect-shape requirement (`DEC-12` decision 7): the
/// same bare `Int` that [`unmarked_facade_over_bare_int_is_rejected`] rejects
/// canonicalizes cleanly once the signature says `unsafe`.
///
/// Verified to fail by neutralising the `function.marked_unsafe` guard to
/// always take the unmarked branch: this then reports `FacadeResultNotEffect`
/// and `expect` panics.
#[test]
fn unsafe_facade_over_bare_int_is_accepted() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (magic)

        unsafe magic : Int
    "#};

    canonicalize_with_effects(source).expect("`unsafe` is not held to the effect result shape");
}

/// `Task` named as an argument — never admitted, marked or not.
///
/// Verified to fail by neutralising the `parameters.iter().copied().any(contains_task)`
/// check: the module then canonicalizes cleanly and `expect_err` panics.
#[test]
fn task_as_an_argument_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        import Task exposing (Task, Failure)

        run : Task Int -> Task (Result Failure Int)
    "#};

    let errors = canonicalize_with_effects(source)
        .expect_err("`Task` may not be named as a facade's argument");

    match errors.as_slice() {
        [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
            assert_eq!(name.as_str(), "run");
        }
        other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
    }
}

/// `Maybe (Task Int)` as a result — `Task` is present, but not at the top, so
/// this is `FacadeTaskMisplaced` rather than `FacadeResultNotEffect`, unlike
/// the bare-`Int` and `Task Int` mismatches above that never mention `Task`
/// in the wrong place.
#[test]
fn task_nested_in_another_type_as_a_result_is_rejected() {
    let mut interfaces = effect_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface);

    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        run : Int -> Maybe (Task Int)
    "#};

    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`Task` nested inside `Maybe` is not the required result shape");

    match errors.as_slice() {
        [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
            assert_eq!(name.as_str(), "run");
        }
        other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
    }
}

/// `Task (Result Failure (Task Int))` — the outer three levels are exactly
/// the required shape, and `Task` reappears inside the payload `a`.
///
/// Verified to fail by neutralising the `contains_task(payload)` check inside
/// the `is_task_applied` branch: this then accepts the signature and
/// `expect_err` panics.
#[test]
fn task_nested_in_the_payload_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        import Task exposing (Task, Failure)

        run : Task (Result Failure (Task Int))
    "#};

    let errors = canonicalize_with_effects(source)
        .expect_err("`Task` inside the payload `a` is not admitted");

    match errors.as_slice() {
        [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
            assert_eq!(name.as_str(), "run");
        }
        other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
    }
}

/// An `unsafe` facade returning `Task Int` — `unsafe` only removes the
/// effect-shape *requirement*; it grants no exemption from the "`Task`
/// nowhere else" rule, so `Task` at the top of an `unsafe` result is rejected
/// exactly like `Task` anywhere else would be.
///
/// Verified to fail by neutralising the `if function.marked_unsafe { if
/// contains_task(result) ... }` branch: this then accepts the signature and
/// `expect_err` panics.
#[test]
fn unsafe_facade_returning_task_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        unsafe run : Int -> Task Int
    "#};

    let errors =
        canonicalize_with_effects(source).expect_err("`unsafe` does not admit `Task` as a result");

    match errors.as_slice() {
        [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
            assert_eq!(name.as_str(), "run");
        }
        other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
    }
}

/// An `unsafe` facade naming `Task` as an argument — `unsafe` only removes
/// the effect-shape requirement on the *result*; the parameter-position check
/// runs unconditionally, before the `marked_unsafe` branch is even reached,
/// so `Task` is rejected as an argument whether or not the signature is
/// `unsafe`, exactly as
/// [`task_as_an_argument_is_rejected`] shows for an unmarked one.
///
/// Verified to fail by neutralising the `parameters.iter().copied().any(contains_task)`
/// check: the module then canonicalizes cleanly and `expect_err` panics.
#[test]
fn unsafe_facade_task_as_an_argument_is_rejected() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        unsafe run : Task Int -> Int
    "#};

    let errors = canonicalize_with_effects(source)
        .expect_err("`unsafe` grants no exemption from `Task` as a facade's argument");

    match errors.as_slice() {
        [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
            assert_eq!(name.as_str(), "run");
        }
        other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
    }
}

/// A facade naming a user-declared `Task` — from a module named `Widgets`,
/// not `Task` — canonicalizes as an ordinary union, with no
/// `FacadeTaskMisplaced` in sight: `Task` is recognised by the qualified name
/// of its declaration and never by spelling.
///
/// Verified to fail by neutralising `is_task_declaration` to compare only
/// `name.unqualified_name()` against `"Task"`, dropping the module and
/// package: `Widgets.Task` is then misread as the real one and this starts
/// reporting `FacadeTaskMisplaced` instead of canonicalizing.
#[test]
fn facade_naming_a_user_declared_task_is_an_ordinary_union() {
    let mut interfaces = scalar_interfaces();
    let (name, interface) = widgets_task_interface();
    interfaces.insert(name, interface);

    let source = indoc::indoc! {r#"
        module foreign Test exposing (run)

        import Widgets exposing (Task)

        unsafe run : Task -> Int
    "#};

    canonicalize_with_interfaces(source, &interfaces)
        .expect("a module's own `Task` is an ordinary union, not the effect type");
}

// ── LANG-59: an opaque scalar's declaration is not an ordinary union ─────────
//
// `Basics.Int`, `Basics.Float`, `Char.Char` and `String.String` are opaque
// (`DEC-15` decision 2): each is declared in Zelkova, but nothing in the
// language builds or inspects a value of one, so the declaration writes only
// the type's own name and contributes no constructor. `scalars::opaque_scalar_of`
// recognises the four by qualified name, so these sources all declare `Basics`
// of `zelkova-core` — the one module whose `Int` and `Float` are the scalars
// rather than ordinary types that share the spelling (`BUG-26`).
//
// All three below are mutation-checked by commenting out the
// `if let Some(scalar) = scalars::opaque_scalar_of(...)` block `do_types` adds:
// with it gone, `Int`'s declaration goes back to being an ordinary one-variant
// union, and each assertion's comment says what that produces instead.

/// `type Int = Int` in `Basics` registers the type but no `Int` constructor, so a
/// declaration that writes `Int` as a value fails to resolve it.
///
/// Without the check, `Int` is an ordinary constructor and `useInt` canonicalizes
/// cleanly — this goes green on the mutation described above.
#[test]
fn opaque_scalar_int_is_not_a_value_in_basics() {
    let source = indoc::indoc! {r#"
        module Basics exposing (Int, useInt)

        type Int = Int

        useInt : Int
        useInt = Int
    "#};

    let errors =
        canonicalize_exempt_package(source).expect_err("`Int` is a type, not a value, in `Basics`");

    match errors.as_slice() {
        [canonical::Error::VariantNotFound(name, _, _, _)] => {
            assert_eq!(name.last_segment().as_str(), "Int");
        }
        other => panic!("expected one VariantNotFound, got {:?}", other),
    }
}

/// `type Int = I32` in `Basics` is rejected: an opaque scalar's body must be
/// exactly its own name, and `I32` is not `Int`.
///
/// Without the check, `I32` is read as an ordinary constructor — a variant's own
/// name is never resolved as a type — so the module canonicalizes cleanly and
/// this test's `expect_err` starts panicking on the mutation described above.
#[test]
fn opaque_scalar_int_rejects_a_body_other_than_itself() {
    let source = indoc::indoc! {r#"
        module Basics exposing (..)

        type Int = I32
    "#};

    let errors =
        canonicalize_exempt_package(source).expect_err("`Int`'s body must be exactly `Int`");

    match errors.as_slice() {
        [canonical::Error::InvalidScalarDeclaration(name, span)] => {
            assert_eq!(*name, core_qual("Basics.Int"));
            let decl = "type Int = I32";
            let start = source.find(decl).expect("source has the declaration");
            assert_eq!(
                span.to_range(),
                Some(start..(start + decl.len())),
                "the caret must cover the whole declaration"
            );
        }
        other => panic!("expected one InvalidScalarDeclaration, got {:?}", other),
    }
}

/// The check is keyed on the package as well as the module: a `Basics` of any
/// package but `zelkova-core` declares an ordinary `Int`, whose body is an ordinary
/// variant list.
///
/// Mutation-checked by dropping the package comparison from `Scalar::declares`: the
/// declaration is then taken for the scalar and rejected as
/// `InvalidScalarDeclaration`.
#[test]
fn another_packages_basics_declares_an_ordinary_int() {
    let source = indoc::indoc! {r#"
        module Basics exposing (..)

        type Int = I32
    "#};

    let module = canonicalize_standalone(source)
        .expect("`Basics` of a package other than `zelkova-core` declares no scalar");

    let int = module.types.get(&"Int".into()).expect("`Int` is declared");
    assert_eq!(
        int.variants
            .iter()
            .map(|variant| variant.name.as_str())
            .collect::<Vec<_>>(),
        vec!["I32"]
    );
}

/// The check is keyed on the qualified name, not the spelling: a module that is
/// not `Basics` declaring its own `Int` is an ordinary union, whose `Int` is a
/// genuine constructor and a genuine value (`BUG-26`).
///
/// Without the check this would still pass — it pins the *complement*, not the
/// fix itself, so it is mutation-checked differently: giving `opaque_scalar_of`
/// `Example` instead of `Basics` as `INT`'s module turns it red, because `Int`
/// then resolves to nothing here instead of to the constructor.
#[test]
fn a_non_basics_modules_int_is_an_ordinary_union() {
    let source = indoc::indoc! {r#"
        module Example exposing (Int, zero)

        type Int = Int

        zero : Int
        zero = Int
    "#};

    let module = canonicalize_standalone(source)
        .expect("Example's `Int` is an ordinary union, its constructor included");

    let union = module
        .types
        .get(&"Int".into())
        .expect("Int should be declared");
    let names: Vec<_> = union.variants.iter().map(|v| v.name.as_str()).collect();
    assert_eq!(
        names,
        vec!["Int"],
        "Example's Int keeps its own constructor"
    );
}

// ── LANG-58: scalar names reach a module of an exempt package ────────────────
//
// `zelkova-core` — the package `Basics` belongs to — receives none of the
// eight default imports (`LANG-57`), and a facade underneath `Basics` such as
// `Js/Basics.zel` has no import that could reach `Basics`' own declaration of
// `Int`, `Float` and `Bool` without closing a cycle. The compiler seeds the
// five scalar names directly instead, bound to the qualified names
// `scalars::SCALARS` holds (`DEC-15` decision 3, re-scoped by `DEC-17`).
//
// Both tests go through `canonicalize_exempt_package`, whose interfaces map is
// empty — proof that seeding does not consult `Basics`' `Interface`.

/// `Int`, `Float` and `Bool` resolve to `Basics.Int`, `Basics.Float` and
/// `Basics.Bool` in a module with no import at all, as long as its package is
/// exempt from the default imports.
///
/// Mutation-checked by removing the scalar-seeding block from
/// `new_environment`: with nothing declaring any of the three, each becomes a
/// `TypeNotFound` and `expect` panics.
#[test]
fn scalar_types_resolve_in_an_exempt_package_with_no_import() {
    let source = indoc::indoc! {r#"
        module Js.Basics exposing (equal)

        equal : Int -> Float -> Bool
        equal a b =
          a
    "#};

    let module =
        canonicalize_exempt_package(source).expect("the seeded scalar names should resolve");

    match module.values.get(&"equal".into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => {
            assert_eq!(
                tpe,
                &canonical::Type::Arrow(
                    Box::new(canonical::Type::Type(core_qual("Basics.Int"), vec![])),
                    Box::new(canonical::Type::Arrow(
                        Box::new(canonical::Type::Type(core_qual("Basics.Float"), vec![])),
                        Box::new(canonical::Type::Type(core_qual("Basics.Bool"), vec![])),
                    )),
                )
            );
        }
        other => panic!("expected a TypedValue for `equal`, got {:?}", other),
    }
}

/// The seeded names are type names only: a module of an exempt package can
/// annotate a `Bool` and cannot write a `True` — the scalar seeding brings no
/// constructor and no value ([`DEC-15` decision
/// 4](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md#4--the-scalar-names-arrive-without-their-values)).
///
/// Mutation-checked by also seeding `Basics`' constructors in
/// `new_environment` (inserting `True`/`False` into `env.constructors`
/// alongside the type names): `canonicalize_exempt_package` then succeeds and
/// this `expect_err` panics.
#[test]
fn exempt_package_seeding_brings_no_constructor() {
    let source = indoc::indoc! {r#"
        module Js.Basics exposing (yes)

        yes : Bool
        yes = True
    "#};

    let errors = canonicalize_exempt_package(source)
        .expect_err("`True` should not resolve: only the type name is seeded");

    match errors.as_slice() {
        [canonical::Error::VariantNotFound(name, _, _, _)] => {
            assert_eq!(name.last_segment().as_str(), "True");
        }
        other => panic!("expected one VariantNotFound, got {:?}", other),
    }
}

/// A module of an exempt package that writes its own `import Basics exposing (Int)`
/// is unaffected: `Int` resolves the same way the written import alone would produce,
/// and the two scalars this module never imports — `Float` and `Bool` — still reach
/// `Basics.Float` and `Basics.Bool` through the seed. This is the ticket's Acceptance
/// clause "a module that keeps its `Basics` entry is unaffected", otherwise only
/// exercised through the full `std/core` pipeline (`Bitwise.zel` keeps its own
/// `import Basics exposing (Int)`) — here with a real `Basics` interface in scope,
/// unlike the two tests above.
///
/// Mutation-checked by removing the scalar-seeding block from `new_environment`:
/// `Int` still resolves correctly (the written import supplies it on its own), but
/// `Float` and `Bool` — never imported here — become `TypeNotFound` and `expect`
/// panics.
#[test]
fn a_written_basics_import_coexists_with_the_seed() {
    let source = indoc::indoc! {r#"
        module Js.Basics exposing (compare)

        import Basics exposing (Int)

        compare : Int -> Float -> Bool
        compare a b =
          a
    "#};

    let mut interfaces = HashMap::new();
    let (name, interface) = basics_interface();
    interfaces.insert(name, interface);

    let parsed = parse_source(source);
    let module = canonical::canonicalize(&PackageName::core(), &interfaces, &parsed)
        .expect("the written import should not collide with the seed");

    match module.values.get(&"compare".into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => {
            assert_eq!(
                tpe,
                &canonical::Type::Arrow(
                    Box::new(canonical::Type::Type(core_qual("Basics.Int"), vec![])),
                    Box::new(canonical::Type::Arrow(
                        Box::new(canonical::Type::Type(core_qual("Basics.Float"), vec![])),
                        Box::new(canonical::Type::Type(core_qual("Basics.Bool"), vec![])),
                    )),
                ),
                "Int (seeded and imported), Float and Bool (seeded only) all resolve to Basics"
            );
        }
        other => panic!("expected a TypedValue for `compare`, got {:?}", other),
    }
}

// ── Scenario 14: A parameterless binding may not depend on itself (LANG-35) ──
//
// `docs/spec/evaluation-semantics.md`'s *A binding may not depend on itself*:
// a parameterless binding is evaluated once, before the program runs, after
// everything it depends on — what it reaches by following mentions, through
// functions as well as other bindings — so a cycle holding a parameterless
// binding, one declaration long or several, describes no such order. A cycle
// of functions only is untouched: a function's value exists before its body
// runs.

/// `x = x`: the shortest possible cycle, and the one
/// [`canonical::Error::SelfDependency`]'s message special-cases.
///
/// Mutation-checked by short-circuiting `check_self_dependency` to always
/// return `Ok(())`: this test goes red, `canonicalize_standalone` starts
/// returning `Ok`.
#[test]
fn self_reference_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()
        x = x
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("a binding cannot depend on its own value");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::SelfDependency(path) => {
            assert_eq!(
                path.iter().map(|m| m.name.as_str()).collect::<Vec<_>>(),
                vec!["x"],
                "a one-binding cycle names only that binding"
            );
        }
        other => panic!("expected SelfDependency, got {:?}", other),
    }

    let declaration = "x = x";
    let start = source
        .find(declaration)
        .expect("source declares it on its own line");

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert!(labels[0].primary, "the only label must be the primary one");
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + declaration.len()),
        "the caret must sit under the whole binding, not just one occurrence of `x`"
    );
}

/// `a = b` beside `b = a`: a cycle running through two bindings rather than
/// one. `path` is reported in a name-sorted order so the test does not depend
/// on `values`' `HashMap` iteration order — see `check_self_dependency`'s doc
/// comment.
///
/// Mutation-checked by making `check_self_dependency` count a component as a
/// cycle only once it has three or more members: this test goes red,
/// `canonicalize_standalone` starts returning `Ok`.
#[test]
fn mutual_dependency_between_two_bindings_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()
        a = b
        b = a
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("two bindings that depend on each other have no order to evaluate them in");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::SelfDependency(path) => {
            assert_eq!(
                path.iter().map(|m| m.name.as_str()).collect::<Vec<_>>(),
                vec!["a", "b"]
            );
        }
        other => panic!("expected SelfDependency, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 2, "expected two labels, got {:?}", labels);
    assert!(labels[0].primary, "the first label must be the primary one");
    assert!(!labels[1].primary, "the second label must be secondary");

    let a_decl = "a = b";
    let a_start = source
        .find(a_decl)
        .expect("source declares it on its own line");
    assert_eq!(labels[0].span.to_range(), a_start..(a_start + a_decl.len()));

    let b_decl = "b = a";
    let b_start = source
        .find(b_decl)
        .expect("source declares it on its own line");
    assert_eq!(labels[1].span.to_range(), b_start..(b_start + b_decl.len()));
}

/// `a = (a, b)` beside `b = a`: `a` has a self-loop (it names itself in its
/// own tuple) *and* is part of the two-member `{a, b}` cycle (`a` reaches
/// `b`, `b` reaches `a`). The two used to be reported as separate
/// `SelfDependency` errors — a length-1 one for `a`'s self-loop and a
/// length-2 one for the `{a, b}` cycle — even though they describe the same
/// underlying cycle. Only the length-2 report should survive:
/// `check_self_dependency` reports per strongly-connected component, and asks
/// about an edge to itself only for a component of one.
///
/// Mutation-checked by adding a second pass to `check_self_dependency` that
/// reports every node with an edge to itself on its own, beside the
/// per-component one: this test goes red, `errors.len()` back to 2.
#[test]
fn self_loop_inside_a_larger_cycle_is_reported_once() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        a = (a, b)
        b = a
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("a still has no value before the cycle it is part of resolves");
    assert_eq!(
        errors.len(),
        1,
        "a's self-loop and its membership in the {{a, b}} cycle are the same \
         defect and must be reported once, got {:?}",
        errors
    );

    match &errors[0] {
        canonical::Error::SelfDependency(path) => {
            assert_eq!(
                path.iter().map(|m| m.name.as_str()).collect::<Vec<_>>(),
                vec!["a", "b"]
            );
        }
        other => panic!("expected SelfDependency, got {:?}", other),
    }
}

/// `y = f y`: `y` depends on `f`, but `f`'s body mentions nothing, so `f` is
/// not part of any cycle — while `y` also names itself in the same
/// application, and that occurrence is a self-loop regardless of what else
/// the expression does.
///
/// Mutation-checked by dropping the `Apply` arm from `collect_top_level_refs`
/// (so only the outermost expression node is ever inspected): this test goes
/// red, since `y`'s own reference to itself is nested one `Apply` deep and
/// would never be visited.
#[test]
fn self_dependency_through_a_function_argument_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        f n = n
        y = f y
    "#};

    let errors =
        canonicalize_standalone(source).expect_err("y still has no value before it needs its own");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::SelfDependency(path) => {
            assert_eq!(
                path.iter().map(|m| m.name.as_str()).collect::<Vec<_>>(),
                vec!["y"],
                "f mentions nothing, so it is never part of the cycle"
            );
        }
        other => panic!("expected SelfDependency, got {:?}", other),
    }
}

/// `f n = f n`: a function may call itself, because its body only runs once
/// applied — must stay accepted.
///
/// Mutation-checked by dropping the `holds_binding` condition in
/// `check_self_dependency` (reporting every cycle, whatever its members):
/// this test goes red on the self-loop `f` forms.
#[test]
fn self_recursive_function_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        f n = f n
    "#};

    canonicalize_standalone(source)
        .expect("a function may call itself: its body only runs when applied");
}

/// Mutual recursion between two function bindings must stay accepted, for the
/// same reason a single self-recursive function does.
///
/// Mutation-checked by dropping the `holds_binding` condition in
/// `check_self_dependency`: the `{isEven, isOdd}` component is then reported.
#[test]
fn mutual_recursion_between_two_functions_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        isEven n = isOdd n
        isOdd n = isEven n
    "#};

    canonicalize_standalone(source).expect("two functions may call each other freely");
}

/// A parameterless binding that mentions a recursive function, which never
/// mentions it back, must stay accepted: `mentionsRecursive` depends on `f`,
/// and `f` on itself, but the only cycle is `f`'s, and it holds no
/// parameterless binding.
#[test]
fn mentioning_a_recursive_function_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        f n = f n
        mentionsRecursive = f
    "#};

    canonicalize_standalone(source).expect(
        "mentioning a recursive function is not itself a cycle among parameterless bindings",
    );
}

/// `a = f 1` beside `f x = a`: a cycle that runs through a function. `a` depends on
/// `f`, and `f`'s body mentions `a`, so initialising `a` would call `f`, which reads
/// `a` before it has a value. The error names both members, `a` first, marks `f` as
/// the function it is, and its message does not call `f` a parameterless binding.
///
/// Mutation-checked by making `canonical::dependency_graph` add a node for the
/// parameterless declarations only, as it once did: `f` is no longer a node, the
/// cycle disappears, and the module is accepted.
#[test]
fn a_cycle_through_a_function_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (a)

        a : Int
        a =
          f 1

        f : Int -> Int
        f x =
          a
    "#};

    let errors = canonicalize_with_interfaces(source, &HashMap::from([basics_interface()]))
        .expect_err("initialising `a` calls `f`, which reads `a`");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    let canonical::Error::SelfDependency(members) = &errors[0] else {
        panic!("expected SelfDependency, got {:?}", errors[0]);
    };
    assert_eq!(
        members
            .iter()
            .map(|m| (m.name.as_str(), m.function))
            .collect::<Vec<_>>(),
        vec![("a", false), ("f", true)],
        "both members are named, the binding first and the function marked as one"
    );

    let message = errors[0].message();
    assert_eq!(
        message,
        "`a` needs its own value before it has one: `a` and the function `f` depend on each other"
    );

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 2, "expected two labels, got {:?}", labels);
    assert!(labels[0].primary, "the binding carries the primary label");
    assert!(
        labels[1].message.contains("the function `f`"),
        "the label on `f` says it is a function, got {:?}",
        labels[1].message
    );
}

/// `a = f` beside `f x = a`: `a` mentions `f` without calling it, so initialising it
/// would never run `f`'s body — and it is rejected all the same. *Depends on* is
/// transitive mention, not a guess at which mentioned code runs
/// ([`DEC-19`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-19.md)), so this pins the over-approximation
/// as the rule rather than an accident of the implementation.
///
/// Mutation-checked the same way as `a_cycle_through_a_function_is_rejected`: with
/// only parameterless declarations as nodes, the module is accepted.
#[test]
fn mentioning_a_function_that_mentions_the_binding_back_is_rejected() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        a =
          f

        f x =
          a
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("`a` depends on `f`, and `f` on `a`, whether or not `a` calls it");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    let canonical::Error::SelfDependency(members) = &errors[0] else {
        panic!("expected SelfDependency, got {:?}", errors[0]);
    };
    assert_eq!(
        members
            .iter()
            .map(|m| (m.name.as_str(), m.function))
            .collect::<Vec<_>>(),
        vec![("a", false), ("f", true)]
    );
}

// ── An imported name is named by the module that declared it ────────────────

/// The name at the head of `name`'s body, past every argument applied to it.
fn head_of(module: &canonical::Module, name: &str) -> String {
    let value = module
        .values
        .get(&name.into())
        .unwrap_or_else(|| panic!("no declaration `{}`", name));
    let canonical::Value::TypedValue { body, .. } = value else {
        panic!("`{}` should be annotated", name);
    };

    let mut expr = body;
    while let canonical::ExpressionKind::Apply(fun, _, _) = &expr.kind {
        expr = fun;
    }

    match &expr.kind {
        canonical::ExpressionKind::VarConstructor(name, _)
        | canonical::ExpressionKind::VarForeign(name, _, _) => name.to_name().as_str().to_string(),
        other => panic!("expected an imported name at the head, got {:?}", other),
    }
}

/// An imported constructor and an imported value are each named by the module that
/// declared them, however the importing source spells them: bare because exposed,
/// qualified by the module, or qualified by an alias.
///
/// `BUG-36`'s second root cause: an exposed constructor was named by the importing
/// module (`Main.Just`), an aliased one kept the alias (`M.Just`), and a qualified
/// value kept its whole spelling as its own name (`Maybe.Maybe.withDefault`).
///
/// Mutation-checked two ways in `Expression::from_parser`: naming a `VarConstructor`
/// by its written spelling fails the test with `Main.Just`, and qualifying a
/// `VarForeign` with the whole written spelling fails it with
/// `Maybe.Maybe.withDefault`.
#[test]
fn an_imported_name_is_named_by_the_module_that_declared_it() {
    let mut interfaces = scalar_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface);

    let canonicalize = |source| {
        canonicalize_with_interfaces(source, &interfaces)
            .unwrap_or_else(|e| panic!("should canonicalize, got {:?}", e))
    };

    // `Maybe` as the default imports bring it in: its constructors exposed.
    let module = canonicalize(indoc::indoc! {r#"
        module Main exposing (..)

        exposed : Maybe Int
        exposed = Just 1

        qualified : Maybe Int
        qualified = Maybe.Just 1

        value : Int
        value = Maybe.withDefault 0 Nothing
    "#});

    assert_eq!(head_of(&module, "exposed"), "Maybe.Just");
    assert_eq!(head_of(&module, "qualified"), "Maybe.Just");
    assert_eq!(head_of(&module, "value"), "Maybe.withDefault");

    // `Maybe` imported under an alias, which replaces the default import.
    let module = canonicalize(indoc::indoc! {r#"
        module Main exposing (..)

        import Maybe as M exposing (Maybe(..))

        aliased : Maybe Int
        aliased = M.Just 1

        aliasedValue : Int
        aliasedValue = M.withDefault 0 Nothing
    "#});

    assert_eq!(head_of(&module, "aliased"), "Maybe.Just");
    assert_eq!(head_of(&module, "aliasedValue"), "Maybe.withDefault");
}

// ── Scenario 15: a constraint context in front of an annotation (LANG-37) ─────
//
// The grammar parses what precedes `=>` as a type, so canonicalization is what
// decides that it is one constraint or a parenthesised list of them
// (`docs/spec/type-classes.md#a-constraint-belongs-to-a-signature-not-to-a-type`),
// and that no facade signature carries one
// (`docs/spec/type-classes.md#a-constrained-function-may-not-be-a-foreign-facade`).

/// The byte range of `needle`'s only occurrence in `source`.
fn range_of(source: &str, needle: &str) -> std::ops::Range<usize> {
    let start = source.find(needle).expect("source contains the needle");
    assert_eq!(
        source.rfind(needle),
        Some(start),
        "`{}` must occur once in the source for its range to be unambiguous",
        needle
    );
    start..start + needle.len()
}

/// A well-formed context canonicalizes, and the value's type is the one after
/// `=>`: the context is kept beside the type, and nothing about it leaks into the
/// canonical `Type`.
///
/// Verified to fail by making `validate_context` reject every constraint (its
/// first arm never matching, so an applied name falls through to `Unapplied`):
/// the module is then rejected and `expect` panics.
#[test]
fn well_formed_constraint_context_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (lookup)

        class Eq a where
          eq : a -> a -> Bool

        class Comparable a where
          lt : a -> a -> Bool

        lookup : (Comparable k, Eq v) => k -> v -> Bool
        lookup key value =
          True
    "#};
    let module = canonicalize_with_scalars(source).expect("should canonicalize");

    match module.values.get(&"lookup".into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => assert_eq!(
            *tpe,
            canonical::Type::Arrow(
                Box::new(canonical::Type::Variable("k".into())),
                Box::new(canonical::Type::Arrow(
                    Box::new(canonical::Type::Variable("v".into())),
                    Box::new(bool_t()),
                )),
            )
        ),
        other => panic!("expected a TypedValue for `lookup`, got {:?}", other),
    }
}

/// `Int -> Int => a -> a` parses — the grammar cannot tell a context from a
/// type — and is rejected here, naming what was written and putting the caret
/// under the function type alone rather than the whole annotation.
///
/// Verified to fail by deleting the `validate_context` call in
/// `classes::constraints` (returning no constraint in its place): the module then
/// canonicalizes cleanly and `expect_err` panics.
#[test]
fn function_type_as_constraint_context_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : Int -> Int => a -> a
        f x =
          x
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a function type in front of `=>` must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::InvalidConstraint(kind, _) => {
            assert_eq!(*kind, canonical::InvalidConstraintKind::Arrow)
        }
        other => panic!("expected InvalidConstraint, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), range_of(source, "Int -> Int"));
}

/// Each member of a parenthesised list is checked on its own, and each bad
/// one is reported at its own span: `(Int, Char)` is a perfectly good tuple
/// type and two errors as a context.
///
/// Verified to fail by making `parser::Context::from_type` keep a tuple whole
/// instead of splitting it into the list: one `InvalidConstraint(Tuple, …)`
/// spanning the whole list is then reported instead of two.
#[test]
fn every_malformed_constraint_of_a_list_is_reported_at_its_own_span() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : (Int, Char) => a -> a
        f x =
          x
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a context of two bare type names must not compile");
    assert_eq!(errors.len(), 2, "got {:?}", errors);

    for (error, written) in errors.iter().zip(["Int", "Char"]) {
        match error {
            canonical::Error::InvalidConstraint(
                canonical::InvalidConstraintKind::Unapplied(n),
                _,
            ) => {
                assert_eq!(n.as_str(), written)
            }
            other => panic!("expected InvalidConstraint(Unapplied), got {:?}", other),
        }

        let labels = error.labels();
        assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
        assert_eq!(labels[0].span.to_range(), range_of(source, written));
    }
}

/// A list of four constraints is checked element by element like a shorter one,
/// and a malformed fourth is reported with its caret under the fourth alone.
///
/// Verified to fail by deleting `ConstrainedType`'s four-or-more production: the
/// module then fails to parse and `canonicalize_with_scalars` panics.
#[test]
fn malformed_fourth_constraint_of_four_is_reported_at_its_own_span() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : (Eq a, Eq b, Eq c, Bool) => a -> b -> c -> a
        f x y z =
          x
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a bare type name as the fourth constraint must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::InvalidConstraint(canonical::InvalidConstraintKind::Unapplied(n), _) => {
            assert_eq!(n.as_str(), "Bool")
        }
        other => panic!("expected InvalidConstraint(Unapplied), got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), range_of(source, "Bool"));
}

/// Only the outermost parentheses in front of `=>` are the list: a tuple nested
/// in it is an element, and a tuple is not a constraint.
///
/// Verified to fail by making `parser::Context::from_type` flatten nested tuples
/// as well as the outermost one: the context is then three good constraints and
/// the module canonicalizes, so `expect_err` panics.
#[test]
fn tuple_nested_in_a_constraint_list_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : ((Eq a, Eq b), Eq c) => a -> b -> c -> a
        f x y z =
          x
    "#};

    let errors =
        canonicalize_with_scalars(source).expect_err("a tuple nested in the list must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::InvalidConstraint(kind, _) => {
            assert_eq!(*kind, canonical::InvalidConstraintKind::Tuple)
        }
        other => panic!("expected InvalidConstraint(Tuple), got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), range_of(source, "(Eq a, Eq b)"));
}

/// A facade signature may not be constrained, however well-formed the
/// constraint is. `compare` is `unsafe`, so LANG-68's effect-shape check has
/// nothing to say about it and this is the only error; its caret sits under
/// the context.
///
/// Verified to fail by disabling the `source.binding_foreign` branch that pushes
/// `FacadeConstrained` in `canonicalize`: the facade then canonicalizes
/// cleanly and `expect_err` panics.
#[test]
fn constrained_facade_signature_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module foreign Test exposing (compare)
        unsafe compare : Comparable a => Int -> Int -> Int
    "#};

    let errors = canonicalize_with_scalars(source)
        .expect_err("a constrained facade signature must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::FacadeConstrained(name, _) => assert_eq!(name.as_str(), "compare"),
        other => panic!("expected FacadeConstrained, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), range_of(source, "Comparable a"));
}

// ── Scenario 16: the unit type, `()` (LANG-72) ───────────────────────────────
//
// `()` is its own form in all three positions — a type, an expression and a
// pattern — and never a tuple: `Tuple` holds two or three elements by its shape.
// Each position's grammar production builds its own `Unit` node, and
// canonicalization carries it over unchanged. `NodeSpan`'s equality is blind, so
// each test also pins where the node was written.

/// The byte range of `needle`'s last occurrence in `source` — the body, in a
/// declaration whose annotation spells the same text first.
fn last_range_of(source: &str, needle: &str) -> std::ops::Range<usize> {
    let start = source.rfind(needle).expect("source contains the needle");
    start..start + needle.len()
}

/// `()` as a type and as an expression, in the chapter's own example
/// (`docs/spec/types.md#the-unit-type`).
///
/// Verified to fail by deleting the `"(" ")"` production from `AtomicType` in
/// `grammar.lalrpop` (the annotation stops parsing) and, separately, from
/// `AtomicExpr` (the body stops parsing); and by mapping
/// `parser::ExpressionKind::Unit` to `ExpressionKind::Int(0)` in
/// `Expression::from_parser`, which the whole-value comparison catches.
#[test]
fn unit_type_and_value_canonicalize() {
    let source = indoc::indoc! {r#"
        module Test exposing (nothingUseful)
        nothingUseful : ()
        nothingUseful = ()
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    let value = module.values.get(&"nothingUseful".into()).unwrap();
    assert_eq!(
        value,
        &canonical::Value::TypedValue {
            context: vec![],
            marked_unsafe: false,
            spans: DeclarationSpans::none(),
            annotation_span: NodeSpan::none(),
            name: "nothingUseful".into(),
            patterns: vec![],
            body: canonical::Expression::bare(canonical::ExpressionKind::Unit),
            tpe: canonical::Type::Unit,
        }
    );

    match value {
        canonical::Value::TypedValue { body, .. } => assert_eq!(
            body.span.to_range(),
            Some(last_range_of(source, "()")),
            "the value's span must cover both parentheses"
        ),
        other => panic!("expected a TypedValue, got {:?}", other),
    }
}

/// `()` as a parameter's pattern, in the patterns chapter's own example
/// (`docs/spec/patterns.md#the-unit-pattern`): it binds nothing, and the
/// parameter's type is the unit type.
///
/// Verified to fail by deleting the `"(" ")"` production from `Pattern` in
/// `grammar.lalrpop` (the binding stops parsing), and by mapping
/// `parser::PatternKind::Unit` to `PatternKind::Anything` in
/// `Pattern::from_parser`, which the comparison catches.
#[test]
fn unit_pattern_canonicalizes() {
    let source = indoc::indoc! {r#"
        module Test exposing (Flag, always)
        type Flag
          = On
          | Off
        always : () -> Flag
        always () =
          On
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    let patterns = match module.values.get(&"always".into()) {
        Some(canonical::Value::TypedValue { patterns, .. }) => patterns,
        other => panic!("expected a TypedValue for `always`, got {:?}", other),
    };

    assert_eq!(
        patterns,
        &vec![(
            canonical::Pattern::bare(canonical::PatternKind::Unit),
            canonical::Type::Unit,
        )]
    );
    assert_eq!(
        patterns[0].0.span.to_range(),
        Some(last_range_of(source, "()")),
        "the pattern's span must cover both parentheses"
    );
}

/// The unit type in variant position is rejected like a tuple type is, with the
/// caret over it.
///
/// Verified to fail by changing the `parser::TypeKind::Unit` arm of `do_types` to
/// report `InvalidVariantKind::Tuple`: the variant match then panics.
#[test]
fn unit_in_variant_position_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Nothing
          = ()
    "#};

    let errors = canonicalize_standalone(source).expect_err("`()` is not a variant");

    match &errors[0] {
        canonical::Error::InvalidVariant(canonical::InvalidVariantKind::Unit, _) => (),
        other => panic!("expected InvalidVariant(Unit), got {:?}", other),
    }

    assert!(
        errors[0].message().contains("unit type"),
        "the message must name what was written, got {:?}",
        errors[0].message()
    );

    assert_eq!(
        only_invalid_variant_label(&errors).span.to_range(),
        variant_range(source, "()"),
        "the caret must cover the unit type"
    );
}

/// The unit type in front of `=>` is not a constraint.
///
/// Verified to fail by changing the `parser::TypeKind::Unit` arm of
/// `validate_context` to report `InvalidConstraintKind::Tuple`: the kind
/// assertion then fails.
#[test]
fn unit_as_constraint_context_is_rejected() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (f)
        f : () => a -> a
        f x =
          x
    "#};

    let errors =
        canonicalize_with_scalars(source).expect_err("`()` in front of `=>` must not compile");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::InvalidConstraint(kind, _) => {
            assert_eq!(*kind, canonical::InvalidConstraintKind::Unit)
        }
        other => panic!("expected InvalidConstraint, got {:?}", other),
    }

    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), range_of(source, "()"));
}

/// `()` is an admitted type
/// (`docs/spec/interop.md#which-types-may-cross-the-boundary`), as a facade's
/// parameter, as its result, and as a tuple's element.
///
/// Verified to fail by changing `facade_rejection`'s `Type::Unit` arm
/// to a `FacadeRejectedKind::Variable`: the module is then rejected and
/// `expect` panics.
#[test]
fn facade_signature_over_unit_is_accepted() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (tick, wrap)
        unsafe tick : () -> ()
        unsafe wrap : Int -> (Int, ())
    "#};

    canonicalize_with_scalars(source).expect("`()` is admitted in a facade signature");
}

// ── String literals ──────────────────────────────────────────────────────────

/// A string literal reaches the canonical AST holding its value, escape sequences
/// already read — `\n` is one line feed, not a backslash and an `n`.
///
/// Verified by mapping `Literal::String` to `ExpressionKind::String(String::new())` in
/// `Expression::from_parser`: the assertion goes red.
#[test]
fn string_literal_canonicalizes_to_its_value() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        greeting = "hi\nthere"
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    assert_eq!(
        module.values.get(&"greeting".into()).unwrap(),
        &canonical::Value::Value {
            spans: DeclarationSpans::none(),
            name: "greeting".into(),
            patterns: vec![],
            body: canonical::Expression::bare(canonical::ExpressionKind::String(
                "hi\nthere".to_owned()
            )),
        }
    );
}

/// A string literal in a `case` branch is a literal pattern holding its value.
///
/// Verified by mapping `Literal::String` to `PatternKind::String(String::new())` in
/// `Pattern::from_parser`: the assertion goes red.
#[test]
fn string_literal_pattern_canonicalizes_to_its_value() {
    let source = indoc::indoc! {r#"
        module Test exposing ()
        isHello s =
          case s of
            "hello" ->
              1

            _ ->
              0
    "#};
    let module = canonicalize_standalone(source).expect("should canonicalize");

    let body = match module.values.get(&"isHello".into()).unwrap() {
        canonical::Value::Value { body, .. } => body,
        other => panic!("expected an unannotated value, got {:?}", other),
    };
    let branches = match &body.kind {
        canonical::ExpressionKind::Case(_, branches) => branches,
        other => panic!("expected a case, got {:?}", other),
    };

    assert_eq!(
        branches[0].pattern.kind,
        canonical::PatternKind::String("hello".to_owned())
    );
}

/// The shared stand-ins for `std/core`'s opaquely exposed types reject a `(..)`
/// entry the way the real modules do, so a test or a spec block cannot import
/// `Int(..)`, `Char(..)`, `String(..)` or `Task(..)` and pass here only to fail in
/// a real build.
///
/// Mutation-checked by emptying `opaque_unions` in `basics_interface`: the `Int(..)`
/// case then resolves and `expect_err` panics.
#[test]
fn the_stand_in_interfaces_for_opaque_core_types_reject_a_constructor_entry() {
    use zelkova_compiler::PhaseError;

    let interfaces: HashMap<_, _> = vec![
        basics_interface(),
        char_interface(),
        string_interface(),
        task_interface(),
    ]
    .into_iter()
    .collect();

    for (module, entry) in [
        ("Basics", "Int(..)"),
        ("Basics", "Float(..)"),
        ("Char", "Char(..)"),
        ("String", "String(..)"),
        ("Task", "Task(..)"),
    ] {
        let source = format!(
            "module Main exposing ()\nimport {} exposing ({})\n",
            module, entry
        );
        let errors = canonicalize_with_interfaces(&source, &interfaces)
            .expect_err(&format!("`{}` should not resolve", entry));
        assert_eq!(errors.len(), 1, "{}: got {:?}", entry, errors);
        assert_eq!(
            errors[0].message(),
            format!(
                "`{}` exposes the type `{}` but not its constructors",
                module,
                entry.trim_end_matches("(..)")
            ),
            "{}",
            entry
        );
    }

    // `Task` exposes `Failure` with its constructors, so that entry still resolves.
    let source = "module Main exposing ()\nimport Task exposing (Failure(..))\n";
    canonicalize_with_interfaces(source, &interfaces)
        .expect("`Failure(..)` is exposed with its constructors");
}

// ── A declaration that fails canonicalization costs only itself ─────────────

/// The names `values` holds, sorted.
fn sorted_value_names(module: &canonical::Module) -> Vec<&str> {
    let mut names: Vec<&str> = module.values.keys().map(|name| name.as_str()).collect();
    names.sort();
    names
}

/// `TOOL-9`'s reproduction of `BUG-34`: `Pair`'s tuple variant is the one error, and
/// `Size`, declared beside it, keeps its constructor, so `small` still canonicalizes.
///
/// Mutation-checked by putting `HashMap::new()` back for what `do_types` returns in
/// `canonicalize`: `types` comes back empty, `Small` is not found, and the error count
/// goes red.
#[test]
fn a_type_that_fails_does_not_cost_its_sibling_its_constructors() {
    let source = indoc::indoc! {r#"
        module Example exposing (Size, Pair, small)

        type Size
          = Small

        type Pair
          = (Size, Size)

        small : Size
        small = Small
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::new());

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::InvalidVariant(
                canonical::InvalidVariantKind::Tuple,
                _
            )]
        ),
        "got {:?}",
        errors
    );
    assert!(module.types.contains_key(&"Size".into()));
    assert!(!module.types.contains_key(&"Pair".into()));
    assert_eq!(sorted_value_names(&module), vec!["small"]);
    assert!(module.broken.is_empty(), "got {:?}", module.broken);
}

/// `BUG-34`'s first case: a mistyped variant beside a sound sibling `type`, both
/// exposed, reports the variant and nothing about either export.
///
/// Mutation-checked by deleting the loop that registers every type name with
/// `insert_declared_type` before `do_types` runs: `do_exports` then finds no `Pair`,
/// and an `ExportNotFound` turns the error count red.
#[test]
fn a_mistyped_variant_reports_only_itself() {
    let source = indoc::indoc! {r#"
        module Example exposing (Size, Pair)

        type Size
          = Small

        type Pair
          = (Size, Size)
    "#};

    let errors = canonicalize_standalone(source).expect_err("a tuple is not a variant");

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::InvalidVariant(
                canonical::InvalidVariantKind::Tuple,
                _
            )]
        ),
        "got {:?}",
        errors
    );
}

/// `BUG-34`'s second case: an imported type applied at the wrong arity inside a
/// variant reports the arity and nothing about the export of the type it is in.
///
/// Mutation-checked the same way as [`a_mistyped_variant_reports_only_itself`]: with
/// the `insert_declared_type` loop deleted, `B` is not found as an export and the error
/// count goes red.
#[test]
fn a_variant_at_the_wrong_arity_reports_only_the_arity() {
    let source = indoc::indoc! {r#"
        module Example exposing (B)

        import Maybe exposing (Maybe)

        type B
          = MkB Maybe
    "#};

    let errors = canonicalize_with_interfaces(source, &HashMap::from([maybe_interface()]))
        .expect_err("`Maybe` takes one argument");

    assert!(
        matches!(errors.as_slice(), [canonical::Error::TypeArityMismatch(..)]),
        "got {:?}",
        errors
    );
}

/// A function whose body uses an operator nothing declares is broken, with the
/// annotation it was written with, and its caller still canonicalizes.
///
/// Mutation-checked by recording a broken declaration whose annotation canonicalized
/// with `tpe: None` (the `(Annotation::Canonical(tpe), Err(body_error))` arm of
/// `do_values`): the `tpe` assertion goes red.
#[test]
fn a_body_that_fails_is_broken_and_keeps_its_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f : Int -> Int
        f x = x <+> 1

        g : Int
        g = f 1
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariableNotFound(..)]),
        "got {:?}",
        errors
    );
    assert_eq!(sorted_value_names(&module), vec!["g"]);

    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "f");
            assert_eq!(
                broken.tpe,
                Some(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t())))
            );

            let annotation = "f : Int -> Int";
            let start = source.find(annotation).expect("source annotates `f`");
            assert_eq!(
                broken.annotation_span.to_range(),
                Some(start..start + annotation.len())
            );
        }
        other => panic!("expected `f` alone to be broken, got {:?}", other),
    }
}

/// An annotation that fails costs the declaration its type, and its error is the only
/// one when the body is sound.
///
/// Pins the `(Annotation::Failed(..), Ok(..))` arm of `do_values`. Mutation-checked by
/// making that arm record the declaration as a `Value::Value`: `broken` comes back
/// empty and the assertion on it goes red.
#[test]
fn an_annotation_that_fails_is_broken_with_no_type() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Nope -> Int
        f x = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::TypeNotFound(..)]),
        "got {:?}",
        errors
    );
    assert!(module.values.is_empty(), "got {:?}", module.values);
    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "f");
            assert_eq!(broken.tpe, None);
            assert!(broken.annotation_span.to_range().is_none());
        }
        other => panic!("expected `f` alone to be broken, got {:?}", other),
    }
}

/// An annotation that fails does not hide a body that fails: both are reported, the
/// annotation's first.
///
/// Mutation-checked by dropping the body's error from the
/// `(Annotation::Failed(..), body)` arm of `do_values`: the `VariableNotFound` goes
/// missing and the assertion goes red.
#[test]
fn an_annotation_and_a_body_that_fail_are_both_reported() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : Nope -> Int
        f x = x <+> 1
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::TypeNotFound(..),
                canonical::Error::VariableNotFound(..)
            ]
        ),
        "got {:?}",
        errors
    );
    assert_eq!(
        module
            .broken
            .iter()
            .map(|broken| (broken.name.as_str(), broken.tpe.is_some()))
            .collect::<Vec<_>>(),
        vec![("f", false)]
    );
}

/// An `exposing` entry that names nothing costs the module that entry and nothing
/// else: the interface exposes `ok`, and still does not expose the unexposed `hidden`.
///
/// Mutation-checked by answering `Exports::Everything` from `do_exports` whenever it
/// has errors, as it did while a module with errors was thrown away: `hidden` reaches
/// the interface and the assertion goes red.
#[test]
fn an_export_that_fails_exposes_only_the_entries_that_resolved() {
    let source = indoc::indoc! {r#"
        module A exposing (ok, missing)

        ok : Int
        ok = 1

        hidden : Int
        hidden = 2
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ExportNotFound(name, canonical::ExportType::Value, _, _)]
                if name.as_str() == "missing"
        ),
        "got {:?}",
        errors
    );

    let interface = module.to_interface(None);
    let mut exposed: Vec<&str> = interface.values.keys().map(|name| name.as_str()).collect();
    exposed.sort();
    assert_eq!(exposed, vec!["ok"]);
}

/// A broken declaration whose annotation canonicalized reaches the interface by that
/// annotation: as a value when the header exposes it by name, and as an exposed
/// operator's backing function otherwise. Neither has parameters to count, since a broken
/// declaration's are unknown, so each is published with arity 0
/// ([`canonical::ValueSignature::arity`]).
///
/// Mutation-checked three times, each going red: leaving `self.broken` out of `values` in
/// `to_interface` drops `f`, reading only `self.values` in `declared_type` drops
/// `add` from `infix_functions`, and publishing a broken declaration with arity 1 breaks
/// the two arity assertions.
#[test]
fn a_broken_declaration_reaches_the_interface_by_its_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, (|+|))

        infix left 6 (|+|) = add

        f : Int -> Int
        f x = x <+> 1

        add : Int -> Int -> Int
        add a b = a <+> b
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));
    assert_eq!(errors.len(), 2, "got {:?}", errors);

    let interface = module.to_interface(None);
    let int_to_int = canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()));

    assert_eq!(
        interface
            .values
            .get(&"f".into())
            .map(|signature| &signature.tpe),
        Some(&int_to_int)
    );
    assert_eq!(
        interface
            .infix_functions
            .get(&"add".into())
            .map(|signature| &signature.tpe),
        Some(&canonical::Type::Arrow(
            Box::new(int_t()),
            Box::new(int_to_int.clone())
        ))
    );
    assert_eq!(interface.values[&"f".into()].arity, 0);
    assert_eq!(interface.infix_functions[&"add".into()].arity, 0);
}

/// A facade signature whose type canonicalized and which a later check rejects is
/// broken with that type, and the facade's sound signatures still canonicalize.
///
/// Mutation-checked by recording a signature `check_facade_signature` rejected with
/// `tpe: None`: the `tpe` assertion goes red.
#[test]
fn a_rejected_facade_signature_is_broken_and_keeps_its_type() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (now, inc)

        now : Int

        unsafe inc : Int -> Int
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &effect_interfaces());

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::FacadeResultNotEffect(name, _)] if name.as_str() == "now"
        ),
        "got {:?}",
        errors
    );
    assert_eq!(sorted_value_names(&module), vec!["inc"]);
    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "now");
            assert_eq!(broken.tpe, Some(int_t()));
        }
        other => panic!("expected `now` alone to be broken, got {:?}", other),
    }
}

/// A facade signature that has a binding is rejected for the binding, and the
/// signature's own error is reported beside it: a type that does not resolve, or no
/// signature at all.
///
/// Mutation-checked by restoring `tpe.and_then(Result::ok)` in the facade's binding
/// check, which reports `FacadeBindingDeclared` alone, or by dropping the
/// `NoTypeInBinding` of a missing signature: the error list goes red either way.
#[test]
fn a_facade_signature_with_a_binding_still_reports_its_own_error() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (one, two, three)

        one : Nope
        one x = x

        two x = x

        unsafe three : Int -> Int
        three x = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &effect_interfaces());

    // The declarations are not canonicalized in a fixed order, so the errors are counted
    // by kind.
    let count = |is: fn(&canonical::Error) -> bool| errors.iter().filter(|e| is(e)).count();
    assert_eq!(errors.len(), 5, "got {:?}", errors);
    assert_eq!(
        count(|e| matches!(e, canonical::Error::TypeNotFound(..))),
        1,
        "got {:?}",
        errors
    );
    assert_eq!(
        count(|e| matches!(e, canonical::Error::NoTypeInBinding(two, _) if two.as_str() == "two")),
        1,
        "got {:?}",
        errors
    );
    assert_eq!(
        count(|e| matches!(e, canonical::Error::FacadeBindingDeclared(..))),
        3,
        "got {:?}",
        errors
    );
    assert!(module.values.is_empty(), "got {:?}", module.values);

    let broken: Vec<(&str, bool)> = module
        .broken
        .iter()
        .map(|b| (b.name.as_str(), b.tpe.is_some()))
        .collect();
    assert_eq!(
        broken,
        vec![("one", false), ("three", true), ("two", false)]
    );
}

/// An exposed declaration that is broken and was written with no annotation is
/// reported as `ExportedValueNotAnnotated`, as an unannotated declaration that
/// canonicalized is, for an explicit entry and under `exposing (..)` alike. One that was
/// written with an annotation, sound or not, is not: its annotation's own error stands.
///
/// Mutation-checked by emptying `unannotated_broken` where `canonicalize` builds it, by
/// dropping its use in `do_exports`'s `Lower` arm, and by dropping it from the `Open` arm:
/// each turns an assertion on the unannotated names red.
#[test]
fn an_exposed_broken_declaration_with_no_annotation_is_not_annotated() {
    let explicit = indoc::indoc! {r#"
        module Test exposing (f, g, h, k)

        f x = x <+> 1

        g : Int -> Int
        g x = x <+> 1

        h : Nope
        h = 1

        k : Int
        k = 1
    "#};

    let unannotated = |errors: &[canonical::Error]| -> Vec<String> {
        errors
            .iter()
            .filter_map(|e| match e {
                canonical::Error::ExportedValueNotAnnotated(name, _, _) => {
                    Some(name.as_str().to_string())
                }
                _ => None,
            })
            .collect()
    };

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(explicit, &HashMap::from([basics_interface()]));

    assert_eq!(
        module
            .broken
            .iter()
            .map(|b| b.name.as_str())
            .collect::<Vec<_>>(),
        vec!["f", "g", "h"]
    );
    assert_eq!(unannotated(&errors), vec!["f"], "got {:?}", errors);
    // `f` and `g`'s operator, `h`'s type, and `f`'s annotation.
    assert_eq!(errors.len(), 4, "got {:?}", errors);

    let open = explicit.replace("exposing (f, g, h, k)", "exposing (..)");
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(&open, &HashMap::from([basics_interface()]));
    assert_eq!(unannotated(&errors), vec!["f"], "got {:?}", errors);
}

// ── TOOL-10: an incomplete scope drops the not-found errors that restate a failure ──

/// An empty interface for a module `Lib`, with the given `incomplete` flag: nothing
/// in it, so every name an importer asks of it is missing.
fn lib_interface(incomplete: bool) -> HashMap<zelkova_compiler::name::Name, Interface> {
    let interface = Interface {
        module_name: zelkova_compiler::ModuleName::new(test_package(), "Lib".into()),
        values: HashMap::new(),
        unions: HashMap::new(),
        opaque_declarations: Default::default(),
        uncrossable_unions: Default::default(),
        aliases: Default::default(),
        opaque_unions: Default::default(),
        infixes: HashMap::new(),
        infix_functions: HashMap::new(),
        derivation_values: HashMap::new(),
        derivation_classes: HashMap::new(),
        derivation_imports: Default::default(),
        superclasses: HashMap::new(),
        derivable_classes: HashMap::new(),
        classes: HashMap::new(),
        instances: Vec::new(),
        file: None,
        incomplete,
    };

    HashMap::from([("Lib".into(), interface)])
}

/// A failed `infix` declaration is one error. The operator it would have named is
/// missing from the module's scope, where it is used, and from its `exposing` list, and
/// neither is reported again.
///
/// Mutation-checked by not setting the flag after `do_infixes` in
/// `canonicalize_recovering`: `VariableNotFound` for the use and `ExportNotFound` for the
/// header entry come back.
#[test]
fn a_failed_infix_is_reported_once_and_not_again_by_its_use_and_its_export() {
    let source = indoc::indoc! {r#"
        module A exposing ((<+>), use)

        infix left 6 (<+>) = nope

        use : Int
        use = 1 <+> 2
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::InfixReferenceInvalidValue(..)]
        ),
        "got {:?}",
        errors
    );
    assert!(module.incomplete);
}

/// A failed `type` declaration is one error. Its constructor, used below, is missing
/// from the scope and is not reported as a missing variant.
///
/// Mutation-checked by not setting the flag after `do_types` in
/// `canonicalize_recovering`: `VariantNotFound` for `MkT` comes back.
#[test]
fn a_failed_type_is_reported_once_and_not_again_by_its_constructor() {
    let source = indoc::indoc! {r#"
        module A exposing (k)

        type T = MkT | (T, T)

        k : T
        k = MkT
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::InvalidVariant(..)]),
        "got {:?}",
        errors
    );
    assert!(module.incomplete);
}

/// A `module foreign` facade that declares a type is one error. The type is never
/// registered, so the signature that names it is not reported as a missing type, and the
/// module, with the interface its importers read, is incomplete.
///
/// Mutation-checked by dropping the `set_incomplete` call in the facade branch of
/// `canonicalize_recovering`: `TypeNotFound` for `T` comes back and `incomplete` is false.
#[test]
fn a_facade_declared_type_is_reported_once_and_not_again_by_its_signature() {
    let source = indoc::indoc! {r#"
        module foreign F exposing (f)

        type T = MkT

        f : T -> ()
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::TypeDeclared(..)]),
        "got {:?}",
        errors
    );
    assert!(module.incomplete);
    assert!(module.to_interface(None).incomplete);
}

/// A facade that declares an operator is one error, and the module is incomplete: the
/// operator is not registered, so its entry in `exposing` is not reported missing.
///
/// Mutation-checked by dropping the `set_incomplete` call in the facade branch of
/// `canonicalize_recovering`: `ExportNotFound` for `<+>` comes back.
#[test]
fn a_facade_declared_infix_is_reported_once_and_not_again_by_its_export() {
    let source = indoc::indoc! {r#"
        module foreign F exposing ((<+>), f)

        infix left 6 (<+>) = plus

        unsafe f : Int -> Int
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::InfixDeclared(..)]),
        "got {:?}",
        errors
    );
    assert!(module.incomplete);
}

/// An import that does not resolve is one error and a module is returned. The use of
/// the module's name below is not reported again.
///
/// Mutation-checked by not setting the flag in `new_environment` when an import
/// fails: `ModuleNotImported` for `Nope.y` comes back.
#[test]
fn an_unresolved_import_is_reported_once_and_the_module_is_returned() {
    let source = indoc::indoc! {r#"
        module A exposing (x)

        import Nope

        x : Int
        x = Nope.y
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    match errors.as_slice() {
        [error @ canonical::Error::EnvironmentErrors(inner)] => {
            use zelkova_compiler::PhaseError;

            assert_eq!(inner.len(), 1, "got {:?}", errors);
            assert_eq!(
                error.message(),
                "cannot find a module named `Nope` to import"
            );
        }
        other => panic!("expected one EnvironmentErrors, got {:?}", other),
    }
    assert!(module.incomplete);
}

/// The control for the three above: with nothing failed, a misspelt name in a body is
/// still `VariableNotFound`, and the module is not incomplete.
///
/// Mutation-checked by making `without_restated` ignore its flag (filtering
/// unconditionally): the error is dropped and the assertion goes red.
#[test]
fn a_misspelt_name_in_a_complete_scope_is_still_reported() {
    let source = indoc::indoc! {r#"
        module A exposing (x)

        x : Int
        x = nope
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariableNotFound(..)]),
        "got {:?}",
        errors
    );
    assert!(!module.incomplete);
}

/// The second control: only the five not-found errors are dropped in an incomplete
/// scope. `g` has an annotation and no binding, and is reported beside the import.
///
/// Mutation-checked by widening `without_restated`'s filter to drop every error:
/// `NoBindings` goes with the rest and the assertion goes red.
#[test]
fn an_incomplete_scope_still_reports_what_is_not_a_missing_name() {
    let source = indoc::indoc! {r#"
        module A exposing (g)

        import Nope

        g : Int
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::EnvironmentErrors(..),
                canonical::Error::NoBindings(..)
            ]
        ),
        "got {:?}",
        errors
    );
}

/// An `exposing` entry missing from an interface that is itself missing names is
/// dropped, and the importer is incomplete in turn. Against a complete interface the
/// same entry is `ValueNotFound`.
///
/// Mutation-checked by ignoring `interface.incomplete` in `process_import`'s `Lower`
/// arm: the first assertion goes red with `ValueNotFound`.
#[test]
fn an_import_entry_missing_from_an_incomplete_interface_is_dropped() {
    let source = indoc::indoc! {r#"
        module Main exposing ()

        import Lib exposing (missing)
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &lib_interface(true));
    assert!(errors.is_empty(), "got {:?}", errors);
    assert!(module.incomplete);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &lib_interface(false));
    match errors.as_slice() {
        [error @ canonical::Error::EnvironmentErrors(..)] => {
            use zelkova_compiler::PhaseError;

            assert_eq!(
                error.message(),
                "the imported module does not expose a value named `missing`"
            );
        }
        other => panic!("expected one EnvironmentErrors, got {:?}", other),
    }
    // The failed import is what makes this scope incomplete.
    assert!(module.incomplete);
}

/// The type and operator entries are dropped the same way, and a constructor entry for a
/// type the incomplete interface exposes only opaquely is not: that interface did publish
/// the type, so nothing was left out.
///
/// Mutation-checked by ignoring `interface.incomplete` in the `Public` (`Size(..)`) arm
/// and in the `Operator` arm of `process_import`, each going red on the first
/// assertion; and by dropping `ConstructorsNotExposed` along with them, which turns the
/// second red.
#[test]
fn an_incomplete_interface_drops_missing_types_and_operators_but_not_opaque_constructors() {
    let source = indoc::indoc! {r#"
        module Main exposing ()

        import Lib exposing (Gone(..), Away, (<+>))
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &lib_interface(true));
    assert!(errors.is_empty(), "got {:?}", errors);

    let mut interfaces = opaque_and_clear_lib();
    let lib = interfaces.get_mut(&"Lib".into()).expect("Lib is there");
    lib.incomplete = true;
    let source = indoc::indoc! {r#"
        module Main exposing ()

        import Lib exposing (Opaque(..))
    "#};

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    match errors.as_slice() {
        [error @ canonical::Error::EnvironmentErrors(..)] => {
            use zelkova_compiler::PhaseError;

            assert_eq!(
                error.message(),
                "`Lib` exposes the type `Opaque` but not its constructors"
            );
        }
        other => panic!("expected one EnvironmentErrors, got {:?}", other),
    }
}

/// An annotation that does not canonicalize is the one failure that leaves a name out
/// of the interface while the module's own scope is whole: the module is incomplete
/// though nothing else is wrong with it.
///
/// Mutation-checked by dropping the `annotation_failed` half of `Module::incomplete`:
/// the second assertion goes red.
#[test]
fn a_failed_annotation_makes_the_module_incomplete() {
    let source = indoc::indoc! {r#"
        module A exposing (f)

        f : Nope -> Int
        f x = 1
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::TypeNotFound(..)]),
        "got {:?}",
        errors
    );
    assert!(module.incomplete);
    assert!(module.to_interface(None).incomplete);
}

// ── TOOL-11: a declaration that failed to parse ─────────────────────────────

/// Parse `source` with `parser::parse_recovering`, which keeps the module beside its
/// syntax errors, and canonicalize it against `interfaces`. The syntax errors themselves
/// are the parser's to report and are not looked at here.
fn canonicalize_partly_parsed(
    source: &str,
    interfaces: &HashMap<zelkova_compiler::name::Name, Interface>,
) -> canonical::Canonicalized {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::parser;

    let file = SimpleFile::new("Test.zel".to_string(), source.to_string());
    let parsed = parser::parse_recovering(&file);
    assert!(
        !parsed.failures.is_empty(),
        "the source is meant to hold a syntax error"
    );
    let module = parsed.module.expect("the header parses");
    canonical::canonicalize_recovering(&test_package(), interfaces, &module)
}

/// A function whose binding failed to parse is broken with the annotation that did, no
/// error is reported for it, and a caller of it is a value: the syntax error is what says
/// what is wrong.
///
/// Mutation-checked by removing the test on the failed chunk's name from `do_values`:
/// `f` is then read as an annotation with no binding and `NoBindings` is reported.
#[test]
fn a_function_whose_binding_failed_to_parse_is_broken_with_its_annotation() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f : Int -> Int
        f x = = x

        g : Int
        g = f 1
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert_eq!(sorted_value_names(&module), vec!["g"]);
    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "f");
            assert_eq!(
                broken.tpe,
                Some(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t())))
            );
        }
        other => panic!("expected `f` alone to be broken, got {:?}", other),
    }
    assert!(!module.incomplete);
}

/// A value with no annotation whose only declaration failed to parse is still a name in
/// scope, so a reference to it resolves and nothing is reported; it is broken with no
/// type, and since its annotation could have been the chunk that failed, the module is
/// incomplete.
///
/// Mutation-checked twice, each going red: not registering a failed chunk's name with
/// `insert_top_level_value` reports `g`'s reference to `h` as `VariableNotFound`, and
/// dropping the failed-chunk half of `annotation_failed` leaves `incomplete` false.
#[test]
fn a_value_that_failed_to_parse_with_no_annotation_makes_the_module_incomplete() {
    let source = indoc::indoc! {r#"
        module Test exposing (g)

        h = = 2

        g : Int
        g = h
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert_eq!(sorted_value_names(&module), vec!["g"]);
    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "h");
            assert_eq!(broken.tpe, None);
            let chunk = source.find("h = = 2").expect("source declares `h`");
            assert!(
                broken.spans.runs().is_empty(),
                "nothing of `h` parsed, so nothing is spanned: {:?}",
                broken.spans
            );
            assert_eq!(
                broken
                    .failed_chunks
                    .iter()
                    .map(|span| span.to_range().map(|range| range.start))
                    .collect::<Vec<_>>(),
                vec![Some(chunk)]
            );
        }
        other => panic!("expected `h` alone to be broken, got {:?}", other),
    }
    assert!(module.incomplete);
}

/// The control for the two tests above: an annotation with no binding in a module with no
/// syntax error is reported as `NoBindings`, because no failed chunk stands behind it.
///
/// Mutation-checked by making `do_values` treat every function as one a failed chunk
/// names (dropping the name test in its `unparsed.get`): `NoBindings` is silenced.
#[test]
fn an_annotation_with_no_binding_and_no_syntax_error_is_still_reported() {
    use codespan_reporting::files::SimpleFile;
    use zelkova_syntax::parser;

    let source = indoc::indoc! {r#"
        module Test exposing (f)

        f : Int
    "#};
    let file = SimpleFile::new("Test.zel".to_string(), source.to_string());
    let parsed = parser::parse_recovering(&file);
    assert!(parsed.failures.is_empty(), "got {:?}", parsed.failures);
    let module = parsed.module.expect("the module parses");

    let canonical::Canonicalized { errors, .. } = canonical::canonicalize_recovering(
        &test_package(),
        &HashMap::from([basics_interface()]),
        &module,
    );

    assert!(
        matches!(errors.as_slice(), [canonical::Error::NoBindings(..)]),
        "got {:?}",
        errors
    );
}

/// A `type` declaration that failed to parse names nothing that can be read off it, so
/// the scope is incomplete: a value naming the type or its constructor is broken, and
/// neither not-found is reported.
///
/// Mutation-checked by not setting the environment's flag for a failed chunk that names
/// nothing: `TypeNotFound` is reported for `k`'s annotation.
#[test]
fn a_type_that_failed_to_parse_makes_the_scope_incomplete() {
    let source = indoc::indoc! {r#"
        module Test exposing (k)

        type U = (

        k : U
        k = MkU
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert!(module.values.is_empty(), "got {:?}", module.values);
    match module.broken.as_slice() {
        [broken] => assert_eq!(broken.name.as_str(), "k"),
        other => panic!("expected `k` alone to be broken, got {:?}", other),
    }
    assert!(module.incomplete);
}

/// An `infix` declaration may name a function whose only declaration failed to parse:
/// the operator is declared and nothing is reported.
///
/// Mutation-checked by making `do_infixes` look only at the parsed functions:
/// `InfixReferenceInvalidValue` is reported for `(<+>)`.
#[test]
fn an_infix_may_name_a_function_that_failed_to_parse() {
    let source = indoc::indoc! {r#"
        module Test exposing ((<+>))

        infix left 6 (<+>) = plus

        plus x y = = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert!(
        module
            .infixes
            .contains_key(&zelkova_compiler::name::Name::from("<+>")),
        "got {:?}",
        module.infixes
    );
}

/// A facade signature that parsed beside a binding chunk of the same name that did not
/// is broken with its type, and nothing is reported for it.
///
/// Mutation-checked by removing the failed-chunk test from the facade branch of
/// `canonicalize_recovering`: `inc` is then a sound signature, a value.
#[test]
fn a_facade_signature_named_by_a_failed_chunk_is_broken_with_its_type() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (inc)

        unsafe inc : Int -> Int

        inc x = = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &effect_interfaces());

    assert!(errors.is_empty(), "got {:?}", errors);
    assert!(module.values.is_empty(), "got {:?}", module.values);
    match module.broken.as_slice() {
        [broken] => {
            assert_eq!(broken.name.as_str(), "inc");
            assert_eq!(
                broken.tpe,
                Some(canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t())))
            );
        }
        other => panic!("expected `inc` alone to be broken, got {:?}", other),
    }
}

/// A function whose annotation is itself the chunk that failed to parse, beside a binding
/// that did, is exposed without `ExportedValueNotAnnotated`: the user did write an
/// annotation, and the syntax error says it is wrong.
///
/// Mutation-checked by removing `&& !unparsed.contains_key(&f.name)` from the
/// `unannotated_broken` filter in `canonicalize_recovering`: `f` is then told to
/// `do_exports` as an unannotated declaration and `ExportedValueNotAnnotated` is reported.
#[test]
fn an_exposed_function_whose_annotation_failed_to_parse_is_not_reported_unannotated() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)

        f : Int ->

        f x = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert!(
        module
            .broken
            .iter()
            .any(|broken| broken.name.as_str() == "f"),
        "got {:?}",
        module.broken
    );
}

/// A function the parser kept an annotation of and a failed chunk also names is broken
/// with two spans, each where it was written: `spans` is the annotation alone, and the
/// failed binding is in `failed_chunks`. They are not merged, since the smallest span
/// covering both encloses `g`, which stands between them.
///
/// Mutation-checked by adding the chunks to `spans` in `Module::from_declarations`, as
/// pieces of the function they name: `spans` then holds the failed binding too, and the
/// assertion that it is the annotation alone goes red.
#[test]
fn a_function_named_by_a_failed_chunk_keeps_its_annotation_and_the_chunk_apart() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f : Int -> Int

        g : Int
        g = 1

        f x = = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    let [broken] = module.broken.as_slice() else {
        panic!("expected `f` alone to be broken, got {:?}", module.broken);
    };
    assert_eq!(broken.name.as_str(), "f");

    let annotation = "f : Int -> Int";
    let annotation_start = source.find(annotation).expect("source annotates `f`");
    let annotation_range = annotation_start..annotation_start + annotation.len();
    assert_eq!(ranges(&broken.spans), vec![annotation_range.clone()]);
    assert_eq!(broken.annotation_span.to_range(), Some(annotation_range));

    let binding = source.find("f x = = x").expect("source binds `f`");
    let [chunk] = broken.failed_chunks.as_slice() else {
        panic!("expected one failed chunk, got {:?}", broken.failed_chunks);
    };
    let chunk = chunk.to_range().expect("the chunk is spanned");
    assert_eq!(chunk.start, binding);
    assert!(
        chunk.end >= binding + "f x = = x".len(),
        "the chunk ends at {}, before the failed binding does",
        chunk.end
    );

    // `g`'s declaration lies inside neither of them.
    let g = source.find("g : Int").expect("source declares `g`")
        ..source.find("g = 1").expect("source binds `g`") + "g = 1".len();
    for span in ranges(&broken.spans).into_iter().chain([chunk]) {
        assert!(
            span.end <= g.start || span.start >= g.end,
            "{:?} overlaps `g`, at {:?}",
            span,
            g
        );
    }
}

/// The byte range of each run of `spans`, in order.
fn ranges(spans: &DeclarationSpans) -> Vec<std::ops::Range<usize>> {
    spans.runs().iter().map(|run| run.to_range()).collect()
}

/// `TOOL-15`: an annotation and a binding that parsed, with another declaration between
/// them, are two spans of the declaration a failed chunk also names, and the declaration
/// between them is inside neither, nor inside the failed chunk.
///
/// Mutation-checked by having `DeclarationSpans::gather` extend the last run with every
/// piece: `f` then has one span, which covers `g`.
#[test]
fn an_annotation_and_a_binding_written_apart_are_two_spans() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f : Int -> Int

        g : Int
        g = 1

        f x = x

        f x = = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    let [broken] = module.broken.as_slice() else {
        panic!("expected `f` alone to be broken, got {:?}", module.broken);
    };
    assert_eq!(broken.name.as_str(), "f");
    assert_eq!(
        ranges(&broken.spans),
        vec![
            range_of(source, "f : Int -> Int"),
            range_of(source, "f x = x")
        ]
    );

    let g = range_of(source, "g : Int\ng = 1");
    let chunks = broken.failed_chunks.iter().filter_map(|c| c.to_range());
    for span in ranges(&broken.spans).into_iter().chain(chunks) {
        assert!(
            span.end <= g.start || span.start >= g.end,
            "{:?} overlaps `g`, at {:?}",
            span,
            g
        );
    }
}

/// `TOOL-15`: with no chunk that failed to parse, a declaration broken because its clauses
/// stand apart has a span for each stretch it is written in. The clauses of one stretch,
/// with their comments and blank lines, are one span, and so is a declaration written whole.
/// An exposed one with no annotation is reported with the caret in the first stretch, not
/// across the declarations between.
///
/// Mutation-checked twice: having `DeclarationSpans::gather` extend the last run with every
/// piece leaves `f` one span, and having it start a run for every piece splits the first
/// stretch in two.
#[test]
fn clauses_written_apart_are_a_span_for_each_stretch() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f 0 = 1

        -- a comment

        f 1 = 2

        g : Int
        g = 1

        f x = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    let first = range_of(source, "f 0 = 1\n\n-- a comment\n\nf 1 = 2");
    let mut declared = Vec::new();
    for error in &errors {
        match error {
            canonical::Error::ClauseStandsApart(name, ..) => assert_eq!(name.as_str(), "f"),
            canonical::Error::ExportedValueNotAnnotated(_, _, at) => declared.push(at.to_range()),
            other => panic!("unexpected {:?}", other),
        }
    }
    assert_eq!(errors.len(), 2, "got {:?}", errors);
    assert_eq!(declared, vec![Some(first.clone())]);

    let [broken] = module.broken.as_slice() else {
        panic!("expected `f` alone to be broken, got {:?}", module.broken);
    };
    assert_eq!(
        ranges(&broken.spans),
        vec![first, range_of(source, "f x = x")]
    );
    assert_eq!(
        ranges(module.values[&"g".into()].spans()),
        vec![range_of(source, "g : Int\ng = 1")]
    );
}

/// `TOOL-15`: a chunk that failed to parse between two clauses leaves the declaration
/// sound, and is inside neither of its two spans.
///
/// Mutation-checked by passing `DeclarationSpans::gather` no failed chunk in
/// `Module::from_declarations`: `f` then has one span, which covers the chunk.
#[test]
fn a_failed_chunk_between_two_clauses_is_in_no_span_of_theirs() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)

        f : Int -> Int
        f 0 = 1

        g = = 1

        f x = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    assert_eq!(
        ranges(module.values[&"f".into()].spans()),
        vec![
            range_of(source, "f : Int -> Int\nf 0 = 1"),
            range_of(source, "f x = x")
        ]
    );
}

/// `TOOL-15`: an annotation of a `let` that stands apart from its binding is a span of its
/// own, and an error about the binding points at the binding, not across what is between
/// them. The `let` annotates `x` twice, so its placement is not judged, and the binding
/// gets an error of its own beside the `LetNameRepeated` about the second annotation.
///
/// Mutation-checked twice: having `DeclarationSpans::gather` extend the last run with every
/// piece draws both carets over `y`, and reading `spans.first()` in `let_value` and in
/// `Value::span` draws them under the annotation.
#[test]
fn a_let_annotation_written_apart_is_a_span_of_its_own() {
    let cases = [
        ("x = y x", "SelfDependency"),
        ("x a b = a", "BindingPatternsInvalidLen"),
    ];
    for (binding, expected) in cases {
        let source = indoc::formatdoc! {r#"
            module Test exposing (f)

            f : Int -> Int
            f n =
              let
                x : Int
                y a = a
                x : Int
                {binding}
              in
              n
        "#};

        let canonical::Canonicalized { errors, .. } =
            canonicalize_recovering_with_interfaces(&source, &HashMap::from([basics_interface()]));

        let at = match errors.as_slice() {
            [canonical::Error::Many(errors)] => errors.as_slice(),
            errors => errors,
        };
        let at = match at {
            [
                canonical::Error::LetNameRepeated(..),
                canonical::Error::SelfDependency(members),
            ] if expected == "SelfDependency" => {
                assert_eq!(members.len(), 1, "got {:?}", members);
                members[0].span
            }
            [
                canonical::Error::LetNameRepeated(..),
                canonical::Error::BindingPatternsInvalidLen(at),
            ] if expected == "BindingPatternsInvalidLen" => *at,
            other => panic!("expected {}, got {:?}", expected, other),
        };
        assert_eq!(at.to_range(), Some(range_of(&source, binding)));
    }
}

/// Two failed chunks naming one value are kept as two spans, in source order, and the
/// declaration between them is inside neither. A declaration none of which parsed has
/// no span of its own.
///
/// Mutation-checked by merging each chunk into the one before it in `unparsed_values`
/// (the pre-fix `span.merge(chunk)`): the declaration has one span covering `g`, and the
/// assertion on the number of chunks goes red.
#[test]
fn two_failed_chunks_naming_one_value_are_kept_apart() {
    let source = indoc::indoc! {r#"
        module Test exposing (f, g)

        f = = 1

        g : Int
        g = 1

        f = = 2
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    assert!(errors.is_empty(), "got {:?}", errors);
    let [broken] = module.broken.as_slice() else {
        panic!("expected `f` alone to be broken, got {:?}", module.broken);
    };
    assert!(broken.spans.runs().is_empty(), "got {:?}", broken.spans);

    let first = source
        .find("f = = 1")
        .expect("source holds the first chunk");
    let second = source
        .find("f = = 2")
        .expect("source holds the second chunk");
    let g_start = source.find("g : Int").expect("source declares `g`");
    let g_end = source.find("g = 1").expect("source binds `g`") + "g = 1".len();

    let chunks: Vec<_> = broken
        .failed_chunks
        .iter()
        .map(|span| span.to_range().expect("each chunk is spanned"))
        .collect();
    assert_eq!(chunks.len(), 2, "got {:?}", chunks);
    assert_eq!(chunks[0].start, first);
    assert_eq!(chunks[1].start, second);
    for chunk in &chunks {
        assert!(
            chunk.end <= g_start || chunk.start >= g_end,
            "{:?} overlaps `g`, at {}..{}",
            chunk,
            g_start,
            g_end
        );
    }
}

/// A facade function named by a failed chunk is still checked against the rules of a
/// facade signature: an annotation that parsed and breaks one is reported beside the
/// syntax error, as it is for any other facade.
///
/// Mutation-checked by replacing `check_signature(function, &tpe).err()` in the
/// failed-chunk branch of the facade loop with `None`: the error is silenced and the
/// assertion goes red.
#[test]
fn a_facade_signature_named_by_a_failed_chunk_still_reports_its_own_errors() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing (id)

        unsafe id : a -> a

        id x = = x
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_partly_parsed(source, &effect_interfaces());

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::FacadeTypeNotAdmitted(..)]
        ),
        "got {:?}",
        errors
    );
    assert!(module.values.is_empty(), "got {:?}", module.values);
    assert!(
        module
            .broken
            .iter()
            .any(|broken| broken.name.as_str() == "id"),
        "got {:?}",
        module.broken
    );
}

// ── TOOL-12: an unresolved name inside a sound body is a hole ───────────────

/// The body of `name`, a value `module` holds, or a panic listing what it holds instead.
fn body_of<'m>(module: &'m canonical::Module, name: &str) -> &'m canonical::Expression {
    match module.values.get(&name.into()) {
        Some(canonical::Value::Value { body, .. })
        | Some(canonical::Value::TypedValue { body, .. }) => body,
        None => panic!(
            "expected `{}` to be a value, got values {:?} and broken {:?}",
            name,
            sorted_value_names(module),
            module.broken
        ),
    }
}

/// A value that does not resolve is a hole, and its declaration is kept: `g` is reported
/// once, is a value and not broken, and its body is the application of `f` to a hole
/// written where `nope` is.
///
/// Mutation-checked by returning the `VariableNotFound` from `Expression::from_parser`'s
/// `Variable` arm instead of pushing it: `g` is then broken and the assertion on
/// `broken` goes red.
#[test]
fn an_unresolved_value_in_a_sound_body_is_a_hole() {
    let source = indoc::indoc! {r#"
        module Test exposing (g)

        f : Int -> Int
        f x = x

        g : Int
        g = f nope
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariableNotFound(..)]),
        "got {:?}",
        errors
    );
    assert!(module.broken.is_empty(), "got {:?}", module.broken);

    match &body_of(&module, "g").kind {
        canonical::ExpressionKind::Apply(_, argument, _) => {
            assert!(
                matches!(argument.kind, canonical::ExpressionKind::Hole),
                "got {:?}",
                argument
            );
            assert_eq!(argument.span.to_range(), Some(range_of(source, "nope")));
        }
        other => panic!("expected `g` to apply `f`, got {:?}", other),
    }
}

/// A constructor that does not resolve, written as an expression, is a hole too.
///
/// Mutation-checked by returning the `VariantNotFound` from `Expression::from_parser`'s
/// `TypeConstructor` arm instead of pushing it: `g` has no body to read and the test
/// panics.
#[test]
fn an_unresolved_constructor_in_a_sound_body_is_a_hole() {
    let source = indoc::indoc! {r#"
        module Test exposing (g)

        g : Int
        g = Nope
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariantNotFound(..)]),
        "got {:?}",
        errors
    );
    let body = body_of(&module, "g");
    assert!(
        matches!(body.kind, canonical::ExpressionKind::Hole),
        "got {:?}",
        body
    );
    assert_eq!(body.span.to_range(), Some(range_of(source, "Nope")));
}

/// A constructor pattern that does not resolve is a hole holding its arguments, and the
/// names they bind are in scope in the branch: `y` is not reported.
///
/// Mutation-checked by not exposing a pattern hole's arguments in
/// `ScopedEnvironment::expose_pattern`: `y` is then a second missing name, and the
/// assertion on the errors goes red.
#[test]
fn an_unresolved_constructor_pattern_binds_its_arguments() {
    let source = indoc::indoc! {r#"
        module Test exposing (h)

        h : Int -> Int
        h x =
          case x of
            Nope y -> y
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariantNotFound(..)]),
        "got {:?}",
        errors
    );

    match &body_of(&module, "h").kind {
        canonical::ExpressionKind::Case(_, branches) => match branches.as_slice() {
            [branch] => {
                match &branch.pattern.kind {
                    canonical::PatternKind::Hole(args) => assert!(
                        matches!(args.as_slice(), [arg] if matches!(&arg.kind, canonical::PatternKind::Variable(y) if y.as_str() == "y")),
                        "got {:?}",
                        args
                    ),
                    other => panic!("expected a pattern hole, got {:?}", other),
                }
                assert_eq!(
                    branch.pattern.span.to_range(),
                    Some(range_of(source, "Nope y"))
                );
                assert!(
                    matches!(&branch.expression.kind, canonical::ExpressionKind::VarLocal(y) if y.as_str() == "y"),
                    "got {:?}",
                    branch.expression
                );
            }
            other => panic!("expected one branch, got {:?}", other),
        },
        other => panic!("expected `h` to be a `case`, got {:?}", other),
    }
}

/// The control for the three above: an operator that does not resolve is no hole. It
/// leaves its infix chain with nothing to associate by, so the declaration is broken as
/// before.
///
/// Mutation-checked by answering an operator `resolve_infix_operator` cannot resolve with
/// a hole standing for the whole chain, in the `InfixChain` arm of
/// `Expression::from_parser`: `g` is then a value and the assertion on `values` goes
/// red.
#[test]
fn an_unresolved_operator_still_breaks_its_declaration() {
    let source = indoc::indoc! {r#"
        module Test exposing (g)

        g : Int
        g = 1 <+> 2
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariableNotFound(..)]),
        "got {:?}",
        errors
    );
    assert!(module.values.is_empty(), "got {:?}", module.values);
    assert_eq!(
        module
            .broken
            .iter()
            .map(|broken| broken.name.as_str())
            .collect::<Vec<_>>(),
        vec!["g"]
    );
}

/// In a scope an unresolved import made incomplete, a hole's error is dropped like any
/// other missing name's, and the declaration is still kept: the import's error is the
/// only one, and `g` holds a hole where `Nope.y` is.
///
/// Mutation-checked by extending `canonicalize_recovering`'s errors with `do_values`'
/// unfiltered, skipping `without_restated`: the `ModuleNotImported` for `Nope.y` comes
/// back and the assertion on the errors goes red.
#[test]
fn a_hole_in_an_incomplete_scope_drops_its_error_and_keeps_its_declaration() {
    let source = indoc::indoc! {r#"
        module Test exposing (g)

        import Nope

        f : Int -> Int
        f x = x

        g : Int
        g = f Nope.y
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &HashMap::from([basics_interface()]));

    assert!(
        matches!(errors.as_slice(), [canonical::Error::EnvironmentErrors(..)]),
        "got {:?}",
        errors
    );
    assert!(module.broken.is_empty(), "got {:?}", module.broken);
    assert!(module.incomplete);

    match &body_of(&module, "g").kind {
        canonical::ExpressionKind::Apply(_, argument, _) => {
            assert!(
                matches!(argument.kind, canonical::ExpressionKind::Hole),
                "got {:?}",
                argument
            );
            assert_eq!(argument.span.to_range(), Some(range_of(source, "Nope.y")));
        }
        other => panic!("expected `g` to apply `f`, got {:?}", other),
    }
}

// ── Records ──────────────────────────────────────────────────────────────────
//
// `docs/spec/records.md`: a record type is a set of fields, so its canonical form is
// order-independent; a record and an update keep the order their fields were written
// in, since each is a subexpression evaluated in that order; and a label given twice in
// any of the three is an error, under the repeat.

/// The annotation `name` was declared with.
fn annotation_of<'m>(module: &'m canonical::Module, name: &str) -> &'m canonical::Type {
    match module.values.get(&name.into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => tpe,
        other => panic!("expected `{}` to be annotated, got {:?}", name, other),
    }
}

/// `{ label : tpe, … }`, built the way canonicalization builds one.
fn record_t(fields: Vec<(&str, canonical::Type)>) -> canonical::Type {
    canonical::Type::Record(
        fields
            .into_iter()
            .map(|(label, tpe)| (label.into(), tpe))
            .collect(),
    )
}

/// The labels of a canonical record's or update's fields, in their order.
fn labels_of(fields: &[canonical::Field]) -> Vec<&str> {
    fields.iter().map(|field| field.label.as_str()).collect()
}

/// A record type is a set of fields: two spellings that order the same fields
/// differently canonicalize to one value, and each field's type is resolved as any
/// other type is.
///
/// Mutation-checked by keying each field in `from_parser_type` by its written position
/// as well as its label (`0low`, `1high`), which makes the map remember the source
/// order: `first` and `second` then differ and the first assertion goes red.
#[test]
fn a_record_type_is_the_same_type_in_any_field_order() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing (first, second)

        first : { low : Int, high : Char } -> Int
        first r = 1

        second : { high : Char, low : Int } -> Int
        second r = 1
    "#})
    .expect("a record type in an annotation canonicalizes");

    assert_eq!(
        annotation_of(&module, "first"),
        annotation_of(&module, "second")
    );
    assert_eq!(
        annotation_of(&module, "first"),
        &canonical::Type::Arrow(
            Box::new(record_t(vec![("high", char_t()), ("low", int_t())])),
            Box::new(int_t()),
        )
    );
}

/// The canonical field set is walked in label order — the order two spellings of one
/// record type agree on — whatever order the source wrote.
///
/// Mutation-checked by the position-keyed map described on the test above: the keys
/// then come back as written.
#[test]
fn a_record_types_fields_are_in_label_order() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing (f)

        f : { b : Int, ab : Int, a : Int } -> Int
        f r = 1
    "#})
    .expect("a record type canonicalizes");

    let canonical::Type::Arrow(record, _) = annotation_of(&module, "f") else {
        panic!(
            "expected a function type, got {:?}",
            annotation_of(&module, "f")
        );
    };
    let canonical::Type::Record(fields) = record.as_ref() else {
        panic!("expected a record type, got {:?}", record);
    };
    assert_eq!(
        fields
            .keys()
            .map(|label| label.as_str())
            .collect::<Vec<_>>(),
        vec!["a", "ab", "b"]
    );
}

/// A field's type that names nothing in scope is reported as any other type is, at its
/// own span.
///
/// Mutation-checked by replacing a field type that fails to canonicalize with `()` in
/// `from_parser_type`: the module then canonicalizes.
#[test]
fn a_record_types_field_resolves_its_type() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)

        f : { a : Missing } -> Int
        f r = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`Missing` is not a type");

    match errors.as_slice() {
        [canonical::Error::TypeNotFound(name, span, _)] => {
            assert_eq!(name.as_str(), "Missing");
            assert_eq!(span.to_range(), Some(range_of(source, "Missing")));
        }
        other => panic!("expected one TypeNotFound, got {:?}", other),
    }
}

/// A record expression keeps its fields in the order they were written — `b` before `a`
/// — because each is a subexpression, evaluated left to right, and the label set is the
/// only order-independent part of it. Each field's value is canonicalized in the scope
/// the record is written in.
///
/// Mutation-checked by sorting the fields by label in `Field::from_parser`: the
/// assertion on the labels then sees `a` first.
#[test]
fn a_record_keeps_the_order_its_fields_were_written_in() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        r x =
          { b = x, a = 2 }
    "#})
    .expect("a record canonicalizes");

    let canonical::ExpressionKind::Record(fields) = &body_of(&module, "r").kind else {
        panic!("expected a record, got {:?}", body_of(&module, "r"));
    };
    assert_eq!(labels_of(fields), vec!["b", "a"]);
    assert_eq!(fields[0].value, c_var_local("x"));
    assert_eq!(fields[1].value, c_int(2));
}

/// An update is the record it updates, canonicalized as any expression is, and its fields
/// in the order they were written.
///
/// Mutation-checked by building the update arm of `Expression::from_parser` from a reversed
/// field list: the label assertion goes red.
#[test]
fn an_update_keeps_its_record_and_the_order_of_its_fields() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        u r =
          { r | taken = 1, expected = 2 }
    "#})
    .expect("an update canonicalizes");

    let canonical::ExpressionKind::Update(record, fields) = &body_of(&module, "u").kind else {
        panic!("expected an update, got {:?}", body_of(&module, "u"));
    };
    assert_eq!(**record, c_var_local("r"));
    assert_eq!(labels_of(fields), vec!["taken", "expected"]);
}

/// The label spans of a repeated-label error: the primary under the repeat, the
/// secondary under the first field to give the label.
fn assert_repeated_at(
    error: &canonical::Error,
    label: &str,
    form: canonical::RecordForm,
    repeat: std::ops::Range<usize>,
    first: std::ops::Range<usize>,
) {
    use zelkova_compiler::PhaseError;

    match error {
        canonical::Error::RepeatedLabel(name, found, repeat_span, first_span) => {
            assert_eq!(name.as_str(), label);
            assert_eq!(*found, form);
            assert_eq!(repeat_span.to_range(), Some(repeat.clone()));
            assert_eq!(first_span.to_range(), Some(first.clone()));
        }
        other => panic!("expected RepeatedLabel, got {:?}", other),
    }

    let labels = error.labels();
    assert_eq!(labels.len(), 2, "expected two labels, got {:?}", labels);
    assert!(labels[0].primary, "the repeat carries the primary label");
    assert_eq!(
        labels[0].span.to_range(),
        repeat,
        "the caret under the repeat"
    );
    assert!(
        !labels[1].primary,
        "the first field carries a secondary label"
    );
    assert_eq!(
        labels[1].span.to_range(),
        first,
        "the label under the first"
    );
}

/// The byte range of the `nth` occurrence (from 0) of `needle` in `source`.
fn nth_range_of(source: &str, needle: &str, nth: usize) -> std::ops::Range<usize> {
    let start = source
        .match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("`{}` does not occur {} times", needle, nth + 1))
        .0;
    start..start + needle.len()
}

/// A label given twice in a record type is an error, with the caret under the repeated
/// label and not the record, and the declaration does not canonicalize.
///
/// Mutation-checked twice: making `repeated_labels` return `Ok(())` (the module then
/// canonicalizes and `expect_err` panics), and giving the error the record's span in
/// place of the repeat's label (the range assertion goes red).
#[test]
fn a_label_repeated_in_a_record_type_is_an_error_at_the_repeat() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)

        f : { abc : Int, b : Int, abc : Char } -> Int
        f r = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`abc` is given twice");

    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    assert_repeated_at(
        error,
        "abc",
        canonical::RecordForm::Type,
        nth_range_of(source, "abc", 1),
        nth_range_of(source, "abc", 0),
    );
}

/// The same in a record, where it is checked although the fields' order is kept.
///
/// Mutation-checked by removing the `repeated_labels` call from `Field::from_parser`: the
/// module then canonicalizes.
#[test]
fn a_label_repeated_in_a_record_is_an_error_at_the_repeat() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        r =
          { abc = 1, b = 2, abc = 3 }
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`abc` is given twice");

    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    assert_repeated_at(
        error,
        "abc",
        canonical::RecordForm::Record,
        nth_range_of(source, "abc", 1),
        nth_range_of(source, "abc", 0),
    );
}

/// The same in an update.
///
/// Mutation-checked as the record's test is, by removing the `repeated_labels` call
/// from `Field::from_parser`, which the two share.
#[test]
fn a_label_repeated_in_an_update_is_an_error_at_the_repeat() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        u r =
          { r | abc = 1, abc = 2 }
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`abc` is given twice");

    let [error] = errors.as_slice() else {
        panic!("expected one error, got {:?}", errors);
    };
    assert_repeated_at(
        error,
        "abc",
        canonical::RecordForm::Update,
        nth_range_of(source, "abc", 1),
        nth_range_of(source, "abc", 0),
    );
}

/// A label given three times is two errors, each under its own repeat and both naming
/// the first, grouped so that the group's labels are every member's.
///
/// Mutation-checked by recording each repeat against the field before it rather than the
/// first: the second error's secondary label then sits under the second `abc`.
#[test]
fn a_label_given_three_times_is_two_errors_naming_the_first() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()

        r =
          { abc = 1, abc = 2, abc = 3 }
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`abc` is given three times");

    let [canonical::Error::Many(members)] = errors.as_slice() else {
        panic!("expected one group, got {:?}", errors);
    };
    let [second, third] = members.as_slice() else {
        panic!("expected two errors, got {:?}", members);
    };
    let first = nth_range_of(source, "abc", 0);
    assert_repeated_at(
        second,
        "abc",
        canonical::RecordForm::Record,
        nth_range_of(source, "abc", 1),
        first.clone(),
    );
    assert_repeated_at(
        third,
        "abc",
        canonical::RecordForm::Record,
        nth_range_of(source, "abc", 2),
        first,
    );
    assert_eq!(
        errors[0].labels().len(),
        4,
        "the group flattens its members' labels"
    );
}

/// A record type is not a variant: a `type` declaration's body naming one is rejected
/// at the record, as every other shape that is not a constructor is.
///
/// Mutation-checked by making `do_types`' record arm build a constructor of no
/// arguments: the module then canonicalizes.
#[test]
fn a_record_type_is_not_a_variant() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Point
          = { x : Int }
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("a record is not a variant");

    match errors.as_slice() {
        [canonical::Error::InvalidVariant(canonical::InvalidVariantKind::Record, span)] => {
            assert_eq!(span.to_range(), Some(range_of(source, "{ x : Int }")));
        }
        other => panic!("expected InvalidVariant(Record), got {:?}", other),
    }
}

/// A record type is not a constraint: one written before `=>` is rejected at itself.
///
/// Mutation-checked by reporting it as `InvalidConstraintKind::Unit` in `validate_context`:
/// the match then falls through to its panic.
#[test]
fn a_record_type_is_not_a_constraint() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f : { x : a } => a -> a
        f y = y
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("a record is not a constraint");

    match errors.as_slice() {
        [canonical::Error::InvalidConstraint(canonical::InvalidConstraintKind::Record, span)] => {
            assert_eq!(span.to_range(), Some(range_of(source, "{ x : a }")));
        }
        other => panic!("expected InvalidConstraint(Record), got {:?}", other),
    }
}

/// A record type is admitted in a facade signature when every field's type is
/// ([Which types may cross the
/// boundary](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary)), so a
/// function type inside a field is rejected as one anywhere else is, and a record of
/// admitted fields is not.
///
/// Mutation-checked by making `facade_rejection`'s record arm answer `None`:
/// `apply` then canonicalizes and the first assertion goes red.
#[test]
fn a_facade_record_is_admitted_when_its_fields_are() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module foreign Test exposing (apply)

        unsafe apply : { f : Int -> Int } -> Int
    "#})
    .expect_err("a function type inside a record cannot cross");
    match errors.as_slice() {
        [canonical::Error::FacadeTypeNotAdmitted(name, kind, ..)] => {
            assert_eq!(name.as_str(), "apply");
            assert_eq!(*kind, canonical::FacadeRejectedKind::Function);
        }
        other => panic!("expected FacadeTypeNotAdmitted, got {:?}", other),
    }

    canonicalize_with_scalars(indoc::indoc! {r#"
        module foreign Test exposing (point)

        unsafe point : Int -> { x : Int, y : (Int, Char) }
    "#})
    .expect("a record of admitted fields is admitted");
}

/// `Task` inside a record's field is as misplaced as it is anywhere else in a facade
/// signature, whether the record is a parameter or the result: the record does not hide
/// it from the "`Task` nowhere else" rule.
///
/// Mutation-checked by making `contains_task`'s record arm answer `false`: both
/// signatures then canonicalize and the first `expect_err` panics.
#[test]
fn task_inside_a_record_field_is_rejected() {
    for source in [
        indoc::indoc! {r#"
            module foreign Test exposing (f)

            unsafe f : { t : Task Int } -> Int
        "#},
        indoc::indoc! {r#"
            module foreign Test exposing (f)

            unsafe f : Int -> { t : Task Int }
        "#},
    ] {
        let errors = canonicalize_with_effects(source)
            .expect_err("`Task` inside a record's field is not admitted");

        match errors.as_slice() {
            [canonical::Error::FacadeTaskMisplaced(name, ..)] => {
                assert_eq!(name.as_str(), "f");
            }
            other => panic!("expected one FacadeTaskMisplaced, got {:?}", other),
        }
    }
}

/// A record's fields and an update's record are part of the body a parameterless
/// binding depends on, so a cycle running through them is reported.
///
/// Mutation-checked by making `collect_top_level_refs`'s record and update arms collect
/// nothing: the module then canonicalizes.
#[test]
fn a_cycle_through_a_record_is_a_self_dependency() {
    for source in [
        "module Test exposing ()\n\na =\n  { x = a }\n",
        "module Test exposing ()\n\na =\n  { a | x = 1 }\n",
    ] {
        let errors = canonicalize_with_scalars(source).expect_err("`a` depends on its own value");
        assert!(
            matches!(errors.as_slice(), [canonical::Error::SelfDependency(..)]),
            "{}: got {:?}",
            source,
            errors
        );
    }
}

/// A name that does not resolve inside a record field or an update's record is a hole,
/// and the declaration holding it says so.
///
/// Mutation-checked by making `expression_holds_hole`'s record and update arms answer
/// `false`: `holds_hole` then answers `false` for the declarations.
#[test]
fn a_hole_inside_a_record_is_held_by_its_declaration() {
    for source in [
        "module Test exposing ()\n\nr =\n  { x = nope }\n",
        "module Test exposing ()\n\nr =\n  { nope | x = 1 }\n",
    ] {
        let canonical::Canonicalized { module, errors } =
            canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
        assert!(
            matches!(errors.as_slice(), [canonical::Error::VariableNotFound(..)]),
            "{}: got {:?}",
            source,
            errors
        );
        let value = module.values.get(&"r".into()).expect("`r` is kept");
        assert!(value.holds_hole(), "{}: `r` holds a hole", source);
    }
}

// ── Record patterns ──────────────────────────────────────────────────────────
//
// `docs/spec/records.md`, *Record patterns*: a record pattern reaches the canonical
// module as its entries, in the order written, each a label and a whole pattern; it
// binds what those patterns bind and nothing for its labels; and a label given twice is
// the error the other three record forms report.

/// The patterns `name` was declared with, its parameters in order.
fn parameters_of<'m>(module: &'m canonical::Module, name: &str) -> Vec<&'m canonical::Pattern> {
    match module.values.get(&name.into()) {
        Some(canonical::Value::Value { patterns, .. }) => patterns.iter().collect(),
        Some(canonical::Value::TypedValue { patterns, .. }) => {
            patterns.iter().map(|(pattern, _)| pattern).collect()
        }
        None => panic!("expected `{}` to be a value", name),
    }
}

/// A record pattern is `PatternKind::Record`, its entries in the order they were written
/// — `b` before `a` — each keeping its label's span and its own pattern, canonicalized as
/// any pattern is.
///
/// Mutation-checked twice: sorting the entries by label in `Pattern::from_parser`'s record
/// arm (the label assertion sees `a` first), and giving each entry the record pattern's
/// span in place of its label's (the label range assertion goes red).
#[test]
fn a_record_pattern_keeps_its_entries_in_written_order() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f { b = x, a = 1 } =
          x
    "#};
    let module = canonicalize_with_scalars(source).expect("a record pattern canonicalizes");

    let [pattern] = parameters_of(&module, "f")[..] else {
        panic!("expected one parameter");
    };
    let canonical::PatternKind::Record(entries) = &pattern.kind else {
        panic!("expected a record pattern, got {:?}", pattern);
    };
    assert_eq!(
        entries
            .iter()
            .map(|entry| entry.label.as_str())
            .collect::<Vec<_>>(),
        vec!["b", "a"]
    );
    assert_eq!(entries[0].pattern, p_var("x"));
    assert_eq!(
        entries[1].pattern,
        canonical::Pattern::bare(canonical::PatternKind::Int(1))
    );
    assert_eq!(
        entries[0].label_span.to_range(),
        Some(range_of(source, "b =").start..range_of(source, "b =").start + 1)
    );
    assert_eq!(
        pattern.span.to_range(),
        Some(range_of(source, "{ b = x, a = 1 }"))
    );
}

/// A record pattern binds what its entries' patterns bind, at any depth: `x` from the
/// shorthand inside a field, `t` from a field's variable, the record inside a
/// constructor's argument. It binds nothing for a label: `centre` names a field, and a
/// body using it is a name that does not resolve.
///
/// Mutation-checked twice: making `ScopedEnvironment::expose_pattern`'s record arm expose
/// nothing (`x` and `t` are then unresolved and `depth` is not a value), and making it
/// expose each entry's label as a variable as well (`centre` then resolves and the
/// assertion on the errors goes red).
#[test]
fn a_nested_record_pattern_binds_its_entries_variables_and_not_its_labels() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Celsius
          = Celsius

        type Reading
          = Reading { centre : { x : Celsius }, taken : Celsius }

        depth r =
          case r of
            Reading { centre = { x }, taken = t } ->
              (x, t)

        label r =
          case r of
            Reading { centre = { x } } ->
              centre
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());

    match errors.as_slice() {
        [canonical::Error::VariableNotFound(name, span, _)] => {
            assert_eq!(name.last_segment().as_str(), "centre");
            assert_eq!(span.to_range(), Some(nth_range_of(source, "centre", 3)));
        }
        other => panic!("expected `centre` alone to be unresolved, got {:?}", other),
    }

    let canonical::ExpressionKind::Case(_, branches) = &body_of(&module, "depth").kind else {
        panic!("expected `depth` to be a `case`");
    };
    assert_eq!(
        branches[0].expression,
        c_tuple(Tuple::two(c_var_local("x"), c_var_local("t")))
    );
}

/// The range of the `nth` whole-word occurrence of `word` in `source`, counting from zero:
/// `x` alone, not the `x` in `exposing`.
fn nth_word_range(source: &str, word: &str, nth: usize) -> std::ops::Range<usize> {
    let boundary = |c: Option<char>| !c.is_some_and(|c| c.is_alphanumeric() || c == '_');
    source
        .match_indices(word)
        .filter(|(start, _)| {
            boundary(source[..*start].chars().next_back())
                && boundary(source[start + word.len()..].chars().next())
        })
        .nth(nth)
        .map(|(start, _)| start..start + word.len())
        .unwrap_or_else(|| panic!("`{}` does not occur {} times", word, nth + 1))
}

/// The errors `source` canonicalizes to, each as the name it repeats and the byte ranges of
/// its two labels: the primary under the repeat and the secondary under the first
/// occurrence. A `PatternNameRepeated` is asserted by variant, and a different error
/// panics, so a test cannot be satisfied by an unrelated failure.
fn repeated_names(source: &str) -> Vec<(String, std::ops::Range<usize>, std::ops::Range<usize>)> {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_with_scalars(source).expect_err("a name is bound twice");
    let mut found: Vec<_> = errors
        .iter()
        .map(|error| {
            let canonical::Error::PatternNameRepeated(name, repeat, first) = error else {
                panic!("expected PatternNameRepeated, got {:?}", error);
            };
            let labels = error.labels();
            assert_eq!(labels.len(), 2, "{:?}", labels);
            assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);
            let repeat_range = labels[0].span.to_range();
            let first_range = labels[1].span.to_range();
            assert_eq!(repeat.to_range(), Some(repeat_range.clone()));
            assert_eq!(first.to_range(), Some(first_range.clone()));
            (name.as_str().to_owned(), repeat_range, first_range)
        })
        .collect();
    // The order the declarations are reported in is not the order they are written in.
    found.sort_by_key(|(_, repeat, _)| repeat.start);
    found
}

/// A name bound twice by one pattern is an error at the repeat, the first occurrence named
/// by a secondary label: in a declaration's parameter, in a `case` branch, in a record
/// pattern's entries, and in the parameters of a function of a `let`.
///
/// Mutation-checked twice: removing the `repeated_binders` call in `match_body` and the one
/// in `Expression::from_parser`'s `Case` arm each drops the errors of the declarations
/// that call serves, and the comparison goes red.
#[test]
fn a_name_bound_twice_by_one_pattern_is_an_error_at_the_repeat() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        tuple (x, x) =
          x

        branch p =
          case p of
            (y, y) ->
              y

        record { a = z, b = z } =
          z

        outer n =
          let
            inner (w, w) =
              w
          in
          inner n
    "#};

    let found = repeated_names(source);
    let at = |word: &str, nth: usize| nth_word_range(source, word, nth);

    assert_eq!(
        found,
        vec![
            ("x".to_owned(), at("x", 1), at("x", 0)),
            ("y".to_owned(), at("y", 1), at("y", 0)),
            ("z".to_owned(), at("z", 1), at("z", 0)),
            ("w".to_owned(), at("w", 1), at("w", 0)),
        ]
    );
}

/// A declaration's parameters are one binding position: a name two of them bind is an
/// error at the later one, whether both are variables, one is a variable and the other a
/// pattern that binds it, or the name is repeated more than once, in which case each
/// repeat names the first.
///
/// Mutation-checked twice: removing the `repeated_binders` call in `match_body` (the module
/// then canonicalizes and `expect_err` panics), and clearing the set of first occurrences
/// between patterns in `repeated_binders` (no name is then repeated across parameters).
#[test]
fn a_name_bound_by_two_parameters_is_an_error_at_the_later_one() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        plain a b a =
          b

        mixed (c, _) c =
          c

        thrice d d d =
          d
    "#};

    let found = repeated_names(source);
    let at = |word: &str, nth: usize| nth_word_range(source, word, nth);

    assert_eq!(
        found,
        vec![
            ("a".to_owned(), at("a", 1), at("a", 0)),
            ("c".to_owned(), at("c", 1), at("c", 0)),
            ("d".to_owned(), at("d", 1), at("d", 0)),
            ("d".to_owned(), at("d", 2), at("d", 0)),
        ]
    );
}

/// A parameter whose pattern fails to canonicalize does not hide a name two other
/// parameters bind: the repeat is reported beside the failure, whichever side of it the
/// parameters are on. A name the failed parameter binds is not counted (`d` in
/// `uncounted`), since it has no pattern to read it from, and two failed parameters are
/// both reported (`both`).
///
/// Mutation-checked twice in `match_body`: returning the first failed parameter's error
/// before `repeated_binders` runs leaves no `PatternNameRepeated`, and dropping the later
/// failures instead of pushing them leaves five `RepeatedLabel`s, not six.
#[test]
fn a_failed_parameter_does_not_hide_a_name_two_others_bind() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        before (a, a) { q, q } =
          a

        after { q, q } (b, b) =
          b

        between c { q, q } (c, _) =
          c

        uncounted { q, q, d } (d, _) =
          d

        both { q, q } { r, r } =
          1
    "#};

    let errors = canonicalize_with_scalars(source).expect_err("each declaration is wrong");

    let mut repeats = Vec::new();
    let mut labels = 0;
    for error in &errors {
        match error {
            canonical::Error::PatternNameRepeated(name, repeat, first) => repeats.push((
                name.as_str().to_owned(),
                repeat.to_range().expect("a repeat has a position"),
                first.to_range().expect("a first occurrence has a position"),
            )),
            canonical::Error::RepeatedLabel(..) => labels += 1,
            other => panic!("unexpected error {:?}", other),
        }
    }
    repeats.sort_by_key(|(_, repeat, _)| repeat.start);

    let at = |word: &str, nth: usize| nth_word_range(source, word, nth);
    assert_eq!(labels, 6, "{:?}", errors);
    assert_eq!(
        repeats,
        vec![
            ("a".to_owned(), at("a", 1), at("a", 0)),
            ("b".to_owned(), at("b", 1), at("b", 0)),
            ("c".to_owned(), at("c", 1), at("c", 0)),
        ]
    );
}

/// What the rule does not reach stays accepted: the same name in two `case` branches, in
/// two declarations, and a branch pattern that shadows a parameter, since each of those
/// is its own binding position.
///
/// Mutation-checked by reporting a branch's pattern twice, `repeated_binders([&pattern,
/// &pattern])` in `Expression::from_parser`'s `Case` arm, which rejects `across_branches`.
#[test]
fn a_name_may_be_bound_once_in_each_binding_position() {
    canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        across_branches p =
          case p of
            (x, _) ->
              x

            (_, x) ->
              x

        shadows (x, _) =
          case x of
            (x, _) ->
              x

        other (x, _) =
          x
    "#})
    .expect("each name is bound once per position");
}

/// A label given twice in a record pattern is the error the other three forms report,
/// its caret under the repeat and the first entry's label named, the shorthand included,
/// and its message says it was found in a record pattern.
///
/// Mutation-checked three times: removing the `repeated_labels` call from
/// `Pattern::from_parser`'s record arm (the module then canonicalizes and `expect_err`
/// panics), passing it `RecordForm::Record` (the form assertion goes red), and spelling
/// `RecordForm::Pattern`'s message "record" (the message assertion goes red).
#[test]
fn a_label_repeated_in_a_record_pattern_is_an_error_at_the_repeat() {
    use zelkova_compiler::PhaseError;

    for source in [
        "module Test exposing ()\n\nf { abc = x, b = y, abc = z } =\n  1\n",
        "module Test exposing ()\n\nf { abc, b, abc } =\n  1\n",
    ] {
        let errors = canonicalize_with_scalars(source).expect_err("`abc` is given twice");

        let [error] = errors.as_slice() else {
            panic!("{}: expected one error, got {:?}", source, errors);
        };
        assert_repeated_at(
            error,
            "abc",
            canonical::RecordForm::Pattern,
            nth_range_of(source, "abc", 1),
            nth_range_of(source, "abc", 0),
        );
        assert_eq!(
            error.message(),
            "`abc` labels two fields of one record pattern, and a label may be given only once"
        );
    }
}

/// A constructor that does not resolve inside a record pattern's entry is a hole, the
/// declaration holding it says so, and what the hole's arguments bind is in scope: `y`
/// is not reported.
///
/// Mutation-checked twice: making `pattern_holds_hole`'s record arm answer `false`
/// (`holds_hole` then answers `false` for `f`), and making
/// `ScopedEnvironment::expose_pattern`'s record arm expose nothing (`y` is then a second
/// missing name and the assertion on the errors goes red).
#[test]
fn a_hole_inside_a_record_pattern_is_held_by_its_declaration() {
    let source =
        "module Test exposing ()\n\nf r =\n  case r of\n    { a = (Nope y) } ->\n      y\n";
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariantNotFound(..)]),
        "got {:?}",
        errors
    );
    let value = module.values.get(&"f".into()).expect("`f` is kept");
    assert!(value.holds_hole(), "`f` holds a hole");
}

// ── Reading a field ──────────────────────────────────────────────────────────
//
// `docs/spec/records.md`, *Reading a field* and *The accessor*: `r.name` and `.name`
// reach the canonical module with their record canonicalized as any expression is and
// their label, which names no declaration, left as written.

/// An access keeps its record, canonicalized in the scope it is written in, and its
/// label; an accessor keeps its label. Each label carries the span of the label alone.
///
/// Mutation-checked by giving the canonical `Access` and `Accessor` the node's span in
/// place of the parser's label span in `Expression::from_parser`: the two label range
/// assertions go red.
#[test]
fn an_access_and_an_accessor_keep_their_labels() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        get r =
          r.name

        pick =
          .label
    "#};
    let module = canonicalize_with_scalars(source).expect("an access and an accessor canonicalize");

    let get = body_of(&module, "get");
    let canonical::ExpressionKind::Access(record, label, label_span) = &get.kind else {
        panic!("expected an access, got {:?}", get);
    };
    assert_eq!(**record, c_var_local("r"));
    assert_eq!(label.as_str(), "name");
    assert_eq!(label_span.to_range(), Some(range_of(source, "name")));
    assert_eq!(get.span.to_range(), Some(range_of(source, "r.name")));

    let pick = body_of(&module, "pick");
    let canonical::ExpressionKind::Accessor(label, label_span) = &pick.kind else {
        panic!("expected an accessor, got {:?}", pick);
    };
    assert_eq!(label.as_str(), "label");
    let accessor = range_of(source, ".label");
    assert_eq!(
        label_span.to_range(),
        Some(accessor.start + 1..accessor.end)
    );
    assert_eq!(pick.span.to_range(), Some(accessor));
}

/// `Maybe .withDefault` is `Maybe` applied to an accessor, and `Maybe` names a module
/// and no constructor, so it is reported as a constructor that does not resolve, under
/// `Maybe`. The same spacing after a constructor is an ordinary application of it, and
/// with no space the name is the qualified `Maybe.withDefault`.
///
/// This is where `LANG-52`'s rejection of `Widget .size` went once an accessor existed:
/// the parser reads the source, and canonicalization is the phase that rejects it.
///
/// Mutation-checked by making `consume_operator` never yield `AccessorDot`: the first
/// source then fails to parse and `parse_source` panics.
#[test]
fn a_module_name_applied_to_an_accessor_is_no_constructor() {
    let mut interfaces = scalar_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface);

    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Maybe

        f =
          Maybe .withDefault
    "#};
    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`Maybe` is a module and not a constructor");
    match errors.as_slice() {
        [canonical::Error::VariantNotFound(name, span, _, _)] => {
            assert_eq!(name.last_segment().as_str(), "Maybe");
            // The second `Maybe`: the first is the import's.
            assert_eq!(span.to_range(), Some(nth_range_of(source, "Maybe", 1)));
        }
        other => panic!("expected one VariantNotFound, got {:?}", other),
    }

    let module = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            import Maybe exposing (Maybe(..))

            f =
              Just .withDefault

            g =
              Maybe.withDefault
        "#},
        &interfaces,
    )
    .expect("a constructor applied to an accessor, and a qualified name, canonicalize");

    let f = body_of(&module, "f");
    let canonical::ExpressionKind::Apply(ctor, arg, _) = &f.kind else {
        panic!("expected an application, got {:?}", f);
    };
    assert!(
        matches!(&ctor.kind, canonical::ExpressionKind::VarConstructor(name, _) if name.unqualified_name().as_str() == "Just"),
        "expected `Just`, got {:?}",
        ctor
    );
    assert!(
        matches!(&arg.kind, canonical::ExpressionKind::Accessor(label, _) if label.as_str() == "withDefault"),
        "expected the accessor `.withDefault`, got {:?}",
        arg
    );
    assert!(
        matches!(
            &body_of(&module, "g").kind,
            canonical::ExpressionKind::VarForeign(..)
        ),
        "expected `Maybe.withDefault` to be the imported value, got {:?}",
        body_of(&module, "g")
    );
}

/// Canonicalizes `source` with `Maybe` importable and returns the one `VariantNotFound` it
/// raises, with the notes its diagnostic carries.
fn variant_not_found_notes(source: &str) -> (canonical::Error, Vec<String>) {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface);

    let mut errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("the constructor does not resolve");
    assert_eq!(errors.len(), 1, "got {:?}", errors);
    let error = errors.remove(0);
    assert!(
        matches!(error, canonical::Error::VariantNotFound(..)),
        "expected VariantNotFound, got {:?}",
        error
    );
    let notes = error.notes();
    (error, notes)
}

/// A bare constructor name that is an imported module's name says so in a note, so the
/// user who wrote `Maybe .withDefault` learns that `Maybe` is a module, where the message
/// alone names a constructor of the current module they never wrote (`ERR-19`). The
/// headline and the label are unchanged.
///
/// Mutation-checked by making `is_import_prefix` return `false`, and by guarding the
/// `VariantNotFound` arm of `notes()` with `if false`: the note disappears and this test
/// goes red both times.
#[test]
fn a_module_name_used_as_a_constructor_is_said_to_be_a_module() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Maybe

        f =
          Maybe .withDefault
    "#};
    let (error, notes) = variant_not_found_notes(source);
    assert_eq!(
        error.message(),
        "cannot find a type constructor named `Test.Maybe`"
    );
    assert!(
        matches!(&error, canonical::Error::VariantNotFound(_, _, _, true)),
        "got {:?}",
        error
    );
    assert_eq!(
        notes,
        vec![
            "`Maybe` is an imported module, not a constructor; a name a module declares is written `Maybe.name`"
                .to_owned()
        ]
    );
    let labels = error.labels();
    assert_eq!(labels.len(), 1, "got {:?}", labels);
    assert_eq!(labels[0].span.to_range(), nth_range_of(source, "Maybe", 1));
}

/// The same holds in a pattern, and for an alias: an aliased import registers its alias
/// as the qualifier, so the alias is the module name that is no constructor, and the
/// module's own name, which that import no longer puts in scope, is not.
///
/// Mutation-checked by making `is_import_prefix` return `false`, and by making it compare
/// `name` with the module's own name `Maybe` instead of asking `has_import_prefix`: both
/// turn this test red, the second on the alias.
#[test]
fn an_import_alias_used_as_a_constructor_is_said_to_be_a_module() {
    let (_, notes) = variant_not_found_notes(indoc::indoc! {r#"
        module Test exposing ()

        import Maybe as M

        f =
          M .withDefault
    "#});
    assert_eq!(
        notes,
        vec![
            "`M` is an imported module, not a constructor; a name a module declares is written `M.name`"
                .to_owned()
        ]
    );

    let (_, notes) = variant_not_found_notes(indoc::indoc! {r#"
        module Test exposing ()

        import Maybe as M

        f x =
          case x of
            M -> 1
    "#});
    assert_eq!(notes.len(), 1, "got {:?}", notes);
    assert!(
        notes[0].starts_with("`M` is an imported module"),
        "got {:?}",
        notes
    );

    // `Maybe` is not a qualifier once the import is aliased.
    let (_, notes) = variant_not_found_notes(indoc::indoc! {r#"
        module Test exposing ()

        import Maybe as M

        f =
          Maybe .withDefault
    "#});
    assert!(notes.is_empty(), "got {:?}", notes);
}

/// A constructor that does not resolve and is no import's qualifier gets no note, with or
/// without other imports, and neither does a qualified name whose prefix resolves: the
/// note is about a module name written where a constructor goes, and none was.
///
/// Mutation-checked twice. Making `is_import_prefix` return `true` unconditionally turns the
/// first assertions here red, on the flag and on the note. Removing its `!contains('.')`
/// guard turns only the `Data.Maybe` case red, on the flag assertion (the note behind it
/// would then name `Maybe`, not `Data.Maybe`); the `Maybe.Nowhere` case stays green either
/// way, because `Maybe.Nowhere` is not itself an import's prefix.
#[test]
fn a_constructor_that_is_no_module_name_gets_no_module_note() {
    let (error, notes) = variant_not_found_notes(indoc::indoc! {r#"
        module Test exposing ()

        import Maybe

        f =
          Widget .size
    "#});
    assert!(
        matches!(&error, canonical::Error::VariantNotFound(_, _, _, false)),
        "got {:?}",
        error
    );
    assert!(notes.is_empty(), "got {:?}", notes);

    // A qualified spelling whose module is imported: a member the module lacks.
    let (_, notes) = variant_not_found_notes(indoc::indoc! {r#"
        module Test exposing ()

        import Maybe

        f =
          Maybe.Nowhere
    "#});
    assert!(notes.is_empty(), "got {:?}", notes);

    // A dotted spelling gets no note even when its prefix is itself an imported module, so
    // the flag is read on `Data.Maybe` whole and not on the prefix `Data` or the last
    // segment `Maybe`: both modules are imported, `Data` is a live prefix so
    // `unimported_prefix` lets the name through, and `Data.Maybe` is itself an import's
    // prefix, so only the `contains('.')` guard keeps the note off.
    use zelkova_compiler::PhaseError;
    let mut interfaces = scalar_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface.clone());
    for module in ["Data", "Data.Maybe"] {
        let mut interface = interface.clone();
        interface.module_name =
            zelkova_compiler::ModuleName::new(PackageName::core(), module.into());
        interfaces.insert(module.into(), interface);
    }
    let errors = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            import Data
            import Data.Maybe

            f =
              Data.Maybe .withDefault
        "#},
        &interfaces,
    )
    .expect_err("the constructor does not resolve");
    match errors.as_slice() {
        [error @ canonical::Error::VariantNotFound(name, _, _, flag)] => {
            assert_eq!(name.as_str(), "Data.Maybe");
            assert!(!flag, "got {:?}", error);
            assert!(error.notes().is_empty(), "got {:?}", error.notes());
        }
        other => panic!("expected one VariantNotFound, got {:?}", other),
    }
}

/// An access's record is part of the body a parameterless binding depends on, so a
/// cycle running through it is reported.
///
/// Mutation-checked by making `collect_top_level_refs`'s `Access` arm collect nothing:
/// the module then canonicalizes.
#[test]
fn a_cycle_through_an_access_is_a_self_dependency() {
    let errors = canonicalize_with_scalars("module Test exposing ()\n\na =\n  a.x\n")
        .expect_err("`a` depends on its own value");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::SelfDependency(..)]),
        "got {:?}",
        errors
    );
}

/// A name that does not resolve inside an access's record is a hole, reported under the
/// name, and the declaration holding it says so.
///
/// Mutation-checked by making `expression_holds_hole`'s `Access` arm answer `false`:
/// `holds_hole` then answers `false` for `r`.
#[test]
fn a_hole_inside_an_access_is_held_by_its_declaration() {
    let source = "module Test exposing ()\n\nr =\n  nope.x\n";
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    match errors.as_slice() {
        [canonical::Error::VariableNotFound(name, span, _)] => {
            assert_eq!(name.last_segment().as_str(), "nope");
            assert_eq!(span.to_range(), Some(range_of(source, "nope")));
        }
        other => panic!("expected one VariableNotFound, got {:?}", other),
    }
    let value = module.values.get(&"r".into()).expect("`r` is kept");
    assert!(value.holds_hole(), "`r` holds a hole");
}

// ── LANG-39: classes and instances, resolved ──

/// Canonicalize `source` against `interfaces`, insist that it canonicalizes, and add its
/// interface to `interfaces` under its own name, so a module after it can import it.
fn publish(source: &str, interfaces: &mut HashMap<zelkova_compiler::name::Name, Interface>) {
    let module = canonicalize_with_interfaces(source, interfaces)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let interface = module.to_interface(None);
    interfaces.insert(interface.module_name.name().clone(), interface);
}

/// The errors `source` canonicalizes with against the scalars, insisting that there are
/// some.
fn class_errors(source: &str) -> Vec<canonical::Error> {
    canonicalize_with_scalars(source).expect_err("expected the module to be rejected")
}

/// Every label `error` renders with, as the byte ranges they underline, primary first.
fn label_ranges(error: &canonical::Error) -> Vec<(bool, std::ops::Range<usize>)> {
    use zelkova_compiler::PhaseError;

    let mut labels: Vec<_> = error
        .labels()
        .into_iter()
        .map(|label| (label.primary, label.span.to_range()))
        .collect();
    labels.sort_by_key(|(primary, _)| !*primary);
    labels
}

/// The byte range of the `nth` occurrence of `needle` in `source`, counting from zero.
fn nth_range(source: &str, needle: &str, nth: usize) -> std::ops::Range<usize> {
    let start = source
        .match_indices(needle)
        .nth(nth)
        .unwrap_or_else(|| panic!("`{}` does not occur {} times", needle, nth + 1))
        .0;
    start..start + needle.len()
}

/// A class and its instances are in the canonical module: the members' types, the
/// superclass, an instance's context and its bindings.
///
/// Mutation-checked by building every class's `superclasses` as empty in
/// `class_signature`, and every instance's `context` as empty in `do_instances`: the
/// matching assertion goes red.
#[test]
fn a_class_and_its_instances_are_in_the_module() {
    let source = indoc::indoc! {r#"
        module Test exposing (Eq, Comparable, Colour, Order(..))

        type Order
          = LT
          | EQ
          | GT

        type Colour
          = Red

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          compare : a -> a -> Order

        instance Eq Colour where
          eq x y =
            True

        instance Comparable Colour where
          compare x y =
            EQ

        instance Eq a => Eq (Box a) where
          eq left right =
            True
    "#};
    let module = canonicalize_with_scalars(source).expect("the module canonicalizes");

    let eq = test_qual("Test.Eq");
    let a = || canonical::Type::Variable("a".into());
    let order = canonical::Type::Type(test_qual("Test.Order"), vec![]);
    let arrow = |l, r| canonical::Type::Arrow(Box::new(l), Box::new(r));

    let comparable = &module.classes[&"Comparable".into()].signature;
    assert_eq!(comparable.variable.as_str(), "a");
    let [superclass] = comparable.superclasses.as_slice() else {
        panic!("one superclass, got {:?}", comparable.superclasses);
    };
    assert_eq!(superclass.class, eq);
    assert_eq!(superclass.variable.as_str(), "a");
    let [compare] = comparable.members.as_slice() else {
        panic!("one member, got {:?}", comparable.members);
    };
    assert_eq!(compare.name.as_str(), "compare");
    assert_eq!(compare.tpe, arrow(a(), arrow(a(), order)));

    let eq_members = &module.classes[&"Eq".into()].signature.members;
    assert_eq!(eq_members[0].tpe, arrow(a(), arrow(a(), bool_t())));

    assert_eq!(module.instances.len(), 3);
    let boxed = &module.instances[2];
    assert_eq!(boxed.signature.class, eq);
    assert_eq!(
        boxed.signature.head,
        canonical::InstanceHead::Type(test_qual("Test.Box"), vec!["a".into()])
    );
    let [context] = boxed.signature.context.as_slice() else {
        panic!("one constraint, got {:?}", boxed.signature.context);
    };
    assert_eq!(context.class, eq);
    assert_eq!(context.variable.as_str(), "a");
    let [canonical::Value::Value { name, patterns, .. }] = boxed.bindings.as_slice() else {
        panic!("one binding, got {:?}", boxed.bindings);
    };
    assert_eq!(name.as_str(), "eq");
    assert_eq!(patterns.len(), 2);
}

/// The module every instance-head test below writes its one instance into: a class, and
/// the types a head can name.
fn with_instance(instance: &str) -> String {
    format!(
        "{}\n{}",
        indoc::indoc! {r#"
            module Test exposing ()

            type Box a
              = Box a

            type Pair a b
              = Pair a b

            class Eq a where
              eq : a -> a -> Bool
        "#},
        instance
    )
}

/// The range of the one label `error` renders with, insisting that it is primary and
/// alone.
fn sole_label(error: &canonical::Error) -> std::ops::Range<usize> {
    match label_ranges(error).as_slice() {
        [(true, range)] => range.clone(),
        other => panic!("expected one primary label, got {:?}", other),
    }
}

/// The one error `source` is rejected with, which has to be an instance-head error, and
/// the range of its label.
fn head_problem(source: &str) -> (canonical::InstanceHeadProblem, std::ops::Range<usize>) {
    match class_errors(source).as_slice() {
        [error @ canonical::Error::InvalidInstanceHead(problem, _)] => {
            (problem.clone(), sole_label(error))
        }
        other => panic!("expected one InvalidInstanceHead, got {:?}", other),
    }
}

/// An argument of the head's type that is not a variable is an error under it.
///
/// Mutation-checked by accepting any argument in `distinct_variables`: the module
/// canonicalizes.
#[test]
fn an_instance_head_applied_to_a_concrete_type_is_an_error() {
    let source = with_instance("instance Eq (Box Int) where\n  eq x y =\n    True\n");
    let (problem, range) = head_problem(&source);
    assert_eq!(problem, canonical::InstanceHeadProblem::ArgumentNotVariable);
    assert_eq!(range, range_of(&source, "Int"));
}

/// A variable written twice in a head is an error under the second.
///
/// Mutation-checked by never recording a variable as seen in `distinct_variables`.
#[test]
fn an_instance_head_repeating_a_variable_is_an_error() {
    let source = with_instance("instance Eq (Pair a a) where\n  eq x y =\n    True\n");
    let (problem, range) = head_problem(&source);
    assert_eq!(
        problem,
        canonical::InstanceHeadProblem::RepeatedVariable("a".into())
    );
    let second = source.find("Pair a a").expect("the head") + "Pair a ".len();
    assert_eq!(range, second..second + 1);
}

/// A function type is not a head.
///
/// Mutation-checked by answering `Unit` for an arrow in `instance_head_type`.
#[test]
fn an_instance_head_naming_a_function_type_is_an_error() {
    let source = with_instance("instance Eq (b -> c) where\n  eq x y =\n    True\n");
    let (problem, range) = head_problem(&source);
    assert_eq!(problem, canonical::InstanceHeadProblem::Function);
    assert_eq!(range, range_of(&source, "b -> c"));
}

/// A bare variable is not a head.
///
/// Mutation-checked by answering `Unit` for a variable in `instance_head_type`.
#[test]
fn an_instance_head_naming_a_bare_variable_is_an_error() {
    let source = with_instance("instance Eq b where\n  eq x y =\n    True\n");
    let (problem, range) = head_problem(&source);
    assert_eq!(
        problem,
        canonical::InstanceHeadProblem::Variable("b".into())
    );
    let at = source.find("instance Eq b").expect("the head") + "instance Eq ".len();
    assert_eq!(range, at..at + 1);
}

/// A class applied to two types is an error under the whole head.
///
/// Mutation-checked by reading only the first argument of a head in `instance_head`.
#[test]
fn an_instance_head_applying_its_class_to_two_types_is_an_error() {
    let source = with_instance("instance Eq Int Bool where\n  eq x y =\n    True\n");
    let (problem, range) = head_problem(&source);
    assert_eq!(problem, canonical::InstanceHeadProblem::ClassApplied(2));
    assert_eq!(range, range_of(&source, "Eq Int Bool"));
}

/// A context may constrain only a variable the head binds.
///
/// Mutation-checked by accepting every variable in `constraints`' bound check.
#[test]
fn an_instance_context_on_a_variable_the_head_does_not_bind_is_an_error() {
    let source = with_instance("instance Eq c => Eq (Box a) where\n  eq x y =\n    True\n");
    match class_errors(&source).as_slice() {
        [error @ canonical::Error::ConstraintVariableUnbound(name, _)] => {
            assert_eq!(name.as_str(), "c");
            let at = source.find("Eq c").expect("the context") + "Eq ".len();
            assert_eq!(sole_label(error), at..at + 1);
        }
        other => panic!("expected one ConstraintVariableUnbound, got {:?}", other),
    }
}

/// A member signature with a context of its own is an error under the context.
///
/// Mutation-checked by dropping the `MemberConstrained` push in `class_signature`.
#[test]
fn a_member_signature_with_a_constraint_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

        class Same a where
          same : Eq b => a -> b -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::MemberConstrained(name, _)] => {
            assert_eq!(name.as_str(), "same");
            assert_eq!(sole_label(error), range_of(source, "Eq b"));
        }
        other => panic!("expected one MemberConstrained, got {:?}", other),
    }
}

/// A member signature marked `unsafe` is an error, the caret starting at the word.
///
/// Mutation-checked by dropping the `MemberUnsafe` push in `class_signature`.
#[test]
fn a_member_signature_marked_unsafe_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          unsafe same : a -> a -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::MemberUnsafe(name, _)] => {
            assert_eq!(name.as_str(), "same");
            assert_eq!(
                sole_label(error),
                range_of(source, "unsafe same : a -> a -> Bool")
            );
        }
        other => panic!("expected one MemberUnsafe, got {:?}", other),
    }
}

/// A member signature that never mentions the class variable is an error under it.
///
/// Mutation-checked by making `mentions` answer `true` for every type.
#[test]
fn a_member_signature_not_mentioning_the_class_variable_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Sized a where
          size : Int
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::MemberMissesClassVariable(name, class, variable, _)] => {
            assert_eq!(name.as_str(), "size");
            assert_eq!(class.as_str(), "Sized");
            assert_eq!(variable.as_str(), "a");
            assert_eq!(sole_label(error), range_of(source, "size : Int"));
        }
        other => panic!("expected one MemberMissesClassVariable, got {:?}", other),
    }
}

/// The module every instance-body test below writes its one instance into.
fn with_eq_instance(bindings: &str) -> String {
    format!(
        "{}\ninstance Eq Colour where\n{}",
        indoc::indoc! {r#"
            module Test exposing ()

            type Colour
              = Red

            class Eq a where
              eq : a -> a -> Bool
              neq : a -> a -> Bool
        "#},
        bindings
    )
}

/// A member no binding defines is an error under the instance's head line, naming the
/// member and the class.
///
/// Mutation-checked by dropping the missing-member loop in `instance_bindings`.
#[test]
fn an_instance_missing_a_member_is_an_error_naming_it_and_the_class() {
    use zelkova_compiler::PhaseError;

    let source = with_eq_instance("  eq x y =\n    True\n");
    let errors = class_errors(&source);
    let [error @ canonical::Error::InstanceMemberMissing(member, class, _)] = errors.as_slice()
    else {
        panic!("expected one InstanceMemberMissing, got {:?}", errors);
    };
    assert_eq!(member.as_str(), "neq");
    assert_eq!(class.as_str(), "Eq");
    assert_eq!(
        sole_label(error),
        range_of(&source, "instance Eq Colour where")
    );
    let message = error.message();
    assert!(
        message.contains("`neq`") && message.contains("`Eq`"),
        "{}",
        message
    );
}

/// A binding that names no member is an error under the binding.
///
/// Mutation-checked by skipping the membership test in `instance_bindings`.
#[test]
fn an_instance_binding_naming_no_member_is_an_error() {
    let source =
        with_eq_instance("  eq x y =\n    True\n  neq x y =\n    False\n  other x =\n    True\n");
    match class_errors(&source).as_slice() {
        [error @ canonical::Error::InstanceBindingNotMember(name, class, _)] => {
            assert_eq!(name.as_str(), "other");
            assert_eq!(class.as_str(), "Eq");
            let start = source.find("other x").expect("the binding");
            assert_eq!(sole_label(error).start, start);
        }
        other => panic!("expected one InstanceBindingNotMember, got {:?}", other),
    }
}

/// A member bound twice is an error under the second binding, with the first labelled.
///
/// Mutation-checked by never recording a binding as seen in `instance_bindings`.
#[test]
fn an_instance_binding_a_member_twice_is_an_error() {
    let source =
        with_eq_instance("  eq x y =\n    True\n  neq x y =\n    False\n  eq a b =\n    False\n");
    let errors = class_errors(&source);
    let [error @ canonical::Error::InstanceMemberBoundTwice(name, _, _)] = errors.as_slice() else {
        panic!("expected one InstanceMemberBoundTwice, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "eq");
    let first = source.find("eq x y").expect("the first binding");
    let second = source.find("eq a b").expect("the second binding");
    let starts: Vec<_> = label_ranges(error)
        .into_iter()
        .map(|(primary, range)| (primary, range.start))
        .collect();
    assert_eq!(starts, vec![(true, second), (false, first)]);
}

/// A class and a type of one name are an error, under the class with the type labelled.
///
/// Mutation-checked by dropping the type lookup in `declare_classes`.
#[test]
fn a_class_and_a_type_of_one_name_are_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Eq
          = Eq

        class Eq a where
          eq : a -> a -> Bool
    "#};
    let errors = class_errors(source);
    let [error @ canonical::Error::ClassNameTaken(name, canonical::NameTakenBy::Type, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ClassNameTaken, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Eq");
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "class Eq a where")),
            (false, range_of(source, "type Eq\n  = Eq")),
        ]
    );
}

/// Two classes of one name are an error, under the second with the first labelled.
///
/// Mutation-checked by never recording a class in `declare_classes`' `first`.
#[test]
fn two_classes_of_one_name_are_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

        class Eq a where
          same : a -> a -> Bool
    "#};
    let errors = class_errors(source);
    let [error @ canonical::Error::ClassNameTaken(name, canonical::NameTakenBy::Class, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ClassNameTaken, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Eq");
    assert_eq!(
        label_ranges(error),
        vec![
            (true, nth_range(source, "class Eq a where", 1)),
            (false, nth_range(source, "class Eq a where", 0)),
        ]
    );
}

/// A class head that is not a name applied to one variable is an error under the head.
///
/// Mutation-checked by dropping the `InvalidClassHead` push in `declare_classes`: the
/// class is then dropped with no error at all.
#[test]
fn a_class_head_over_two_variables_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Same a b where
          same : a -> b -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::InvalidClassHead(_)] => {
            assert_eq!(sole_label(error), range_of(source, "Same a b"));
        }
        other => panic!("expected one InvalidClassHead, got {:?}", other),
    }
}

/// A constraint on something other than one type variable is an error under the
/// constraint.
///
/// Mutation-checked by dropping the `ConstraintNotOnVariable` push in `constraints`.
#[test]
fn a_constraint_on_a_concrete_type_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool

        class Eq Int => Same a where
          same : a -> a -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::ConstraintNotOnVariable(_)] => {
            assert_eq!(sole_label(error), range_of(source, "Eq Int"));
        }
        other => panic!("expected one ConstraintNotOnVariable, got {:?}", other),
    }
}

/// Two members of one name are an error, under the second with the first labelled.
///
/// Mutation-checked by never recording a member in `class_signature`'s `first`.
#[test]
fn a_member_declared_twice_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Eq a where
          eq : a -> a -> Bool
          eq : a -> Bool
    "#};
    let errors = class_errors(source);
    let [error @ canonical::Error::MemberDeclaredTwice(name, _, _)] = errors.as_slice() else {
        panic!("expected one MemberDeclaredTwice, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "eq");
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "eq : a -> Bool")),
            (false, range_of(source, "eq : a -> a -> Bool")),
        ]
    );
}

/// `Class(..)` in an import list is an error under the entry: a class has no
/// constructors to bring in.
///
/// Mutation-checked by dropping the class lookup in `process_import`'s `Public` arm: the
/// entry is then `UnionNotFound`.
#[test]
fn an_import_of_a_class_with_constructors_is_an_error() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    publish(EQ, &mut interfaces);

    let source = indoc::indoc! {r#"
        module K exposing ()

        import E exposing (Eq(..))
    "#};
    let errors =
        canonicalize_with_interfaces(source, &interfaces).expect_err("the import is rejected");
    let [error @ canonical::Error::EnvironmentErrors(..)] = errors.as_slice() else {
        panic!("expected one EnvironmentErrors, got {:?}", errors);
    };
    assert_eq!(
        error.message(),
        "`Eq` is a class, and a class has no constructors to import"
    );
    assert_eq!(sole_label(error), range_of(source, "Eq(..)"));
}

/// A superclass that names no class is an error under the constraint.
///
/// Mutation-checked by dropping the `ClassNotFound` push in `constraints`.
#[test]
fn a_superclass_naming_no_class_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Missing a => Same a where
          same : a -> a -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::ClassNotFound(name, _)] => {
            assert_eq!(name.as_str(), "Missing");
            assert_eq!(sole_label(error), range_of(source, "Missing a"));
        }
        other => panic!("expected one ClassNotFound, got {:?}", other),
    }
}

/// An instance whose class names no class is an error under the head.
///
/// Mutation-checked by dropping the `ClassNotFound` push in `instance_head`: the
/// instance is then dropped with no error at all.
#[test]
fn an_instance_of_no_class_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Colour
          = Red

        instance Missing Colour where
          same x y =
            True
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::ClassNotFound(name, _)] => {
            assert_eq!(name.as_str(), "Missing");
            assert_eq!(sole_label(error), range_of(source, "Missing Colour"));
        }
        other => panic!("expected one ClassNotFound, got {:?}", other),
    }
}

/// `Comparable`, declared in a module of its own name, beside the `Order` its member
/// returns.
const COMPARABLE: &str = indoc::indoc! {r#"
    module Comparable exposing (Comparable, Order(..))

    type Order
      = LT
      | EQ
      | GT

    class Comparable a where
      compare : a -> a -> Order
"#};

/// `Colour`, declared in a module of its own name.
const COLOUR: &str = indoc::indoc! {r#"
    module Colour exposing (Colour(..))

    type Colour
      = Red
      | Blue
"#};

/// An instance is legal in the module declaring its class, and in the module declaring
/// its type.
///
/// Mutation-checked by comparing the instance's module against the class's only in
/// `do_instances`: the instance in `Colour` is then the orphan error.
#[test]
fn an_instance_beside_its_class_or_its_type_resolves() {
    let mut interfaces = scalar_interfaces();
    publish(COLOUR, &mut interfaces);

    let with_class = indoc::indoc! {r#"
        module Comparable exposing (Comparable, Order(..))

        import Colour exposing (Colour)

        type Order
          = EQ

        class Comparable a where
          compare : a -> a -> Order

        instance Comparable Colour where
          compare a b =
            EQ
    "#};
    let module = canonicalize_with_interfaces(with_class, &interfaces)
        .expect("an instance beside its class resolves");
    assert_eq!(module.instances.len(), 1);

    let mut interfaces = scalar_interfaces();
    publish(COMPARABLE, &mut interfaces);
    let with_type = indoc::indoc! {r#"
        module Colour exposing (Colour(..))

        import Comparable exposing (Comparable, Order(..))

        type Colour
          = Red

        instance Comparable Colour where
          compare a b =
            EQ
    "#};
    let module = canonicalize_with_interfaces(with_type, &interfaces)
        .expect("an instance beside its type resolves");
    assert_eq!(module.instances.len(), 1);
}

/// An instance in a third module is the orphan error, which names both modules the
/// instance may go in.
///
/// Mutation-checked by accepting every instance in `do_instances`'s orphan check.
#[test]
fn an_instance_in_a_third_module_is_an_orphan() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    publish(COMPARABLE, &mut interfaces);
    publish(COLOUR, &mut interfaces);

    let source = indoc::indoc! {r#"
        module App exposing ()

        import Colour exposing (Colour)
        import Comparable exposing (Comparable, Order(..))

        instance Comparable Colour where
          compare a b =
            EQ
    "#};
    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("an orphan instance is rejected");
    let [error @ canonical::Error::OrphanInstance(..)] = errors.as_slice() else {
        panic!("expected one OrphanInstance, got {:?}", errors);
    };
    assert_eq!(
        error.message(),
        "`Comparable` is declared in `Comparable` and `Colour` in `Colour`; an instance may go in either"
    );
    let labels = error.labels();
    assert_eq!(labels.len(), 1, "{:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        range_of(source, "instance Comparable Colour where")
    );
    assert_eq!(
        labels[0].message,
        "declare this instance in `Comparable` or in `Colour`"
    );
}

/// An instance for a tuple is legal only beside its class.
///
/// Mutation-checked by letting a head no module declares pass `do_instances`' orphan
/// check.
#[test]
fn a_tuple_instance_away_from_its_class_is_an_orphan() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    publish(COMPARABLE, &mut interfaces);

    let source = indoc::indoc! {r#"
        module App exposing ()

        import Comparable exposing (Comparable, Order(..))

        instance Comparable (a, b) where
          compare x y =
            EQ
    "#};
    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("a tuple instance away from its class is rejected");
    let [error @ canonical::Error::OrphanInstance(instance, _)] = errors.as_slice() else {
        panic!("expected one OrphanInstance, got {:?}", errors);
    };
    assert_eq!(instance.head, canonical::HeadName::TwoTuple);
    assert_eq!(
        sole_label(error),
        range_of(source, "instance Comparable (a, b) where")
    );
    assert_eq!(
        error.labels()[0].message,
        "declare this instance in `Comparable`"
    );
}

/// Two instances of one class for one type in one module: the second is the error, and
/// the first is labelled.
///
/// Mutation-checked by never recording an instance in `do_instances`'s `declared`.
#[test]
fn two_instances_of_one_class_for_one_type_are_a_duplicate() {
    let source = with_eq_instance("  eq x y =\n    True\n  neq x y =\n    False\n")
        + "\ninstance Eq Colour where\n  eq x y =\n    False\n  neq x y =\n    True\n";
    let errors = class_errors(&source);
    let [error @ canonical::Error::DuplicateInstance(..)] = errors.as_slice() else {
        panic!("expected one DuplicateInstance, got {:?}", errors);
    };
    assert_eq!(
        label_ranges(error),
        vec![
            (true, nth_range(&source, "instance Eq Colour where", 1)),
            (false, nth_range(&source, "instance Eq Colour where", 0)),
        ]
    );
}

/// An instance reaches every module that can reach its declaring module through
/// imports, whatever any `exposing` list says: `A` exposes nothing, `B` imports `A` and
/// exposes nothing, and `C`, importing only `B`, has `A`'s instance in scope and
/// publishes it in turn. Reached by two routes, it is in scope once.
///
/// Mutation-checked by publishing only the module's own instances in `to_interface`
/// (`C` then has nothing in scope), and by dropping the check in
/// `insert_imported_instance` (`D` then has it twice).
#[test]
fn an_instance_reaches_a_module_through_its_imports_transitively() {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module A exposing ()

            type Colour
              = Red

            class Eq a where
              eq : a -> a -> Bool

            instance Eq Colour where
              eq x y =
                True
        "#},
        &mut interfaces,
    );
    publish(
        "module B exposing ()\n\nimport A\n\nb : Int\nb =\n  1\n",
        &mut interfaces,
    );

    let c = canonicalize_with_interfaces(
        "module C exposing ()\n\nimport B\n\nc : Int\nc =\n  1\n",
        &interfaces,
    )
    .expect("C canonicalizes");

    let a_instance = |instances: &[canonical::PublishedInstance]| {
        instances
            .iter()
            .filter(|published| {
                published.signature.class == test_qual("A.Eq")
                    && published.signature.head
                        == canonical::InstanceHead::Type(test_qual("A.Colour"), vec![])
                    && published.signature.module.name().as_str() == "A"
            })
            .count()
    };
    assert_eq!(a_instance(&c.imported_instances), 1, "in C's scope");
    assert_eq!(
        a_instance(&c.to_interface(None).instances),
        1,
        "in C's interface"
    );

    let d = canonicalize_with_interfaces(
        "module D exposing ()\n\nimport A\nimport B\n\nd : Int\nd =\n  1\n",
        &interfaces,
    )
    .expect("D canonicalizes");
    assert_eq!(d.imported_instances.len(), 1, "{:?}", d.imported_instances);
}

/// An instance of a class with a superclass needs an instance of the superclass for the
/// same type.
///
/// Mutation-checked by dropping the superclass loop in `do_instances`.
#[test]
fn an_instance_without_its_superclass_instance_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Order
          = EQ

        type Colour
          = Red

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Comparable a where
          compare : a -> a -> Order

        instance Comparable Colour where
          compare x y =
            EQ
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::MissingSuperclassInstance(instance, superclass, _)] => {
            assert_eq!(instance.class, test_qual("Test.Comparable"));
            assert_eq!(*superclass, test_qual("Test.Eq"));
            assert_eq!(
                instance.head,
                canonical::HeadName::Type(test_qual("Test.Colour"))
            );
            assert_eq!(
                sole_label(error),
                range_of(source, "instance Comparable Colour where")
            );
        }
        other => panic!("expected one MissingSuperclassInstance, got {:?}", other),
    }
}

/// `Eq`, declared in a module of its own name.
const EQ: &str = indoc::indoc! {r#"
    module E exposing (Eq)

    class Eq a where
      eq : a -> a -> Bool
"#};

/// A module declaring `Comparable` with `Eq` as its superclass, and an instance of it for
/// the `Colour` that `T` declares.
const COMPARABLE_COLOUR: &str = indoc::indoc! {r#"
    module K exposing ()

    import E exposing (Eq)
    import T exposing (Colour)

    class Eq a => Comparable a where
      compare : a -> a -> Bool

    instance Comparable Colour where
      compare x y =
        True
"#};

/// `T`, declaring `Colour` and an `Eq` instance for it whose bindings are `bindings`.
fn colour_with_eq(bindings: &str) -> String {
    format!(
        "{}{}",
        indoc::indoc! {r#"
            module T exposing (Colour)

            import E exposing (Eq)

            type Colour
              = Red

            instance Eq Colour where
        "#},
        bindings
    )
}

/// A superclass instance declared in an imported module satisfies an instance of the
/// subclass: `T` declares `instance Eq Colour`, and `K`'s `instance Comparable Colour`
/// is accepted on the strength of it.
///
/// Mutation-checked by leaving the imported instances out of `do_instances`' `in_scope`:
/// `K` is then rejected with `MissingSuperclassInstance`.
#[test]
fn an_imported_instance_satisfies_a_superclass() {
    let mut interfaces = scalar_interfaces();
    publish(EQ, &mut interfaces);
    publish(&colour_with_eq("  eq x y =\n    True\n"), &mut interfaces);

    let module = canonicalize_with_interfaces(COMPARABLE_COLOUR, &interfaces)
        .unwrap_or_else(|errors| panic!("expected K to canonicalize, got {:?}", errors));
    assert_eq!(module.instances.len(), 1);
}

/// A superclass instance its module wrote and could not keep is not reported missing in
/// an importer: `T`'s `instance Eq Colour` binds a name `Eq` has no member of, which
/// `T` reports, and `K`'s `instance Comparable Colour` says nothing more about it.
///
/// Mutation-checked by taking `MissingSuperclassInstance` off `without_restated`'s list:
/// `K` is then rejected with it.
#[test]
fn a_superclass_instance_that_failed_in_its_own_module_is_not_reported_missing() {
    let mut interfaces = scalar_interfaces();
    publish(EQ, &mut interfaces);

    let t = colour_with_eq("  eq x y =\n    True\n  extra x =\n    True\n");
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(&t, &interfaces);
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::InstanceBindingNotMember(..)]
        ),
        "got {:?}",
        errors
    );
    let interface = module.to_interface(None);
    interfaces.insert(interface.module_name.name().clone(), interface);

    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(COMPARABLE_COLOUR, &interfaces);
    assert!(errors.is_empty(), "got {:?}", errors);
}

/// The `VarForeign` a value's body is, when it is one.
fn foreign_body(module: &canonical::Module, name: &str) -> QualName {
    let Some(canonical::Value::TypedValue { body, .. }) = module.values.get(&name.into()) else {
        panic!("`{}` is an annotated value", name);
    };
    match &body.kind {
        canonical::ExpressionKind::Apply(callee, _, _) => match &callee.kind {
            canonical::ExpressionKind::Apply(callee, _, _) => match &callee.kind {
                canonical::ExpressionKind::VarForeign(qname, _, _) => qname.clone(),
                other => panic!("expected a foreign value, got {:?}", other),
            },
            other => panic!("expected an application, got {:?}", other),
        },
        other => panic!("expected an application, got {:?}", other),
    }
}

/// A member is callable by its bare name where the import list names its class, by its
/// bare name where the import list names it alone, and qualified with neither.
///
/// Mutation-checked by inserting the class without its members in
/// `insert_foreign_class` (the import naming the class fails), and by dropping the
/// member lookup of `process_import`'s `Lower` arm (the import naming the member fails).
#[test]
fn a_member_is_callable_wherever_its_class_or_it_is_imported() {
    let mut interfaces = scalar_interfaces();
    publish(COMPARABLE, &mut interfaces);
    let compare = test_qual("Comparable.compare");

    for source in [
        "module App exposing ()\n\nimport Comparable exposing (Comparable, Order)\n\nuse : Int -> Order\nuse x =\n  compare x x\n",
        "module App exposing ()\n\nimport Comparable exposing (compare, Order)\n\nuse : Int -> Order\nuse x =\n  compare x x\n",
        "module App exposing ()\n\nimport Comparable exposing (Order)\n\nuse : Int -> Order\nuse x =\n  Comparable.compare x x\n",
    ] {
        let module = canonicalize_with_interfaces(source, &interfaces)
            .unwrap_or_else(|errors| panic!("{} got {:?}", source, errors));
        assert_eq!(foreign_body(&module, "use"), compare, "{}", source);
    }
}

/// A member listed on its own in its module's header is an error under the entry.
///
/// Mutation-checked by dropping the `MemberExposedAlone` check in `do_exports`.
#[test]
fn a_header_listing_a_member_alone_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (same)

        class Same a where
          same : a -> a -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::MemberExposedAlone(member, class, _)] => {
            assert_eq!(member.as_str(), "same");
            assert_eq!(class.as_str(), "Same");
            assert_eq!(sole_label(error), nth_range(source, "same", 0));
        }
        other => panic!("expected one MemberExposedAlone, got {:?}", other),
    }
}

/// `Class(..)` in a module's header is an error under the entry.
///
/// Mutation-checked by answering `UnionPublic` for a class in `do_exports`.
#[test]
fn a_header_exposing_a_class_with_constructors_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Same(..))

        class Same a where
          same : a -> a -> Bool
    "#};
    match class_errors(source).as_slice() {
        [error @ canonical::Error::ClassExposedWithConstructors(name, _)] => {
            assert_eq!(name.as_str(), "Same");
            assert_eq!(sole_label(error), range_of(source, "Same(..)"));
        }
        other => panic!("expected one ClassExposedWithConstructors, got {:?}", other),
    }
}

/// A class a module only imported may not be exposed by it, and the entry is an error
/// under it while the module's own class beside it is exposed.
///
/// Mutation-checked by accepting every class `find_class` answers for in `do_exports`:
/// the module canonicalizes.
#[test]
fn a_header_exposing_an_imported_class_is_an_error() {
    use zelkova_compiler::PhaseError;

    let mut interfaces = scalar_interfaces();
    publish(EQ, &mut interfaces);

    let source = indoc::indoc! {r#"
        module K exposing (Comparable, Eq)

        import E exposing (Eq)

        class Eq a => Comparable a where
          compare : a -> a -> Bool
    "#};
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);
    let [error @ canonical::Error::ExportNotFound(name, canonical::ExportType::Class, _, _)] =
        errors.as_slice()
    else {
        panic!("expected one ExportNotFound, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Eq");
    assert_eq!(
        error.message(),
        "`Eq` is exposed by this module but no class of that name is declared in it"
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, nth_range(source, "Eq", 0))]
    );
    let interface = module.to_interface(None);
    assert!(interface.classes.contains_key(&"Comparable".into()));
    assert!(!interface.classes.contains_key(&"Eq".into()));
}

/// An `infix` declaration may name a member of a class its module declares, and a use
/// of the operator in that module names the member.
///
/// Mutation-checked by dropping the member half of `do_infixes`' existence check.
#[test]
fn an_infix_may_name_a_member_of_a_class_of_its_module() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        infix non 4 (===) = same

        class Same a where
          same : a -> a -> Bool

        use : Int -> Bool
        use x =
          x === x
    "#};
    let module = canonicalize_with_scalars(source).expect("the module canonicalizes");
    assert_eq!(module.infixes[&"===".into()].function_name.as_str(), "same");
}

/// An exposed operator over a member of an exposed class is not held to the annotation rule
/// `do_exports` applies to a function: the member is not among the module's `values`, so
/// the module canonicalizes, and the interface carries the class (where an importer finds
/// the member's type) and the operator, with no `infix_functions` entry.
///
/// Mutation-checked by making `unannotated_declaration` answer `Some` for a name that is
/// not among `values`: the module is then an `ExportedValueNotAnnotated` error.
#[test]
fn an_exposed_operator_over_a_class_member_is_not_an_annotation_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Cls, (+++))

        class Cls a where
          add : a -> a -> a

        infix left 6 (+++) = add
    "#};
    let module = canonicalize_standalone(source).expect("the module canonicalizes");
    let interface = module.to_interface(None);
    assert!(interface.classes.contains_key(&"Cls".into()));
    assert!(interface.infixes.contains_key(&"+++".into()));
    assert!(interface.infix_functions.is_empty());
}

/// A facade holds signatures only, so a class and an instance in one are each an error
/// under its head line.
///
/// Mutation-checked by dropping each of the two `errors.extend` calls for a facade's
/// classes and instances in `canonicalize_recovering`: the matching error goes missing.
#[test]
fn a_facade_declaring_a_class_or_an_instance_is_an_error() {
    let source = indoc::indoc! {r#"
        module foreign Test exposing ()

        class Same a where
          same : a -> a -> Bool

        instance Same Int where
          same x y =
            True
    "#};
    match class_errors(source).as_slice() {
        [
            class @ canonical::Error::ClassDeclared(_),
            instance @ canonical::Error::InstanceDeclared(_),
        ] => {
            assert_eq!(sole_label(class), range_of(source, "class Same a where"));
            assert_eq!(
                sole_label(instance),
                range_of(source, "instance Same Int where")
            );
        }
        other => panic!(
            "expected ClassDeclared and InstanceDeclared, got {:?}",
            other
        ),
    }
}

/// A member shares the value namespace of its module: a top-level declaration of its
/// name is an error under the member, with the declaration labelled.
///
/// Mutation-checked by dropping the top-level half of `member_clashes`.
#[test]
fn a_member_and_a_value_of_one_name_are_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        same : Int
        same =
          1
    "#};
    let errors = class_errors(source);
    let [error @ canonical::Error::MemberNameTaken(member, class, None, _, _)] = errors.as_slice()
    else {
        panic!("expected one MemberNameTaken, got {:?}", errors);
    };
    assert_eq!(member.as_str(), "same");
    assert_eq!(class.as_str(), "Same");
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "same : a -> a -> Bool")),
            (false, range_of(source, "same : Int\nsame =\n  1")),
        ]
    );
}

/// A member and a value only a failed chunk declares are one name too: the error is the
/// same, and its second label is where the first chunk naming the value was written, since
/// nothing of the value parsed to span.
///
/// Mutation-checked by replacing the `unparsed` arm of `member_clashes` with `None` (no
/// error is reported and the assertion on the errors goes red), and by taking `last()` of
/// the chunks instead of `first()` (the label starts at the second chunk).
#[test]
fn a_member_and_a_value_only_a_failed_chunk_declares_are_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        same = = 1

        other : Int
        other = 1

        same = = 2
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_partly_parsed(source, &HashMap::from([basics_interface()]));

    let [error @ canonical::Error::MemberNameTaken(member, class, None, _, _)] = errors.as_slice()
    else {
        panic!("expected one MemberNameTaken, got {:?}", errors);
    };
    assert_eq!(member.as_str(), "same");
    assert_eq!(class.as_str(), "Same");
    let labels = label_ranges(error);
    assert_eq!(labels.len(), 2, "got {:?}", labels);
    assert_eq!(labels[0], (true, range_of(source, "same : a -> a -> Bool")));
    assert!(!labels[1].0);
    assert_eq!(
        labels[1].1.start,
        source
            .find("same = = 1")
            .expect("source holds the first chunk"),
        "the clash points at the first chunk naming the value"
    );
}

// ── LANG-70: an annotation's constraints, resolved and kept ──

/// The module the annotation tests below write one declaration into: `Eq` and
/// `Comparable`, each declared.
fn with_classes(declaration: &str) -> String {
    format!(
        "{}\n{}",
        indoc::indoc! {r#"
            module Test exposing ()

            class Eq a where
              eq : a -> a -> Bool

            class Comparable a where
              lt : a -> a -> Bool
        "#},
        declaration
    )
}

/// A constraint naming a class nothing declares is an error naming it, with the caret
/// under the constraint and not under the annotation.
///
/// Mutation-checked by resolving no annotation's context in `annotation` (handing
/// `classes::constraints` no context): the module then canonicalizes and
/// `class_errors` panics.
#[test]
fn an_annotation_constraint_naming_no_class_is_an_error() {
    let source = with_classes(indoc::indoc! {r#"
        min : Nonsense a => a -> a -> a
        min x y =
          x
    "#});
    match class_errors(&source).as_slice() {
        [error @ canonical::Error::ClassNotFound(name, _)] => {
            assert_eq!(name.as_str(), "Nonsense");
            assert_eq!(sole_label(error), range_of(&source, "Nonsense a"));
        }
        other => panic!("expected one ClassNotFound, got {:?}", other),
    }
}

/// A constraint has exactly one argument, and it is a type variable: a concrete type, an
/// applied type and two arguments are each an error under the constraint.
///
/// Mutation-checked by resolving no annotation's context in `annotation`: each module
/// then canonicalizes and `class_errors` panics.
#[test]
fn an_annotation_constraint_not_on_one_variable_is_an_error() {
    for constraint in ["Comparable Int", "Comparable (Maybe a)", "Comparable a b"] {
        let source = with_classes(&format!("f : {} => a -> a\nf x =\n  x\n", constraint));
        match class_errors(&source).as_slice() {
            [error @ canonical::Error::ConstraintNotOnVariable(_)] => {
                assert_eq!(sole_label(error), range_of(&source, constraint));
            }
            other => panic!(
                "expected one ConstraintNotOnVariable for `{}`, got {:?}",
                constraint, other
            ),
        }
    }
}

/// A constraint on a variable the annotated type does not mention is an error naming the
/// variable, with the caret under it.
///
/// Mutation-checked by accepting every variable in `classes::constraints`' bound check
/// (`bound.contains(&variable) || true`): the module then canonicalizes and
/// `class_errors` panics.
#[test]
fn an_annotation_constraint_on_a_variable_its_type_does_not_mention_is_an_error() {
    use zelkova_compiler::PhaseError;

    let source = with_classes(indoc::indoc! {r#"
        f : Eq b => a -> a
        f x =
          x
    "#});
    match class_errors(&source).as_slice() {
        [error @ canonical::Error::ConstraintVariableNotInType(name, _)] => {
            assert_eq!(name.as_str(), "b");
            assert_eq!(
                error.message(),
                "the type variable `b` is constrained, but the annotated type does not mention it"
            );
            let written = range_of(&source, "b =>").start;
            assert_eq!(sole_label(error), written..written + 1);
        }
        other => panic!("expected one ConstraintVariableNotInType, got {:?}", other),
    }
}

/// Every bad constraint of one context is reported, each at its own span.
///
/// Mutation-checked by resolving no annotation's context in `annotation`: the module
/// then canonicalizes and `class_errors` panics.
#[test]
fn every_bad_constraint_of_an_annotation_is_reported() {
    let source = with_classes(indoc::indoc! {r#"
        f : (Missing a, Eq Int, Eq b) => a -> a
        f x =
          x
    "#});
    let errors = class_errors(&source);
    let [
        missing @ canonical::Error::ClassNotFound(..),
        concrete @ canonical::Error::ConstraintNotOnVariable(_),
        unmentioned @ canonical::Error::ConstraintVariableNotInType(..),
    ] = errors.as_slice()
    else {
        panic!("expected three errors, got {:?}", errors);
    };
    assert_eq!(sole_label(missing), range_of(&source, "Missing a"));
    assert_eq!(sole_label(concrete), range_of(&source, "Eq Int"));
    let written = range_of(&source, "b)").start;
    assert_eq!(sole_label(unmentioned), written..written + 1);
}

/// The byte range `constraint` was written at.
fn constraint_range(constraint: &canonical::Constraint) -> std::ops::Range<usize> {
    constraint
        .span
        .span()
        .expect("a constraint read from source has a span")
        .to_range()
}

/// A context naming declared classes resolves, and is on the canonical value beside the
/// type: each constraint's class, its variable and where it was written, in order. A
/// constraint repeated, and one a superclass already implies, are legal.
///
/// Mutation-checked by building every `Value::TypedValue`'s `context` as empty in
/// `value_declaration`: the destructuring panics.
#[test]
fn an_annotation_context_is_on_the_canonical_value() {
    let source = with_classes(indoc::indoc! {r#"
        lookup : (Comparable k, Eq v, Eq v) => k -> v -> Bool
        lookup key value =
          True
    "#});
    let module = canonicalize_with_scalars(&source).expect("the module canonicalizes");

    let Some(canonical::Value::TypedValue { context, .. }) = module.values.get(&"lookup".into())
    else {
        panic!("expected a TypedValue for `lookup`");
    };
    let [comparable, eq, again] = context.as_slice() else {
        panic!("expected three constraints, got {:?}", context);
    };
    assert_eq!(comparable.class, test_qual("Test.Comparable"));
    assert_eq!(comparable.variable.as_str(), "k");
    assert_eq!(
        constraint_range(comparable),
        range_of(&source, "Comparable k")
    );
    assert_eq!(eq.class, test_qual("Test.Eq"));
    assert_eq!(eq.variable.as_str(), "v");
    assert_eq!(constraint_range(eq), nth_range(&source, "Eq v", 0));
    assert_eq!(constraint_range(again), nth_range(&source, "Eq v", 1));
}

/// A declaration whose body fails and whose annotation does not is broken with its
/// context, and the interface publishes that context with its type.
///
/// Mutation-checked by building every `Broken`'s `context` as empty in `Broken::of`:
/// the destructuring panics.
#[test]
fn a_broken_declaration_keeps_its_annotation_context() {
    let source = indoc::indoc! {r#"
        module Test exposing (f)

        class Eq a where
          eq : a -> a -> Bool

        f : Eq a => a -> a
        f x y =
          x
    "#};
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::BindingPatternsInvalidLen(_)]
        ),
        "got {:?}",
        errors
    );

    let [broken] = module.broken.as_slice() else {
        panic!("expected one broken declaration, got {:?}", module.broken);
    };
    let [eq] = broken.context.as_slice() else {
        panic!("expected one constraint, got {:?}", broken.context);
    };
    assert_eq!(eq.class, test_qual("Test.Eq"));

    let interface = module.to_interface(None);
    let [published] = interface.values[&"f".into()].context.as_slice() else {
        panic!("expected `f` published with one constraint");
    };
    assert_eq!(published.class, test_qual("Test.Eq"));
}

/// A constraint may name a variable the annotated type mentions only inside an applied
/// type, or only inside a tuple: either is a variable of the type, and the context lands
/// on the canonical value.
///
/// Mutation-checked by emptying the `Unqualified` arm, then the `Tuple` arm, of
/// `classes::written_variables`: `same`, then `first`, is reported with
/// `ConstraintVariableNotInType` and `canonicalize_with_scalars` returns the error.
#[test]
fn a_constraint_on_a_variable_inside_an_applied_type_or_a_tuple_resolves() {
    let source = with_classes(indoc::indoc! {r#"
        type Box a = Box a

        same : Eq a => Box a -> Box a -> Bool
        same x y =
          True

        first : Comparable b => (b, Int) -> Bool
        first pair =
          True
    "#});
    let module = canonicalize_with_scalars(&source).expect("the module canonicalizes");

    for (name, class, variable) in [("same", "Test.Eq", "a"), ("first", "Test.Comparable", "b")] {
        let Some(canonical::Value::TypedValue { context, .. }) = module.values.get(&name.into())
        else {
            panic!("expected a TypedValue for `{}`", name);
        };
        let [constraint] = context.as_slice() else {
            panic!("expected one constraint on `{}`, got {:?}", name, context);
        };
        assert_eq!(constraint.class, test_qual(class));
        assert_eq!(constraint.variable.as_str(), variable);
    }
}

/// A declaration whose context fails is broken with no annotation at all: it is not a
/// value of the module, its broken entry carries neither type nor context, and the
/// interface does not publish it. Keeping the type with the bad constraints dropped would
/// publish a constrained function as an unconstrained one.
///
/// Mutation-checked by having `value_declaration` push a failed annotation's errors onto
/// `unresolved` and carry on with `Annotation::Canonical(tpe, Vec::new())` whenever the
/// type itself canonicalizes: the `ClassNotFound` is still reported, `f` is a value of
/// the module, and the `broken` destructuring panics.
#[test]
fn a_declaration_whose_context_fails_is_broken_without_its_annotation() {
    let source = with_classes(indoc::indoc! {r#"
        f : Nonsense a => a -> a
        f x =
          x
    "#});
    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(&source, &scalar_interfaces());
    assert!(
        matches!(errors.as_slice(), [canonical::Error::ClassNotFound(..)]),
        "got {:?}",
        errors
    );

    let [broken] = module.broken.as_slice() else {
        panic!("expected one broken declaration, got {:?}", module.broken);
    };
    assert_eq!(broken.name.as_str(), "f");
    assert_eq!(broken.tpe, None);
    assert!(broken.context.is_empty(), "got {:?}", broken.context);
    assert!(!module.values.contains_key(&"f".into()));
    assert!(module.incomplete);

    let interface = module.to_interface(None);
    assert!(!interface.values.contains_key(&"f".into()));
}

/// `Eq` and a function constrained by it, declared in a module of its own name.
const CLASSES: &str = indoc::indoc! {r#"
    module Classes exposing (Eq, same)

    class Eq a where
      eq : a -> a -> Bool

    same : Eq a => a -> a -> Bool
    same x y =
      eq x y
"#};

/// A class imported from another module resolves through the import, to the class that
/// module declared, and the interface the importer is canonicalized against carries the
/// exporting module's constrained function with its context.
///
/// Mutation-checked by publishing every value with an empty `context` in
/// `Module::declared_signature`, which turns the interface assertion red; and by
/// resolving no annotation's context in `annotation`, which turns the importer's
/// assertion red.
#[test]
fn an_imported_class_resolves_and_its_constrained_function_carries_its_context() {
    let mut interfaces = scalar_interfaces();
    publish(CLASSES, &mut interfaces);

    let [published] = interfaces[&"Classes".into()].values[&"same".into()]
        .context
        .as_slice()
    else {
        panic!("expected `same` published with one constraint");
    };
    assert_eq!(published.class, test_qual("Classes.Eq"));
    assert_eq!(published.variable.as_str(), "a");

    let importer = indoc::indoc! {r#"
        module Main exposing (alike)

        import Classes exposing (Eq, same)

        alike : Eq b => b -> Bool
        alike x =
          same x x
    "#};
    let module =
        canonicalize_with_interfaces(importer, &interfaces).expect("the importer canonicalizes");
    let Some(canonical::Value::TypedValue { context, .. }) = module.values.get(&"alike".into())
    else {
        panic!("expected a TypedValue for `alike`");
    };
    let [eq] = context.as_slice() else {
        panic!("expected one constraint, got {:?}", context);
    };
    assert_eq!(eq.class, test_qual("Classes.Eq"));
    assert_eq!(eq.variable.as_str(), "b");
}

/// A constrained function behind an exposed operator, itself not exposed by name, carries
/// its context in `Interface::infix_functions`.
///
/// Mutation-checked by publishing every value with an empty `context` in
/// `Module::declared_signature`: the destructuring panics.
#[test]
fn a_constrained_function_behind_an_exposed_operator_carries_its_context() {
    let source = indoc::indoc! {r#"
        module Test exposing (Eq, (===))

        infix non 4 (===) = same

        class Eq a where
          eq : a -> a -> Bool

        same : Eq a => a -> a -> Bool
        same x y =
          eq x y
    "#};
    let module = canonicalize_with_scalars(source).expect("the module canonicalizes");
    let interface = module.to_interface(None);

    assert!(!interface.values.contains_key(&"same".into()));
    let [eq] = interface.infix_functions[&"same".into()].context.as_slice() else {
        panic!("expected `same` behind `===` with one constraint");
    };
    assert_eq!(eq.class, test_qual("Test.Eq"));
    assert_eq!(eq.variable.as_str(), "a");
}

// ── LANG-83: a derivation is checked, and a `derived` instance has its members ──

/// A module header and the types the derivation tests below derive for.
const DERIVATION_TYPES: &str = indoc::indoc! {r#"
    module Test exposing ()

    type Colour
      = Red
      | Green

    type Box a
      = Box a

"#};

/// `DERIVATION_TYPES`, then `declarations`.
fn with_derivation(declarations: &str) -> String {
    format!("{}{}", DERIVATION_TYPES, declarations)
}

/// `Eq`, derived the way the chapter derives it.
const EQ_DERIVED: &str = indoc::indoc! {r#"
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

"#};

/// The one class error `source` is rejected with and the ranges of its labels, primary
/// first. Anything but one error is a panic, so a test cannot pass on a second error that
/// nothing looks at.
fn one_class_error(source: &str) -> (canonical::Error, Vec<(bool, std::ops::Range<usize>)>) {
    let mut errors = class_errors(source);
    assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
    let error = errors.remove(0);
    let labels = label_ranges(&error);
    (error, labels)
}

/// A derivation for a name the class does not declare is an error at the derivation.
///
/// Mutation-checked by dropping the `DerivationForNonMember` push in `class_derivations`, so
/// that the derivation is skipped without a word: the module canonicalizes and `class_errors`
/// panics.
#[test]
fn a_derivation_for_a_name_that_is_not_a_member_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived nope
            matched = True
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationForNonMember(member, class, _) = &error else {
        panic!("expected DerivationForNonMember, got {:?}", error);
    };
    assert_eq!(member.as_str(), "nope");
    assert_eq!(class.as_str(), "Eq");
    assert_eq!(labels, vec![(true, range_of(&source, "derived nope"))]);
}

/// A member whose signature returns the class variable cannot carry a derivation: the walk
/// would be asked for a third value of the type it is walking.
///
/// Mutation-checked by dropping `!mentions(result, variable)` from the walk over two values
/// in `walk_of`: `add` is then derived, the module canonicalizes and `class_errors` panics.
#[test]
fn a_derivation_on_a_member_returning_the_class_variable_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Number a where
          add : a -> a -> a

          derived add
            matched = 0
            differed _ _ = 0
            combine x y =
              x
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationSignature(member, problem, _, _) = &error else {
        panic!("expected DerivationSignature, got {:?}", error);
    };
    assert_eq!(member.as_str(), "add");
    assert_eq!(
        *problem,
        canonical::DerivationSignatureProblem::ResultMentionsClassVariable
    );
    // The derivation is where the error is, and the signature is shown beside it.
    assert_eq!(
        labels,
        vec![
            (true, range_of(&source, "derived add")),
            (false, range_of(&source, "add : a -> a -> a")),
        ]
    );
}

/// A member taking no value of the class's type cannot carry one either: it would have to
/// be built from a description of the type's constructors.
///
/// Mutation-checked by answering `Shape` where `walk_of` answers `NoClassValue`: the problem
/// assertion goes red.
#[test]
fn a_derivation_on_a_member_taking_no_class_value_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Bounded a where
          bottom : a

          derived bottom
            matched = True
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationSignature(member, problem, _, _) = &error else {
        panic!("expected DerivationSignature, got {:?}", error);
    };
    assert_eq!(member.as_str(), "bottom");
    assert_eq!(
        *problem,
        canonical::DerivationSignatureProblem::NoClassValue
    );
    assert_eq!(labels[0], (true, range_of(&source, "derived bottom")));
}

/// Any other signature is an error too: here the class value is not the first parameter.
///
/// Mutation-checked by letting any first parameter through `walk_of`'s test for the class
/// variable (`|| true`): `sized` is then derived as a walk of two values and the module
/// canonicalizes; and by swapping the derivation and the signature spans in
/// `DerivationSignature`'s `labels()` arm: the range assertion goes red.
#[test]
fn a_derivation_on_a_member_whose_first_parameter_is_not_the_class_value_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Sized a where
          sized : Int -> a -> Bool

          derived sized
            atConstructor _ = True
            combine x y =
              x
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationSignature(_, problem, _, _) = &error else {
        panic!("expected DerivationSignature, got {:?}", error);
    };
    assert_eq!(*problem, canonical::DerivationSignatureProblem::Shape);
    assert_eq!(
        labels,
        vec![
            (true, range_of(&source, "derived sized")),
            (false, range_of(&source, "sized : Int -> a -> Bool")),
        ]
    );
}

/// A derivation without `combine` is an error naming it, at the derivation.
///
/// Mutation-checked by dropping the `DerivationBindingMissing` push in `class_derivations`:
/// the module canonicalizes and `class_errors` panics.
#[test]
fn a_derivation_without_combine_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationBindingMissing(binding, member, _) = &error else {
        panic!("expected DerivationBindingMissing, got {:?}", error);
    };
    assert_eq!(binding.as_str(), "combine");
    assert_eq!(member.as_str(), "eq");
    assert_eq!(labels, vec![(true, range_of(&source, "derived eq"))]);
}

/// A binding the member's signature does not call for is an error under that binding, and
/// names what the derivation does take. `atConstructor` is not one of the two-value
/// derivation's.
///
/// Mutation-checked by dropping the `DerivationBindingUnexpected` push in
/// `class_derivations`, so that the binding is ignored: the module canonicalizes and
/// `class_errors` panics.
#[test]
fn an_extra_binding_in_a_derivation_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y

            atConstructor p =
              True
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationBindingUnexpected(binding, member, takes, _) = &error else {
        panic!("expected DerivationBindingUnexpected, got {:?}", error);
    };
    assert_eq!(binding.as_str(), "atConstructor");
    assert_eq!(member.as_str(), "eq");
    let takes: Vec<&str> = takes.iter().map(|name| name.as_str()).collect();
    assert_eq!(takes, vec!["matched", "differed", "combine"]);
    assert_eq!(labels.len(), 1);
    assert!(labels[0].0);
    let binding_text = "atConstructor p =\n      True";
    assert_eq!(labels[0].1, range_of(&source, binding_text));
}

/// A binding written twice is an error at the second, and the first is shown beside it.
///
/// Mutation-checked by never finding an earlier binding in `class_derivations`'s `written`
/// lookup: the second `matched` replaces the first and the module canonicalizes; and by
/// swapping the two spans in `DerivationBindingRepeated`'s `labels()` arm: the range
/// assertion goes red.
#[test]
fn a_repeated_binding_in_a_derivation_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y

            matched = False
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationBindingRepeated(binding, member, _, _) = &error else {
        panic!("expected DerivationBindingRepeated, got {:?}", error);
    };
    assert_eq!(binding.as_str(), "matched");
    assert_eq!(member.as_str(), "eq");
    // The repeat is where the error is, and the first is shown beside it.
    assert_eq!(
        labels,
        vec![
            (true, range_of(&source, "matched = False")),
            (false, range_of(&source, "matched = True")),
        ]
    );
}

/// A binding may be written with a parameter for each arrow of `R`, in addition to the ones
/// the walk supplies: a member at `a -> Int -> Int` has `R = Int -> Int`, and
/// `atConstructor p n = n` is the type the chapter gives `atConstructor`. The class
/// canonicalizes and the instance derived for it has a member that takes the extra parameter.
///
/// Mutation-checked by holding a binding to the walk's parameters alone in
/// `class_derivations` (`role.parameters()` for `most`): the class is rejected with
/// `DerivationBindingTakesTooMany` and `canonicalizes` panics.
#[test]
fn a_derivation_binding_may_take_a_parameter_for_each_arrow_of_the_answer() {
    let source = with_derivation(indoc::indoc! {r#"
        class HashWith a where
          hashWith : a -> Int -> Int

          derived hashWith
            atConstructor p n =
              n

            combine x y =
              x

        instance HashWith Colour where
          derived
    "#});
    let module = canonicalize_with_scalars(&source).expect("the module canonicalizes");

    let signature = &module.classes[&"HashWith".into()].signature;
    let derivation = signature
        .derivation(&"hashWith".into())
        .expect("a derivation of `hashWith`");
    assert_eq!(
        derivation.result,
        canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()))
    );
    let canonical::DerivationBindings::Single { at_constructor, .. } = &derivation.bindings else {
        panic!("a derivation over one value, got {:?}", derivation.bindings);
    };
    assert_eq!(at_constructor.arity(), 2);

    // The member generated takes the value and the extra parameter.
    let [member] = module.instances[0].bindings.as_slice() else {
        panic!("one member, got {:?}", module.instances[0].bindings);
    };
    assert_eq!(member.arity(), 2);
}

/// A binding written with more parameters than the walk supplies and `R` has arrows is an
/// error at the binding, naming how many it may take: the walk's, and one for each arrow.
/// `combine` over `Bool` has `R = Bool`, no arrow, so it takes the walk's two and no more.
///
/// Mutation-checked by never finding a binding with too many parameters in
/// `class_derivations` (`false &&` in front of the count): the module canonicalizes; and by
/// leaving the arrows of `R` out of the count (`most` as `role.parameters()`): the second
/// half, a member at `a -> Int -> Int` whose `atConstructor` is written with three parameters,
/// is reported as taking at most 1 and the count assertion goes red.
#[test]
fn a_derivation_binding_with_too_many_parameters_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y z =
              y
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationBindingTakesTooMany(binding, member, most, _) = &error else {
        panic!("expected DerivationBindingTakesTooMany, got {:?}", error);
    };
    assert_eq!(binding.as_str(), "combine");
    assert_eq!(member.as_str(), "eq");
    assert_eq!(*most, 2);
    assert_eq!(labels.len(), 1);
    assert_eq!(labels[0].1, range_of(&source, "combine x y z =\n      y"));

    // One arrow in `R` is one more parameter, and no more than that.
    let source = with_derivation(indoc::indoc! {r#"
        class HashWith a where
          hashWith : a -> Int -> Int

          derived hashWith
            atConstructor p n m =
              n

            combine x y =
              x
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationBindingTakesTooMany(binding, member, most, _) = &error else {
        panic!("expected DerivationBindingTakesTooMany, got {:?}", error);
    };
    assert_eq!(binding.as_str(), "atConstructor");
    assert_eq!(member.as_str(), "hashWith");
    assert_eq!(*most, 2);
    assert_eq!(labels.len(), 1);
    assert_eq!(
        labels[0].1,
        range_of(&source, "atConstructor p n m =\n      n")
    );
}

/// A member has at most one derivation: the second is an error, with the first beside it.
///
/// Mutation-checked by never finding an earlier derivation in `class_derivations`'s `first`
/// lookup: the second is read as the first would be and the module canonicalizes; and by
/// swapping `span` and `earlier` in `DerivationRepeated`'s `labels()` arm: the primary label
/// is then on the first derivation and the range assertion goes red.
#[test]
fn a_member_with_two_derivations_is_an_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y

          derived eq
            matched = False
            differed _ _ = False
            combine x y =
              y
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationRepeated(member, _, _) = &error else {
        panic!("expected DerivationRepeated, got {:?}", error);
    };
    assert_eq!(member.as_str(), "eq");
    // The second derivation is where the error is, and the first is shown beside it.
    assert_eq!(
        labels,
        vec![
            (true, nth_range(&source, "derived eq", 1)),
            (false, nth_range(&source, "derived eq", 0)),
        ]
    );
}

/// A class with two members and a derivation for one is an error naming the other, at the
/// class's head.
///
/// Mutation-checked by switching the coverage check in `class_derivations` off (`false &&`):
/// the module canonicalizes and `class_errors` panics.
#[test]
fn a_class_with_one_of_two_members_derived_is_an_error_naming_the_other() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool
          neq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivationIncomplete(class, left_out, _) = &error else {
        panic!("expected DerivationIncomplete, got {:?}", error);
    };
    assert_eq!(class.as_str(), "Eq");
    let left_out: Vec<&str> = left_out.iter().map(|name| name.as_str()).collect();
    assert_eq!(left_out, vec!["neq"]);
    assert_eq!(labels, vec![(true, range_of(&source, "class Eq a where"))]);
}

/// A class whose every member carries a derivation is derivable, and says so on its
/// signature and in its interface entry, with the bindings: a module that imports the class
/// reads them from there. A class with none is not derivable, and says that.
///
/// Mutation-checked by recording no derivation on the signature in `canonicalize_recovering`
/// (`signature.derivations = Vec::new()`): the `derivable()` assertion on `Eq` goes red; and by
/// publishing a class's signature without its derivations in `to_interface`: the interface
/// assertions go red.
#[test]
fn a_class_deriving_every_member_is_derivable_and_publishes_its_bindings() {
    let source = format!(
        "{}{}{}",
        "module Test exposing (Eq, Plain)\n\n",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Plain a where
              plain : a -> Bool
        "#}
    );
    let module = canonicalize_with_scalars(&source).expect("the module canonicalizes");

    let eq = &module.classes[&"Eq".into()].signature;
    assert!(eq.derivable());
    let derivation = eq.derivation(&"eq".into()).expect("a derivation of `eq`");
    assert_eq!(derivation.result, bool_t());
    assert_eq!(
        derivation.span.span().map(|span| span.to_range()),
        Some(range_of(&source, "derived eq"))
    );
    let canonical::DerivationBindings::Pair { .. } = &derivation.bindings else {
        panic!(
            "a derivation over two values, got {:?}",
            derivation.bindings
        );
    };

    let plain = &module.classes[&"Plain".into()].signature;
    assert!(!plain.derivable());
    assert!(plain.derivations.is_empty());

    let interface = module.to_interface(None);
    assert!(interface.classes[&"Eq".into()].derivable());
    assert_eq!(interface.classes[&"Eq".into()].derivations.len(), 1);
    assert!(!interface.classes[&"Plain".into()].derivable());
}

/// A member at `a -> R` carries a derivation over one value, with `atConstructor`.
///
/// Mutation-checked by reading a member at `a -> R` as a walk over two values in `walk_of`
/// (`Walk::Pair` for it): the derivation then wants `matched` and `differed`, the module is
/// rejected and `canonicalizes` panics.
#[test]
fn a_member_at_a_to_r_carries_a_derivation_over_one_value() {
    let source = with_derivation(indoc::indoc! {r#"
        class Hashable a where
          hash : a -> Int

          derived hash
            atConstructor _ = 1
            combine x y =
              x
    "#});
    let module = canonicalize_with_scalars(&source).expect("the module canonicalizes");

    let hashable = &module.classes[&"Hashable".into()].signature;
    assert!(hashable.derivable());
    assert!(hashable.walks_one_value());
    let derivation = hashable
        .derivation(&"hash".into())
        .expect("a derivation of `hash`");
    assert_eq!(derivation.result, int_t());
    assert!(matches!(
        derivation.bindings,
        canonical::DerivationBindings::Single { .. }
    ));
}

/// `derived` under a class whose declaration carries no derivation is an error naming the
/// class, at the word.
///
/// Mutation-checked by never rejecting a class in `plan` (`false &&` in front of the
/// `derivable()` test): the instance is kept, the module canonicalizes and `class_errors`
/// panics.
#[test]
fn a_derived_instance_of_a_class_with_no_derivation_is_an_error_naming_the_class() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

        instance Eq Colour where
          derived
    "#});
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivedInstanceNotDerivable(class, _) = &error else {
        panic!("expected DerivedInstanceNotDerivable, got {:?}", error);
    };
    assert_eq!(class.as_str(), "Eq");
    assert_eq!(labels, vec![(true, range_of(&source, "derived"))]);
}

/// `derived` for a scalar type is an error: a scalar has no shape for a walk to read.
///
/// Mutation-checked by switching the `scalar_of` check in `plan` off: `Int` has no union in
/// scope, the instance is dropped without an error, and `class_errors` panics.
#[test]
fn a_derived_instance_for_a_scalar_is_an_error() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            instance Eq Int where
              derived
        "#}
    ));
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivedInstanceNoShape(problem, _) = &error else {
        panic!("expected DerivedInstanceNoShape, got {:?}", error);
    };
    assert_eq!(
        *problem,
        canonical::DerivedShapeProblem::Scalar("Int".into())
    );
    // The word of the instance, the second `derived` in the source.
    assert_eq!(labels, vec![(true, nth_range(&source, "derived", 1))]);
}

/// What `source` canonicalizes to, with `Int`'s instance written beside it: the tests of what
/// a derived instance needs read the instances' contexts off the module.
fn derived_module(source: &str) -> canonical::Module {
    canonicalize_with_scalars(source)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors))
}

/// What an instance needs of its head's variables, as the class and the variable of each
/// constraint, in order.
fn context_of(instance: &canonical::Instance) -> Vec<(String, String)> {
    instance
        .signature
        .context
        .iter()
        .map(|constraint| {
            (
                constraint.class.unqualified_name().to_string(),
                constraint.variable.to_string(),
            )
        })
        .collect()
}

/// The instance of the module whose head is the type named `head`.
fn instance_for<'a>(module: &'a canonical::Module, head: &str) -> &'a canonical::Instance {
    module
        .instances
        .iter()
        .find(|instance| match &instance.signature.head {
            canonical::InstanceHead::Type(name, _) => name.unqualified_name().as_str() == head,
            _ => false,
        })
        .unwrap_or_else(|| panic!("an instance for `{}`", head))
}

fn pairs(constraints: &[(&str, &str)]) -> Vec<(String, String)> {
    constraints
        .iter()
        .map(|(class, variable)| (class.to_string(), variable.to_string()))
        .collect()
}

/// An alias can name a type of a module this one does not import. Its constructors are then
/// not in scope, and an instance derived for it is the same error as for an opaque type; with
/// the module imported, it is derived.
///
/// Mutation-checked by answering no error in `plan` for a union that is not in reach: the
/// instance is dropped with no error.
#[test]
fn a_derived_instance_for_a_type_only_an_alias_reaches_is_an_error() {
    let mut interfaces = scalar_interfaces();
    publish(
        "module Colour exposing (Colour(..))\n\ntype Colour\n  = Red\n",
        &mut interfaces,
    );
    publish(
        "module Hue exposing (Hue)\n\nimport Colour exposing (Colour)\n\ntype alias Hue = Colour\n",
        &mut interfaces,
    );
    let source = |import: &str| {
        format!(
            "module Test exposing (Eq)\n\nimport Hue exposing (Hue)\n{}\n{}instance Eq Hue where\n  derived\n",
            import, EQ_DERIVED
        )
    };

    let without = source("");
    let errors = canonicalize_with_interfaces(&without, &interfaces)
        .expect_err("expected the module to be rejected");
    let [error @ canonical::Error::DerivedInstanceNoShape(problem, _)] = errors.as_slice() else {
        panic!("expected one DerivedInstanceNoShape, got {:?}", errors);
    };
    assert_eq!(
        *problem,
        canonical::DerivedShapeProblem::NoConstructors("Colour".into())
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, nth_range(&without, "derived", 1))]
    );

    let module = canonicalize_with_interfaces(&source("import Colour\n"), &interfaces)
        .expect("a type whose module is imported is derived");
    assert_eq!(module.instances.len(), 1);
}

/// `Int` has an `Eq` instance, written out, which a variant holding one needs.
const EQ_INT: &str = indoc::indoc! {r#"
    instance Eq Int where
      eq a b =
        True

"#};

/// A derived instance for a type its module exposes without its constructors is an error: the
/// walk is read off the constructors, and there are none to read. Exposed with them, the same
/// instance is fine.
///
/// Mutation-checked by switching the check for a union with no variants in `plan` off: the
/// opaque import is derived, with no alternative to walk, and `expect_err` panics.
#[test]
fn a_derived_instance_for_a_type_imported_opaquely_is_an_error() {
    let mut interfaces = scalar_interfaces();
    publish(
        "module Colour exposing (Colour)\n\ntype Colour\n  = Red\n",
        &mut interfaces,
    );
    let source = format!(
        "module Test exposing (Eq)\n\nimport Colour exposing (Colour)\n\n{}instance Eq Colour where\n  derived\n",
        EQ_DERIVED
    );
    let errors = canonicalize_with_interfaces(&source, &interfaces)
        .expect_err("expected the module to be rejected");

    let [error @ canonical::Error::DerivedInstanceNoShape(problem, _)] = errors.as_slice() else {
        panic!("expected one DerivedInstanceNoShape, got {:?}", errors);
    };
    assert_eq!(
        *problem,
        canonical::DerivedShapeProblem::NoConstructors("Colour".into())
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, nth_range(&source, "derived", 1))]
    );

    // With its constructors exposed the same instance has a shape.
    let mut interfaces = scalar_interfaces();
    publish(
        "module Colour exposing (Colour(..))\n\ntype Colour\n  = Red\n",
        &mut interfaces,
    );
    let module = canonicalize_with_interfaces(&source, &interfaces)
        .expect("a type exposed with its constructors is derived");
    assert_eq!(module.instances.len(), 1);
}

/// A derived instance for a type imported by name alone, `exposing (Colour)`, or not at all and
/// named qualified, is accepted when the declaring module exposes `Colour(..)`: "constructors in
/// scope" is read as what the declaring module exposes and not as what the import list names
/// ([*What a derived instance requires*](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-a-derived-instance-requires)).
///
/// Mutation-checked by treating every type of another module as having no constructors in
/// `plan` (`|| declaring_module(name) != *env.module_name()` added to the test for a union with
/// no variants): both instances are rejected with `DerivedInstanceNoShape` and the first
/// assertion goes red.
#[test]
fn a_derived_instance_for_a_type_imported_by_name_is_accepted_when_its_module_exposes_the_constructors()
 {
    let mut interfaces = scalar_interfaces();
    publish(
        "module Colour exposing (Colour(..))\n\ntype Colour\n  = Red\n  | Green\n",
        &mut interfaces,
    );

    for (import, head) in [
        ("import Colour exposing (Colour)", "Colour"),
        ("import Colour", "Colour.Colour"),
    ] {
        let source = format!(
            "module Test exposing (Eq)\n\n{}\n\n{}instance Eq {} where\n  derived\n",
            import, EQ_DERIVED, head
        );
        let module = canonicalize_with_interfaces(&source, &interfaces).unwrap_or_else(|errors| {
            panic!(
                "`{}`: expected it to canonicalize, got {:?}",
                import, errors
            )
        });
        assert_eq!(module.instances.len(), 1, "`{}`", import);
        assert_eq!(module.instances[0].bindings.len(), 1, "`{}`", import);
    }
}

/// `()` has no element for a derivation over one value to begin at, so a class with such a
/// member cannot derive it. A class whose derivations walk two values can: its answer is
/// `matched`.
///
/// Mutation-checked by switching the `walks_one_value` check in `plan` off: the first source
/// canonicalizes and `one_class_error` panics; and by blaming the class's head line instead of
/// the instance's word for `UnitHasNoElement` in `plan` (`signature.span` for
/// `candidate.span`): the range assertion goes red.
#[test]
fn a_derived_unit_instance_needs_a_class_that_walks_two_values() {
    let one_value = with_derivation(indoc::indoc! {r#"
        class Hashable a where
          hash : a -> Int

          derived hash
            atConstructor _ = 1
            combine x y =
              x

        instance Hashable () where
          derived
    "#});
    let (error, labels) = one_class_error(&one_value);
    let canonical::Error::DerivedInstanceNoShape(problem, _) = &error else {
        panic!("expected DerivedInstanceNoShape, got {:?}", error);
    };
    assert_eq!(
        *problem,
        canonical::DerivedShapeProblem::UnitHasNoElement("Hashable".into())
    );
    // The word of the instance, the second `derived` in the source.
    assert_eq!(labels, vec![(true, nth_range(&one_value, "derived", 1))]);

    let two_values = with_derivation(&format!("{}instance Eq () where\n  derived\n", EQ_DERIVED));
    let module = derived_module(&two_values);
    let [instance] = module.instances.as_slice() else {
        panic!("one instance, got {:?}", module.instances);
    };
    assert_eq!(instance.signature.head, canonical::InstanceHead::Unit);
    assert!(instance.signature.context.is_empty());
    assert_eq!(instance.bindings.len(), 1);
}

/// `Box a`, holding an `a`, needs the class of `a`: one constraint on the head's variable,
/// where the word `derived` was written. A tuple needs it of each element.
///
/// Mutation-checked by adding no constraint for a variable in `reduce`: the context is empty
/// and the first assertion goes red.
#[test]
fn a_derived_instance_infers_a_constraint_on_the_variable_it_holds() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            instance Eq (Box a) where
              derived

            instance Eq (a, b) where
              derived
        "#}
    ));
    let module = derived_module(&source);

    let boxed = instance_for(&module, "Box");
    assert_eq!(context_of(boxed), pairs(&[("Eq", "a")]));
    // The constraint was not written, and its span is the word that asked for it.
    assert_eq!(
        boxed.signature.context[0]
            .span
            .span()
            .map(|span| span.to_range()),
        Some(nth_range(&source, "derived", 1))
    );

    let tuple = module
        .instances
        .iter()
        .find(|instance| matches!(instance.signature.head, canonical::InstanceHead::Tuple(_)))
        .expect("the tuple instance");
    assert_eq!(context_of(tuple), pairs(&[("Eq", "a"), ("Eq", "b")]));
}

/// A parameter no variant uses carries no constraint: the instance needs nothing of it.
///
/// Mutation-checked by constraining every variable of the head, whatever the type holds, in
/// `derive_all`: the context is `Eq a` and the assertion goes red.
#[test]
fn a_parameter_no_variant_uses_infers_no_constraint() {
    let source = with_derivation(&format!(
        "{}{}{}",
        EQ_DERIVED,
        EQ_INT,
        indoc::indoc! {r#"
            type Phantom a
              = Phantom Int

            instance Eq (Phantom a) where
              derived
        "#}
    ));
    let module = derived_module(&source);

    assert!(
        instance_for(&module, "Phantom")
            .signature
            .context
            .is_empty()
    );
}

/// A variant holding a concrete type with no instance is an error naming the variant and
/// the type, at the word `derived`, with the type's declaration shown beside it.
///
/// Mutation-checked by answering `Ok` for a type with no instance in `reduce`: the module
/// canonicalizes and `class_errors` panics.
#[test]
fn a_variant_holding_a_type_with_no_instance_is_an_error_naming_the_variant_and_the_type() {
    use zelkova_compiler::PhaseError;

    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            type Key
              = Key

            type Entry
              = Entry Key

            instance Eq Entry where
              derived
        "#}
    ));
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivedInstanceRequires(requirement, _) = &error else {
        panic!("expected DerivedInstanceRequires, got {:?}", error);
    };
    assert_eq!(requirement.class.as_str(), "Eq");
    assert_eq!(
        requirement.part,
        canonical::DerivedPart::Variant("Entry".into())
    );
    assert_eq!(requirement.argument, "Key");
    assert_eq!(requirement.missing, "Key");
    assert!(!requirement.function);

    let message = error.message();
    assert!(
        message.contains("`Entry`") && message.contains("`Key`"),
        "{}",
        message
    );

    assert_eq!(
        labels,
        vec![
            (true, nth_range(&source, "derived", 1)),
            (false, range_of(&source, "type Entry\n  = Entry Key")),
        ]
    );
}

/// A variant holding a function is that error with no fix: no instance can be declared for a
/// function type.
///
/// Mutation-checked by accepting an arrow in `reduce`: the module canonicalizes and
/// `class_errors` panics; and by dropping the `declared` label in `DerivedInstanceRequires`'s
/// `labels()` arm, or blaming no span for the error in `derive_all` (`NodeSpan::none()` for
/// `candidate.span`): the range assertion goes red.
#[test]
fn a_variant_holding_a_function_is_an_error_no_instance_can_fix() {
    let source = with_derivation(&format!(
        "{}{}{}",
        EQ_DERIVED,
        EQ_INT,
        indoc::indoc! {r#"
            type Handler
              = Handler (Int -> Int)

            instance Eq Handler where
              derived
        "#}
    ));
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivedInstanceRequires(requirement, _) = &error else {
        panic!("expected DerivedInstanceRequires, got {:?}", error);
    };
    assert_eq!(requirement.argument, "Int -> Int");
    assert!(requirement.function);
    assert_eq!(
        labels,
        vec![
            (true, nth_range(&source, "derived", 1)),
            (
                false,
                range_of(&source, "type Handler\n  = Handler (Int -> Int)")
            ),
        ]
    );
}

/// An argument that is an application needs the instance for its head and whatever that
/// instance's context asks of the arguments, down to the variables: `Maybe2 a` needs
/// `Eq (Maybe2 a)`, which asks `Eq a`, which is a constraint on the derived instance; and
/// `Maybe2 Key` needs `Eq Key`, which is missing, and the error says which type was.
///
/// Mutation-checked by not reading an instance's context in `reduce`: `Wrap`'s context is
/// empty and its assertion goes red; and by dropping the `declared` label in
/// `DerivedInstanceRequires`'s `labels()` arm: the range assertion goes red.
#[test]
fn an_argument_that_is_an_application_needs_what_its_instance_asks_of_the_arguments() {
    let declarations = format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            type Maybe2 a
              = Nothing2
              | Just2 a

            instance Eq a => Eq (Maybe2 a) where
              eq _ _ =
                True

            type Key
              = Key

            type Wrap a
              = Wrap (Maybe2 a)

            instance Eq (Wrap a) where
              derived
        "#}
    );
    let module = derived_module(&with_derivation(&declarations));
    assert_eq!(
        context_of(instance_for(&module, "Wrap")),
        pairs(&[("Eq", "a")])
    );

    let source = with_derivation(&format!(
        "{}\ntype Entry\n  = Entry (Maybe2 Key)\n\ninstance Eq Entry where\n  derived\n",
        declarations
    ));
    // `Wrap` is fine, `Entry` is the one failure.
    let errors = class_errors(&source);
    let [canonical::Error::DerivedInstanceRequires(requirement, _)] = errors.as_slice() else {
        panic!("expected one DerivedInstanceRequires, got {:?}", errors);
    };
    assert_eq!(
        requirement.part,
        canonical::DerivedPart::Variant("Entry".into())
    );
    assert_eq!(requirement.argument, "Maybe2 Key");
    assert_eq!(requirement.missing, "Key");
    // The word of `Entry`'s instance, the third `derived` of the source after the class's and
    // `Wrap`'s, and the type it is for beside it.
    assert_eq!(
        label_ranges(&errors[0]),
        vec![
            (true, nth_range(&source, "derived", 2)),
            (
                false,
                range_of(&source, "type Entry\n  = Entry (Maybe2 Key)")
            ),
        ]
    );
}

/// A variant holding a record needs what each of the record's fields needs: a field that is a
/// variable of the head is a constraint on the instance, one that is an application asks what
/// its instance asks, and a record in a record is read in turn.
///
/// Mutation-checked by accepting a record without reading its fields in `reduce` (back to
/// `Type::Record(_) => return Ok(())`): the context is empty and the first assertion goes red.
#[test]
fn a_variant_holding_a_record_needs_what_the_fields_need() {
    let declarations = format!(
        "{}{}{}",
        EQ_DERIVED,
        EQ_INT,
        indoc::indoc! {r#"
            type Maybe2 a
              = Nothing2
              | Just2 a

            instance Eq a => Eq (Maybe2 a) where
              derived

            type Pair a b
              = Pair { first : a, second : Maybe2 b, count : Int }

            instance Eq (Pair a b) where
              derived

            type Deep a
              = Deep { outer : { inner : a } }

            instance Eq (Deep a) where
              derived
        "#}
    );
    let module = derived_module(&with_derivation(&declarations));

    assert_eq!(
        context_of(instance_for(&module, "Pair")),
        pairs(&[("Eq", "a"), ("Eq", "b")])
    );
    assert_eq!(
        context_of(instance_for(&module, "Deep")),
        pairs(&[("Eq", "a")])
    );
}

/// A field with no instance is the same error as an argument with none: it names the variant,
/// the record the argument is, and the type that has no instance.
///
/// Mutation-checked by accepting a field of a function type in the `Type::Record` arm of
/// `reduce` (skipping the field): the module canonicalizes and `class_errors` panics.
#[test]
fn a_variant_holding_a_record_with_a_field_with_no_instance_is_an_error() {
    let source = with_derivation(&format!(
        "{}{}{}",
        EQ_DERIVED,
        EQ_INT,
        indoc::indoc! {r#"
            type Key
              = Key

            type Entry
              = Entry { id : Int, key : Key }

            instance Eq Entry where
              derived

            type Handler
              = Handler { run : Int -> Int }

            instance Eq Handler where
              derived
        "#}
    ));
    let errors = class_errors(&source);
    let [
        canonical::Error::DerivedInstanceRequires(entry, _),
        canonical::Error::DerivedInstanceRequires(handler, _),
    ] = errors.as_slice()
    else {
        panic!("expected two DerivedInstanceRequires, got {:?}", errors);
    };

    assert_eq!(entry.part, canonical::DerivedPart::Variant("Entry".into()));
    assert_eq!(entry.argument, "{ id : Int, key : Key }");
    assert_eq!(entry.missing, "Key");
    assert!(!entry.function);

    assert_eq!(handler.argument, "{ run : Int -> Int }");
    assert_eq!(handler.missing, "Int -> Int");
    assert!(handler.function);
}

/// A derived instance whose type holds a record asks the *class being derived* of its fields, and
/// a class that is not derivable has no way to answer for a record: an instance of such a class
/// is asked for the record's own type.
///
/// Mutation-checked by dropping the `derivable` test on the record arm of `reduce`: the context
/// of `Boxed` asks nothing, the module canonicalizes and `class_errors` panics.
#[test]
fn a_record_is_answered_only_by_a_class_that_says_how_it_is_derived() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Show a where
              show : a -> Int

            instance Show Int where
              show a =
                1

            instance Show a => Show (Box2 a) where
              show _ =
                2

            type Box2 a
              = Box2 a

            instance Eq Int where
              eq a b =
                True

            instance Show a => Eq (Box2 a) where
              eq _ _ =
                True

            type Boxed
              = Boxed (Box2 { x : Int })

            instance Eq Boxed where
              derived
        "#}
    ));
    let errors = class_errors(&source);
    let [canonical::Error::DerivedInstanceRequires(requirement, _)] = errors.as_slice() else {
        panic!("expected one DerivedInstanceRequires, got {:?}", errors);
    };
    assert_eq!(requirement.argument, "Box2 { x : Int }");
    assert_eq!(requirement.missing, "{ x : Int }");
}

/// A recursive type asks for its own instance, which counts as in scope: `List a` holding an
/// `a` and a `List a` infers `Eq a` and nothing more.
///
/// Mutation-checked by leaving the instances being derived out of the table in `derive_all`:
/// the recursive argument has no instance and `derived_module` panics.
#[test]
fn a_recursive_type_infers_the_constraint_of_its_parameter_and_nothing_more() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            type List a
              = Nil
              | Cons a (List a)

            instance Eq (List a) where
              derived
        "#}
    ));
    let module = derived_module(&source);

    assert_eq!(
        context_of(instance_for(&module, "List")),
        pairs(&[("Eq", "a")])
    );
}

/// Two types in one module that hold each other each infer what the other needs: `A` needs
/// what `B` needs of `a` and `b`, and the other way round.
///
/// Mutation-checked by leaving the instances being derived out of the table in `derive_all`:
/// each holds the other, which has no instance, and `derived_module` panics.
#[test]
fn two_mutually_recursive_types_each_infer_what_the_other_needs() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            type A a b
              = A (B a b)

            type B a b
              = Next b (A a b)
              | End a

            instance Eq (A a b) where
              derived

            instance Eq (B a b) where
              derived
        "#}
    ));
    let module = derived_module(&source);

    for head in ["A", "B"] {
        let mut context = context_of(instance_for(&module, head));
        context.sort();
        assert_eq!(
            context,
            pairs(&[("Eq", "a"), ("Eq", "b")]),
            "for `{}`",
            head
        );
    }
}

/// A longer cycle needs the fixed point to go all the way round: `A` holds a `B`, which holds
/// a `C`, which holds an `A`, each with a parameter of its own the others lack. Whatever order
/// the instances are read in, each ends with both parameters, which one pass over them in the
/// order written does not give: `A` is read before `C` has said what it needs.
///
/// Mutation-checked by running the fixed point once in `derive_all` (`break` after the first
/// pass): `A` is then read against a `B` that has not yet heard from `C`, and the assertion
/// on `A` goes red.
#[test]
fn a_cycle_of_three_types_reaches_a_fixed_point() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            type A a b
              = A (B a b)

            type B a b
              = B b (C a b)

            type C a b
              = C a (A a b)

            instance Eq (A a b) where
              derived

            instance Eq (B a b) where
              derived

            instance Eq (C a b) where
              derived
        "#}
    ));
    let module = derived_module(&source);

    for head in ["A", "B", "C"] {
        let mut context = context_of(instance_for(&module, head));
        context.sort();
        assert_eq!(
            context,
            pairs(&[("Eq", "a"), ("Eq", "b")]),
            "for `{}`",
            head
        );
    }
}

/// An instance derived in another module than its class has its inferred context in its own
/// module's interface, and what it is made of with it.
///
/// Mutation-checked by adding none of the inferred constraints to a derived instance's context
/// in `do_instances`: the instance is published with the context it wrote, and the context
/// assertion goes red.
#[test]
fn a_derived_instance_in_another_module_than_its_class_publishes_its_context() {
    let mut interfaces = scalar_interfaces();
    publish(
        &format!("module Classes exposing (Eq)\n\n{}", EQ_DERIVED),
        &mut interfaces,
    );

    let source = indoc::indoc! {r#"
        module Types exposing (Box(..))

        import Classes exposing (Eq)

        type Box a
          = Box a

        instance Eq (Box a) where
          derived
    "#};
    let module =
        canonicalize_with_interfaces(source, &interfaces).expect("the module canonicalizes");
    let interface = module.to_interface(None);

    let published = interface
        .instances
        .iter()
        .find(|published| published.signature.module.name().as_str() == "Types")
        .expect("the instance is in the module's interface");
    let context: Vec<(String, String)> = published
        .signature
        .context
        .iter()
        .map(|constraint| {
            (
                constraint.class.unqualified_name().to_string(),
                constraint.variable.to_string(),
            )
        })
        .collect();
    assert_eq!(context, pairs(&[("Eq", "a")]));
    assert_eq!(published.signature.class, test_qual("Classes.Eq"));

    // Its members are the class's one member, written out here.
    let [binding] = instance_for(&module, "Box").bindings.as_slice() else {
        panic!("one member");
    };
    let canonical::Value::Value { name, patterns, .. } = binding else {
        panic!("a binding without an annotation");
    };
    assert_eq!(name.as_str(), "eq");
    assert_eq!(patterns.len(), 2);
}

/// Every node of a generated member carries the span of the word `derived`, the placed
/// bodies of the class included: they were written in another file, and a span carried over
/// would point at unrelated text.
///
/// So does every node of the function the rest of the walk is written in, where `combine` names it
/// twice.
///
/// Mutation-checked by keeping the class's own span on every node `Generated::rewrite` builds
/// (`expression.span` for `self.span`): the placed `case` of `combine` is then a span of the
/// class and the assertion goes red. Giving the binding `Generated::let_function` builds no span
/// turns the second type's red.
#[test]
fn every_node_of_a_generated_member_is_blamed_on_the_word_derived() {
    fn spans(expression: &canonical::Expression, into: &mut Vec<Option<std::ops::Range<usize>>>) {
        use canonical::ExpressionKind::*;

        into.push(expression.span.span().map(|span| span.to_range()));
        match &expression.kind {
            Apply(function, argument, _) => {
                spans(function, into);
                spans(argument, into);
            }
            Case(scrutinee, branches) => {
                spans(scrutinee, into);
                for branch in branches {
                    into.push(branch.pattern.span.span().map(|span| span.to_range()));
                    into.push(branch.span.span().map(|span| span.to_range()));
                    spans(&branch.expression, into);
                }
            }
            If(a, b, c) => {
                spans(a, into);
                spans(b, into);
                spans(c, into);
            }
            Let(bindings, body) => {
                for binding in bindings {
                    let canonical::LetBinding::Value(value) = binding else {
                        panic!("a generated `let` binds a function");
                    };
                    of_value(value, into);
                }
                spans(body, into);
            }
            _ => {}
        }
    }

    fn of_value(value: &canonical::Value, into: &mut Vec<Option<std::ops::Range<usize>>>) {
        let canonical::Value::Value {
            body,
            spans: written,
            patterns,
            ..
        } = value
        else {
            panic!("a generated value has no annotation");
        };
        into.push(written.first().to_range());
        into.extend(
            patterns
                .iter()
                .map(|pattern| pattern.span.span().map(|span| span.to_range())),
        );
        spans(body, into);
    }

    let twice = EQ_DERIVED.replacen("        False\n", "        y\n", 1);
    assert_ne!(twice, EQ_DERIVED);

    for (class, instance, head) in [
        (EQ_DERIVED, "instance Eq (Box a) where\n  derived\n", "Box"),
        (
            twice.as_str(),
            "type Three a\n  = Three a a a\n\ninstance Eq (Three a) where\n  derived\n",
            "Three",
        ),
    ] {
        let source = with_derivation(&format!("{}{}", class, instance));
        let module = derived_module(&source);
        let word = nth_range(&source, "derived", 1);

        let [member] = instance_for(&module, head).bindings.as_slice() else {
            panic!("one member");
        };
        let mut found = Vec::new();
        of_value(member, &mut found);

        assert!(
            found.len() > 10,
            "a body with some nodes in it: {:?}",
            found
        );
        for span in found {
            assert_eq!(span, Some(word.clone()));
        }
    }
}

/// A context written on a derived instance is the instance's context, kept as written and in
/// the order written, where inference alone would have found `Eq a` and no more.
///
/// Mutation-checked by returning the inferred context from `derive_all` whatever the candidate
/// writes: the context is `Eq a` alone and the assertion goes red.
#[test]
fn a_context_written_on_a_derived_instance_is_its_context() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Other a where
              other : a -> Bool

            instance (Other a, Eq a) => Eq (Box a) where
              derived
        "#}
    ));
    let module = canonicalize_with_scalars(&source).expect("the written context covers `Eq a`");

    assert_eq!(
        context_of(instance_for(&module, "Box")),
        pairs(&[("Other", "a"), ("Eq", "a")])
    );
}

/// A written context that leaves out a constraint the type's arguments need is an error at the
/// context, with the word `derived` beside it, naming the constraint and the variant that needs
/// it. A parenthesised context is underlined with its parentheses, and a tuple's element is
/// named by its place.
///
/// Mutation-checked by making `provides` answer `true`: the module canonicalizes and
/// `one_class_error` panics; and by swapping the two spans in the error's `labels()` arm: the
/// range assertions go red.
#[test]
fn a_written_context_that_lacks_a_needed_constraint_is_an_error() {
    use zelkova_compiler::PhaseError;

    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Other a where
              other : a -> Bool

            instance Other a => Eq (Box a) where
              derived
        "#}
    ));
    let (error, labels) = one_class_error(&source);

    let canonical::Error::DerivedInstanceContextTooNarrow(gap, _, _) = &error else {
        panic!("expected DerivedInstanceContextTooNarrow, got {:?}", error);
    };
    assert_eq!(gap.class.as_str(), "Eq");
    assert_eq!(gap.missing, "Eq a");
    assert_eq!(
        error.message(),
        "`Box` holds a `a`, which needs `Eq a` for the derived instance of `Eq`, and the instance's context does not provide it"
    );
    assert_eq!(
        labels,
        vec![
            (true, nth_range(&source, "Other a", 1)),
            (false, nth_range(&source, "derived", 1)),
        ]
    );

    let parenthesised = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Other a where
              other : a -> Bool

            instance (Other a, Eq b) => Eq (a, b) where
              derived
        "#}
    ));
    let (error, labels) = one_class_error(&parenthesised);
    let canonical::Error::DerivedInstanceContextTooNarrow(gap, _, _) = &error else {
        panic!("expected DerivedInstanceContextTooNarrow, got {:?}", error);
    };
    assert_eq!(gap.missing, "Eq a");
    assert_eq!(gap.part, canonical::DerivedPart::Element(1));
    assert_eq!(
        labels,
        vec![
            (true, range_of(&parenthesised, "(Other a, Eq b)")),
            (false, nth_range(&parenthesised, "derived", 1)),
        ]
    );
}

/// A written context provides the superclasses of the classes it names, however many classes
/// away: `Sorted a` provides the `Eq a` a derived `Eq (Box a)` needs through `Comparable`, and
/// the context kept is the one written. It does not grow by what it provides, so a `Wrap` of
/// that `Box` needs `Sorted a` and no `Eq a` beside it.
///
/// Mutation-checked by dropping the `pending.extend` of `provides`, so that only a constraint
/// written outright counts: the module is rejected and the `expect` panics; and by dropping the
/// `continue` of `derive_all`'s fixed point, so that a written context grows: `Wrap`'s context
/// gains `Eq a` and its assertion goes red.
#[test]
fn a_written_context_provides_through_a_superclass() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Eq a => Comparable a where
              lessThan : a -> a -> Bool

            class Comparable a => Sorted a where
              sorted : a -> Bool

            instance Sorted a => Eq (Box a) where
              derived

            type Wrap a
              = Wrap (Box a)

            instance Eq (Wrap a) where
              derived
        "#}
    ));
    let module = canonicalize_with_scalars(&source).expect("`Sorted a` provides `Eq a`");

    assert_eq!(
        context_of(instance_for(&module, "Box")),
        pairs(&[("Sorted", "a")])
    );
    assert_eq!(
        context_of(instance_for(&module, "Wrap")),
        pairs(&[("Sorted", "a")])
    );
}

/// A written context stays what was written inside a group of types that ask for each other's
/// instances. `Tree` and `Forest` are mutually recursive, `Tree` writes `Sorted a` where its
/// own argument needs `Eq a`, and `Forest` infers: it needs what `Tree` wrote, `Sorted a` and
/// no `Eq a` beside it. `Rose` asks for its own instance and writes its context too.
///
/// Mutation-checked by dropping the `continue` of `derive_all`'s fixed point, so that a written
/// context grows: `Forest`'s context gains `Eq a` and its assertion goes red.
#[test]
fn a_written_context_is_fixed_in_a_recursive_group() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Eq a => Comparable a where
              lessThan : a -> a -> Bool

            class Comparable a => Sorted a where
              sorted : a -> Bool

            type Tree a
              = Leaf
              | Node a (Forest a)

            type Forest a
              = Forest (Tree a)

            type Rose a
              = Rose a (Rose a)

            instance Sorted a => Eq (Tree a) where
              derived

            instance Eq (Forest a) where
              derived

            instance Sorted a => Eq (Rose a) where
              derived
        "#}
    ));
    let module = canonicalize_with_scalars(&source).expect("`Sorted a` provides `Eq a`");

    assert_eq!(
        context_of(instance_for(&module, "Tree")),
        pairs(&[("Sorted", "a")])
    );
    assert_eq!(
        context_of(instance_for(&module, "Forest")),
        pairs(&[("Sorted", "a")])
    );
    assert_eq!(
        context_of(instance_for(&module, "Rose")),
        pairs(&[("Sorted", "a")])
    );
}

/// What a derived instance writes is what another derived instance needs of it: a `Wrap` of a
/// `Box` whose derived instance wrote `(Other a, Eq a)` needs both, where a `Box` that wrote
/// nothing would have asked `Eq a` alone.
///
/// Mutation-checked by giving a derived instance no context in the `written` list of
/// `do_instances`: `Wrap`'s context is empty and the assertion goes red.
#[test]
fn a_written_context_is_what_another_derived_instance_needs() {
    let source = with_derivation(&format!(
        "{}{}",
        EQ_DERIVED,
        indoc::indoc! {r#"
            class Other a where
              other : a -> Bool

            instance (Other a, Eq a) => Eq (Box a) where
              derived

            type Wrap a
              = Wrap (Box a)

            instance Eq (Wrap a) where
              derived
        "#}
    ));
    let module = canonicalize_with_scalars(&source).expect("both instances are derived");

    assert_eq!(
        context_of(instance_for(&module, "Wrap")),
        pairs(&[("Other", "a"), ("Eq", "a")])
    );
}

/// An instance whose class's declaration did not canonicalize has no members to keep. It is
/// dropped from the module and from its interface, with nothing said of it here: the class's own
/// error says it.
///
/// Mutation-checked by keeping an instance whose derivation failed silently (dropping
/// `&& !failed_silently` in `do_instances`): it is kept with no bindings and the first
/// assertion goes red.
#[test]
fn a_derived_instance_of_a_class_that_failed_is_dropped_with_nothing_said_of_it() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Nope

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y

        instance Eq Colour where
          derived
    "#});
    let canonicalized = canonicalize_recovering_with_interfaces(&source, &scalar_interfaces());

    assert!(
        matches!(
            canonicalized.errors.as_slice(),
            [canonical::Error::TypeNotFound(..)]
        ),
        "{:?}",
        canonicalized.errors
    );
    assert!(
        canonicalized.module.instances.is_empty(),
        "a memberless instance was kept"
    );
    assert!(canonicalized.module.to_interface(None).instances.is_empty());
}

/// A class whose derivation failed has said so, and an instance asking for it to be derived
/// does not say it again: the one error is the derivation's. The same holds for the instance
/// of an importing module, which reads the class from its interface. The instance is left
/// out of the module that wrote it, whose scope is incomplete for it, so an importer of that
/// is not told of the instance missing.
///
/// Mutation-checked by raising `DerivedInstanceNotDerivable` whatever `derivations_rejected`
/// says in `plan`: the instance is reported too and `one_class_error` panics, and so does the
/// importer's; and by dropping the `instances.len() < source.instances.len()` test that marks
/// the scope incomplete in `canonicalize_recovering`: the importer's `incomplete` assertion goes
/// red.
#[test]
fn an_instance_of_a_class_whose_derivation_failed_is_not_reported_for_it() {
    let class = indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool
          neq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False
            combine x y =
              y

    "#};
    let source = with_derivation(&format!("{}instance Eq Colour where\n  derived\n", class));
    let (error, _) = one_class_error(&source);

    assert!(
        matches!(error, canonical::Error::DerivationIncomplete(..)),
        "{:?}",
        error
    );

    let mut interfaces = scalar_interfaces();
    let declared = canonicalize_recovering_with_interfaces(
        &format!("module Classes exposing (Eq)\n\n{}", class),
        &interfaces,
    );
    assert!(
        declared.module.classes[&"Eq".into()]
            .signature
            .derivations_rejected
    );
    let interface = declared.module.to_interface(None);
    interfaces.insert(interface.module_name.name().clone(), interface);

    let importer = indoc::indoc! {r#"
        module Types exposing (Colour(..))

        import Classes exposing (Eq)

        type Colour
          = Red

        instance Eq Colour where
          derived
    "#};
    let canonicalized = canonicalize_recovering_with_interfaces(importer, &interfaces);
    assert!(
        canonicalized.errors.is_empty(),
        "{:?}",
        canonicalized.errors
    );
    assert!(canonicalized.module.instances.is_empty());
    assert!(canonicalized.module.incomplete);
}

/// A failed derivation removes no name from the scope, so an error that has nothing to do with
/// it is still reported: here a name no declaration gives, in an instance of another class,
/// beside the derivation that has no `combine`. The scope is as complete as it was.
///
/// Mutation-checked by marking the scope incomplete after a derivation error in
/// `canonicalize_recovering` (`env.set_incomplete()`): the `VariableNotFound` is dropped and
/// the assertion goes red.
#[test]
fn a_failed_derivation_does_not_hide_an_unrelated_error() {
    let source = with_derivation(indoc::indoc! {r#"
        class Eq a where
          eq : a -> a -> Bool

          derived eq
            matched = True
            differed _ _ = False

        class Show a where
          show : a -> Int

        instance Show Bool where
          show b =
            nope
    "#});
    let errors = class_errors(&source);

    assert!(
        errors
            .iter()
            .any(|error| matches!(error, canonical::Error::DerivationBindingMissing(..))),
        "{:?}",
        errors
    );
    let not_found: Vec<_> = errors
        .iter()
        .filter(|error| matches!(error, canonical::Error::VariableNotFound(..)))
        .collect();
    assert_eq!(not_found.len(), 1, "{:?}", errors);
    assert_eq!(
        label_ranges(not_found[0]),
        vec![(true, range_of(&source, "nope"))]
    );
}

/// A class with no derivation, derived for, is reported whether or not the scope is incomplete
/// for another reason: here a type declaration that did not canonicalize.
///
/// Mutation-checked by adding `DerivedInstanceNotDerivable` to `without_restated`'s list: the
/// error is dropped in the incomplete scope and the assertion goes red.
#[test]
fn a_derived_instance_of_a_class_with_no_derivation_is_reported_in_an_incomplete_scope() {
    let source = with_derivation(indoc::indoc! {r#"
        type Broken
          = Broken Nope

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Colour where
          derived
    "#});
    let errors = class_errors(&source);

    assert!(
        errors
            .iter()
            .any(|error| matches!(error, canonical::Error::TypeNotFound(..))),
        "{:?}",
        errors
    );
    assert!(
        errors
            .iter()
            .any(|error| matches!(error, canonical::Error::DerivedInstanceNotDerivable(..))),
        "{:?}",
        errors
    );
}

// ── `let … in` ───────────────────────────────────────────────────────────────
//
// `docs/spec/expressions.md`, *`let … in`*: a `let`'s bindings are mutually
// recursive, every one in scope in every other's body and in the expression after
// `in`, and nothing it binds is in scope outside it.

/// The body of `f`, which every `let` test below declares.
fn body_of_f(module: &canonical::Module) -> &canonical::Expression {
    match module.values.get(&zelkova_compiler::name::Name::new("f")) {
        Some(canonical::Value::Value { body, .. })
        | Some(canonical::Value::TypedValue { body, .. }) => body,
        None => panic!("`f` should canonicalize, got {:?}", module.values.keys()),
    }
}

/// The bindings and the expression of a `let`.
fn let_of(expr: &canonical::Expression) -> (&[canonical::LetBinding], &canonical::Expression) {
    match &expr.kind {
        canonical::ExpressionKind::Let(bindings, body) => (bindings, body),
        other => panic!("expected a `let`, got {:?}", other),
    }
}

/// Two bindings that call each other, the first naming the second before it is written:
/// both names resolve as locals in both bodies, and `let_groups` puts them in one group.
///
/// Neutralised by not putting the names in the `let`'s scope before the bodies are read
/// (the loop over `named` in `canonicalize_let` removed): `isEven`'s mention of `isOdd`
/// is then a `VariableNotFound`, and the module does not canonicalize.
#[test]
fn let_bindings_are_mutually_recursive() {
    let module = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            isEven m =
              isOdd m

            isOdd m =
              isEven m
          in
          isEven n
    "})
    .expect("mutually recursive functions canonicalize");

    let (bindings, body) = let_of(body_of_f(&module));
    let names: Vec<Vec<String>> = bindings
        .iter()
        .map(|b| {
            b.bound_names()
                .iter()
                .map(|n| n.as_str().to_string())
                .collect()
        })
        .collect();
    assert_eq!(names, vec![vec!["isEven"], vec!["isOdd"]]);

    let canonical::LetBinding::Value(canonical::Value::Value { body: even, .. }) = &bindings[0]
    else {
        panic!("expected a value binding, got {:?}", bindings[0]);
    };
    assert!(
        matches!(&even.kind, canonical::ExpressionKind::Apply(callee, _, _)
            if matches!(&callee.kind, canonical::ExpressionKind::VarLocal(n) if n.as_str() == "isOdd")),
        "{:?}",
        even
    );
    assert!(matches!(
        &body.kind,
        canonical::ExpressionKind::Apply(_, _, _)
    ));
    assert_eq!(canonical::let_groups(bindings), vec![vec![0, 1]]);
}

/// A binding that depends on a later one is ordered after it, and an independent
/// binding keeps its place.
///
/// Neutralised by adding no dependency edge in `let_groups`: the bindings then come back
/// in the order written, `[[0], [1], [2]]`, and the comparison fails.
#[test]
fn let_groups_put_a_dependency_first() {
    let module = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            a = b
            b = n
            c = n
          in
          a
    "})
    .expect("canonicalizes");

    let (bindings, _) = let_of(body_of_f(&module));
    assert_eq!(
        canonical::let_groups(bindings),
        vec![vec![1], vec![0], vec![2]]
    );
}

/// A `let` binding shadows a top-level declaration of the same name, in the `let` and
/// in nothing outside it.
///
/// Neutralised by resolving a `let`'s names in the scope it was written in rather than
/// a new one (`scope` replaced by `env` in `canonicalize_let`'s body read): `x` after
/// `in` then resolves to the top-level declaration.
#[test]
fn a_let_binding_shadows_a_top_level_name_inside_the_let_only() {
    let module = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        x = 1

        f n =
          (let x = n in x, x)
    "})
    .expect("canonicalizes");

    let canonical::ExpressionKind::Tuple(Tuple::Two(inner, outer)) = &body_of_f(&module).kind
    else {
        panic!("expected a tuple, got {:?}", body_of_f(&module));
    };
    let (_, after_in) = let_of(inner);
    assert!(
        matches!(&after_in.kind, canonical::ExpressionKind::VarLocal(n) if n.as_str() == "x"),
        "{:?}",
        after_in
    );
    assert!(
        matches!(&outer.kind, canonical::ExpressionKind::VarTopLevel(q) if q == &test_qual("Test.x")),
        "{:?}",
        outer
    );
}

/// A name a `let` binds is out of scope once the `let` has ended.
///
/// The `let`'s names live in a scope `canonicalize_let` opens over its environment and
/// drops, so leaking one needs a scope its siblings share. Neutralised by reading the
/// tuple's elements in one such scope holding `y` (`Expression::from_parser`'s `Tuple`
/// arm): the second `y` then resolves.
#[test]
fn a_let_binding_is_out_of_scope_after_the_let() {
    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          (let y = n in y, y)
    "})
    .expect_err("`y` is not in scope outside its `let`");

    assert!(
        matches!(errors.as_slice(), [canonical::Error::VariableNotFound(name, _, _)] if name.last_segment().as_str() == "y"),
        "{:?}",
        errors
    );
}

/// A destructuring binding binds its pattern's variables, and a pattern that can fail is
/// rejected at the part of it that can.
///
/// The parenthesised `(Just a)` is grouping, so the error's span is `Just a`.
///
/// Neutralised by making `refutable_part` answer `None` for a constructor: the `Just`
/// pattern is then accepted. The span assertion was seen red by restoring the grammar's
/// `"(" QualTypeIdent Pattern+ ")"` alternative, whose span includes the parentheses.
#[test]
fn a_destructuring_binding_must_be_irrefutable() {
    let mut interfaces = scalar_interfaces();
    let (name, interface) = maybe_interface();
    interfaces.insert(name, interface);

    let module = canonicalize_with_interfaces(
        indoc::indoc! {"
            module Test exposing ()

            import Maybe exposing (Maybe(..))

            f n =
              let
                (a, b) = n
              in
              a
        "},
        &interfaces,
    )
    .expect("a tuple pattern cannot fail");
    let (bindings, _) = let_of(body_of_f(&module));
    assert_eq!(
        bindings[0]
            .bound_names()
            .iter()
            .map(|n| n.as_str())
            .collect::<Vec<_>>(),
        vec!["a", "b"]
    );

    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe exposing (Maybe(..))

        f n =
          let
            ((Just a), b) = n
          in
          a
    "};
    let errors = canonicalize_with_interfaces(source, &interfaces).expect_err("`Just a` can fail");
    let [canonical::Error::RefutableLetPattern(span)] = errors.as_slice() else {
        panic!("expected RefutableLetPattern, got {:?}", errors);
    };
    // Parentheses group and build no node, so the span is the inner pattern's.
    let at = source.find("Just a").unwrap();
    assert_eq!(
        span.span().map(|s| s.to_range()),
        Some(at..at + "Just a".len())
    );
}

/// A parameterless binding in a cycle among a `let`'s bindings is an error, as it is at
/// the top level; two functions calling each other are not (see the first test above).
///
/// Neutralised by making `let_cycles` return no error: the module then canonicalizes.
#[test]
fn a_cycle_through_a_parameterless_let_binding_is_rejected() {
    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            a = g n
            g m = a
          in
          a
    "})
    .expect_err("`a` depends on itself through `g`");

    let [canonical::Error::SelfDependency(members)] = errors.as_slice() else {
        panic!("expected SelfDependency, got {:?}", errors);
    };
    assert_eq!(
        members
            .iter()
            .map(|m| (m.name.as_str(), m.function))
            .collect::<Vec<_>>(),
        vec![("a", false), ("g", true)]
    );
}

/// A name bound twice in one `let` is an error that points at both.
///
/// Neutralised by dropping the `LetNameRepeated` push in `canonicalize_let`'s `bind`:
/// the module then canonicalizes, the destructured `x` shadowing nothing.
#[test]
fn a_name_bound_twice_in_one_let_is_rejected() {
    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            x = n
            (x, y) = n
          in
          x
    "})
    .expect_err("`x` is bound twice");

    assert!(
        matches!(errors.as_slice(), [canonical::Error::LetNameRepeated(name, _, _)] if name.as_str() == "x"),
        "{:?}",
        errors
    );
}

/// An annotation of a variable a destructuring pattern binds is rejected for what it is, and
/// not as an annotation with no body; one with no binding at all still is the latter. One
/// apart from the function binding of its name is `AnnotationApart`.
///
/// Neutralised by dropping the `LetAnnotationOfPatternVariable` push in `canonicalize_let`: the
/// first source is then `NoBindings` again.
#[test]
fn a_let_annotation_of_a_pattern_variable_is_rejected_as_such() {
    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f p =
          let
            x : Int
            (x, y) = p
          in
          x
    "})
    .expect_err("`x` is bound by a pattern");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::LetAnnotationOfPatternVariable(name, _, _)] if name.as_str() == "x"),
        "{:?}",
        errors
    );

    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f p =
          let
            z : Int
          in
          p
    "})
    .expect_err("`z` is bound by nothing");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::NoBindings(_)]),
        "{:?}",
        errors
    );

    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f p =
          let
            k : Int
            z = 2
            k = 3
          in
          k
    "})
    .expect_err("`z` stands between `k` and its annotation");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::AnnotationApart(name, ..)] if name.as_str() == "k"),
        "{:?}",
        errors
    );
}

/// A module whose `f` is a `let` of the `bindings` given, each line at the bindings' column.
fn let_module(bindings: &str) -> String {
    let bindings: String = bindings
        .lines()
        .map(|line| match line {
            "" => "\n".to_owned(),
            line => format!("    {line}\n"),
        })
        .collect();

    format!("module Test exposing ()\n\nf n =\n  let\n{bindings}  in\n  n\n")
}

/// The one error `source` is rejected with is an `AnnotationApart` about `x`, its primary
/// label on the annotation and its secondary one on the whole of the binding.
fn assert_let_annotation_apart(source: &str) {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_with_scalars(source).expect_err("the annotation stands apart");
    let [error @ canonical::Error::AnnotationApart(name, annotation, binding)] = errors.as_slice()
    else {
        panic!(
            "expected one AnnotationApart for {:?}, got {:?}",
            source, errors
        );
    };
    assert_eq!(name.as_str(), "x");
    assert_eq!(source[annotation.to_range().unwrap()].trim(), "x : Int");
    assert_eq!(source[binding.to_range().unwrap()].trim(), "x = 1");

    let labels = error.labels();
    assert_eq!(labels.len(), 2, "{:?}", labels);
    assert!(labels[0].primary && !labels[1].primary, "{:?}", labels);
}

/// A `let` annotation that is not directly above its binding is an `AnnotationApart`, in
/// a nested `let` and in the `let` of an instance's binding too.
///
/// Mutation-checked: dropping the `AnnotationApart` push in `canonicalize_let` lets every
/// source canonicalize; dropping the `place_let_annotations` call in the grammar's
/// `LetExpr` does the same.
#[test]
fn a_let_annotation_apart_from_its_binding_is_an_error() {
    for bindings in [
        // Another binding between the two.
        "x : Int\ny = 2\nx = 1",
        // A blank line.
        "x : Int\n\nx = 1",
        // A comment line.
        "x : Int\n-- the one\nx = 1",
        // A comment after the annotation.
        "x : Int -- the one\nx = 1",
        "x : Int {- the one -}\nx = 1",
        // The annotation below its binding.
        "x = 1\nx : Int",
    ] {
        assert_let_annotation_apart(&let_module(bindings));
    }

    assert_let_annotation_apart(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            g =
              let
                x : Int

                x = 1
              in
              x
          in
          g
    "});

    assert_let_annotation_apart(indoc::indoc! {"
        module Test exposing ()

        class Size a where
          size : a -> Int

        instance Size Int where
          size n =
            let
              x : Int

              x = 1
            in
            x
    "});
}

/// A `let` annotation directly above its binding is accepted: on a line of its own, above
/// the first of several clauses, on the `let`'s own line, with trailing spaces, and in a
/// source with `\r\n` line endings.
///
/// Mutation-checked: making `TokenizedText::directly_above` demand `"\n\n"` rejects each
/// source; building the grammar's `TokenizedText` from the raw source, in place of
/// `TokenizedText::of`, rejects the `\r\n` one.
#[test]
fn a_let_annotation_directly_above_its_binding_is_accepted() {
    let placed = let_module("-- the one\nx : Int\nx = 1\ng : Int -> Int\ng 0 = 1\ng m = m");
    let on_the_let_line = indoc::indoc! {"
        module Test exposing ()

        f n =
          let x : Int
              x = 1
          in
          x
    "};
    let trailing = let_module("x : Int  \nx = 1");

    for source in [
        placed.clone(),
        on_the_let_line.to_owned(),
        trailing,
        placed.replace('\n', "\r\n"),
        on_the_let_line.replace('\n', "\r\n"),
    ] {
        canonicalize_with_scalars(&source)
            .unwrap_or_else(|errors| panic!("{:?}: {:?}", source, errors));
    }
}

/// A name a `let` annotates twice is `LetNameRepeated` alone, wherever its annotations
/// stand.
///
/// Mutation-checked: dropping `entry.annotated_twice = true` in `canonicalize_let` adds an
/// `AnnotationApart`.
#[test]
fn a_let_annotation_repeated_apart_is_reported_once() {
    let source = let_module("x : Int\ny = 2\nx : Int\nx = 1");
    let errors = canonicalize_with_scalars(&source).expect_err("`x` is annotated twice");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::LetNameRepeated(name, ..)] if name.as_str() == "x"),
        "{:?}",
        errors
    );
}

/// A `let` binding whose clauses stand apart is `ClauseStandsApart` alone, though its
/// annotation stands apart from the first clause too.
///
/// Mutation-checked: moving the placement check in `canonicalize_let` above the
/// `stray_clauses` one reports `AnnotationApart` instead.
#[test]
fn a_let_annotation_apart_from_clauses_apart_is_reported_once() {
    let source = let_module("x : Int -> Int\n\nx 0 = 1\ny = 2\nx m = m");
    let errors = canonicalize_with_scalars(&source).expect_err("`x`'s clauses stand apart");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::ClauseStandsApart(name, ..)] if name.as_str() == "x"),
        "{:?}",
        errors
    );
}

/// A `let` annotation with no binding of its own is not judged for where it stands: of a
/// name nothing binds it is `NoBindings`, and of a pattern's variable
/// `LetAnnotationOfPatternVariable`.
///
/// Mutation-checked: making `place_let_annotations` set `annotation_directly_above` to
/// `Some(false)` for a name no function binding binds turns the first source into an
/// `AnnotationApart`, and with the check in `canonicalize_let` also moved above the
/// pattern-variable one the others become one too.
#[test]
fn a_let_annotation_of_no_binding_is_not_reported_apart() {
    let errors =
        canonicalize_with_scalars(&let_module("z : Int\n\ny = 2")).expect_err("nothing binds `z`");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::NoBindings(_)]),
        "{:?}",
        errors
    );

    for bindings in ["x : Int\n\n(x, y) = (1, 2)", "(x, y) = (1, 2)\nx : Int"] {
        let errors = canonicalize_with_scalars(&let_module(bindings))
            .expect_err("`x` is bound by a pattern");
        assert!(
            matches!(errors.as_slice(), [canonical::Error::LetAnnotationOfPatternVariable(name, ..)] if name.as_str() == "x"),
            "{:?}",
            errors
        );
    }
}

/// An annotation on a `let` binding is folded into its value, a type variable it writes
/// kept as written; one with a context is rejected.
///
/// Neutralised by dropping the `context.is_some()` arm in `let_value`: the third source
/// then canonicalizes.
#[test]
fn a_let_annotation_is_read_with_its_binding() {
    let module = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            g : Int -> Int
            g m = m
          in
          g n
    "})
    .expect("canonicalizes");
    let (bindings, _) = let_of(body_of_f(&module));
    assert!(
        matches!(bindings, [canonical::LetBinding::Value(canonical::Value::TypedValue { tpe, .. })]
            if *tpe == canonical::Type::Arrow(Box::new(int_t()), Box::new(int_t()))),
        "{:?}",
        bindings
    );

    canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            g : a -> a
            g m = m
          in
          g n
    "})
    .expect("a let annotation may name a type variable");

    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            g : Eq a => a -> a
            g m = m
          in
          g n
    "})
    .expect_err("a let annotation may not have a context");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::LetAnnotationContext(name, _)] if name.as_str() == "g"),
        "{:?}",
        errors
    );
}

// ── Constructor pattern arity (`LANG-17`) ────────────────────────────────────

/// `Rect` is declared with two arguments, so a pattern giving it one is rejected, with the
/// caret under the constructor and its argument. The name the short pattern binds stays in
/// scope in the branch, so the body's use of it is not reported as a second error.
///
/// Mutation-checked by deleting the arity guard (the `Some(ctor) if …` arm) in
/// `Pattern::from_parser`: `canonicalize_standalone` returns `Ok` and this test goes red.
#[test]
fn a_constructor_pattern_with_too_few_arguments_is_an_arity_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Count = One | Many
        type Shape = Dot | Rect Count Count
        width : Shape -> Count
        width shape =
          case shape of
            Rect w -> w
            Dot -> One
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("`Rect` takes two arguments, the pattern gives one");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ConstructorArityMismatch(name, declared, given, _) => {
            assert_eq!(name.unqualified_name(), "Rect".into());
            assert_eq!(*declared, 2, "`Rect` is declared with two arguments");
            assert_eq!(*given, 1, "`Rect w` gives one");
        }
        other => panic!("expected ConstructorArityMismatch, got {:?}", other),
    }

    assert_eq!(
        errors[0].message(),
        "`Rect` takes 2 arguments, but this pattern gives 1"
    );

    let pattern = "Rect w";
    let start = source.find(pattern).expect("source writes the pattern");
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + pattern.len()),
        "the caret must cover the constructor and its argument"
    );
}

/// `Dot` is declared with no arguments, so a pattern giving it two is rejected, with the
/// caret under the constructor and both of them.
///
/// Mutation-checked as the test above is: with the guard deleted the pattern is accepted
/// and `canonicalize_standalone` returns `Ok`.
#[test]
fn a_constructor_pattern_with_too_many_arguments_is_an_arity_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Count = One | Many
        type Shape = Dot | Rect Count Count
        first : Shape -> Count
        first shape =
          case shape of
            Dot a b -> a
            _ -> One
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("`Dot` takes no arguments, the pattern gives two");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    match &errors[0] {
        canonical::Error::ConstructorArityMismatch(name, declared, given, _) => {
            assert_eq!(name.unqualified_name(), "Dot".into());
            assert_eq!(*declared, 0, "`Dot` is declared with no arguments");
            assert_eq!(*given, 2, "`Dot a b` gives two");
        }
        other => panic!("expected ConstructorArityMismatch, got {:?}", other),
    }

    assert_eq!(
        errors[0].message(),
        "`Dot` takes no arguments, but this pattern gives 2"
    );

    let pattern = "Dot a b";
    let start = source.find(pattern).expect("source writes the pattern");
    let labels = errors[0].labels();
    assert_eq!(labels.len(), 1, "expected one label, got {:?}", labels);
    assert_eq!(
        labels[0].span.to_range(),
        start..(start + pattern.len()),
        "the caret must cover the constructor and both arguments"
    );
}

/// The guard is in `Pattern::from_parser`, so it applies to a pattern nested as another
/// constructor's argument, and to a function's parameter, as it does to a branch's. Here
/// `Rect w` sits inside `Wrap (..)` as a parameter: it is reported once, with the caret
/// under the inner pattern, and the name it binds stays in scope in the body.
///
/// Mutation-checked as the first test above is: with the guard deleted the pattern is
/// accepted and `canonicalize_standalone` returns `Ok`. The caret assertion was seen red
/// by restoring the grammar's `"(" QualTypeIdent Pattern+ ")"` alternative, whose span
/// includes the parentheses.
#[test]
fn a_nested_constructor_pattern_of_the_wrong_arity_is_an_arity_error() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Count = One | Many
        type Shape = Dot | Rect Count Count
        type Wrap = Wrap Shape
        width : Wrap -> Count
        width (Wrap (Rect w)) = w
    "#};

    let errors = canonicalize_standalone(source)
        .expect_err("`Rect` takes two arguments, the nested pattern gives one");
    assert_eq!(errors.len(), 1, "got {:?}", errors);

    assert!(
        matches!(
            &errors[0],
            canonical::Error::ConstructorArityMismatch(name, 2, 1, _)
                if name.unqualified_name() == "Rect".into()
        ),
        "got {:?}",
        errors[0]
    );

    // Parentheses group and build no node, so the span is the inner pattern's.
    let pattern = "Rect w";
    let start = source.find(pattern).expect("source writes the pattern");
    assert_eq!(
        errors[0].labels()[0].span.to_range(),
        start..(start + pattern.len()),
        "the caret must cover the inner pattern only, not `Wrap`"
    );
}

/// A constructor pattern of the declared arity is not an error, however its arguments are
/// written: the guard compares counts, nothing else.
#[test]
fn a_constructor_pattern_of_the_declared_arity_is_accepted() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)
        type Count = One | Many
        type Shape = Dot | Rect Count Count
        first : Shape -> Count
        first shape =
          case shape of
            Rect w _ -> w
            Dot -> One
    "#};

    canonicalize_standalone(source).expect("`Rect w _` gives `Rect` its two arguments");
}

// ── A binding names at most as many parameters as its annotation has arrows ───

/// The parameters of the `TypedValue` canonicalization built for `name`, each with the
/// type its annotation gives it.
fn typed_parameters(
    module: &canonical::Module,
    name: &str,
) -> Vec<(canonical::Pattern, canonical::Type)> {
    match module.values.get(&name.into()) {
        Some(canonical::Value::TypedValue { patterns, .. }) => patterns.clone(),
        other => panic!("expected `{}` to be a TypedValue, got {:?}", name, other),
    }
}

/// A binding may name all of the arrows of its annotation, some of them, or none: the
/// arrows left over are the type its body produces. Each parameter is paired with the
/// annotation's arrow at its own position, so `apply a` has the first `Flag` and not the
/// result.
///
/// Mutation-checked by restoring the old test, `!patterns.is_empty() && arrows !=
/// patterns.len()`, in `value_declaration`: `some` is rejected with
/// `BindingPatternsInvalidLen` and the `expect` panics.
#[test]
fn a_binding_may_name_all_some_or_none_of_its_annotations_arrows() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Flag = On

        swap : Flag -> Flag -> Flag
        swap a b = b

        all : Flag -> Flag -> Flag
        all a b = swap a b

        some : Flag -> Flag -> Flag
        some a = swap a

        none : Flag -> Flag -> Flag
        none = swap
    "#};

    let module = canonicalize_standalone(source)
        .expect("a binding naming all, some or none of its arrows should canonicalize");
    let flag = canonical::Type::Type(test_qual("Test.Flag"), vec![]);

    assert_eq!(
        typed_parameters(&module, "all"),
        vec![(p_var("a"), flag.clone()), (p_var("b"), flag.clone())]
    );
    assert_eq!(
        typed_parameters(&module, "some"),
        vec![(p_var("a"), flag.clone())]
    );
    assert_eq!(typed_parameters(&module, "none"), vec![]);
}

/// A right-nested arrow is the same type as the flat chain, so the same counts are
/// legal for both spellings.
///
/// Mutation-checked together with the test above: it goes red on the same revert.
#[test]
fn a_parenthesised_result_arrow_allows_the_same_parameter_counts() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Flag = On

        swap : Flag -> Flag -> Flag
        swap a b = b

        some : Flag -> (Flag -> Flag)
        some a = swap a
    "#};

    let module = canonicalize_standalone(source).expect("one parameter against two arrows");
    assert_eq!(typed_parameters(&module, "some").len(), 1);
}

/// More parameters than arrows is still `BindingPatternsInvalidLen`, whatever the
/// annotation.
///
/// Mutation-checked by dropping the length check in `value_declaration`: the declaration
/// is accepted and `canonicalize_standalone` returns `Ok`.
#[test]
fn a_binding_may_not_name_more_parameters_than_its_annotation_has_arrows() {
    let source = indoc::indoc! {r#"
        module Test exposing (..)

        type Flag = On

        too_many : Flag -> Flag
        too_many a b = a

        on_a_constant : Flag
        on_a_constant a = a
    "#};

    let errors = canonicalize_standalone(source).expect_err("both bindings name too many");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::BindingPatternsInvalidLen(_),
                canonical::Error::BindingPatternsInvalidLen(_)
            ]
        ),
        "got {:?}",
        errors
    );
}

/// A `let` binding is held to the same count a top-level one is: at most as many
/// parameters as its annotation has arrows.
///
/// Mutation-checked by restoring the exact-count test in `let_value`: the first source is
/// rejected and the `expect` panics.
#[test]
fn a_let_binding_may_name_fewer_parameters_than_its_annotation_has_arrows() {
    let module = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        add a b = b

        f n =
          let
            g : Int -> Int -> Int
            g m = add m
          in
          g n n
    "})
    .expect("one parameter against two arrows canonicalizes");
    let (bindings, _) = let_of(body_of_f(&module));
    assert!(
        matches!(bindings, [canonical::LetBinding::Value(canonical::Value::TypedValue { patterns, .. })]
            if patterns.len() == 1),
        "{:?}",
        bindings
    );

    let errors = canonicalize_with_scalars(indoc::indoc! {"
        module Test exposing ()

        f n =
          let
            g : Int -> Int
            g m k = m
          in
          g n
    "})
    .expect_err("two parameters against one arrow");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::BindingPatternsInvalidLen(_)]
        ),
        "got {:?}",
        errors
    );
}

// ── One module, one import (`LANG-7`) ────────────────────────────────────────

/// The interfaces the import-list tests resolve against: two real modules to import, so
/// that an import the list check lets through resolves.
fn import_list_interfaces() -> HashMap<zelkova_compiler::name::Name, Interface> {
    HashMap::from([maybe_interface(), char_interface()])
}

/// The one `EnvironmentErrors` canonicalizing `source` reports: its message, and the
/// byte ranges of its labels with the primary first.
fn import_list_error(source: &str) -> (String, Vec<(bool, std::ops::Range<usize>)>) {
    use zelkova_compiler::PhaseError;

    let errors = canonicalize_with_interfaces(source, &import_list_interfaces())
        .expect_err("the import list is invalid");
    let [error @ canonical::Error::EnvironmentErrors(_)] = errors.as_slice() else {
        panic!("expected one EnvironmentErrors, got {:?}", errors);
    };
    (error.message(), label_ranges(error))
}

/// Importing one module on two lines is reported at the second, with the first as the
/// secondary label — not as an ambiguity at every use of the module's names.
///
/// Mutation-checked by dropping the `by_module` branch of `check_import_list`: both
/// lines resolve, `Maybe.withDefault` becomes ambiguous and the message is that one.
#[test]
fn an_import_repeated_is_reported_at_the_second_line() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe
        import Maybe

        x = Maybe.withDefault
    "};
    let (message, labels) = import_list_error(source);
    assert_eq!(message, "module `Maybe` is imported more than once");
    assert_eq!(
        labels,
        vec![
            (true, nth_range(source, "import Maybe", 1)),
            (false, nth_range(source, "import Maybe", 0)),
        ]
    );
}

/// An alias two imports share is reported at the second import.
///
/// Mutation-checked by dropping the `by_alias.get(alias)` branch of
/// `check_import_list`: both imports resolve under `M`, and the module canonicalizes.
#[test]
fn an_alias_given_twice_is_reported_at_the_second_import() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe as M
        import Char as M
    "};
    let (message, labels) = import_list_error(source);
    assert_eq!(message, "the alias `M` is given to more than one import");
    assert_eq!(
        labels,
        vec![
            (true, nth_range(source, "import Char as M", 0)),
            (false, nth_range(source, "import Maybe as M", 0)),
        ]
    );
}

/// An alias spelled like another imported module's name is reported at whichever line
/// is written second, in either order.
///
/// Mutation-checked by dropping each of the two collision branches of
/// `check_import_list` in turn: the half whose branch is gone canonicalizes, and
/// `expect_err` panics.
#[test]
fn an_alias_spelled_like_another_module_is_reported_at_the_second_line() {
    let alias_first = indoc::indoc! {"
        module Test exposing ()

        import Maybe as Char
        import Char
    "};
    let (message, labels) = import_list_error(alias_first);
    assert_eq!(
        message,
        "`Char` is both an alias and the name of an imported module"
    );
    assert_eq!(
        labels,
        vec![
            (true, nth_range(alias_first, "import Char", 0)),
            (false, nth_range(alias_first, "import Maybe as Char", 0)),
        ]
    );

    let module_first = indoc::indoc! {"
        module Test exposing ()

        import Char
        import Maybe as Char
    "};
    let (message, labels) = import_list_error(module_first);
    assert_eq!(
        message,
        "`Char` is both an alias and the name of an imported module"
    );
    assert_eq!(
        labels,
        vec![
            (true, nth_range(module_first, "import Maybe as Char", 0)),
            (false, nth_range(module_first, "import Char", 0)),
        ]
    );
}

/// An alias spelled like a default import the file does not replace is reported at the
/// `import` line that gives it, with the default named in a note: the default has no line
/// of its own, so there is no secondary label. `Char` is one of the defaults, and
/// `import Maybe as Char` replaces `Maybe`'s default, not `Char`'s.
///
/// Mutation-checked by dropping the `DEFAULT_IMPORTS` comparison in `check_import_list`:
/// the module canonicalizes and `expect_err` panics.
#[test]
fn an_alias_spelled_like_a_default_import_is_reported_at_its_line() {
    use zelkova_compiler::PhaseError;

    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe as Char
    "};
    let errors = canonicalize_with_interfaces(source, &import_list_interfaces())
        .expect_err("`Char` is a default import");
    let [error @ canonical::Error::EnvironmentErrors(_)] = errors.as_slice() else {
        panic!("expected one EnvironmentErrors, got {:?}", errors);
    };
    assert_eq!(
        error.message(),
        "`Char` is both an alias and the name of a default import"
    );
    assert_eq!(
        label_ranges(error),
        vec![(true, nth_range(source, "import Maybe as Char", 0))]
    );
    let notes = error.notes();
    assert_eq!(notes.len(), 1, "got {:?}", notes);
    assert!(
        notes[0].starts_with("`Char` is one of the default imports"),
        "got {:?}",
        notes
    );
}

/// The collision is with the default the file leaves in force. `import Char as Char`
/// replaces the default `Char`, so the alias collides with nothing. The first call is
/// the ticket's `import Basics as B` shown accepted: `B` and `C` are no default's name
/// replaced or not, so it pins acceptance only and does not cover the filter.
///
/// Mutation-checked by dropping the `!imports.iter().any(..)` filter in
/// `check_import_list`: `import Char as Char` is rejected and the second call's `expect`
/// panics.
#[test]
fn an_alias_is_not_checked_against_a_default_import_the_file_replaces() {
    let interfaces = HashMap::from([basics_interface(), maybe_interface(), char_interface()]);

    canonicalize_with_interfaces(
        indoc::indoc! {"
            module Test exposing ()

            import Basics as B
            import Char as C
        "},
        &interfaces,
    )
    .expect("`B` and `C` are no default's name");

    canonicalize_with_interfaces(
        indoc::indoc! {"
            module Test exposing ()

            import Char as Char
        "},
        &interfaces,
    )
    .expect("the written `Char` replaces the default, so its own name is no collision");
}

/// A default import claims its name whether or not the package can provide it: `Char` is
/// an `.ignored` file in `std/core`, so no `Char` interface exists, and `import Maybe as
/// Char` is still an error, as it is once `Char` compiles. A module of `zelkova-core`
/// receives none of the eight, so the same line there collides with nothing.
///
/// Mutation-checked by comparing the alias against `implicit_imports`' result instead of
/// `DEFAULT_IMPORTS` (which drops `Char` for lack of an interface): the module
/// canonicalizes and `expect_err` panics. Mutation-checked likewise by dropping the
/// `is_core` guard: the core module's `expect` panics.
#[test]
fn an_alias_spelled_like_a_default_the_package_cannot_provide_is_reported() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe as Char
    "};
    let interfaces = HashMap::from([maybe_interface()]);
    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("`Char` is a default import, provided or not");
    let [canonical::Error::EnvironmentErrors(_)] = errors.as_slice() else {
        panic!("expected one EnvironmentErrors, got {:?}", errors);
    };

    canonical::canonicalize(&PackageName::core(), &interfaces, &parse_source(source))
        .expect("`zelkova-core` receives no default import, so `Char` is no collision");
}

/// A module importing itself is a self-import, not a module that cannot be found.
///
/// Mutation-checked by dropping the self-import branch of `check_import_list`: the
/// import reaches `process_import` and the message is the missing-module one.
#[test]
fn a_module_importing_itself_is_reported_as_such() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Test
    "};
    let (message, labels) = import_list_error(source);
    assert_eq!(message, "module `Test` imports itself");
    assert_eq!(labels, vec![(true, nth_range(source, "import Test", 0))]);
}

/// Every problem in the list is reported, and the lines that caused them are left out
/// of the scope instead of resolved: no use of `Maybe.` is ambiguous on top.
#[test]
fn every_import_list_problem_is_reported_and_none_resolves_twice() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Test
        import Maybe
        import Maybe

        x = Maybe.withDefault
    "};
    let errors = canonicalize_with_interfaces(source, &import_list_interfaces())
        .expect_err("the import list is invalid");
    let [error] = errors.as_slice() else {
        panic!("expected one EnvironmentErrors, got {:?}", errors);
    };
    assert_eq!(
        label_ranges(error),
        vec![
            (true, nth_range(source, "import Test", 0)),
            (true, nth_range(source, "import Maybe", 1)),
            (false, nth_range(source, "import Maybe", 0)),
        ]
    );
}

/// Whether canonicalizing `source` reports a not-found error beside its import-list
/// error, which it asserts is reported too.
fn import_list_reports_not_found(source: &str) -> bool {
    let errors = canonicalize_with_interfaces(source, &import_list_interfaces())
        .expect_err("the import list is invalid");
    assert!(
        errors
            .iter()
            .any(|error| matches!(error, canonical::Error::EnvironmentErrors(_))),
        "expected an import-list error, got {:?}",
        errors
    );
    errors.iter().any(|error| {
        matches!(
            error,
            canonical::Error::VariableNotFound(..) | canonical::Error::ModuleNotImported(..)
        )
    })
}

/// A repeated import with no alias and no `exposing` list adds nothing to the scope, so
/// an unrelated name that does not resolve is still reported beside the duplicate.
///
/// Mutation-checked by making `check_import_list` report every rejected line as
/// incomplete: the not-found error is dropped as restated and the assertion goes red.
#[test]
fn a_plain_repeated_import_does_not_hide_an_unrelated_not_found() {
    let source = indoc::indoc! {"
        module Test exposing ()

        import Maybe
        import Maybe

        x = undefinedThing
    "};
    assert!(import_list_reports_not_found(source));
}

/// A rejected line that could have brought something in leaves a scope that may lack it,
/// so a not-found error is taken to restate that and is dropped. One test per kind of
/// line: an alias nothing now claims, a repeat that asked for an alias or an `exposing`
/// list, and a self-import.
///
/// Mutation-checked by making a `DuplicateImport` never mark the scope incomplete, and
/// by making every other kind of rejected line never do so: an assertion goes red in
/// each case.
#[test]
fn a_rejected_line_that_could_have_added_to_the_scope_hides_a_not_found() {
    let shared_alias = indoc::indoc! {"
        module Test exposing ()

        import Maybe as M
        import Char as M

        x = M.ord
    "};
    assert!(!import_list_reports_not_found(shared_alias));

    let repeat_with_alias = indoc::indoc! {"
        module Test exposing ()

        import Maybe
        import Maybe as M

        x = M.withDefault
    "};
    assert!(!import_list_reports_not_found(repeat_with_alias));

    let repeat_with_exposing = indoc::indoc! {"
        module Test exposing ()

        import Maybe
        import Maybe exposing (withDefault)

        x = withDefault
    "};
    assert!(!import_list_reports_not_found(repeat_with_exposing));

    let self_import = indoc::indoc! {"
        module Test exposing ()

        import Test exposing (y)

        x = y
    "};
    assert!(!import_list_reports_not_found(self_import));
}

// ── A name two imports expose, in every namespace (`LANG-30`) ───────────────

/// `Widget` and `Gadget`, each declaring a `Size` with a constructor `Small` and an
/// operator `(+)`, plus a `one` of its own, so that every namespace has a spelling two
/// imports expose.
fn interfaces_with_widget_and_gadget() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Widget exposing (Size(..), one, (+), add)

            type Size
              = Small

            one : Size
            one = Small

            add : Size -> Size -> Size
            add a b = a

            infix left 6 (+) = add
        "#},
        &mut interfaces,
    );
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (Size(..), two, (+), mul)

            type Size
              = Small

            two : Size
            two = Small

            mul : Size -> Size -> Size
            mul a b = a

            infix left 6 (+) = mul
        "#},
        &mut interfaces,
    );
    interfaces
}

/// The one error `source` is rejected with against [`interfaces_with_widget_and_gadget`].
fn sole_error_with_widget_and_gadget(source: &str) -> canonical::Error {
    let canonical::Canonicalized { mut errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_and_gadget());
    assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
    errors.remove(0)
}

/// The modules an ambiguity error names, with whether each import was written.
fn ambiguous_modules(
    candidates: &[(
        zelkova_compiler::ModuleName,
        Option<zelkova_compiler::SourceSpan>,
        canonical::ImportOrigin,
    )],
) -> Vec<(String, canonical::ImportOrigin)> {
    candidates
        .iter()
        .map(|(module, _, origin)| (module.name().to_string(), *origin))
        .collect()
}

/// A type two unqualified imports expose is ambiguous where it is written, and the error
/// names both modules and underlines the name. Writing the imports in the other order
/// names the same two.
///
/// Mutation-checked by making `Type::from_parser_type` build the type from the first entry
/// of a `Provided::Many`: the module canonicalizes and this goes red.
#[test]
fn a_type_two_imports_expose_is_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (y)

        import Widget exposing (Size)
        import Gadget exposing (Size)

        y : Size -> Int
        y s = 1
    "#};

    let error = sole_error_with_widget_and_gadget(source);
    let canonical::Error::AmbiguousTypes(name, candidates, _) = &error else {
        panic!("expected AmbiguousTypes, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Size");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "Size", 2));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        error.message(),
        "the type `Size` is exposed by several imported modules"
    );

    let reversed = source
        .replace("import Widget exposing (Size)", "import TMP")
        .replace(
            "import Gadget exposing (Size)",
            "import Widget exposing (Size)",
        )
        .replace("import TMP", "import Gadget exposing (Size)");
    let canonical::Error::AmbiguousTypes(_, swapped, _) =
        sole_error_with_widget_and_gadget(&reversed)
    else {
        panic!("expected AmbiguousTypes");
    };
    let mut names: Vec<_> = ambiguous_modules(&swapped)
        .into_iter()
        .map(|(m, _)| m)
        .collect();
    names.sort();
    assert_eq!(names, vec!["Gadget", "Widget"]);
}

/// An imported type is as ambiguous as a written one when the other provider is a default
/// import, which the note calls implicit: `Gadget`'s `Char` against the one `Char` brings.
///
/// Mutation-checked as the test above is: resolving a `Provided::Many` type to its first
/// entry canonicalizes the module and this goes red.
#[test]
fn a_type_a_written_import_shares_with_a_default_import_is_ambiguous() {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (Char)

            type Char
              = Letter
        "#},
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Main exposing (c)

        import Gadget exposing (Char)

        c : Char -> Int
        c x = 1
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [error @ canonical::Error::AmbiguousTypes(name, candidates, _)] = errors.as_slice() else {
        panic!("expected one AmbiguousTypes, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Char");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Char".to_owned(), canonical::ImportOrigin::Default),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );

    use zelkova_compiler::PhaseError;
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("it is exposed by: Gadget, and implicitly by Char")),
        "got {:?}",
        error.notes()
    );
}

/// A constructor two imports expose is ambiguous where it is written in an expression,
/// even when its type is spelled to say which module it is from.
///
/// Mutation-checked by resolving a `Provided::Many` to its first candidate in
/// `Expression::from_parser`'s `TypeConstructor` arm: the module canonicalizes and this
/// goes red.
#[test]
fn a_constructor_two_imports_expose_is_ambiguous_in_an_expression() {
    let source = indoc::indoc! {r#"
        module Main exposing (y)

        import Widget exposing (Size(..))
        import Gadget exposing (Size(..))

        y : Widget.Size
        y = Small
    "#};

    let error = sole_error_with_widget_and_gadget(source);
    let canonical::Error::AmbiguousVariants(name, candidates, _) = &error else {
        panic!("expected AmbiguousVariants, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Small");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "Small", 0));
}

/// The same in a pattern, where the unresolved constructor is a hole and what its
/// arguments bind stays in scope.
///
/// Mutation-checked by resolving a `Provided::Many` to its first candidate in
/// `Pattern::from_parser`'s `Constructor` arm: the module canonicalizes and this goes red.
#[test]
fn a_constructor_two_imports_expose_is_ambiguous_in_a_pattern() {
    let source = indoc::indoc! {r#"
        module Main exposing (f)

        import Widget exposing (Size(..))
        import Gadget exposing (Size(..))

        f : Widget.Size -> Int
        f s =
          case s of
            Small ->
              1
    "#};

    let error = sole_error_with_widget_and_gadget(source);
    let canonical::Error::AmbiguousVariants(name, _, _) = &error else {
        panic!("expected AmbiguousVariants, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Small");
    assert_eq!(sole_label(&error), nth_range(source, "Small", 0));
}

/// An operator two imports expose is ambiguous where it is used, and the diagnostic says
/// that only an `import` line fixes it: an operator has no qualified spelling.
///
/// Mutation-checked by resolving a `Provided::Many` to its second entry in
/// `resolve_infix_operator`: the module canonicalizes and this goes red.
#[test]
fn an_operator_two_imports_expose_is_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (z)

        import Widget exposing (Size, one, (+))
        import Gadget exposing ((+))

        z : Size
        z = one + one
    "#};

    let error = sole_error_with_widget_and_gadget(source);
    let canonical::Error::AmbiguousOperators(name, candidates, _) = &error else {
        panic!("expected AmbiguousOperators, got {:?}", error);
    };
    assert_eq!(name.as_str(), "+");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "+", 2));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        error.message(),
        "the operator `+` is exposed by several imported modules"
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("no qualified spelling") && note.contains("`import` line")),
        "got {:?}",
        error.notes()
    );
}

/// An instance head naming a type two imports expose is ambiguous at the head's own type,
/// not resolved to either: the head is read through its own lookup, apart from an
/// annotation's.
///
/// Mutation-checked by replacing the `Provided::Many` arm of `instance_head_type` with
/// `Some(v) => Some(&v[0].0)`: the instance canonicalizes and this goes red.
#[test]
fn an_instance_head_naming_a_type_two_imports_expose_is_ambiguous() {
    let mut interfaces = interfaces_with_widget_and_gadget();
    publish(
        indoc::indoc! {r#"
            module Named exposing (Named)

            class Named a where
              describe : a -> a
        "#},
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Main exposing ()

        import Named exposing (Named)
        import Widget exposing (Size)
        import Gadget exposing (Size)

        instance Named Size where
          describe x =
            x
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [error @ canonical::Error::AmbiguousTypes(name, candidates, _)] = errors.as_slice() else {
        panic!("expected one AmbiguousTypes, got {:?}", errors);
    };
    assert_eq!(name.as_str(), "Size");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    // The head's `Size` is the third: the two `exposing` entries come first.
    assert_eq!(sole_label(error), nth_range(source, "Size", 2));
}

/// A type the module declares that two imports also expose is one clash naming both
/// imports, and not an ambiguity: the declaration is the name's one place, and the clash is
/// the thing to fix.
///
/// Mutation-checked by making `type_providers` return no provider for a `Provided::Many`:
/// the clash is not reported and this goes red.
#[test]
fn declaring_a_type_two_imports_expose_is_one_clash_naming_both() {
    let source = indoc::indoc! {r#"
        module Main exposing (Size(..))

        import Widget exposing (Size)
        import Gadget exposing (Size)

        type Size
          = Big

        y : Size
        y = Big
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_and_gadget());

    let (name, kind, _, imports) = sole_clash(&errors);
    assert_eq!(name, "Size");
    assert_eq!(kind, canonical::ClashKind::Type);
    let modules: Vec<_> = imports
        .iter()
        .map(|import| import.module.name().to_string())
        .collect();
    assert_eq!(modules, vec!["Widget", "Gadget"]);
}

/// An operator an implicit import and a written one expose is ambiguous, and since the
/// implicit import has no `exposing` list to edit, the note says how to replace it.
///
/// Mutation-checked by dropping the loop over the default candidates in the
/// `AmbiguousOperators` notes: the second assertion goes red.
#[test]
fn an_operator_a_default_import_exposes_is_ambiguous_and_the_note_says_how_to_drop_it() {
    let mut interfaces = interfaces_with_widget_and_gadget();
    // A `Basics` of this test's own, which the default import list brings in, exposing the
    // operator `Widget` also does.
    publish(
        indoc::indoc! {r#"
            module Basics exposing (Num(..), (+), plus)

            type Num
              = N

            plus : Num -> Num -> Num
            plus a b = a

            infix left 6 (+) = plus
        "#},
        &mut interfaces,
    );
    let source = indoc::indoc! {r#"
        module Main exposing (z)

        import Widget exposing (Size, one, (+))

        z : Size
        z = one + one
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [error @ canonical::Error::AmbiguousOperators(_, candidates, _)] = errors.as_slice() else {
        panic!("expected one AmbiguousOperators, got {:?}", errors);
    };
    assert!(
        ambiguous_modules(candidates)
            .contains(&("Basics".to_owned(), canonical::ImportOrigin::Default)),
        "got {:?}",
        candidates
    );

    use zelkova_compiler::PhaseError;
    assert!(
        error.notes().iter().any(|note| {
            note.contains("`Basics` is imported implicitly")
                && note.contains("import Basics exposing")
        }),
        "got {:?}",
        error.notes()
    );
}

/// Naming one module's operator and not the other's leaves it unambiguous, and so does a
/// name one module exposes twice over: `Size` and `Size(..)` in one list are one provider.
///
/// Mutation-checked by dropping the same-module arm of `insert_imported`: the second entry
/// of `Widget`'s list makes `Size` ambiguous with itself and this goes red.
#[test]
fn one_provider_is_not_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (z)

        import Widget exposing (Size, Size(..), one, (+))
        import Gadget exposing (two)

        z : Size
        z = one + Small
    "#};

    canonicalize_with_interfaces(source, &interfaces_with_widget_and_gadget())
        .expect("one module exposing each name is no ambiguity");
}

/// A qualified spelling picks one of two ambiguous unqualified ones, for a type and for a
/// constructor, and resolves to that module's declaration.
///
/// Mutation-checked by making `insert_foreign_union_type` register every spelling under the
/// unqualified name: `Widget.Size` and `Gadget.Small` are no longer found.
#[test]
fn a_qualified_spelling_resolves_when_the_unqualified_one_is_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (x, w)

        import Widget exposing (Size(..))
        import Gadget exposing (Size(..))

        x : Widget.Size
        x = Widget.Small

        w : Gadget.Size
        w = Gadget.Small
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_widget_and_gadget())
        .expect("a qualified name is not ambiguous");

    let declared = |name: &str| match module.values.get(&name.into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => tpe.clone(),
        other => panic!("expected a typed value, got {:?}", other),
    };
    assert_eq!(
        declared("x"),
        canonical::Type::Type(test_qual("Widget.Size"), vec![])
    );
    assert_eq!(
        declared("w"),
        canonical::Type::Type(test_qual("Gadget.Size"), vec![])
    );
}

// ── A class two imports expose (`LANG-95`) ──────────────────────────────────

/// `Widget` and `Gadget`, each declaring a class `Cls` with a member `show` of its own.
fn interfaces_with_two_classes() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Widget exposing (Cls)

            class Cls a where
              widgetShow : a -> a
        "#},
        &mut interfaces,
    );
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (Cls)

            class Cls a where
              gadgetShow : a -> a
        "#},
        &mut interfaces,
    );
    interfaces
}

/// The one error `source` is rejected with against [`interfaces_with_two_classes`].
fn sole_error_with_two_classes(source: &str) -> canonical::Error {
    let canonical::Canonicalized { mut errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_two_classes());
    assert_eq!(errors.len(), 1, "expected one error, got {:?}", errors);
    errors.remove(0)
}

/// A class two unqualified imports expose is ambiguous in the context of an annotation, and
/// the error names both modules and underlines the constraint.
///
/// Mutation-checked by making `constraints` resolve a `Provided::Many` class to its first
/// candidate: the module canonicalizes and this goes red.
#[test]
fn a_class_two_imports_expose_is_ambiguous_in_a_constraint() {
    let source = indoc::indoc! {r#"
        module Main exposing (f)

        import Widget exposing (Cls)
        import Gadget exposing (Cls)

        f : Cls a => a -> a
        f x =
          x
    "#};

    let error = sole_error_with_two_classes(source);
    let canonical::Error::AmbiguousClasses(name, candidates, _) = &error else {
        panic!("expected AmbiguousClasses, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Cls");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "Cls a", 0));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        error.message(),
        "the class `Cls` is exposed by several imported modules"
    );
    assert!(
        error
            .notes()
            .iter()
            .any(|note| note.contains("it is exposed by: Widget, Gadget")),
        "got {:?}",
        error.notes()
    );
}

/// The head of an instance names a class two imports expose: ambiguous, with the caret
/// under the head, and no second error for the bindings.
///
/// Mutation-checked by making `instance_head` resolve a `Provided::Many` class to its first
/// candidate: the instance binds to `Widget`'s class and this goes red.
#[test]
fn a_class_two_imports_expose_is_ambiguous_in_an_instance_head() {
    let source = indoc::indoc! {r#"
        module Main exposing (Foo)

        import Widget exposing (Cls)
        import Gadget exposing (Cls)

        type Foo
          = Foo

        instance Cls Foo where
          widgetShow x =
            x
    "#};

    let error = sole_error_with_two_classes(source);
    let canonical::Error::AmbiguousClasses(name, candidates, _) = &error else {
        panic!("expected AmbiguousClasses, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Cls");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "Cls Foo", 0));
}

/// A qualified spelling picks one of two ambiguous unqualified ones, so neither spelling is
/// ambiguous.
///
/// Mutation-checked by making `insert_foreign_class` register the qualified spelling under
/// the unqualified name: `Widget.Cls` is then ambiguous and this goes red.
#[test]
fn a_qualified_class_is_not_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (f)

        import Widget exposing (Cls)
        import Gadget exposing (Cls)

        f : Widget.Cls a => a -> a
        f x =
          x

        g : Gadget.Cls a => a -> a
        g x =
          x
    "#};

    canonicalize_with_interfaces(source, &interfaces_with_two_classes())
        .expect("a qualified class name is not ambiguous");
}

/// A module header exposing a class two imports expose is `ExportNotFound`, with no module
/// named (there is no one to name), and the label is under the exposed name.
///
/// Mutation-checked by making the arm of `do_exports` that reads `find_class` answer
/// `Ok((name.clone(), ExportType::Class))` for an ambiguous class: the header is accepted
/// and this goes red.
#[test]
fn exposing_a_class_two_imports_expose_is_export_not_found() {
    let source = indoc::indoc! {r#"
        module Main exposing (Cls)

        import Widget exposing (Cls)
        import Gadget exposing (Cls)
    "#};

    let error = sole_error_with_two_classes(source);
    let canonical::Error::ExportNotFound(name, canonical::ExportType::Class, module, _) = &error
    else {
        panic!("expected ExportNotFound for a class, got {:?}", error);
    };
    assert_eq!(name.as_str(), "Cls");
    assert!(module.is_empty(), "got {:?}", module);
    assert_eq!(sole_label(&error), nth_range(source, "Cls", 0));
}

/// One module exposing a class twice over is not two providers: `Cls` named by two `exposing`
/// entries of one `import` stays unambiguous.
///
/// Mutation-checked by dropping the same-module arm of `insert_imported`: `Cls` is then
/// ambiguous with itself and this goes red.
#[test]
fn one_module_exposing_a_class_twice_is_not_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing (f)

        import Widget exposing (Cls, Cls)

        f : Cls a => a -> a
        f x =
          x
    "#};

    canonicalize_with_interfaces(source, &interfaces_with_two_classes())
        .expect("one module exposing the class is no ambiguity");
}

// ── A declared constructor, operator or class against an import (`LANG-96`) ──

/// A `Widget` that exposes a type `Size` with a constructor `Small`, an operator `(+)` and a
/// class `Cls`, which is one of each table `import_clashes` reads beyond values and types.
fn interfaces_with_widget_of_every_table() -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Widget exposing (Size(..), (+), Cls)

            type Size
              = Small

            add : Size -> Size -> Size
            add a b = a

            infix left 6 (+) = add

            class Cls a where
              widgetShow : a -> a
        "#},
        &mut interfaces,
    );
    interfaces
}

/// A constructor an `exposing` entry brings in is an error where the module declares one of
/// the same spelling, at the variant, with the `Size(..)` entry as the secondary label. The
/// type `Mine` is not the clash, so the error is a constructor's.
///
/// Mutation-checked by making `import_clashes` read no providers for `ClashKind::Constructor`
/// (returning an empty `Vec` in place of `provided_by(env.find_type_constructor(name))`): the
/// module canonicalizes without an error and this goes red.
#[test]
fn declaring_a_constructor_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..))

        import Widget exposing (Size(..))

        type Mine
          = Small
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "Small");
    assert_eq!(kind, canonical::ClashKind::Constructor);
    assert_eq!(range_of_span(declaration), nth_range(source, "Small", 0));
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Constructors(entry) = import.via else {
        panic!("expected the type's entry, got {:?}", import.via);
    };
    assert_eq!(range_of_span(entry), nth_range(source, "Size(..)", 0));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        errors[0].message(),
        "the type constructor `Small` is declared in this module and also imported unqualified"
    );
    assert_eq!(
        label_ranges(&errors[0]),
        vec![
            (true, nth_range(source, "Small", 0)),
            (false, nth_range(source, "Size(..)", 0)),
        ]
    );
    assert!(
        errors[0]
            .notes()
            .iter()
            .any(|note| note.contains("a type's constructors come in with it")),
        "{:?}",
        errors[0].notes()
    );
}

/// The notes of the one clash `source` has, against `interfaces`.
fn sole_clash_notes(
    source: &str,
    interfaces: &HashMap<zelkova_compiler::name::Name, Interface>,
) -> Vec<String> {
    use zelkova_compiler::PhaseError;
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, interfaces);
    sole_clash(&errors);
    errors[0].notes()
}

/// An `import` that gives its module an alias replaces the module's own name as the
/// qualifier ([*Name resolution*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html)), so the qualified
/// spelling a clash note advises starts with the alias, for a value an `exposing` entry names
/// and for a constructor a `T(..)` entry brings in. The `import` the note names is the line
/// as written, and keeps the module's own name.
///
/// Mutation-checked by reading `import.module.name()` in place of `import.qualifier` in the
/// note: the notes advise `Widget.label` and `Widget.Small` and this goes red.
#[test]
fn a_clash_note_advises_the_alias_an_import_is_given() {
    let value = indoc::indoc! {r#"
        module Main exposing (label)

        import Widget as W exposing (label)

        label : Int
        label = 1
    "#};
    let notes = sole_clash_notes(value, &interfaces_with_widget());
    assert!(
        notes.iter().any(|note| note.contains("write `W.label`")
            && note.contains("`import Widget`")
            && !note.contains("Widget.label")),
        "{:?}",
        notes
    );

    let constructor = indoc::indoc! {r#"
        module Main exposing (Mine(..))

        import Widget as W exposing (Size(..))

        type Mine
          = Small
    "#};
    let notes = sole_clash_notes(constructor, &interfaces_with_widget_of_every_table());
    assert!(
        notes.iter().any(|note| note.contains("write `W.Small`")
            && note.contains("`import Widget`")
            && !note.contains("Widget.Small")),
        "{:?}",
        notes
    );
}

/// The same holds for the other two spellings of a note: a value an open `exposing (..)` list
/// brings in, where the note names the whole line, and a class member that comes in with its
/// class.
///
/// Mutation-checked by reading `import.module.name()` in place of `import.qualifier` in the
/// `ImportedVia::Line` arm, then in the `ImportedVia::Class` arm of the note: each notes
/// advises `Widget.label` or `Gadget.label` and the matching assertion goes red.
#[test]
fn a_clash_note_advises_the_alias_for_an_open_import_and_for_a_class() {
    let open = indoc::indoc! {r#"
        module Main exposing (label)

        import Widget as W exposing (..)

        label : Int
        label = 1
    "#};
    let notes = sole_clash_notes(open, &interfaces_with_widget());
    assert!(
        notes.iter().any(|note| note.contains("write `W.label`")
            && note.contains("`import Widget`")
            && !note.contains("Widget.label")),
        "{:?}",
        notes
    );

    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Gadget exposing (Named)

            class Named a where
              label : a -> Int
        "#},
        &mut interfaces,
    );
    let class = indoc::indoc! {r#"
        module Main exposing (label)

        import Gadget as G exposing (Named)

        label : Int
        label = 1
    "#};
    let notes = sole_clash_notes(class, &interfaces);
    assert!(
        notes.iter().any(|note| note.contains("write `G.label`")
            && note.contains("`import Gadget`")
            && !note.contains("Gadget.label")),
        "{:?}",
        notes
    );
}

/// An `import` with no alias is qualified by the module's own name, so the note advises it,
/// unchanged by the alias being supported.
///
/// Mutation-checked by registering the qualifier as a fixed `W` in `via`: the notes advise
/// `W.label` and this goes red.
#[test]
fn a_clash_note_advises_the_module_name_when_the_import_has_no_alias() {
    let value = indoc::indoc! {r#"
        module Main exposing (label)

        import Widget exposing (label)

        label : Int
        label = 1
    "#};
    assert_eq!(
        sole_clash_notes(value, &interfaces_with_widget())[1],
        "drop `label` from the `exposing` list of `import Widget` and write `Widget.label` where the imported one is meant, or rename the declaration"
    );

    let constructor = indoc::indoc! {r#"
        module Main exposing (Mine(..))

        import Widget exposing (Size(..))

        type Mine
          = Small
    "#};
    assert_eq!(
        sole_clash_notes(constructor, &interfaces_with_widget_of_every_table())[1],
        "`Small` is a constructor of a type that `import Widget` lists with `(..)`, and a type's constructors come in with it: list the type without `(..)` or drop it from the `exposing` list, and write `Widget.Small` where the imported one is meant, or rename the declaration"
    );
}

/// An operator an `exposing` entry brings in is an error where the module gives an `infix`
/// to the same operator, at the declaration, with the `(+)` entry as the secondary label.
/// The note does not offer a qualified spelling, which an operator has none of.
///
/// Mutation-checked by making `import_clashes` read no providers for `ClashKind::Operator`
/// (returning an empty `Vec` in place of `provided_by(env.find_infix(name))`): the module
/// canonicalizes without an error and this goes red.
#[test]
fn declaring_an_operator_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..))

        import Widget exposing ((+))

        type Mine
          = Big

        plus2 : Mine -> Mine -> Mine
        plus2 a b =
          a

        infix left 6 (+) = plus2
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "+");
    assert_eq!(kind, canonical::ClashKind::Operator);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "infix left 6 (+) = plus2", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Entry(entry) = import.via else {
        panic!("expected the entry, got {:?}", import.via);
    };
    assert_eq!(range_of_span(entry), nth_range(source, "(+)", 0));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        errors[0].message(),
        "the operator `+` is declared in this module and also imported unqualified"
    );
    let notes = errors[0].notes();
    assert!(
        notes
            .iter()
            .any(|note| note.contains("an operator has no qualified spelling")),
        "{:?}",
        notes
    );
    assert!(
        !notes.iter().any(|note| note.contains("Widget.+")),
        "{:?}",
        notes
    );
}

/// A class an `exposing` entry brings in is an error where the module declares a class of
/// the same name, at the `class` head, with the `Cls` entry as the secondary label. The
/// local class's own member `localShow` is not a clash.
///
/// Mutation-checked by making `import_clashes` read no providers for `ClashKind::Class`
/// (returning an empty `Vec` in place of `provided_by(env.find_class(name))`): the module
/// canonicalizes without an error and this goes red.
#[test]
fn declaring_a_class_an_import_exposes_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Cls)

        import Widget exposing (Cls)

        class Cls a where
          localShow : a -> a
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "Cls");
    assert_eq!(kind, canonical::ClashKind::Class);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "class Cls a where", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Entry(entry) = import.via else {
        panic!("expected the entry, got {:?}", import.via);
    };
    // The first `Cls` is the header's, the second the import's.
    assert_eq!(range_of_span(entry), nth_range(source, "Cls", 1));

    use zelkova_compiler::PhaseError;
    assert_eq!(
        errors[0].message(),
        "the class `Cls` is declared in this module and also imported unqualified"
    );
}

/// `exposing (..)` brings in the constructor, the operator and the class with no entry to
/// point at, so each clash labels the `import` line; a type that collides only through its
/// constructor is a constructor clash and not a type's, and one that collides through both
/// its name and a constructor is both.
///
/// Mutation-checked by making `via` return `None` for `Exposing::Open`: no clash is reported
/// and this goes red.
#[test]
fn an_open_import_clashes_with_a_declared_constructor_operator_and_class() {
    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..), Size(..), Cls)

        import Widget exposing (..)

        type Mine
          = Small

        type Size
          = Huge

        plus2 : Mine -> Mine -> Mine
        plus2 a b =
          a

        infix left 6 (+) = plus2

        class Cls a where
          localShow : a -> a
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let clashes: Vec<_> = errors
        .iter()
        .map(|error| match error {
            canonical::Error::DeclarationClashesWithImport {
                name,
                kind,
                imports,
                ..
            } => {
                let [import] = imports.as_slice() else {
                    panic!("expected one import, got {:?}", imports);
                };
                assert!(
                    matches!(import.via, canonical::ImportedVia::Line(_)),
                    "{:?}",
                    import.via
                );
                (name.as_str().to_owned(), *kind)
            }
            other => panic!("expected only clashes, got {:?}", other),
        })
        .collect();
    assert_eq!(
        clashes,
        vec![
            ("Size".to_owned(), canonical::ClashKind::Type),
            ("Small".to_owned(), canonical::ClashKind::Constructor),
            ("+".to_owned(), canonical::ClashKind::Operator),
            ("Cls".to_owned(), canonical::ClashKind::Class),
        ]
    );
}

/// A constructor an import exposes opaquely is not in the scope: `Size` named without `(..)`
/// brings in the type and none of its constructors, so a declared `Small` is free.
///
/// Mutation-checked by registering the constructors in the `Privacy::Private` arm of
/// `process_import`'s `Explicit` list (calling `insert_foreign_union_type` there): the declared
/// `Small` is reported and this goes red.
#[test]
fn declaring_a_constructor_an_import_leaves_opaque_is_not_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..))

        import Widget exposing (Size)

        type Mine
          = Small
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    assert!(errors.is_empty(), "got {:?}", errors);
}

/// A class shares the types namespace, so a type this module declares clashes with a class an
/// `exposing` entry brings in, and is reported as the type's declaration with the `Cls`
/// entry as the secondary label.
///
/// Mutation-checked by dropping `class_providers` from the `ClashKind::Type` arm of
/// `import_clashes`: the module canonicalizes without an error and this goes red.
#[test]
fn declaring_a_type_over_an_imported_class_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Cls(..))

        import Widget exposing (Cls)

        type Cls
          = Wrapped
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "Cls");
    assert_eq!(kind, canonical::ClashKind::Type);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "type Cls\n  = Wrapped", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Entry(entry) = import.via else {
        panic!("expected the entry, got {:?}", import.via);
    };
    // The first `Cls` is the header's, the second the import's.
    assert_eq!(range_of_span(entry), nth_range(source, "Cls", 1));
}

/// A class this module declares clashes with a type an `exposing` entry brings in, the
/// other direction of the shared types namespace.
///
/// Mutation-checked by dropping `type_providers` from the `ClashKind::Class` arm of
/// `import_clashes`: the module canonicalizes without an error and this goes red.
#[test]
fn declaring_a_class_over_an_imported_type_is_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Size)

        import Widget exposing (Size)

        class Size a where
          localShow : a -> a
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    let (name, kind, declaration, imports) = sole_clash(&errors);
    assert_eq!(name, "Size");
    assert_eq!(kind, canonical::ClashKind::Class);
    assert_eq!(
        range_of_span(declaration),
        nth_range(source, "class Size a where", 0)
    );
    let [import] = imports else {
        panic!("expected one import, got {:?}", imports);
    };
    assert_eq!(import.module.name().as_str(), "Widget");
    let canonical::ImportedVia::Entry(entry) = import.via else {
        panic!("expected the entry, got {:?}", import.via);
    };
    assert_eq!(range_of_span(entry), nth_range(source, "Size", 1));
}

/// The names an import reaches only under its qualifier are not in the unqualified scope: a
/// bare `import Widget` leaves the constructor, the operator, the class and the type free
/// to declare, and the cross-kind declarations of the shared types namespace with them.
///
/// Mutation-checked by making `process_import` treat every `exposing` list as `(..)`: the
/// constructor, the operator and the types are reported and this goes red.
#[test]
fn declaring_a_name_an_import_reaches_only_qualified_is_not_an_error() {
    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..), Size(..), Cls)

        import Widget

        type Mine
          = Small

        type Size
          = Huge

        plus2 : Mine -> Mine -> Mine
        plus2 a b =
          a

        infix left 6 (+) = plus2

        type Cls
          = Wrapped
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces_with_widget_of_every_table());

    assert!(errors.is_empty(), "got {:?}", errors);
}

/// A constructor, an operator and a class the default imports supply are replaced by a
/// declaration as a value and a type are: only an `import` the module wrote is one the
/// declaration clashes with. `Basics` is given a type with a constructor, an operator and
/// a class for it, as the default import `Basics (..)` exposes them.
///
/// Mutation-checked by treating a `via` of no line as `ImportedVia::Line` of the default
/// import's span: the three declarations are reported and this goes red.
#[test]
fn declaring_a_constructor_operator_or_class_the_default_imports_supply_is_not_an_error() {
    let mut interfaces = scalar_interfaces();
    let mut donor = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Donor exposing (Size(..), (+), Cls)

            type Size
              = Small

            add : Size -> Size -> Size
            add a b = a

            infix left 6 (+) = add

            class Cls a where
              widgetShow : a -> a
        "#},
        &mut donor,
    );
    let donor = &donor[&"Donor".into()];
    if let Some(basics) = interfaces.get_mut(&"Basics".into()) {
        basics.unions.extend(donor.unions.clone());
        basics.infixes.extend(donor.infixes.clone());
        basics.infix_functions.extend(donor.infix_functions.clone());
        basics.classes.extend(donor.classes.clone());
    }

    let source = indoc::indoc! {r#"
        module Main exposing (Mine(..), Cls)

        type Mine
          = Small

        plus2 : Mine -> Mine -> Mine
        plus2 a b =
          a

        infix left 6 (+) = plus2

        class Cls a where
          localShow : a -> a
    "#};
    let canonical::Canonicalized { errors, .. } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    assert!(errors.is_empty(), "got {:?}", errors);
}

/// The body of the unannotated value `name`.
fn value_body<'a>(module: &'a canonical::Module, name: &str) -> &'a canonical::Expression {
    match module.values.get(&name.into()) {
        Some(canonical::Value::Value { body, .. } | canonical::Value::TypedValue { body, .. }) => {
            body
        }
        other => panic!("`{}` is a value of the module, got {:?}", name, other),
    }
}

/// An operator in parentheses is a reference to the function its `infix` declaration
/// names, at the position it is written and bound to a name or applied: `plus = (+)`
/// is `add`, and `two = (+) 1 1` is `add` applied twice. The name is the function's,
/// qualified with the module that declared the operator, not the symbol.
///
/// Mutation-checked by making the `Operator` arm resolve the operator and then yield
/// `ExpressionKind::Hole`: the reference assertions go red.
#[test]
fn an_operator_in_parentheses_is_the_function_it_is_bound_to() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        add : Int -> Int -> Int
        add a _ =
          a

        infix left 6 (+) = add

        plus = (+)

        two = (+) 1 1
    "#};
    let module = canonicalize_with_interfaces(source, &scalar_interfaces())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    let plus = value_body(&module, "plus");
    assert!(
        matches!(&plus.kind, canonical::ExpressionKind::VarTopLevel(q) if q == &test_qual("Test.add")),
        "`(+)` is a reference to `add`, got {:?}",
        plus.kind
    );
    assert_eq!(
        range_of_span(plus.span),
        nth_range(source, "(+)", 1),
        "the reference covers the parentheses"
    );

    let canonical::ExpressionKind::Apply(outer, _, _) = &value_body(&module, "two").kind else {
        panic!("`(+) 1 1` is an application");
    };
    let canonical::ExpressionKind::Apply(callee, _, _) = &outer.kind else {
        panic!("`(+) 1` is an application");
    };
    assert!(
        matches!(&callee.kind, canonical::ExpressionKind::VarTopLevel(q) if q == &test_qual("Test.add")),
        "the callee is `add`, got {:?}",
        callee.kind
    );
}

/// A parenthesised operator an import brought in resolves to the function the exporting
/// module's `infix` names — `Widget.join` — though the importer exposes only the operator
/// and so cannot name that function itself.
///
/// Mutation-checked by building the `Imported` arm's reference from the operator's symbol
/// rather than `entry.infix.function_name`: the name is `Widget.+++` and this goes red.
#[test]
fn an_imported_operator_in_parentheses_is_the_exporters_function() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Widget exposing ((+++))

        joined = (+++)
    "#};
    let module = canonicalize_with_interfaces(source, &interfaces_with_infix_widget())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    let joined = value_body(&module, "joined");
    let canonical::ExpressionKind::VarForeign(name, _, _) = &joined.kind else {
        panic!("expected a foreign reference, got {:?}", joined.kind);
    };
    assert_eq!(name.to_name().as_str(), "Widget.join");
}

/// `(-)` is the subtraction function and `(-x)` a negation: the first is a reference to
/// the function `-` is bound to, the second an application of `Basics.negate`.
///
/// Mutation-checked by removing the grammar's `"(" <Op> ")"` alternative: `(-)` fails to
/// parse and `parse_source` panics, red; and by resolving `(-)` to a hole, which fails the
/// `minus` assertion.
#[test]
fn parenthesised_minus_is_subtraction_and_not_negation() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        sub : Int -> Int -> Int
        sub a _ =
          a

        infix left 6 (-) = sub

        minus = (-)

        negated x = (-x)
    "#};
    let module = canonicalize_with_interfaces(source, &core_basics_interfaces())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    assert!(
        matches!(&value_body(&module, "minus").kind, canonical::ExpressionKind::VarTopLevel(q) if q == &test_qual("Test.sub"))
    );

    // `(-x)` is `negate x`, and not `sub` of anything.
    assert_eq!(infix_shape(value_body(&module, "negated")), neg(var("x")));
}

/// An operator in parentheses that no `infix` declaration in scope names is a
/// `VariableNotFound` under the whole `(+++)`, parentheses included, and the module is
/// rejected.
///
/// Mutation-checked by handing `resolve_infix_operator` `NodeSpan::none()` in place of the
/// node's span: the label loses its range and this goes red.
#[test]
fn an_undeclared_operator_in_parentheses_is_reported_under_the_parentheses() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        plus = (+++)
    "#};
    let errors = canonicalize_with_interfaces(source, &scalar_interfaces())
        .expect_err("no operator `+++` is declared");

    let [error @ canonical::Error::VariableNotFound(missing, _, _)] = errors.as_slice() else {
        panic!("expected one VariableNotFound, got {:?}", errors);
    };
    assert_eq!(missing.as_str(), "Test.+++");
    assert_eq!(sole_label(error), range_of(source, "(+++)"));
}

/// An operator in parentheses that does not resolve is a hole where it stands, as an
/// unresolved name is, and the rest of the declaration is still read: `(+@@) zzz` reports
/// the operator and `zzz`, as `zzz (+@@)` does, and keeps the declaration.
///
/// Mutation-checked by returning the error from the `Operator` arm instead of pushing it
/// and yielding a hole: `h` is broken, only the operator is reported, and this goes red.
#[test]
fn an_unresolved_operator_in_parentheses_is_a_hole_and_the_rest_of_the_declaration_is_read() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        h = (+@@) zzz

        k = zzz (+@@)
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &scalar_interfaces());

    assert!(module.broken.is_empty(), "got {:?}", module.broken);
    for name in ["h", "k"] {
        let canonical::ExpressionKind::Apply(function, argument, _) =
            &value_body(&module, name).kind
        else {
            panic!("`{}` is an application", name);
        };
        let holes = [function, argument];
        assert!(
            holes
                .iter()
                .all(|e| matches!(e.kind, canonical::ExpressionKind::Hole)),
            "`{}` applies a hole to a hole, got {:?}",
            name,
            holes
        );
    }

    let mut missing: Vec<_> = errors
        .iter()
        .map(|error| match error {
            canonical::Error::VariableNotFound(name, _, _) => name.to_string(),
            other => panic!("expected only VariableNotFound, got {:?}", other),
        })
        .collect();
    // The order the two declarations are read in is not fixed, so only which names are
    // reported, and how often, is compared.
    missing.sort();
    assert_eq!(
        missing,
        vec!["Test.+@@", "Test.+@@", "Test.zzz", "Test.zzz"],
        "the same names are reported whichever side of the application they stand on"
    );
}

/// An operator two imports expose is ambiguous when written in parentheses too, and the
/// error is underlined at the whole `(+)`, parentheses included. The declaration is not
/// kept: an ambiguous name did resolve, so it is returned as an ambiguous variable is.
///
/// Mutation-checked by handing `resolve_infix_operator` `NodeSpan::none()` in place of the
/// node's span, which loses the label's range, and by turning `Provided::Many` into
/// `Provided::One` there, which reports nothing: both go red.
#[test]
fn an_operator_in_parentheses_two_imports_expose_is_ambiguous() {
    let source = indoc::indoc! {r#"
        module Main exposing ()

        import Widget exposing ((+))
        import Gadget exposing ((+))

        z = (+)
    "#};

    let error = sole_error_with_widget_and_gadget(source);
    let canonical::Error::AmbiguousOperators(name, candidates, _) = &error else {
        panic!("expected AmbiguousOperators, got {:?}", error);
    };
    assert_eq!(name.as_str(), "+");
    assert_eq!(
        ambiguous_modules(candidates),
        vec![
            ("Widget".to_owned(), canonical::ImportOrigin::Written),
            ("Gadget".to_owned(), canonical::ImportOrigin::Written),
        ]
    );
    assert_eq!(sole_label(&error), nth_range(source, "(+)", 2));
}

/// An operator whose exporting module's interface has no type for the function behind it
/// is reported as that function not found, under the whole `(+++)`, and is a hole: the
/// operator is in scope, so the error names `Widget.join` and not the operator.
///
/// Mutation-checked by building `InfixFunction::ImportedUntyped`'s reference from the
/// operator's symbol in `resolve_infix_operator`: the name is `Test.+++` and this goes red.
#[test]
fn an_imported_operator_with_no_function_type_is_reported_under_the_parentheses() {
    let mut interfaces = interfaces_with_infix_widget();
    if let Some(widget) = interfaces.get_mut(&"Widget".into()) {
        widget.values.remove(&"join".into());
        widget.infix_functions.remove(&"join".into());
    }
    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Widget exposing ((+++))

        joined = (+++)
    "#};

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [error @ canonical::Error::VariableNotFound(missing, _, _)] = errors.as_slice() else {
        panic!("expected one VariableNotFound, got {:?}", errors);
    };
    assert_eq!(missing.as_str(), "Widget.join");
    assert_eq!(sole_label(error), nth_range(source, "(+++)", 1));
    assert!(matches!(
        value_body(&module, "joined").kind,
        canonical::ExpressionKind::Hole
    ));
}

// ── LANG-44: a list literal is the `Cons` chain its elements spell ───────────

/// The interfaces a module reading list literals is canonicalized against: the scalars'
/// and `std/core`'s `List`.
fn interfaces_with_list() -> HashMap<zelkova_compiler::name::Name, Interface> {
    HashMap::from([basics_interface(), char_interface(), list_interface()])
}

/// The elements of `expression`, read back off the `Cons` chain a list literal becomes,
/// or a panic naming the node that is not one. Each `Cons` and the `Nil` that ends the
/// chain must be `List`'s own, named by `zelkova-core`'s `List` module.
fn list_elements(expression: &canonical::Expression) -> Vec<&canonical::Expression> {
    let nil = core_qual("List.Nil");
    let cons = core_qual("List.Cons");
    let mut elements = Vec::new();
    let mut rest = expression;
    loop {
        match &rest.kind {
            canonical::ExpressionKind::VarConstructor(name, _) if *name == nil => {
                return elements;
            }
            canonical::ExpressionKind::Apply(applied, tail, _) => match &applied.kind {
                canonical::ExpressionKind::Apply(constructor, element, _)
                    if matches!(
                        &constructor.kind,
                        canonical::ExpressionKind::VarConstructor(name, _) if *name == cons
                    ) =>
                {
                    elements.push(&**element);
                    rest = tail;
                }
                other => panic!("expected `Cons` applied to an element, got {:?}", other),
            },
            other => panic!("expected a `Cons` chain ending in `Nil`, got {:?}", other),
        }
    }
}

/// The `Int` literal `expression` is, or a panic.
fn int_literal(expression: &canonical::Expression) -> i64 {
    match expression.kind {
        canonical::ExpressionKind::Int(value) => value,
        ref other => panic!("expected an `Int` literal, got {:?}", other),
    }
}

/// `[]` is `Nil`, and `[1, 2, 3]` is `Cons 1 (Cons 2 (Cons 3 Nil))`: the first element is
/// the outermost `Cons`, and nested literals are chains of their own.
///
/// Mutation-checked twice: folding `elements` without `.rev()` in `list_literal` (the
/// elements come back as `[3, 2, 1]`), and naming `Nil` where `Cons` is named (no chain is
/// read back).
#[test]
fn a_list_literal_is_the_cons_chain_its_elements_spell() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        empty = []

        three = [1, 2, 3]

        nested = [[1], []]
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    assert!(list_elements(value_body(&module, "empty")).is_empty());

    let three: Vec<i64> = list_elements(value_body(&module, "three"))
        .into_iter()
        .map(int_literal)
        .collect();
    assert_eq!(three, vec![1, 2, 3]);

    let nested = list_elements(value_body(&module, "nested"));
    assert_eq!(nested.len(), 2, "got {:?}", nested);
    let first: Vec<i64> = list_elements(nested[0])
        .into_iter()
        .map(int_literal)
        .collect();
    assert_eq!(first, vec![1]);
    assert!(list_elements(nested[1]).is_empty());
}

/// The constructors a literal builds with are `List`'s, named by its declaration and not
/// through scope, so a module declaring a `Cons` and a `Nil` of its own changes nothing
/// about a literal.
///
/// Mutation-checked by naming the constructors through the module (`env.module_name()`
/// in place of `scalars::LIST`'s module in `list_literal`): the chain names
/// `Test.Cons` and goes red.
#[test]
fn a_list_literal_never_reads_constructors_through_scope() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Chain
          = Nil
          | Cons Int Chain

        two = [1, 2]
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    let two: Vec<i64> = list_elements(value_body(&module, "two"))
        .into_iter()
        .map(int_literal)
        .collect();
    assert_eq!(two, vec![1, 2]);
}

/// A literal in a module where `List` is not in reach is `ListUnavailable`, underlined at
/// the whole literal, and the literal is a hole: the declaration is kept and nothing
/// names a constructor the later phases could not find.
///
/// Mutation-checked by building the chain whether or not `knows_union` answers: no error
/// is reported and the body is a chain.
#[test]
fn a_list_literal_with_no_list_in_reach_is_reported_at_the_literal() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        two = [1, 2]
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [error @ canonical::Error::ListUnavailable(_, _)] = errors.as_slice() else {
        panic!("expected one ListUnavailable, got {:?}", errors);
    };
    assert_eq!(
        zelkova_compiler::PhaseError::message(error),
        "a list literal builds a `List`, and the `List` module is not imported here"
    );
    assert_eq!(sole_label(error), nth_range(source, "[1, 2]", 0));
    assert!(matches!(
        value_body(&module, "two").kind,
        canonical::ExpressionKind::Hole
    ));
}

/// `std/core`'s `List` module, written with the variants of a `zelkova-core` that declares
/// `List` differently, checked as a module of that package and published as an interface.
fn forked_list_interface(source: &str) -> (zelkova_compiler::name::Name, Interface) {
    let module = zelkova_compiler::check_module(
        &PackageName::core(),
        &HashMap::new(),
        &parse_source(source),
    )
    .unwrap_or_else(|error| panic!("expected the forked List to check, got {:?}", error));
    (
        module.canonical.name.name().clone(),
        module.to_interface(None),
    )
}

/// A `zelkova-core` whose `List` is in reach but declares no `Nil` and `Cons` is
/// `ListConstructorMissing` at the literal, naming the first constructor it lacks, and the
/// literal is a hole. Without it the literal canonicalizes and only the JavaScript emit
/// step refuses it, so a check-only run passes.
///
/// Mutation-checked by deleting the `declared` check in `list_literal`: no error is
/// reported and the body is a chain. Both shapes are exercised: no `Nil` at all, and a
/// `Cons` that takes one argument where a literal needs two.
#[test]
fn a_list_literal_against_a_list_without_nil_and_cons_is_reported_at_the_literal() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        two = [1, 2]
    "#};

    for (fork, missing, arguments) in [
        (
            "module List exposing (List)\n\ntype List a\n  = Empty\n  | Link a (List a)\n",
            "Nil",
            0,
        ),
        (
            "module List exposing (List)\n\ntype List a\n  = Nil\n  | Cons a\n",
            "Cons",
            2,
        ),
    ] {
        let interfaces = HashMap::from([
            basics_interface(),
            char_interface(),
            forked_list_interface(fork),
        ]);

        let canonical::Canonicalized { module, errors } =
            canonicalize_recovering_with_interfaces(source, &interfaces);

        let [error @ canonical::Error::ListConstructorMissing(_, constructor, expected, _)] =
            errors.as_slice()
        else {
            panic!("expected one ListConstructorMissing, got {:?}", errors);
        };
        assert_eq!((*constructor, *expected), (missing, arguments));
        assert_eq!(sole_label(error), nth_range(source, "[1, 2]", 0));
        assert!(
            matches!(
                value_body(&module, "two").kind,
                canonical::ExpressionKind::Hole
            ),
            "the literal should be a hole, got {:?}",
            value_body(&module, "two").kind
        );
    }
}

/// A literal in a module that imports a `List` which itself failed is not reported: that
/// interface is incomplete and holds no union, so a `ListUnavailable` here would only
/// restate the failure already reported for `List`. The import is written, because a
/// default import is applied only when the interface provides what it names, and an
/// empty one does not.
///
/// Mutation-checked by deleting `Error::ListUnavailable(..)` from `without_restated`: the
/// literal's `ListUnavailable` comes back beside nothing it explains, and this goes red.
#[test]
fn a_list_literal_is_not_reported_when_the_list_module_is_what_failed() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        import List

        two = [1, 2]
    "#};
    let list = Interface {
        module_name: zelkova_compiler::ModuleName::new(PackageName::core(), "List".into()),
        values: HashMap::new(),
        unions: HashMap::new(),
        opaque_declarations: Default::default(),
        uncrossable_unions: Default::default(),
        aliases: Default::default(),
        opaque_unions: Default::default(),
        infixes: HashMap::new(),
        infix_functions: HashMap::new(),
        derivation_values: HashMap::new(),
        derivation_classes: HashMap::new(),
        derivation_imports: Default::default(),
        superclasses: HashMap::new(),
        derivable_classes: HashMap::new(),
        classes: HashMap::new(),
        instances: Vec::new(),
        file: None,
        incomplete: true,
    };
    let interfaces = HashMap::from([basics_interface(), char_interface(), ("List".into(), list)]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    assert!(errors.is_empty(), "expected no error, got {:?}", errors);
    assert!(module.incomplete);
    assert!(matches!(
        value_body(&module, "two").kind,
        canonical::ExpressionKind::Hole
    ));
}

// ── LANG-45: a list pattern is the `Cons` chain its elements spell ───────────

/// The patterns of the branches of the `case` that is the body of the value `name`, in the
/// order written.
fn branch_patterns<'a>(module: &'a canonical::Module, name: &str) -> Vec<&'a canonical::Pattern> {
    match &value_body(module, name).kind {
        canonical::ExpressionKind::Case(_, branches) => {
            branches.iter().map(|branch| &branch.pattern).collect()
        }
        other => panic!("`{}` is a `case`, got {:?}", name, other),
    }
}

/// The elements of `pattern`, read back off the `Cons` chain a bracket pattern becomes, or
/// a panic naming the node that is not one. Each `Cons` and the `Nil` that ends the chain
/// must be `List`'s own, named by `zelkova-core`'s `List` module.
fn pattern_elements(pattern: &canonical::Pattern) -> Vec<&canonical::Pattern> {
    let list = core_qual("List.List");
    let mut elements = Vec::new();
    let mut rest = pattern;
    loop {
        match &rest.kind {
            canonical::PatternKind::Constructor { ctor, args }
                if ctor.tpe == list && ctor.name.as_str() == "Nil" && args.is_empty() =>
            {
                return elements;
            }
            canonical::PatternKind::Constructor { ctor, args }
                if ctor.tpe == list && ctor.name.as_str() == "Cons" =>
            {
                let [element, tail] = args.as_slice() else {
                    panic!("`Cons` takes two arguments, got {:?}", args);
                };
                elements.push(element);
                rest = tail;
            }
            other => panic!("expected a `Cons` chain ending in `Nil`, got {:?}", other),
        }
    }
}

/// The name a variable pattern binds, or a panic.
fn variable_name(pattern: &canonical::Pattern) -> &str {
    match &pattern.kind {
        canonical::PatternKind::Variable(name) => name.as_str(),
        other => panic!("expected a variable pattern, got {:?}", other),
    }
}

/// `[]` is `Nil`, and `[a, _, c]` is `Cons a (Cons _ (Cons c Nil))`: the first element is
/// the outermost `Cons`, a nested bracket pattern is a chain of its own, and `Nil` takes no
/// argument.
///
/// Mutation-checked by folding `elements` without `.rev()` in `list_pattern` (the names come
/// back as `c, _, a`), and by naming `Nil` where `Cons` is named (no chain is read back).
#[test]
fn a_bracket_pattern_is_the_cons_chain_its_elements_spell() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f xs =
          case xs of
            [] ->
              0

            [a, _, c] ->
              0

            [[x], []] ->
              0

            _ ->
              0
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let patterns = branch_patterns(&module, "f");

    assert!(pattern_elements(patterns[0]).is_empty());

    let three = pattern_elements(patterns[1]);
    assert_eq!(three.len(), 3, "got {:?}", three);
    assert_eq!(variable_name(three[0]), "a");
    assert!(matches!(three[1].kind, canonical::PatternKind::Anything));
    assert_eq!(variable_name(three[2]), "c");

    let nested = pattern_elements(patterns[2]);
    assert_eq!(nested.len(), 2, "got {:?}", nested);
    let first = pattern_elements(nested[0]);
    assert_eq!(first.len(), 1);
    assert_eq!(variable_name(first[0]), "x");
    assert!(pattern_elements(nested[1]).is_empty());
}

/// `first :: rest` is `Cons first rest`, `a :: b :: rest` is `Cons a (Cons b rest)`, and
/// `Circle n :: rest` is a `Cons` whose first argument is the one-argument constructor
/// pattern `Circle n`: the arguments are the two sides in the order written.
///
/// Mutation-checked by building `cons_pattern`'s arguments as `vec![rest, first]`: the first
/// case reads `rest` as the first element and goes red.
#[test]
fn a_cons_pattern_is_cons_applied_to_its_two_sides() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Shape
          = Dot
          | Circle Int

        f xs =
          case xs of
            first :: rest ->
              0

            a :: b :: tail ->
              0

            Circle n :: more ->
              0

            _ ->
              0
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let patterns = branch_patterns(&module, "f");
    let list = core_qual("List.List");

    let canonical::PatternKind::Constructor { ctor, args } = &patterns[0].kind else {
        panic!("expected a constructor pattern, got {:?}", patterns[0].kind);
    };
    assert_eq!((&ctor.tpe, ctor.name.as_str()), (&list, "Cons"));
    assert_eq!(
        args.iter().map(variable_name).collect::<Vec<_>>(),
        vec!["first", "rest"]
    );

    let canonical::PatternKind::Constructor { args, .. } = &patterns[1].kind else {
        panic!("expected a constructor pattern, got {:?}", patterns[1].kind);
    };
    assert_eq!(variable_name(&args[0]), "a");
    let canonical::PatternKind::Constructor { ctor, args } = &args[1].kind else {
        panic!("expected the rest to be a `Cons`, got {:?}", args[1].kind);
    };
    assert_eq!((&ctor.tpe, ctor.name.as_str()), (&list, "Cons"));
    assert_eq!(
        args.iter().map(variable_name).collect::<Vec<_>>(),
        vec!["b", "tail"]
    );

    let canonical::PatternKind::Constructor { args, .. } = &patterns[2].kind else {
        panic!("expected a constructor pattern, got {:?}", patterns[2].kind);
    };
    let canonical::PatternKind::Constructor { ctor, args: circle } = &args[0].kind else {
        panic!("expected `Circle n`, got {:?}", args[0].kind);
    };
    assert_eq!(ctor.name.as_str(), "Circle");
    assert_eq!(
        circle.iter().map(variable_name).collect::<Vec<_>>(),
        vec!["n"]
    );
    assert_eq!(variable_name(&args[1]), "more");
}

/// A bracket pattern and a cons name `Nil` and `Cons` by `List`'s declaration, never through
/// scope, so a module declaring a `Nil` and a `Cons` of its own changes nothing about
/// `[]` or `x :: xs`.
///
/// Mutation-checked by finding the constructors through scope in `list_constructors`
/// (`env.find_type_constructor` on `Nil` and `Cons`): the patterns name `Test.Nil` and
/// this goes red.
#[test]
fn a_list_pattern_never_reads_constructors_through_scope() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        type Chain
          = Nil
          | Cons Int Chain

        f xs =
          case xs of
            [] ->
              0

            first :: rest ->
              0
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let patterns = branch_patterns(&module, "f");
    let list = core_qual("List.List");

    for pattern in patterns {
        let canonical::PatternKind::Constructor { ctor, .. } = &pattern.kind else {
            panic!("expected a constructor pattern, got {:?}", pattern.kind);
        };
        assert_eq!(ctor.tpe, list, "got {:?}", ctor);
    }
}

/// The synthesised constructor patterns carry the spans of what was written. The outermost
/// `Cons` of `[a, b]` and its `Nil` span the whole bracket pattern, so a value that is not a
/// list is blamed on all of it; the `Cons` holding `b` spans `b`. The `Cons` of
/// `first :: rest` spans the whole of it.
///
/// Mutation-checked by giving every `Cons` of `list_pattern` the pattern's span: the inner
/// `Cons` spans `[a, b]` and the second assertion goes red.
#[test]
fn a_list_pattern_blames_what_was_written() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f xs =
          case xs of
            [a, b] ->
              0

            first :: rest ->
              0

            _ ->
              0
    "#};

    let module = canonicalize_with_interfaces(source, &interfaces_with_list())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let patterns = branch_patterns(&module, "f");
    let range = |pattern: &canonical::Pattern| {
        pattern
            .span
            .span()
            .map(|span| span.to_range())
            .expect("a pattern written in the source has a span")
    };

    assert_eq!(range(patterns[0]), nth_range(source, "[a, b]", 0));
    let canonical::PatternKind::Constructor { args, .. } = &patterns[0].kind else {
        panic!("expected a constructor pattern, got {:?}", patterns[0].kind);
    };
    let open = nth_range(source, "[a, b]", 0).start;
    assert_eq!(range(&args[0]), open + 1..open + 2);
    let canonical::PatternKind::Constructor { args: tail, .. } = &args[1].kind else {
        panic!("expected the rest to be a `Cons`, got {:?}", args[1].kind);
    };
    assert_eq!(range(&args[1]), open + 4..open + 5);
    assert_eq!(range(&tail[0]), open + 4..open + 5);
    assert_eq!(range(patterns[1]), nth_range(source, "first :: rest", 0));
}

/// A list pattern in a module where `List` is not in reach is `ListUnavailable`, underlined
/// at the whole pattern, and the pattern is a hole holding its elements: the names they bind
/// are still in scope, so the branch's use of one is not a second error.
///
/// Mutation-checked by building the hole with no arguments in `list_pattern` and
/// `cons_pattern`: `a` and `first` come back as unresolved names and this goes red.
#[test]
fn a_list_pattern_with_no_list_in_reach_is_reported_at_the_pattern() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f xs =
          case xs of
            [a, b] ->
              a

            first :: rest ->
              first

            _ ->
              xs
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [
        bracket @ canonical::Error::ListUnavailable(_, canonical::ListForm::BracketPattern),
        cons @ canonical::Error::ListUnavailable(_, canonical::ListForm::ConsPattern),
    ] = errors.as_slice()
    else {
        panic!("expected two ListUnavailable, got {:?}", errors);
    };
    assert_eq!(
        zelkova_compiler::PhaseError::message(bracket),
        "a list pattern matches a `List`, and the `List` module is not imported here"
    );
    assert_eq!(
        zelkova_compiler::PhaseError::message(cons),
        "a cons pattern matches a `List`, and the `List` module is not imported here"
    );
    assert_eq!(sole_label(bracket), nth_range(source, "[a, b]", 0));
    assert_eq!(sole_label(cons), nth_range(source, "first :: rest", 0));
    for pattern in &branch_patterns(&module, "f")[..2] {
        assert!(
            matches!(&pattern.kind, canonical::PatternKind::Hole(args) if args.len() == 2),
            "expected a hole holding both sides, got {:?}",
            pattern.kind
        );
    }
}

/// A `zelkova-core` whose `List` is in reach but declares no `Nil` and `Cons` is
/// `ListConstructorMissing` at a list pattern, naming the first constructor it lacks and
/// the form that was written, and the pattern is a hole.
///
/// Mutation-checked by passing `ListForm::Literal` from `list_pattern` and `cons_pattern`:
/// the form assertion goes red.
#[test]
fn a_list_pattern_against_a_list_without_nil_and_cons_is_reported_at_the_pattern() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        f xs =
          case xs of
            [a] ->
              0

            first :: rest ->
              0

            _ ->
              0
    "#};
    let fork = "module List exposing (List)\n\ntype List a\n  = Empty\n  | Link a (List a)\n";
    let interfaces = HashMap::from([
        basics_interface(),
        char_interface(),
        forked_list_interface(fork),
    ]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    let [
        bracket @ canonical::Error::ListConstructorMissing(
            _,
            "Nil",
            0,
            canonical::ListForm::BracketPattern,
        ),
        cons @ canonical::Error::ListConstructorMissing(
            _,
            "Nil",
            0,
            canonical::ListForm::ConsPattern,
        ),
    ] = errors.as_slice()
    else {
        panic!("expected two ListConstructorMissing, got {:?}", errors);
    };
    assert_eq!(sole_label(bracket), nth_range(source, "[a]", 0));
    assert_eq!(sole_label(cons), nth_range(source, "first :: rest", 0));
    assert_eq!(
        zelkova_compiler::PhaseError::message(cons),
        "a cons pattern matches a `List` by `Nil`, and the `List` in reach declares no such constructor taking no arguments"
    );
    assert!(matches!(
        branch_patterns(&module, "f")[0].kind,
        canonical::PatternKind::Hole(_)
    ));
}

/// A list pattern in a module that imports a `List` which itself failed is not reported, as
/// a literal is not: that interface is incomplete and holds no union.
///
/// Mutation-checked by deleting `Error::ListUnavailable(..)` from `without_restated`: the
/// pattern's `ListUnavailable` comes back beside nothing it explains, and this goes red.
#[test]
fn a_list_pattern_is_not_reported_when_the_list_module_is_what_failed() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        import List

        f xs =
          case xs of
            [] ->
              0

            _ ->
              1
    "#};
    let list = Interface {
        module_name: zelkova_compiler::ModuleName::new(PackageName::core(), "List".into()),
        values: HashMap::new(),
        unions: HashMap::new(),
        opaque_declarations: Default::default(),
        uncrossable_unions: Default::default(),
        aliases: Default::default(),
        opaque_unions: Default::default(),
        infixes: HashMap::new(),
        infix_functions: HashMap::new(),
        derivation_values: HashMap::new(),
        derivation_classes: HashMap::new(),
        derivation_imports: Default::default(),
        superclasses: HashMap::new(),
        derivable_classes: HashMap::new(),
        classes: HashMap::new(),
        instances: Vec::new(),
        file: None,
        incomplete: true,
    };
    let interfaces = HashMap::from([basics_interface(), char_interface(), ("List".into(), list)]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    assert!(errors.is_empty(), "expected no error, got {:?}", errors);
    assert!(module.incomplete);
}

/// A list pattern can fail, so it is not a destructuring `let`'s pattern: `[a]`, `[]` and
/// `first :: rest` are each `RefutableLetPattern`, though `List`'s constructors are in no
/// scope to count as siblings. A pattern that cannot fail beside one is still accepted.
///
/// Mutation-checked by deleting the `declared > 1` half of `refutable_part`'s constructor arm:
/// the three bindings canonicalize and this goes red.
#[test]
fn a_list_pattern_is_refutable_in_a_let() {
    for pattern in ["[a]", "[]", "first :: rest"] {
        let source = format!(
            "module Test exposing ()\n\nf xs =\n  let\n    {} = xs\n  in\n  0\n",
            pattern
        );

        let errors = canonicalize_with_interfaces(&source, &interfaces_with_list())
            .expect_err("a list pattern can fail");

        let [canonical::Error::RefutableLetPattern(span)] = errors.as_slice() else {
            panic!(
                "expected RefutableLetPattern for `{}`, got {:?}",
                pattern, errors
            );
        };
        assert_eq!(
            span.span().map(|s| s.to_range()),
            Some(nth_range(&source, pattern, 0)),
            "for `{}`",
            pattern
        );
    }
}

/// Independent errors in different functions come back in the order the functions are
/// written. Each run of `canonicalize_with_scalars` builds the module afresh, so the
/// module is canonicalized twenty-five times: an order that depended on a hash map's
/// per-map seed would come out differently on at least one of them, and one run of six
/// would match the source's order by chance only one time in 720 (`BUG-54`).
#[test]
fn independent_errors_come_back_in_source_order() {
    let source = indoc::indoc! {r#"
        module Test exposing (a, b, c, d, e, f)

        a : Int
        a = missing1

        b : Int
        b = missing2

        c : Int
        c = missing3

        d : Int
        d = missing4

        e : Int
        e = missing5

        f : Int
        f = missing6
    "#};
    let expected = (1..=6)
        .map(|n| format!("Test.missing{}", n))
        .collect::<Vec<_>>();

    for run in 0..25 {
        let errors = canonicalize_with_scalars(source).expect_err("no `missingN` exists");
        let names = errors
            .iter()
            .map(|error| match error {
                canonical::Error::VariableNotFound(name, ..) => name.to_string(),
                other => panic!("expected VariableNotFound, got {:?}", other),
            })
            .collect::<Vec<_>>();
        assert_eq!(names, expected, "run {}", run);
    }
}

/// A function's place in the order is where its name first appears, and an annotation
/// counts as an appearance: `x : Int` stands before `y`'s binding, so the error about `x`
/// (its annotation stands apart from its binding) comes before `y`'s, even though `x`'s
/// binding is written after `y`'s. This is the rule `Module::functions` documents, and it
/// is what tells it apart from ordering by first binding.
#[test]
fn an_annotation_is_a_functions_first_appearance_in_the_error_order() {
    let source = indoc::indoc! {r#"
        module Test exposing (x, y)

        x : Int

        y = missing_y

        x = missing_x
    "#};

    let errors = canonicalize_with_scalars(source).expect_err("`x`'s annotation stands apart");
    let at_x = errors
        .iter()
        .position(|error| matches!(error, canonical::Error::AnnotationApart(name, ..) if name.to_string() == "x"))
        .expect("`x`'s annotation stands apart from its binding");
    let at_y = errors
        .iter()
        .position(|error| matches!(error, canonical::Error::VariableNotFound(name, ..) if name.to_string() == "Test.missing_y"))
        .expect("`missing_y` is not in scope");
    assert!(at_x < at_y, "the error about `x` first, got {:?}", errors);
}

// ── LANG-4: prefix negation is `Basics.negate`, named by its declaration ─────
//
// `-e` is read as `Basics.negate` applied to `e`, and `negate` is named by its
// declaration and never looked up in scope, so nothing a module declares, binds or
// writes on its `import` lines changes what `-e` means. Where `Basics` is not in reach
// at all, the negation is `NegateUnavailable` at the `-`.

/// Whether `e` is `Basics.negate` of `std/core` applied to the local `operand`, with the
/// reference to `negate` underlined at the `-` and nothing else.
fn is_negation_of(source: &str, e: &canonical::Expression, operand: &str) -> bool {
    let canonical::ExpressionKind::Apply(function, argument, _) = &e.kind else {
        return false;
    };
    let minus = nth_range(source, "-", 0);
    matches!(
        &function.kind,
        canonical::ExpressionKind::VarForeign(q, package, _)
            if q == &core_qual("Basics.negate") && package == &PackageName::core()
    ) && function
        .span
        .span()
        .map(|s| s.start.0 as usize..s.end.0 as usize)
        == Some(minus)
        && matches!(&argument.kind, canonical::ExpressionKind::VarLocal(n) if n.as_str() == operand)
}

/// A module declaring a `negate` of its own, a parameter named `negate`, and a `let`
/// binding named `negate`: in each, `-x` is still `Basics.negate x`.
///
/// Mutation-checked by resolving the negation through scope first — `env.find_value` on
/// the bare name `negate` in `negation` (`canonical/mod.rs`) — which turns the first body
/// into a `VarTopLevel` of `Test.negate` (red).
#[test]
fn a_negate_in_scope_does_not_capture_prefix_negation() {
    let declared = indoc::indoc! {r#"
        module Test exposing ()

        negate x =
          x

        opposite x =
          -x
    "#};
    let parameter = indoc::indoc! {r#"
        module Test exposing ()

        opposite negate x =
          -x
    "#};
    let bound = indoc::indoc! {r#"
        module Test exposing ()

        opposite x =
          let
            negate y =
              y
          in
          -x
    "#};

    for source in [declared, parameter] {
        let module = canonicalize_with_interfaces(source, &core_basics_interfaces())
            .unwrap_or_else(|errors| {
                panic!("expected the module to canonicalize, got {:?}", errors)
            });
        let body = value_body(&module, "opposite");
        assert!(
            is_negation_of(source, body, "x"),
            "`-x` should be `Basics.negate x`, got {:?}",
            body
        );
    }

    let module = canonicalize_with_interfaces(bound, &core_basics_interfaces())
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    let canonical::ExpressionKind::Let(_, body) = &value_body(&module, "opposite").kind else {
        panic!(
            "expected a `let`, got {:?}",
            value_body(&module, "opposite")
        );
    };
    assert!(
        is_negation_of(bound, body, "x"),
        "`-x` should be `Basics.negate x`, got {:?}",
        body
    );
}

/// A written import of `Basics` that leaves `negate` unexposed, or reachable only under an
/// alias, leaves `-x` meaning `Basics.negate x`.
///
/// Mutation-checked by resolving the negation through scope under the qualified spelling
/// `Basics.negate`: the aliased import has no such spelling and the exposing one no bare
/// `negate`, and the first source reports `VariableNotFound` (red).
#[test]
fn prefix_negation_needs_no_spelling_of_negate_in_scope() {
    for source in [
        indoc::indoc! {r#"
            module Test exposing ()

            import Basics as B

            opposite x =
              -x
        "#},
        indoc::indoc! {r#"
            module Test exposing ()

            import Basics exposing (Int)

            opposite x =
              -x
        "#},
    ] {
        let module = canonicalize_with_interfaces(source, &core_basics_interfaces())
            .unwrap_or_else(|errors| {
                panic!("expected the module to canonicalize, got {:?}", errors)
            });
        let body = value_body(&module, "opposite");
        assert!(
            is_negation_of(source, body, "x"),
            "`-x` should be `Basics.negate x`, got {:?}",
            body
        );
    }
}

/// A module of `zelkova-core` receives no default import, so `-x` there reads `Basics`
/// only through an `import` of it. With none, it is `NegateUnavailable` under the `-`,
/// and the negation is a hole; with one, it is `Basics.negate x`.
///
/// Mutation-checked by building the reference whether or not `declared_value` answers
/// (a `VarForeign` of `Basics.negate` with no type): no error is reported (red).
#[test]
fn prefix_negation_with_no_basics_in_reach_is_reported_at_the_minus() {
    let without = indoc::indoc! {r#"
        module Helper exposing ()

        opposite x =
          -x
    "#};
    let canonical::Canonicalized { module, errors } = canonical::canonicalize_recovering(
        &PackageName::core(),
        &core_basics_interfaces(),
        &parse_source(without),
    );

    let [error @ canonical::Error::NegateUnavailable(_)] = errors.as_slice() else {
        panic!("expected one NegateUnavailable, got {:?}", errors);
    };
    assert_eq!(
        zelkova_compiler::PhaseError::message(error),
        "a `-` before an expression negates it with `Basics.negate`, and the `Basics` module is not imported here"
    );
    assert_eq!(sole_label(error), nth_range(without, "-", 0));
    assert!(matches!(
        value_body(&module, "opposite").kind,
        canonical::ExpressionKind::Hole
    ));

    let with = indoc::indoc! {r#"
        module Helper exposing ()

        import Basics

        opposite x =
          -x
    "#};
    let module = canonical::canonicalize(
        &PackageName::core(),
        &core_basics_interfaces(),
        &parse_source(with),
    )
    .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));
    assert!(is_negation_of(with, value_body(&module, "opposite"), "x"));
}

/// A `Basics` that is in reach and declares no `negate` is `NegateMissing` at the `-`, and
/// the negation is a hole: `NegateUnavailable` would say the module is not imported, with
/// the `import` written above the caret. Three ways to be in reach: imported exposing
/// something, imported under an alias, and being `Basics` itself.
///
/// Mutation-checked by pushing `NegateUnavailable` whatever `module_in_reach` answers in
/// `negation` (`canonical/mod.rs`): every source reports the other variant (red). Making
/// `module_in_reach` answer `false` for the module's own name turns the third source red
/// alone.
#[test]
fn prefix_negation_against_a_basics_without_negate_is_reported_at_the_minus() {
    let fork = "module Basics exposing (Int)\n\ntype Int = Int\n";
    let interfaces = HashMap::from([forked_list_interface(fork)]);

    for source in [
        indoc::indoc! {r#"
            module Test exposing ()

            import Basics exposing (Int)

            opposite x =
              -x
        "#},
        indoc::indoc! {r#"
            module Test exposing ()

            import Basics as B

            opposite x =
              -x
        "#},
    ] {
        let canonical::Canonicalized { module, errors } =
            canonicalize_recovering_with_interfaces(source, &interfaces);

        let [error @ canonical::Error::NegateMissing(_)] = errors.as_slice() else {
            panic!("expected one NegateMissing, got {:?}", errors);
        };
        assert_eq!(
            zelkova_compiler::PhaseError::message(error),
            "a `-` before an expression negates it with `Basics.negate`, and the `Basics` in reach declares no `negate`"
        );
        assert_eq!(sole_label(error), nth_range(source, "-", 0));
        assert!(matches!(
            value_body(&module, "opposite").kind,
            canonical::ExpressionKind::Hole
        ));
    }

    let itself = indoc::indoc! {r#"
        module Basics exposing (Int)

        type Int = Int

        opposite x =
          -x
    "#};
    let canonical::Canonicalized { errors, .. } = canonical::canonicalize_recovering(
        &PackageName::core(),
        &HashMap::new(),
        &parse_source(itself),
    );
    let [error @ canonical::Error::NegateMissing(_)] = errors.as_slice() else {
        panic!("expected one NegateMissing, got {:?}", errors);
    };
    assert_eq!(sole_label(error), nth_range(itself, "-", 0));
}

/// In `Basics` itself, `-x` is the module's own `negate`, the member of the `Number` it
/// declares.
///
/// Mutation-checked by making the root's `declared_value` answer `None` for this module's
/// own name: the negation is a hole beside a `NegateUnavailable` (red).
#[test]
fn prefix_negation_in_basics_is_its_own_negate() {
    let source = indoc::indoc! {r#"
        module Basics exposing (Number)

        class Number a where
          negate : a -> a

        opposite x =
          -x
    "#};
    let module = canonicalize_exempt_package(source)
        .unwrap_or_else(|errors| panic!("expected the module to canonicalize, got {:?}", errors));

    let body = value_body(&module, "opposite");
    let canonical::ExpressionKind::Apply(function, _, _) = &body.kind else {
        panic!("expected an application, got {:?}", body);
    };
    assert!(
        matches!(&function.kind, canonical::ExpressionKind::VarTopLevel(q) if q == &core_qual("Basics.negate")),
        "expected this module's `negate`, got {:?}",
        function
    );
}

/// A negation in a module that imports a `Basics` which itself failed is not reported:
/// that interface is incomplete and may lack `negate`, so a `NegateMissing` would only
/// restate the failure already reported for `Basics`. The same holds where `Basics` is
/// not imported at all but another import failed, which is `NegateUnavailable`'s case.
///
/// Mutation-checked by deleting `Error::NegateMissing(..)` from `without_restated`, which
/// turns the first half red, and `Error::NegateUnavailable(..)`, which turns the second
/// half red.
#[test]
fn prefix_negation_is_not_reported_when_basics_is_what_failed() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        import Basics exposing ()

        opposite x =
          -x
    "#};
    let basics = Interface {
        module_name: zelkova_compiler::ModuleName::new(PackageName::core(), "Basics".into()),
        values: HashMap::new(),
        unions: HashMap::new(),
        opaque_declarations: Default::default(),
        uncrossable_unions: Default::default(),
        aliases: Default::default(),
        opaque_unions: Default::default(),
        infixes: HashMap::new(),
        infix_functions: HashMap::new(),
        derivation_values: HashMap::new(),
        derivation_classes: HashMap::new(),
        derivation_imports: Default::default(),
        superclasses: HashMap::new(),
        derivable_classes: HashMap::new(),
        classes: HashMap::new(),
        instances: Vec::new(),
        file: None,
        incomplete: true,
    };
    let interfaces = HashMap::from([("Basics".into(), basics)]);

    let canonical::Canonicalized { module, errors } =
        canonicalize_recovering_with_interfaces(source, &interfaces);

    assert!(errors.is_empty(), "expected no error, got {:?}", errors);
    assert!(module.incomplete);
    assert!(matches!(
        value_body(&module, "opposite").kind,
        canonical::ExpressionKind::Hole
    ));

    let unimported = indoc::indoc! {r#"
        module Helper exposing ()

        import Gone

        opposite x =
          -x
    "#};
    let canonical::Canonicalized { module, errors } = canonical::canonicalize_recovering(
        &PackageName::core(),
        &HashMap::new(),
        &parse_source(unimported),
    );

    assert!(
        errors
            .iter()
            .all(|error| !matches!(error, canonical::Error::NegateUnavailable(_))),
        "expected no NegateUnavailable, got {:?}",
        errors
    );
    assert!(module.incomplete);
}

// ── Lambdas (LANG-34) ─────────────────────────────────────────────────────────

/// The names and the kinds of name in `f`'s body, a lambda of `depth` parameters.
fn lambda_body(module: &canonical::Module, depth: usize) -> &canonical::Expression {
    let mut body = value_body(module, "f");
    for _ in 0..depth {
        let canonical::ExpressionKind::Lambda(_, inner) = &body.kind else {
            panic!("expected a lambda, got {:?}", body.kind);
        };
        body = inner;
    }
    body
}

/// A lambda's parameter is a local in its body, whatever else has its name: a top-level
/// declaration, a declaration's parameter, or an outer lambda's, which a second parameter of
/// one spelling is.
///
/// Neutralised by dropping `scoped.expose_pattern` from the `Lambda` arm of
/// `Expression::from_parser`: `g` is then the top-level function.
#[test]
fn a_lambdas_parameter_shadows_what_encloses_it() {
    for (source, depth) in [
        ("module Test exposing ()\n\ng = 1\n\nf = \\g -> g\n", 1),
        ("module Test exposing ()\n\nf g = \\g -> g\n", 1),
        ("module Test exposing ()\n\nf = \\g g -> g\n", 2),
        ("module Test exposing ()\n\nf = \\(_, g) -> g\n", 1),
    ] {
        let module = canonicalize_standalone(source).expect(source);
        assert!(
            matches!(
                &lambda_body(&module, depth).kind,
                canonical::ExpressionKind::VarLocal(name) if name.as_str() == "g"
            ),
            "{source}"
        );
    }
}

/// The parameter is no name outside the body.
///
/// Neutralised by dropping `scoped.expose_pattern` from the `Lambda` arm: the first `x` is
/// then an error beside the second.
#[test]
fn a_lambdas_parameter_is_not_in_scope_outside_it() {
    let source = "module Test exposing ()\n\nf = (\\x -> x, x)\n";
    let errors = canonicalize_standalone(source).expect_err("`x` is bound in the lambda alone");
    assert_eq!(errors.len(), 1, "got {:?}", errors);
}

/// A parameter that can fail, and one binding a name twice, are each an error at the part of
/// the pattern that is wrong, and the body is read all the same: `gone` is reported beside it.
///
/// Neutralised by dropping, one at a time, the two `unresolved.extend` of the `Lambda` arm of
/// `Expression::from_parser`: only `gone` is then reported.
#[test]
fn a_lambdas_parameter_cannot_fail_and_binds_a_name_once() {
    use zelkova_compiler::PhaseError;

    for (parameter, at, message) in [
        (
            "(a, 1)",
            "1",
            "the pattern of this lambda's parameter can fail to match",
        ),
        (
            "(a, a)",
            "a",
            "`a` is bound more than once in one binding position",
        ),
    ] {
        let source = format!("module Test exposing ()\n\nf = \\{parameter} -> gone a\n");
        let errors = canonicalize_standalone(&source).expect_err("the parameter is wrong");
        let error = errors
            .iter()
            .find(|error| error.message() == message)
            .unwrap_or_else(|| {
                panic!(
                    "no {message:?} in {:?}",
                    errors.iter().map(|e| e.message()).collect::<Vec<_>>()
                )
            });

        assert_eq!(errors.len(), 2, "got {:?}", errors);
        let label = error
            .labels()
            .into_iter()
            .find(|label| label.primary)
            .expect("the error has a caret");
        assert_eq!(&source[label.span.to_range()], at);
    }
}

/// What a lambda's body names counts as named by the declaration it is in, so a parameterless
/// binding that names itself in one is a cycle, and a function that does is not.
///
/// Neutralised by dropping the `Lambda` arm's walk in `collect_top_level_refs`: the binding
/// is accepted.
#[test]
fn a_binding_that_names_itself_in_a_lambda_depends_on_itself() {
    let errors = canonicalize_standalone("module Test exposing ()\n\nf = \\x -> f x\n")
        .expect_err("`f` is evaluated from itself");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::SelfDependency(..)]),
        "got {:?}",
        errors
    );

    canonicalize_standalone("module Test exposing ()\n\nf y = \\x -> f x\n")
        .expect("a function may name itself");
}

/// A `let` binding reached from a lambda's body is a dependency of the binding the lambda is
/// in, unless the lambda's parameter has its name.
///
/// Neutralised two ways in the `Lambda` arm of `local_references`: walking nothing accepts
/// the first source, and walking the body under the names unchanged refuses the second.
#[test]
fn a_let_binding_named_in_a_lambda_is_a_dependency() {
    let source = |parameter: &str| {
        format!(
            "module Test exposing ()\n\nf =\n  let\n    a = \\{parameter} -> b\n    b = a\n  in\n  a\n"
        )
    };

    canonicalize_standalone(&source("x")).expect_err("`a` and `b` are each made from the other");
    canonicalize_standalone(&source("b")).expect("the `b` of the lambda is its parameter");
}

// ── Type aliases (LANG-86) ───────────────────────────────────────────────────

/// [`scalar_interfaces`], beside the interface of the module `lib`.
fn interfaces_with_alias_lib(lib: &str) -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut interfaces = scalar_interfaces();
    let module = canonicalize_with_scalars(lib)
        .unwrap_or_else(|errors| panic!("expected the library to canonicalize, got {:?}", errors));
    interfaces.insert(module.name.name().clone(), module.to_interface(None));
    interfaces
}

/// The canonical type the declaration `name` of `module` is annotated with.
fn annotated_type<'a>(module: &'a canonical::Module, name: &str) -> &'a canonical::Type {
    match module.values.get(&name.into()) {
        Some(canonical::Value::TypedValue { tpe, .. }) => tpe,
        other => panic!("expected an annotated `{}`, got {:?}", name, other),
    }
}

/// Assert that every annotation of `module` named in `names` is the one `same` carries.
fn assert_same_type(module: &canonical::Module, names: &[&str]) {
    for name in names {
        assert_eq!(
            annotated_type(module, name),
            annotated_type(module, "same"),
            "`{}`",
            name
        );
    }
}

/// An alias is replaced by the type it names, its arguments substituted for its
/// parameters all at once, over another alias and whichever is declared first.
///
/// Mutation-checked by returning `body.clone()` from the `Type::Variable` arm of
/// `aliases::expand`, and by not ordering `do_aliases` by dependency (`Outer` is then
/// built before `Pair` exists).
#[test]
fn an_alias_is_expanded_with_its_arguments() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Outer a = Pair a Bool

        type alias Pair a b = (b, a)

        type alias Size = Int

        aliased : Outer Size -> Int
        aliased pair = 1

        same : (Bool, Int) -> Int
        same pair = 1
    "#})
    .expect("should canonicalize");

    assert_same_type(&module, &["aliased"]);
}

/// An alias is read in every place a type is written: a constructor's argument, a record
/// field, a class member's signature and a `let` annotation.
///
/// Mutation-checked by returning `Type::Type` for an alias in `Type::from_parser_type`.
#[test]
fn an_alias_is_expanded_wherever_a_type_is_written() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Size = Int

        type Box = Box Size

        type alias Named = { size : Size }

        class Sized a where
          size : a -> Size

        aliased : Named -> Int
        aliased named =
          let
            copy : Size
            copy = 1
          in copy

        same : { size : Int } -> Int
        same named = 1
    "#})
    .expect("should canonicalize");

    assert_same_type(&module, &["aliased"]);
    let int = int_t();
    assert_eq!(
        module.types[&"Box".into()].variants[0].type_parameters,
        vec![int.clone()]
    );
    let member = &module.classes[&"Sized".into()].signature.members[0];
    assert_eq!(
        member.tpe,
        canonical::Type::Arrow(
            Box::new(canonical::Type::Variable("a".into())),
            Box::new(int)
        )
    );
}

/// A head written through an alias is the instance for the type it names, and is held to
/// the head rule as that type is.
///
/// Mutation-checked by judging the head as written in `instance_head_type`.
#[test]
fn an_instance_head_and_a_context_are_read_through_an_alias() {
    let module = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        type alias Pair a b = (a, b)

        type alias Id a = a

        instance Same (Id a) => Same (Pair a b) where
          same x y = True
    "#})
    .expect("should canonicalize");

    let instance = &module.instances[0].signature;
    assert_eq!(
        instance.head,
        canonical::InstanceHead::Tuple(Tuple::two("a".into(), "b".into()))
    );
    assert_eq!(instance.context.len(), 1);
    assert_eq!(instance.context[0].variable.as_str(), "a");

    for (head, problem) in [
        (
            "Twice a",
            canonical::InstanceHeadProblem::RepeatedVariable("a".into()),
        ),
        ("Full", canonical::InstanceHeadProblem::ArgumentNotVariable),
    ] {
        let source = format!(
            "module Test exposing ()\n\nclass Same a where\n  same : a -> a -> Bool\n\n\
             type Box a = Box a\n\ntype alias Twice a = (a, a)\n\ntype alias Full = Box Int\n\n\
             instance Same ({head}) where\n  same x y = True\n"
        );
        let errors = canonicalize_with_scalars(&source).expect_err("the head is refused");
        assert!(
            matches!(
                errors.as_slice(),
                [canonical::Error::InvalidInstanceHead(found, _)] if *found == problem
            ),
            "{head}: got {:?}",
            errors
        );
    }
}

/// A constraint on a variable an alias drops is on a variable the type does not mention.
///
/// Mutation-checked by holding the context to the variables as written in `annotation`.
#[test]
fn a_variable_an_alias_drops_is_not_mentioned() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        type alias Const a = Int

        f : Same a => Const a -> Int
        f x = 1
    "#})
    .expect_err("the constraint is on a dropped variable");

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::ConstraintVariableNotInType(..)]
        ),
        "got {:?}",
        errors
    );
}

/// Mutation-checked by walking only the parser's arrows in `argument_count`.
#[test]
fn an_alias_for_a_function_type_counts_its_arguments() {
    canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ((+++))

        type alias Op = Int -> Int -> Int

        type alias Rest = Int -> Int

        infix left 6 (+++) = first

        infix left 6 (++) = second

        first : Op
        first a b = a

        second : Int -> Rest
        second a b = a
    "#})
    .expect("both functions take two arguments");
}

/// Mutation-checked by neutralising the arity guard's `TypeArityMismatch` arm, or giving
/// an alias no parameters in `insert_alias`.
#[test]
fn an_alias_is_applied_to_all_its_parameters() {
    for (written, count) in [("Pair", 0), ("Pair Int Int", 2)] {
        let source = format!(
            "module Test exposing ()\n\ntype alias Pair a = (a, a)\n\n\
             f : {written} -> Int\nf x = 1\n"
        );
        let errors = canonicalize_with_scalars(&source).expect_err("the arity is wrong");
        assert!(
            matches!(
                errors.as_slice(),
                [canonical::Error::TypeArityMismatch(name, 1, found, _)]
                    if name.as_str() == "Pair" && *found == count
            ),
            "{written}: got {:?}",
            errors
        );
    }
}

/// An alias naming itself, or two naming each other, are one error with a caret on each,
/// and nothing that uses them says anything more.
///
/// Mutation-checked by dropping the self-edge test of `do_aliases` (`Forever` then
/// reports a missing type) and by dropping the `RecursiveAlias` push.
#[test]
fn an_alias_that_names_itself_is_an_error() {
    let source = indoc::indoc! {r#"
        module Test exposing (Forever, f)

        type alias Forever = (Forever, Forever)

        f : Forever -> Int
        f x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the alias names itself");
    let [error @ canonical::Error::RecursiveAlias(members)] = errors.as_slice() else {
        panic!("expected one RecursiveAlias, got {:?}", errors);
    };
    assert_eq!(members.len(), 1);
    assert_eq!(
        label_ranges(error),
        vec![(
            true,
            range_of(source, "type alias Forever = (Forever, Forever)")
        )]
    );

    let source = indoc::indoc! {r#"
        module Test exposing ()

        type alias Here = There -> Int

        type Box a = Box a

        type alias There = Box Here

        type alias Uses = Here

        f : Uses -> Int
        f x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the aliases name each other");
    let [error @ canonical::Error::RecursiveAlias(_)] = errors.as_slice() else {
        panic!("expected one RecursiveAlias, got {:?}", errors);
    };
    assert_eq!(
        label_ranges(error),
        vec![
            (true, range_of(source, "type alias Here = There -> Int")),
            (true, range_of(source, "type alias There = Box Here")),
        ]
    );
}

/// An error in what an alias names is reported at the alias, and its uses, another
/// alias's among them, add none.
///
/// Mutation-checked by leaving a failed alias registered, and by dropping the `restates`
/// term of `do_aliases`.
#[test]
fn an_error_in_an_alias_is_reported_once() {
    let source = indoc::indoc! {r#"
        module Test exposing (Bad, f)

        type alias Outer = (Bad, Int)

        type alias Bad = Missing

        infix left 6 (+) = g

        g : Bad
        g = 1

        f : Outer -> Bad
        f x = 1
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("`Missing` is no type");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::TypeNotFound(name, ..)] if name.as_str() == "Missing"
        ),
        "got {:?}",
        errors
    );
}

/// Mutation-checked by dropping the unbound-variable filter of `do_aliases`.
#[test]
fn a_variable_an_alias_does_not_bind_is_an_error() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Pair a = (a, b)
    "#})
    .expect_err("`b` is not a parameter");

    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::AliasVariableUnbound(variable, alias, _)]
                if variable.as_str() == "b" && alias.as_str() == "Pair"
        ),
        "got {:?}",
        errors
    );
}

/// An alias and a union of one name collide, whichever is written first; the second is
/// the one reported.
///
/// Mutation-checked by skipping the `first_of_each` test in `do_types`, and the one in
/// `do_aliases`.
#[test]
fn an_alias_and_a_union_of_one_name_collide() {
    for (first, second) in [
        ("type alias Size = Int", "type Size = Small"),
        ("type Size = Small", "type alias Size = Int"),
    ] {
        let source = format!("module Test exposing ()\n\n{first}\n\n{second}\n");
        let errors = canonicalize_with_scalars(&source).expect_err("the names collide");
        let [error @ canonical::Error::TypeDeclaredTwice(..)] = errors.as_slice() else {
            panic!("expected one TypeDeclaredTwice, got {:?}", errors);
        };
        assert_eq!(
            label_ranges(error),
            vec![
                (true, range_of(&source, second)),
                (false, range_of(&source, first))
            ]
        );
    }
}

/// Mutation-checked by dropping the aliases from the lists `declare_classes` and
/// `import_clashes` read.
#[test]
fn an_alias_clashes_with_a_class_and_with_an_import() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Same = Int

        class Same a where
          same : a -> a
    "#})
    .expect_err("a class and an alias of one name");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::ClassNameTaken(..)]),
        "got {:?}",
        errors
    );

    let interfaces =
        interfaces_with_alias_lib("module Lib exposing (Size)\n\ntype alias Size = Int\n");
    let errors = canonicalize_with_interfaces(
        "module Test exposing ()\n\nimport Lib exposing (Size)\n\ntype alias Size = Bool\n",
        &interfaces,
    )
    .expect_err("the module declares an imported name");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::DeclarationClashesWithImport { .. }]
        ),
        "got {:?}",
        errors
    );
}

/// An alias the header leaves out is not importable, and one it names is, qualified and
/// not, even when it names a type the module keeps to itself.
///
/// Mutation-checked by publishing every alias in `to_interface`, and by dropping each of
/// the two `insert_foreign_alias` loops of `process_import`.
#[test]
fn an_alias_is_imported_only_when_exposed() {
    let interfaces = interfaces_with_alias_lib(indoc::indoc! {r#"
        module Lib exposing (Shown)

        type Hidden = Hidden

        type alias Shown = Hidden

        type alias Kept = Int
    "#});

    let module = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            import Lib exposing (Shown)

            bare : Shown -> Shown
            bare x = x

            qualified : Lib.Shown -> Lib.Shown
            qualified x = x
        "#},
        &interfaces,
    )
    .expect("the exposed alias is importable");
    assert_eq!(
        annotated_type(&module, "bare"),
        annotated_type(&module, "qualified")
    );
    let hidden = canonical::Type::Type(qual_in(&test_package(), "Lib.Hidden"), vec![]);
    assert_eq!(
        annotated_type(&module, "bare"),
        &canonical::Type::Arrow(Box::new(hidden.clone()), Box::new(hidden))
    );

    canonicalize_with_interfaces(
        "module Test exposing ()\n\nimport Lib exposing (..)\n\nf : Shown -> Int\nf x = 1\n",
        &interfaces,
    )
    .expect("`exposing (..)` brings the alias in");

    let errors = canonicalize_with_interfaces(
        "module Test exposing ()\n\nimport Lib exposing (Kept)\n",
        &interfaces,
    )
    .expect_err("`Kept` is private");
    assert!(
        matches!(
            errors.as_slice(),
            [canonical::Error::EnvironmentErrors(inner)]
                if format!("{:?}", inner).contains("UnionNotFound")
        ),
        "got {:?}",
        errors
    );
}

/// Mutation-checked by exposing an alias as `UnionPublic` in `do_exports`, and by
/// dropping the alias test of the `(..)` arm of `process_import`.
#[test]
fn an_alias_has_no_constructors_to_expose_or_import() {
    use zelkova_compiler::PhaseError;

    let source = "module Test exposing (Size(..))\n\ntype alias Size = Int\n";
    let errors = canonicalize_with_scalars(source).expect_err("an alias has no constructors");
    let [error @ canonical::Error::AliasExposedWithConstructors(..)] = errors.as_slice() else {
        panic!("expected AliasExposedWithConstructors, got {:?}", errors);
    };
    assert_eq!(
        label_ranges(error),
        vec![(true, range_of(source, "Size(..)"))]
    );

    let interfaces =
        interfaces_with_alias_lib("module Lib exposing (Size)\n\ntype alias Size = Int\n");
    let errors = canonicalize_with_interfaces(
        "module Test exposing ()\n\nimport Lib exposing (Size(..))\n",
        &interfaces,
    )
    .expect_err("an alias has no constructors");
    assert_eq!(errors.len(), 1, "got {:?}", errors);
    assert_eq!(
        errors[0].message(),
        "`Size` is a type alias of `Lib`, and an alias has no constructors"
    );
}

/// A facade signature written through an alias is judged as the type the alias names.
///
/// Mutation-checked by not expanding aliases in `Type::from_parser_type`, which refuses
/// `ok` and admits the other two.
#[test]
fn a_facade_signature_is_judged_as_what_its_aliases_name() {
    let mut interfaces = effect_interfaces();
    let lib = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Lib exposing (Effect, Plain, Op, Id)

            import Task exposing (Task, Failure)
            import Result exposing (Result)

            type alias Effect a = Task (Result Failure a)

            type alias Plain = Int -> Int -> Int

            type alias Op = Int -> Int

            type alias Id a = a
        "#},
        &interfaces,
    )
    .expect("the library canonicalizes");
    interfaces.insert(lib.name.name().clone(), lib.to_interface(None));

    canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module foreign Test exposing (ok, add)

            import Lib exposing (Effect, Plain)

            ok : Int -> Effect Int

            unsafe add : Plain
        "#},
        &interfaces,
    )
    .expect("the expansions are admitted");

    for (signature, kind) in [
        (
            "unsafe f : Op -> Int",
            canonical::FacadeRejectedKind::Function,
        ),
        (
            "unsafe f : Id a -> Int",
            canonical::FacadeRejectedKind::Variable,
        ),
    ] {
        let source = format!(
            "module foreign Test exposing (f)\n\nimport Lib exposing (Op, Id)\n\n{signature}\n"
        );
        let errors = canonicalize_with_interfaces(&source, &interfaces)
            .expect_err("the alias hides a type that may not cross");
        assert!(
            matches!(
                errors.as_slice(),
                [canonical::Error::FacadeTypeNotAdmitted(_, found, ..)] if *found == kind
            ),
            "{signature}: got {:?}",
            errors
        );
    }
}

/// A head is judged as what it expands to, an alias among its arguments or elements
/// included, and its context through the same aliases.
///
/// Mutation-checked by judging the head as written in `instance_head_type`.
#[test]
fn an_instance_head_is_read_through_an_alias_at_any_depth() {
    let interfaces = interfaces_with_alias_lib(indoc::indoc! {r#"
        module Lib exposing (Id, Keep)

        type alias Id a = a

        type alias Keep a b = a
    "#});

    for (head, expected) in [
        (
            "Box (Id a)",
            canonical::InstanceHead::Type(test_qual("Test.Box"), vec!["a".into()]),
        ),
        (
            "Box (Keep a Int)",
            canonical::InstanceHead::Type(test_qual("Test.Box"), vec!["a".into()]),
        ),
        (
            "Box (Keep (Id a) (a -> {x : Int}))",
            canonical::InstanceHead::Type(test_qual("Test.Box"), vec!["a".into()]),
        ),
        (
            "(Id a, Keep b a)",
            canonical::InstanceHead::Tuple(Tuple::two("a".into(), "b".into())),
        ),
        ("Keep (Id ()) a", canonical::InstanceHead::Unit),
    ] {
        let source = format!(
            "module Test exposing ()\n\nimport Lib exposing (Id, Keep)\n\n\
             class Same a where\n  same : a -> a -> Bool\n\ntype Box a = Box a\n\n\
             instance Same ({head}) where\n  same x y = True\n"
        );
        let module = canonicalize_with_interfaces(&source, &interfaces)
            .unwrap_or_else(|errors| panic!("{head}: {:?}", errors));
        assert_eq!(module.instances[0].signature.head, expected, "{head}");
    }
}

/// A head an alias is written inside is refused as its expansion is, under the argument it
/// is written in, or under the whole head when the head is the alias.
///
/// Mutation-checked by judging the head as written in `instance_head_type`, by dropping its
/// `is_alias` guard, and by giving `distinct_variables` no spans.
#[test]
fn an_instance_head_through_a_nested_alias_gets_the_errors_of_its_expansion() {
    use canonical::InstanceHeadProblem::*;

    for (head, problem, at) in [
        ("Box (Id Int)", ArgumentNotVariable, "Id Int"),
        ("Box (Fn a)", ArgumentNotVariable, "Fn a"),
        ("Box (Rec a)", ArgumentNotVariable, "Rec a"),
        ("Pair (Id a) a", RepeatedVariable("a".into()), "a"),
        ("(Id a, a)", RepeatedVariable("a".into()), "a"),
        ("(a, Keep a b)", RepeatedVariable("a".into()), "Keep a b"),
        ("Id (a -> a)", Function, "Id (a -> a)"),
        ("Id {x : a}", Record, "Id {x : a}"),
        ("Id a", Variable("a".into()), "Id a"),
        // The head is the alias, so no written argument stands for one of the expansion's.
        ("Sw a a", RepeatedVariable("a".into()), "Sw a a"),
        ("Sw a Int", ArgumentNotVariable, "Sw a Int"),
    ] {
        let source = format!(
            "module Test exposing ()\n\nclass Same a where\n  same : a -> a -> Bool\n\n\
             type Box a = Box a\n\ntype Pair a b = Pair a b\n\ntype alias Id a = a\n\n\
             type alias Keep a b = a\n\ntype alias Fn a = a -> a\n\n\
             type alias Rec a = {{x : a}}\n\ntype alias Sw a b = Pair b a\n\n\
             instance Same ({head}) where\n  same x y = True\n"
        );
        let errors = canonicalize_with_scalars(&source).expect_err("the head is refused");
        let [error @ canonical::Error::InvalidInstanceHead(found, _)] = errors.as_slice() else {
            panic!("{head}: got {:?}", errors);
        };
        assert_eq!(*found, problem, "{head}");
        let start = source.find(&format!("Same ({head})")).expect("the head") + "Same (".len();
        let end = start + head.len();
        let offset = start + source[start..end].rfind(at).expect("in the head");
        assert_eq!(sole_label(error), offset..offset + at.len(), "{head}");
    }
}

/// Two heads that expand to one type are one instance declared twice, and a head that
/// expands to another module's type is as much an orphan as that type.
///
/// Mutation-checked by judging the head as written in `instance_head_type`.
#[test]
fn a_nested_alias_head_is_held_to_duplicates_and_orphans() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        type Box a = Box a

        type alias Id a = a

        instance Same (Box a) where
          same x y = True

        instance Same (Box (Id a)) where
          same x y = True
    "#})
    .expect_err("one instance twice");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::DuplicateInstance(..)]),
        "got {:?}",
        errors
    );

    let mut interfaces = scalar_interfaces();
    publish(
        "module Lib exposing (Box, Same)\n\ntype Box a = Box a\n\n\
         class Same a where\n  same : a -> a -> Bool\n",
        &mut interfaces,
    );
    let errors = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            import Lib exposing (Box, Same)

            type alias Id a = a

            instance Same (Box (Id a)) where
              same x y = True
        "#},
        &interfaces,
    )
    .expect_err("neither the class nor the type is declared here");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::OrphanInstance(..)]),
        "got {:?}",
        errors
    );
}

/// A failed alias is reported once, wherever a head or a constraint uses it.
///
/// Mutation-checked by reading only a known alias through `from_parser_type` in
/// `constrained_variable`, and by judging the head as written in `instance_head_type`.
#[test]
fn a_failed_alias_in_a_head_or_a_context_adds_no_error() {
    let source = indoc::indoc! {r#"
        module Test exposing ()

        class Same a where
          same : a -> a -> Bool

        type Box a = Box a

        type alias Bad a = Bad a

        instance Same (Bad a) => Same (Box (Bad a)) where
          same x y = True

        f : Same (Bad a) => a -> a
        f x = x
    "#};
    let errors = canonicalize_with_scalars(source).expect_err("the alias names itself");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::RecursiveAlias(_)]),
        "got {:?}",
        errors
    );

    // Across modules: the library's alias failed, so its interface does not carry it.
    let canonical::Canonicalized {
        errors,
        module: library,
    } = canonicalize_recovering_with_interfaces(
        "module Lib exposing (Id)\n\ntype alias Id a = (a, Nope)\n",
        &scalar_interfaces(),
    );
    assert_eq!(errors.len(), 1, "{:?}", errors);
    let mut interfaces = scalar_interfaces();
    interfaces.insert(library.name.name().clone(), library.to_interface(None));
    canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Test exposing ()

            import Lib exposing (Id)

            class Same a where
              same : a -> a -> Bool

            type Box a = Box a

            instance Same (Box (Id a)) where
              same x y = True

            f : Same (Id a) => a -> a
            f x = x
        "#},
        &interfaces,
    )
    .map(|_| ())
    .expect("the importer says nothing about an alias its library has reported");
}

/// An operator over an annotation that applies an alias wrongly is not also judged for its
/// argument count.
///
/// Mutation-checked by counting the written arrows when `argument_count` cannot resolve the
/// result.
#[test]
fn an_alias_applied_wrongly_in_an_infix_annotation_is_one_error() {
    for annotation in ["F", "Int -> F Int Int"] {
        let source = format!(
            "module Test exposing ()\n\ntype alias F a = a -> a -> Int\n\n\
             infix left 5 (+++) = op\n\nop : {annotation}\nop a b = a\n"
        );
        let errors = canonicalize_with_scalars(&source).expect_err("the arity is wrong");
        assert!(
            matches!(errors.as_slice(), [canonical::Error::TypeArityMismatch(..)]),
            "{annotation}: got {:?}",
            errors
        );
    }
}

/// A failed alias does not hide an `infix` declaration naming no function.
///
/// Mutation-checked by filtering the infix errors with the flag as it stands after the
/// aliases.
#[test]
fn a_failed_alias_does_not_hide_an_infix_error() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Bad = Nope

        infix left 5 (+++) = missing
    "#})
    .expect_err("both are wrong");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::TypeNotFound(..),
                canonical::Error::InfixReferenceInvalidValue(..),
            ]
        ),
        "got {:?}",
        errors
    );
}

/// The errors of the aliases come in the order the aliases are declared, though `Outer` is
/// read after `Inner`.
///
/// Mutation-checked by removing the sort of `do_aliases`.
#[test]
fn alias_errors_are_in_declaration_order() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module Test exposing ()

        type alias Outer = (Inner, z)

        type alias Inner = Nope
    "#})
    .expect_err("both are wrong");
    assert!(
        matches!(
            errors.as_slice(),
            [
                canonical::Error::AliasVariableUnbound(..),
                canonical::Error::TypeNotFound(..),
            ]
        ),
        "got {:?}",
        errors
    );
}

/// A facade's alias is refused once, whether it is then exposed or used.
///
/// Mutation-checked by leaving the aliases out of the facade's incomplete test.
#[test]
fn an_alias_in_a_facade_is_one_error() {
    let errors = canonicalize_with_scalars(indoc::indoc! {r#"
        module foreign Test exposing (Size, f)

        type alias Size = Int

        unsafe f : Size -> Int
    "#})
    .expect_err("a facade declares no alias");
    assert!(
        matches!(errors.as_slice(), [canonical::Error::TypeDeclared(..)]),
        "got {:?}",
        errors
    );
}

// ── BUG-45: a union a facade signature names is read through its constructors ─
//
// A union's predicate checks what each constructor declares, so
// `docs/spec/interop.md#what-a-facade-signature-may-not-name` reaches into the
// declaration, wherever it was written and whatever its module exposes of it.

/// The interfaces a facade is checked against once each of `modules` — a package, the
/// spelling the test package imports the module by, and its source — has canonicalized in
/// turn against the ones before it. An empty spelling is a module the test package cannot
/// import, which it reaches through the modules that do.
fn interfaces_of(
    modules: &[(&str, &str, &str)],
) -> HashMap<zelkova_compiler::name::Name, Interface> {
    let mut all = effect_interfaces();
    all.extend([maybe_interface()]);
    let mut importable = all.clone();
    for (package, spelling, source) in modules {
        let package = zelkova_compiler::PackageName::new(*package).expect("a legal package name");
        let module = canonical::canonicalize(&package, &all, &support::parse_source(source))
            .unwrap_or_else(|errors| panic!("expected {} to canonicalize: {:?}", source, errors));
        let interface = module.to_interface(None);
        all.insert(module.name.name().clone(), interface.clone());
        if !spelling.is_empty() {
            importable.insert((*spelling).into(), interface);
        }
    }
    importable
}

/// What refuses the facade signature `f : signature`, whose module writes `imports`: the
/// form found and the constructor named, `None` when the signature is admitted. A `Task`
/// is answered as `"Task"`.
fn refusal(
    interfaces: &HashMap<zelkova_compiler::name::Name, Interface>,
    imports: &str,
    signature: &str,
) -> Option<(&'static str, Option<String>)> {
    let source = format!("module foreign Test exposing (f)\n\n{imports}\n\n{signature}\n");
    let errors = match canonicalize_with_interfaces(&source, interfaces) {
        Ok(_) => return None,
        Err(errors) => errors,
    };
    let (kind, constructor) = match errors.as_slice() {
        [canonical::Error::FacadeTypeNotAdmitted(_, kind, constructor, _)] => match kind {
            canonical::FacadeRejectedKind::Function => ("function", constructor),
            canonical::FacadeRejectedKind::Variable => ("variable", constructor),
        },
        [canonical::Error::FacadeTaskMisplaced(_, constructor, _)] => ("Task", constructor),
        other => panic!("{signature}: unexpected errors {:?}", other),
    };
    Some((kind, constructor.as_ref().map(|name| name.to_string())))
}

fn held(kind: &'static str, constructor: &str) -> Option<(&'static str, Option<String>)> {
    Some((kind, Some(constructor.to_string())))
}

/// A union whose constructor holds a function type is refused as a result and as an
/// argument, each signature with its own error, the caret on the signature and the
/// constructor named.
///
/// Mutation-checked by dropping the `imported_holder` lookup of `facade_rejection`: both
/// signatures canonicalize.
#[test]
fn a_facade_over_a_union_holding_a_function_is_rejected() {
    use zelkova_compiler::PhaseError;

    let interfaces = interfaces_of(&[(
        "test-project",
        "Handler",
        indoc::indoc! {r#"
            module Handler exposing (Handler(..))

            type Handler
              = Handler (Int -> Int)
        "#},
    )]);
    let source = indoc::indoc! {r#"
        module foreign Test exposing (first, run)

        import Handler exposing (Handler)

        unsafe first : Int -> Handler
        unsafe run : Handler -> Int
    "#};
    let errors = canonicalize_with_interfaces(source, &interfaces)
        .expect_err("a union holding a function may not cross");

    let [first, run] = errors.as_slice() else {
        panic!("expected two errors, got {:?}", errors);
    };
    for (error, name, annotation) in [
        (first, "first", "unsafe first : Int -> Handler"),
        (run, "run", "unsafe run : Handler -> Int"),
    ] {
        assert!(
            matches!(
                error,
                canonical::Error::FacadeTypeNotAdmitted(
                    _,
                    canonical::FacadeRejectedKind::Function,
                    ..
                )
            ),
            "got {:?}",
            error
        );
        assert_eq!(
            error.message(),
            format!(
                "`{name}` is a `module foreign` facade signature naming a type that holds \
                 a function type (in the constructor `Handler.Handler`), which no target can \
                 check at the boundary"
            )
        );
        assert_eq!(
            label_ranges(error),
            vec![(true, range_of(source, annotation))]
        );
    }
}

/// A form held by a union the signature does not name is not said to be the named union's:
/// the message gives the constructor and claims nothing about whose it is.
///
/// Mutation-checked by wording it "a union whose constructor `Lib.Inner` holds …".
#[test]
fn a_facade_error_does_not_give_a_nested_constructor_to_the_named_union() {
    use zelkova_compiler::PhaseError;

    let interfaces = interfaces_of(&[(
        "test-project",
        "Lib",
        indoc::indoc! {r#"
            module Lib exposing (Outer, OuterJob)

            import Task exposing (Task)

            type Inner = Inner (Int -> Int)

            type Outer = Wrapped Inner

            type InnerJob = InnerJob (Task Int)

            type OuterJob = WrappedJob InnerJob
        "#},
    )]);

    for (tpe, message) in [
        (
            "Outer",
            "`f` is a `module foreign` facade signature naming a type that holds a function \
             type (in the constructor `Lib.Inner`), which no target can check at the boundary",
        ),
        (
            "OuterJob",
            "`f` names a type that holds `Task` (in the constructor `Lib.InnerJob`) somewhere \
             other than the whole of an unmarked facade's result",
        ),
    ] {
        let source = format!(
            "module foreign Test exposing (f)\n\nimport Lib exposing (..)\n\nunsafe f : {tpe} -> Int\n"
        );
        let errors =
            canonicalize_with_interfaces(&source, &interfaces).expect_err("neither may cross");
        let messages: Vec<String> = errors.iter().map(|error| error.message()).collect();
        assert_eq!(messages, vec![message.to_string()]);
    }
}

/// A function type is found wherever a constructor's declaration puts it: directly, in a
/// tuple, in a record's field, in an argument of another union, behind an alias, beside a
/// variable the signature applies to an admitted type, and in another union's constructor,
/// which is then the one named. A union applied to a function type is refused for what the
/// signature writes, with no constructor named.
///
/// Mutation-checked one row at a time, by making the arm of `boundary::held` that walks
/// into it — the tuple's, the record's, an argument's, a named union's — answer `None`.
#[test]
fn a_facade_finds_a_function_anywhere_in_a_constructor() {
    let interfaces = interfaces_of(&[(
        "test-project",
        "Lib",
        indoc::indoc! {r#"
            module Lib exposing (..)

            type alias Op = Int -> Int

            type Direct = Direct Int (Int -> Int)

            type InTuple = InTuple (Int, Int -> Int)

            type InRecord = InRecord { run : Int -> Int }

            type Box a = Empty | Box a

            type InArgument = InArgument (Box (Int -> Int))

            type InAlias = InAlias Op

            type Wrap a = Plain a | Wrap (a -> Int)

            type Outer = Outer (Box InTuple)
        "#},
    )]);
    let refusal = |signature: &str| refusal(&interfaces, "import Lib exposing (..)", signature);

    for (tpe, constructor) in [
        ("Direct", "Lib.Direct"),
        ("InTuple", "Lib.InTuple"),
        ("InRecord", "Lib.InRecord"),
        ("InArgument", "Lib.InArgument"),
        ("InAlias", "Lib.InAlias"),
        ("Wrap Int", "Lib.Wrap"),
        ("Outer", "Lib.InTuple"),
        ("Box Outer", "Lib.InTuple"),
        ("(Int, { x : Direct })", "Lib.Direct"),
    ] {
        for signature in [
            format!("unsafe f : {tpe} -> Int"),
            format!("unsafe f : Int -> {tpe}"),
        ] {
            assert_eq!(
                refusal(&signature),
                held("function", constructor),
                "{signature}"
            );
        }
    }

    assert_eq!(
        refusal("unsafe f : Box (Int -> Int) -> Int"),
        Some(("function", None))
    );
    assert_eq!(refusal("unsafe f : Box a -> Int"), Some(("variable", None)));
    assert_eq!(refusal("unsafe f : Box (Box Int) -> Box Bool"), None);
}

/// A recursive union, two that name each other and one that is recursive at an ever larger
/// type are each read once. They are admitted when nothing they hold is refused, and when
/// something is, every union of the cycle is refused for it.
///
/// Mutation-checked by dropping the `seen.insert` test of `boundary::holder`: the test
/// overflows its stack.
#[test]
fn a_facade_reads_a_recursive_union_once() {
    let interfaces = interfaces_of(&[(
        "test-project",
        "Lib",
        indoc::indoc! {r#"
            module Lib exposing (..)

            type Tree a = Leaf | Node (Tree a) a (Tree a)

            type Even = Zero | Even Odd

            type Odd = Odd Even

            type Nest a = Flat a | Nest (Nest (a, a))

            type Ping = Ping Pong

            type Pong = Pong Ping (Int -> Int)

            type Deep a = Deep (Deep (a, a)) (a -> Int)
        "#},
    )]);

    for (tpe, refused) in [
        ("Tree Int", None),
        ("Even", None),
        ("Odd", None),
        ("Nest Int", None),
        ("Ping", held("function", "Lib.Pong")),
        ("Pong", held("function", "Lib.Pong")),
        ("Deep Int", held("function", "Lib.Deep")),
    ] {
        assert_eq!(
            refusal(
                &interfaces,
                "import Lib exposing (..)",
                &format!("unsafe f : Int -> {tpe}")
            ),
            refused,
            "{tpe}"
        );
    }
}

/// What a union holds is known however little of it the facade can name: a union exposed
/// without its constructors, one whose module does not expose it at all, one declared in a
/// module the facade does not import, and one only an alias reaches.
///
/// Mutation-checked by filtering what `to_interface` publishes down to the module's own
/// unions, which admits `Outer` and `Alias`, and by reading the exposed unions alone
/// (`&unions` for `&self.types`), which admits every one of them.
#[test]
fn a_facade_sees_through_what_a_module_does_not_expose() {
    let interfaces = interfaces_of(&[
        (
            "test-project",
            "Hidden",
            indoc::indoc! {r#"
                module Hidden exposing (Handler)

                type Handler = Handler (Int -> Int)
            "#},
        ),
        (
            "test-project",
            "Lib",
            indoc::indoc! {r#"
                module Lib exposing (Outer, Private(..), Alias)

                import Hidden exposing (Handler)

                type Outer = Outer Int Handler

                type Secret = Secret (Int -> Int)

                type Private = Private Secret

                type alias Alias = Maybe Handler
            "#},
        ),
    ]);
    let imports = "import Lib exposing (Outer, Private, Alias)";

    for (tpe, constructor) in [
        ("Outer", "Hidden.Handler"),
        ("Private", "Lib.Secret"),
        ("Alias", "Hidden.Handler"),
    ] {
        assert_eq!(
            refusal(&interfaces, imports, &format!("unsafe f : {tpe} -> Int")),
            held("function", constructor),
            "{tpe}"
        );
    }
    assert_eq!(
        refusal(
            &interfaces,
            "import Hidden exposing (Handler)",
            "unsafe f : Handler -> Int"
        ),
        held("function", "Hidden.Handler")
    );
}

/// The declarations of another package are read as the facade's own package's are. A
/// constructor is spelled as this package writes its module, and under its package's
/// namespace when this package cannot import it, so it is not mistaken for a local one of
/// the same module and name.
///
/// Mutation-checked by naming the constructor with `to_name()` in `check_facade_signature`:
/// both read `Handler.Handler`.
#[test]
fn a_facade_names_a_constructor_of_another_package_by_its_namespace() {
    let handler = indoc::indoc! {r#"
        module Handler exposing (Handler)

        type Handler = Handler (Int -> Int)
    "#};
    let direct = interfaces_of(&[("acme-widgets", "AcmeWidgets.Handler", handler)]);
    assert_eq!(
        refusal(
            &direct,
            "import AcmeWidgets.Handler as H",
            "unsafe f : H.Handler -> Int"
        ),
        held("function", "AcmeWidgets.Handler.Handler")
    );

    let transitive = interfaces_of(&[
        ("acme-widgets", "", handler),
        (
            "acme-mid",
            "AcmeMid.Lib",
            indoc::indoc! {r#"
                module Lib exposing (Outer)

                import Handler exposing (Handler)

                type Outer = Outer Handler
            "#},
        ),
    ]);
    assert_eq!(
        refusal(
            &transitive,
            "import AcmeMid.Lib exposing (Outer)",
            "unsafe f : Int -> Outer"
        ),
        held("function", "AcmeWidgets.Handler.Handler")
    );
}

/// A `Task` a constructor holds is a `Task` inside another type, in an argument, in an
/// `unsafe` result, in an effectful result's payload and in a result that is no `Task`.
///
/// Mutation-checked by making the lookup `contains_task` hands `held` answer `None`: the
/// first three are admitted and the last is `FacadeResultNotEffect`.
#[test]
fn a_task_inside_a_constructor_is_misplaced_in_a_facade() {
    use zelkova_compiler::PhaseError;

    let interfaces = interfaces_of(&[(
        "test-project",
        "Lib",
        indoc::indoc! {r#"
            module Lib exposing (Job)

            import Task exposing (Task)

            type Job = Job Int (Maybe (Task Int))
        "#},
    )]);
    let imports = "import Lib exposing (Job)\nimport Task exposing (Task, Failure)";

    for signature in [
        "unsafe f : Job -> Int",
        "unsafe f : Int -> Job",
        "f : Int -> Task (Result Failure Job)",
        "f : Int -> Job",
    ] {
        assert_eq!(
            refusal(&interfaces, imports, signature),
            held("Task", "Lib.Job"),
            "{signature}"
        );
    }

    let errors = canonicalize_with_interfaces(
        "module foreign Test exposing (f)\n\nimport Lib exposing (Job)\n\nunsafe f : Job -> Int\n",
        &interfaces,
    )
    .expect_err("a `Task` may not cross");
    assert_eq!(
        errors[0].message(),
        "`f` names a type that holds `Task` (in the constructor `Lib.Job`) somewhere other than the \
         whole of an unmarked facade's result"
    );
}

/// `Task`'s own declaration holds functions, and `Task (Result Failure a)` is still what an
/// effectful facade returns: `Task` is known by name and never read through. `Failure`,
/// `Result` and `Maybe` hold nothing that is refused.
///
/// Mutation-checked by dropping the `is_task_declaration` filter of
/// `boundary::uncrossable_unions` together with the one in `facade_rejection`: the
/// signature is refused, naming `Task.Task`.
#[test]
fn a_facade_does_not_read_through_task() {
    let interfaces = interfaces_of(&[(
        "zelkova-core",
        "Task",
        indoc::indoc! {r#"
            module Task exposing (Task, Failure(..), Done)

            type Task a = Task ((a -> Done) -> Done)

            type Done = Bounce (() -> Done) | Halt

            type Failure = Threw String | Malformed String
        "#},
    )]);
    let imports = "import Task exposing (Task, Failure, Done)";

    assert_eq!(
        refusal(
            &interfaces,
            imports,
            "f : Maybe Failure -> Task (Result Failure (Maybe Int))"
        ),
        None
    );
    assert_eq!(
        refusal(&interfaces, imports, "unsafe f : Done -> Int"),
        held("function", "Task.Bounce")
    );
}

/// Every value `expression` names that is not a local, in the forms a derived member of a
/// union is built from.
fn named_values<'a>(
    expression: &'a canonical::Expression,
    into: &mut Vec<&'a canonical::Expression>,
) {
    use canonical::ExpressionKind as Kind;

    match &expression.kind {
        Kind::VarTopLevel(_) | Kind::VarForeign(..) => into.push(expression),
        Kind::Apply(function, argument, _) => {
            named_values(function, into);
            named_values(argument, into);
        }
        Kind::Case(scrutinee, branches) => {
            named_values(scrutinee, into);
            for branch in branches {
                named_values(&branch.expression, into);
            }
        }
        Kind::Tuple(tuple) => {
            for element in tuple.iter() {
                named_values(element, into);
            }
        }
        _ => {}
    }
}

/// A `derived` instance written in another module than its class holds the class's member as
/// an imported value, which is how a written binding there would name it.
///
/// Mutation-checked by naming a member `VarTopLevel` whatever module the class is in, in
/// `Generated::member_reference`: the `VarForeign` assertion goes red.
#[test]
fn a_derived_member_names_a_member_of_an_imported_class_as_an_import() {
    let mut interfaces = scalar_interfaces();
    publish(
        indoc::indoc! {r#"
            module Classes exposing (Eq)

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
        "#},
        &mut interfaces,
    );
    let module = canonicalize_with_interfaces(
        indoc::indoc! {r#"
            module Types exposing (Box(..))

            import Classes exposing (Eq)

            type Box a
              = Box a

            instance Eq (Box a) where
              derived
        "#},
        &interfaces,
    )
    .unwrap_or_else(|errors| panic!("expected Types to canonicalize, got {:?}", errors));

    let [instance] = module.instances.as_slice() else {
        panic!("expected one instance, got {:?}", module.instances);
    };
    let [canonical::Value::TypedValue { body, .. } | canonical::Value::Value { body, .. }] =
        instance.bindings.as_slice()
    else {
        panic!("expected one binding, got {:?}", instance.bindings);
    };

    let mut named = Vec::new();
    named_values(body, &mut named);
    let [member] = named.as_slice() else {
        panic!("expected one named value, got {:?}", named);
    };
    assert!(
        matches!(&member.kind, canonical::ExpressionKind::VarForeign(name, _, _) if *name == test_qual("Classes.eq")),
        "{:?}",
        member
    );
}
