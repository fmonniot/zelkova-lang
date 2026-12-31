//! Layer 4: what `check_module` hands a backend.
//!
//! These go through the whole pipeline — parse → canonicalize → type_check → the IR —
//! and assert on the facts a code generator needs and a type checker never did: how many
//! parameters a declaration takes, whether a call supplies every argument its callee
//! wants, what kind of name a reference is, and where a constructor sits in its
//! declaration.
//!
//! That the translation tells the four kinds of name apart is pinned one level down, by
//! `typer::tests::the_four_kinds_of_name_stay_apart`.

use std::collections::HashMap;

use indoc::indoc;
use zelkova_compiler::canonical::ApplyForm;
use zelkova_compiler::dependencies::ModuleWalker;
use zelkova_compiler::ir::{
    self, Binding, CaseForm, Constructor, Decision, Declaration, LiteralValue, Occurrence, Outcome,
    Reference, ReferenceKind, Saturation, Step, TypedTerm, TypedTermKind, decision_tree,
};
use zelkova_compiler::name::{Name, QualName};
use zelkova_compiler::source::{SourceRoot, load_package_sources};
use zelkova_compiler::typer::{Type, TypeLiteral};
use zelkova_compiler::{
    CheckedModule, Interface, PackageName, check_module, check_module_recovering,
};
use zelkova_syntax::parser;

mod support;

use support::*;

/// The IR `check_module` produces for `source`, insisting that it checked.
fn ir_of(source: &str) -> ir::Module {
    checked_of(source).ir
}

/// What `check_module` produces for `source`, insisting that it checked.
fn checked_of(source: &str) -> CheckedModule {
    let parsed = parse_source(source);
    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);

    check_module(&test_package(), &interfaces, &parsed)
        .unwrap_or_else(|error| panic!("expected the module to check, got {:?}", error))
}

/// The one declaration named `name`, or a panic naming what is in the module instead.
fn declaration<'a>(module: &'a ir::Module, name: &str) -> &'a Declaration {
    module
        .declarations
        .iter()
        .find(|declaration| declaration.name == Name::new(name))
        .unwrap_or_else(|| {
            panic!(
                "`{}` should have an IR declaration; the module has {:?} and could not check {:?}",
                name,
                module
                    .declarations
                    .iter()
                    .map(|d| d.name.as_str())
                    .collect::<Vec<_>>(),
                module
                    .unchecked
                    .iter()
                    .map(|u| u.name.as_str())
                    .collect::<Vec<_>>(),
            )
        })
}

/// The expression a declaration's parameters are in scope over.
fn body<'a>(declaration: &'a Declaration, name: &str) -> &'a TypedTerm {
    &declaration
        .body
        .as_ref()
        .unwrap_or_else(|| panic!("`{}` should have a body", name))
        .expression
}

/// A declaration's body, insisting that it is a `case … of` expression, and its
/// branches' bodies in source order beside the decision tree `GEN-5`'s
/// `decision::build` lowers them to — handed `name` as the declaration a `Fail` leaf
/// carries, the way a backend walking that declaration would hand it.
fn case_tree<'a>(declaration: &'a Declaration, name: &str) -> (Decision<'a>, Vec<&'a TypedTerm>) {
    match &body(declaration, name).kind {
        TypedTermKind::Case {
            scrutinee,
            branches,
            ..
        } => (
            decision_tree(&scrutinee.tpe, branches, &Name::new(name)),
            branches.iter().map(|(_, body)| &**body).collect(),
        ),
        other => panic!("expected `{}`'s body to be a `case`, got {:?}", name, other),
    }
}

/// What is being applied, at the head of an application spine.
fn head_of(term: &TypedTerm) -> &TypedTerm {
    let mut head = term;
    while let TypedTermKind::Apply { fun, .. } = &head.kind {
        head = fun;
    }
    head
}

/// The reference a term is, or a panic.
fn reference(term: &TypedTerm) -> &Reference {
    match &term.kind {
        TypedTermKind::Identifier { reference, .. } => reference,
        other => panic!("expected a name, got {:?}", other),
    }
}

/// A declaration's arity is the number of parameters it was written with, carried as a
/// fact rather than counted back off a spine of nested functions.
///
/// The translation nests one `Fun` per parameter, so a two-parameter declaration is a
/// function returning a function, and a backend emitting [a plain n-ary
/// function](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md) has to know how many of those nodes are its
/// parameter list.
///
/// Mutation-checked by making `canonical::Value::arity` answer `0`, which is what
/// counting nothing looks like: both assertions go red, since `second` then has no
/// parameters and its whole nested-function body is left as the expression to emit.
#[test]
fn a_declarations_arity_is_the_number_of_parameters_it_was_written_with() {
    let module = ir_of(indoc! {r#"
        module Test exposing (first, second)

        second : Int -> Int -> Int
        second a b =
          b

        first : Int -> Int
        first a =
          a
    "#});

    let second = declaration(&module, "second");
    assert_eq!(second.arity, 2);
    assert_eq!(
        second
            .body
            .as_ref()
            .map(|body| body.parameters.len())
            .unwrap_or_default(),
        2,
        "the parameters are the ones the arity counts"
    );

    assert_eq!(declaration(&module, "first").arity, 1);
}

/// A parameter written as a pattern is still a parameter: the declaration's arity counts
/// it, it is bound under the name `ir::pattern_parameter` gives its position, and the
/// body is a single-branch match on that name, marked as a parameter's so that a backend
/// and a diagnostic can tell it from a `case` the source wrote.
///
/// Mutation-checked twice: nesting each parameter's match directly inside its own `Fun`,
/// rather than inside all of them, leaves `pick` with one parameter and the arity
/// assertion red; building the match with `CaseForm::Expression` turns the form
/// assertion red.
#[test]
fn a_parameter_written_as_a_pattern_is_a_parameter_and_a_match() {
    let module = ir_of(indoc! {r#"
        module Test exposing (pick)

        pick : (Int, Char) -> Int -> Int
        pick (a, c) n =
          a
    "#});

    let pick = declaration(&module, "pick");
    assert_eq!(pick.arity, 2);
    let parameters: Vec<&str> = pick
        .body
        .as_ref()
        .map(|body| body.parameters.iter().map(|p| p.name.as_str()).collect())
        .unwrap_or_default();
    assert_eq!(parameters, vec!["$0", "n"]);

    match &body(pick, "pick").kind {
        TypedTermKind::Case {
            scrutinee,
            branches,
            form,
        } => {
            assert_eq!(*form, CaseForm::Parameter);
            assert_eq!(branches.len(), 1);
            assert_eq!(*reference(scrutinee), Reference::local("$0"));
        }
        other => panic!(
            "expected a match on the patterned parameter, got {:?}",
            other
        ),
    }
}

/// A call that supplies every argument its callee takes is marked saturated, and one
/// that does not is not.
///
/// That is the difference between emitting a direct call and going through the runtime's
/// `$curry` helper ([`DEC-18` decision 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md)), and an `Apply`
/// node supplies one argument at a time, so nothing in the shape of the tree says which
/// a given application is.
///
/// `half` is the shape that decides the difference on its own: the *outermost* node of
/// its body stays `Partial`, so it is the declaration a backend has to reach for `$curry`
/// on rather than emit a direct call for. `both` and `one` both saturate at their
/// outermost node, and pin `Partial` only on an inner one.
///
/// Mutation-checked by returning `Saturation::Partial` unconditionally from the
/// application arm of `canonical_expr_to_term` — the `both` assertion goes red — and,
/// separately, by returning `Saturation::Saturated` unconditionally, which turns `one`
/// and `half` red (each on its own, with the other neutralised). Either mutation alone
/// leaves the other direction green, which is why both are asserted.
///
/// The `half.arity` assertion is documentation rather than a second check: `arity` is the
/// parameter count `peel` actually took, and a body that is not a `Fun` yields none
/// whatever the rule says, so no mutation of the arity rule moves it. It is here because
/// this is the declaration where arity (0 patterns) and the type's arrow count (1)
/// disagree, which is the rule [`Declaration::arity`]'s doc comment states.
#[test]
fn an_application_says_whether_it_supplies_every_argument() {
    let module = ir_of(indoc! {r#"
        module Test exposing (both, one, half)

        pick : Int -> Int -> Int
        pick a b =
          a

        both : Int
        both =
          pick 1 2

        one : Int -> Int
        one b =
          pick 1 b

        half : Int -> Int
        half =
          pick 1
    "#});

    let both = declaration(&module, "both");
    match &body(both, "both").kind {
        TypedTermKind::Apply { saturation, .. } => {
            assert_eq!(*saturation, Saturation::Saturated)
        }
        other => panic!("expected an application, got {:?}", other),
    }

    // The same spine one argument short: `pick 1` supplies one of the two `pick` takes.
    let one = declaration(&module, "one");
    match &body(one, "one").kind {
        TypedTermKind::Apply {
            fun, saturation, ..
        } => {
            assert_eq!(
                *saturation,
                Saturation::Saturated,
                "`pick 1 b` does supply both"
            );

            match &fun.kind {
                TypedTermKind::Apply { saturation, .. } => assert_eq!(
                    *saturation,
                    Saturation::Partial,
                    "`pick 1` on its own supplies one of two"
                ),
                other => panic!("expected the inner application, got {:?}", other),
            }
        }
        other => panic!("expected an application, got {:?}", other),
    }

    // A spine whose outermost node is itself short: `half` returns the function `pick 1`
    // is, and supplies one of the two arguments `pick` takes.
    let half = declaration(&module, "half");
    assert_eq!(
        half.arity, 0,
        "`half` was written with no parameters, whatever its type's arrows say"
    );
    match &body(half, "half").kind {
        TypedTermKind::Apply { saturation, .. } => assert_eq!(
            *saturation,
            Saturation::Partial,
            "`pick 1` is the whole body, and supplies one of two"
        ),
        other => panic!("expected an application, got {:?}", other),
    }
}

/// A parameter, a declaration of this module and a constructor are three different
/// references, and a backend can tell which is which.
///
/// All three used to be one `TermKind::Identifier(String)`. See this file's header for
/// the fourth kind and why it is pinned elsewhere.
///
/// Mutation-checked by building every arm of `canonical_expr_to_term`'s name arms as
/// `ReferenceKind::Local`: each of the three assertions below then names the same thing.
#[test]
fn a_local_a_top_level_and_a_constructor_are_three_references() {
    let module = ir_of(indoc! {r#"
        module Test exposing (Size, echo, chain, build)

        type Size
          = Small
          | Large

        echo : Int -> Int
        echo a =
          a

        chain : Int -> Int
        chain a =
          echo a

        build : Size
        build =
          Large
    "#});

    let chain = declaration(&module, "chain");
    match &body(chain, "chain").kind {
        TypedTermKind::Apply { fun, arg, .. } => {
            assert_eq!(
                reference(fun).kind,
                ReferenceKind::TopLevel(test_qual("Test.echo"))
            );
            assert_eq!(reference(arg).kind, ReferenceKind::Local);
        }
        other => panic!("expected an application, got {:?}", other),
    }

    let build = declaration(&module, "build");
    match &reference(body(build, "build")).kind {
        ReferenceKind::Constructor(ctor) => assert_eq!(ctor.name, Name::new("Large")),
        other => panic!("expected a constructor, got {:?}", other),
    }
}

/// A constructor node carries how many arguments it takes and where it sits in its
/// declaration.
///
/// The name alone is what a companion reads out of the `$` field, and it is not enough
/// for the other target: a union is [a WIT `variant`](https://francois.monniot.eu/zelkova-lang/spec/interop.html) whose
/// cases are reached by position.
///
/// Mutation-checked by fixing `index` at `0` in `constructors_of`, which turns the
/// `Rgb` assertion red, and by fixing `arity` at `0`, which turns the argument-count
/// assertion red.
#[test]
fn a_constructor_carries_its_argument_count_and_its_index() {
    let module = ir_of(indoc! {r#"
        module Test exposing (Colour, paint, plain)

        type Colour
          = Named Int
          | Rgb Int Int Int

        paint : Colour
        paint =
          Rgb 1 2 3

        plain : Int -> Colour
        plain a =
          Named a
    "#});

    // `Rgb 1 2 3` is three applications deep; the constructor is at the head of them.
    let paint = declaration(&module, "paint");

    match &reference(head_of(body(paint, "paint"))).kind {
        ReferenceKind::Constructor(ctor) => {
            assert_eq!(ctor.name, Name::new("Rgb"));
            assert_eq!(ctor.index, 1, "`Rgb` is the second case of `Colour`");
            assert_eq!(ctor.arity, 3);
        }
        other => panic!("expected a constructor, got {:?}", other),
    }

    match &reference(head_of(body(declaration(&module, "plain"), "plain"))).kind {
        ReferenceKind::Constructor(ctor) => {
            assert_eq!(ctor.index, 0, "`Named` is the first case of `Colour`");
            assert_eq!(ctor.arity, 1);
        }
        other => panic!("expected a constructor, got {:?}", other),
    }

    // And the declaration itself is in the module's unions, with the same numbering.
    let colour = module
        .unions
        .iter()
        .find(|union| union.name == test_qual("Test.Colour"))
        .expect("`Test` declares `Colour`");

    assert_eq!(
        colour
            .variants
            .iter()
            .map(|variant| (
                variant.name.as_str().to_string(),
                variant.index,
                variant.arity
            ))
            .collect::<Vec<_>>(),
        vec![("Named".to_string(), 0, 1), ("Rgb".to_string(), 1, 3),]
    );
}

/// A facade declares signatures and no bodies, and its arity is the parameter list its
/// companion exports.
///
/// A facade's declarations have no patterns to count — there is nothing but the
/// signature — so an arity read off the parameters would make every one of them a
/// constant. [The JavaScript companion](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-javascript-companion)
/// takes a plain parameter list of the length the signature's arrows say, and [a facade
/// constant](https://francois.monniot.eu/zelkova-lang/spec/interop.html#facade-constants) is the zero-arrow case.
///
/// Mutation-checked by making `facade_signature` answer `0` instead of the signature's
/// arrow count, which turns the `combine` assertion red.
#[test]
fn a_facade_declaration_has_a_signature_and_no_body() {
    let module = ir_of(indoc! {r#"
        module foreign Test exposing (combine, constant)

        unsafe combine : Int -> Int -> Int

        unsafe constant : Int
    "#});

    assert!(module.foreign);

    let combine = declaration(&module, "combine");
    assert_eq!(combine.arity, 2);
    assert!(
        combine.body.is_none(),
        "a facade signature has no body to emit"
    );

    assert_eq!(declaration(&module, "constant").arity, 0);
    assert!(
        module.initialisation_order.is_empty(),
        "a facade constant is evaluated on whatever schedule the target gives it, not this \
         one, so a facade module has nothing to schedule here: got {:?}",
        module.initialisation_order
    );
}

/// `GEN-7`: a top-level binding that names no parameters is initialised only after every
/// parameterless binding its own body mentions, so `base` — the chapter's own example —
/// comes before `shifted` whichever order the two declarations are written in
/// (`docs/spec/evaluation-semantics.md#a-binding-with-no-parameters-is-evaluated-once`).
/// `other` takes a parameter and never enters the order at all.
///
/// Mutation-checked by replacing `canonical::initialisation_order`'s topological sort with
/// the declarations in their `HashMap` order (`values.keys().cloned().collect()`): one of
/// the two source orderings below puts `shifted` before `base`, so its half of the loop
/// goes red.
#[test]
fn a_parameterless_binding_is_initialised_after_what_it_mentions() {
    let written_base_first = indoc! {r#"
        module Test exposing ()

        type Colour
          = Red
          | Green

        base =
          Red

        shifted =
          other base

        other c =
          case c of
            Red ->
              Green

            Green ->
              Red
    "#};

    let written_shifted_first = indoc! {r#"
        module Test exposing ()

        type Colour
          = Red
          | Green

        shifted =
          other base

        base =
          Red

        other c =
          case c of
            Red ->
              Green

            Green ->
              Red
    "#};

    for source in [written_base_first, written_shifted_first] {
        let module = ir_of(source);
        let order: Vec<String> = module
            .initialisation_order
            .iter()
            .map(|name| name.as_str().to_string())
            .collect();

        let base_pos = order.iter().position(|n| n == "base").unwrap_or_else(|| {
            panic!(
                "`base` should be in the initialisation order, got {:?}",
                order
            )
        });
        let shifted_pos = order
            .iter()
            .position(|n| n == "shifted")
            .unwrap_or_else(|| {
                panic!(
                    "`shifted` should be in the initialisation order, got {:?}",
                    order
                )
            });

        assert!(
            base_pos < shifted_pos,
            "`base` should be initialised before `shifted`, got {:?}",
            order
        );
        assert!(
            !order.contains(&"other".to_string()),
            "`other` takes a parameter and is never scheduled, got {:?}",
            order
        );
    }
}

/// `GEN-7`: a module whose declarations all take parameters has nothing to schedule — the
/// order only ever holds parameterless bindings, and this module declares none.
///
/// Mutation-checked by dropping the `is_parameterless` filter `canonical::initialisation_order`
/// keeps a component's bindings through: `first` and `second` would then both appear.
#[test]
fn a_module_of_only_functions_has_an_empty_initialisation_order() {
    let module = ir_of(indoc! {r#"
        module Test exposing (first, second)

        first : Int -> Int
        first a =
          a

        second : Int -> Int -> Int
        second a b =
          first a
    "#});

    assert!(
        module.initialisation_order.is_empty(),
        "a module of only functions has nothing to initialise, got {:?}",
        module.initialisation_order
    );
}

/// `GEN-7`: a function is a node of the graph the order is read from, and a reference to
/// one is an edge, but the function itself is never scheduled — its value exists before
/// its body runs. `usesHelper` depends on `helper`, whose body mentions no other
/// declaration, so `usesHelper` is the whole order.
///
/// Mutation-checked by dropping the `is_parameterless` filter `canonical::initialisation_order`
/// keeps a component's bindings through: `helper` then comes back in the order too, and
/// the exact-list assertion below fails.
#[test]
fn a_reference_to_a_function_is_not_an_edge_in_the_initialisation_order() {
    let module = ir_of(indoc! {r#"
        module Test exposing (usesHelper, helper)

        helper : Int -> Int
        helper a =
          a

        usesHelper : Int
        usesHelper =
          helper 1
    "#});

    let order: Vec<String> = module
        .initialisation_order
        .iter()
        .map(|name| name.as_str().to_string())
        .collect();

    assert_eq!(
        order,
        vec!["usesHelper".to_string()],
        "`helper` takes a parameter and is never scheduled, so it may be initialised first \
         (there being nothing else to initialise)"
    );
}

/// `GEN-7`: parameterless bindings with no edge between them at all — `a` through `e`
/// below each reference nothing but a literal — still come back in the same order on
/// every run, not whatever order `values`' backing `HashMap` happened to iterate them in.
/// Among components with no path between them, `canonical::initialisation_order` takes
/// the one whose name sorts first; declaring them out of alphabetical order here (`c`,
/// `e`, `a`, `d`, `b`) checks that the result tracks name order rather than source order.
///
/// Mutation-checked by dropping the name from the key `initialisation_order` pops ready
/// components by, so ties fall to the condensed graph's own node order: the order comes
/// back `e` .. `a`. The exact-list assertion pins one order out of the 5! = 120 possible
/// ones, so a nondeterministic order would fail it on all but one in 120 runs, where an
/// assertion comparing two runs to each other could pass whenever a single run happened
/// to iterate consistently with itself.
#[test]
fn independent_parameterless_bindings_come_back_in_name_sorted_order() {
    let module = ir_of(indoc! {r#"
        module Test exposing (a, b, c, d, e)

        c : Int
        c =
          3

        e : Int
        e =
          5

        a : Int
        a =
          1

        d : Int
        d =
          4

        b : Int
        b =
          2
    "#});

    let order: Vec<String> = module
        .initialisation_order
        .iter()
        .map(|name| name.as_str().to_string())
        .collect();

    assert_eq!(
        order,
        vec![
            "a".to_string(),
            "b".to_string(),
            "c".to_string(),
            "d".to_string(),
            "e".to_string(),
        ],
        "independent bindings have no edge between them, so the only correct order is a \
         fixed, name-sorted one — not whatever `HashMap` iteration happened to visit them \
         in: got {:?}",
        order
    );
}

/// Every value of the canonical module reaches the IR, as a declaration or as one it
/// could not build.
///
/// A backend handed only the declarations that worked cannot tell a module it may emit
/// whole from one that quietly lost a declaration, which is the mistake `DEC-18`'s first
/// decision is about. `helper` below calls `lift`, whose body does not check, so `lift` has
/// no type and nothing of `helper` is checked: it is exactly such a declaration. The error
/// is `lift`'s, and it stands behind both entries.
///
/// Mutation-checked by dropping the `unchecked.push` in `ir::build`'s catch-all arm:
/// `helper` then goes missing from both lists and the count assertion goes red; and by
/// answering `false` from `declares`: `helper` is no longer `reported`.
#[test]
fn a_declaration_with_no_ir_is_named_rather_than_dropped() {
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let source = parse_source(indoc! {r#"
        module Test exposing (answer)

        answer : Int
        answer =
          1

        lift x =
          if 1 then x else x

        helper : Int
        helper =
          lift 1
    "#});
    let module = match check_module_recovering(&test_package(), &interfaces, &source) {
        zelkova_compiler::dependencies::Outcome::Module(module, _) => module.ir,
        zelkova_compiler::dependencies::Outcome::Failed(error) => {
            panic!("expected a module beside its errors, got {:?}", error)
        }
    };

    assert_eq!(
        module
            .unchecked
            .iter()
            .map(|entry| (entry.name.as_str().to_string(), entry.reported))
            .collect::<Vec<_>>(),
        vec![("helper".to_string(), true), ("lift".to_string(), true)],
    );
    assert_eq!(
        module
            .declarations
            .iter()
            .map(|entry| entry.name.as_str().to_string())
            .collect::<Vec<_>>(),
        vec!["answer".to_string()],
    );
}

/// Every module of the standard library comes back with an IR.
///
/// This is `cargo run`'s eleven modules, checked the way the compiler checks them —
/// dependency order, each against the interfaces of the ones before it — and it is the
/// only test here that runs over real source rather than a module written for it. What
/// it establishes is coverage: the shape above is not one that only holds for four-line
/// examples, and a facade is in the list beside four ordinary modules.
///
/// Every declaration of every module has one, too: nothing in `std/core` is beyond the
/// typer, so a module's `unchecked` list being non-empty is a regression. The accounting
/// assertion is kept beside that one, since it is what says nothing was lost on the way
/// should a declaration ever land in `unchecked` again;
/// `a_declaration_with_no_ir_is_named_rather_than_dropped` is what exercises it.
///
/// Mutation-checked twice: restoring `wrap_with_patterns`'s `_ => None` for a parameter
/// written as a pattern leaves `Basics` and `Tuple` with unchecked declarations and the
/// emptiness assertion red, and routing `Solved::NoBody` to `unchecked` instead of to a
/// signature turns it and the `Js.Basics` assertions red.
#[test]
fn every_module_of_the_standard_library_gets_an_ir() {
    let manifest = std::env::var("CARGO_MANIFEST_DIR").expect("CARGO_MANIFEST_DIR not set");
    let root = std::path::Path::new(&manifest)
        .join("../..")
        .join("std/core");

    let sources = load_package_sources(&root, SourceRoot::Src)
        .unwrap_or_else(|e| panic!("failed to load {:?}: {:?}", root, e));
    let modules: Vec<parser::Module> = sources
        .iter()
        .map(|(_, file)| {
            parser::parse(file.file())
                .unwrap_or_else(|e| panic!("parse error in {:?}: {:?}", file.file().name(), e))
        })
        .collect();
    assert_eq!(modules.len(), 11, "std/core holds eleven modules");

    let module_files = HashMap::new();
    let package = PackageName::new("zelkova-core").unwrap();
    let walker =
        ModuleWalker::new(&modules, &module_files, &package).expect("no cycle in std/core");
    let mut interfaces: HashMap<Name, Interface> = HashMap::new();
    let (checked, errors) = checked_and_errors(walker.check_in_order(
        &package,
        &mut interfaces,
        &module_files,
        check_module_recovering,
    ));

    assert!(errors.is_empty(), "std/core must check: {:?}", errors);
    assert_eq!(checked.len(), 11);

    for module in &checked {
        assert_eq!(
            module.ir.declarations.len() + module.ir.unchecked.len(),
            module.canonical.values.len(),
            "`{}`: every value of a checked module has to be in one list or the other",
            module.ir.name.name(),
        );
        assert!(
            module.ir.unchecked.is_empty(),
            "`{}`: every declaration of std/core should be typed, but {:?} were not",
            module.ir.name.name(),
            module.ir.unchecked,
        );
    }

    let module_named = |name: &str| {
        checked
            .iter()
            .find(|module| module.ir.name.name() == &Name::new(name))
            .unwrap_or_else(|| panic!("std/core holds `{}`", name))
    };

    // A facade: thirty signatures, no bodies, nothing it could not represent.
    let js_basics = module_named("Js.Basics");
    assert!(js_basics.ir.foreign);
    assert!(js_basics.ir.unchecked.is_empty());
    assert!(!js_basics.ir.declarations.is_empty());
    assert!(
        js_basics
            .ir
            .declarations
            .iter()
            .all(|declaration| declaration.body.is_none()),
        "a facade declares signatures and no bodies"
    );

    // And an ordinary module, whose declarations do carry one.
    let maybe = module_named("Maybe");
    assert!(
        maybe
            .ir
            .declarations
            .iter()
            .any(|declaration| declaration.body.is_some()),
        "`Maybe` should have declarations to emit"
    );
}

// ── GEN-5: a `case` becomes a decision tree ─────────────────────────────────────

fn int() -> Type {
    Type::Literal(TypeLiteral::Int)
}

fn leaf<'a>(bindings: Vec<Binding>, body: &'a TypedTerm) -> Decision<'a> {
    Decision::Leaf { bindings, body }
}

fn binding(name: &str, occurrence: Occurrence, tpe: Type) -> Binding {
    Binding {
        name: name.to_string(),
        occurrence,
        tpe,
    }
}

fn test_root<'a>(outcome: Outcome, matched: Decision<'a>, default: Decision<'a>) -> Decision<'a> {
    Decision::Test {
        scrutinee: Occurrence::Root,
        outcome,
        matched: Box::new(matched),
        default: Box::new(default),
    }
}

fn shared<'a>(branch: Decision<'a>, fallback: Decision<'a>) -> Decision<'a> {
    Decision::Shared {
        branch: Box::new(branch),
        fallback: Box::new(fallback),
    }
}

fn fail<'a>(declaration: &str) -> Decision<'a> {
    Decision::Fail {
        declaration: Name::new(declaration),
    }
}

/// Constructor `name` of the union `union` this test module declares.
fn test_constructor(union: &str, name: &str, index: usize, arity: usize) -> Outcome {
    Outcome::Constructor(Constructor {
        union: QualName::in_module(test_package(), "Test", union),
        name: Name::new(name),
        index,
        arity,
    })
}

/// A wildcard branch matches unconditionally, so the tree it lowers to is one leaf —
/// no `Test`, since there is nothing to test — and that leaf binds nothing.
///
/// Mutation-checked by having `decision::lower`'s `Anything` arm bind the value under
/// `_` the way its `Bind` arm binds a name: the leaf's bindings come out non-empty and
/// the assertion goes red.
#[test]
fn a_wildcard_branch_is_a_leaf_with_no_bindings() {
    let module = ir_of(indoc! {r#"
        module Test exposing (always_one)

        always_one : Int -> Int
        always_one n =
          case n of
            _ ->
              1
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "always_one"), "always_one");

    assert!(matches!(bodies[0].kind, TypedTermKind::Int(1)));
    assert_eq!(tree, leaf(vec![], bodies[0]));
}

/// A variable branch also matches unconditionally, and binds the whole scrutinee under
/// its own name — at `Occurrence::Root`, since a variable pattern reads the value
/// `case` was given rather than any part of it, and at the scrutinee's type.
///
/// Mutation-checked twice: having `decision::lower`'s `Bind` arm build its binding at
/// `occurrence.field(Step::TupleElement(0))` instead of `occurrence`, and having
/// `decision::build` hand the root pattern a `Type::Unit` instead of the scrutinee's
/// type. Each turns the assertion red.
#[test]
fn a_variable_branch_is_a_leaf_that_binds_the_whole_scrutinee() {
    let module = ir_of(indoc! {r#"
        module Test exposing (identity)

        identity : Int -> Int
        identity n =
          case n of
            x ->
              x
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "identity"), "identity");

    assert_eq!(
        tree,
        leaf(vec![binding("x", Occurrence::Root, int())], bodies[0])
    );
}

/// An `Int` pattern is refutable, so it becomes a `Test` of the scrutinee itself
/// against the value it names, with everything after it in `default` — which is where
/// the next branch's own `Test` lives, keeping the branches' source order as nested
/// `default`s rather than one table of edges. The wildcard ends the chain.
///
/// Mutation-checked by having `decision::lower`'s `Literal` arm test
/// `Outcome::Literal(LiteralValue::Int(0))` regardless of the pattern's own value: the
/// assertion goes red.
#[test]
fn an_int_pattern_becomes_a_test_on_its_value() {
    let module = ir_of(indoc! {r#"
        module Test exposing (label)

        label : Int -> Int
        label n =
          case n of
            1 ->
              10

            2 ->
              20

            _ ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "label"), "label");

    assert!(matches!(bodies[0].kind, TypedTermKind::Int(10)));
    assert!(matches!(bodies[1].kind, TypedTermKind::Int(20)));
    assert!(matches!(bodies[2].kind, TypedTermKind::Int(0)));
    assert_eq!(
        tree,
        test_root(
            Outcome::Literal(LiteralValue::Int(1)),
            leaf(vec![], bodies[0]),
            test_root(
                Outcome::Literal(LiteralValue::Int(2)),
                leaf(vec![], bodies[1]),
                leaf(vec![], bodies[2]),
            ),
        )
    );
}

/// A `Char` pattern is a `Test` the same way an `Int` one is, tested by value rather
/// than by its type alone — both `'a'` and `'b'` share the type `Char` — and the
/// wildcard written after it is its `default`, not the other way round.
///
/// Mutation-checked by having `translate_pattern` record every `Char` pattern's value
/// as `'z'`, as if it kept only the pattern's type: the assertion goes red.
#[test]
fn a_char_pattern_becomes_a_test_on_its_value() {
    let module = ir_of(indoc! {r#"
        module Test exposing (code)

        code : Char -> Int
        code c =
          case c of
            'a' ->
              1

            _ ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "code"), "code");

    assert!(matches!(bodies[0].kind, TypedTermKind::Int(1)));
    assert!(matches!(bodies[1].kind, TypedTermKind::Int(0)));
    assert_eq!(
        tree,
        test_root(
            Outcome::Literal(LiteralValue::Char('a')),
            leaf(vec![], bodies[0]),
            leaf(vec![], bodies[1]),
        )
    );
}

/// A `Float` pattern is a `Test` on the value the literal spells.
///
/// Mutation-checked by removing the `Float` arm from `typer::translate_pattern`: the
/// declaration has no IR and `declaration` panics. Having it record `LiteralValue::Float(0.0)`
/// whatever the pattern wrote turns the assertion red.
#[test]
fn a_float_pattern_becomes_a_test_on_its_value() {
    let module = ir_of(indoc! {r#"
        module Test exposing (half)

        half : Float -> Int
        half x =
          case x of
            0.5 ->
              1

            _ ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "half"), "half");

    assert_eq!(
        tree,
        test_root(
            Outcome::Literal(LiteralValue::Float(0.5)),
            leaf(vec![], bodies[0]),
            leaf(vec![], bodies[1]),
        )
    );
}

/// A `String` pattern is a `Test` on the text the literal holds.
///
/// Mutation-checked by removing the `String` arm from `typer::translate_pattern`: the
/// declaration has no IR and `declaration` panics. Having it record an empty
/// `LiteralValue::String` turns the assertion red.
#[test]
fn a_string_pattern_becomes_a_test_on_its_value() {
    let module = ir_of(indoc! {r#"
        module Test exposing ()

        greeting s =
          case s of
            "hello" ->
              1

            _ ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "greeting"), "greeting");

    assert_eq!(
        tree,
        test_root(
            Outcome::Literal(LiteralValue::String("hello".to_string())),
            leaf(vec![], bodies[0]),
            leaf(vec![], bodies[1]),
        )
    );
}

/// A tuple pattern tests nothing — a value of a tuple type is always a tuple, and every
/// element here is a name or `_` — so it lowers straight to a leaf, with one binding per
/// named element, each at the occurrence its position in the tuple gives it and at that
/// element's type. The wildcard element contributes no binding, and does not shift the
/// position of the one after it.
///
/// Mutation-checked by having `decision::lower`'s `Tuple` arm give every element the
/// occurrence `Step::TupleElement(0)`: `b`'s occurrence comes out as element `0` rather
/// than `1`, and the assertion goes red.
#[test]
fn a_tuple_pattern_is_a_leaf_that_binds_each_named_element_by_position() {
    let module = ir_of(indoc! {r#"
        module Test exposing (second)

        second : (Int, Int) -> Int
        second pair =
          case pair of
            (_, b) ->
              b
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "second"), "second");

    assert_eq!(
        tree,
        leaf(
            vec![binding(
                "b",
                Occurrence::Root.field(Step::TupleElement(1)),
                int()
            )],
            bodies[0],
        )
    );
}

/// A constructor pattern is refutable — it becomes a `Test` of the union's case — and,
/// unlike a literal, may bind names too: one per argument the pattern names, each at
/// the occurrence its position in the constructor gives it. A nullary constructor
/// (`Nothing`) is the same `Test`, whose leaf binds nothing. The two branches cover
/// `Box`, and the last `default` is still `Fail`: the tree is built one branch at a time
/// and does not know that the branches before it covered the type.
///
/// Mutation-checked by having `translate_pattern` record every constructor's `index` as
/// `0`: `Nothing`'s outcome then names the wrong case of `Box`, and the assertion goes
/// red. A position mix-up in a binding is what
/// `two_branches_on_the_same_constructor_keep_source_order` below catches instead, since
/// `Just`'s one argument already sits at `0`.
#[test]
fn a_constructor_pattern_binds_its_arguments_by_position() {
    let module = ir_of(indoc! {r#"
        module Test exposing (Box, withDefault)

        type Box
          = Just Int
          | Nothing

        withDefault : Int -> Box -> Int
        withDefault default box =
          case box of
            Just n ->
              n

            Nothing ->
              default
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "withDefault"), "withDefault");

    assert_eq!(
        tree,
        test_root(
            test_constructor("Box", "Just", 0, 1),
            leaf(
                vec![binding(
                    "n",
                    Occurrence::Root.field(Step::ConstructorArgument(0)),
                    int()
                )],
                bodies[0],
            ),
            test_root(
                test_constructor("Box", "Nothing", 1, 0),
                leaf(vec![], bodies[1]),
                fail("withDefault"),
            ),
        )
    );
}

/// Two branches naming the same constructor keep source order: `Cons a _ -> a` is tried
/// before `Cons _ b -> b`, so its `Test` is the outer one and the second's sits in its
/// `default`. That second `Test` is dead — any `Cons` value takes the first — but it is
/// still built; telling that it is dead is not this pass's question, and no phase asks it.
///
/// The second branch's name is bound at argument `1` rather than `0`, so a lowering that
/// mixed up which argument a name reads from cannot pass by accident the way it could if
/// both branches bound position `0`.
///
/// Mutation-checked by having `decision::lower`'s `Constructor` arm give every argument
/// the occurrence `Step::ConstructorArgument(0)`:
/// `a_constructor_pattern_binds_its_arguments_by_position` cannot tell this from a
/// correct lowering, but `b`'s binding here comes out at `0`, and the assertion goes red.
#[test]
fn two_branches_on_the_same_constructor_keep_source_order() {
    let module = ir_of(indoc! {r#"
        module Test exposing (Item, first)

        type Item
          = Cons Int Int
          | Nil

        first : Item -> Int
        first item =
          case item of
            Cons a _ ->
              a

            Cons _ b ->
              b

            Nil ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "first"), "first");

    let argument = |position| Occurrence::Root.field(Step::ConstructorArgument(position));
    assert_eq!(
        tree,
        test_root(
            test_constructor("Item", "Cons", 0, 2),
            leaf(vec![binding("a", argument(0), int())], bodies[0]),
            test_root(
                test_constructor("Item", "Cons", 0, 2),
                leaf(vec![binding("b", argument(1), int())], bodies[1]),
                test_root(
                    test_constructor("Item", "Nil", 1, 0),
                    leaf(vec![], bodies[2]),
                    fail("first"),
                ),
            ),
        )
    );
}

/// A constructor nested inside another is a `Test` of its own, one step below
/// [`Occurrence::Root`]: `Wrapper (Circle n)` tests the scrutinee for `Wrapper`, then
/// `Wrapper`'s argument for `Circle`, and binds `n` two steps down, at the type `Circle`
/// declares for it. The two `Test`s share one fallback, the wildcard branch's leaf.
///
/// Mutation-checked two ways, each red on its own: having `decision::lower`'s
/// `Constructor` arm push each argument at `occurrence` itself rather than at
/// `occurrence.field(..)` (the inner `Test` is then on the root, and the assertion goes
/// red), and restoring `translate_sub_pattern`'s refusal of anything but a variable, `_`
/// or `()` (`inner` has no IR, and `declaration` panics).
#[test]
fn a_nested_constructor_is_a_test_below_the_root() {
    let module = ir_of(indoc! {r#"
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
            Wrapper (Circle n) ->
              n

            _ ->
              One
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "inner"), "inner");

    let count = Type::Adt(QualName::in_module(test_package(), "Test", "Count"), vec![]);
    let argument = Occurrence::Root.field(Step::ConstructorArgument(0));
    assert_eq!(
        tree,
        shared(
            test_root(
                test_constructor("Wrapper", "Wrapper", 0, 1),
                Decision::Test {
                    scrutinee: argument.clone(),
                    outcome: test_constructor("Shape", "Circle", 1, 1),
                    matched: Box::new(leaf(
                        vec![binding(
                            "n",
                            argument.field(Step::ConstructorArgument(0)),
                            count
                        )],
                        bodies[0],
                    )),
                    default: Box::new(Decision::Fallback),
                },
                Decision::Fallback,
            ),
            leaf(vec![], bodies[1])
        )
    );
}

/// The tree is the size of the branches and not of their product: a branch of two tests
/// stands beside one tree for the branches after it, a branch of one test holds that tree
/// as its `default`, and the last fallback, `Fail`, is there once.
///
/// Mutation-checked by having `decision::build` treat every branch as one that makes a
/// single test, whose tests each hold a clone of the later branches' tree: the `Off, _` branch is
/// then there twice, and the assertion goes red.
#[test]
fn a_fallback_of_several_tests_is_shared() {
    let module = ir_of(indoc! {r#"
        module Test exposing (Flag, both)

        type Flag
          = On
          | Off

        both : ( Flag, Flag ) -> Int
        both flags =
          case flags of
            ( On, On ) ->
              1

            ( Off, _ ) ->
              2

            ( On, Off ) ->
              3
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "both"), "both");

    let test = |position, name, index, matched, default| Decision::Test {
        scrutinee: Occurrence::Root.field(Step::TupleElement(position)),
        outcome: test_constructor("Flag", name, index, 0),
        matched: Box::new(matched),
        default: Box::new(default),
    };
    let next = || Decision::Fallback;
    assert_eq!(
        tree,
        shared(
            test(
                0,
                "On",
                0,
                test(1, "On", 0, leaf(vec![], bodies[0]), next()),
                next()
            ),
            test(
                0,
                "Off",
                1,
                leaf(vec![], bodies[1]),
                shared(
                    test(
                        0,
                        "On",
                        0,
                        test(1, "Off", 1, leaf(vec![], bodies[2]), next()),
                        next()
                    ),
                    fail("both"),
                ),
            ),
        )
    );
}

/// A `case` missing a branch for some value of its type lowers to a tree whose last
/// `default` is an explicit `Fail` leaf rather than running off the end of the branches
/// with nothing to evaluate.
///
/// The module does not check: `exhaustiveness::check` reports the `case`, and the IR is
/// built beside that error, as it is beside any other. That is the only way to reach the
/// lowering of one, so this goes through `check_module_recovering` and asserts the one
/// error it must have.
///
/// The declaration the leaf names is the one `case_tree` handed `decision_tree`: the
/// tree does not find it, and this does not pretend to check that it does. What it
/// checks is the `On` test, its leaf, and that the `default` after it is `Fail` and
/// carries the name it was given.
///
/// Mutation-checked by having `decision::build`, when no branch is left after the one
/// it is lowering, fall back to that branch's own body — a leaf binding nothing — instead
/// of to `Fail`, which is what running off the end would amount to: the assertion goes
/// red.
#[test]
fn a_case_missing_a_branch_has_a_fall_through_leaf() {
    let source = indoc! {r#"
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
    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(checked, errors) =
        check_module_recovering(&test_package(), &interfaces, &parse_source(source))
    else {
        panic!("the module should come back");
    };
    assert!(
        matches!(
            errors.as_slice(),
            [zelkova_compiler::CompilationError::Exhaustiveness(_, _)]
        ),
        "the `case` is the one thing wrong with the module, got {:?}",
        errors
    );
    let module = checked.ir;

    let (tree, bodies) = case_tree(declaration(&module, "ignore"), "ignore");

    assert_eq!(
        tree,
        test_root(
            test_constructor("Flag", "On", 0, 0),
            leaf(vec![], bodies[0]),
            fail("ignore"),
        )
    );
}

/// `Basics`' `True` and `False` constructors are tested by value, as an `Int` or a
/// `Char` literal is, so a backend never has to recognise `Basics.Bool` among
/// constructors. Two branches cover `Bool`, and the `False` branch's `Test` still has a
/// `default`: the `Fail` leaf, which the tree builds whether or not a branch before it
/// covered the type.
///
/// Mutation-checked by deleting `translate_pattern`'s `True`/`False` arm, so `True`
/// goes through the general constructor path: the first `Test`'s outcome comes out as
/// `Outcome::Constructor(Basics.Bool.True)`, and the assertion goes red.
#[test]
fn a_bool_constructor_is_tested_by_its_value() {
    let module = ir_of(indoc! {r#"
        module Test exposing (choose)

        choose : Bool -> Int
        choose flag =
          case flag of
            True ->
              1

            False ->
              0
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "choose"), "choose");

    assert!(matches!(bodies[0].kind, TypedTermKind::Int(1)));
    assert!(matches!(bodies[1].kind, TypedTermKind::Int(0)));
    assert_eq!(
        tree,
        test_root(
            Outcome::Literal(LiteralValue::Bool(true)),
            leaf(vec![], bodies[0]),
            test_root(
                Outcome::Literal(LiteralValue::Bool(false)),
                leaf(vec![], bodies[1]),
                fail("choose"),
            ),
        )
    );
}

/// A `()` branch matches unconditionally — the unit type has one value — so the tree
/// it lowers to is one leaf with no `Test` and no binding, the way a wildcard's is.
///
/// Mutation-checked by having `decision::lower`'s `Unit` arm bind the value the way
/// its `Bind` arm binds a name: the leaf's bindings come out non-empty and the
/// assertion goes red.
#[test]
fn a_unit_branch_is_a_leaf_with_no_bindings() {
    let module = ir_of(indoc! {r#"
        module Test exposing (always_one)

        always_one : () -> Int
        always_one u =
          case u of
            () ->
              1
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "always_one"), "always_one");

    assert!(matches!(bodies[0].kind, TypedTermKind::Int(1)));
    assert_eq!(tree, leaf(vec![], bodies[0]));
}

// ── LANG-84: a record pattern's entries are reached by their labels ─────────────

/// A record pattern tests nothing — a record has one shape — so a `case` over a record
/// with one branch `{ x, y }` is one leaf, with no `Decision::Test`, binding each entry
/// at the occurrence its label reaches, at its field's type.
///
/// Mutation-checked by having `decision::lower`'s `Record` arm push each entry at
/// `occurrence` itself rather than at `occurrence.field(Step::Field(..))`, which makes
/// the field step a no-op: both bindings then sit at the root, and the assertion goes
/// red.
#[test]
fn a_record_pattern_is_a_leaf_that_binds_each_entry_by_its_label() {
    let module = ir_of(indoc! {r#"
        module Test exposing (sum)

        sum : { x : Int, y : Char } -> Int
        sum r =
          case r of
            { x, y } ->
              x
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "sum"), "sum");

    let field = |label: &str| Occurrence::Root.field(Step::Field(Name::new(label)));
    assert_eq!(
        tree,
        leaf(
            vec![
                binding("x", field("x"), int()),
                binding("y", field("y"), Type::Literal(TypeLiteral::Char)),
            ],
            bodies[0],
        )
    );
}

/// A refutable entry is a `Test` below the record, at the occurrence its label reaches,
/// falling back to the next branch like any other `Test`; the record itself is still not
/// tested, and an irrefutable entry beside it binds once the test has passed.
///
/// Mutation-checked by having `decision::lower`'s `Record` arm push none of the entries,
/// as if a record pattern were irrefutable for being a record: the `Test` on `x` is gone,
/// and the assertion goes red.
#[test]
fn a_refutable_entry_is_a_test_below_its_field() {
    let module = ir_of(indoc! {r#"
        module Test exposing (pick)

        pick : { x : Int, y : Int } -> Int
        pick r =
          case r of
            { x = 0, y } ->
              y

            _ ->
              1
    "#});

    let (tree, bodies) = case_tree(declaration(&module, "pick"), "pick");

    let field = |label: &str| Occurrence::Root.field(Step::Field(Name::new(label)));
    assert_eq!(
        tree,
        Decision::Test {
            scrutinee: field("x"),
            outcome: Outcome::Literal(LiteralValue::Int(0)),
            matched: Box::new(leaf(vec![binding("y", field("y"), int())], bodies[0])),
            default: Box::new(leaf(vec![], bodies[1])),
        }
    );
}

// ── Classes: what a constrained name asks, and the instances a module declares ─────────

/// A class, an instance of it at `Int` and at a box of anything, a constrained function,
/// and a use of that function: the module the three tests below read different parts of.
const CLASSES: &str = indoc! {r#"
    module Test exposing (..)

    type Box a
      = Box a

    class Eq a where
      eq : a -> a -> Bool

    instance Eq Int where
      eq a b =
        True

    instance Eq a => Eq (Box a) where
      eq (Box left) (Box right) =
        eq left right

    same : Eq a => a -> a -> Bool
    same x y =
      eq x y

    plain : Int -> Int
    plain n =
      n

    use : Bool
    use =
      same (plain 1) 2
"#};

/// The `(class, type)` pairs of a context, with the class as its bare name and the type as
/// the typer writes it.
fn context_of(context: &[ir::Predicate]) -> Vec<(String, String)> {
    context
        .iter()
        .map(|predicate| {
            (
                predicate.class.unqualified_name().to_string(),
                format!("{}", predicate.tpe),
            )
        })
        .collect()
}

/// The context a name carries at the one use of it in `term`'s spine head, or a panic.
fn use_context(term: &TypedTerm) -> &[ir::Predicate] {
    match &head_of(term).kind {
        TypedTermKind::Identifier { context, .. } => context,
        other => panic!("expected the head to be a name, got {:?}", other),
    }
}

/// A reference to a constrained function carries its context as instantiated at the use,
/// with the final substitution applied: `same` used at `Int` carries `Eq Int`. A reference
/// to a function with no constraint carries none.
///
/// Mutation-checked by leaving the context of an `Identifier` unzonked in
/// `Substitution::apply_term`: the first assertion sees a `Eq t..` variable and goes red.
#[test]
fn a_reference_to_a_constrained_function_carries_its_instantiated_context() {
    let module = ir_of(CLASSES);
    let use_ = declaration(&module, "use");

    // `same (plain 1) 2`: the outer application's head is `same`.
    assert_eq!(
        context_of(use_context(body(use_, "use"))),
        vec![("Eq".to_string(), "Int".to_string())]
    );

    // `plain 1` has no constraint to carry.
    let TypedTermKind::Apply { fun, .. } = &body(use_, "use").kind else {
        panic!("expected an application");
    };
    let TypedTermKind::Apply { arg, .. } = &fun.kind else {
        panic!("expected `same (plain 1)` to be an application");
    };
    assert_eq!(use_context(arg), &[]);
}

/// A declaration carries its own context, as the variables of its solved type, and the
/// reference to a member inside it carries the very same variable.
///
/// Mutation-checked by having `infer_annotated` answer an empty context: the first
/// assertion goes red.
#[test]
fn a_declaration_carries_its_own_context() {
    let module = ir_of(CLASSES);
    let same = declaration(&module, "same");

    let [predicate] = same.context.as_slice() else {
        panic!("expected one constraint, got {:?}", same.context);
    };
    assert_eq!(predicate.class.unqualified_name().as_str(), "Eq");

    // It is the variable the declaration's type is built from.
    let Type::Variable(_) = &predicate.tpe else {
        panic!("expected a variable, got {:?}", predicate.tpe);
    };
    let Type::Fun { param_tpe, .. } = &same.tpe else {
        panic!("expected a function type, got {:?}", same.tpe);
    };
    assert_eq!(**param_tpe, predicate.tpe);

    // `eq x y` inside it asks the same of the same variable.
    assert_eq!(use_context(body(same, "same")), same.context.as_slice());

    // A declaration with no constraint has an empty context.
    assert_eq!(declaration(&module, "plain").context, vec![]);
}

/// A module carries its instances, each with its class, head, context and one checked body
/// per member.
///
/// Mutation-checked by building `Module::instances` empty in `ir::build`: the first
/// assertion goes red; and by leaving an instance's `context` empty in
/// `InstanceCheck::of`: the `Box` instance's context assertion does.
#[test]
fn a_module_carries_its_instances_with_their_bodies() {
    let module = ir_of(CLASSES);

    assert_eq!(module.instances.len(), 2);
    let [int, boxed] = module.instances.as_slice() else {
        unreachable!()
    };

    assert_eq!(int.class, test_qual("Test.Eq"));
    assert_eq!(int.head, Type::Literal(TypeLiteral::Int));
    assert_eq!(int.context, vec![]);
    assert!(!int.rejected);

    assert_eq!(boxed.class, test_qual("Test.Eq"));
    let Type::Adt(name, args) = &boxed.head else {
        panic!("expected a declared type, got {:?}", boxed.head);
    };
    assert_eq!(name, &test_qual("Test.Box"));
    let [Type::Variable(variable)] = args.as_slice() else {
        panic!("expected one variable argument, got {:?}", args);
    };

    // The context is over the head's own variable.
    assert_eq!(
        boxed.context,
        vec![ir::Predicate {
            class: test_qual("Test.Eq"),
            tpe: Type::Variable(variable.clone()),
        }]
    );

    // One checked body for the one member, with its context carried the way a
    // declaration's is, and no binding left unchecked.
    assert!(boxed.unchecked.is_empty());
    let [member] = boxed.members.as_slice() else {
        panic!("expected one member, got {:?}", boxed.members);
    };
    assert_eq!(member.name, Name::new("eq"));
    assert_eq!(member.arity, 2);
    assert_eq!(member.context.len(), 1);
    assert_eq!(member.context[0].class, test_qual("Test.Eq"));
    assert!(member.body.is_some());
}

/// An instance whose body is the word `derived` is in the IR with the members its class's
/// derivation stands for, checked like a written instance's and not told apart from one.
///
/// Mutation-checked by generating no members for a derived instance in
/// `derivation::derive_all`: `instance.members` is empty and the destructuring panics.
#[test]
fn a_derived_instance_is_in_the_ir_with_its_members() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        type Colour
          = Red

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
    "#});

    let [instance] = module.instances.as_slice() else {
        panic!("expected one instance, got {:?}", module.instances);
    };
    assert!(instance.unchecked.is_empty(), "{:?}", instance.unchecked);
    let [member] = instance.members.as_slice() else {
        panic!("expected one member, got {:?}", instance.members);
    };
    assert_eq!(member.name, Name::new("eq"));
    assert_eq!(member.arity, 2);
    assert!(member.body.is_some());
}

/// A binding of an instance that did not check is accounted for the way a value is: it is
/// unchecked, with an error standing behind it, and is not among the members.
///
/// Mutation-checked by clearing the unchecked entries `build_instance` collects: the
/// binding is accounted for nowhere and `unchecked.len()` is 0.
#[test]
fn an_instance_binding_that_did_not_check_is_unchecked() {
    let source = indoc! {r#"
        module Test exposing (..)

        type Colour
          = Red

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Colour where
          eq a b =
            1
    "#};
    let interfaces = HashMap::from([basics_interface(), char_interface()]);
    let zelkova_compiler::dependencies::Outcome::Module(module, errors) =
        check_module_recovering(&test_package(), &interfaces, &parse_source(source))
    else {
        panic!("the module should come back");
    };
    assert_eq!(errors.len(), 1, "{:?}", errors);

    let [instance] = module.ir.instances.as_slice() else {
        panic!("expected one instance");
    };
    assert!(instance.members.is_empty(), "got {:?}", instance.members);
    assert_eq!(instance.unchecked.len(), 1);
    assert_eq!(instance.unchecked[0].name, Name::new("eq"));
    assert!(instance.unchecked[0].reported);
}

// ── LANG-83: what a derived instance's members are ──

/// A term as one line, for reading a generated definition: a name is its last segment, an
/// application is its function and its argument, a `case` is its scrutinee and its
/// branches.
fn shown(term: &TypedTerm) -> String {
    use ir::TermPatternKind;

    fn pattern(p: &ir::TermPattern) -> String {
        match &p.kind {
            TermPatternKind::Anything => "_".to_owned(),
            TermPatternKind::Bind(name) => name.clone(),
            TermPatternKind::Literal { value, .. } => format!("{:?}", value),
            TermPatternKind::Constructor { ctor, args, .. } => {
                let mut parts = vec![ctor.name.to_string()];
                parts.extend(args.iter().map(|arg| pattern(&arg.pattern)));
                if args.is_empty() {
                    parts.remove(0)
                } else {
                    format!("({})", parts.join(" "))
                }
            }
            TermPatternKind::Tuple { elements } => format!(
                "({})",
                elements
                    .iter()
                    .map(|element| pattern(&element.pattern))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            TermPatternKind::Unit => "()".to_owned(),
            other => format!("{:?}", other),
        }
    }

    fn argument(term: &TypedTerm) -> String {
        match &term.kind {
            TypedTermKind::Apply { .. } | TypedTermKind::Case { .. } => {
                format!("({})", shown(term))
            }
            _ => shown(term),
        }
    }

    match &term.kind {
        TypedTermKind::Identifier { reference, .. } => match &reference.kind {
            ReferenceKind::Local => reference.name.clone(),
            _ => reference
                .name
                .rsplit('.')
                .next()
                .unwrap_or(&reference.name)
                .to_owned(),
        },
        TypedTermKind::Apply { fun, arg, .. } => format!(
            "{} {}",
            match &fun.kind {
                // Without the parentheses `(let … in f) x` reads as `let … in (f x)`.
                TypedTermKind::Case { .. } | TypedTermKind::Let { .. } =>
                    format!("({})", shown(fun)),
                _ => shown(fun),
            },
            argument(arg)
        ),
        TypedTermKind::Case {
            scrutinee,
            branches,
            ..
        } => format!(
            "case {} of {{ {} }}",
            match &scrutinee.kind {
                TypedTermKind::Case { .. } | TypedTermKind::Let { .. } =>
                    format!("({})", shown(scrutinee)),
                _ => shown(scrutinee),
            },
            branches
                .iter()
                .map(|(p, body)| format!("{} -> {}", pattern(p), shown(body)))
                .collect::<Vec<_>>()
                .join("; ")
        ),
        TypedTermKind::Let { groups, body } => {
            let bindings: Vec<String> = groups
                .iter()
                .flatten()
                .map(|binding| {
                    // A binding written with parameters is a function of each, outermost
                    // first.
                    let mut parameters = Vec::new();
                    let mut value = &binding.value;
                    while let TypedTermKind::Fun { param, body } = &value.kind {
                        parameters.push(param.name.clone());
                        value = body;
                    }
                    parameters.insert(0, binding.binder.name.clone());
                    format!("{} = {}", parameters.join(" "), shown(value))
                })
                .collect();
            format!("let {{ {} }} in {}", bindings.join("; "), shown(body))
        }
        TypedTermKind::Int(i) => i.to_string(),
        TypedTermKind::Unit => "()".to_owned(),
        TypedTermKind::Tuple(tuple) => format!(
            "({})",
            tuple.iter().map(shown).collect::<Vec<_>>().join(", ")
        ),
        TypedTermKind::Access { record, label, .. } => format!("{}.{}", shown(record), label),
        TypedTermKind::Fun { param, body } => format!("fun {} -> {}", param.name, shown(body)),
        other => format!("{:?}", other),
    }
}

/// The module a test of a derived instance reads: `Comparable` with a derivation whose
/// `combine` mentions its first parameter twice, an instance at `Int` and at `Position`,
/// and `declarations` after them.
fn comparable_with(declarations: &str) -> String {
    format!(
        "{}\n{}",
        indoc! {r#"
            module Test exposing (..)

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

            instance Comparable Int where
              compare a b =
                EQ

            instance Comparable Position where
              compare a b =
                EQ
        "#},
        declarations
    )
}

/// The one member of the one instance of `module` that is not written in `comparable_with`.
fn derived_member(module: &ir::Module, nth: usize) -> &Declaration {
    let instance = &module.instances[nth];
    assert!(instance.unchecked.is_empty(), "{:?}", instance.unchecked);
    let [member] = instance.members.as_slice() else {
        panic!("expected one member, got {:?}", instance.members);
    };
    member
}

/// `shown`, with the serial each fresh name starts with taken off, so that a test can write
/// what a generated definition says without writing how many names came before: `$3$x` is
/// `x`.
fn plain(term: &TypedTerm) -> String {
    let text = shown(term);
    let mut out = String::new();
    let mut rest = text.as_str();

    while let Some(at) = rest.find('$') {
        out.push_str(&rest[..at]);
        let tail = &rest[at + 1..];
        let digits = tail.chars().take_while(|c| c.is_ascii_digit()).count();

        if digits > 0 && tail[digits..].starts_with('$') {
            // `$3$x`: the serial and its two `$` go.
            rest = &tail[digits + 1..];
        } else {
            out.push('$');
            rest = tail;
        }
    }
    out.push_str(rest);
    out
}

/// Every term of `term`, itself included, in the order a reader meets them.
fn walk<'a>(term: &'a TypedTerm, into: &mut Vec<&'a TypedTerm>) {
    into.push(term);
    match &term.kind {
        TypedTermKind::Apply { fun, arg, .. } => {
            walk(fun, into);
            walk(arg, into);
        }
        TypedTermKind::Case {
            scrutinee,
            branches,
            ..
        } => {
            walk(scrutinee, into);
            for (_, branch) in branches {
                walk(branch, into);
            }
        }
        TypedTermKind::Fun { body, .. } => walk(body, into),
        TypedTermKind::Let { groups, body } => {
            for binding in groups.iter().flatten() {
                walk(&binding.value, into);
            }
            walk(body, into);
        }
        TypedTermKind::Tuple(tuple) => tuple.iter().for_each(|element| walk(element, into)),
        _ => {}
    }
}

/// The applications of the member `compare` in `term`, each as the names of its two
/// arguments.
fn compare_calls(term: &TypedTerm) -> Vec<(String, String)> {
    let mut terms = Vec::new();
    walk(term, &mut terms);

    terms
        .into_iter()
        .filter_map(|term| {
            let TypedTermKind::Apply {
                fun, arg: second, ..
            } = &term.kind
            else {
                return None;
            };
            let TypedTermKind::Apply {
                fun: head,
                arg: first,
                ..
            } = &fun.kind
            else {
                return None;
            };
            let TypedTermKind::Identifier { reference, .. } = &head.kind else {
                return None;
            };
            if !reference.name.ends_with("Test.compare") {
                return None;
            }

            Some((shown(first), shown(second)))
        })
        .collect()
}

/// For `Comparable`'s `combine` — `case x of EQ -> y; _ -> x`, which mentions `x` twice — the
/// definition applies `compare` to each pair of arguments **once**: `x` names the value of the
/// answer for a part, and is not the expression that computes it. Substituted, each level
/// would compute its comparison twice, and the work of a list would be exponential in its
/// length ([`DEC-24` decision 8](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-24.md)).
///
/// Mutation-checked by binding the answer twice in `Generated::place_combine`, which answers
/// each pair twice as substituting `x` would at its two mentions: every pair is then compared
/// twice and the assertion on the calls goes red.
#[test]
fn a_derived_member_answers_each_pair_of_arguments_once() {
    let module = ir_of(&comparable_with(indoc! {r#"
        type Triple
          = Triple Int Int Int

        instance Comparable Triple where
          derived
    "#}));
    let member = derived_member(&module, 2);

    // One comparison for each pair of arguments, left to right, and none for anything else
    // (`Triple` has one constructor, so `differed` is never reached).
    let calls: Vec<(String, String)> = compare_calls(body(member, "compare"));
    let expected: Vec<(String, String)> = [("$a1", "$b1"), ("$a2", "$b2"), ("$a3", "$b3")]
        .iter()
        .map(|(a, b)| (a.to_string(), b.to_string()))
        .collect();
    let mut found = calls.clone();
    found.sort();
    assert_eq!(found, expected, "got {:?}", calls);
}

/// `comparable_with`, with a `combine` that names the rest of the walk in two branches.
fn comparable_naming_the_rest_twice_with(declarations: &str) -> String {
    let once = comparable_with(declarations);
    let twice = once.replacen(
        "        _ ->\n          x\n",
        "        LT ->\n          y\n\n        GT ->\n          x\n",
        1,
    );
    assert_ne!(once, twice, "`combine`'s last branch is there to replace");
    twice
}

/// A type of one constructor with `arity` arguments of type `Int`, and its derived instance.
fn wide(arity: usize) -> String {
    format!(
        "type Wide\n  = Wide{}\n\ninstance Comparable Wide where\n  derived\n",
        " Int".repeat(arity)
    )
}

/// The code of a derived member grows with the constructor's arity and not faster, in the
/// canonical body and in the IR, where `combine` names the rest of the walk twice: each argument
/// past the first few adds the same number of terms, and is compared in one place.
///
/// Mutation-checked by copying the rest at every mention in `Generated::place_combine` (the guard
/// of its `Rest::Folded` arm made `false`): the arguments of a constructor of three are compared in
/// six places, and in a constructor of ten in more than a thousand.
#[test]
fn a_derived_member_that_names_the_rest_twice_grows_with_the_arity() {
    let measured = |arity: usize| {
        let source = comparable_naming_the_rest_twice_with(&wide(arity));
        let checked = checked_of(&source);

        let instance = &checked.canonical.instances[2];
        let canonical = format!("{:?}", instance.bindings);
        let named = canonical.matches("compare").count();

        let member = derived_member(&checked.ir, 2);
        let mut terms = Vec::new();
        walk(body(member, "compare"), &mut terms);
        let calls = compare_calls(body(member, "compare"));
        assert_eq!(calls.len(), arity, "each pair is compared in one place");
        (named, terms.len())
    };

    let (three, four, five, ten) = (measured(3), measured(4), measured(5), measured(10));
    assert!(three.0 > 0, "the canonical body names `compare`");
    for (before, after, steps) in [(three, four, 1), (four, five, 1), (five, ten, 5)] {
        assert_eq!(after.0 - before.0, steps * (four.0 - three.0));
        assert_eq!(after.1 - before.1, steps * (four.1 - three.1));
    }
}

/// Where `combine` names the rest of the walk twice, the rest is the body of a function of no
/// arguments and each mention is a call of it, in the branch that reaches it. The last part of
/// the walk is written where it is named: it holds no other `combine`. The functions are bound
/// around the whole of the walk, the last of it first, since each calls the one after it.
///
/// Mutation-checked by treating every rest as the last in `Generated::fold` (`Rest::Last` for its
/// `Rest::Folded`): the rest is copied into both branches and the text goes red.
#[test]
fn a_rest_named_twice_is_a_function_each_mention_calls() {
    let module = ir_of(&comparable_naming_the_rest_twice_with(&wide(3)));
    let step = |index: usize, rest: &str| {
        format!(
            "case compare $a{index} $b{index} of {{ x -> \
             case x of {{ EQ -> {rest}; LT -> {rest}; GT -> x }} }}"
        )
    };

    assert_eq!(
        plain(body(derived_member(&module, 2), "compare")),
        format!(
            "case $left of {{ (Wide $a1 $a2 $a3) -> case $right of {{ (Wide $b1 $b2 $b3) -> \
             let {{ rest _ = {} }} in let {{ rest _ = {} }} in {} }} }}",
            step(3, "EQ"),
            step(2, "rest ()"),
            step(1, "rest ()")
        )
    );
}

/// A mention of the rest is a mention of `combine`'s second parameter and not of a name that
/// shadows it, and one is not enough to make a function: the rest is written where it stands.
///
/// Mutation-checked by not forgetting what a pattern binds again in `Scope::rename` (the
/// `self.replaced = None` deleted): two mentions are counted and the text goes red.
#[test]
fn a_name_that_shadows_the_rest_is_not_a_mention_of_it() {
    let source = comparable_with(&wide(2)).replacen(
        "        _ ->\n          x\n",
        "        y ->\n          y\n",
        1,
    );
    let module = ir_of(&source);

    assert_eq!(
        plain(body(derived_member(&module, 2), "compare")),
        "case $left of { (Wide $a1 $a2) -> case $right of { (Wide $b1 $b2) -> \
         case compare $a1 $b1 of { x -> case x of { EQ -> \
         case compare $a2 $b2 of { x -> case x of { EQ -> EQ; y -> y } }; y -> y } } } }"
    );
}

/// The rest of the fold sits inside the branch of `combine`'s body that reaches `y`, and not
/// ahead of it: the second pair is compared in the `EQ` branch of the case on the first
/// answer, and the branch that returns `x` compares nothing.
///
/// Mutation-checked by binding `y` to the rest of the walk with a `case` ahead of the body in
/// `place_combine`, so that the rest is computed whether the body reaches it or not: the
/// second comparison is then no longer under the `EQ` branch.
#[test]
fn the_rest_of_the_walk_is_where_the_body_reaches_it() {
    let module = ir_of(&comparable_with(indoc! {r#"
        type Pair
          = Pair Int Int

        instance Comparable Pair where
          derived
    "#}));
    let member = derived_member(&module, 2);

    assert_eq!(
        plain(body(member, "compare")),
        "case $left of { (Pair $a1 $a2) -> case $right of { (Pair $b1 $b2) -> \
         case compare $a1 $b1 of { x -> case x of { EQ -> \
         case compare $a2 $b2 of { x -> case x of { EQ -> EQ; _ -> x } }; _ -> x } } } }"
    );
}

/// A `combine` that binds the names a generated definition uses does not capture them: the
/// definition's names are ones no source file can write, so `a2` and `b2` in `combine` are
/// its own. Here the rest of the walk is placed under a branch binding `a2`, and still
/// compares the second pair of arguments, not the answer.
///
/// Mutation-checked by naming the arguments `a1`, `b1`, … (`left_argument` and
/// `right_argument` without the `$`) and not renaming a class's binders: the second pair is
/// then compared under the names `combine` bound, the module no longer type checks, and
/// `ir_of` panics.
#[test]
fn a_combine_that_binds_the_names_a_definition_uses_does_not_capture_them() {
    let module = ir_of(&comparable_with(indoc! {r#"
        class Ordered a where
          order : a -> a -> Order

          derived order
            matched = EQ
            differed i j =
              order i j

            combine x y =
              case x of
                a2 ->
                  case y of
                    b2 ->
                      a2

        instance Ordered Int where
          order a b =
            EQ

        instance Ordered Position where
          order a b =
            EQ

        type Pair
          = Pair Int Int

        instance Ordered Pair where
          derived
    "#}));
    // The instances of the module, in the order written: `Comparable Int`, `Comparable
    // Position` and `Ordered Int`, `Ordered Position`, and the derived `Ordered Pair`.
    let instance = &module.instances[4];
    let [member] = instance.members.as_slice() else {
        panic!("expected one member, got {:?}", instance.members);
    };

    // The second pair is compared where `y` is reached, under the branch that binds `a2` —
    // and what it compares is `$a2` and `$b2`, the arguments the definition took apart,
    // and not the `a2` the class's own pattern bound.
    assert_eq!(
        plain(body(member, "order")),
        "case $left of { (Pair $a1 $a2) -> case $right of { (Pair $b1 $b2) -> \
         case order $a1 $b1 of { x -> case x of { a2 -> \
         case (case order $a2 $b2 of { x -> case x of { a2 -> \
         case EQ of { b2 -> a2 } } }) of { b2 -> a2 } } } } }"
    );
}

/// A member at `a -> R` is derived over one value: `combine p (combine a1 (… an))`, with `p`
/// the answer `atConstructor` gives for the constructor's place and each `a` the member
/// applied to one argument, the last standing for the rest of the walk where the one before
/// it asks for it. A constructor with no argument is `p` alone.
///
/// Mutation-checked by placing the constructor's answer last, after the arguments' (the
/// `answers.push(at_constructor …)` moved below the arguments' loop in
/// `Generated::walk_single`): the exact text goes red.
#[test]
fn a_member_over_one_value_folds_the_constructors_answer_with_each_argument() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        class Hashable a where
          hash : a -> Int

          derived hash
            atConstructor p =
              seed p

            combine x y =
              mix x y

        seed : Position -> Int
        seed p =
          7

        mix : Int -> Int -> Int
        mix a b =
          a

        instance Hashable Int where
          hash n =
            n

        type Shape
          = Two Int Int
          | One Int
          | Zero

        instance Hashable Shape where
          derived
    "#});
    let member = derived_member(&module, 1);

    assert_eq!(member.arity, 1);
    assert_eq!(
        plain(body(member, "hash")),
        "case $value of { \
         (Two $a1 $a2) -> case (case Position 0 of { p -> seed p }) of { \
         x -> mix x (case hash $a1 of { x -> mix x (hash $a2) }) }; \
         (One $a1) -> case (case Position 1 of { p -> seed p }) of { x -> mix x (hash $a1) }; \
         Zero -> case Position 2 of { p -> seed p } }"
    );
}

/// `differed` is handed the places the two constructors are declared at, as `Position`
/// values built by the compiler: the constructor of `Basics.Position`, which no module
/// exposes, named by its declaration.
///
/// Mutation-checked by handing `differed` the places in the opposite order in
/// `Generated::walk_pair`: the `Red`-then-`Green` definition goes red.
#[test]
fn differed_is_handed_the_position_each_constructor_is_declared_at() {
    let module = ir_of(&comparable_with(indoc! {r#"
        type Colour
          = Red
          | Green

        instance Comparable Colour where
          derived
    "#}));
    let member = derived_member(&module, 2);

    assert_eq!(
        plain(body(member, "compare")),
        "case $left of { \
         Red -> case $right of { Red -> EQ; Green -> \
         case Position 0 of { i -> case Position 1 of { j -> compare i j } } }; \
         Green -> case $right of { Green -> EQ; Red -> \
         case Position 1 of { i -> case Position 0 of { j -> compare i j } } } }"
    );

    // Each `Position` is the constructor of `Basics.Position`, the first of its one
    // constructor's, taking an `Int`.
    let mut terms = Vec::new();
    walk(body(member, "compare"), &mut terms);
    let positions: Vec<&Constructor> = terms
        .iter()
        .filter_map(|term| match &term.kind {
            TypedTermKind::Identifier {
                reference:
                    Reference {
                        kind: ReferenceKind::Constructor(constructor),
                        ..
                    },
                ..
            } if constructor.union == core_qual("Basics.Position") => Some(constructor),
            _ => None,
        })
        .collect();
    assert_eq!(positions.len(), 4);
    for constructor in positions {
        assert_eq!(constructor.name, Name::new("Position"));
        assert_eq!(constructor.index, 0);
        assert_eq!(constructor.arity, 1);
    }
}

/// A tuple has one shape: the fold of its elements and nothing before it, so there is no
/// position to hand anyone.
///
/// Mutation-checked by giving a tuple a second way to be built in `Shape::alternatives`, which
/// makes the walk hand `differed` two places: the `Position` in the text goes red.
#[test]
fn a_tuple_is_walked_as_one_shape_with_only_the_fold() {
    let module = ir_of(&comparable_with(indoc! {r#"
        instance Comparable (a, b) where
          derived
    "#}));
    let instance = &module.instances[2];

    // What the instance needs of the tuple's two elements.
    let classes: Vec<_> = instance
        .context
        .iter()
        .map(|predicate| predicate.class.unqualified_name().to_string())
        .collect();
    assert_eq!(classes, vec!["Comparable", "Comparable"]);

    let member = derived_member(&module, 2);
    assert_eq!(
        plain(body(member, "compare")),
        "case $left of { ($a1, $a2) -> case $right of { ($b1, $b2) -> \
         case compare $a1 $b1 of { x -> case x of { EQ -> \
         case compare $a2 $b2 of { x -> case x of { EQ -> EQ; _ -> x } }; _ -> x } } } }"
    );
}

/// A tuple walked over one value starts at its first element's answer: with no constructor
/// there is no `atConstructor` to begin at and no position to hand it, so the fold is
/// `combine (hash a1) (hash a2)` and nothing before it.
///
/// Mutation-checked by answering for a constructor whether or not the alternative has one
/// (`if true` for `alternative.constructor.is_some()` in `Generated::walk_single`): the fold then
/// starts at `atConstructor (Position 0)` and the exact text goes red.
#[test]
fn a_tuple_walked_over_one_value_starts_at_its_first_elements_answer() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        class Hashable a where
          hash : a -> Int

          derived hash
            atConstructor p =
              seed p

            combine x y =
              mix x y

        seed : Position -> Int
        seed p =
          7

        mix : Int -> Int -> Int
        mix a b =
          a

        instance Hashable Int where
          hash n =
            n

        instance Hashable (a, b) where
          derived
    "#});
    let instance = &module.instances[1];

    let classes: Vec<_> = instance
        .context
        .iter()
        .map(|predicate| predicate.class.unqualified_name().to_string())
        .collect();
    assert_eq!(classes, vec!["Hashable", "Hashable"]);

    let member = derived_member(&module, 1);
    let text = plain(body(member, "hash"));
    assert_eq!(
        text,
        "case $value of { ($a1, $a2) -> case hash $a1 of { x -> mix x (hash $a2) } }"
    );
    assert!(!text.contains("Position"), "{}", text);
}

/// An instance derived in another module than its class names the class's member as it names
/// any imported value, and carries the context it inferred, given to each member.
///
/// Mutation-checked by two changes made together: naming a member `VarTopLevel` whatever module
/// the class is in, in `Generated::member_reference`, and making the typer's translation of a
/// `VarTopLevel` always answer `TopLevel`. The reference is then a top-level one of a module
/// that is not this one, and the `Foreign` assertion goes red. Either change alone leaves it
/// green; the canonical form is pinned by
/// `a_derived_member_names_a_member_of_an_imported_class_as_an_import` in `canonical.rs`.
#[test]
fn an_instance_derived_beside_its_type_calls_the_members_of_a_class_it_imports() {
    let classes = indoc! {r#"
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
    "#};
    let types = indoc! {r#"
        module Types exposing (Box(..))

        import Classes exposing (Eq)

        type Box a
          = Box a

        instance Eq (Box a) where
          derived
    "#};

    let mut interfaces = HashMap::from([basics_interface(), char_interface()]);
    let classes = check_module(&test_package(), &interfaces, &parse_source(classes))
        .unwrap_or_else(|error| panic!("expected Classes to check, got {:?}", error));
    interfaces.insert("Classes".into(), classes.to_interface(None));
    let module = check_module(&test_package(), &interfaces, &parse_source(types))
        .unwrap_or_else(|error| panic!("expected Types to check, got {:?}", error))
        .ir;

    let [instance] = module.instances.as_slice() else {
        panic!("expected one instance, got {:?}", module.instances);
    };
    assert!(instance.unchecked.is_empty(), "{:?}", instance.unchecked);
    let [predicate] = instance.context.as_slice() else {
        panic!("expected one constraint, got {:?}", instance.context);
    };
    assert_eq!(predicate.class, test_qual("Classes.Eq"));

    let [member] = instance.members.as_slice() else {
        panic!("expected one member, got {:?}", instance.members);
    };
    assert_eq!(member.context.len(), 1);
    assert_eq!(member.context[0].class, test_qual("Classes.Eq"));

    // The member is an imported value, named by the module that declared it.
    let mut terms = Vec::new();
    walk(body(member, "eq"), &mut terms);
    let members: Vec<&Reference> = terms
        .iter()
        .filter_map(|term| match &term.kind {
            TypedTermKind::Identifier { reference, .. }
                if reference.name.ends_with("Classes.eq") =>
            {
                Some(reference)
            }
            _ => None,
        })
        .collect();
    assert_eq!(members.len(), 1);
    assert!(
        matches!(&members[0].kind, ReferenceKind::Foreign(name, _, _) if *name == test_qual("Classes.eq")),
        "{:?}",
        members[0]
    );
}

/// A member of a class the deriving class's module does not expose is an imported value in
/// the instance that derives it, like any other name of that module.
///
/// Mutation-checked by dropping `derivation_classes` from the classes whose members
/// `Translation::new` records as foreign: the reference is `TopLevel`, as a declaration of
/// `Types` would be.
#[test]
fn a_derived_instance_imports_a_member_of_an_unexposed_class() {
    let classes = indoc! {r#"
        module Classes exposing (Same)

        class Answer a where
          answer : a -> a

        instance Answer Bool where
          answer b =
            b

        class Same a where
          same : a -> a -> Bool

          derived same
            matched = answer True
            differed _ _ = False
            combine x y =
              y
    "#};
    let types = indoc! {r#"
        module Types exposing (D)

        import Classes exposing (Same)

        type D
          = D

        instance Same D where
          derived
    "#};

    let mut interfaces = HashMap::from([basics_interface(), char_interface()]);
    let classes = check_module(&test_package(), &interfaces, &parse_source(classes))
        .unwrap_or_else(|error| panic!("expected Classes to check, got {:?}", error));
    interfaces.insert("Classes".into(), classes.to_interface(None));
    let module = check_module(&test_package(), &interfaces, &parse_source(types))
        .unwrap_or_else(|error| panic!("expected Types to check, got {:?}", error))
        .ir;

    let [instance] = module.instances.as_slice() else {
        panic!("expected one instance, got {:?}", module.instances);
    };
    let [member] = instance.members.as_slice() else {
        panic!("expected one member, got {:?}", instance.members);
    };

    let mut terms = Vec::new();
    walk(body(member, "same"), &mut terms);
    let answers: Vec<&Reference> = terms
        .iter()
        .filter_map(|term| match &term.kind {
            TypedTermKind::Identifier { reference, .. }
                if reference.name.ends_with("Classes.answer") =>
            {
                Some(reference)
            }
            _ => None,
        })
        .collect();
    assert!(!answers.is_empty(), "{:?}", terms);
    for answer in answers {
        assert!(
            matches!(&answer.kind, ReferenceKind::Foreign(name, _, _) if *name == test_qual("Classes.answer")),
            "{:?}",
            answer
        );
    }
}

// ── GEN-24: which instance a use is, and which copy a use needs ──

/// `Classes`: a class and its instances at `Int`, `Bool` and a box of anything, a class that
/// needs the first, and the constrained functions the tests below use — one that calls
/// another at its own variable and one that reaches the superclass's member through the
/// subclass's constraint.
const SPECIALISED_CLASSES: &str = indoc! {r#"
    module Classes exposing (..)

    type Box a
      = Box a

    class Eq a where
      eq : a -> a -> Bool

    class Eq a => Ord a where
      lt : a -> a -> Bool

    instance Eq Int where
      eq a b =
        True

    instance Eq Bool where
      eq a b =
        True

    instance Eq a => Eq (Box a) where
      eq (Box left) (Box right) =
        eq left right

    instance Ord Int where
      lt a b =
        True

    same : Eq a => a -> a -> Bool
    same x y =
      eq x y

    both : Eq a => a -> a -> Bool
    both x y =
      same x y

    sameOrLess : Ord a => a -> a -> Bool
    sameOrLess x y =
      eq x y
"#};

/// A module using `Classes`: `uses` is the body of the one declaration it holds, `use`.
fn using_classes(module: &str, uses: &str) -> String {
    format!(
        "module {}\n\nimport Classes exposing (..)\n\nuse : Bool\nuse =\n  {}\n",
        module, uses
    )
}

/// What a name resolved to, as a test reads it: `spec 2`, `Eq@Int.eq`, or the name.
fn resolution(reference: &Reference) -> String {
    let head = |head: &zelkova_compiler::canonical::HeadName| match head {
        zelkova_compiler::canonical::HeadName::Type(name) => {
            name.unqualified_name().as_str().to_string()
        }
        other => other.describe(),
    };

    match &reference.kind {
        ReferenceKind::Specialised(index) => format!("spec {}", index),
        ReferenceKind::InstanceMember(member) => format!(
            "{}@{}.{} of {}",
            member.class.unqualified_name(),
            head(&member.head),
            member.member,
            member.module.name()
        ),
        _ => reference.name.clone(),
    }
}

/// Every name in `term` that is not a local, as [`resolution`] writes it, in the order a reader
/// meets them.
fn resolutions(term: &TypedTerm) -> Vec<String> {
    let mut terms = Vec::new();
    walk(term, &mut terms);
    terms
        .into_iter()
        .filter_map(|term| match &term.kind {
            TypedTermKind::Identifier { reference, .. }
                if !matches!(reference.kind, ReferenceKind::Local) =>
            {
                Some(resolution(reference))
            }
            _ => None,
        })
        .collect()
}

/// What a specialisation is a copy of, and the types it is at: `same [Int]`.
fn spec_text(specialisation: &ir::Specialisation) -> String {
    let of = match &specialisation.of {
        ir::Subject::Declaration(name) => name.unqualified_name().as_str().to_string(),
        ir::Subject::InstanceMember {
            class,
            head,
            member,
        } => format!(
            "{}@{}.{}",
            class.unqualified_name(),
            match head {
                zelkova_compiler::canonical::HeadName::Type(name) =>
                    name.unqualified_name().as_str().to_string(),
                other => other.describe(),
            },
            member
        ),
        ir::Subject::RecordMember { class, member } => {
            format!("{}@record.{}", class.unqualified_name(), member)
        }
    };
    let key: Vec<String> = specialisation.key.iter().map(|t| t.to_string()).collect();
    format!("{} [{}]", of, key.join(", "))
}

fn specs(modules: &[zelkova_compiler::CheckedModule], name: &str) -> Vec<String> {
    module_named(modules, name)
        .ir
        .specialisations
        .iter()
        .map(spec_text)
        .collect()
}

/// A `let` in a derivation's body is placed with the rest of the body: the references in its
/// bindings and in its own body to `combine`'s parameters are the ones the walk supplies. The instance the derivation gives `Box` is then one `ir::specialise` can resolve a
/// use to.
///
/// Mutation-checked twice, in `rewrite`'s `Let` arm of `canonical/derivation.rs`: placing the
/// `let`'s body unrewritten (`body.clone()` for `self.rewrite(body, &inner)`), and placing the
/// destructuring binding's expression unrewritten. The use of `same` at `Box` is then not
/// resolved and `specialised_package` panics.
#[test]
fn a_let_in_a_derivation_is_placed_with_the_body() {
    let source = indoc! {r#"
        module Main exposing (..)

        type Box
          = Box Int Int

        class Same a where
          same : a -> a -> Bool

          derived same
            matched = True
            differed _ _ = False
            combine x y =
              let
                (flag, _) = (x, y)
                keep b = b
              in
              case flag of
                True ->
                  keep y

                False ->
                  False

        instance Same Int where
          same a b =
            True

        instance Same Box where
          derived

        t : Bool
        t =
          same (Box 1 2) (Box 1 2)
    "#};

    specialised_package(&[source]);
}

/// A constrained function used at two types in one module is two specialisations of that
/// module, and one used twice at one type is one. The copies carry the ground type, not a
/// variable, and nothing but the constrained variable is in the key.
///
/// Mutation-checked twice: dropping the `table` lookup in `Reader::specialise` makes the
/// second use of `Int` a third specialisation; making the key empty makes the two types one.
/// `origin` is mutation-checked by setting it to the using module's name in `read_module`: the
/// assertion that it is `Classes` goes red.
#[test]
fn a_constrained_function_at_two_types_is_two_specialisations_and_at_one_type_is_one() {
    let main = format!(
        "{}\n\nsecond : Bool\nsecond =\n  same 3 4\n\nthird : Bool\nthird =\n  same True False\n",
        using_classes("Main exposing (..)", "same 1 2")
    );
    let modules = specialised_package(&[SPECIALISED_CLASSES, &main]);

    // `Classes` is used by no one inside itself, and holds a copy of nothing.
    assert_eq!(specs(&modules, "Classes"), Vec::<String>::new());
    assert_eq!(
        specs(&modules, "Main"),
        vec!["same [Int]".to_string(), "same [Bool]".to_string()]
    );

    // Each copy is an ordinary declaration at the ground type, with the declaration's own
    // name and arity and no context left.
    let main = module_named(&modules, "Main");
    let spec = &main.ir.specialisations[0];
    assert_eq!(spec.declaration.name, Name::new("same"));
    assert_eq!(spec.declaration.arity, 2);
    assert_eq!(spec.declaration.context, vec![]);
    assert_eq!(
        format!("{}", spec.declaration.tpe),
        "Int -> Int -> Bool",
        "the key is applied to the declaration's type"
    );
    assert_eq!(
        spec.of,
        ir::Subject::Declaration(test_qual("Classes.same")),
        "a copy says which declaration it is of"
    );
    // The copy is in `Main` and its spans are `Classes`'s, which `origin` says.
    assert_eq!(spec.origin, module_named(&modules, "Classes").ir.name);
    assert_ne!(spec.origin, main.ir.name);
}

/// A use inside a constrained function, at that function's own variable, is resolved once the
/// function is specialised: the `eq` in `same`, asked at `a`, is the instance's member at
/// `Int` in the copy at `Int`. The declaration itself is not touched, so another module's
/// copy at another type resolves it differently; and `both`, which calls `same` at its own
/// variable, is a copy that calls the copy of `same`.
///
/// Mutation-checked by applying no assignment to a reference's context in `Reader::identifier`:
/// the obligation is on a variable, and the build reports it as not a type yet.
#[test]
fn a_use_at_the_functions_own_variable_is_resolved_in_the_copy() {
    let ints = using_classes("Ints exposing (..)", "both 1 2");
    let bools = using_classes("Bools exposing (..)", "same True False");
    let modules = specialised_package(&[SPECIALISED_CLASSES, &ints, &bools]);

    // `both` at `Int` is found first, and reads `same` at `Int`, which is new.
    assert_eq!(
        specs(&modules, "Ints"),
        vec!["both [Int]".to_string(), "same [Int]".to_string()]
    );
    let ints = module_named(&modules, "Ints");
    let [both, same] = ints.ir.specialisations.as_slice() else {
        panic!("expected two specialisations");
    };
    assert_eq!(
        resolutions(&both.declaration.body.as_ref().unwrap().expression),
        vec!["spec 1".to_string()]
    );
    assert_eq!(
        resolutions(&same.declaration.body.as_ref().unwrap().expression),
        vec!["Eq@Int.eq of Classes".to_string()]
    );

    // Another module's copy of `same`, at `Bool`, resolves the same `eq` to the other instance.
    let bools = module_named(&modules, "Bools");
    assert_eq!(
        resolutions(
            &bools.ir.specialisations[0]
                .declaration
                .body
                .as_ref()
                .unwrap()
                .expression
        ),
        vec!["Eq@Bool.eq of Classes".to_string()]
    );

    // The declaration still asks: nothing about it was changed.
    let classes = module_named(&modules, "Classes");
    let same = declaration(&classes.ir, "same");
    assert_eq!(use_context(body(same, "same")), same.context.as_slice());
}

/// A `let` binding annotated with the declaration's constrained variable is at that
/// variable: its use of `same` is answered by the declaration's context, and is resolved
/// in the copy of the declaration as a use in the declaration's own body is.
///
/// Mutation-checked by translating each annotation from an empty map in
/// `value_to_term_and_annotation`: `a` is then the binding's own and the module does not
/// check.
#[test]
fn a_use_in_a_let_binding_at_the_functions_variable_is_resolved_in_the_copy() {
    let main = indoc! {r#"
        module Main exposing (..)

        import Classes exposing (..)

        outer : Eq a => a -> Bool
        outer v =
          let
            against : a -> Bool
            against x =
              same x v
          in
          against v

        use : Bool
        use =
          outer 1
    "#};
    let modules = specialised_package(&[SPECIALISED_CLASSES, main]);

    assert_eq!(
        specs(&modules, "Main"),
        vec!["outer [Int]".to_string(), "same [Int]".to_string()]
    );
    let outer = &module_named(&modules, "Main").ir.specialisations[0];
    assert_eq!(
        resolutions(&outer.declaration.body.as_ref().unwrap().expression),
        vec!["spec 1".to_string()]
    );
}

/// A use through an instance with a context asks for the member at the type the instance's
/// variable is at: `eq` at `Box Colour` is a specialisation of the `Box` instance's member
/// at `Colour`, placed in the module that uses it, and its `eq` at the box's contents is
/// `Colour`'s own instance member — declared in the using module, which the declaring
/// one could not have named. Nested boxes ask the same of each layer.
///
/// Mutation-checked by resolving a member whose instance has a context as a direct reference
/// in `Reader::resolve_member`: the specialisations are empty and the first assertion goes red.
#[test]
fn a_use_through_an_instance_with_a_context_is_the_member_specialised_at_its_argument() {
    let main = indoc! {r#"
        module Main exposing (..)

        import Classes exposing (..)

        type Colour
          = Red

        instance Eq Colour where
          eq a b =
            True

        use : Bool
        use =
          eq (Box Red) (Box Red)

        nested : Bool
        nested =
          eq (Box (Box Red)) (Box (Box Red))
    "#};
    let modules = specialised_package(&[SPECIALISED_CLASSES, main]);

    // Roots are read in name order, so `nested` is found before `use`.
    assert_eq!(
        specs(&modules, "Main"),
        vec![
            "Eq@Box.eq [Box Colour]".to_string(),
            "Eq@Box.eq [Colour]".to_string(),
        ]
    );

    let main = module_named(&modules, "Main");
    let [nested, colour] = main.ir.specialisations.as_slice() else {
        panic!("expected two specialisations");
    };
    // The copy at `Colour` calls `Colour`'s member, which `Main` declares.
    assert_eq!(
        resolutions(&colour.declaration.body.as_ref().unwrap().expression),
        vec!["Eq@Colour.eq of Main".to_string()]
    );
    // The copy at `Box Colour` calls the copy at `Colour`: both are specialisations of the
    // same member, at a key each.
    assert_eq!(
        resolutions(&nested.declaration.body.as_ref().unwrap().expression),
        vec!["spec 1".to_string()]
    );
    assert_eq!(colour.declaration.arity, 2);
}

/// A use of a superclass's member through a subclass's constraint resolves like any other:
/// in the copy of `sameOrLess` at `Int`, `eq` is asked at `Int`, whose instance exists because
/// `instance Ord Int` could not have been declared without it.
///
/// Mutation-checked by looking the instance up under the class of the enclosing function's
/// first constraint, `Ord`, instead of the member's own class, in `Reader::resolve_member`: the
/// `Ord Int` instance has no member named `eq`, and the build does not specialise.
#[test]
fn a_superclass_member_through_the_subclass_constraint_resolves() {
    let main = using_classes("Main exposing (..)", "sameOrLess 1 2");
    let modules = specialised_package(&[SPECIALISED_CLASSES, &main]);

    assert_eq!(
        specs(&modules, "Main"),
        vec!["sameOrLess [Int]".to_string()]
    );
    let main = module_named(&modules, "Main");
    assert_eq!(
        resolutions(
            &main.ir.specialisations[0]
                .declaration
                .body
                .as_ref()
                .unwrap()
                .expression
        ),
        vec!["Eq@Int.eq of Classes".to_string()]
    );
}

/// A specialisation belongs to the module that uses it, and two modules that use one key
/// each hold a copy: the declaring module holds none, and does not come to import anything
/// its users declare.
///
/// Mutation-checked by pushing every specialisation onto the module that declares the
/// function in `World::read_module`: `Classes` then holds both and `Left` and `Right` none.
#[test]
fn a_specialisation_is_assigned_to_the_module_that_uses_it() {
    let left = using_classes("Left exposing (..)", "same 1 2");
    let right = using_classes("Right exposing (..)", "same 3 4");
    let modules = specialised_package(&[SPECIALISED_CLASSES, &left, &right]);

    assert_eq!(specs(&modules, "Classes"), Vec::<String>::new());
    assert_eq!(specs(&modules, "Left"), vec!["same [Int]".to_string()]);
    assert_eq!(specs(&modules, "Right"), vec!["same [Int]".to_string()]);

    // Each copy is its own declaration: a different module's, not a shared one.
    let [left, right] = [
        &module_named(&modules, "Left").ir.specialisations[0],
        &module_named(&modules, "Right").ir.specialisations[0],
    ];
    assert_eq!(left.of, right.of);
    assert_eq!(left.key, right.key);
}

/// A copy of a body written in one module, in another, names what the first declared as an
/// import of it, with the arity it was written with; and a reference of the declaring module
/// to the using module, which it imports, is the using module's own.
///
/// Mutation-checked by returning the reference unchanged from `Reader::rebase`: `helper`
/// is then a `TopLevel` name of a module that is not the one the copy is in.
#[test]
fn a_copy_names_what_its_declaring_module_declared_as_an_import() {
    let classes = indoc! {r#"
        module Lib exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

        helper : Int -> Int -> Int
        helper a b =
          a

        same : Eq a => a -> a -> Int
        same x y =
          helper 1 2
    "#};
    let main = indoc! {r#"
        module Main exposing (..)

        import Lib exposing (..)

        use : Int
        use =
          same 1 2
    "#};
    let modules = specialised_package(&[classes, main]);

    let main = module_named(&modules, "Main");
    let expression = &main.ir.specialisations[0]
        .declaration
        .body
        .as_ref()
        .unwrap()
        .expression;
    let names = resolutions(expression);
    assert_eq!(names.len(), 1, "got {:?}", names);
    assert!(names[0].ends_with("helper"), "{}", names[0]);

    let mut terms = Vec::new();
    walk(expression, &mut terms);
    let helper = terms
        .iter()
        .find_map(|term| match &term.kind {
            TypedTermKind::Identifier { reference, .. } => Some(reference),
            _ => None,
        })
        .expect("a reference to helper");
    assert!(
        matches!(&helper.kind, ReferenceKind::Foreign(name, _, 2) if *name == test_qual("Lib.helper")),
        "{:?}",
        helper
    );
}

/// What a class member's application is saturated at is the member's arity, once its instance
/// is known: the type checker could not say, a member being no declaration of any module, so
/// the pass does. The node that supplies the second argument of a two-parameter instance
/// binding is the direct call, and the one before it is a partial application.
///
/// Mutation-checked by leaving the flags the type checker gave in `Reader::application`:
/// both are `Partial` and the outer assertion goes red.
#[test]
fn a_member_applied_to_all_its_arguments_is_saturated_once_its_instance_is_known() {
    let main = using_classes("Main exposing (..)", "eq 1 2");
    let modules = specialised_package(&[SPECIALISED_CLASSES, &main]);

    let main = module_named(&modules, "Main");
    let expression = body(declaration(&main.ir, "use"), "use");
    let TypedTermKind::Apply {
        fun,
        saturation: outer,
        ..
    } = &expression.kind
    else {
        panic!("expected an application, got {:?}", expression.kind);
    };
    let TypedTermKind::Apply {
        saturation: inner, ..
    } = &fun.kind
    else {
        panic!("expected a partial application beneath it");
    };
    assert_eq!(*outer, Saturation::Saturated);
    assert_eq!(*inner, Saturation::Partial);

    // The head is a direct reference to the instance's member, which takes two parameters.
    let ReferenceKind::InstanceMember(member) = &reference(head_of(expression)).kind else {
        panic!("expected an instance member");
    };
    assert_eq!(member.arity, 2);
    assert_eq!(member.module.name().as_str(), "Classes");
}

/// A constrained function that asks for itself at an ever larger type is the limit's error,
/// naming the function and the type it had reached, and it is the same error when the chain
/// runs through two functions. Nothing is changed in a build that has one.
///
/// Mutation-checked by raising `SPECIALISATION_LIMIT` to `usize::MAX`: the pass does not
/// return, since the chain has no end, which is what the limit exists to stop.
#[test]
fn a_function_that_needs_itself_at_a_larger_type_is_the_limits_error() {
    let direct = indoc! {r#"
        module Loop exposing (..)

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

        instance Eq a => Eq (Box a) where
          eq (Box left) (Box right) =
            eq left right

        f : Eq a => a -> Bool
        f x =
          f (Box x)

        use : Bool
        use =
          f 1
    "#};
    let through_two = direct.replace(
        "f : Eq a => a -> Bool\nf x =\n  f (Box x)\n",
        "f : Eq a => a -> Bool\nf x =\n  g x\n\ng : Eq a => a -> Bool\ng y =\n  f (Box y)\n",
    );
    assert_ne!(direct, through_two, "the second source has to differ");

    for source in [direct.to_string(), through_two] {
        let mut modules = check_package_modules(&[&source]);
        let Err(failures) = specialise_all(&mut modules) else {
            panic!("expected the limit's error");
        };

        let [failure] = failures.as_slice() else {
            panic!("expected one module's errors, got {:?}", failures);
        };
        assert_eq!(failure.module.name().as_str(), "Loop");
        let [
            ir::SpecialiseError::Unbounded {
                declaration,
                types,
                span,
                ..
            },
        ] = failure.errors.as_slice()
        else {
            panic!("expected one limit error, got {:?}", failure.errors);
        };
        assert_eq!(declaration, &Name::new("f"));

        // The type that kept growing is a box around a box, as many deep as the limit.
        let [tpe] = types.as_slice() else {
            panic!("expected one type, got {:?}", types);
        };
        assert_eq!(
            format!("{}", tpe).matches("Box").count(),
            ir::SPECIALISATION_LIMIT
        );

        // The caret is on `f`'s declaration.
        let start = source.find("f : Eq a").expect("f is declared");
        assert_eq!(span.to_range().map(|range| range.start), Some(start));

        // The message names the declaration and says what the limit is.
        let message = zelkova_compiler::PhaseError::message(&failure.errors[0]);
        assert!(message.contains("`f`"), "{}", message);
        let notes = zelkova_compiler::PhaseError::notes(&failure.errors[0]);
        assert!(
            notes[0].contains(&ir::SPECIALISATION_LIMIT.to_string()),
            "{:?}",
            notes
        );

        // Nothing was changed: the module still has none of what the pass would have made.
        assert!(module_named(&modules, "Loop").ir.specialisations.is_empty());
    }
}

/// What `specialise` makes of a constrained declaration whose context holds a variable that
/// the use gives no type to: [`ir::SpecialiseError::Unmatched`], on the use, and nothing
/// changed.
///
/// No program reaches it, which is the point of the error: the type checker's contexts are on
/// variables of the declaration's own type, and the use carries one predicate for each. So
/// this test checks a real package and then breaks the one fact the pass depends on, by hand.
/// For a function, it adds a predicate over another declaration's variable to `f`'s context,
/// which the use of `f` (with its one predicate) cannot bind. For a member of an instance with
/// a context, it replaces the member's type with one that holds none of the variables its
/// context is over, so reading it against the type of the use binds nothing.
///
/// Mutation-checked by restoring the skip (`bind` dropping the variable the assignment has no
/// type for): each half goes red on its own. The function's `specialise_all` then succeeds
/// with a shorter key; the member's finds a different error, `NotGround`, in the copy it
/// went on to make.
#[test]
fn a_constrained_variable_the_use_gives_no_type_is_an_error_on_the_use() {
    let source = indoc! {r#"
        module Unmatched exposing (..)

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

        instance Eq a => Eq (Box a) where
          eq (Box left) (Box right) =
            eq left right

        f : Eq a => a -> Bool
        f x =
          eq x x

        g : Eq a => a -> Bool
        g y =
          eq y y

        useFunction : Bool
        useFunction =
          f 1

        useMember : Bool
        useMember =
          eq (Box 1) (Box 2)
    "#};

    // Untouched, the build specialises.
    specialised_package(&[source]);

    for tamper in ["function", "member"] {
        let mut modules = check_package_modules(&[source]);
        let ir = &mut modules[0].ir;

        match tamper {
            "function" => {
                let other = ir
                    .declarations
                    .iter()
                    .find(|declaration| declaration.name == Name::new("g"))
                    .expect("g is declared")
                    .context[0]
                    .clone();
                let f = ir
                    .declarations
                    .iter_mut()
                    .find(|declaration| declaration.name == Name::new("f"))
                    .expect("f is declared");
                assert_eq!(f.context.len(), 1);
                f.context.push(other);
            }
            _ => {
                let instance = ir
                    .instances
                    .iter_mut()
                    .find(|instance| !instance.context.is_empty())
                    .expect("the instance with a context");
                instance.members[0].tpe = Type::Unit;
            }
        }

        let Err(failures) = specialise_all(&mut modules) else {
            panic!("{tamper}: expected the unmatched variable to be an error");
        };
        let [failure] = failures.as_slice() else {
            panic!("{tamper}: expected one module's errors, got {:?}", failures);
        };
        let [
            error @ ir::SpecialiseError::Unmatched {
                class,
                within,
                span,
                ..
            },
        ] = failure.errors.as_slice()
        else {
            panic!(
                "{tamper}: expected one `Unmatched`, got {:?}",
                failure.errors
            );
        };
        assert_eq!(class, &Name::new("Eq"), "{tamper}");

        // The caret is on the use, and `within` is the declaration it is written in.
        // `written` finds the use; the caret is under the name it uses, `used`, and no more.
        let (user, written, used) = match tamper {
            "function" => ("useFunction", "f 1", "f"),
            _ => ("useMember", "eq (Box 1)", "eq"),
        };
        assert_eq!(within, &Name::new(user), "{tamper}");
        let start = source.find(written).expect("the use is written");
        let range = span.to_range().expect("the use has a position");
        assert_eq!(range, start..start + used.len(), "{tamper}");

        let message = zelkova_compiler::PhaseError::message(error);
        assert!(
            message.contains("`Eq`") && message.contains(user) && message.contains("for `a`"),
            "{message}"
        );
        let labels = zelkova_compiler::PhaseError::labels(error);
        let [label] = labels.as_slice() else {
            panic!("{tamper}: expected one label, got {labels:?}");
        };
        assert!(label.primary, "{tamper}");
        assert_eq!(label.message, "this use", "{tamper}");
        assert_eq!(label.span.to_range(), range, "{tamper}");

        // Nothing was changed.
        assert!(modules[0].ir.specialisations.is_empty(), "{tamper}");
    }
}

/// Run the whole of `check_package_modules` and `specialise_all` on `sources` on a thread of its
/// own, and give back what each error of the pass says, or the modules' specialisations when it
/// found none. A pass that never returns is a failure of this test and not of the whole suite:
/// the thread is left behind and the test panics after `seconds`.
///
/// Only text crosses the thread, because a `CheckedModule` is not sent anywhere.
fn specialise_within(sources: &[&str], seconds: u64) -> Vec<Result<Vec<String>, Vec<String>>> {
    let sources: Vec<String> = sources.iter().map(|source| source.to_string()).collect();
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::spawn(move || {
        let sources: Vec<&str> = sources.iter().map(String::as_str).collect();
        let mut modules = check_package_modules(&sources);
        let outcome = match specialise_all(&mut modules) {
            Ok(()) => Ok(modules
                .iter()
                .flat_map(|module| module.ir.specialisations.iter().map(spec_text))
                .collect()),
            Err(failures) => Err(failures
                .iter()
                .flat_map(|failure| &failure.errors)
                .map(zelkova_compiler::PhaseError::message)
                .collect()),
        };
        let _ = sender.send(outcome);
    });

    match receiver.recv_timeout(std::time::Duration::from_secs(seconds)) {
        Ok(outcome) => vec![outcome],
        Err(_) => panic!(
            "the pass had not returned after {} seconds: it does not stop at its limit",
            seconds
        ),
    }
}

/// A loop that grows at two different types is a tree of specialisations with a leaf for each
/// way down, about 2^32 of them. Reaching the limit once stops the pass: it returns at once with
/// the one error, and a declaration that two modules each use at the limit is still the one
/// error.
///
/// Mutation-checked twice. Dropping `self.used.pending.clear()` and the `stopped` test in
/// `Reader::specialise` leaves the limit's error in place and keeps reading every sibling: the
/// first assertion's call never returns and the test panics after its twenty seconds. Dropping
/// the `reported` test there makes the error be pushed again by each using module and by each
/// reference left in the body being read, and the count below is more than one.
#[test]
fn reaching_the_limit_stops_the_pass_and_a_declaration_is_reported_once() {
    let lib = indoc! {r#"
        module Lib exposing (..)

        class Same a where
          same : a -> a -> Bool

        instance Same Int where
          same a b =
            True

        type Left a
          = Left a

        type Right a
          = Right a

        instance Same a => Same (Left a) where
          same (Left x) (Left y) =
            same x y

        instance Same a => Same (Right a) where
          same (Right x) (Right y) =
            same x y

        grow : Same a => Bool -> a -> Bool
        grow stop x =
          case stop of
            True ->
              same x x

            False ->
              case grow True (Left x) of
                True ->
                  grow True (Right x)

                False ->
                  False
    "#};
    let first = "module First exposing (..)\n\nimport Lib exposing (..)\n\nstart : Bool\nstart =\n  grow False 1\n";
    let second = "module Second exposing (..)\n\nimport Lib exposing (..)\n\nstart : Bool\nstart =\n  grow False 2\n";

    let outcome = specialise_within(&[lib, first, second], 20);
    let [Err(messages)] = outcome.as_slice() else {
        panic!("expected the limit's error, got {:?}", outcome);
    };
    assert_eq!(
        messages.len(),
        1,
        "one declaration is one error, got {:?}",
        messages
    );
    assert!(messages[0].contains("`grow`"), "{:?}", messages);
}

/// An instance is found by the name at the front of the type, so a use at a type that holds a
/// variable nobody can make ground — `Phantom b` — is the instance of `Phantom` all the same,
/// and a variable no constraint is on is not in any key. A module of the standard library's
/// shape: a derived instance of a type with a phantom parameter gets no context.
///
/// Mutation-checked by putting back the whole-type test in `Reader::identifier` (every
/// predicate of a use must be ground before it is resolved): the build is `NotGround` and
/// `specialised_package` panics with the message.
#[test]
fn a_use_at_a_type_with_a_phantom_variable_is_the_instance_all_the_same() {
    let source = indoc! {r#"
        module Phantoms exposing (..)

        class Same a where
          same : a -> a -> Bool

        type Phantom a
          = Phantom

        type Pair a b
          = Pair a b

        instance Same Int where
          same a b =
            True

        instance Same (Phantom a) where
          same _ _ =
            True

        instance Same a => Same (Pair a b) where
          same (Pair x _) (Pair y _) =
            same x y

        alwaysSame : Phantom b -> Bool
        alwaysSame p =
          same p p

        ambiguous : Bool
        ambiguous =
          same Phantom Phantom

        pairAtAVariable : Pair Int c -> Bool
        pairAtAVariable p =
          same p p
    "#};
    let modules = specialised_package(&[source]);
    let module = module_named(&modules, "Phantoms");

    let resolved = |name: &str| {
        let declaration = module
            .ir
            .declarations
            .iter()
            .find(|declaration| declaration.name == Name::new(name))
            .expect("the declaration exists");
        resolutions(&declaration.body.as_ref().unwrap().expression)
    };
    assert_eq!(
        resolved("alwaysSame"),
        vec!["Same@Phantom.same of Phantoms".to_string()]
    );
    // The two `Phantom` constructors are the other names `ambiguous` mentions.
    assert_eq!(
        resolved("ambiguous").first(),
        Some(&"Same@Phantom.same of Phantoms".to_string())
    );
    // The instance with a context is specialised at what its context constrains, `a`, which
    // the use made `Int`; `b` has no constraint and is not asked for.
    assert_eq!(resolved("pairAtAVariable"), vec!["spec 0".to_string()]);
    assert_eq!(specs(&modules, "Phantoms"), vec!["Same@Pair.same [Int]"]);
}

/// A constrained variable that is still a variable has no key to copy at, and the message says
/// so in the vocabulary of the source: the variable is a letter and not the typer's `t10122`.
///
/// Mutation-checked by making `Reader::bind` accept a non-ground type: the pass returns `Ok`
/// and the first assertion goes red.
#[test]
fn a_constrained_variable_that_is_still_a_variable_says_so_without_a_typer_name() {
    let source = indoc! {r#"
        module Open exposing (..)

        class Same a where
          same : a -> a -> Bool

        type Phantom a
          = Phantom

        instance Same (Phantom a) where
          same _ _ =
            True

        both : Same a => a -> a -> Bool
        both x y =
          same x y

        open : Phantom b -> Bool
        open p =
          both p p
    "#};
    let outcome = specialise_within(&[source], 20);
    let [Err(messages)] = outcome.as_slice() else {
        panic!("expected the pass to refuse the use, got {:?}", outcome);
    };
    let [message] = messages.as_slice() else {
        panic!("expected one error, got {:?}", messages);
    };
    assert!(
        message.contains("is at `Phantom a`"),
        "the type is written with a letter: {}",
        message
    );
    assert!(
        !message.contains("`t"),
        "no inference variable in the message: {}",
        message
    );
}

/// A member of an instance with a context that is bound point-free is over the variables its own
/// inference gave it, which need not be the head's. What it is specialised at is read from its
/// own type against the type of the use, so `same = sameWrap` is `sameWrap` at `Int`, and the
/// same member written with parameters agrees with it.
///
/// Mutation-checked by reading the member's variables from the instance's head again, as the
/// code before this did, in `Reader::resolve_member`: the key is empty, the copy cannot resolve
/// its `same` at a variable, and `specialised_package` panics with the `NotGround` message.
#[test]
fn a_point_free_member_of_an_instance_with_a_context_is_specialised_at_its_own_variables() {
    let source = indoc! {r#"
        module PointFree exposing (..)

        class Same a where
          same : a -> a -> Bool

        type Wrap a
          = Wrap a

        instance Same Int where
          same a b =
            True

        instance Same a => Same (Wrap a) where
          same =
            sameWrap

        sameWrap : Same a => Wrap a -> Wrap a -> Bool
        sameWrap (Wrap x) (Wrap y) =
          same x y

        use : Bool
        use =
          same (Wrap 3) (Wrap 3)
    "#};
    let modules = specialised_package(&[source]);

    assert_eq!(
        specs(&modules, "PointFree"),
        vec!["Same@Wrap.same [Int]", "sameWrap [Int]"]
    );
}

/// A chain through many different functions is a finite set and is not the limit's error: the
/// count is of one declaration in one chain.
///
/// Mutation-checked by counting every specialisation of a chain and not one declaration's, in
/// `Reader::specialise`: a hundred functions then hit the limit and the build does not
/// specialise.
#[test]
fn a_long_chain_of_different_functions_is_not_the_limit() {
    let mut source = String::from(indoc! {r#"
        module Chain exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

    "#});
    let count = ir::SPECIALISATION_LIMIT * 3;
    for index in 0..count {
        let call = if index + 1 == count {
            "eq x x".to_string()
        } else {
            format!("f{} x", index + 1)
        };
        source.push_str(&format!(
            "f{index} : Eq a => a -> Bool\nf{index} x =\n  {call}\n\n"
        ));
    }
    source.push_str("use : Bool\nuse =\n  f0 1\n");

    let modules = specialised_package(&[&source]);
    assert_eq!(
        module_named(&modules, "Chain").ir.specialisations.len(),
        count
    );
}

/// The result for one build is the same however often it is asked for: the same
/// specialisations in the same order, with the same bodies. The three roots below find three
/// different keys, so an order that depended on anything but the source would show.
///
/// Mutation-checked by reading the roots of a module in the order of a `HashMap` in
/// `World::read_module` (the `declarations` index, which is unordered): the numbering differs
/// between two of the eight runs.
#[test]
fn the_result_for_one_build_is_the_same_on_every_run() {
    let main = indoc! {r#"
        module Main exposing (..)

        import Classes exposing (..)

        type Colour
          = Red

        instance Eq Colour where
          eq a b =
            True

        a : Bool
        a =
          same 1 2

        b : Bool
        b =
          same True False

        c : Bool
        c =
          same (Box Red) (Box Red)

        d : Bool
        d =
          both 1 2

        e : Bool
        e =
          sameOrLess 1 2
    "#};

    let summary = || {
        let modules = specialised_package(&[SPECIALISED_CLASSES, main]);
        modules
            .iter()
            .map(|module| format!("{:?}", module.ir))
            .collect::<Vec<_>>()
    };

    let first = summary();
    for run in 1..8 {
        assert_eq!(summary(), first, "run {} differs from the first", run);
    }
}

/// A class at a record type whose derivation's bindings did not check has no walk to make: the
/// type checker accepted the use because the class says how it is derived, and the pass says the
/// derivation is the one thing missing, naming the class, the member and the record.
///
/// Mutation-checked by treating a record as resolved with no derivation in
/// `Reader::resolve_record_member` (an `Ok` for the missing entry of `World::derivations`): the
/// pass returns `Ok` and the first assertion goes red.
#[test]
fn a_record_whose_class_has_no_checked_derivation_has_no_walk() {
    let source = indoc! {r#"
        module Rec exposing (..)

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

        same : { x : Int } -> Bool
        same r =
          eq r r
    "#};
    let mut modules = check_package_modules(&[source]);
    // What the typer would have had no binding of: the derivation is one it walked past.
    modules[0].ir.derivations.clear();

    let Err(failures) = specialise_all(&mut modules) else {
        panic!("expected an error for a class at a record");
    };

    let [
        ir::SpecialiseError::NoInstance {
            class, tpe, within, ..
        },
    ] = failures[0].errors.as_slice()
    else {
        panic!(
            "expected one missing instance, got {:?}",
            failures[0].errors
        );
    };
    assert_eq!(class, &Name::new("Eq"));
    assert!(matches!(tpe, Type::Record(_)), "{:?}", tpe);
    assert_eq!(within, &Name::new("same"));

    let notes = zelkova_compiler::PhaseError::notes(&failures[0].errors[0]);
    assert!(
        notes
            .iter()
            .any(|note| note.contains("walked by the derivation of its class")),
        "{:?}",
        notes
    );
}

/// A derivation that has lost a binding its walk is folded with is [`NoDerivation`], naming the
/// class, the member and the record: a half of a derivation is not walked.
///
/// Mutation-checked by returning `Some` from `walk::arity` whatever the derivation holds: the pass
/// then finds no `combine` to place, `walk::build` answers `None` and the declaration is quietly
/// absent, so the assertion on the error goes red.
///
/// [`NoDerivation`]: ir::SpecialiseError::NoDerivation
#[test]
fn a_derivation_without_its_combine_is_not_walked() {
    let source = indoc! {r#"
        module Rec exposing (..)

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

        same : { x : Int } -> Bool
        same r =
          eq r r
    "#};
    let mut modules = check_package_modules(&[source]);
    modules[0].ir.derivations[0]
        .bindings
        .retain(|binding| binding.role != zelkova_compiler::canonical::DerivationRole::Combine);

    let Err(failures) = specialise_all(&mut modules) else {
        panic!("expected an error for a derivation with no `combine`");
    };
    let [
        ir::SpecialiseError::NoDerivation {
            class,
            member,
            tpe,
            within,
            ..
        },
    ] = failures[0].errors.as_slice()
    else {
        panic!(
            "expected one missing derivation, got {:?}",
            failures[0].errors
        );
    };
    assert_eq!(class, &Name::new("Eq"));
    assert_eq!(member, &Name::new("eq"));
    assert!(matches!(tpe, Type::Record(_)), "{:?}", tpe);
    assert_eq!(within, &Name::new("same"));
}

/// Two spellings of one record type are one walk, and the walk compares the first label in label
/// order first: `{ b : Int, a : Int }` and `{ a : Int, b : Int }` are one specialisation of
/// `Comparable`, held once by the module that uses it, and it asks the member of `a` before the
/// member of `b`, whichever the type was written in.
///
/// Mutation-checked by walking `fields.iter().rev()` in `walk::build`: the comparisons come back
/// `b` first and the order assertion goes red; and by skipping the table lookup that finds a
/// specialisation already made in `specialise_source`: the two uses each get a walk and the
/// first assertion goes red.
#[test]
fn two_spellings_of_one_record_type_are_one_walk_and_it_compares_the_first_label_first() {
    let source = comparable_with(indoc! {r#"
        backwards : { b : Int, a : Int } -> { b : Int, a : Int } -> Order
        backwards x y =
          compare x y

        forwards : { a : Int, b : Int } -> { a : Int, b : Int } -> Order
        forwards x y =
          compare x y
    "#});
    let modules = specialised_package(&[&source]);
    let module = module_named(&modules, "Test");

    assert_eq!(
        specs(&modules, "Test"),
        vec!["Comparable@record.compare [{ a : Int, b : Int }]".to_string()]
    );
    for name in ["backwards", "forwards"] {
        assert_eq!(
            resolutions(body(declaration(&module.ir, name), name)),
            vec!["spec 0".to_string()],
            "{} is a use of the one walk",
            name
        );
    }

    let walk = &module.ir.specialisations[0].declaration;
    assert_eq!(walk.arity, 2);
    assert!(walk.context.is_empty());
    assert_eq!(
        compare_calls(body(walk, "compare")),
        vec![
            ("$left.a".to_string(), "$right.a".to_string()),
            ("$left.b".to_string(), "$right.b".to_string()),
        ]
    );
}

/// The walk of a record answers for each field once, and puts the rest of the walk where
/// `combine`'s body reaches it: `Comparable`'s `combine x y = case x of EQ -> y; _ -> x`
/// mentions `x` twice, and the walk of `{ a : Int, b : Int }` binds the answer for `a` once, ends
/// in `matched`, and compares `b` only in the `EQ` branch.
///
/// Mutation-checked by placing `combine`'s first parameter without binding it in
/// `Walker::place_combine`: `x` is then a name no branch binds and the text goes red; and by
/// binding its second parameter ahead of the body (a `case` of the rest in `place_combine`'s
/// third arm, as `Generated` does for a pattern that takes the rest apart): the comparison of
/// `b` is then ahead of the `case` on `a`'s answer and the text goes red.
#[test]
fn the_walk_of_a_record_places_combine_as_a_derived_member_does() {
    let source = comparable_with(indoc! {r#"
        order : { a : Int, b : Int } -> { a : Int, b : Int } -> Order
        order x y =
          compare x y
    "#});
    let modules = specialised_package(&[&source]);
    let module = module_named(&modules, "Test");

    let walk = &module.ir.specialisations[0].declaration;
    assert_eq!(
        plain(body(walk, "compare")),
        "case compare $left.a $right.a of { x -> case x of { EQ -> \
         case compare $left.b $right.b of { x -> case x of { EQ -> EQ; _ -> x } }; _ -> x } }"
    );
    let parameters: Vec<&str> = walk
        .body
        .as_ref()
        .map(|body| body.parameters.iter().map(|p| p.name.as_str()).collect())
        .unwrap_or_default();
    assert_eq!(parameters, vec!["$left", "$right"]);
    assert_eq!(
        walk.tpe.to_string(),
        "{ a : Int, b : Int } -> { a : Int, b : Int } -> Order"
    );
}

/// The walk of a record writes the rest once where `combine` names it twice, as a derived member
/// does, so it grows with the number of fields and not faster.
///
/// Mutation-checked by copying the rest at every mention in `Walker::place_combine` (the guard of
/// its `Rest::Folded` arm made `false`): the text goes red.
#[test]
fn the_walk_of_a_record_writes_a_rest_named_twice_once() {
    let walk_of = |fields: &[&str]| {
        let record = fields
            .iter()
            .map(|field| format!("{field} : Int"))
            .collect::<Vec<_>>()
            .join(", ");
        let source = comparable_naming_the_rest_twice_with(&format!(
            "order : {{ {record} }} -> {{ {record} }} -> Order\norder x y =\n  compare x y\n"
        ));
        let modules = specialised_package(&[&source]);
        let walk = &module_named(&modules, "Test").ir.specialisations[0].declaration;
        let term = body(walk, "compare");
        (plain(term), compare_calls(term).len())
    };
    let step = |label: &str, rest: &str| {
        format!(
            "case compare $left.{label} $right.{label} of {{ x -> \
             case x of {{ EQ -> {rest}; LT -> {rest}; GT -> x }} }}"
        )
    };

    assert_eq!(
        walk_of(&["a", "b", "c"]).0,
        format!(
            "let {{ rest _ = {} }} in let {{ rest _ = {} }} in {}",
            step("c", "EQ"),
            step("b", "rest ()"),
            step("a", "rest ()")
        )
    );

    let labels = ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"];
    assert_eq!(walk_of(&labels).1, 10);
}

/// A record in a record is walked in turn: the outer walk asks for the member at the inner
/// record, which is a walk of its own, and a field that has an instance is that instance's
/// member. Each is held once by the using module, in the order found.
///
/// Mutation-checked by dropping the record branch of `resolve_member`: a member at a record is
/// then a missing instance, and `specialised_package` panics.
#[test]
fn a_record_in_a_record_is_walked_by_its_own_walk() {
    let source = comparable_with(indoc! {r#"
        order : { inner : { a : Int }, b : Int } -> { inner : { a : Int }, b : Int } -> Order
        order x y =
          compare x y
    "#});
    let modules = specialised_package(&[&source]);

    assert_eq!(
        specs(&modules, "Test"),
        vec![
            "Comparable@record.compare [{ b : Int, inner : { a : Int } }]".to_string(),
            "Comparable@record.compare [{ a : Int }]".to_string(),
        ]
    );

    let module = module_named(&modules, "Test");
    let outer = &module.ir.specialisations[0].declaration;
    // `b` before `inner`, by label; the inner record's walk is `spec 1`, and the `Int` is an
    // instance's member.
    assert_eq!(
        resolutions(body(outer, "compare"))[..2],
        [
            "Comparable@Int.compare of Test".to_string(),
            "spec 1".to_string()
        ]
    );
}

/// A constrained function used at a record is a specialisation whose body asks for the member at
/// the same record, which is the walk the function's use asks for: one walk, however many
/// functions and uses reach it.
///
/// Mutation-checked by skipping the table lookup in `specialise_source`: the walk is found once for
/// `before`'s body and once for the direct use, and the list goes red.
#[test]
fn a_constrained_function_at_a_record_reaches_the_one_walk() {
    let source = comparable_with(indoc! {r#"
        before : Comparable a => a -> a -> Bool
        before x y =
          case compare x y of
            LT ->
              True

            _ ->
              False

        usedTwice : { a : Int } -> { a : Int } -> ( Bool, Order )
        usedTwice x y =
          ( before x y, compare x y )
    "#});
    let modules = specialised_package(&[&source]);

    let found = specs(&modules, "Test");
    assert_eq!(
        found,
        vec![
            "before [{ a : Int }]".to_string(),
            "Comparable@record.compare [{ a : Int }]".to_string(),
        ]
    );
}

/// A one-value derivation walks a record from the first field's answer: there is no `matched`
/// and no `atConstructor`, so `{ b : Int, a : Int }`'s walk is `combine (size $value.a)
/// (size $value.b)` and nothing else.
///
/// Mutation-checked by placing `atConstructor` ahead of the fields in `walk::build` (a part for
/// it in the single-value arm): the walk then calls `combine` three times and the text goes red.
#[test]
fn a_record_is_walked_from_the_first_fields_answer_by_a_derivation_over_one_value() {
    let source = indoc! {r#"
        module Test exposing (..)

        class Size a where
          size : a -> Int

          derived size
            atConstructor _ =
              100

            combine x y =
              case x of
                0 ->
                  y

                _ ->
                  x

        instance Size Int where
          size n =
            n

        measure : { b : Int, a : Int } -> Int
        measure r =
          size r
    "#};
    let modules = specialised_package(&[source]);
    let module = module_named(&modules, "Test");

    assert_eq!(
        specs(&modules, "Test"),
        vec!["Size@record.size [{ a : Int, b : Int }]".to_string()]
    );
    let walk = &module.ir.specialisations[0].declaration;
    assert_eq!(walk.arity, 1);
    assert_eq!(
        plain(body(walk, "size")),
        "case size $value.a of { x -> case x of { Int(0) -> size $value.b; _ -> x } }"
    );
}

/// A binder in `combine` that is spelled as its second parameter is a new local, and is not
/// replaced by the rest of the walk: `y -> y` in the second branch answers what that branch
/// bound, and only the first branch's `y` is `size $value.b`.
///
/// Mutation-checked by leaving `replaced` alone in `Scope::rename`: the second branch becomes
/// `size $value.b` and the text goes red.
#[test]
fn a_binder_that_shadows_combines_second_parameter_is_not_replaced() {
    let source = indoc! {r#"
        module Test exposing (..)

        class Size a where
          size : a -> Int

          derived size
            atConstructor _ =
              100

            combine x y =
              case x of
                0 ->
                  y

                y ->
                  y

        instance Size Int where
          size n =
            n

        measure : { a : Int, b : Int } -> Int
        measure r =
          size r
    "#};
    let modules = specialised_package(&[source]);
    let module = module_named(&modules, "Test");

    let walk = &module.ir.specialisations[0].declaration;
    assert_eq!(
        plain(body(walk, "size")),
        "case size $value.a of { x -> case x of { Int(0) -> size $value.b; y -> y } }"
    );
}

/// A member whose answer is a function takes a parameter for each arrow after the value it walks,
/// as a derived member does, and the walk's last answer is handed it: the walk of
/// `{ a : Int, b : Int }` for `hashWith : a -> Int -> Int` is a function of `$value` and `$p1`.
///
/// Mutation-checked by handing the walk no extra parameter in `walk::build` (an empty `extras`):
/// the arity assertion goes red, and the body is `hashWith $value.a` where it should be applied
/// to `$p1`.
#[test]
fn the_walk_of_a_record_takes_the_parameters_of_the_answers_arrows() {
    let source = indoc! {r#"
        module Test exposing (..)

        class HashWith a where
          hashWith : a -> Int -> Int

          derived hashWith
            atConstructor p n =
              n

            combine x y n =
              x (y n)

        instance HashWith Int where
          hashWith a n =
            n

        run : { a : Int, b : Int } -> Int
        run r =
          hashWith r 1
    "#};
    let modules = specialised_package(&[source]);
    let module = module_named(&modules, "Test");

    let walk = &module.ir.specialisations[0].declaration;
    assert_eq!(walk.arity, 2);
    assert_eq!(walk.tpe.to_string(), "{ a : Int, b : Int } -> Int -> Int");
    assert_eq!(
        plain(body(walk, "hashWith")),
        "case hashWith $value.a of { x -> case $p1 of { n -> x (hashWith $value.b n) } }"
    );
}

/// The members of an instance with no context are ordinary declarations of its module, and
/// what a copy elsewhere names of the module's private values is what the module has to hand
/// over: the declarations its constrained functions and its instances' bindings mention, and
/// no constrained one, since none has a function under its own name.
///
/// Mutation-checked by returning an empty list from `mentioned_by_copies`: the first assertion
/// goes red.
#[test]
fn what_a_copy_names_is_what_the_declaring_module_has_to_hand_over() {
    let source = indoc! {r#"
        module Lib exposing (Eq, same)

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            private a b

        same : Eq a => a -> a -> Bool
        same x y =
          helper (eq x y)

        helper : Bool -> Bool
        helper b =
          b

        private : Int -> Int -> Bool
        private a b =
          True

        unrelated : Int
        unrelated =
          1

        constrained : Eq a => a -> a -> Bool
        constrained x y =
          same x y
    "#};
    let modules = check_package_modules(&[source]);
    let lib = &module_named(&modules, "Lib").ir;

    assert_eq!(
        zelkova_compiler::ir::mentioned_by_copies(lib),
        vec![Name::new("helper"), Name::new("private")]
    );
}

/// A class's derivation is placed in the module that walks a record at it, so what its bindings
/// name of the declaring module's private values is what the module has to hand over too: a
/// `combine` that calls a helper the header does not expose, and a declaration it does not name,
/// which is left out.
///
/// Mutation-checked by leaving the `Module::derivations` bindings out of the bodies
/// `mentioned_by_copies` scans: `helper` is no longer listed, and the assertion goes red. At
/// run time the same line is what keeps a record walk from another module loading (the
/// derivation's copy names `helper`, which the declaring module would not export).
#[test]
fn what_a_derivation_names_is_what_the_declaring_module_has_to_hand_over() {
    let source = indoc! {r#"
        module Lib exposing (Rank)

        class Rank a where
          rank : a -> a -> Bool

          derived rank
            matched = True
            differed _ _ = False
            combine x y =
              helper x y

        instance Rank Int where
          rank a b =
            True

        helper : Bool -> Bool -> Bool
        helper x y =
          x

        unrelated : Int
        unrelated =
          1
    "#};
    let modules = check_package_modules(&[source]);
    let lib = &module_named(&modules, "Lib").ir;

    assert_eq!(
        zelkova_compiler::ir::mentioned_by_copies(lib),
        vec![Name::new("helper")]
    );
}

/// An instance member with no parameters is a parameterless item of its module, and is
/// initialised after what it mentions and before what mentions it. The declaration it
/// mentions comes first in the order canonicalization worked out, and the one that mentions
/// the member too, so the member lands between them.
///
/// Mutation-checked by returning `module.initialisation_order` as items, ignoring the instance
/// members, in `initialisation_items`: the member is last and the assertion goes red.
#[test]
fn an_instance_member_that_takes_no_parameter_is_initialised_between_its_neighbours() {
    let source = indoc! {r#"
        module Defaults exposing (..)

        class Default a where
          def : a

        instance Default Int where
          def =
            base

        base : Int
        base =
          3

        value : Int
        value =
          def
    "#};
    let modules = specialised_package(&[source]);
    let module = &module_named(&modules, "Defaults").ir;

    let items = ir::initialisation_items(module);
    let names: Vec<String> = items
        .iter()
        .map(|item| match item {
            ir::Item::Declaration(index) => module.declarations[*index].name.to_string(),
            ir::Item::InstanceMember { instance, member } => format!(
                "instance {}",
                module.instances[*instance].members[*member].name
            ),
            ir::Item::Specialisation(index) => format!("spec {}", index),
        })
        .collect();
    assert_eq!(names, vec!["base", "instance def", "value"]);
}

/// The initialisation order of a module with no instance member and no specialisation is the
/// order canonicalization gave it, whole.
///
/// Mutation-checked by reordering the sequence `initialisation_items` starts from: the two
/// independent bindings, which are in name order, swap.
#[test]
fn a_module_without_either_keeps_the_order_canonicalization_gave_it() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        b : Int
        b =
          1

        a : Int
        a =
          2

        c : Int
        c =
          b
    "#});

    let names: Vec<String> = ir::initialisation_items(&module)
        .iter()
        .map(|item| match item {
            ir::Item::Declaration(index) => module.declarations[*index].name.to_string(),
            other => panic!("expected only declarations, got {:?}", other),
        })
        .collect();
    let expected: Vec<String> = module
        .initialisation_order
        .iter()
        .map(|name| name.to_string())
        .collect();
    assert_eq!(names, expected);
    assert_eq!(names, vec!["a", "b", "c"]);
}

// ── `let` ─────────────────────────────────────────────────────────────────────

/// The bindings of `f`'s `let`, group by group, as `(name, type)` pairs, beside its body.
fn let_groups_of<'a>(
    declaration: &'a Declaration,
    name: &str,
) -> (Vec<Vec<(&'a str, &'a Type)>>, &'a TypedTerm) {
    match &body(declaration, name).kind {
        TypedTermKind::Let { groups, body } => (
            groups
                .iter()
                .map(|group| {
                    group
                        .iter()
                        .map(|binding| (binding.binder.name.as_str(), &binding.binder.tpe))
                        .collect()
                })
                .collect(),
            body,
        ),
        other => panic!("expected `{}`'s body to be a `let`, got {:?}", name, other),
    }
}

/// A `let` reaches the IR as one group per set of mutually dependent bindings, a group
/// before every group that mentions it, each binding with the type the typer solved.
///
/// Mutation-checked by having `translate_let` put every binding in one group: the
/// groups assertion goes red.
#[test]
fn a_let_reaches_the_ir_as_its_groups_in_dependency_order() {
    let module = ir_of(indoc! {"
        module Test exposing (f)

        f : Int -> Int
        f n =
          let
            b = a
            a = n
          in
          b
    "});

    let (groups, body) = let_groups_of(declaration(&module, "f"), "f");
    assert_eq!(groups, vec![vec![("a", &int())], vec![("b", &int())]]);
    assert_eq!(body.tpe, int());
}

/// A destructuring binding is a hidden binding of the whole value, then one binding per
/// variable, each a `case` of the hidden one marked [`CaseForm::Destructure`], so a
/// backend can tell its failure from a `case` expression's.
///
/// Mutation-checked by marking the generated `case` `CaseForm::Expression` in
/// `translate_let`: the form assertion goes red.
#[test]
fn a_destructuring_let_binds_a_hidden_value_and_one_case_per_variable() {
    let module = ir_of(indoc! {"
        module Test exposing (f)

        f : Int -> Int
        f n =
          let
            (lo, hi) = (n, n)
          in
          hi
    "});
    let f = declaration(&module, "f");

    let (groups, _) = let_groups_of(f, "f");
    let names: Vec<Vec<&str>> = groups
        .iter()
        .map(|group| group.iter().map(|(name, _)| *name).collect())
        .collect();
    match names.as_slice() {
        [hidden, lo, hi] => {
            assert!(
                hidden.len() == 1 && hidden[0].starts_with("$let"),
                "{:?}",
                names
            );
            assert_eq!((lo.as_slice(), hi.as_slice()), (&["lo"][..], &["hi"][..]));
        }
        other => panic!("expected three groups, got {:?}", other),
    }

    let TypedTermKind::Let { groups, .. } = &body(f, "f").kind else {
        panic!("expected a `let`");
    };
    for binding in groups.iter().skip(1).flatten() {
        assert_eq!(binding.binder.tpe, int());
        match &binding.value.kind {
            TypedTermKind::Case { form, .. } => assert_eq!(*form, CaseForm::Destructure),
            other => panic!("expected a destructuring `case`, got {:?}", other),
        }
    }
}

/// A declaration written with fewer parameters than its annotation has arrows has the
/// arity it was written with, and the arrows left over are in the type of its body.
///
/// Mutation-checked by making `canonical::Value::arity` answer the annotation's arrow
/// count: `apply.arity` is 2 and the first assertion goes red.
#[test]
fn a_declaration_written_with_fewer_parameters_than_arrows_has_the_arity_it_was_written_with() {
    let module = ir_of(indoc! {r#"
        module Test exposing (apply)

        swap : Int -> Int -> Int
        swap a b =
          b

        apply : Int -> Int -> Int
        apply a =
          swap a
    "#});

    let apply = declaration(&module, "apply");
    assert_eq!(apply.arity, 1);
    assert_eq!(
        apply
            .body
            .as_ref()
            .map(|body| body.parameters.len())
            .unwrap_or_default(),
        1
    );
}

// ── GEN-6: which calls are self tail calls ───────────────────────────────────

/// `Test`, holding `Nat` and a `keep` and a `pair` that are not the declaration a test is
/// about, then `declarations`.
fn with_nat(declarations: &str) -> String {
    format!(
        "{}\n{}",
        indoc! {r#"
            module Test exposing (..)

            type Nat
              = Zero
              | Succ Nat

            keep : Nat -> Nat
            keep n =
              n

            pair : Nat -> Nat -> Nat
            pair a b =
              a

            infix left 6 (+++) = pair
        "#},
        declarations
    )
}

/// Every application of `term` marked as a self tail call, as [`shown`] writes it, in the
/// order a reader meets them. Reads every kind of node that holds a term.
fn self_tail_calls(term: &TypedTerm) -> Vec<String> {
    fn collect(term: &TypedTerm, into: &mut Vec<String>) {
        match &term.kind {
            TypedTermKind::Apply {
                fun,
                arg,
                self_tail_call,
                ..
            } => {
                if *self_tail_call {
                    into.push(shown(term));
                }
                collect(fun, into);
                collect(arg, into);
            }
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                collect(cond, into);
                collect(true_branch, into);
                collect(false_branch, into);
            }
            TypedTermKind::Let { groups, body } => {
                for binding in groups.iter().flatten() {
                    collect(&binding.value, into);
                }
                collect(body, into);
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                ..
            } => {
                collect(scrutinee, into);
                for (_, branch) in branches {
                    collect(branch, into);
                }
            }
            TypedTermKind::Fun { body, .. } => collect(body, into),
            TypedTermKind::Tuple(tuple) => tuple.iter().for_each(|element| collect(element, into)),
            TypedTermKind::Record(fields) => {
                fields.iter().for_each(|field| collect(&field.value, into))
            }
            TypedTermKind::Update { record, fields } => {
                collect(record, into);
                fields.iter().for_each(|field| collect(&field.value, into));
            }
            TypedTermKind::Access { record, .. } => collect(record, into),
            _ => {}
        }
    }

    let mut into = Vec::new();
    collect(term, &mut into);
    into
}

/// The self tail calls in the body of `name`, a declaration of `with_nat(declarations)`.
fn marked_in(declarations: &str, name: &str) -> Vec<String> {
    let module = ir_of(&with_nat(declarations));
    self_tail_calls(body(declaration(&module, name), name))
}

/// The chapter's own example, annotated so that it checks: the call in the `Succ` branch is
/// in tail position, saturated, and to `count`.
///
/// Mutation-checked by passing the bit `false` to a `case`'s branches in `Walk::term`: the
/// mark is gone.
#[test]
fn the_chapters_count_is_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  count (Succ acc) m
        "},
        "count",
    );

    assert_eq!(marked, vec!["count (Succ acc) m".to_string()]);
}

/// `Succ (count acc m)`, the chapter's example of a call that is not in tail position: the
/// branch's value is the constructor's, and the call is its argument.
///
/// Mutation-checked by seeding the bit `true` for every child in `Walk::term`: the call is
/// marked.
#[test]
fn a_self_call_under_a_constructor_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  Succ (count acc m)
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A self call that is the argument of a call to another declaration is not in tail
/// position, though the call it is an argument of is.
///
/// Mutation-checked by seeding the bit `true` for every child in `Walk::term`.
#[test]
fn a_self_call_as_an_argument_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  keep (count acc m)
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A self call that is an operand is an argument of the operator's function, and not in tail
/// position.
///
/// Mutation-checked by seeding the bit `true` for every child in `Walk::term`.
#[test]
fn a_self_call_as_an_operand_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  count acc m +++ acc
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A self call that is a `case`'s scrutinee is not in tail position, though the `case` is.
///
/// Mutation-checked by seeding the bit `true` for every child in `Walk::term`.
#[test]
fn a_self_call_as_a_scrutinee_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  case count acc m of
                    Zero ->
                      acc

                    Succ k ->
                      k
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A self call that is an `if`'s condition is not in tail position, though the `if` is.
///
/// Mutation-checked by seeding the bit `true` for every child in `Walk::term`.
#[test]
fn a_self_call_as_an_ifs_condition_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            odd : Nat -> Bool
            odd n =
              case n of
                Zero ->
                  False

                Succ m ->
                  if odd m then False else True
        "},
        "odd",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// Both arms of an `if` in tail position are in tail position.
///
/// Mutation-checked twice in `Walk::term`, by passing the bit `false` to the `if`'s first arm
/// and, separately, to its second: one of the two marks is gone each time.
#[test]
fn both_arms_of_an_if_in_tail_position_are_self_tail_calls() {
    let marked = marked_in(
        indoc! {"
            walk : Bool -> Nat -> Nat
            walk flag n =
              case n of
                Zero ->
                  Zero

                Succ m ->
                  if flag then walk False m else walk True m
        "},
        "walk",
    );

    assert_eq!(
        marked,
        vec!["walk False m".to_string(), "walk True m".to_string()]
    );
}

/// Every branch body of a `case` in tail position is in tail position, and the body under a
/// parameter written as a pattern is the declaration's body, so its `case` is in tail
/// position too.
///
/// Mutation-checked by passing the bit `false` to a `case`'s branches in `Walk::term`: every
/// mark is gone.
#[test]
fn every_branch_of_a_case_in_tail_position_is_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            down : (Nat, Nat) -> Nat
            down (a, b) =
              case a of
                Zero ->
                  case b of
                    Zero ->
                      Zero

                    Succ m ->
                      down (Zero, m)

                Succ m ->
                  down (m, b)
        "},
        "down",
    );

    assert_eq!(
        marked,
        vec!["down (Zero, m)".to_string(), "down (m, b)".to_string()]
    );
}

/// The expression after `in` of a `let` in tail position is in tail position, and a
/// binding's value is not.
///
/// Mutation-checked twice in `Walk::term`: passing the bit `false` to the `let`'s body loses
/// the mark, and passing it `true` to a binding's value marks `count acc m` too.
#[test]
fn the_body_of_a_let_in_tail_position_is_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ m ->
                  let
                    unused = count acc m
                  in
                  count (Succ acc) m
        "},
        "count",
    );

    assert_eq!(marked, vec!["count (Succ acc) m".to_string()]);
}

/// A call from inside a `let`-bound function is not a self tail call: the binding's body runs
/// when `go` is applied, in a function of its own, so a jump to the top of `count` from there
/// would leave `go`'s frame for `count`'s. The `let` binding written with a parameter is a
/// `Fun` in the binding's value, which is how the walk reaches a `Fun` today.
///
/// Mutation-checked by setting `declaration` in the scope `Walk::function` walks a binding's
/// body with: `count acc x` is marked.
#[test]
fn a_self_call_inside_a_let_bound_function_is_not_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              let
                go x =
                  count acc x
              in
              go n
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// The body of a function that takes nothing, the one binding of a `let` in tail position, is in
/// tail position where a tail call reaches it: the self call in it is marked, and so is the call
/// that reaches it. A call of it that is an operand is not marked, and neither is a call of
/// another binding of its name.
///
/// Mutation-checked in `tail.rs` by dropping the push onto `jumps` (no call of `go` is marked)
/// and by keeping every `jumps` in `Scope::without` (`go ()` under the pattern `go` is marked).
#[test]
fn a_call_of_a_let_bound_function_that_takes_nothing_is_marked_where_its_body_holds_a_self_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> (() -> Nat) -> Nat -> Nat
            count acc other n =
              let
                go _ =
                  count (Succ acc) other n
              in
              case n of
                Zero ->
                  Succ (go ())

                Succ Zero ->
                  go ()

                _ ->
                  case other of
                    go ->
                      go ()
        "},
        "count",
    );

    assert_eq!(
        marked,
        vec!["count (Succ acc) other n".to_string(), "go ()".to_string()]
    );
}

/// A call of a `let`-bound function whose body holds no self tail call is an ordinary call.
///
/// Mutation-checked by setting `jumped_to` whatever `Walk::term` answers for the function's
/// body: `go ()` is marked.
#[test]
fn a_call_of_a_let_bound_function_with_no_self_call_is_not_marked() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat
            count n =
              let
                go _ =
                  Succ (count n)
              in
              go ()
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A function a `let` binds that calls itself in tail position is marked, whether or not its
/// declaration is. The declaration's own call is marked beside it, and the two are told apart
/// by the head's name.
///
/// Mutation-checked by giving `Walk::function`'s scope no `local`: `go`'s call is not marked.
#[test]
fn a_let_bound_functions_call_to_itself_is_a_self_tail_call() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat -> Nat
            count acc n =
              let
                go a m =
                  case m of
                    Zero ->
                      count a m

                    Succ k ->
                      go (Succ a) k
              in
              case n of
                Zero ->
                  go acc n

                Succ k ->
                  count (go acc k) k
        "},
        "count",
    );

    assert_eq!(
        marked,
        vec![
            "go (Succ a) k".to_string(),
            "count (go acc k) k".to_string()
        ]
    );
}

/// The walk starts again at each function a `let` binds, however deep: each of two nested
/// loops marks its own call, and a call of the outer one from the inner one is a call.
///
/// Mutation-checked by giving the scope of `Walk::function` to the bindings inside it: `outer
/// b` is marked.
#[test]
fn nested_let_bound_functions_each_mark_their_own_calls() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat
            count n =
              let
                outer a =
                  let
                    inner b =
                      case b of
                        Zero ->
                          outer b

                        Succ k ->
                          inner k
                  in
                  outer (inner a)
              in
              outer n
        "},
        "count",
    );

    assert_eq!(
        marked,
        vec!["inner k".to_string(), "outer (inner a)".to_string()]
    );
}

/// A call of the function's name is not marked where the name is bound again, by a parameter
/// or by a pattern, inside a lambda, or where it calls another binding of the `let`.
///
/// Mutation-checked in `tail.rs`: by making `local` `Some` whatever the parameters are (`go k`
/// under the parameter `go` is marked), by keeping `local` in `Scope::without` (`again k`
/// under the pattern `again` is marked). `lambda k` stands in a lambda that is applied, and
/// `odd k` calls another binding.
#[test]
fn a_call_that_is_not_to_the_let_bound_function_is_not_marked() {
    let marked = marked_in(
        indoc! {"
            count : (Nat -> Nat) -> Nat -> Nat
            count f n =
              let
                go go =
                  go n

                again k =
                  case f of
                    again ->
                      again k

                lambda m =
                  (\\k -> lambda k) m

                even k =
                  odd k

                odd k =
                  even k
              in
              go f
        "},
        "count",
    );

    assert_eq!(marked, Vec::<String>::new());
}

/// A function that takes nothing and calls itself in tail position is a loop of its own: the
/// call of it from around it is not a jump, and its call of the declaration is a call.
///
/// Mutation-checked by walking such a binding only as a candidate, without the second walk:
/// `count k` and `go ()` in the body of the `let` are marked too.
#[test]
fn a_function_taking_nothing_that_calls_itself_is_not_jumped_to() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat
            count n =
              let
                go _ =
                  case n of
                    Zero ->
                      go ()

                    Succ k ->
                      count k
              in
              go ()
        "},
        "count",
    );

    assert_eq!(marked, vec!["go ()".to_string()]);
}

/// A function that takes nothing, bound in tail position of a `let`-bound function, is jumped
/// to from it as from a declaration.
///
/// Mutation-checked by walking such a binding with `Walk::function` whatever `local` is: only
/// nothing is marked.
#[test]
fn a_let_bound_function_that_takes_nothing_is_jumped_to_from_a_let_bound_function() {
    let marked = marked_in(
        indoc! {"
            count : Nat -> Nat
            count n =
              let
                go m =
                  let
                    next _ =
                      go (Succ m)
                  in
                  next ()
              in
              go n
        "},
        "count",
    );

    assert_eq!(
        marked,
        vec!["go (Succ m)".to_string(), "next ()".to_string()]
    );
}

/// A call through an operator bound to the enclosing declaration is a saturated call to that
/// declaration, written infix or as `(op) a b`, and is marked in tail position: it is the
/// operator's operands, not the operator's application, that are out of tail position.
///
/// Mutation-checked by seeding the bit `false` at the body in `tail::mark`: both marks are
/// gone. The operator's application is the call and no other node is, so seeding the bit
/// `true` for every child instead (the other mutation) would mark more than one node.
#[test]
fn a_self_call_through_an_operator_is_a_self_tail_call() {
    let operator = indoc! {"
        sumA : Nat -> Nat -> Nat
        sumA a n =
          case n of
            Zero ->
              a

            Succ m ->
              Succ a <+> m

        infix left 5 (<+>) = sumA

        sumB : Nat -> Nat -> Nat
        sumB a n =
          case n of
            Zero ->
              a

            Succ m ->
              (<++>) (Succ a) m

        infix left 5 (<++>) = sumB
    "};

    for name in ["sumA", "sumB"] {
        assert_eq!(
            marked_in(operator, name),
            vec![format!("{name} (Succ a) m")],
            "{name}"
        );
    }
}

/// A saturated call in tail position to a *different* declaration is not marked, even when
/// that declaration calls back: mutual tail recursion carries no guarantee.
///
/// Mutation-checked by making `tail::is_declaration` accept every `TopLevel` name: both
/// calls are marked.
#[test]
fn a_tail_call_to_another_declaration_is_not_a_self_tail_call() {
    let module = ir_of(&with_nat(indoc! {"
        ping : Nat -> Nat
        ping n =
          case n of
            Zero ->
              Zero

            Succ m ->
              pong m

        pong : Nat -> Nat
        pong n =
          case n of
            Zero ->
              Zero

            Succ m ->
              ping m
    "}));

    for name in ["ping", "pong"] {
        assert_eq!(
            self_tail_calls(body(declaration(&module, name), name)),
            Vec::<String>::new(),
            "{}",
            name
        );
    }
}

/// `Main`, with a constrained function that calls itself at its own variable and one that
/// calls itself at `Bool`, a use of each at `Int`, and `down`, which has no constraint.
const SELF_CALLS_AT_TYPES: &str = indoc! {r#"
    module Main exposing (..)

    import Classes exposing (..)

    type Nat
      = Zero
      | Succ Nat

    loop : Eq a => Nat -> a -> Bool
    loop n x =
      case n of
        Zero ->
          eq x x

        Succ m ->
          loop m x

    flip : Eq a => Nat -> a -> Bool
    flip n x =
      case n of
        Zero ->
          eq x x

        Succ m ->
          flip m True

    down : Nat -> Nat
    down n =
      case n of
        Zero ->
          Zero

        Succ m ->
          down m

    useLoop : Bool
    useLoop =
      loop Zero 1

    useFlip : Bool
    useFlip =
      flip (Succ Zero) 1
"#};

/// A constrained declaration as written marks a self call at its own variables and not one at
/// another type: `flip m True` is a call to `flip`, but once specialised it is a call from
/// the copy at `Int` to the copy at `Bool`, a different function.
///
/// Mutation-checked by dropping the comparison of contexts from `tail::is_declaration`:
/// `flip m True` is marked.
#[test]
fn a_constrained_self_call_is_marked_only_at_its_own_variables() {
    let modules = specialised_package(&[SPECIALISED_CLASSES, SELF_CALLS_AT_TYPES]);
    let main = &module_named(&modules, "Main").ir;

    assert_eq!(
        self_tail_calls(body(declaration(main, "loop"), "loop")),
        vec!["loop m x".to_string()]
    );
    assert_eq!(
        self_tail_calls(body(declaration(main, "flip"), "flip")),
        Vec::<String>::new()
    );
}

/// In a specialisation, a self tail call is a call to that same specialisation: `loop` at
/// `Int` calls itself, `flip` at `Int` calls `flip` at `Bool` and is not marked, and `flip` at
/// `Bool` calls itself and is, though the declaration it is a copy of did not mark that call.
///
/// A declaration with no constraint is not copied, and keeps through `specialise` the mark
/// `build` gave it.
///
/// Mutation-checked three times in `specialise.rs`: not working the marks out again for a
/// copy in `read_module` leaves `flip` at `Bool` unmarked; accepting any `Specialised`
/// reference as the copy's own there marks `flip` at `Int`; and rebuilding every `Apply`
/// unmarked in `Reader::application` unmarks `down`.
#[test]
fn a_specialisations_self_tail_call_is_a_call_to_the_same_specialisation() {
    let modules = specialised_package(&[SPECIALISED_CLASSES, SELF_CALLS_AT_TYPES]);
    let main = &module_named(&modules, "Main").ir;

    assert_eq!(
        self_tail_calls(body(declaration(main, "down"), "down")),
        vec!["down m".to_string()]
    );

    let copies: Vec<(String, Vec<String>)> = main
        .specialisations
        .iter()
        .enumerate()
        .map(|(index, specialisation)| {
            let expression = &specialisation
                .declaration
                .body
                .as_ref()
                .expect("a copy has a body")
                .expression;
            let heads: Vec<String> = {
                let mut terms = Vec::new();
                walk(expression, &mut terms);
                terms
                    .into_iter()
                    .filter_map(|term| match &term.kind {
                        TypedTermKind::Apply {
                            self_tail_call: true,
                            ..
                        } => Some(format!(
                            "{} at {}",
                            resolution(reference(head_of(term))),
                            index
                        )),
                        _ => None,
                    })
                    .collect()
            };
            (spec_text(specialisation), heads)
        })
        .collect();

    // `flip` at `Int` does call `flip`, at `Bool`: the copy that is not itself.
    assert!(
        resolutions(
            &main.specialisations[0]
                .declaration
                .body
                .as_ref()
                .expect("a copy has a body")
                .expression
        )
        .contains(&"spec 2".to_string())
    );
    assert_eq!(
        copies,
        vec![
            ("flip [Int]".to_string(), vec![]),
            ("loop [Int]".to_string(), vec!["spec 1 at 1".to_string()]),
            ("flip [Bool]".to_string(), vec!["spec 2 at 2".to_string()]),
        ]
    );
}

/// `LANG-44`: a list literal reaches the IR as applications of `List`'s two constructors,
/// each carrying its place in `List`'s declaration, though `List` exposes neither.
///
/// `[1, 2]` is `Cons 1 (Cons 2 Nil)`: the head of the spine is `Cons`, saturated by its
/// two arguments, its second argument is the next link, and the chain ends in `Nil`.
/// `Nil` is the first case of `List` and takes nothing; `Cons` is the second and takes
/// two.
///
/// Mutation-checked by withholding the opaque declaration in `Module::to_interface` (no
/// `opaque_declarations.insert`): the typer knows no constructor of `List`, `two` has no
/// IR and `declaration` panics.
#[test]
fn a_list_literal_reaches_the_ir_as_lists_constructors() {
    let parsed = parse_source(indoc! {r#"
        module Test exposing ()

        two = [1, 2]
    "#});
    let interfaces = HashMap::from([basics_interface(), char_interface(), list_interface()]);
    let module = check_module(&test_package(), &interfaces, &parsed)
        .unwrap_or_else(|error| panic!("expected the module to check, got {:?}", error))
        .ir;

    let constructor = |term: &TypedTerm| match &reference(head_of(term)).kind {
        ReferenceKind::Constructor(ctor) => ctor.clone(),
        other => panic!("expected a constructor, got {:?}", other),
    };
    fn link(term: &TypedTerm) -> &TypedTerm {
        match &term.kind {
            TypedTermKind::Apply {
                arg, saturation, ..
            } => {
                assert_eq!(*saturation, Saturation::Saturated, "`Cons` takes both");
                arg
            }
            other => panic!("expected an application, got {:?}", other),
        }
    }

    let cons = Constructor {
        union: core_qual("List.List"),
        name: Name::new("Cons"),
        index: 1,
        arity: 2,
    };
    let nil = Constructor {
        union: core_qual("List.List"),
        name: Name::new("Nil"),
        index: 0,
        arity: 0,
    };

    let first = body(declaration(&module, "two"), "two");
    assert_eq!(constructor(first), cons);
    let second = link(first);
    assert_eq!(constructor(second), cons);
    let end = link(second);
    assert_eq!(constructor(end), nil);
}

/// Every [`ApplyForm`] of the applications in `term`, in the order a reader meets them:
/// the node, then what it applies, then its argument.
fn apply_forms(term: &TypedTerm, into: &mut Vec<ApplyForm>) {
    match &term.kind {
        TypedTermKind::Apply { fun, arg, form, .. } => {
            into.push(*form);
            apply_forms(fun, into);
            apply_forms(arg, into);
        }
        TypedTermKind::If {
            cond,
            true_branch,
            false_branch,
        } => {
            apply_forms(cond, into);
            apply_forms(true_branch, into);
            apply_forms(false_branch, into);
        }
        _ => {}
    }
}

/// `ERR-34`: the applications a list literal is built from carry [`ApplyForm::ListElement`]
/// into the IR, and an application the source wrote carries [`ApplyForm::Call`], through
/// `ir::specialise` (which rebuilds every spine, and copies a constrained function into the
/// module that uses it) and through the tail-call pass (which marks the call and nothing
/// else).
///
/// `pair x = [x, x]` is four applications, all of them the literal's, in the declaration and
/// in its copy at `Int`; `use = pair 1` is one the source wrote; and in `loop`, which is
/// `if True then [n] else loop n`, the self call is marked a tail call and is still a
/// `Call`, while the literal's two applications are not marked and are still elements'.
///
/// Mutation-checked twice: building the rebuilt spine in `Reader::application`
/// (`ir/specialise.rs`) with `ApplyForm::Call` turns the literal assertions red; and making
/// the `Apply` arm of the tail-call pass in `ir/tail.rs` assign `*form = ApplyForm::Call`
/// beside `*self_tail_call = marked` turns them red as well. The terms `ir/walk.rs` places
/// for a derivation copy `form` too, but no literal the source wrote reaches them, so nothing
/// here reads that.
#[test]
fn a_list_literals_applications_keep_their_form_through_specialisation_and_the_tail_pass() {
    const LISTS: &str = indoc! {r#"
        module Lists exposing (..)

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

        pair : Eq a => a -> List a
        pair x =
          [x, x]

        loop : Int -> List Int
        loop n =
          if True then [n] else loop n
    "#};
    const MAIN: &str = indoc! {r#"
        module Main exposing (..)

        import Lists exposing (..)

        use : List Int
        use =
          pair 1
    "#};

    let sources = [LISTS, MAIN];
    let modules: Vec<_> = sources.iter().map(|source| parse_source(source)).collect();
    let package = test_package();
    let module_files = HashMap::new();
    let walker = ModuleWalker::new(&modules, &module_files, &package).expect("no import cycle");
    let mut interfaces = HashMap::from([basics_interface(), char_interface(), list_interface()]);
    let mut checked: Vec<_> = walker
        .check_in_order(
            &package,
            &mut interfaces,
            &module_files,
            check_module_recovering,
        )
        .into_iter()
        .map(|outcome| match outcome {
            zelkova_compiler::dependencies::Outcome::Module(module, errors) => {
                assert!(errors.is_empty(), "{:?}", errors);
                module
            }
            other => panic!("a module did not check: {:?}", other),
        })
        .collect();
    specialise_all(&mut checked).unwrap_or_else(|errors| {
        panic!(
            "expected the build to specialise, got {:?}",
            errors
                .iter()
                .map(|module| &module.errors)
                .collect::<Vec<_>>()
        )
    });

    let forms_of = |declaration: &Declaration, name: &str| {
        let mut forms = Vec::new();
        apply_forms(body(declaration, name), &mut forms);
        forms
    };

    let lists = module_named(&checked, "Lists");
    assert_eq!(
        forms_of(declaration(&lists.ir, "pair"), "pair"),
        vec![ApplyForm::ListElement; 4],
        "the literal is two elements, and each is two applications"
    );

    let main = module_named(&checked, "Main");
    assert_eq!(
        forms_of(declaration(&main.ir, "use"), "use"),
        vec![ApplyForm::Call],
        "`pair 1` is an application the source wrote"
    );
    let [copy] = main.ir.specialisations.as_slice() else {
        panic!(
            "expected one specialisation, got {}",
            main.ir.specialisations.len()
        );
    };
    assert_eq!(
        forms_of(&copy.declaration, "pair"),
        vec![ApplyForm::ListElement; 4],
        "the copy at `Int` is still a literal"
    );

    // `if True then [n] else loop n`: the condition, the literal, the self call.
    let loop_ = declaration(&lists.ir, "loop");
    let mut forms = Vec::new();
    apply_forms(body(loop_, "loop"), &mut forms);
    assert_eq!(
        forms,
        vec![
            ApplyForm::ListElement,
            ApplyForm::ListElement,
            ApplyForm::Call
        ]
    );
    let TypedTermKind::If { false_branch, .. } = &body(loop_, "loop").kind else {
        panic!("expected an `if`");
    };
    assert!(
        matches!(
            &false_branch.kind,
            TypedTermKind::Apply {
                self_tail_call: true,
                form: ApplyForm::Call,
                ..
            }
        ),
        "the self call is marked and is still a call: {:?}",
        false_branch.kind
    );
}

/// `LANG-45`: a `case` over a list lowers to the tree a `case` over any two-constructor
/// union does, though `List` exposes neither constructor. `[]` is a test for `Nil`, the first
/// case of `List`, and `first :: rest` a test for `Cons`, the second, whose leaf binds the
/// element at the constructor's first argument and the rest at its second, each at its solved
/// type; the `default` after the last test is the `Fail` leaf.
///
/// Mutation-checked by building `cons_pattern`'s arguments as `vec![rest, first]`: `first` is
/// then a list, the module no longer type checks and the test goes red at `check_module`.
/// Reading `interface.unions` in place of `declared_unions()` in the typer's `Translation::of`
/// leaves `lastOr` unchecked, and `declaration` panics.
#[test]
fn a_case_over_a_list_lowers_to_tests_of_nil_and_cons() {
    let parsed = parse_source(indoc! {r#"
        module Test exposing (lastOr)

        lastOr : Int -> List Int -> Int
        lastOr d xs =
          case xs of
            [] ->
              d

            first :: rest ->
              lastOr first rest
    "#});
    let interfaces = HashMap::from([basics_interface(), char_interface(), list_interface()]);
    let module = check_module(&test_package(), &interfaces, &parsed)
        .unwrap_or_else(|error| panic!("expected the module to check, got {:?}", error))
        .ir;

    let (tree, bodies) = case_tree(declaration(&module, "lastOr"), "lastOr");

    let list_constructor = |name: &str, index: usize, arity: usize| {
        Outcome::Constructor(Constructor {
            union: core_qual("List.List"),
            name: Name::new(name),
            index,
            arity,
        })
    };
    let list_of_int = Type::Adt(core_qual("List.List"), vec![int()]);
    assert_eq!(
        tree,
        test_root(
            list_constructor("Nil", 0, 0),
            leaf(vec![], bodies[0]),
            test_root(
                list_constructor("Cons", 1, 2),
                leaf(
                    vec![
                        binding(
                            "first",
                            Occurrence::Root.field(Step::ConstructorArgument(0)),
                            int()
                        ),
                        binding(
                            "rest",
                            Occurrence::Root.field(Step::ConstructorArgument(1)),
                            list_of_int
                        ),
                    ],
                    bodies[1],
                ),
                fail("lastOr"),
            ),
        )
    );
}

// ── LANG-87: a derivation binding with a parameter the walk does not supply ──

/// A member at `hashWith : a -> Int -> Int` has `R = Int -> Int`: the generated member takes
/// the `Int` as `$p1` after the value it walks, and the walk's answers are applied to it
/// where the walk ends. `atConstructor p n = n` is given `$p1` for `n` where it is the last
/// answer, and is a function of its own where `combine` is handed it as a value.
///
/// Mutation-checked by generating no parameter beyond the walk's in `Generated::member`
/// (an empty `extra`): the member has arity 1, the text has no `$p1` and the typer rejects
/// the member, so `derived_member`'s assertion on `unchecked` goes red; and by never making
/// the answer `combine` is handed a function of its own (`missing` as 0 in
/// `Generated::value_of`): `n` is then unbound in the first branch and the member is
/// rejected the same way.
#[test]
fn a_member_whose_answer_is_a_function_takes_the_parameters_of_its_arrows() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        class HashWith a where
          hashWith : a -> Int -> Int

          derived hashWith
            atConstructor p n =
              n

            combine x y =
              x

        instance HashWith Int where
          hashWith a n =
            n

        type Shape
          = One Int
          | Zero

        instance HashWith Shape where
          derived
    "#});
    let member = derived_member(&module, 1);

    assert_eq!(member.arity, 2);
    assert_eq!(
        plain(body(member, "hashWith")),
        "case $value of { \
         (One $a1) -> case (let { lambda extra = case Position 0 of { p -> case extra of { n -> n } } } \
         in lambda) of { x -> x $p1 }; \
         Zero -> case Position 1 of { p -> case $p1 of { n -> n } } }"
    );
}

/// A binding written without the parameters `R`'s arrows would allow is placed as before, for
/// an `R` that is a function: `atConstructor p = step` and `combine x y = y` are handed the
/// member's `$p1` where the walk ends and no more, so the member holds no `let`.
///
/// Mutation-checked by eta-expanding a placed answer to one more parameter than its binding
/// is written with (`missing` as `(binding.arity() + 1).saturating_sub(arguments.len())` in
/// `Generated::value_of`): `combine` is then handed a `let`-bound function and the test goes
/// red on the `let`.
#[test]
fn a_point_free_binding_for_a_function_answer_is_placed_without_a_let() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        step : Int -> Int
        step n =
          n

        class HashWith a where
          hashWith : a -> Int -> Int

          derived hashWith
            atConstructor p =
              step

            combine x y =
              y

        instance HashWith Int where
          hashWith a n =
            n

        type Pair
          = Pair Int Int
          | Nil

        instance HashWith Pair where
          derived
    "#});
    let member = derived_member(&module, 1);

    assert_eq!(member.arity, 2);
    let text = plain(body(member, "hashWith"));
    assert!(!text.contains("let"), "got {}", text);
    assert_eq!(
        text,
        "case $value of { \
         (Pair $a1 $a2) -> case (case Position 0 of { p -> step }) of { \
         x -> (case hashWith $a1 of { x -> hashWith $a2 }) $p1 }; \
         Nil -> case Position 1 of { p -> step $p1 } }"
    );
}

/// Every role takes the extra parameter when it is written with one, over two values as over
/// one: `matched n`, `differed i j n` and `combine x y n` are each handed the member's `$p1`
/// where the walk ends, and `combine`'s `x` and `y` are `R`s, so the rest of the walk is a
/// function of its own where `combine` names it.
///
/// Mutation-checked by placing `combine` without the extras in `Generated::fold` (an empty
/// vector for the outermost `place_combine`): the third parameter is never bound and the
/// member does not type check. And by giving every `extra` the same name in
/// `Generated::lambda` (`Name::new("extra")` for `self.fresh(..)`): the member still type
/// checks, and the check that the two nested functions bind different names goes red.
#[test]
fn every_role_takes_the_parameters_the_answer_has_arrows() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        class Score a where
          score : a -> a -> Int -> Int

          derived score
            matched n =
              n

            differed i j n =
              n

            combine x y n =
              x (y n)

        instance Score Int where
          score a b n =
            n

        type Pair
          = Pair Int Int
          | Nil

        instance Score Pair where
          derived
    "#});
    let member = derived_member(&module, 1);

    assert_eq!(member.arity, 3);

    // `plain` cannot show which binder an `extra` refers to; the serials can, so the two
    // nested functions' binders must be different names.
    let unstripped = shown(body(member, "score"));
    let binders: Vec<&str> = unstripped
        .split_whitespace()
        .zip(unstripped.split_whitespace().skip(1))
        .filter(|(name, next)| name.ends_with("extra") && *next == "=")
        .map(|(name, _)| name)
        .collect();
    assert_eq!(binders.len(), 2, "got {}", unstripped);
    assert_ne!(binders[0], binders[1], "got {}", unstripped);

    assert_eq!(
        plain(body(member, "score")),
        "case $left of { \
         (Pair $a1 $a2) -> case $right of { \
         (Pair $b1 $b2) -> case score $a1 $b1 of { x -> case $p1 of { n -> \
         x ((let { lambda extra = case score $a2 $b2 of { x -> case extra of { n -> \
         x ((let { lambda extra = case extra of { n -> n } } in lambda) n) } } } in lambda) n) } }; \
         Nil -> case Position 0 of { i -> case Position 1 of { j -> case $p1 of { n -> n } } } }; \
         Nil -> case $right of { \
         Nil -> case $p1 of { n -> n }; \
         (Pair _ _) -> case Position 1 of { i -> case Position 0 of { j -> case $p1 of { n -> n } } } } }"
    );
}

// ── LANG-34: what a lambda is ─────────────────────────────────────────────────

/// A lambda is a `Fun` in the body, one per parameter, and never one of the declaration's own
/// parameters, whose number is what the source wrote before the `=`. One written as a pattern
/// is a match on `$0`, whichever parameter it is.
///
/// Mutation-checked by peeling every leading `Fun` off a declaration in `ir::build`, with no
/// regard to its arity: `keepFirst` loses the lambda.
#[test]
fn a_lambda_is_a_function_in_the_body() {
    let module = ir_of(indoc! {r#"
        module Test exposing (..)

        keepFirst : Int -> Int -> Int -> Int
        keepFirst a =
          \b (c) -> a

        second : (Int, Int) -> Int
        second =
          \(_, b) -> b
    "#});

    let keep_first = declaration(&module, "keepFirst");
    assert_eq!(keep_first.arity, 1);
    assert_eq!(shown(body(keep_first, "keepFirst")), "fun b -> fun c -> a");

    let second = declaration(&module, "second");
    assert_eq!(second.arity, 0);
    assert_eq!(
        shown(body(second, "second")),
        "fun $0 -> case $0 of { (_, b) -> b }"
    );
}

/// A member and a constrained function used in a lambda are resolved as anywhere else, inside
/// a declaration that is itself copied as in one that is not.
///
/// Mutation-checked by making the `Fun` arm of `ir::specialise`'s reader read nothing: the
/// uses in the lambdas stay as they were written.
#[test]
fn a_class_is_resolved_inside_a_lambda() {
    let main = indoc! {r#"
        module Main exposing (..)

        import Classes exposing (..)

        member : Int -> Bool
        member =
          \n -> eq n 1

        differs : Eq a => a -> a -> Bool
        differs x =
          \y -> same x y

        use : Bool
        use =
          differs True False
    "#};
    let modules = specialised_package(&[SPECIALISED_CLASSES, main]);
    let main = module_named(&modules, "Main");

    assert_eq!(
        resolutions(body(declaration(&main.ir, "member"), "member")),
        vec!["Eq@Int.eq of Classes".to_string()]
    );
    assert_eq!(
        specs(&modules, "Main"),
        vec!["differs [Bool]".to_string(), "same [Bool]".to_string()]
    );
    let differs = &main.ir.specialisations[0].declaration;
    assert_eq!(
        resolutions(body(differs, "differs")),
        vec!["spec 1".to_string()]
    );
}

// ── A binding that depends on itself through an instance ─────────────────────

/// The message of each [`ir::SpecialiseError`] specialising `sources` reports, with the name
/// of the module whose file it points into and the text each of its labels is on, the
/// primary one first. `sources[n]` is the file of the module named by the returned name.
fn cycle_errors(sources: &[&str]) -> Vec<(String, String, Vec<String>)> {
    use zelkova_compiler::PhaseError;

    let mut modules = check_package_modules(sources);
    let Err(failures) = specialise_all(&mut modules) else {
        panic!("expected a cycle to be reported");
    };

    // Nothing was changed.
    assert!(
        modules
            .iter()
            .all(|module| module.ir.specialisations.is_empty())
    );

    failures
        .iter()
        .flat_map(|failure| {
            let module = failure.module.name().as_str().to_string();
            let source = sources
                .iter()
                .find(|source| source.contains(&format!("module {} ", module)))
                .expect("the module is one of the sources");
            failure.errors.iter().map(move |error| {
                assert!(
                    matches!(error, ir::SpecialiseError::SelfDependency { .. }),
                    "{:?}",
                    error
                );
                let mut labels = error.labels();
                labels.sort_by_key(|label| !label.primary);
                let text = labels
                    .iter()
                    .map(|label| {
                        source[label.span.to_range()]
                            .lines()
                            .next()
                            .unwrap_or_default()
                            .to_string()
                    })
                    .collect();
                (module.clone(), error.message(), text)
            })
        })
        .collect()
}

fn cycle_messages(sources: &[&str]) -> Vec<String> {
    cycle_errors(sources)
        .into_iter()
        .map(|(_, message, _)| message)
        .collect()
}

/// The chapter's example: `other` mentions `pick`, which is `Pick Int`'s,
/// which is `other`. The error names both as written and has a caret on each binding.
///
/// Mutation-checked by removing the call of `World::cycles` in `specialise`, which this and
/// every test below that expects an error fails without.
#[test]
fn a_cycle_through_an_instance_binding_is_reported() {
    let source = indoc! {r#"
        module Example exposing ()

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            other

        other : Int
        other =
          pick
    "#};

    assert_eq!(
        cycle_errors(&[source]),
        vec![(
            "Example".to_string(),
            "`other` needs its own value before it has one: `other` and `pick` of the instance `Pick Int` depend on each other".to_string(),
            vec!["other : Int".to_string(), "pick =".to_string()],
        )]
    );
}

/// An instance's binding that mentions its own member at its own type is a cycle of one.
#[test]
fn a_member_that_mentions_itself_is_reported() {
    let source = indoc! {r#"
        module Example exposing ()

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            pick
    "#};

    assert_eq!(
        cycle_errors(&[source]),
        vec![(
            "Example".to_string(),
            "`pick` of the instance `Pick Int` is a parameterless binding whose value depends on itself".to_string(),
            vec!["pick =".to_string()],
        )]
    );
}

/// Two instances of one class, and two classes, each in a cycle with the other; a function
/// on the way is named as one.
#[test]
fn a_cycle_through_two_instances_is_reported() {
    let two_instances = indoc! {r#"
        module Example exposing ()

        type Colour
          = Red

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            fromColour pick

        instance Pick Colour where
          pick =
            fromInt pick

        fromColour : Colour -> Int
        fromColour c =
          1

        fromInt : Int -> Colour
        fromInt n =
          Red
    "#};
    assert_eq!(
        cycle_messages(&[two_instances]),
        vec![
            "`pick` of the instance `Pick Colour` needs its own value before it has one: `pick` of the instance `Pick Colour` and `pick` of the instance `Pick Int` depend on each other"
        ]
    );

    let two_classes = indoc! {r#"
        module Example exposing ()

        class Pick a where
          pick : a

        class Take a where
          take : a

        instance Pick Int where
          pick =
            through 1

        instance Take Int where
          take =
            pick

        through : Int -> Int
        through n =
          take
    "#};
    assert_eq!(
        cycle_messages(&[two_classes]),
        vec![
            "`pick` of the instance `Pick Int` needs its own value before it has one: `pick` of the instance `Pick Int`, `take` of the instance `Take Int` and the function `through` depend on each other"
        ]
    );
}

/// A constrained binding is read at the type it is used at, so the cycle runs through its
/// copy, and through the member of an instance with a context.
#[test]
fn a_cycle_through_a_specialisation_is_reported() {
    let constrained = indoc! {r#"
        module Example exposing ()

        class Pick a where
          pick : a

        again : Pick a => a
        again =
          pick

        instance Pick Int where
          pick =
            again
    "#};
    assert_eq!(
        cycle_messages(&[constrained]),
        vec![
            "`again` needs its own value before it has one: `again` and `pick` of the instance `Pick Int` depend on each other"
        ]
    );

    let context = indoc! {r#"
        module Example exposing ()

        type Box a
          = Box a

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            1

        instance Pick a => Pick (Box a) where
          pick =
            pick

        use : Box Int
        use =
          pick
    "#};
    assert_eq!(
        cycle_messages(&[context]),
        vec![
            "`pick` of the instance `Pick (Box a)` is a parameterless binding whose value depends on itself"
        ]
    );
}

/// A derived instance's member holds the derivation's bindings, so what they mention is what
/// it mentions.
#[test]
fn a_cycle_through_a_derived_instance_is_reported() {
    let source = indoc! {r#"
        module Example exposing ()

        type Colour
          = Red

        class Same a where
          same : a -> a -> Bool

          derived same
            matched = answer
            differed _ _ = False
            combine x y =
              y

        instance Same Colour where
          derived

        answer : Bool
        answer =
          same Red Red
    "#};

    assert_eq!(
        cycle_errors(&[source]),
        vec![(
            "Example".to_string(),
            "`answer` needs its own value before it has one: `answer` and the function `same` of the instance `Same Colour` depend on each other".to_string(),
            vec!["answer : Bool".to_string(), "derived".to_string()],
        )]
    );
}

/// A cycle made of copies of another module's code is reported on that module's file, once,
/// however many modules make the copies.
///
/// Mutation-checked by dropping the `repeated` guard in `World::cycles`: two errors.
#[test]
fn a_cycle_of_copies_is_reported_once_on_the_module_that_wrote_them() {
    let classes = indoc! {r#"
        module Classes exposing (..)

        type Box a
          = Box a

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            1

        again : Pick a => a
        again =
          pick

        instance Pick a => Pick (Box a) where
          pick =
            again
    "#};
    let one = indoc! {r#"
        module One exposing (..)

        import Classes exposing (..)

        use : Box Int
        use =
          again
    "#};
    let two = one.replace("module One ", "module Two ");

    let errors = cycle_errors(&[classes, one, &two]);
    assert_eq!(
        errors,
        vec![(
            "Classes".to_string(),
            "`again` needs its own value before it has one: `again` and `pick` of the instance `Pick (Box a)` depend on each other".to_string(),
            vec!["again : Pick a => a".to_string(), "pick =".to_string()],
        )]
    );
}

/// A cycle that an instance closes through another module's function is reported on the
/// instance's module, once for each module that closes one, even when the instances are
/// written alike. A note says where the function is.
///
/// Mutation-checked by reporting it on the first member's module: both land on `Lib`, and
/// comparing only what the members are called then drops one. And by removing the note.
#[test]
fn a_cycle_closed_by_an_instance_is_reported_on_the_instances_module() {
    use zelkova_compiler::PhaseError;

    let lib = indoc! {r#"
        module Lib exposing (..)

        class Pick a where
          pick : a -> Int

        helper : Pick a => a -> Int
        helper =
          pick
    "#};
    let one = indoc! {r#"
        module One exposing (..)

        import Lib exposing (..)

        type Colour = Red

        instance Pick Colour where
          pick c =
            helper c
    "#};
    let two = one.replace("module One ", "module Two ");
    let sources = [lib, one, &two];

    let message = "`helper` needs its own value before it has one: `helper` and the function `pick` of the instance `Pick Colour` depend on each other";
    assert_eq!(
        cycle_errors(&sources),
        ["One", "Two"].map(|module| (
            module.to_string(),
            message.to_string(),
            vec!["pick c =".to_string()]
        ))
    );

    let mut modules = check_package_modules(&sources);
    let failures = specialise_all(&mut modules).expect_err("two cycles");
    assert_eq!(
        failures[0].errors[0].notes(),
        vec![
            "`helper` is written in `Lib`".to_string(),
            "while compiling `One`".to_string()
        ]
    );
}

/// Two copies of one binding in a cycle are one name in the message and one label.
///
/// Mutation-checked by labelling every member.
#[test]
fn a_cycle_of_two_copies_of_one_binding_has_one_label() {
    let source = indoc! {r#"
        module Test exposing (..)

        type Pr a b
          = Pr a b

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            1

        instance Pick Bool where
          pick =
            True

        swap : Pr b a -> Pr a b
        swap pair =
          case pair of
            Pr x y ->
              Pr y x

        instance (Pick a, Pick b) => Pick (Pr a b) where
          pick =
            swap pick

        use : Pr Int Bool
        use =
          pick
    "#};
    let errors = cycle_errors(&[source]);
    assert_eq!(errors.len(), 1, "{errors:?}");
    assert_eq!(errors[0].2, vec!["pick =".to_string()]);
}

/// Each cycle of a build is its own error.
#[test]
fn each_cycle_is_one_error() {
    let source = indoc! {r#"
        module Example exposing ()

        class Pick a where
          pick : a

        class Take a where
          take : a

        instance Pick Int where
          pick =
            pick

        instance Take Int where
          take =
            take
    "#};

    let messages = cycle_messages(&[source]);
    assert_eq!(messages.len(), 2, "{:?}", messages);
    assert_eq!(messages, cycle_messages(&[source]));
}

/// A cycle of functions alone is recursion, an instance's members included, and a binding
/// with no parameters that mentions a function which never reaches it back is no cycle.
///
/// Mutation-checked by dropping the filter in `World::cycles` that asks a component for a
/// parameterless item: the functions are reported.
#[test]
fn a_cycle_of_functions_alone_is_accepted() {
    let source = indoc! {r#"
        module Example exposing ()

        type Nat
          = Zero
          | Succ Nat

        class Even a where
          even : a -> Bool

        instance Even Nat where
          even n =
            case n of
              Zero ->
                True

              Succ m ->
                odd m

        odd : Nat -> Bool
        odd n =
          case n of
            Zero ->
              False

            Succ m ->
              even m

        class Pick a where
          pick : a

        instance Pick Int where
          pick =
            first 1

        first : Int -> Int
        first n =
          second n

        second : Int -> Int
        second n =
          first n

        start : Int
        start =
          pick
    "#};

    specialised_package(&[source]);
}

// ── Self tail calls in an instance's member ───────────────────────────────────

/// The self tail calls of each specialisation of `module`, under what the copy is of and at.
fn marks_of_copies(module: &ir::Module) -> Vec<(String, Vec<String>)> {
    module
        .specialisations
        .iter()
        .map(|specialisation| {
            let body = body(&specialisation.declaration, "a specialisation");
            (spec_text(specialisation), self_tail_calls(body))
        })
        .collect()
}

/// The self tail calls of the member `name` of the instance of `class` for `head`.
fn marks_of_member(module: &ir::Module, class: &str, head: &str, name: &str) -> Vec<String> {
    let instance = module
        .instances
        .iter()
        .find(|instance| {
            instance.class.unqualified_name() == Name::new(class)
                && matches!(
                    &instance.head_name,
                    zelkova_compiler::canonical::HeadName::Type(name)
                        if name.unqualified_name() == Name::new(head)
                )
        })
        .unwrap_or_else(|| panic!("no instance of `{class}` for `{head}`"));
    let member = instance
        .members
        .iter()
        .find(|member| member.name == Name::new(name))
        .unwrap_or_else(|| panic!("no member `{name}`"));

    self_tail_calls(body(member, name))
}

/// A class of two members, an instance with no context, one with one and one with two.
const MEMBERS_THAT_RECURSE: &str = indoc! {r#"
    module Recursing exposing (..)

    class Same a where
      same : a -> a -> Bool
      other : a -> a -> Bool

    type Nat
      = Zero
      | Succ Nat

    type Chain a
      = End
      | Link a (Chain a)

    type Pair a b
      = Pair a b

    keep : Bool -> Bool
    keep verdict =
      verdict

    instance Same Int where
      same a b =
        True

      other a b =
        True

    instance Same Nat where
      same a b =
        case a of
          Zero ->
            other a b

          Succ Zero ->
            same 1 2

          Succ (Succ Zero) ->
            keep (same a b)

          Succ x ->
            case same x b of
              True ->
                let
                  y = x
                in
                same y b

              False ->
                if same x x then same b x else same x b

      other a b =
        case a of
          Zero ->
            same a b

          Succ x ->
            other x b

    instance Same a => Same (Chain a) where
      same left right =
        case (left, right) of
          (Link x End, Link y End) ->
            same x y

          (Link _ xs, Link _ ys) ->
            same xs ys

          _ ->
            other left right

      other left right =
        True

    instance (Same a, Same b) => Same (Pair a b) where
      same p q =
        case p of
          Pair x y ->
            same (Pair y x) (Pair y x)

      other p q =
        True
"#};

/// A member of an instance with no context marks the calls resolved to that very binding:
/// in a `case` branch, an arm of an `if` and the body of a `let`. A call to the other member
/// of the instance, to the same member of another instance, one that is an argument, a
/// scrutinee or a condition, and each of those the other way round, is not marked.
///
/// Mutation-checked twice in `specialise.rs`: deleting the `mark_self_calls` call for a
/// member loses every mark, and `mark_self_calls` accepting any `InstanceMember` also marks
/// `same 1 2`, `other a b` and `other`'s `same a b`.
#[test]
fn an_instance_members_call_to_itself_is_a_self_tail_call() {
    let modules = specialised_package(&[MEMBERS_THAT_RECURSE]);
    let module = &module_named(&modules, "Recursing").ir;

    assert_eq!(
        marks_of_member(module, "Same", "Nat", "same"),
        vec![
            "same y b".to_string(),
            "same b x".to_string(),
            "same x b".to_string(),
        ]
    );
    assert_eq!(
        marks_of_member(module, "Same", "Nat", "other"),
        vec!["other x b".to_string()]
    );
}

/// A copy of a member of an instance with a context marks the calls resolved to that very
/// copy. The call at the element's type, another instance, is not marked; nor is the call to
/// the instance's other member; nor `same` at `Pair b a` from the `Pair a b` copy, where the
/// two are two copies. Where `a` and `b` are one type they are one copy, and it is marked.
///
/// Mutation-checked twice in `specialise.rs`: marking only the copies of a
/// `Subject::Declaration` loses `same xs ys` and the call of the `[Int, Int]` copy, and
/// accepting any `Specialised` reference also marks the two calls between the `Pair` copies.
#[test]
fn a_member_copys_call_to_itself_is_a_self_tail_call() {
    let uses = indoc! {r#"
        module Main exposing (..)

        import Recursing exposing (..)

        chains : Chain Nat -> Bool
        chains c =
          same c c

        nested : Chain (Chain Int) -> Bool
        nested c =
          same c c

        mixed : Pair Int Nat -> Bool
        mixed p =
          same p p

        alike : Pair Int Int -> Bool
        alike p =
          same p p
    "#};
    let modules = specialised_package(&[MEMBERS_THAT_RECURSE, uses]);
    let main = &module_named(&modules, "Main").ir;

    // `other`'s copies, which the last branch of `Chain`'s `same` asks for, hold no call.
    let mut marks = marks_of_copies(main);
    assert!(
        marks
            .iter()
            .all(|(of, marks)| of.contains(".same ") || marks.is_empty())
    );
    marks.retain(|(of, _)| of.contains(".same "));
    marks.sort();
    let chain = |of: &str, calls: &[&str]| {
        (
            format!("Same@Chain.same [{of}]"),
            calls.iter().map(|call| call.to_string()).collect(),
        )
    };
    let pair = |at: &str, calls: &[&str]| {
        (
            format!("Same@Pair.same [{at}]"),
            calls.iter().map(|call| call.to_string()).collect(),
        )
    };
    let mut expected: Vec<(String, Vec<String>)> = vec![
        chain("Nat", &["same xs ys"]),
        // At `Chain (Chain Int)`, the element's `same` is the copy at `Int`, another one.
        chain("Chain Int", &["same xs ys"]),
        chain("Int", &["same xs ys"]),
        pair("Int, Nat", &[]),
        pair("Nat, Int", &[]),
        pair("Int, Int", &["same (Pair y x) (Pair y x)"]),
    ];
    expected.sort();

    assert_eq!(marks, expected);
}

/// A derived member whose `combine` ends in the rest of the walk in two branches still calls
/// itself in tail position through its last argument: the calls that reach the rest are marked, and
/// so is the call to itself at the end of it, which is written in each branch.
///
/// Mutation-checked by dropping the push onto `jumps` in `tail.rs`: no call is marked, since
/// every one of them is in a function a `let` binds or reaches one.
#[test]
fn a_derived_member_that_names_the_rest_twice_still_calls_itself_in_tail_position() {
    let source = indoc! {r#"
        module Derived exposing (..)

        class Check a where
          check : a -> Bool

          derived check
            atConstructor p =
              True

            combine x y =
              case x of
                True ->
                  y

                False ->
                  y

        instance Check Int where
          check n =
            True

        type Chain
          = End
          | Link Int Int Chain

        instance Check Chain where
          derived
    "#};
    let modules = specialised_package(&[source]);
    let module = &module_named(&modules, "Derived").ir;

    let marks: Vec<String> = marks_of_member(module, "Check", "Chain", "check")
        .iter()
        .map(|mark| mark.split('$').next_back().unwrap_or(mark).to_owned())
        .collect();
    assert_eq!(
        marks,
        vec!["a3", "a3", "rest ()", "rest ()", "rest ()", "rest ()"]
    );
}

/// A derived member recurses where `combine` answers with the rest of the walk: a walk of
/// one value ends at the last argument's own answer. It is marked in an instance with no
/// context and in a copy of one with a context. The walk of a record calls the member at the
/// types of its fields, none of them its own, and is not marked.
///
/// Mutation-checked by deleting the `mark_self_calls` call for a member in `specialise.rs`
/// (the `IntChain` mark goes), and by marking only the copies of a `Subject::Declaration`
/// (the `Chain` one does). `mark_self_calls` accepting any `Specialised` reference marks the
/// record walk's call to the walk of its inner record.
#[test]
fn a_derived_members_call_to_itself_is_a_self_tail_call() {
    let source = indoc! {r#"
        module Derived exposing (..)

        class Check a where
          check : a -> Bool

          derived check
            atConstructor p =
              True

            combine x y =
              case x of
                True ->
                  y

                False ->
                  False

        instance Check Int where
          check n =
            True

        type IntChain
          = IntEnd
          | IntLink Int IntChain

        type Chain a
          = End
          | Link a (Chain a)

        instance Check IntChain where
          derived

        instance Check (Chain a) where
          derived

        useChain : Chain Int -> Bool
        useChain c =
          check c

        useRecord : { a : Int, b : { c : Int } } -> Bool
        useRecord r =
          check r
    "#};
    let modules = specialised_package(&[source]);
    let module = &module_named(&modules, "Derived").ir;

    let own = marks_of_member(module, "Check", "IntChain", "check");
    assert_eq!(own.len(), 1, "{own:?}");
    assert!(own[0].starts_with("check $"), "{own:?}");

    let copies = marks_of_copies(module);
    let marks = |prefix: &str| -> Vec<Vec<String>> {
        copies
            .iter()
            .filter(|(of, _)| of.starts_with(prefix))
            .map(|(_, marks)| marks.clone())
            .collect()
    };
    let chain = marks("Check@Chain.check");
    assert!(
        matches!(chain.as_slice(), [only] if only.len() == 1 && only[0].starts_with("check $")),
        "{copies:?}"
    );
    assert_eq!(
        marks("Check@record.check"),
        vec![Vec::<String>::new(); 2],
        "{copies:?}"
    );
}

// ── BUG-63: what a derivation placed in another module names ──

/// A derived instance in another module than its class's holds the class's derivation, and
/// a declaration of the class's module that it names is an import there, at that
/// declaration's arity. The deriving module's own `plus`, of one parameter, is not what
/// the reference or its call is read against.
///
/// Mutation-checked in `typer::canonical_expr_to_term`'s translation: with the
/// `VarTopLevel` arm answering `TopLevel` whatever the name, the kind assertion fails; with
/// `callee_arity` reading this module's arities alone, the saturation one does.
#[test]
fn a_derivation_placed_in_another_module_names_an_import() {
    let class_module = checked_of(indoc! {r#"
        module Cls exposing (Rank, plus)

        plus : Int -> Int -> Int
        plus a b =
          a

        class Rank a where
          rank : a -> Int

          derived rank
            atConstructor p = plus 5 1
            combine a b = a
    "#});
    let interfaces = HashMap::from([
        basics_interface(),
        char_interface(),
        (Name::new("Cls"), class_module.to_interface(None)),
    ]);
    let parsed = parse_source(indoc! {r#"
        module Use exposing (..)

        import Cls exposing (Rank)

        type One
          = One

        instance Rank One where
          derived

        plus : Int -> Int
        plus a =
          a
    "#});
    let module = check_module(&test_package(), &interfaces, &parsed)
        .unwrap_or_else(|error| panic!("expected `Use` to check, got {:?}", error))
        .ir;

    let mut terms = Vec::new();
    walk(body(derived_member(&module, 0), "rank"), &mut terms);
    let calls: Vec<_> = terms
        .iter()
        .filter_map(|term| match &term.kind {
            TypedTermKind::Apply {
                fun, saturation, ..
            } if matches!(head_of(fun).kind, TypedTermKind::Identifier { .. })
                && reference(head_of(fun)).name.ends_with("Cls.plus") =>
            {
                Some((reference(head_of(fun)).kind.clone(), *saturation))
            }
            _ => None,
        })
        .collect();

    let plus = test_qual("Cls.plus");
    let kind = ReferenceKind::Foreign(plus, test_package(), 2);
    // The two nodes of `plus 5 1`, the outer of them consuming the last argument.
    assert_eq!(
        calls,
        vec![
            (kind.clone(), Saturation::Saturated),
            (kind, Saturation::Partial),
        ]
    );
}
