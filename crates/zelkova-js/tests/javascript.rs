//! Layer 5: the JavaScript text one checked module emits as.
//!
//! Each test compiles a small module through the whole pipeline — parse → canonicalize →
//! type_check → the IR — and asserts on the text [`zelkova_js::emit`] produces for it.
//! Nothing here runs that text: whether it computes the right value is checked under
//! `node`, not by `cargo test`
//! ([`DEC-18` decision 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node)).
//!
//! Fixtures are kept to the few lines each rule needs, since every assertion is on text
//! and a larger fixture is one more thing a later emitter changes.

use std::collections::HashMap;

use indoc::indoc;
use zelkova_compiler::canonical::Value;
use zelkova_compiler::dependencies::Outcome;
use zelkova_compiler::name::Name;
use zelkova_compiler::{
    CheckedModule, Interface, PackageName, PhaseError, check_module, check_module_recovering,
};
use zelkova_js::{Construct, Error, Unions, Unpredicated};
use zelkova_syntax::position::NodeSpan;

#[path = "../../zelkova-compiler/tests/support/mod.rs"]
mod support;

use support::*;

/// `source` checked against `interfaces`, insisting that it checks.
fn checked_against(source: &str, interfaces: HashMap<Name, Interface>) -> CheckedModule {
    check_module(&test_package(), &interfaces, &parse_source(source))
        .unwrap_or_else(|error| panic!("expected the module to check, got {:?}", error))
}

fn checked(source: &str) -> CheckedModule {
    checked_against(
        source,
        HashMap::from([basics_interface(), char_interface(), maybe_interface()]),
    )
}

/// The unions a single module's boundary checks can read: its own. A fixture checked
/// against the support interfaces has no other module of its build to read one from.
fn unions_of(module: &CheckedModule) -> Unions {
    Unions::of([module])
}

fn emit(module: &CheckedModule) -> String {
    zelkova_js::emit(module, true, &unions_of(module))
        .unwrap_or_else(|errors| panic!("expected the module to emit, got {:?}", errors))
}

/// The text `source` emits as, insisting that it emits.
fn emitted(source: &str) -> String {
    emit(&checked(source))
}

/// The errors the module of `source`, which does not check, is refused with. The driver
/// emits no such module; `emit` holds the line on its own
/// ([`DEC-23` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)).
fn refused_with_errors(source: &str) -> Vec<Error> {
    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let module = match check_module_recovering(&test_package(), &interfaces, &parse_source(source))
    {
        Outcome::Module(module, errors) => {
            assert!(!errors.is_empty(), "expected the module not to check");
            module
        }
        Outcome::Failed(error) => panic!("expected a module beside its errors, got {:?}", error),
    };
    match zelkova_js::emit(&module, true, &unions_of(&module)) {
        Ok(text) => panic!("expected the module to be refused, got:\n{}", text),
        Err(errors) => errors,
    }
}

/// The errors `source` fails to emit with when no companion is available for the
/// target being built, insisting that it fails.
fn refused_without_companion(source: &str) -> Vec<Error> {
    let module = checked(source);
    match zelkova_js::emit(&module, false, &unions_of(&module)) {
        Ok(text) => panic!("expected the module to be refused, got:\n{}", text),
        Err(errors) => errors,
    }
}

/// The byte offset of `needle` in `text`, or a panic showing the text.
fn position(text: &str, needle: &str) -> usize {
    text.find(needle)
        .unwrap_or_else(|| panic!("expected `{}` in:\n{}", needle, text))
}

/// The whole of a small module, which pins the order of its sections: imports, hoisted
/// constructors, functions, parameterless bindings, exports.
///
/// Mutation-checked by putting the parameterless bindings before the functions in
/// `emit`'s section list: the text no longer matches.
#[test]
fn a_module_is_imports_constructors_functions_bindings_and_exports() {
    let text = emitted(indoc! {r#"
        module Test exposing (Colour(..), pick, half)

        type Colour
          = Red
          | Green

        pick : Int -> Int -> Int
        pick a b =
          a

        half : Int -> Int
        half =
          pick 1

        colour : Colour
        colour =
          Green
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $curry } from "../zelkova.mjs";

            const $test_project$Test$Red = {$: "Red"};
            const $test_project$Test$Green = {$: "Green"};

            function pick(a, b) {
              return a;
            }

            const colour = $test_project$Test$Green;
            const half = $curry(pick, 2)(1n);

            export { half, pick };
        "#}
    );
}

/// A declaration of two parameters is a JavaScript function of two parameters, not a
/// function returning a function.
///
/// Mutation-checked by emitting only the first of `body.parameters`: the declaration then
/// reads `function pick(a)`.
#[test]
fn a_two_parameter_declaration_is_a_two_parameter_function() {
    let text = emitted(indoc! {r#"
        module Test exposing (pick)

        pick : Int -> Int -> Int
        pick a b =
          b
    "#});

    assert!(
        text.contains("function pick(a, b) {\n  return b;\n}"),
        "got:\n{}",
        text
    );
}

/// A call supplying both of a two-parameter function's arguments is a direct call, and
/// one supplying a single argument goes through the runtime's `$curry`, which the module
/// then imports.
///
/// Mutation-checked twice: ignoring the IR's saturation (treating every application as
/// a call of a value) turns the direct-call assertion red, and emitting a top-level
/// reference used as a value without `$curry` turns the partial one red.
#[test]
fn a_saturated_call_is_direct_and_a_partial_one_goes_through_the_runtime() {
    let text = emitted(indoc! {r#"
        module Test exposing (both, one)

        pick : Int -> Int -> Int
        pick a b =
          a

        both : Int
        both =
          pick 1 2

        one : Int -> Int
        one =
          pick 1
    "#});

    assert!(
        text.contains("const both = pick(1n, 2n);"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const one = $curry(pick, 2)(1n);"),
        "got:\n{}",
        text
    );
    assert!(
        text.starts_with("import { $curry } from \"../zelkova.mjs\";\n"),
        "got:\n{}",
        text
    );
}

/// A module that calls nothing through the runtime does not import it.
///
/// Mutation-checked by inserting `$curry` into the helpers unconditionally: the text
/// then opens with the import.
#[test]
fn a_module_with_only_direct_calls_imports_nothing() {
    let text = emitted(indoc! {r#"
        module Test exposing (both)

        pick : Int -> Int -> Int
        pick a b =
          a

        both : Int
        both =
          pick 1 2
    "#});

    assert!(!text.contains("import"), "got:\n{}", text);
}

/// A function that is a value — a parameter here — is applied one argument per call, so
/// `f x y` applies `f x` before it evaluates `y`, the order the language evaluates it in.
///
/// Mutation-checked by passing every remaining argument to one call in `application`:
/// the body then reads `f(x, y)`.
#[test]
fn a_function_value_is_applied_one_argument_at_a_time() {
    let text = emitted(indoc! {r#"
        module Test exposing (apply)

        apply : (Int -> Int -> Int) -> Int -> Int -> Int
        apply f x y =
          f x y
    "#});

    assert!(text.contains("return f(x)(y);"), "got:\n{}", text);
}

/// An `Int` literal is a `BigInt` and a `Float` literal is a number.
///
/// Mutation-checked by dropping the `n` suffix from the `Int` arm of `expression`, and
/// separately by giving the `Float` arm one: each turns its assertion red.
#[test]
fn an_int_literal_ends_in_n_and_a_float_literal_does_not() {
    let text = emitted(indoc! {r#"
        module Test exposing (int, float)

        int : Int
        int =
          7

        float : Float
        float =
          2.5
    "#});

    assert!(text.contains("const int = 7n;"), "got:\n{}", text);
    assert!(text.contains("const float = 2.5;"), "got:\n{}", text);
}

/// A string literal is a JavaScript string literal holding the same characters: each
/// escape the source wrote was read by the tokenizer, and is written back out as the
/// escape JavaScript needs.
///
/// Mutation-checked by emitting `TypedTermKind::String` as `format!("\"{}\"", s)`,
/// unescaped: the quote and the line feed then land in the text raw.
#[test]
fn a_string_literal_is_an_escaped_javascript_string() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        greeting =
          "say \"hi\"\n\\ \u{E9}"
    "#});

    assert!(
        text.contains(r#"const greeting = "say \"hi\"\n\\ é";"#),
        "got:\n{}",
        text
    );
}

/// `True` and `False` are JavaScript's `true` and `false`, and `Bool` hoists no constant.
///
/// The fixture is a `Basics` of its own, declaring `Bool` itself, so no interface has to
/// be built for it. It is checked as a module of `zelkova-core`, since a `Bool` declared by
/// any other package is an ordinary union.
///
/// Mutation-checked by removing the `scalars::BOOL` arm from `value`: the bindings then
/// read `$zelkova_core$Basics$True` and `$zelkova_core$Basics$False`. Removing the `Bool` filter from
/// `hoisted_constructors` separately turns the no-constant assertion red.
#[test]
fn true_is_javascripts_true() {
    let module = check_module(
        &PackageName::core(),
        &HashMap::from([char_interface()]),
        &parse_source(indoc! {r#"
            module Basics exposing (Bool(..), yes, no)

            type Bool = True | False

            yes : Bool
            yes =
              True

            no : Bool
            no =
              False
        "#}),
    )
    .unwrap_or_else(|errors| panic!("the module should check: {:?}", errors));
    let text = emit(&module);

    assert!(text.contains("const yes = true;"), "got:\n{}", text);
    assert!(text.contains("const no = false;"), "got:\n{}", text);
    assert!(!text.contains("{$:"), "got:\n{}", text);
}

/// A constructor of no arguments is one module-level constant, and every mention of it
/// refers to that constant rather than building another object.
///
/// Mutation-checked by emitting a nullary constructor's mention as its tagged object,
/// `{$: "Red"}`: the object then appears three times.
#[test]
fn a_nullary_constructor_is_one_constant_every_mention_refers_to() {
    let text = emitted(indoc! {r#"
        module Test exposing (first, second)

        type Colour
          = Red
          | Green

        first : Colour
        first =
          Red

        second : Colour
        second =
          Red
    "#});

    assert_eq!(
        text.matches("{$: \"Red\"}").count(),
        1,
        "one object for `Red`, got:\n{}",
        text
    );
    assert!(
        text.contains("const $test_project$Test$Red = {$: \"Red\"};"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const first = $test_project$Test$Red;"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const second = $test_project$Test$Red;"),
        "got:\n{}",
        text
    );
}

/// A constructor of no arguments that another module declares is hoisted by the module
/// that mentions it, since the declaring module exports no constant for it.
///
/// `Lib` is checked first and `Test` against its interface, the way a build orders
/// them, so what is emitted is what the front end makes of an imported constructor —
/// written both exposed and qualified — and not a hand-built stand-in for it.
///
/// Mutation-checked two ways: by not recording the constructor in `value`, which
/// leaves `$test_project$Lib$Red` mentioned and never declared; and by naming an exposed
/// `VarConstructor` by the importing module in `Expression::from_parser`, which makes
/// `first` a `Test.Red` nothing declares, so the module is refused as unchecked.
#[test]
fn an_imported_nullary_constructor_is_hoisted_by_the_importer() {
    let mut interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let lib = checked_against(
        indoc! {r#"
            module Lib exposing (Colour(..))

            type Colour
              = Red
              | Green
        "#},
        interfaces.clone(),
    );
    interfaces.insert(lib.canonical.name.name().clone(), lib.to_interface(None));

    let module = checked_against(
        indoc! {r#"
            module Test exposing (first, second)

            import Lib exposing (Colour(..))

            first : Colour
            first =
              Red

            second : Lib.Colour
            second =
              Lib.Red
        "#},
        interfaces,
    );

    let text = emit(&module);

    assert!(
        text.contains("const $test_project$Lib$Red = {$: \"Red\"};"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const first = $test_project$Lib$Red;"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const second = $test_project$Lib$Red;"),
        "got:\n{}",
        text
    );
    assert!(!text.contains("$test_project$Test$"), "got:\n{}", text);
}

/// `Lib` checked on its own and `Test` against its interface, the way a build orders them,
/// so a call across the boundary is what the front end makes of it and not a hand-built
/// stand-in. Answers both modules' emitted text, `Lib`'s first.
fn emitted_across(lib: &str, test: &str) -> (String, String) {
    let mut interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let lib = checked_against(lib, interfaces.clone());
    interfaces.insert(lib.canonical.name.name().clone(), lib.to_interface(None));
    let test = checked_against(test, interfaces);

    (emit(&lib), emit(&test))
}

/// A module exports a declaration of two parameters as the plain two-parameter function it
/// emitted, and a module importing it reads its arity from the interface: a call supplying
/// both arguments is a direct call, and a partial application goes through `$curry`, as it
/// would inside `Lib`.
///
/// Mutation-checked two ways: by dropping the `ReferenceKind::Foreign` arm of
/// `Emitter::application`, which calls the import one argument at a time,
/// `test_project$Lib$pick(n)(n)`; and by recording no arity in
/// `canonical::Module::to_interface`, which reads the import as a parameterless binding's
/// and turns both calls red.
#[test]
fn an_exported_function_is_called_directly_by_an_importer() {
    let (lib, test) = emitted_across(
        indoc! {r#"
            module Lib exposing (pick)

            pick : Int -> Int -> Int
            pick a b =
              a
        "#},
        indoc! {r#"
            module Test exposing (both, one)

            import Lib

            both : Int -> Int
            both n =
              Lib.pick n n

            one : Int -> Int
            one =
              Lib.pick 1
        "#},
    );

    assert_eq!(
        lib,
        indoc! {r#"
            function pick(a, b) {
              return a;
            }

            export { pick };
        "#}
    );
    assert!(
        test.contains("function both(n) {\n  return test_project$Lib$pick(n, n);\n}"),
        "got:\n{}",
        test
    );
    assert!(
        test.contains("const one = $curry(test_project$Lib$pick, 2)(1n);"),
        "got:\n{}",
        test
    );
}

/// An imported operator is a call of the function its `infix` declaration names, with
/// that function's arity, even when `Lib`'s header exposes only the operator — the arity
/// then travels with the function's type in the interface's `infix_functions`.
///
/// Mutation-checked by zeroing the arity of each `infix_functions` entry
/// `canonical::Module::to_interface` builds: `n +++ n` then reads
/// `test_project$Lib$plus(n)(n)`.
#[test]
fn an_imported_operator_is_a_direct_call_of_its_function() {
    let (_, test) = emitted_across(
        indoc! {r#"
            module Lib exposing ((+++))

            infix left 6 (+++) = plus

            plus : Int -> Int -> Int
            plus a b =
              a
        "#},
        indoc! {r#"
            module Test exposing (double)

            import Lib exposing ((+++))

            double : Int -> Int
            double n =
              n +++ n
        "#},
    );

    assert!(
        test.contains("return test_project$Lib$plus(n, n);"),
        "got:\n{}",
        test
    );
}

/// A parameterless binding whose value is another module's function of two parameters —
/// `add = Lib.addInt` is the shape — holds that function `$curry`'d, since a
/// caller of the binding sees arity 0 and calls it one argument at a time. An imported
/// function of one parameter already takes its argument one at a time and is not wrapped.
///
/// Mutation-checked by making `Emitter::value`'s `ReferenceKind::Foreign` arm return the
/// bare import whatever its arity: `add` then holds the raw two-parameter function.
#[test]
fn a_binding_to_an_imported_function_holds_it_curried() {
    let (_, test) = emitted_across(
        indoc! {r#"
            module foreign Lib exposing (addInt, negateInt)

            unsafe addInt : Int -> Int -> Int
            unsafe negateInt : Int -> Int
        "#},
        indoc! {r#"
            module Test exposing (double, negate)

            import Lib

            add : Int -> Int -> Int
            add =
              Lib.addInt

            negate : Int -> Int
            negate =
              Lib.negateInt

            double : Int -> Int
            double n =
              add n n
        "#},
    );

    assert!(
        test.contains("const add = $curry(test_project$Lib$addInt, 2);"),
        "got:\n{}",
        test
    );
    assert!(
        test.contains("const negate = test_project$Lib$negateInt;"),
        "got:\n{}",
        test
    );
    assert!(test.contains("return add(n)(n);"), "got:\n{}", test);
}

/// A constructor with arguments is a tagged object with its arguments in `a`, `b`, `c`,
/// in the order they are written, and is not hoisted.
///
/// Mutation-checked by numbering the fields from the last argument: `a` then holds `3n`.
#[test]
fn a_constructor_with_arguments_is_a_tagged_object_in_declaration_order() {
    let text = emitted(indoc! {r#"
        module Test exposing (paint)

        type Colour
          = Rgb Int Int Int

        paint : Colour
        paint =
          Rgb 1 2 3
    "#});

    assert!(
        text.contains("const paint = {$: \"Rgb\", a: 1n, b: 2n, c: 3n};"),
        "got:\n{}",
        text
    );
    assert!(!text.contains("$test_project$Test$Rgb"), "got:\n{}", text);
}

/// A tuple is an array.
///
/// Mutation-checked by emitting a tuple's elements in braces: the assertion goes red.
#[test]
fn a_tuple_is_an_array() {
    let text = emitted(indoc! {r#"
        module Test exposing (pair)

        pair : (Int, Float)
        pair =
          (1, 2.5)
    "#});

    assert!(text.contains("const pair = [1n, 2.5];"), "got:\n{}", text);
}

/// An `if` is a conditional expression.
///
/// Mutation-checked by swapping the branches in `expression`'s `If` arm.
#[test]
fn an_if_is_a_conditional_expression() {
    let text = emitted(indoc! {r#"
        module Test exposing (choose)

        choose : Bool -> Int
        choose b =
          if b then 1 else 2
    "#});

    assert!(text.contains("return b ? 1n : 2n;"), "got:\n{}", text);
}

/// An `if` in the condition of another is parenthesised: without the parentheses,
/// JavaScript reads `x ? y : x ? 1n : 2n` as a conditional in the *else* branch, a
/// different program.
///
/// Mutation-checked by returning `operand`'s text unparenthesised.
#[test]
fn an_if_in_condition_position_is_parenthesised() {
    let text = emitted(indoc! {r#"
        module Test exposing (choose)

        choose : Bool -> Bool -> Int
        choose x y =
          if (if x then y else x) then 1 else 2
    "#});

    assert!(
        text.contains("return (x ? y : x) ? 1n : 2n;"),
        "got:\n{}",
        text
    );
}

/// An `if` applied to an argument is parenthesised: without the parentheses, the call
/// would bind to the *else* branch alone.
///
/// Mutation-checked by returning `operand`'s text unparenthesised.
#[test]
fn an_if_in_callee_position_is_parenthesised() {
    let text = emitted(indoc! {r#"
        module Test exposing (choose)

        next : Int -> Int
        next n =
          n

        same : Int -> Int
        same n =
          n

        choose : Bool -> Int
        choose x =
          (if x then next else same) 1
    "#});

    assert!(
        text.contains("return (x ? next : same)(1n);"),
        "got:\n{}",
        text
    );
}

/// A parameterless binding that mentions another is emitted after it, whatever their
/// names' order: `alpha` sorts first and is initialised second.
///
/// Mutation-checked by emitting the bindings in the IR's name order instead of its
/// initialisation order: `alpha` then comes first.
#[test]
fn a_parameterless_binding_is_emitted_after_the_one_it_mentions() {
    let text = emitted(indoc! {r#"
        module Test exposing (alpha)

        alpha : Int
        alpha =
          beta

        beta : Int
        beta =
          1
    "#});

    assert!(
        position(&text, "const beta = 1n;") < position(&text, "const alpha = beta;"),
        "`beta` has to be initialised before `alpha` reads it, got:\n{}",
        text
    );
}

/// A parameterless binding that reaches another only through a function it calls is
/// emitted after it: `a` calls `f`, whose body reads `z`, so `const a = f(1n)` would read
/// `z` before it is initialised if it came first
/// ([*A binding with no parameters is evaluated
/// once*](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-with-no-parameters-is-evaluated-once)).
/// The same module with `a` and `z` swapped is checked too, so the order cannot come from
/// breaking a tie by name: in one of the two the dependency sorts first, in the other last.
///
/// Mutation-checked by making `canonical::dependency_graph` add a node for the
/// parameterless declarations only, as it once did: the edge through `f` disappears, the
/// two bindings become independent, and the name tie-break puts `const a = f(1n);` first
/// in the first module.
#[test]
fn a_binding_reached_through_a_function_is_emitted_first() {
    let text = emitted(indoc! {r#"
        module Test exposing (a)

        a : Int
        a =
          f 1

        f : Int -> Int
        f x =
          z

        z : Int
        z =
          2
    "#});

    assert!(
        position(&text, "const z = 2n;") < position(&text, "const a = f(1n);"),
        "`f` reads `z`, so `z` has to be initialised before `a` calls `f`, got:\n{}",
        text
    );

    let swapped = emitted(indoc! {r#"
        module Test exposing (z)

        z : Int
        z =
          f 1

        f : Int -> Int
        f x =
          a

        a : Int
        a =
          2
    "#});

    assert!(
        position(&swapped, "const a = 2n;") < position(&swapped, "const z = f(1n);"),
        "`f` reads `a`, so `a` has to be initialised before `z` calls `f`, got:\n{}",
        swapped
    );
}

/// A declaration named `new`, a reserved word in JavaScript, is renamed wherever it is
/// declared and mentioned, and exported under its own name; `newer` is left alone.
///
/// Mutation-checked by making `mangle` return every name unchanged: `function new(a)`
/// then appears, which is not JavaScript.
#[test]
fn a_reserved_word_is_mangled_and_a_name_containing_one_is_not() {
    let text = emitted(indoc! {r#"
        module Test exposing (new, newer)

        new : Int -> Int
        new a =
          a

        newer : Int -> Int
        newer a =
          new a
    "#});

    assert!(text.contains("function $new(a) {"), "got:\n{}", text);
    assert!(
        text.contains("function newer(a) {\n  return $new(a);\n}"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("export { $new as new, newer };"),
        "got:\n{}",
        text
    );
}

/// A `case` over a three-constructor union is the scrutinee bound once, then a chain of
/// `if`/`else` nested one per constructor tested — in source order, since [Conditional
/// evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#conditional-evaluation) tries a
/// `case`'s branches in the order written — inside an immediately invoked function, so
/// the whole thing is still one expression. A `case` naming every constructor gets a
/// `Fail` leaf after the last test all the same, since the chain does not know that the
/// last test cannot fail, and it calls the runtime's `$abort` naming the declaration.
///
/// This pins the whole shape with one `assert!(text.contains(..))` against the full
/// nested block, plus a separate `starts_with` on the import — not an `assert_eq!` on
/// the whole module — since the nesting and the fall-through are the part every other
/// test below takes for granted.
///
/// This pins the text only. That the emitted `case` returns each branch's value when run
/// is checked by `std/core/tests/CaseTests.zel`, under `cargo run -- test std/core`.
/// What a value no branch matches does is pinned here alone: the abort cannot be
/// asserted from inside Zelkova.
///
/// Mutation-checked by having `Emitter::decision`'s `Test` arm drop the `else` and
/// concatenate `matched` and `default` one after the other: the `Green`/`Blue` arms
/// then both return, which is not valid JavaScript and the text no longer matches.
#[test]
fn a_case_on_a_three_constructor_union_is_nested_ifs_naming_each_tag() {
    let text = emitted(indoc! {r#"
        module Test exposing (label)

        type Colour
          = Red
          | Green
          | Blue

        label : Colour -> Int
        label c =
          case c of
            Red ->
              1

            Green ->
              2

            Blue ->
              3
    "#});

    assert!(
        text.contains(indoc! {r#"
            function label(c) {
              return (() => {
              const $scrutinee = c;
              if ($scrutinee.$ === "Red") {
                {
                  return 1n;
                }
              } else {
                if ($scrutinee.$ === "Green") {
                  {
                    return 2n;
                  }
                } else {
                  if ($scrutinee.$ === "Blue") {
                    {
                      return 3n;
                    }
                  } else {
                    return $abort("`label`'s case matched no branch");
                  }
                }
              }
            })();
            }
        "#}),
        "got:\n{}",
        text
    );
    assert!(
        text.starts_with("import { $abort } from \"../zelkova.mjs\";\n"),
        "got:\n{}",
        text
    );
}

/// A constructor nested inside another is tested where it sits: `Wrapper (Circle n)` is
/// an `if` on the scrutinee's tag, inside it an `if` on the tag of `Wrapper`'s argument,
/// read off the scrutinee as a field, and `n` is read two fields down. Each `if`'s
/// `else` is the wildcard branch, its own copy of it, since that branch is one name
/// ([`a_shared_fallback_follows_its_branch`] is the general rule).
///
/// This pins the text. That it computes the right answer when run is what a scratch
/// package under `cargo run -- run` was used to check while writing it, not something
/// this test can see.
///
/// Mutation-checked by having `decision::lower`'s `Constructor` arm push each argument
/// at `occurrence` itself rather than at `occurrence.field(..)`: the inner test then
/// reads `$scrutinee.$` a second time, and the text no longer matches.
#[test]
fn a_nested_constructor_pattern_is_an_if_inside_an_if() {
    let text = emitted(indoc! {r#"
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

    assert!(
        text.contains(indoc! {r#"
            function inner(w) {
              return (() => {
              const $scrutinee = w;
              if ($scrutinee.$ === "Wrapper") {
                if ($scrutinee.a.$ === "Circle") {
                  {
                    const n = $scrutinee.a.a;
                    return n;
                  }
                } else {
                  {
                    return $test_project$Test$One;
                  }
                }
              } else {
                {
                  return $test_project$Test$One;
                }
              }
            })();
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A branch of several tests has no `else`s: its `if`s are followed by the tree every one of
/// them falls back to, written once. A branch of one test, `( Off, _ )`, holds that tree in
/// its `else`, and the last fallback, `$abort`, is there once.
///
/// Mutation-checked by having `Emitter::decision` write a `Shared`'s fallback in each `else`
/// whatever it is: the text no longer matches.
#[test]
fn a_shared_fallback_follows_its_branch() {
    let text = emitted(indoc! {r#"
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

    assert!(
        text.contains(indoc! {r#"
              const $scrutinee = flags;
              if ($scrutinee[0].$ === "On") {
                if ($scrutinee[1].$ === "On") {
                  {
                    return 1n;
                  }
                }
              }
              if ($scrutinee[0].$ === "Off") {
                {
                  return 2n;
                }
              } else {
                if ($scrutinee[0].$ === "On") {
                  if ($scrutinee[1].$ === "Off") {
                    {
                      return 3n;
                    }
                  }
                }
                return $abort("`both`'s case matched no branch");
              }
            })();
        "#}),
        "got:\n{}",
        text
    );
}

/// The text of a `case` over `(Flag, Flag, Flag)` with a branch for each of the first
/// `branches` of the 27 combinations. It does not cover its type, so its last fallback is
/// `$abort`, and the module is emitted beside the error that says so.
fn flags_case(branches: usize) -> String {
    let flags = ["A", "B", "C"];
    let mut source = String::from(indoc! {r#"
        module Test exposing (Flag, pick)

        type Flag
          = A
          | B
          | C

        pick : ( Flag, Flag, Flag ) -> Int
        pick flags =
          case flags of
    "#});
    for branch in 0..branches {
        source.push_str(&format!(
            "    ( {}, {}, {} ) ->\n      {}\n\n",
            flags[branch / 9],
            flags[branch / 3 % 3],
            flags[branch % 3],
            100 + branch,
        ));
    }

    let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    match check_module_recovering(&test_package(), &interfaces, &parse_source(&source)) {
        Outcome::Module(module, _) => emit(&module),
        Outcome::Failed(error) => panic!("expected a module beside its errors, got {:?}", error),
    }
}

/// A `let` pattern of two tests is read without testing either, as one of a single test is:
/// no `if`, and no function for a `case` to stand in.
///
/// Mutation-checked by having `Emitter::destructured` stop at a `Decision::Shared`: each
/// variable is then a `case` of its own.
#[test]
fn a_let_pattern_of_two_tests_reads_its_parts() {
    let text = emitted(indoc! {r#"
        module Test exposing (Box(..), apart)

        type Box
          = Box Int

        apart : ( Box, Box ) -> ( Int, Int )
        apart boxes =
          let
            ( Box a, Box b ) =
              boxes
          in
          ( b, a )
    "#});

    assert!(text.contains("[0].a;\n"), "got:\n{}", text);
    assert!(text.contains("[1].a;\n"), "got:\n{}", text);
    assert!(!text.contains("$scrutinee"), "got:\n{}", text);
}

/// Eight branches of three tests each have one last fallback between them, and each branch's
/// body is written once. A copy of the later branches in each test's `else` would make that
/// 3^8 `$abort` calls.
///
/// Mutation-checked with the mutation of [`a_shared_fallback_follows_its_branch`]: 6561.
#[test]
fn a_case_over_a_tuple_of_constructors_writes_each_branch_once() {
    let text = flags_case(8);

    assert_eq!(text.matches("return $abort(").count(), 1, "got:\n{}", text);
    for branch in 100..108 {
        assert_eq!(text.matches(&format!("return {}n;", branch)).count(), 1);
    }
}

/// A string every test of a branch falls back to is written once, since it can be long, where
/// a number is written in each `else`.
///
/// Mutation-checked by counting a `String` literal among `is_atomic`'s: it is there twice.
#[test]
fn a_string_fallback_is_written_once() {
    let module = checked_against(
        indoc! {r#"
        module Test exposing (Flag, name)

        import String exposing (String)

        type Flag
          = On
          | Off

        name : ( Flag, Flag ) -> String
        name flags =
          case flags of
            ( On, On ) ->
              "both"

            _ ->
              "the rest"
    "#},
        HashMap::from([basics_interface(), char_interface(), string_interface()]),
    );
    let text = emit(&module);

    assert_eq!(text.matches("\"the rest\"").count(), 1, "got:\n{}", text);
}

/// Twice the branches is about twice the text.
///
/// Mutation-checked with the mutation of [`a_shared_fallback_follows_its_branch`], under
/// which six branches are 37 times the text of three.
#[test]
fn the_text_of_a_case_grows_with_its_branches() {
    for branches in [3, 6, 12] {
        let once = flags_case(branches).len();
        let twice = flags_case(2 * branches).len();
        assert!(
            twice <= 2 * once,
            "{} bytes for {} branches and {} for twice that",
            once,
            branches,
            twice
        );
    }
}

/// In a declaration that loops, a branch's marked call is a `continue` inside its `if`s and
/// the fallback follows them, its own marked call a `continue` too: nothing stands between
/// either and the loop.
///
/// Mutation-checked with the mutation of [`a_shared_fallback_follows_its_branch`]: the last
/// branch's `continue` is there twice.
#[test]
fn a_shared_fallback_continues_the_loop() {
    let text = emitted(indoc! {r#"
        module Test exposing (Flag, go)

        type Flag
          = On
          | Off

        go : Flag -> Flag -> Flag
        go a b =
          case ( a, b ) of
            ( On, On ) ->
              go On Off

            ( _, second ) ->
              go second On
    "#});

    assert!(
        text.contains(indoc! {r#"
            {
                  const $scrutinee = [a, b];
                  if ($scrutinee[0].$ === "On") {
                    if ($scrutinee[1].$ === "On") {
                      {
                        $next0 = $test_project$Test$On;
                        $next1 = $test_project$Test$Off;
                        continue;
                      }
                    }
                  }
                  {
                    const second = $scrutinee[1];
                    $next0 = second;
                    $next1 = $test_project$Test$On;
                    continue;
                  }
                }
        "#}),
        "got:\n{}",
        text
    );
}

/// The scrutinee is bound to `$scrutinee` once, even though the tree tests it more than
/// once (`Red`, then `Green`, then the fall-through to `Blue`): re-emitting it at every
/// test would call `next` once per test, evaluating it more than once — [Order of
/// evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation) forbids that.
///
/// Mutation-checked by having `case_expression` call `self.expression(scrutinee)`
/// inside `test_condition` instead of binding it to `$scrutinee` first: `next(c)` then
/// appears twice.
#[test]
fn a_cases_scrutinee_is_evaluated_once() {
    let text = emitted(indoc! {r#"
        module Test exposing (label)

        type Colour
          = Red
          | Green
          | Blue

        next : Colour -> Colour
        next value =
          value

        label : Colour -> Int
        label c =
          case next c of
            Red ->
              1

            Green ->
              2

            Blue ->
              3
    "#});

    assert_eq!(
        text.matches("next(c)").count(),
        1,
        "the scrutinee is a call, evaluated once, got:\n{}",
        text
    );
}

/// A wildcard branch matches unconditionally and binds nothing: the whole `case`
/// collapses to the scrutinee binding and a bare `return`, with no `if` at all.
///
/// That a wildcard gathers no binding is `ir::decision_tree`'s doing (`GEN-5`), not this
/// backend's — `Emitter::decision`'s `Leaf` arm only ever emits one `const` per binding
/// it is handed, so there is no mutation of *this* module that makes it emit a binding a
/// wildcard has none of. What this test actually pins on the emitter's own side is that
/// an unconditional match produces no `if` at all, only the leaf's own block.
#[test]
fn a_wildcard_branch_binds_nothing() {
    let text = emitted(indoc! {r#"
        module Test exposing (always_one)

        always_one : Int -> Int
        always_one n =
          case n of
            _ ->
              1
    "#});

    assert!(
        text.contains("const $scrutinee = n;\n  {\n    return 1n;\n  }"),
        "got:\n{}",
        text
    );
}

/// A variable branch also matches unconditionally, and binds the whole scrutinee under
/// its own (mangled) name.
///
/// Mutation-checked by having `occurrence_expr` answer `"$scrutinee.a"` for
/// `Occurrence::Root` instead of `root` itself: `x` is then bound to a field of the
/// scrutinee rather than the scrutinee.
#[test]
fn a_variable_branch_binds_the_whole_scrutinee() {
    let text = emitted(indoc! {r#"
        module Test exposing (identity)

        identity : Int -> Int
        identity n =
          case n of
            x ->
              x
    "#});

    assert!(
        text.contains("{\n    const x = $scrutinee;\n    return x;\n  }"),
        "got:\n{}",
        text
    );
}

/// A variable branch's binding may repeat a name the scrutinee expression itself reads —
/// [Variable patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#variable-patterns) allows it, since a
/// pattern's names are a fresh scope, not a reference to whatever a name already means.
/// `next(x)` here reads the parameter `x`, and the branch rebinds `x` to the whole
/// scrutinee; the two must not share a JavaScript scope, or the `const x` inside the
/// leaf's own block would put the `x` inside `next(x)` in its temporal dead zone and the
/// emitted function would throw `ReferenceError: Cannot access 'x' before
/// initialization` instead of returning.
///
/// Mutation-checked by having `Emitter::decision`'s `Leaf` arm emit its bindings and
/// `return` directly, the way it did before this test, instead of wrapping them in their
/// own block: the assertion below then looks for a block that is not there.
#[test]
fn a_shadowing_variable_branch_does_not_reach_into_the_scrutinees_scope() {
    let text = emitted(indoc! {r#"
        module Test exposing (identity)

        next : Int -> Int
        next value =
          value

        identity : Int -> Int
        identity x =
          case next x of
            x ->
              x
    "#});

    assert!(
        text.contains(
            "const $scrutinee = next(x);\n  {\n    const x = $scrutinee;\n    return x;\n  }"
        ),
        "got:\n{}",
        text
    );
}

/// An `Int` pattern is tested by equality against its `BigInt` literal.
///
/// Mutation-checked by having `test_condition`'s `Int` arm drop the `n` suffix: the
/// condition then reads `$scrutinee === 1`, a `Number` comparison an `Int` — a
/// `BigInt` — never equals.
#[test]
fn an_int_pattern_is_tested_by_equality() {
    let text = emitted(indoc! {r#"
        module Test exposing (label)

        label : Int -> Int
        label n =
          case n of
            1 ->
              10

            _ ->
              0
    "#});

    assert!(text.contains("if ($scrutinee === 1n) {"), "got:\n{}", text);
}

/// A `Char` pattern is tested by equality against its one-character string.
///
/// Mutation-checked by having `test_condition`'s `Char` arm write the character
/// unquoted: the emitted text is then not valid JavaScript.
#[test]
fn a_char_pattern_is_tested_by_equality() {
    let text = emitted(indoc! {r#"
        module Test exposing (code)

        code : Char -> Int
        code c =
          case c of
            'a' ->
              1

            _ ->
              0
    "#});

    assert!(
        text.contains("if ($scrutinee === \"a\") {"),
        "got:\n{}",
        text
    );
}

/// A `Float` pattern is tested by `===` against the number the literal spells, written so
/// JavaScript reads back the binary64 value Rust parsed: `0.1` is not widened to a decimal
/// that rounds elsewhere, and a literal too large for binary64 is `Infinity`.
///
/// `===` on two numbers is IEEE 754's equality, `0 === -0` and `NaN !== NaN`, which is what
/// [structural equality](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#what-structural-equality-computes)
/// asks of a `Float`. The runtime half of that is `tests/js/LiteralPatternChecks.mjs`.
///
/// Mutation-checked by removing the `Float` arm from `typer::translate_pattern`: the
/// module then has no IR and `emitted` panics on the refusal. Having `test_condition`'s
/// `Float` arm write the value as `{}` instead of through `float_literal` turns the `1e23`
/// and `Infinity` assertions red (`{}` prints `100000000000000000000000` and `inf`). The
/// `0.1` and `2.0` assertions pin the text only: `{}` prints `2` for `2.0`, the same
/// JavaScript number. That the printed value is the one Rust parsed is checked at runtime by
/// `tests/js/LiteralPatternChecks.mjs`.
#[test]
fn a_float_pattern_is_tested_by_equality() {
    // Exponents are not tokenized, so a literal too large for binary64 is written out.
    let too_large = format!("1{}.0", "0".repeat(400));
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (label)

            label : Float -> Int
            label x =
              case x of
                0.1 ->
                  1

                2.0 ->
                  2

                100000000000000000000000.0 ->
                  3

                {} ->
                  4

                _ ->
                  0
        "#},
        too_large
    ));

    for condition in [
        "if ($scrutinee === 0.1) {",
        "if ($scrutinee === 2.0) {",
        "if ($scrutinee === 1e23) {",
        "if ($scrutinee === Infinity) {",
    ] {
        assert!(text.contains(condition), "`{}` in:\n{}", condition, text);
    }
}

/// A `String` pattern is tested by `===` against a JavaScript string literal, escaped the
/// way an expression's string literal is.
///
/// Mutation-checked by removing the `String` arm from `typer::translate_pattern`: the
/// module then has no IR and `emitted` panics on the refusal. Having `test_condition`'s
/// `String` arm write the text unescaped turns the second assertion red.
#[test]
fn a_string_pattern_is_tested_by_equality() {
    let text = emit(&checked_against(
        indoc! {r#"
        module Test exposing (label)

        label : String -> Int
        label s =
          case s of
            "hello" ->
              1

            "say \"hi\"\n" ->
              2

            _ ->
              0
    "#},
        HashMap::from([basics_interface(), char_interface(), string_interface()]),
    ));

    assert!(
        text.contains("if ($scrutinee === \"hello\") {"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("if ($scrutinee === \"say \\\"hi\\\"\\n\") {"),
        "got:\n{}",
        text
    );
}

/// A `True`/`False` pattern is tested by the value itself, never by a `$` tag: `Bool`
/// is a JavaScript boolean, not a tagged object. `typer::translate_pattern` turns both
/// constructors into an [`ir::Outcome::Literal`] before this backend sees the pattern
/// (`a_bool_constructor_is_tested_by_its_value` in `crates/zelkova-compiler/tests/ir.rs`
/// pins that).
///
/// Mutation-checked by having `test_condition`'s `Bool` arm build a tag check,
/// `.$ === "True"`, the way `Outcome::Constructor` does: the condition then reads a
/// field a JavaScript boolean does not have.
#[test]
fn a_bool_constructor_pattern_is_tested_by_its_value_not_a_tag() {
    let text = emitted(indoc! {r#"
        module Test exposing (choose)

        choose : Bool -> Int
        choose flag =
          case flag of
            True ->
              1

            False ->
              0
    "#});

    assert!(
        text.contains("if ($scrutinee === true) {"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("if ($scrutinee === false) {"),
        "got:\n{}",
        text
    );
    assert!(!text.contains("$scrutinee.$"), "got:\n{}", text);
}

/// A tuple pattern tests nothing — a value of a tuple type is always a tuple — and binds
/// each named element by its index into the array a tuple is. The wildcard element
/// contributes no binding.
///
/// Mutation-checked by having `occurrence_expr`'s `TupleElement` arm read
/// `.{index}` (a field, the way a constructor argument is read) instead of `[{index}]`:
/// the emitted text then reads a field a JavaScript array does not have.
#[test]
fn a_tuple_pattern_binds_its_elements_by_index() {
    let text = emitted(indoc! {r#"
        module Test exposing (second)

        second : (Int, Int) -> Int
        second pair =
          case pair of
            (_, b) ->
              b
    "#});

    assert!(
        text.contains("{\n    const b = $scrutinee[1];\n    return b;\n  }"),
        "got:\n{}",
        text
    );
}

/// A constructor pattern is tested by its `$` tag and binds its arguments by field —
/// `a`, `b`, … in declaration order, the same names [`tagged`] builds an object under.
/// `Box` has two constructors and the `case` names both, and the last one's `default`
/// still reaches a `Fail` leaf, which calls `$abort` naming the declaration rather than
/// falling through to `undefined`.
///
/// Mutation-checked two ways: having `test_condition`'s `Constructor` arm read `.b`
/// instead of `.$`, and having `Emitter::decision`'s `Fail` arm return `undefined`
/// instead of calling `$abort` — the second is also acceptance's own requirement, since
/// nothing else in this suite runs the emitted text under `node` to observe it.
#[test]
fn a_constructor_pattern_is_tested_by_tag_and_binds_by_field() {
    let text = emitted(indoc! {r#"
        module Test exposing (Box, withDefault)

        type Box
          = Just Int
          | Nothing

        withDefault : Int -> Box -> Int
        withDefault fallback box =
          case box of
            Just n ->
              n

            Nothing ->
              fallback
    "#});

    assert!(
        text.contains(
            "if ($scrutinee.$ === \"Just\") {\n    {\n      const n = $scrutinee.a;\n      return n;\n    }"
        ),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            "if ($scrutinee.$ === \"Nothing\") {\n      {\n        return fallback;\n      }"
        ),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("return $abort(\"`withDefault`'s case matched no branch\");"),
        "got:\n{}",
        text
    );
}

/// A parameter written as a pattern emits the same way a `case` does — the IR holds it
/// as a single-branch match on the parameter ([`ir::CaseForm::Parameter`]) — so `first`
/// takes its parameter under [`ir::pattern_parameter`]'s name, `$0`, and its body is the
/// same scrutinee-then-bindings shape a `case` expression's is.
///
/// Mutation-checked by keeping `Construct::ParameterPattern`'s old refusal instead of
/// routing `CaseForm::Parameter` through `case_expression` too: `first` is then refused
/// rather than emitted.
#[test]
fn a_parameter_written_as_a_pattern_emits_as_a_single_branch_match() {
    let text = emitted(indoc! {r#"
        module Test exposing (first)

        first : (Int, Int) -> Int
        first (x, _) =
          x
    "#});

    assert!(text.contains("function first($0) {"), "got:\n{}", text);
    assert!(
        text.contains(
            "const $scrutinee = $0;\n  {\n    const x = $scrutinee[0];\n    return x;\n  }"
        ),
        "got:\n{}",
        text
    );
}

/// The tree of a parameter written as a pattern ends in the same `Fail` leaf a `case`'s
/// does, which no value reaches, since a head has to cover its type. The `$abort` it calls
/// describes itself as a parameter pattern, not a `case`, since that is what the source
/// actually wrote ([`ir::CaseForm::Parameter`]).
///
/// Mutation-checked by having `abort_description` ignore `form` and always build the
/// `case`-worded message: the assertion below then looks for text that is not there.
#[test]
fn the_fall_through_of_a_parameter_pattern_speaks_of_a_parameter_not_a_case() {
    let text = emitted(indoc! {r#"
        module Test exposing (Box, unwrap)

        type Box = Box Int

        unwrap : Box -> Int
        unwrap (Box n) =
          n
    "#});

    assert!(
        text.contains("return $abort(\"`unwrap`'s parameter pattern matched no branch\");"),
        "got:\n{}",
        text
    );
    assert!(!text.contains("case matched no branch"), "got:\n{}", text);
}

/// The same leaf of a declaration of several clauses speaks of its clauses.
///
/// Mutation-checked by having `abort_description` answer `CaseForm::Clauses` as it does
/// `CaseForm::Expression`: the text names a `case`.
#[test]
fn the_fall_through_of_several_clauses_speaks_of_clauses_not_a_case() {
    let text = emitted(indoc! {r#"
        module Test exposing (Flag, both)

        type Flag = On | Off

        both : Flag -> Flag -> Int
        both On _ = 1
        both Off _ = 2
    "#});

    assert!(
        text.contains("return $abort(\"`both`'s clauses matched no value\");"),
        "got:\n{}",
        text
    );
}

/// A module holding a declaration the typer could not check is refused rather than
/// emitted without it, whether the typer rejected the declaration or walked past it
/// because it names one that was
/// ([`Solved::UnboundName`](zelkova_compiler::typer::Solved::UnboundName)): `lift` does not
/// check, and `helper` calls it.
///
/// Mutation-checked by starting `emit`'s errors empty instead of from `ir.unchecked`:
/// the module is then emitted with `helper` missing.
#[test]
fn a_declaration_with_no_ir_is_refused() {
    let errors = refused_with_errors(indoc! {r#"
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

    // `NodeSpan`'s equality ignores the span, so this compares the variant and the name.
    assert_eq!(
        errors,
        ["helper", "lift"]
            .map(|name| Error::Unchecked {
                name: Name::new(name),
                span: NodeSpan::none(),
            })
            .to_vec()
    );
}

/// A module whose class has a derivation binding the typer could not check is refused, though
/// nothing derives the class and a class emits no code. `combine` names `helper`, which does
/// not check, so nothing about `combine` is checked.
///
/// Mutation-checked by not extending `emit`'s errors from `ir.unchecked_derivations`: the
/// refusal then names `helper` alone.
#[test]
fn a_derivation_binding_the_typer_could_not_check_is_refused() {
    let source = indoc! {r#"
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
    let errors: Vec<Error> = refused_with_errors(source)
        .into_iter()
        .filter(|error| !matches!(error, Error::Unchecked { .. }))
        .collect();

    match errors.as_slice() {
        [
            Error::UncheckedDerivation {
                class,
                member,
                binding,
                span,
            },
        ] => {
            assert_eq!(class, &Name::new("Eq"));
            assert_eq!(member, &Name::new("eq"));
            assert_eq!(binding, &Name::new("combine"));
            let start = position(source, "combine x y");
            assert_eq!(span.to_range().map(|range| range.start), Some(start));
        }
        other => panic!("expected the derivation binding refused, got {:?}", other),
    }
    assert_eq!(
        errors[0].message(),
        "the derivation of `eq` in the class `Eq` cannot be compiled to JavaScript, because the type checker could not check its binding `combine`"
    );
}

/// An `unsafe` facade emits a module that imports its companion under an alias and
/// re-exports its names: a two-parameter export is a plain function whose body is a
/// direct, saturated call to the companion, and a zero-parameter one (a facade
/// constant) is a `const` bound to the companion's value. Each value the companion hands
/// back is run through the predicate of its declared type, and the runtime's `$abort` is
/// called, naming the export, when it fails.
///
/// Mutation-checked by reverting `Emitter::facade_declaration` to build the function's
/// call one argument at a time (`$companion$add(a)(b)`) instead of the plain parameter list:
/// this test's `assert_eq!` then fails on the function's body. And by returning
/// `$returned` in place of `checked` in both arms: the text then has no check at all.
#[test]
fn an_unsafe_facade_re_exports_its_companion() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (add, pi)

        unsafe add : Int -> Int -> Int
        unsafe pi : Float
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort } from "../zelkova.mjs";
            import { add as $companion$add, pi as $companion$pi } from "./Test.companion.mjs";

            function add(a, b) {
              let $returned;
              try {
                $returned = $companion$add(a, b);
              } catch ($thrown) {
                return $abort("`Test.add`'s companion threw" + ($thrown instanceof Error ? ": " + $thrown.message : " a value that is not an `Error`"));
              }
              return typeof $returned === "bigint" && BigInt.asIntN(64, $returned) === $returned ? $returned : $abort("`Test.add`'s companion returned a value its declared type, `Int`, does not admit");
            }

            const pi = (($returned) => typeof $returned === "number" ? $returned : $abort("`Test.pi`'s companion returned a value its declared type, `Float`, does not admit"))($companion$pi);

            export { add, pi };
        "#}
    );
}

/// Only the call to a function's companion is inside the `try`: the check of its result
/// follows the `catch`, so the `$abort` a failed check calls is never one the `catch` sees,
/// and a facade constant, which is the companion's value and not a call, has no `try`.
///
/// Mutation-checked by emitting the `return` of the checked expression ahead of
/// `guarded_call`'s `try`, in `Emitter::facade_declaration`: the check is then before the
/// `catch` and the ordering assertion fails. And by removing the `try`/`catch` from
/// `guarded_call`, which fails the `try` count and every test above that pins the text.
#[test]
fn only_the_companion_call_is_inside_the_try() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (add, pi)

        unsafe add : Int -> Int -> Int
        unsafe pi : Float
    "#});

    let catch = text.find("} catch ($thrown) {").expect("a catch");
    let check = text.find("companion returned a value").expect("a check");
    assert!(
        catch < check,
        "the check is after the catch, got:\n{}",
        text
    );
    assert_eq!(text.matches("try {").count(), 1, "got:\n{}", text);
    assert_eq!(text.matches("catch").count(), 1, "got:\n{}", text);
}

/// A facade whose result is `()` calls its companion and returns `undefined` whatever
/// it answered, so nothing is checked and only a throw can fail it; a facade constant of type
/// `()` is `undefined`, its export still imported so a companion missing it fails to link
/// ([The unit value crosses as
/// `undefined`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-unit-value-crosses-as-undefined)).
///
/// Mutation-checked by deleting the `canonical::Type::Unit` branch at the top of
/// `Emitter::facade_declaration`: both declarations then check `$returned === undefined`
/// and import `$abort`.
#[test]
fn a_facade_result_of_unit_is_discarded_not_checked() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (log, nothing)

        unsafe log : Int -> ()
        unsafe nothing : ()
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort } from "../zelkova.mjs";
            import { log as $companion$log, nothing as $companion$nothing } from "./Test.companion.mjs";

            function log(a) {
              try {
                $companion$log(a);
              } catch ($thrown) {
                return $abort("`Test.log`'s companion threw" + ($thrown instanceof Error ? ": " + $thrown.message : " a value that is not an `Error`"));
              }
              return undefined;
            }

            const nothing = undefined;

            export { log, nothing };
        "#}
    );
}

/// A tuple result is an array of the tuple's length whose elements each pass their own
/// predicate; a `Char` is a string of exactly one code point, a `Bool` a boolean, and a
/// `()` nested inside the tuple — unlike a whole result of `()` — must be `undefined`.
///
/// Mutation-checked by dropping the `length` test from `Predicates::test`'s tuple arm,
/// and separately by making its `Unit` arm answer `true`: the text no longer matches
/// either time.
#[test]
fn a_tuple_result_is_checked_element_by_element() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (split)

        unsafe split : Int -> (Char, Bool, ())
    "#});

    assert!(
        text.contains(
            "return Array.isArray($returned) && $returned.length === 3 \
             && typeof $returned[0] === \"string\" \
             && $returned[0].length === ($returned[0].codePointAt(0) > 0xFFFF ? 2 : 1) \
             && $returned[0].isWellFormed() \
             && typeof $returned[1] === \"boolean\" \
             && $returned[2] === undefined ? $returned : $abort("
        ),
        "got:\n{}",
        text
    );
}

/// `lib` and a `facade` importing it, checked in that order, and the text the facade
/// emits with both modules' unions to read — as `compile_package` hands [`Unions`] every
/// module of the build.
fn facade_across(lib: &str, facade: &str) -> Result<String, Vec<Error>> {
    facade_over(lib, facade, |_| ())
}

/// [`facade_across`], with canonicalization told that every union of `lib` may cross
/// (`Interface::uncrossable_unions`), so a facade it would refuse reaches the emitter.
fn facade_unrefused(lib: &str, facade: &str) -> Result<String, Vec<Error>> {
    facade_over(lib, facade, |interface| {
        interface.uncrossable_unions.clear()
    })
}

/// [`facade_across`], with `lib`'s interface changed by `edit` before `facade` is checked
/// against it.
fn facade_over(
    lib: &str,
    facade: &str,
    edit: impl FnOnce(&mut Interface),
) -> Result<String, Vec<Error>> {
    let mut interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
    let lib = checked_against(lib, interfaces.clone());
    let mut interface = lib.to_interface(None);
    edit(&mut interface);
    interfaces.insert(lib.canonical.name.name().clone(), interface);
    let facade = checked_against(facade, interfaces);

    zelkova_js::emit(&facade, true, &Unions::of([&lib, &facade]))
}

/// A union result is decided by a function of the union's own, emitted into the facade:
/// it answers `false` for anything but an object, then reads `$` against every
/// constructor of the declaration — even when the declaring module exposes the type
/// without them, as `Shape` does here — checks each argument, read off `a`, `b`, …,
/// against the type its constructor declares, and answers `false` for a `$` naming no
/// constructor.
///
/// Mutation-checked by dropping the `default:` case `Predicates::union_function` pushes,
/// and separately by reading each argument off `field(index + 1)`: the text no longer
/// matches either time.
#[test]
fn a_union_result_is_checked_against_its_declaration() {
    let text = facade_across(
        indoc! {r#"
            module Shape exposing (Shape)

            type Shape
              = Circle Int
              | Rect Int Float
              | Empty
        "#},
        indoc! {r#"
            module foreign Test exposing (make)

            import Shape exposing (Shape)

            unsafe make : Int -> Shape
        "#},
    )
    .unwrap_or_else(|errors| panic!("expected the facade to emit, got {:?}", errors));

    assert!(
        text.contains(indoc! {r#"
            function $is$test_project$Shape$Shape($v0) {
              if (typeof $v0 !== "object" || $v0 === null) {
                return false;
              }
              switch ($v0.$) {
                case "Circle":
                  return typeof $v0.a === "bigint" && BigInt.asIntN(64, $v0.a) === $v0.a;
                case "Rect":
                  return typeof $v0.a === "bigint" && BigInt.asIntN(64, $v0.a) === $v0.a && typeof $v0.b === "number";
                case "Empty":
                  return true;
                default:
                  return false;
              }
            }

            function make(a) {
              let $returned;
              try {
                $returned = $companion$make(a);
              } catch ($thrown) {
                return $abort("`Test.make`'s companion threw" + ($thrown instanceof Error ? ": " + $thrown.message : " a value that is not an `Error`"));
              }
              return $is$test_project$Shape$Shape($returned) ? $returned : $abort("#}),
        "got:\n{}",
        text
    );
}

/// A union with a type variable takes one predicate per variable, which the call site
/// builds from the type the union is applied to. A recursive union's function calls
/// itself, rather than being built again, and threads its own variable's predicate
/// through; a constructor's last argument, when it is the union itself, is instead what
/// the function loops on.
///
/// Mutation-checked by deleting the `contains_key` early return in `Predicates::union`:
/// building `Tree` then recurses until the stack overflows, and the test aborts. And by
/// answering `false` in `ends_in_itself`, which calls the function on `$v0.c`.
#[test]
fn a_recursive_parameterised_union_calls_itself_with_its_variable() {
    let text = facade_across(
        indoc! {r#"
            module Tree exposing (Tree(..))

            type Tree a
              = Leaf
              | Node (Tree a) a (Tree a)
        "#},
        indoc! {r#"
            module foreign Test exposing (build)

            import Tree exposing (Tree)

            unsafe build : Int -> Tree Char
        "#},
    )
    .unwrap_or_else(|errors| panic!("expected the facade to emit, got {:?}", errors));

    assert!(
        text.contains(indoc! {r#"
            function $is$test_project$Tree$Tree($v0, $p0) {
              let $saved;
              let $steps = 0;
              let $period = 1;
              for (;;) {
                if (typeof $v0 !== "object" || $v0 === null || $v0 === $saved) {
                  return false;
                }
                if (++$steps === $period) {
                  $saved = $v0;
                  $period *= 2;
                  $steps = 0;
                }
        "#}),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            "if (!($is$test_project$Tree$Tree($v0.a, ($v1) => $p0($v1)) && $p0($v0.b))) {\n\
             \x20         return false;\n\
             \x20       }\n\
             \x20       $v0 = $v0.c;\n\
             \x20       continue;"
        ),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            "return $is$test_project$Tree$Tree($returned, ($v0) => typeof $v0 === \"string\" \
             && $v0.length === ($v0.codePointAt(0) > 0xFFFF ? 2 : 1) \
             && $v0.isWellFormed()) ? $returned : $abort("
        ),
        "got:\n{}",
        text
    );
}

/// The emitter's own guard behind canonicalization's refusal: a union no predicate can
/// decide — one of its constructors declares a function-typed argument — is refused where
/// its predicate would be built, naming the constructor, and a second facade declaration naming the same union is
/// refused too rather than calling a predicate that was never finished.
///
/// Mutation-checked by deleting the `self.functions.remove(&name)` in
/// `Predicates::union`: `second` then emits a call to an empty function and only `first`
/// is refused.
#[test]
fn a_union_holding_a_function_has_no_predicate() {
    let errors = facade_unrefused(
        indoc! {r#"
            module Handler exposing (Handler(..))

            type Handler
              = Handler (Int -> Int)
        "#},
        indoc! {r#"
            module foreign Test exposing (first, second)

            import Handler exposing (Handler)

            unsafe first : Int -> Handler
            unsafe second : Handler
        "#},
    )
    .expect_err("expected the facade to be refused");

    let refusal = |name: &str| Error::NoPredicate {
        name: Name::new(name),
        span: NodeSpan::none(),
        found: Unpredicated::Function,
        constructor: Some(test_qual("Handler.Handler")),
    };
    assert_eq!(errors, vec![refusal("first"), refusal("second")]);
}

/// A facade signature that names no record itself can still lead its result's predicate
/// to one, through the argument of a union's constructor, and the union's function decides
/// the record where it sits: the constructor's argument, `$v0.a`, is an object with exactly
/// the record's fields. This replaced the test that pinned the refusal, as `NoPredicate`,
/// of the same signature before a record had a predicate.
///
/// Mutation-checked by reading the record's fields off the union value itself, `$v0`,
/// instead of off the argument the record sits in (building `value` as `"$v0"` in
/// `union_function`): the text no longer matches.
#[test]
fn a_union_holding_a_record_is_checked_through_its_argument() {
    let text = facade_across(
        indoc! {r#"
            module Shape exposing (Shape(..))

            type Shape
              = Box { x : Int }
        "#},
        indoc! {r#"
            module foreign Test exposing (f)

            import Shape exposing (Shape)

            unsafe f : Int -> Shape
        "#},
    )
    .unwrap_or_else(|errors| panic!("expected the facade to emit, got {:?}", errors));

    assert!(
        text.contains(
            "    case \"Box\":\n      return typeof $v0.a === \"object\" && $v0.a !== null \
             && !Array.isArray($v0.a) && Reflect.ownKeys($v0.a).length === 1 \
             && Object.keys($v0.a).length === 1 && Object.hasOwn($v0.a, \"x\") \
             && typeof $v0.a.x === \"bigint\" \
             && BigInt.asIntN(64, $v0.a.x) === $v0.a.x;\n"
        ),
        "got:\n{}",
        text
    );
}

/// A union whose constructor holds a record holding a function type is refused by the
/// emitter's guard too, naming the constructor, as a union holding a function directly is:
/// the function type is found in the walk into the record.
///
/// Mutation-checked by testing none of a record's fields in the `Type::Record` arm of
/// `Predicates::test`: the facade then emits and `expect_err` fails.
#[test]
fn a_union_holding_a_record_holding_a_function_has_no_predicate() {
    let errors = facade_unrefused(
        indoc! {r#"
            module Shape exposing (Shape(..))

            type Shape
              = Box { run : Int -> Int }
        "#},
        indoc! {r#"
            module foreign Test exposing (f)

            import Shape exposing (Shape)

            unsafe f : Int -> Shape
        "#},
    )
    .expect_err("expected the facade to be refused");

    assert_eq!(
        errors,
        vec![Error::NoPredicate {
            name: Name::new("f"),
            span: NodeSpan::none(),
            found: Unpredicated::Function,
            constructor: Some(test_qual("Shape.Box")),
        }]
    );
}

/// The text an effectful facade `source` emits as, with `Task`, `Failure` and `Result` in
/// the build.
fn emitted_effectful(source: &str) -> String {
    emit(&checked_against(
        source,
        HashMap::from([
            basics_interface(),
            char_interface(),
            maybe_interface(),
            task_interface(),
            result_interface(),
        ]),
    ))
}

/// A facade signature not marked `unsafe` declares an effect: its forwarding code builds a
/// `Task` whose run function calls the runtime's `$effect` with a function calling the
/// companion, the predicate of the payload, the export's name and the continuation. Nothing
/// calls the companion when the `Task` is built, and the predicate is the payload's `Int`,
/// not `Task (Result Failure Int)`'s.
///
/// Mutation-checked by matching `marked_unsafe: _` and skipping the payload lookup in
/// `Emitter::facade_declaration`: `add` is then taken for an `unsafe` facade, which calls the
/// companion directly and `Err`s on the `Task` no predicate decides.
#[test]
fn an_effectful_facade_builds_a_task_that_calls_effect() {
    let text = emitted_effectful(indoc! {r#"
        module foreign Test exposing (add)

        import Task exposing (Task, Failure)

        add : Int -> Int -> Task (Result Failure Int)
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $effect } from "../zelkova.mjs";
            import { add as $companion$add } from "./Test.companion.mjs";

            function add(a, b) {
              return {$: "Task", a: ($k) => $effect(() => $companion$add(a, b), ($returned) => typeof $returned === "bigint" && BigInt.asIntN(64, $returned) === $returned, "Test.add", $k)};
            }

            export { add };
        "#}
    );
}

/// A `()` payload has no predicate: `$effect` is handed `null`, and discards whatever the
/// companion returns.
///
/// Mutation-checked by building the predicate for a `()` payload too: the check then
/// reads `$returned === undefined` where `null` is expected.
#[test]
fn an_effectful_facade_with_a_unit_payload_passes_no_predicate() {
    let text = emitted_effectful(indoc! {r#"
        module foreign Test exposing (log)

        import Task exposing (Task, Failure)

        log : Int -> Task (Result Failure ())
    "#});

    assert!(
        text.contains("$effect(() => $companion$log(a), null, \"Test.log\", $k)"),
        "expected `null` in place of a predicate, got:\n{}",
        text
    );
}

/// A facade constant naming a `Task` is one module-level `Task`, and its companion export is
/// called, with no arguments, inside the run function — each time the `Task` runs.
///
/// Mutation-checked by emitting an arity-zero effectful facade with the `unsafe` constant's
/// shape (the companion export named, not called): the `$companion$now()` call goes missing.
#[test]
fn an_effectful_facade_constant_is_one_task_whose_companion_is_called_when_run() {
    let text = emitted_effectful(indoc! {r#"
        module foreign Test exposing (now)

        import Task exposing (Task, Failure)

        now : Task (Result Failure Int)
    "#});

    assert!(
        text.contains("const now = {$: \"Task\", a: ($k) => $effect(() => $companion$now(), "),
        "expected a module-level `Task` calling the companion with no arguments, got:\n{}",
        text
    );
}

/// An `unsafe` facade in the same module as an effectful one keeps its direct call: only the
/// unmarked signature gets the `Task`.
///
/// Mutation-checked by wrapping every facade declaration in `$effect`: `safe` then returns a
/// `Task`.
#[test]
fn an_unsafe_facade_beside_an_effectful_one_is_not_wrapped() {
    let text = emitted_effectful(indoc! {r#"
        module foreign Test exposing (safe, effectful)

        import Task exposing (Task, Failure)

        unsafe safe : Int -> Int
        effectful : Int -> Task (Result Failure Int)
    "#});

    assert!(
        text.contains(
            "function safe(a) {\n  let $returned;\n  try {\n    $returned = $companion$safe(a);"
        ),
        "expected `safe` to call its companion directly, got:\n{}",
        text
    );
    assert!(text.contains("function effectful(a) {\n  return {$: \"Task\""));
}

/// The errors a facade module fails to emit with once `edit` has changed its canonical module.
/// Canonicalization refuses each shape these tests need before the backend sees it, so the
/// module is checked as a valid `unsafe` facade and then edited by hand.
fn refused_after(edit: impl FnOnce(&mut CheckedModule)) -> Vec<Error> {
    let mut module = checked(indoc! {r#"
        module foreign Test exposing (add)

        unsafe add : Int -> Int -> Int
    "#});
    edit(&mut module);
    match zelkova_js::emit(&module, true, &unions_of(&module)) {
        Ok(text) => panic!("expected the module to be refused, got:\n{}", text),
        Err(errors) => errors,
    }
}

/// A facade signature not marked `unsafe` whose result is not `Task (Result Failure a)` has no
/// payload to check, and is refused as `NotAnEffect`, naming the value and blaming the
/// signature's mark. `Int -> Int -> Int` unmarked is what canonicalization refuses first, so the
/// mark is cleared by hand.
///
/// Mutation-checked by dropping the `NotAnEffect` push from `effectful_result_payload`'s `None`
/// arm: no error is reported and this goes red.
#[test]
fn an_unmarked_facade_signature_that_is_not_a_task_is_refused_as_not_an_effect() {
    let errors = refused_after(|module| {
        if let Some(Value::TypedValue { marked_unsafe, .. }) =
            module.canonical.values.get_mut(&Name::new("add"))
        {
            *marked_unsafe = false;
        }
    });

    // `NodeSpan`'s equality ignores the span, so this compares the variant and the name.
    assert_eq!(
        errors,
        vec![Error::NotAnEffect {
            name: Name::new("add"),
            span: NodeSpan::none(),
        }]
    );
    assert_eq!(
        errors[0].message(),
        "`add` is not marked `unsafe`, and its result is not `Task (Result Failure a)`, so no wrapper can be built for it"
    );
}

/// A facade declaration the canonical module holds no signature for is refused as
/// `NoSignature`, whose message claims nothing about an `unsafe` mark or a `Task`, since there
/// is no signature to read either from.
///
/// Mutation-checked by pushing `NotAnEffect` at the `_` arm again: the variant assertion goes
/// red.
#[test]
fn a_facade_declaration_with_no_signature_is_refused_as_no_signature() {
    let errors = refused_after(|module| {
        module.canonical.values.remove(&Name::new("add"));
    });

    assert_eq!(
        errors,
        vec![Error::NoSignature {
            name: Name::new("add"),
            span: NodeSpan::none(),
        }]
    );
    assert_eq!(
        errors[0].message(),
        "the facade declaration `add` has no type signature, so its boundary cannot be built"
    );
}

/// A facade with no companion for the target being built is refused, naming the facade
/// and the target — the caller says so through `emit`'s `has_companion` parameter,
/// since `emit` has no path of its own to check a companion's presence with.
///
/// Mutation-checked by dropping the `!has_companion` half of the `emit` guard: this
/// then emits `add`'s forwarding code instead of refusing.
#[test]
fn a_facade_with_no_companion_is_refused() {
    let errors = refused_without_companion(indoc! {r#"
        module foreign Test exposing (add)

        unsafe add : Int -> Int -> Int
    "#});

    assert_eq!(
        errors,
        vec![Error::MissingCompanion {
            module: Name::new("Test"),
            target: "javascript",
        }]
    );
}

/// An exposed operator exports the function it stands for, even when the header does
/// not name the function itself.
///
/// Mutation-checked by dropping the `ExportType::Infix` half of `exports`' filter: `add`
/// then goes unexported.
#[test]
fn an_exposed_operator_exports_its_function() {
    let text = emitted(indoc! {r#"
        module Test exposing ((+++))

        infix left 6 (+++) = add

        add : Int -> Int -> Int
        add a b =
          a
    "#});

    assert!(text.ends_with("export { add };\n"), "got:\n{}", text);
}

/// `()` as an expression emits as `undefined`
/// ([The unit value crosses as
/// `undefined`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-unit-value-crosses-as-undefined)).
///
/// Mutation-checked by reverting `Emitter::expression`'s `TypedTermKind::Unit` arm to
/// call `self.unsupported(Construct::Unit, term.span)`: the module is then refused
/// instead of emitted.
#[test]
fn a_unit_value_emits_as_undefined() {
    let text = emitted(indoc! {r#"
        module Test exposing (nothingUseful)

        nothingUseful : ()
        nothingUseful =
          ()
    "#});

    assert!(
        text.contains("const nothingUseful = undefined;"),
        "got:\n{}",
        text
    );
}

/// `()` as a pattern — a parameter, as `always` writes it, or a `case` branch, as
/// `viaCase` writes it — tests nothing and binds nothing: `decision_tree` already
/// lowers it to a [`Decision::Leaf`] with no test ahead of it, so both declarations
/// return their body unconditionally.
///
/// Mutation-checked by restoring the deleted `unit_pattern` loop at the top of
/// `Emitter::case_expression`: both declarations are then refused instead of emitted.
#[test]
fn a_unit_pattern_emits_with_no_test() {
    let text = emitted(indoc! {r#"
        module Test exposing (Flag(..), always, viaCase)

        type Flag
          = On
          | Off

        always : () -> Flag
        always () =
          On

        viaCase : () -> Flag
        viaCase u =
          case u of
            () ->
              Off
    "#});

    assert!(
        text.contains("function always($0) {\n  return (() => {\n  const $scrutinee = $0;\n  {\n    return $test_project$Test$On;\n  }\n})();\n}"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("function viaCase(u) {\n  return (() => {\n  const $scrutinee = u;\n  {\n    return $test_project$Test$Off;\n  }\n})();\n}"),
        "got:\n{}",
        text
    );
}

/// A `()` written as a tuple's element emits the same way as one at the top of a
/// pattern: no test, no binding for it, and the tuple's other element bound as usual.
///
/// Mutation-checked the same way as
/// [`a_unit_pattern_emits_with_no_test`]: restoring the deleted `unit_pattern` loop at
/// the top of `Emitter::case_expression` refuses `second` too, since that loop walks a
/// pattern to any depth and `()` here is nested inside the tuple rather than at the
/// top.
#[test]
fn a_nested_unit_pattern_emits_with_no_test() {
    let text = emitted(indoc! {r#"
        module Test exposing (second)

        second : (Int, ()) -> Int
        second (x, ()) =
          x
    "#});

    assert!(
        text.contains(
            "const $scrutinee = $0;\n  {\n    const x = $scrutinee[0];\n    return x;\n  }"
        ),
        "got:\n{}",
        text
    );
}

/// A binding named `undefined` is mangled to `$undefined`, so declaring one does not
/// change what a `()` elsewhere in the module reads as: without the mangling, `const
/// undefined = 1n;` would shadow the global for the rest of the module, and
/// `nothingUseful`'s `()` would read `1n` rather than the one value `()` has.
///
/// Mutation-checked by dropping `"undefined"` from `RESERVED`: the binding then emits
/// as `const undefined = 1n;`, which this test's `assert!` no longer finds.
#[test]
fn a_binding_named_undefined_is_mangled() {
    let text = emitted(indoc! {r#"
        module Test exposing (undefined, nothingUseful)

        undefined : Int
        undefined =
          1

        nothingUseful : ()
        nothingUseful =
          ()
    "#});

    assert!(text.contains("const $undefined = 1n;"), "got:\n{}", text);
    assert!(
        text.contains("const nothingUseful = undefined;"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("export { nothingUseful, $undefined as undefined };"),
        "got:\n{}",
        text
    );
}

/// `std/core`'s `Task` module emits as it stands: `succeed`, `map` and `andThen` are exported,
/// with the member of `Eq Failure`'s instance and nothing else (`Done`'s helpers and the `Task`
/// constructor stay inside), and each
/// helper that would hand off to a run function or a continuation returns a `Bounce`
/// of that call instead of making it.
///
/// Whether the emitted chain *runs* is not checked here: `tests/js/SequencingChecks.mjs` runs
/// `andThen`'s under `node`.
///
/// Mutation-checked by making `Task.zel`'s `succeedRun` call `k a` directly instead of
/// returning `Bounce (callWith k a)`, and `andThenContinue` call `next k` directly: the
/// assertion naming that helper goes red.
#[test]
fn std_cores_task_module_emits_with_every_handoff_a_bounce() {
    let source = include_str!("../../../std/core/src/Task.zel");
    let core = PackageName::new("zelkova-core").unwrap();
    let mut modules = core_basics_modules();
    let interfaces = core_basics_interfaces();
    modules.push(
        check_module(&core, &interfaces, &parse_source(source))
            .unwrap_or_else(|error| panic!("expected Task.zel to check, got {:?}", error)),
    );
    // `Task` declares `Eq Failure`, whose `eq` calls `Eq String`'s, which `Basics` declares: the
    // reference is resolved once the two modules are read together.
    specialise_all(&mut modules).expect("Task and the modules it imports specialise");
    let module = modules.last().expect("Task was pushed");

    let text = emit(module);

    assert!(
        text.contains(
            "export { andThen, map, succeed, $instance$zelkova_core$Basics$Eq$zelkova_core$Task$Failure$eq };"
        ),
        "expected exactly `andThen`, `map`, `succeed` and the `Eq Failure` member exported, got:\n{}",
        text
    );
    let helpers = [
        "succeedRun",
        "mapRun",
        "mapContinue",
        "andThenRun",
        "andThenContinue",
    ];
    for helper in helpers {
        let start = text
            .find(&format!("function {}(", helper))
            .unwrap_or_else(|| panic!("`{}` should be emitted, got:\n{}", helper, text));
        let body = &text[start..];
        let body = &body[..body.find("\n}").unwrap_or(body.len())];
        assert!(
            body.contains("return {$: \"Bounce\", a: "),
            "`{}` should return a `Bounce`, got:\n{}",
            helper,
            body
        );
    }
}

/// The module `source` canonicalizes and types to beside its errors, which here are the
/// error of a name that did not resolve: such a module still has a typed tree, and a
/// hole in it.
fn checked_with_a_hole(source: &str) -> CheckedModule {
    let interfaces = HashMap::from([basics_interface()]);
    match zelkova_compiler::check_module_recovering(
        &test_package(),
        &interfaces,
        &parse_source(source),
    ) {
        zelkova_compiler::dependencies::Outcome::Module(module, errors) => {
            assert!(!errors.is_empty(), "expected the hole's error");
            module
        }
        zelkova_compiler::dependencies::Outcome::Failed(error) => {
            panic!("expected a module beside its errors, got {:?}", error)
        }
    }
}

/// A hole is refused by name: `g` is typed, so it is no unchecked declaration, and
/// emitting it is what has to refuse the name that did not resolve, with a caret under
/// it.
///
/// Mutation-checked by emitting `undefined` for a `TypedTermKind::Hole` in
/// `Emitter::expression`: the module is then emitted.
#[test]
fn a_hole_is_refused_by_name() {
    let source = indoc! {r#"
        module Test exposing (g)

        f : Int -> Int
        f x = x

        g : Int
        g = f nope
    "#};
    let module = checked_with_a_hole(source);
    assert!(
        module.ir.unchecked.is_empty(),
        "got {:?}",
        module.ir.unchecked
    );

    match zelkova_js::emit(&module, true, &unions_of(&module)) {
        Ok(text) => panic!("expected the hole to be refused, got:\n{}", text),
        Err(errors) => match errors.as_slice() {
            [
                Error::Unsupported {
                    construct: Construct::Hole,
                    declaration,
                    span,
                },
            ] => {
                assert_eq!(declaration, &Name::new("g"));
                let start = position(source, "nope");
                assert_eq!(span.to_range(), Some(start..start + "nope".len()));
            }
            other => panic!("expected one refused hole, got {:?}", other),
        },
    }
}

/// A `case` whose pattern is a constructor that did not resolve is refused before its
/// decision tree is built, with a caret under the pattern.
///
/// Mutation-checked by removing the check for a pattern hole from
/// `Emitter::case_expression`: the tree treats the hole as a wildcard, and the module is
/// emitted.
#[test]
fn a_case_matching_a_pattern_hole_is_refused() {
    let source = indoc! {r#"
        module Test exposing (h)

        h : Int -> Int
        h x =
          case x of
            Nope y -> y
    "#};
    let module = checked_with_a_hole(source);

    match zelkova_js::emit(&module, true, &unions_of(&module)) {
        Ok(text) => panic!("expected the pattern hole to be refused, got:\n{}", text),
        Err(errors) => match errors.as_slice() {
            [
                Error::Unsupported {
                    construct: Construct::Hole,
                    span,
                    ..
                },
            ] => {
                let start = position(source, "Nope y");
                assert_eq!(span.to_range(), Some(start..start + "Nope y".len()));
            }
            other => panic!("expected one refused hole, got {:?}", other),
        },
    }
}

// ── `let` ─────────────────────────────────────────────────────────────────────

/// A `let` that is the body of a function is a block of it: the functions first, whichever
/// group holds them, then the values in dependency order, then the `return`. `odd` is
/// annotated, so the cycle of `even` and `odd` is two groups; `start` calls into it; and `m`,
/// written last, is what `even` reads, so its group is ahead of theirs. `unused` is evaluated
/// all the same.
///
/// Mutation-checked by pushing functions and values onto one list in the order of the groups in
/// `Emitter::let_statements`: `const m` stands ahead of the functions and the text no longer
/// matches; and by emitting the `let`'s statements without the block in `Emitter::let_block`.
#[test]
fn a_let_is_a_block_of_functions_then_values() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        type Nat
          = Zero
          | Succ Nat

        f : Nat -> Nat
        f n =
          let
            start =
              even m

            unused =
              odd m

            even x =
              odd m

            odd : Nat -> Nat
            odd x =
              even x

            m =
              Succ n
          in
          start
    "#});

    assert!(
        text.contains(indoc! {r#"
            function f(n) {
              {
                function even(x) {
                  return odd(m);
                }
                function odd(x) {
                  return even(x);
                }
                const m = {$: "Succ", a: n};
                const start = even(m);
                const unused = odd(m);
                return start;
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A `let` that is an operand is the body of an immediately invoked arrow function, and so is
/// one that is a parameterless binding's whole value; one nested in the expression after `in`
/// is a block of the outer one's statements, so that its `n` is not the `n` its value names.
///
/// Mutation-checked by emitting a nested `let`'s statements without a block of its own in
/// `Emitter::let_block`: the text no longer matches, and `n` is declared twice in one scope.
#[test]
fn a_let_in_an_expression_is_invoked_where_it_stands() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        pair : (Int, Int)
        pair =
          (let n = 1 in let m = n in let n = 2 in m, 3)

        whole : Int
        whole =
          let n = 1 in n
    "#});

    assert!(
        text.contains(indoc! {r#"
            const pair = [(() => {
              const n = 1n;
              {
                const m = n;
                {
                  const n = 2n;
                  return m;
                }
              }
            })(), 3n];
            const whole = (() => {
              const n = 1n;
              return n;
            })();
        "#}),
        "got:\n{}",
        text
    );
}

/// A destructuring binding is one `const` for the value it takes apart, evaluated once, and one
/// per variable, read straight off it: a tuple's element, a constructor's argument and a
/// record's field, at any depth, and with no test, since the pattern cannot fail. One that binds
/// nothing is still evaluated.
///
/// Mutation-checked by having `Emitter::destructured` answer `None`: each variable is then an
/// immediately invoked `case`, with an `$abort` for the constructor.
#[test]
fn a_destructuring_let_reads_each_variable_off_one_value() {
    let source = indoc! {r#"
        module Test exposing ()

        type Box a
          = Box a

        g : Int -> (Int, Box { x : Int, y : Int })
        g n =
          (n, Box { x = n, y = n })

        f : Int -> Int
        f n =
          let
            (a, Box { x, y = b }) = g n
            _ = g a
          in
          b
    "#};
    let text = emitted(source);

    // The number in `$let…` is the type checker's, and only says which value is which.
    let first = position(&text, "$let");
    let first = &text[first..first + text[first..].find(' ').unwrap()];
    let last = text.rfind("$let").unwrap();
    let last = &text[last..last + text[last..].find(' ').unwrap()];
    assert_ne!(first, last);
    let text = text.replace(first, "$let1").replace(last, "$let2");

    assert!(
        text.contains(indoc! {r#"
            function f(n) {
              {
                const $let1 = g(n);
                const a = $let1[0];
                const x = $let1[1].a.x;
                const b = $let1[1].a.y;
                const $let2 = g(a);
                return b;
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A pattern that binds no variable reads its value once more and tests nothing, whether it
/// is a tuple or a constructor's.
///
/// Mutation-checked by having `Emitter::destructured` answer `None` where no leaf binding is
/// the body's name: each is then an immediately invoked `case`, with an `$abort` for the
/// constructor.
#[test]
fn a_let_pattern_with_no_variable_evaluates_its_value_once() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        type Box a
          = Box a

        g : Int -> (Int, Box Int)
        g n =
          (n, Box n)

        f : Int -> Int
        f n =
          let
            (_, Box _) = g n
          in
          n
    "#});

    assert_eq!(text.matches("= g(n)").count(), 1, "got:\n{}", text);
    let body = &text[position(&text, "function f(n)")..];
    let body = &body[..position(body, "return n;")];
    let lines: Vec<&str> = body.lines().map(str::trim).skip(2).collect();
    match lines.as_slice() {
        [value, again, ""] | [value, again] => {
            let value = value
                .strip_prefix("const ")
                .and_then(|line| line.strip_suffix(" = g(n);"))
                .unwrap_or_else(|| panic!("got:\n{}", text));
            assert!(again.ends_with(&format!(" = {value};")), "got:\n{}", text);
        }
        _ => panic!("got:\n{}", text),
    }
}

/// A `let`-bound function has as many parameters as its binding and the lambdas straight under
/// it take, a call with all of them is direct, and any other use is `$curry`'d. A name bound
/// inside that hides it, a lambda's parameter here, is called one argument at a time.
///
/// Mutation-checked by leaving `$curry` out of `Emitter::value`'s `Local` arm; by dropping the
/// `scoped` call from `Emitter::expression`'s `Fun` arm, after which the lambda's is
/// `pick(1n, 2n)`; and by having `Emitter::local_arity` answer `None`, after which every call is
/// one argument at a time.
#[test]
fn a_let_bound_function_is_called_directly_when_every_argument_is_there() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        f : (((Int -> Int -> Int) -> Int) -> Int) -> (Int, Int -> Int, Int)
        f k =
          let
            pick a =
              \b -> a
          in
          (pick 1 2, pick 1, k (\pick -> pick 1 2))
    "#});

    assert!(
        text.contains(indoc! {r#"
            function f(k) {
              {
                function pick(a, b) {
                  return a;
                }
                return [pick(1n, 2n), $curry(pick, 2)(1n), k((pick) => pick(1n)(2n))];
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// Each name that hides a two-parameter `let`-bound function is a value again: a parameter of
/// another `let`-bound function, a `case` branch's variable, a destructuring one's and an
/// inner `let`'s. Outside each, the function is itself.
///
/// Mutation-checked by dropping each of the other three `scoped` uses in turn — the parameters'
/// and the bindings' in `Emitter::let_statements`, and the leaf's in `Emitter::decision`.
#[test]
fn a_name_that_hides_a_let_bound_function_is_a_value() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        f : (Int -> Int -> Int) -> Int
        f g =
          let
            h a b = a
            parameter h = h 1 2
            branch p = case p of h -> h 3 4
            inner = let h = g in h 5 6
            pattern = let (h, _) = (g, 0) in h 7 8
          in
          h 9 0
    "#});

    for call in [
        "h(1n)(2n)",
        "h(3n)(4n)",
        "h(5n)(6n)",
        "h(7n)(8n)",
        "h(9n, 0n)",
    ] {
        position(&text, call);
    }
}

/// A lambda whose parameter repeats its function's name for one is not merged into the
/// function, since a JavaScript function's parameters may not repeat; two `_` are two names.
///
/// Mutation-checked by dropping the `break` in `local_function`: `f` is then `f(x, x)`.
#[test]
fn a_let_bound_functions_parameters_never_repeat() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        g : Int -> Int
        g n =
          let
            f x = \x -> x
            second _ _ y = y
          in
          second 1 2 (f 1 n)
    "#});

    assert!(
        text.contains(indoc! {r#"
            function g(n) {
              {
                function f(x) {
                  return (x) => x;
                }
                function second($_0, $_1, y) {
                  return y;
                }
                return second(1n, 2n, f(1n)(n));
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A `let` on the path to a self tail call is a block of the loop, whose last statements are
/// the call's; a binding's value is not on that path. The loop holds a function, so each
/// iteration has parameters of its own for it to keep.
///
/// Mutation-checked by dropping `has_tail_call`'s `Let` arm: the declaration is not a loop; and
/// by passing `false` for `tail` in `Emitter::tail`'s `Let` arm: the call is a `return`.
#[test]
fn a_let_on_the_path_to_a_self_tail_call_is_statements_of_the_loop() {
    let text = emitted(indoc! {r#"
        module Test exposing ()

        type Nat
          = Zero
          | Succ Nat

        count : (Nat -> Nat) -> Nat -> Nat
        count k n =
          case n of
            Zero ->
              let last = k n in last

            Succ m ->
              let
                next x =
                  k (Succ x)
              in
              count next m
    "#});

    assert!(
        text.contains(indoc! {r#"
            function count($loop0, $loop1) {
              let $next0, $next1;
              for (;; $loop0 = $next0, $loop1 = $next1) {
                const k = $loop0, n = $loop1;
                {
                  const $scrutinee = n;
                  if ($scrutinee.$ === "Zero") {
                    {
                      {
                        const last = k(n);
                        return last;
                      }
                    }
                  } else {
                    if ($scrutinee.$ === "Succ") {
                      {
                        const m = $scrutinee.a;
                        {
                          function next(x) {
                            return k({$: "Succ", a: x});
                          }
                          $next0 = next;
                          $next1 = m;
                          continue;
                        }
                      }
                    } else {
                      return $abort("`count`'s case matched no branch");
                    }
                  }
                }
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A function of no arguments whose body calls the declaration in tail position is not a function
/// where the only calls of it are in tail position too: they break out of a labelled block, and
/// the body stands after it, in the loop. An operand that calls it needs the function as well.
///
/// Mutation-checked by dropping the test for a `Local` head in `Emitter::tail_call`: each `break`
/// is an assignment to `$next0`; and by leaving `reference.name` out of `Emitter::read` in
/// `Emitter::application`: `both` has no function `go`.
#[test]
fn a_tail_call_of_a_function_that_takes_nothing_is_a_jump_to_its_body() {
    let text = emitted(indoc! {r#"
        module Test exposing (jump, both)

        type Nat
          = Zero
          | Succ Nat

        jump : Bool -> Nat -> Nat
        jump b n =
          let
            go _ =
              jump True n
          in
          if b then n else go ()

        both : Bool -> Nat -> Nat
        both b n =
          let
            go _ =
              both True n
          in
          if b then Succ (go ()) else go ()
    "#});

    assert_eq!(
        function_of(&text, "jump"),
        indoc! {r#"
            function jump($loop0, $loop1) {
              let $next0, $next1;
              for (;; $loop0 = $next0, $loop1 = $next1) {
                const b = $loop0, n = $loop1;
                {
                  $jump0: {
                    if (b) {
                      return n;
                    } else {
                      break $jump0;
                    }
                  }
                  $next0 = true;
                  $next1 = n;
                  continue;
                }
              }
            }
        "#}
    );
    assert_eq!(
        function_of(&text, "both"),
        indoc! {r#"
            function both($loop0, $loop1) {
              let $next0, $next1;
              for (;; $loop0 = $next0, $loop1 = $next1) {
                const b = $loop0, n = $loop1;
                {
                  function go($_0) {
                    return both(true, n);
                  }
                  $jump0: {
                    if (b) {
                      return {$: "Succ", a: go(undefined)};
                    } else {
                      break $jump0;
                    }
                  }
                  $next0 = true;
                  $next1 = n;
                  continue;
                }
              }
            }
        "#}
    );
}

/// A function of no arguments that no tail call reaches is a function, whatever its body holds,
/// beside another path that calls the declaration.
///
/// Mutation-checked by keeping the label whether or not a call reached it in
/// `Emitter::jumping_let` (the `filter` dropped): the body stands after a block nothing breaks
/// out of.
#[test]
fn a_function_that_takes_nothing_and_that_no_tail_call_reaches_is_a_function() {
    let text = emitted(indoc! {r#"
        module Test exposing (operand)

        type Nat
          = Zero
          | Succ Nat

        operand : Bool -> Nat -> Nat
        operand b n =
          let
            go _ =
              operand True n
          in
          if b then Succ (go ()) else operand True (Succ n)
    "#});

    assert_eq!(
        function_of(&text, "operand"),
        indoc! {r#"
            function operand($loop0, $loop1) {
              let $next0, $next1;
              for (;; $loop0 = $next0, $loop1 = $next1) {
                const b = $loop0, n = $loop1;
                {
                  function go($_0) {
                    return operand(true, n);
                  }
                  {
                    if (b) {
                      return {$: "Succ", a: go(undefined)};
                    } else {
                      $next0 = true;
                      $next1 = {$: "Succ", a: n};
                      continue;
                    }
                  }
                }
              }
            }
        "#}
    );
}

/// A destructuring `let` whose constructor did not resolve is refused, with a caret under the
/// pattern, rather than read as if the constructor were one.
///
/// Mutation-checked by dropping the check for a hole in `Emitter::destructured`: the module is
/// emitted.
#[test]
fn a_let_pattern_that_did_not_resolve_is_refused() {
    for source in [
        indoc! {r#"
            module Test exposing ()

            h : (Int, Int) -> Int
            h p =
              let (x, Nope) = p in x
        "#},
        indoc! {r#"
            module Test exposing ()

            h : (Int, Int) -> Int
            h p =
              let (_, Nope) = p in 1
        "#},
    ] {
        let module = checked_with_a_hole(source);

        let errors = zelkova_js::emit(&module, true, &unions_of(&module))
            .expect_err("expected the pattern hole to be refused");
        let start = position(source, "Nope");
        assert!(
            errors.iter().any(|error| matches!(
                error,
                Error::Unsupported { construct: Construct::Hole, span, .. }
                    if span.to_range() == Some(start..start + "Nope".len())
            )),
            "got {:?}",
            errors
        );
    }
}

/// Every `let` more, nested in a value, in a function and after `in`, costs the same text as
/// the one before it, indentation aside: nothing is written twice.
///
/// Mutation-checked by emitting a binding's value twice in `Emitter::let_statements`, one of
/// them in a comment.
#[test]
fn a_nested_let_costs_the_text_of_one_let() {
    let size = |depth: usize| {
        let nested = (0..depth).fold("n".to_string(), |inner, _| {
            format!("(let a = {inner} in let f x = a in let (b, c) = (f a, a) in b)")
        });
        let text = emitted(&format!(
            "module Test exposing ()\n\ng : Int -> Int\ng n =\n  {nested}\n"
        ));
        // The number in `$let…` has as many digits as the module has types.
        text.chars()
            .filter(|c| !c.is_whitespace() && !c.is_ascii_digit())
            .count()
    };

    assert_eq!(size(4) - size(2), size(6) - size(4));
    assert_eq!(size(4) - size(2), size(12) - size(10));
}

// ── Records ───────────────────────────────────────────────────────────────────

/// A record is a plain object keyed by its labels, with no `$`, whose fields stand in the
/// order the source wrote them — `b` before `a` here, which is not label order — since an
/// object literal evaluates its entries as they stand. This is what the refusal of
/// `Construct::Record` was replaced by.
///
/// Mutation-checked by emitting the fields in label order (sorting `fields` in
/// `Emitter::record_fields`): `b` and `a` swap and the text no longer matches; and by
/// emitting a `$: "Record"` entry ahead of them.
#[test]
fn a_record_is_an_object_of_its_fields_in_the_order_written() {
    let text = emitted(indoc! {r#"
        module Test exposing (make)

        make : Int -> { a : Int, b : Int }
        make n =
          { b = n, a = 1 }
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function make(n) {
              return {b: n, a: 1n};
            }

            export { make };
        "#}
    );
}

/// A label is a property name and never a binding's: a reserved word is not renamed (`new`
/// is `{new: …}` and `r.new`, not `$new`), a name every object inherits is the
/// record's own field, and a label that is not a bare ASCII identifier is a string-literal
/// key and a bracketed read. The record pattern's shorthand binds the *value* `new` under
/// the binding's own name, `$new`, and reads the label.
///
/// Mutation-checked by applying `mangle` to the label in `key` and `property`: `new` is
/// emitted as `$new` and the text goes red; and by making `is_bare_property` answer `true`
/// for every label: `café` is emitted bare and the text goes red.
#[test]
fn a_label_is_the_property_it_is_whatever_it_is_called() {
    let text = emitted(indoc! {r#"
        module Test exposing (make, read, accent, bind)

        make : Int -> { new : Int, constructor : Int, toString : Int }
        make n =
          { new = n, constructor = n, toString = n }

        read : { new : Int, constructor : Int, toString : Int } -> Int
        read r =
          r.toString

        accent : Int -> Int
        accent n =
          { café = n }.café

        bind : { new : Int } -> Int
        bind { new } =
          new
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function accent(n) {
              return {"café": n}["café"];
            }

            function bind($0) {
              return (() => {
              const $scrutinee = $0;
              {
                const $new = $scrutinee.new;
                return $new;
              }
            })();
            }

            function make(n) {
              return {new: n, constructor: n, toString: n};
            }

            function read(r) {
              return r.toString;
            }

            export { accent, bind, make, read };
        "#}
    );
}

/// An access is a property read, and a chain of them is a chain of reads. The record read
/// is parenthesised only where it is a conditional.
///
/// Mutation-checked by emitting `r.x` as `r["x"]` for every label (`property` always
/// bracketing): `read` and `chained` go red; and by dropping `If` from the parenthesised
/// forms of `Emitter::operand`: `chosen` is emitted as `c ? r : s.x`, which reads `s.x` and
/// not the chosen record.
#[test]
fn an_access_is_a_property_read() {
    let text = emitted(indoc! {r#"
        module Test exposing (read, chained, called, chosen)

        read : { x : Int } -> Int
        read r =
          r.x

        chained : { centre : { x : Int } } -> Int
        chained r =
          r.centre.x

        make : Int -> { x : Int }
        make n =
          { x = n }

        called : Int -> Int
        called n =
          (make n).x

        chosen : Bool -> { x : Int } -> { x : Int } -> Int
        chosen c r s =
          (if c then r else s).x
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function called(n) {
              return make(n).x;
            }

            function chained(r) {
              return r.centre.x;
            }

            function chosen(c, r, s) {
              return (c ? r : s).x;
            }

            function make(n) {
              return {x: n};
            }

            function read(r) {
              return r.x;
            }

            export { called, chained, chosen, read };
        "#}
    );
}

/// An update spreads the record it updates, once and ahead of the fields, into a new object
/// and then writes the fields in the order they were written; the object updated is never
/// the one written to. The record updated is any expression, here a call.
///
/// Mutation-checked by emitting the update as an object of its fields alone (no spread): the
/// text goes red; by evaluating the record after the fields (the spread moved to the end):
/// the text goes red; and by emitting `Object.assign(r, …)`: the text goes red.
#[test]
fn an_update_spreads_the_record_and_then_writes_its_fields() {
    let text = emitted(indoc! {r#"
        module Test exposing (moved, replaced)

        moved : { x : Int, y : Int } -> { x : Int, y : Int }
        moved r =
          { r | x = 1 }

        make : Int -> { a : Int, b : Int }
        make n =
          { a = n, b = n }

        replaced : Int -> { a : Int, b : Int }
        replaced n =
          { make n | b = 2, a = 3 }
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function make(n) {
              return {a: n, b: n};
            }

            function moved(r) {
              return {...r, x: 1n};
            }

            function replaced(n) {
              return {...make(n), b: 2n, a: 3n};
            }

            export { moved, replaced };
        "#}
    );
}

/// An accessor is a function of one parameter, `(r) => r.x`, handed to a function like any
/// other function value, and called one argument at a time — and parenthesised where it is
/// the function of a call, since `(r) => r.x(r)` would read the call as the body.
///
/// Mutation-checked by dropping `Accessor` from the parenthesised forms of
/// `Emitter::operand`: `direct` then reads `(r) => r.x(s)` and the text goes red; and by
/// emitting the accessor as the string `".x"`: the text goes red.
#[test]
fn an_accessor_is_a_function_of_one_parameter() {
    let text = emitted(indoc! {r#"
        module Test exposing (passed, direct)

        apply : (a -> b) -> a -> b
        apply f a =
          f a

        passed : { x : Int } -> Int
        passed r =
          apply .x r

        direct : { x : Int } -> Int
        direct s =
          .x s
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function apply(f, a) {
              return f(a);
            }

            function direct(s) {
              return ((r) => r.x)(s);
            }

            function passed(r) {
              return apply((r) => r.x, r);
            }

            export { direct, passed };
        "#}
    );
}

/// A declaration whose parameter is the record pattern `{ x, y }` takes the one parameter
/// the IR gives a pattern and binds each field off it by a property read: the pattern tests
/// nothing, so there is no `if`. This replaced the refusal of a record pattern in a
/// parameter, as `Construct::RecordType` or `Construct::RecordPattern`.
///
/// Mutation-checked by reading `Step::Field(_)` as `base` alone in `occurrence_expr`: the
/// bindings read `$scrutinee` itself and the text goes red.
#[test]
fn a_record_pattern_in_a_parameter_binds_each_field() {
    let text = emitted(indoc! {r#"
        module Test exposing (first)

        first : { x : Int, y : Int } -> Int
        first { x, y } =
          x
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            function first($0) {
              return (() => {
              const $scrutinee = $0;
              {
                const x = $scrutinee.x;
                const y = $scrutinee.y;
                return x;
              }
            })();
            }

            export { first };
        "#}
    );
}

/// A record pattern in a `case` tests nothing of its own — there is no `.$` check and no
/// `if` for the record — and an entry whose sub-pattern is refutable is tested at the
/// property it reads, `$scrutinee.x === 0n`; one nested in a constructor's argument reads
/// the argument first, `$scrutinee.a.n`, and then the field. The two shapes are one `case`
/// each, so each branch's binding shows where its entry was read.
///
/// Mutation-checked by emitting a `Step::Field` read as `base` alone: the entry's test reads
/// `$scrutinee === 0n`, the binding `$scrutinee`, and both assertions go red.
#[test]
fn a_record_pattern_in_a_case_is_read_through_its_fields() {
    let text = emitted(indoc! {r#"
        module Test exposing (direct, boxed)

        type Box
          = Box { n : Int }

        direct : { x : Int, y : Int } -> Int
        direct r =
          case r of
            { x = 0, y } ->
              y

            { x, y = 1 } ->
              x

            { x } ->
              x

        boxed : Box -> Int
        boxed b =
          case b of
            Box { n } ->
              n
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort } from "../zelkova.mjs";

            function boxed(b) {
              return (() => {
              const $scrutinee = b;
              if ($scrutinee.$ === "Box") {
                {
                  const n = $scrutinee.a.n;
                  return n;
                }
              } else {
                return $abort("`boxed`'s case matched no branch");
              }
            })();
            }

            function direct(r) {
              return (() => {
              const $scrutinee = r;
              if ($scrutinee.x === 0n) {
                {
                  const y = $scrutinee.y;
                  return y;
                }
              } else {
                if ($scrutinee.y === 1n) {
                  {
                    const x = $scrutinee.x;
                    return x;
                  }
                } else {
                  {
                    const x = $scrutinee.x;
                    return x;
                  }
                }
              }
            })();
            }

            export { boxed, direct };
        "#}
    );
}

/// A facade whose result is a record emits a predicate that names each label: an object that
/// is not an array and not `null`, whose own keys number the labels and are all enumerable,
/// each label found among them by `Object.hasOwn` and each field passing its type's
/// predicate — in label order, not the order the signature wrote them in. This replaced the
/// refusal of a facade signature holding a record, as `Construct::RecordType`.
///
/// Mutation-checked by deleting the `Reflect.ownKeys` count from `Predicates::test`: the
/// extra-field check is gone and the text goes red; by counting `Object.keys` instead: the
/// text goes red; by deleting the `Object.keys` count: a label that is not enumerable is
/// admitted and the text goes red; by testing `"x" in v` in place of `Object.hasOwn(v, "x")`: an inherited
/// name is found and the text goes red; and by dropping the `!Array.isArray` test: the text
/// goes red.
#[test]
fn a_facade_result_that_is_a_record_is_checked_by_its_labels() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (point)

        unsafe point : Int -> { y : Int, x : Char }
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort } from "../zelkova.mjs";
            import { point as $companion$point } from "./Test.companion.mjs";

            function point(a) {
              let $returned;
              try {
                $returned = $companion$point(a);
              } catch ($thrown) {
                return $abort("`Test.point`'s companion threw" + ($thrown instanceof Error ? ": " + $thrown.message : " a value that is not an `Error`"));
              }
              return typeof $returned === "object" && $returned !== null && !Array.isArray($returned) && Reflect.ownKeys($returned).length === 2 && Object.keys($returned).length === 2 && Object.hasOwn($returned, "x") && typeof $returned.x === "string" && $returned.x.length === ($returned.x.codePointAt(0) > 0xFFFF ? 2 : 1) && $returned.x.isWellFormed() && Object.hasOwn($returned, "y") && typeof $returned.y === "bigint" && BigInt.asIntN(64, $returned.y) === $returned.y ? $returned : $abort("`Test.point`'s companion returned a value its declared type, `{ x : Char, y : Int }`, does not admit");
            }

            export { point };
        "#}
    );
}

/// A field of type `()` is present, holding `undefined`: it is tested for being its own
/// property and for being `undefined`, so a record missing it is told from one that has it.
/// A record in a tuple and a record in a record are reached through the element and the
/// field that hold them, and a label a Zelkova binding could not be — `toString` — is read as
/// the property it is.
///
/// Mutation-checked by dropping the `Object.hasOwn` test of a field in `Predicates::test`:
/// `done` is then tested by `=== undefined` alone, which a missing field passes, and the
/// text goes red.
#[test]
fn a_record_field_of_type_unit_is_present_and_nested_records_are_walked() {
    let text = emitted(indoc! {r#"
        module foreign Test exposing (both, inner)

        unsafe both : Int -> { done : (), toString : (Int, { n : Int }) }
        unsafe inner : Int -> { r : { done : () } }
    "#});

    let both = "typeof $returned === \"object\" && $returned !== null && !Array.isArray($returned) \
                && Reflect.ownKeys($returned).length === 2 && Object.keys($returned).length === 2 \
                && Object.hasOwn($returned, \"done\") && $returned.done === undefined \
                && Object.hasOwn($returned, \"toString\") && Array.isArray($returned.toString) \
                && $returned.toString.length === 2 && typeof $returned.toString[0] === \"bigint\" \
                && BigInt.asIntN(64, $returned.toString[0]) === $returned.toString[0] \
                && typeof $returned.toString[1] === \"object\" && $returned.toString[1] !== null \
                && !Array.isArray($returned.toString[1]) \
                && Reflect.ownKeys($returned.toString[1]).length === 1 \
                && Object.keys($returned.toString[1]).length === 1 \
                && Object.hasOwn($returned.toString[1], \"n\") \
                && typeof $returned.toString[1].n === \"bigint\" \
                && BigInt.asIntN(64, $returned.toString[1].n) === $returned.toString[1].n ? $returned";
    let inner = "typeof $returned === \"object\" && $returned !== null && !Array.isArray($returned) \
                 && Reflect.ownKeys($returned).length === 1 && Object.keys($returned).length === 1 \
                 && Object.hasOwn($returned, \"r\") \
                 && typeof $returned.r === \"object\" && $returned.r !== null \
                 && !Array.isArray($returned.r) && Reflect.ownKeys($returned.r).length === 1 \
                 && Object.keys($returned.r).length === 1 && Object.hasOwn($returned.r, \"done\") && $returned.r.done === undefined ? $returned";

    assert!(text.contains(both), "got:\n{}", text);
    assert!(text.contains(inner), "got:\n{}", text);
}

/// An effectful facade's payload is decided by the same expression, handed to `$effect` as
/// the predicate of the `Task`'s payload type, so a record payload that carries a field
/// to spare is `Err (Malformed ..)` there.
///
/// Mutation-checked by handing `$effect` `null` where `facade_declaration` builds the
/// `Task`'s `check` from the payload's predicate: the text goes red.
#[test]
fn an_effectful_facade_with_a_record_payload_checks_it() {
    let text = emitted_effectful(indoc! {r#"
        module foreign Test exposing (read)

        import Task exposing (Task, Failure)

        read : Int -> Task (Result Failure { x : Int })
    "#});

    assert!(
        text.contains(
            "$effect(() => $companion$read(a), ($returned) => typeof $returned === \"object\" \
             && $returned !== null && !Array.isArray($returned) \
             && Reflect.ownKeys($returned).length === 1 && Object.keys($returned).length === 1 \
             && Object.hasOwn($returned, \"x\") \
             && typeof $returned.x === \"bigint\" \
             && BigInt.asIntN(64, $returned.x) === $returned.x, \"Test.read\", $k)"
        ),
        "got:\n{}",
        text
    );
}

/// A facade signature naming a record with a function-typed field is refused, as one
/// naming a function anywhere else is: canonicalization reads the record's fields, so the
/// refusal is `FacadeTypeNotAdmitted` naming the function type, in a parameter as in a
/// result, and nothing reaches the emitter. A record of admitted fields is not refused.
///
/// Mutation-checked by making the `Type::Record` arm of `facade_rejection` answer
/// `None`: both signatures are then admitted and `expect_err` fails.
#[test]
fn a_facade_record_holding_a_function_is_refused() {
    use zelkova_compiler::CompilationError;
    use zelkova_compiler::canonical::{Error as CanonicalError, FacadeRejectedKind};

    for (signature, name) in [
        ("unsafe take : { run : Int -> Int } -> Int", "take"),
        (
            "unsafe give : Int -> (Int, { x : Int, run : Int -> Int })",
            "give",
        ),
    ] {
        let source = format!("module foreign Test exposing ({})\n\n{}\n", name, signature);
        let error = check_module(
            &test_package(),
            &HashMap::from([basics_interface(), char_interface(), maybe_interface()]),
            &parse_source(&source),
        )
        .expect_err("expected the signature to be refused");

        match error {
            CompilationError::Canonical(errors, _) => match errors.as_slice() {
                [CanonicalError::FacadeTypeNotAdmitted(refused, kind, ..)] => {
                    assert_eq!(refused.as_str(), name);
                    assert_eq!(*kind, FacadeRejectedKind::Function);
                }
                other => panic!("expected FacadeTypeNotAdmitted, got {:?}", other),
            },
            other => panic!("expected a canonicalization error, got {:?}", other),
        }
    }

    emitted(indoc! {r#"
        module foreign Test exposing (point)

        unsafe point : { x : Int } -> { y : Int }
    "#});
}

// ── A declaration a local hides ───────────────────────────────────────────────

/// An operator stands for its function wherever it is written, so inside a parameter, a lambda's
/// parameter, a pattern's variable or a `let` binding of the function's name the function is read
/// by its second name, and the local by the one they share. The function is declared, exported
/// and, where nothing hides it, called under its own.
///
/// Mutation-checked in `zelkova_js` by `Emitter::top_level` answering `mangle(name)` whatever is
/// in scope, and by leaving each binder's names out of scope in turn: the parameters' in
/// `Emitter::binding`, the lambda's in `Emitter::expression`, the leaf's in `Emitter::decision`,
/// and the bindings' in `Emitter::let_statements`.
#[test]
fn an_operator_reads_its_function_through_a_local_of_its_name() {
    let text = emitted(indoc! {r#"
        module Test exposing (..)

        import Basics exposing (Int)
        import Maybe exposing (Maybe(..))

        infix left 6 (<+>) = plus

        plus : Int -> Int -> Int
        plus a b =
          a

        parameter : Int -> Int
        parameter plus =
          plus <+> 1

        lambda : Int -> Int
        lambda =
          \plus -> plus <+> 1

        pattern : Maybe Int -> Int
        pattern m =
          case m of
            Just plus -> plus <+> 1
            Nothing -> 0 <+> 1

        value : Int -> Int
        value n =
          let
            plus = n <+> 1
          in
          plus

        function : Int -> Int
        function n =
          let
            plus a b = b
          in
          plus 1 (1 <+> n)
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort } from "../zelkova.mjs";

            function $function(n) {
              {
                function plus(a, b) {
                  return b;
                }
                return plus(1n, $top$plus(1n, n));
              }
            }

            function parameter(plus) {
              return $top$plus(plus, 1n);
            }

            function pattern(m) {
              return (() => {
              const $scrutinee = m;
              if ($scrutinee.$ === "Just") {
                {
                  const plus = $scrutinee.a;
                  return $top$plus(plus, 1n);
                }
              } else {
                if ($scrutinee.$ === "Nothing") {
                  {
                    return plus(0n, 1n);
                  }
                } else {
                  return $abort("`pattern`'s case matched no branch");
                }
              }
            })();
            }

            function plus(a, b) {
              return a;
            }

            function value(n) {
              {
                const plus = $top$plus(n, 1n);
                return plus;
              }
            }

            const $top$plus = plus;
            const lambda = (plus) => $top$plus(plus, 1n);

            export { $function as function, lambda, parameter, pattern, plus, value };
        "#}
    );
}

/// An operator used as a value reaches its function the same way, a function named by one of
/// JavaScript's reserved words keeps its second name apart from the word's own renaming, and the
/// second name of a binding with no parameters follows the binding, ahead of one that reads it.
///
/// Mutation-checked in `emit` by writing every second name ahead of the parameterless bindings.
#[test]
fn a_second_name_is_initialised_after_the_binding_it_names() {
    let text = emitted(indoc! {r#"
        module Test exposing (start)

        import Basics exposing (Int)

        infix left 6 (<+>) = new
        infix left 6 (<->) = held

        new : Int -> Int -> Int
        new a b =
          a

        held : Int -> Int -> Int
        held =
          \new -> (<+>) new

        start : Int
        start =
          (\held -> held <-> 1) 2
    "#});

    assert_eq!(
        text,
        indoc! {r#"
            import { $curry } from "../zelkova.mjs";

            function $new(a, b) {
              return a;
            }

            const $top$new = $new;
            const held = ($new) => $curry($top$new, 2)($new);
            const $top$held = held;
            const start = ((held) => $top$held(held)(1n))(2n);

            export { start };
        "#}
    );
}

/// A call to itself through the operator, under a parameter of the function's own name, is a
/// jump, and a call of such a parameter in tail position is not.
///
/// Mutation-checked in `zelkova_compiler`'s `ir::tail` by `is_declaration` answering `false`: the
/// call is then one, and there is no loop.
#[test]
fn a_self_tail_call_through_an_operator_is_a_jump_under_a_parameter_of_its_name() {
    let text = emitted(indoc! {r#"
        module Test exposing (count, apply)

        import Basics exposing (Int, Bool(..))

        infix left 6 (<#>) = count

        count : Int -> Bool -> Int
        count n count =
          if count then n else n <#> True

        apply : (Int -> Int -> Int) -> Int -> Int
        apply apply n =
          apply n n
    "#});

    assert!(
        text.contains(indoc! {r#"
            function count(n, count) {
              let $next0, $next1;
              for (;; n = $next0, count = $next1) {
                if (count) {
                  return n;
                } else {
                  $next0 = n;
                  $next1 = true;
                  continue;
                }
              }
            }
        "#}),
        "{}",
        text
    );
    assert!(
        text.contains("function apply(apply, n) {\n  return apply(n)(n);\n}"),
        "{}",
        text
    );
    assert!(!text.contains("$top$"), "{}", text);
}

// ── Classes, instances and constrained functions ──────────────────────────────────────

/// Every module of a package of `sources`, checked, specialised together and emitted: the name of
/// each module with the text it emits as, in dependency order.
fn emitted_package(sources: &[&str]) -> Vec<(String, String)> {
    let modules = specialised_package(sources);
    let unions = Unions::of(modules.iter());

    modules
        .iter()
        .map(|module| {
            let text = zelkova_js::emit(module, true, &unions)
                .unwrap_or_else(|errors| panic!("expected the module to emit, got {:?}", errors));
            (module.canonical.name.name().as_str().to_string(), text)
        })
        .collect()
}

/// The text the module named `name` emitted as.
fn text_of<'a>(package: &'a [(String, String)], name: &str) -> &'a str {
    package
        .iter()
        .find(|(module, _)| module == name)
        .map(|(_, text)| text.as_str())
        .unwrap_or_else(|| panic!("no module named `{}`", name))
}

/// A module declaring a class, an instance of it at `Int` and a constrained function, which the
/// modules below import.
const EQS: &str = indoc! {r#"
    module Eqs exposing (Eq, same)

    class Eq a where
      eq : a -> a -> Bool

    instance Eq Int where
      eq a b =
        True

    same : Eq a => a -> a -> Bool
    same x y =
      eq x y
"#};

/// The name the function of `Eqs`' instance at `Int` is emitted under.
const EQ_AT_INT: &str = "$instance$test_project$Eqs$Eq$zelkova_core$Basics$Int$eq";

/// A module holding a class and an instance emits: a class has no code, and an instance's
/// member is an ordinary function of its module, emitted once under a name built from the class,
/// the head and the member, and exported under it.
///
/// Mutation-checked by dropping the loop over `ir.instances` in `emit`: the function is gone.
#[test]
fn a_module_holding_a_class_and_an_instance_emits_the_instances_function() {
    let package = emitted_package(&[indoc! {r#"
        module Test exposing (Colour, Same)

        type Colour
          = Red

        class Same a where
          same : a -> a -> Bool

        instance Same Colour where
          same x y =
            True
    "#}]);

    assert_eq!(
        text_of(&package, "Test"),
        indoc! {r#"
            const $test_project$Test$Red = {$: "Red"};

            function $instance$test_project$Test$Same$test_project$Test$Colour$same(x, y) {
              return true;
            }

            export { $instance$test_project$Test$Same$test_project$Test$Colour$same };
        "#}
    );
}

/// A member used at a type with an instance of no context is a direct reference to the
/// function of that instance's member, and a call that supplies both its arguments is a direct
/// call: the instance's own module is where the function is, so the user imports it under
/// the name it is exported as.
///
/// Mutation-checked twice: emitting the member as a call of a value, one argument at a time,
/// in `Emitter::application`'s `InstanceMember` arm turns the call red; leaving `Saturation`
/// as the type checker gave it, `Partial`, does the same.
#[test]
fn a_member_at_a_known_instance_is_a_direct_call_of_the_instances_function() {
    let main = indoc! {r#"
        module Main exposing (equal)

        import Eqs exposing (Eq)

        equal : Bool
        equal =
          eq 1 2
    "#};
    let package = emitted_package(&[EQS, main]);

    assert_eq!(
        text_of(&package, "Main"),
        format!(
            "import {{ {eq} }} from \"./Eqs.mjs\";\n\nconst equal = {eq}(1n, 2n);\n\nexport {{ equal }};\n",
            eq = EQ_AT_INT
        )
    );
}

/// A member used as a value rather than called is `$curry`'d at two parameters, like any
/// function of two parameters.
///
/// Mutation-checked by returning the bare name from `Emitter::value`'s `InstanceMember` arm:
/// the first assertion goes red.
#[test]
fn a_member_used_as_a_value_goes_through_the_runtime() {
    let main = indoc! {r#"
        module Main exposing (equal)

        import Eqs exposing (Eq)

        equal : Int -> Int -> Bool
        equal =
          eq
    "#};
    let package = emitted_package(&[EQS, main]);
    let text = text_of(&package, "Main");

    assert!(
        text.contains(&format!("const equal = $curry({}, 2);", EQ_AT_INT)),
        "got:\n{}",
        text
    );
    assert!(text.starts_with("import { $curry } from \"../zelkova.mjs\";\n"));
}

/// A specialised function takes exactly the parameters its declaration was written with, and
/// no more: nothing says at run time which instance it is at, since the copy was made for one
/// and calls it directly.
///
/// Mutation-checked by adding a parameter for the instance to the function `Emitter::binding`
/// writes for a specialisation: the signature then reads `($instance, x, y)`.
#[test]
fn a_specialised_function_takes_exactly_its_declared_parameters() {
    let main = indoc! {r#"
        module Main exposing (equal)

        import Eqs exposing (same)

        equal : Bool
        equal =
          same 1 2
    "#};
    let package = emitted_package(&[EQS, main]);

    assert_eq!(
        text_of(&package, "Main"),
        format!(
            indoc! {r#"
                import {{ {eq} }} from "./Eqs.mjs";

                function $spec$0$same(x, y) {{
                  return {eq}(x, y);
                }}

                const equal = $spec$0$same(1n, 2n);

                export {{ equal }};
            "#},
            eq = EQ_AT_INT
        )
    );
}

/// A constrained function used as a value is `$curry`'d at the arity it was written with, which
/// is that of the specialisation; and the call of one that supplies every argument is direct.
///
/// Mutation-checked by emitting a specialisation used as a value without `$curry` in
/// `Emitter::value`'s `Specialised` arm: the assertion goes red.
#[test]
fn a_constrained_function_used_as_a_value_goes_through_the_runtime() {
    let main = indoc! {r#"
        module Main exposing (equal)

        import Eqs exposing (same)

        equal : Int -> Int -> Bool
        equal =
          same
    "#};
    let package = emitted_package(&[EQS, main]);

    assert!(
        text_of(&package, "Main").contains("const equal = $curry($spec$0$same, 2);"),
        "got:\n{}",
        text_of(&package, "Main")
    );
}

/// A constrained function is emitted for each type it is used at and no more: two uses at one
/// type are one function, two types are two, numbered in the order they were found.
///
/// Mutation-checked by dropping the `table` lookup in `Reader::specialise` (the pass's own, in
/// `zelkova-compiler`): `$spec$1$same` is then a second copy at `Int`.
#[test]
fn a_constrained_function_is_emitted_once_for_each_type_it_is_used_at() {
    let eqs = EQS.replace(
        "instance Eq Int where",
        "instance Eq Bool where\n  eq a b =\n    True\n\ninstance Eq Int where",
    );
    let main = indoc! {r#"
        module Main exposing (a, b, c)

        import Eqs exposing (same)

        a : Bool
        a =
          same 1 2

        b : Bool
        b =
          same 3 4

        c : Bool
        c =
          same True False
    "#};
    let package = emitted_package(&[&eqs, main]);
    let text = text_of(&package, "Main");

    assert_eq!(text.matches("function $spec$").count(), 2, "{}", text);
    assert!(text.contains("function $spec$0$same(x, y)"), "{}", text);
    assert!(text.contains("function $spec$1$same(x, y)"), "{}", text);
    assert!(text.contains("const a = $spec$0$same(1n, 2n);"), "{}", text);
    assert!(text.contains("const b = $spec$0$same(3n, 4n);"), "{}", text);
    assert!(
        text.contains("const c = $spec$1$same(true, false);"),
        "{}",
        text
    );
}

/// A specialisation is emitted into the module that uses it: the module declaring the function
/// holds none, and does not import the module that holds the instance — which could not be, since
/// that module imports it. Here `Main` declares the instance, and the copy of `Lib`'s `smaller`
/// calls it as one of its own functions.
///
/// Mutation-checked by assigning every specialisation to the module that declares the function,
/// in `World::read_module` (in `zelkova-compiler`): `Lib` then holds the copy and imports `Main`.
#[test]
fn a_specialisation_is_emitted_into_the_module_that_uses_it() {
    let lib = indoc! {r#"
        module Lib exposing (Ranked, smaller)

        class Ranked a where
          rank : a -> a -> Bool

        smaller : Ranked a => a -> a -> Bool
        smaller x y =
          rank x y
    "#};
    let main = indoc! {r#"
        module Main exposing (check)

        import Lib exposing (Ranked, smaller)

        type Colour
          = Red

        instance Ranked Colour where
          rank x y =
            True

        check : Bool
        check =
          smaller Red Red
    "#};
    let package = emitted_package(&[lib, main]);

    let lib = text_of(&package, "Lib");
    assert!(!lib.contains("$spec$"), "{}", lib);
    assert!(!lib.contains("Main.mjs"), "{}", lib);

    let main = text_of(&package, "Main");
    let member = "$instance$test_project$Lib$Ranked$test_project$Main$Colour$rank";
    assert!(
        main.contains(&format!("function {}(x, y)", member)),
        "{}",
        main
    );
    assert!(
        main.contains(&format!(
            "function $spec$0$smaller(x, y) {{\n  return {}(x, y);\n}}",
            member
        )),
        "{}",
        main
    );
    // It calls the instance's function as a function of its own module: not imported.
    assert!(!main.contains("Main.mjs"), "{}", main);
}

/// A module exports what a constrained declaration of it mentions, as well as what its header
/// lists: a copy of `same` in another module calls `helper`, which the header does not expose.
/// A constrained declaration is not exported under its own name, whatever the header says, and
/// the function of each instance member is.
///
/// Mutation-checked by returning `mentioned_by_copies` empty from `exports`: `helper` is not
/// exported, and the text the user imports it from fails to link.
#[test]
fn a_module_exports_what_a_constrained_declaration_of_it_mentions() {
    let lib = indoc! {r#"
        module Lib exposing (Eq, same, listed)

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Int where
          eq a b =
            True

        listed : Int
        listed =
          1

        helper : Bool -> Bool
        helper b =
          b

        unmentioned : Int
        unmentioned =
          2

        same : Eq a => a -> a -> Bool
        same x y =
          helper (eq x y)
    "#};
    let main = indoc! {r#"
        module Main exposing (equal)

        import Lib exposing (same)

        equal : Bool
        equal =
          same 1 2
    "#};
    let package = emitted_package(&[lib, main]);

    let lib = text_of(&package, "Lib");
    assert!(
        lib.ends_with(
            "export { helper, listed, $instance$test_project$Lib$Eq$zelkova_core$Basics$Int$eq };\n"
        ),
        "{}",
        lib
    );
    assert!(!lib.contains("function same"), "{}", lib);

    // The user imports it from `Lib`, which is why `Lib` has to export it.
    let main = text_of(&package, "Main");
    assert!(
        main.contains("helper as test_project$Lib$helper"),
        "{}",
        main
    );
    assert!(main.contains("test_project$Lib$helper("), "{}", main);
}

/// An instance member that takes no parameter is a `const`, initialised after the declaration it
/// mentions and before the one that mentions it; and a constrained binding with no parameters is a
/// `const` of each module that uses it, ahead of what uses it.
///
/// Mutation-checked by ordering the constants by `Module::initialisation_order` alone in
/// `emit`: the instance's `const` is then emitted after `value`, which reads it.
#[test]
fn a_binding_with_no_parameters_is_initialised_after_what_it_mentions() {
    let package = emitted_package(&[indoc! {r#"
            module Defaults exposing (Default, value, again)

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

            zero : Default a => a
            zero =
              def

            again : Int
            again =
              zero
        "#}]);
    let text = text_of(&package, "Defaults");

    let member = "$instance$test_project$Defaults$Default$zelkova_core$Basics$Int$def";
    let base = position(text, "const base = 3n;");
    let defined = position(text, &format!("const {} = base;", member));
    let value = position(text, &format!("const value = {};", member));
    assert!(base < defined && defined < value, "{}", text);

    let zero = position(text, &format!("const $spec$0$zero = {};", member));
    let again = position(text, "const again = $spec$0$zero;");
    assert!(zero < again, "{}", text);
}

/// A module that still asks for an instance is refused: nothing is emitted for a name that has no
/// function under its own name, so a module that did not go through the pass would be a call of
/// something that is not there.
///
/// Mutation-checked by deleting the push in `Emitter::refuse_obligations`: the call is emitted as a
/// plain call of the imported function, which does not exist.
#[test]
fn a_reference_that_still_asks_for_an_instance_is_refused() {
    let source = indoc! {r#"
        module Main exposing (equal)

        import Eqs exposing (same)

        equal : Bool
        equal =
          same 1 2
    "#};
    let module = main_importing_eqs(source);

    match refused_module(&module).as_slice() {
        [
            Error::Unspecialised {
                declaration,
                name,
                span,
            },
        ] => {
            assert_eq!(declaration, &Name::new("equal"));
            assert!(name.as_str().ends_with("same"), "{}", name);
            let start = position(source, "same 1 2");
            assert_eq!(span.to_range(), Some(start..start + "same".len()));
        }
        other => panic!("expected one refused reference, got {:?}", other),
    }
}

/// The module named `Main` of a package of `EQS` and `main`, insisting that it checks. It is not
/// specialised.
fn main_importing_eqs(main: &str) -> CheckedModule {
    check_package_module(&[EQS, main], "Main")
        .unwrap_or_else(|errors| panic!("expected `Main` to check, got {:?}", errors))
}

fn refused_module(module: &CheckedModule) -> Vec<Error> {
    match zelkova_js::emit(module, true, &unions_of(module)) {
        Ok(text) => panic!("expected the module to be refused, got:\n{}", text),
        Err(errors) => errors,
    }
}

/// The errors a module holding a failed chunk is refused with, checked as far as it parses.
fn refused_partly_parsed(source: &str) -> Vec<Error> {
    use codespan_reporting::files::SimpleFile;
    use zelkova_compiler::dependencies::Outcome;

    let file = SimpleFile::new("Test.zel".to_string(), source.to_string());
    let parsed = zelkova_syntax::parser::parse_recovering(&file);
    assert!(
        !parsed.failures.is_empty(),
        "the source is meant to hold a syntax error"
    );
    let module = parsed.module.expect("the header parses");
    let Outcome::Module(module, _) = zelkova_compiler::check_module_recovering(
        &test_package(),
        &HashMap::from([basics_interface()]),
        &module,
    ) else {
        panic!("the module should come back");
    };
    refused_module(&module)
}

/// A declaration only a failed chunk declares is refused with the caret under the chunk: it
/// has no span of what parsed, and a diagnostic with no span draws no caret at all. One
/// with an annotation is underlined at the annotation, which is what parsed of it, not at
/// the failed binding the syntax error is about.
///
/// Mutation-checked by emitting `unchecked.span` in `emit`'s `Error::Unchecked` instead of
/// the fallback to the first failed chunk: the first assertion finds no range and goes red.
#[test]
fn a_declaration_a_failed_chunk_names_is_refused_where_it_was_written() {
    let source = indoc! {r#"
        module Test exposing (h)

        h = = 2
    "#};
    let errors = refused_partly_parsed(source);
    let [Error::Unchecked { name, span }] = errors.as_slice() else {
        panic!("expected `h` alone refused, got {:?}", errors);
    };
    assert_eq!(name, &Name::new("h"));
    let chunk = position(source, "h = = 2");
    assert_eq!(
        span.to_range().map(|range| range.start),
        Some(chunk),
        "the caret belongs under the failed chunk"
    );

    let source = indoc! {r#"
        module Test exposing (f)

        f : Int -> Int
        f x = = x
    "#};
    let errors = refused_partly_parsed(source);
    let [Error::Unchecked { span, .. }] = errors.as_slice() else {
        panic!("expected `f` alone refused, got {:?}", errors);
    };
    let annotation = position(source, "f : Int -> Int");
    assert_eq!(
        span.to_range(),
        Some(annotation..annotation + "f : Int -> Int".len()),
        "what parsed is underlined, not the failed binding"
    );
}

/// An instance binding the type checker did not check, and an instance it rejected, each refuse the
/// module: emitted without them it would be missing what the source declares.
///
/// Mutation-checked by dropping the loop over `ir.instances` that builds the initial errors in
/// `emit`: the module emits, without the instance.
#[test]
fn an_instance_that_did_not_check_refuses_the_module() {
    use zelkova_compiler::dependencies::Outcome;

    let emit_recovering = |source: &str| {
        let interfaces = HashMap::from([basics_interface(), char_interface(), maybe_interface()]);
        let Outcome::Module(module, errors) = zelkova_compiler::check_module_recovering(
            &test_package(),
            &interfaces,
            &parse_source(source),
        ) else {
            panic!("the module should come back");
        };
        assert!(!errors.is_empty(), "the module should have an error");
        refused_module(&module)
    };

    let binding = indoc! {r#"
        module Test exposing (..)

        type Colour
          = Red

        class Eq a where
          eq : a -> a -> Bool

        instance Eq Colour where
          eq a b =
            1
    "#};
    match emit_recovering(binding).as_slice() {
        [Error::Unchecked { name, .. }] => assert_eq!(name, &Name::new("eq")),
        other => panic!("expected the binding refused, got {:?}", other),
    }

    // `Ord (Box a)` needs `Eq a` and the instance's context does not provide it.
    let source = indoc! {r#"
        module Test exposing (..)

        type Box a
          = Box a

        class Eq a where
          eq : a -> a -> Bool

        class Eq a => Ord a where
          lt : a -> a -> Bool

        instance Eq a => Eq (Box a) where
          eq (Box left) (Box right) =
            eq left right

        instance Ord (Box a) where
          lt (Box left) (Box right) =
            False
    "#};
    match emit_recovering(source).as_slice() {
        [Error::RejectedInstance { class, span }] => {
            assert_eq!(class, &Name::new("Ord"));
            let start = position(source, "instance Ord (Box a) where");
            assert_eq!(
                span.to_range(),
                Some(start..start + "instance Ord (Box a) where".len())
            );
        }
        other => panic!("expected the instance refused, got {:?}", other),
    }
}

/// The text of a build is the same on every run: the same functions under the same names in the
/// same order. The three uses below find three different keys.
///
/// Mutation-checked by reading the roots of a module in the order of a `HashMap` in
/// `World::read_module` (in `zelkova-compiler`): the numbering of the copies differs between two of
/// the eight runs.
#[test]
fn the_text_of_a_build_is_the_same_on_every_run() {
    let eqs = EQS.replace(
        "instance Eq Int where",
        "instance Eq Bool where\n  eq a b =\n    True\n\ninstance Eq Int where",
    );
    let main = indoc! {r#"
        module Main exposing (..)

        import Eqs exposing (Eq, same)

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
          same Red Red

        d : Bool
        d =
          eq 1 2
    "#};

    let first = emitted_package(&[&eqs, main]);
    for run in 1..8 {
        assert_eq!(
            emitted_package(&[&eqs, main]),
            first,
            "run {} differs from the first",
            run
        );
    }
}

/// `LANG-44`: a list literal emits as `List`'s constructors, a tagged object per `Cons`
/// around the one `Nil` constant the module hoists, though `List` exposes neither: the
/// importer builds the values a module of its own could not name.
///
/// Mutation-checked by reading `interface.unions` in place of `declared_unions()` in the
/// typer's `Translation::of`: `two` and `empty` are left unchecked and the module is refused.
#[test]
fn a_list_literal_emits_as_lists_constructors() {
    let module = checked_against(
        indoc! {r#"
            module Test exposing (two, empty)

            two : List Int
            two =
              [1, 2]

            empty : List Int
            empty =
              []
        "#},
        HashMap::from([basics_interface(), char_interface(), list_interface()]),
    );

    let text = emit(&module);

    assert!(
        text.contains("const $zelkova_core$List$Nil = {$: \"Nil\"};"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("const empty = $zelkova_core$List$Nil;"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            "const two = {$: \"Cons\", a: 1n, b: {$: \"Cons\", a: 2n, b: $zelkova_core$List$Nil}};"
        ),
        "got:\n{}",
        text
    );
}

/// `LANG-45`: a `case` over a list is a test of `List`'s constructor tags with the fields
/// the patterns bind read off the object, though `List` exposes neither constructor: `[]` is
/// the `Nil` test, `first :: rest` the `Cons` test binding the two fields, and a bracket
/// pattern of two elements a `Cons` whose second field is a `Cons` that ends in `Nil`, its
/// second element read through `.b.a`.
///
/// Mutation-checked by building the elements of a bracket pattern without reversing them in
/// `list_pattern` (in `zelkova-compiler`): `b` is read off `.a` and the second assertion
/// goes red; and by reading `interface.unions` in place of `declared_unions()` in the typer's
/// `Translation::of`, which leaves `lastOr` unchecked and the module refused.
#[test]
fn a_case_over_a_list_emits_as_tests_of_lists_constructors() {
    let module = checked_against(
        indoc! {r#"
            module Test exposing (lastOr, second)

            lastOr : Int -> List Int -> Int
            lastOr d xs =
              case xs of
                [] ->
                  d

                first :: rest ->
                  lastOr first rest

            second : List Int -> Int
            second xs =
              case xs of
                [a, b] ->
                  b

                _ ->
                  0
        "#},
        HashMap::from([basics_interface(), char_interface(), list_interface()]),
    );

    let text = emit(&module);

    for expected in [
        "if ($scrutinee.$ === \"Nil\") {",
        "if ($scrutinee.$ === \"Cons\") {",
        "const first = $scrutinee.a;",
        "const rest = $scrutinee.b;",
        "$next0 = first;",
        "$next1 = rest;",
    ] {
        assert!(
            text.contains(expected),
            "`{}` is missing from:\n{}",
            expected,
            text
        );
    }
    for expected in [
        "if ($scrutinee.b.$ === \"Cons\") {",
        "if ($scrutinee.b.b.$ === \"Nil\") {",
        "const a = $scrutinee.a;",
        "const b = $scrutinee.b.a;",
    ] {
        assert!(
            text.contains(expected),
            "`{}` is missing from:\n{}",
            expected,
            text
        );
    }
}

// ── The tail-call loop ────────────────────────────────────────────────────────────────

/// The slice of `text` that is the function `name`: from `function name(` to the `}` that
/// closes it at the start of a line, newline included.
fn function_of<'a>(text: &'a str, name: &str) -> &'a str {
    let start = position(text, &format!("function {}(", name));
    let end = start + position(&text[start..], "\n}\n") + 3;
    &text[start..end]
}

const NAT: &str = indoc! {r#"
    type Nat
      = Zero
      | Succ Nat
"#};

/// A declaration with a marked call is a loop: the `case` is emitted as statements, down to
/// the call, so that its `continue` crosses no function; the call evaluates each new argument
/// into a temporary and the loop's update clause assigns the parameters from them.
///
/// The branch that binds `n` again is the reason the assignment is in the update clause: a
/// plain `n = $next1` at the call would assign the leaf's own `const n`.
///
/// Mutation-checked three ways: emitting every declaration as `return <expression>;` in
/// `Emitter::binding` leaves no loop; writing `Emitter::case_statements`' tree without the
/// block that holds its `const $scrutinee` turns the text red; and assigning each parameter at
/// the call, with no temporary and no update clause, replaces the `$next` lines.
#[test]
fn a_declaration_with_a_self_tail_call_is_a_loop() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (count)

            {}

            count : Nat -> Nat -> Nat
            count acc n =
              case n of
                Zero ->
                  acc

                Succ n ->
                  count (Succ acc) n
        "#},
        NAT
    ));

    assert_eq!(
        function_of(&text, "count"),
        indoc! {r#"
            function count(acc, n) {
              let $next0, $next1;
              for (;; acc = $next0, n = $next1) {
                {
                  const $scrutinee = n;
                  if ($scrutinee.$ === "Zero") {
                    {
                      return acc;
                    }
                  } else {
                    if ($scrutinee.$ === "Succ") {
                      {
                        const n = $scrutinee.a;
                        $next0 = {$: "Succ", a: acc};
                        $next1 = n;
                        continue;
                      }
                    } else {
                      return $abort("`count`'s case matched no branch");
                    }
                  }
                }
              }
            }
        "#}
    );
}

/// A function a `let` binds that calls itself in tail position is a loop, inside its `let`'s
/// block and indented with it, whose temporaries are its own.
///
/// Mutation-checked by passing no `Looping` to `Emitter::function` in
/// `Emitter::let_statements`: there is no `for` in the text.
#[test]
fn a_let_bound_function_with_a_self_tail_call_is_a_loop() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (count)

            {}

            count : Nat -> Nat
            count n =
              let
                go acc m =
                  case m of
                    Zero ->
                      acc

                    Succ k ->
                      go (Succ acc) k
              in
              go Zero n
        "#},
        NAT
    ));

    assert_eq!(
        function_of(&text, "count"),
        indoc! {r#"
            function count(n) {
              {
                function go(acc, m) {
                  let $next0, $next1;
                  for (;; acc = $next0, m = $next1) {
                    {
                      const $scrutinee = m;
                      if ($scrutinee.$ === "Zero") {
                        {
                          return acc;
                        }
                      } else {
                        if ($scrutinee.$ === "Succ") {
                          {
                            const k = $scrutinee.a;
                            $next0 = {$: "Succ", a: acc};
                            $next1 = k;
                            continue;
                          }
                        } else {
                          return $abort("`count`'s case matched no branch");
                        }
                      }
                    }
                  }
                }
                return go($test_project$Test$Zero, n);
              }
            }
        "#}
    );
}

/// A function that takes nothing and calls itself in tail position is a loop of its own, and
/// not a block its callers jump to. Such a call never ends where it is reached, so no test can
/// run one to see that the stack holds.
///
/// Mutation-checked by dropping the `calls_itself` test ahead of `Emitter::jumping_let`: there
/// is no `for` in the text.
#[test]
fn a_function_taking_nothing_that_calls_itself_is_a_loop() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (count)

            {}

            count : Nat -> Nat
            count n =
              let
                go _ =
                  case n of
                    Zero ->
                      go ()

                    Succ k ->
                      k
              in
              case n of
                Zero ->
                  go ()

                Succ k ->
                  count k
        "#},
        NAT
    ));

    let count = function_of(&text, "count");
    let go = &count[position(count, "function go(")..];
    assert!(go.contains("for (;;"), "got:\n{}", count);
    assert!(!count.contains("$jump"), "got:\n{}", count);
}

/// A declaration with no marked call is emitted as it was before the loop existed: no `for`,
/// no temporary. A self call that is an argument is not in tail position, so a declaration
/// whose only self call is one has none.
///
/// Mutation-checked by emitting the loop for every declaration that takes a parameter, in
/// `Emitter::binding`: the `for` is then in the text.
#[test]
fn a_declaration_with_no_self_tail_call_has_no_loop() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (double, wrap)

            {}

            double : Nat -> Nat
            double n =
              case n of
                Zero ->
                  Zero

                Succ m ->
                  Succ (Succ (double m))

            wrap : Nat -> Nat
            wrap n =
              Succ n
        "#},
        NAT
    ));

    assert!(!text.contains("for (;;"), "got:\n{}", text);
    assert!(!text.contains("$next"), "got:\n{}", text);
    assert!(!text.contains("continue"), "got:\n{}", text);
    assert_eq!(
        function_of(&text, "wrap"),
        "function wrap(n) {\n  return {$: \"Succ\", a: n};\n}\n"
    );
    assert!(
        text.contains("return {$: \"Succ\", a: {$: \"Succ\", a: double(m)}};"),
        "got:\n{}",
        text
    );
}

/// In an `if`, a marked arm is a `continue` and an arm with no marked call is a `return`,
/// whatever it holds: a `case` in it is the immediately invoked function it is everywhere
/// else, since nothing in it jumps. A parameter written `_` is a parameter of the loop too.
///
/// Mutation-checked by letting `Emitter::tail` take a `case` holding no marked call apart into
/// statements: the arm then stops being a `return (() =>`.
#[test]
fn an_if_arm_with_a_marked_call_jumps_and_an_arm_without_one_returns() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (pick)

            {}

            pick : Nat -> Nat -> Nat
            pick _ n =
              if True then
                case n of
                  Zero ->
                    Zero

                  Succ m ->
                    m
              else
                pick Zero n
        "#},
        NAT
    ));

    let function = function_of(&text, "pick");
    assert!(
        function.starts_with(
            "function pick($_0, n) {\n  let $next0, $next1;\n  for (;; $_0 = $next0, n = $next1) {\n    if (true) {\n      return (() => {\n  const $scrutinee = n;\n"
        ),
        "got:\n{}",
        function
    );
    assert!(
        function.ends_with(
            "    } else {\n      $next0 = $test_project$Test$Zero;\n      $next1 = n;\n      continue;\n    }\n  }\n}\n"
        ),
        "got:\n{}",
        function
    );
    assert_eq!(
        function.matches("continue;").count(),
        1,
        "got:\n{}",
        function
    );
}

/// A marked call in a `case` over a tuple, inside a `case` branch, is a `continue` with the
/// arguments evaluated in the order written; the inner `case` has a block of its own for its
/// `$scrutinee`, which the leaf above it has already read; and a self call that is not in
/// tail position — `Succ (pairs b x m)` — is a call, in a function that loops.
///
/// Mutation-checked by dropping the block `Emitter::case_statements` writes around a `case`'s
/// `$scrutinee`, which puts the inner `const $scrutinee` in the scope of the leaf's reads of
/// the outer one: the first assertion goes red.
#[test]
fn a_marked_call_in_a_nested_case_is_a_continue_and_an_unmarked_one_is_a_call() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (pairs)

            {}

            pairs : Nat -> Nat -> Nat -> Nat
            pairs a b n =
              case (a, n) of
                (_, Zero) ->
                  b

                (x, Succ m) ->
                  case b of
                    Zero ->
                      pairs b x m

                    _ ->
                      Succ (pairs b x m)
        "#},
        NAT
    ));
    let function = function_of(&text, "pairs");

    let inner = indoc! {r#"
        {
          const $scrutinee = b;
          if ($scrutinee.$ === "Zero") {
            {
              $next0 = b;
              $next1 = x;
              $next2 = m;
              continue;
            }
          } else {
            {
              return {$: "Succ", a: pairs(b, x, m)};
            }
          }
        }
    "#}
    .lines()
    .map(|line| format!("            {}\n", line))
    .collect::<String>();
    assert!(function.contains(&inner), "got:\n{}", function);
    assert!(
        function.starts_with(
            "function pairs(a, b, n) {\n  let $next0, $next1, $next2;\n  for (;; a = $next0, b = $next1, n = $next2) {\n    {\n      const $scrutinee = [a, n];\n"
        ),
        "got:\n{}",
        function
    );
}

/// A constrained function is looped in each copy on that copy's own marks: a call of the same
/// declaration at the type the copy is for is a `continue`, and one at another type is a call of
/// the other copy, since a jump would leave the function it is in.
///
/// Mutation-checked by emitting a call in tail position as a `continue` whenever it names the
/// declaration being emitted, whatever the IR says, in `Emitter::tail`: the Int copy's
/// `return $spec$1$go(m, true);` becomes a `continue` and the first assertion goes red.
#[test]
fn a_copy_jumps_to_itself_and_calls_another_copy() {
    let package = emitted_package(&[&format!(
        indoc! {r#"
            module Test exposing (Same, use)

            {}

            class Same a where
              same : a -> a -> Bool

            instance Same Int where
              same x y =
                True

            instance Same Bool where
              same x y =
                False

            go : Same a => Nat -> a -> Bool
            go n x =
              case n of
                Zero ->
                  same x x

                Succ m ->
                  if same x x then
                    go m x
                  else
                    go m True

            use : Bool
            use =
              go (Succ Zero) 5
        "#},
        NAT
    )]);
    let text = text_of(&package, "Test");

    let integers = function_of(text, "$spec$0$go");
    assert!(
        integers.contains("      return $spec$1$go(m, true);\n"),
        "got:\n{}",
        integers
    );
    assert!(
        integers.contains("$next0 = m;\n") && integers.contains("$next1 = x;\n"),
        "got:\n{}",
        integers
    );
    assert_eq!(
        integers.matches("continue;").count(),
        1,
        "got:\n{}",
        integers
    );

    let booleans = function_of(text, "$spec$1$go");
    assert!(!booleans.contains("return $spec$"), "got:\n{}", booleans);
    assert_eq!(
        booleans.matches("continue;").count(),
        2,
        "got:\n{}",
        booleans
    );
}

/// Mutual tail recursion is not rewritten: each call is a call of the other function, which
/// carries no guarantee ([*Recursion and tail
/// calls*](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#recursion-and-tail-calls)).
///
/// Mutation-checked by emitting a loop for every declaration that takes a parameter, in
/// `Emitter::binding`: `for (;;` is then in the text.
#[test]
fn mutual_tail_recursion_is_not_a_loop() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (even, odd)

            {}

            even : Nat -> Bool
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
        "#},
        NAT
    ));

    assert!(!text.contains("for (;;"), "got:\n{}", text);
    assert!(text.contains("return odd(m);"), "got:\n{}", text);
    assert!(text.contains("return even(m);"), "got:\n{}", text);
}

// ── Lambdas ───────────────────────────────────────────────────────────────────────────

/// A lambda is an arrow function of one parameter, one for each it was written with, and one
/// that is applied where it is written is parenthesised.
///
/// Mutation-checked by taking `Fun` out of `operand`'s parenthesised forms (`applied`), and by
/// emitting the wildcard's name as it is written in the `Fun` arm (`second`).
#[test]
fn a_lambda_is_an_arrow_function_of_one_parameter() {
    let text = emitted(indoc! {r#"
        module Test exposing (first, second, applied, reserved)

        first : Int -> Int -> Int
        first =
          \x y -> x

        second : Int -> Int -> Int
        second =
          \_ _ -> 2

        applied : Int -> Int
        applied n =
          (\x y -> x) n 1

        reserved : Int -> Int
        reserved =
          \new -> new
    "#});

    for expected in [
        "const first = (x) => (y) => x;",
        "const second = ($_0) => ($_0) => 2n;",
        "return ((x) => (y) => x)(n)(1n);",
        "const reserved = ($new) => $new;",
    ] {
        assert!(text.contains(expected), "no `{}` in:\n{}", expected, text);
    }
}

/// A body whose text begins with an object literal is parenthesised, since `=> {` opens a
/// block.
///
/// Mutation-checked by dropping the `starts_with('{')` test from the `Fun` arm of
/// `Emitter::expression`.
#[test]
fn a_lambda_answering_an_object_parenthesises_it() {
    let text = emitted(indoc! {r#"
        module Test exposing (boxed, unboxed, wrapped)

        boxed : Int -> { value : Int }
        boxed =
          \n -> { value = n }

        unboxed : Int -> Int
        unboxed =
          \n -> { value = n }.value

        wrapped : Int -> Maybe Int
        wrapped =
          \n -> Just n
    "#});

    for expected in [
        "(n) => ({value: n});",
        "(n) => ({value: n}.value);",
        "(n) => ({$: \"Just\", a: n});",
    ] {
        assert!(text.contains(expected), "no `{}` in:\n{}", expected, text);
    }
}

/// A lambda's parameter written as a pattern is matched as a declaration's is.
///
/// Mutation-checked by translating the parameter under `CaseForm::Parameter`: the message is
/// then the declaration's.
#[test]
fn a_lambdas_parameter_pattern_is_a_match_on_it() {
    let text = emitted(indoc! {r#"
        module Test exposing (first)

        type Pair
          = Pair Int Int

        first : Pair -> Int
        first =
          \(Pair a _) -> a
    "#});

    assert!(
        text.contains("const first = ($0) => (() => {"),
        "got:\n{}",
        text
    );
    assert!(
        text.contains("$abort(\"a lambda's parameter pattern in `first` matched no value\")"),
        "got:\n{}",
        text
    );
}

/// A loop whose body holds a lambda reassigns parameters of its own and declares the source's
/// names inside each iteration, so that a lambda keeps the values of the iteration it was made
/// in. `tests/js/LambdaChecks.mjs` runs one.
///
/// Mutation-checked by making `holds_lambda` answer `false`: the loop assigns `n` and `acc`.
/// `a_declaration_with_a_self_tail_call_is_a_loop` goes red when it answers `true`.
#[test]
fn a_loop_holding_a_lambda_binds_its_parameters_in_each_iteration() {
    let text = emitted(&format!(
        indoc! {r#"
            module Test exposing (wrap)

            {}

            wrap : Nat -> (Nat -> Nat) -> Nat -> Nat
            wrap n k =
              case n of
                Zero ->
                  k

                Succ m ->
                  wrap m (\r -> k n)
        "#},
        NAT
    ));

    assert_eq!(
        function_of(&text, "wrap"),
        indoc! {r#"
            function wrap($loop0, $loop1) {
              let $next0, $next1;
              for (;; $loop0 = $next0, $loop1 = $next1) {
                const n = $loop0, k = $loop1;
                {
                  const $scrutinee = n;
                  if ($scrutinee.$ === "Zero") {
                    {
                      return k;
                    }
                  } else {
                    if ($scrutinee.$ === "Succ") {
                      {
                        const m = $scrutinee.a;
                        $next0 = m;
                        $next1 = (r) => k(n);
                        continue;
                      }
                    } else {
                      return $abort("`wrap`'s case matched no branch");
                    }
                  }
                }
              }
            }
        "#}
    );
}

/// What a derived member whose `combine` names the rest of the walk twice is emitted as grows with
/// its constructor's arity and not faster, whether the walk ends in a call of the member itself,
/// which is a loop, or not.
///
/// The first types are small enough that a copy at each mention is a failed assertion.
///
/// Mutation-checked by copying the rest at every mention in `Generated::place_combine`
/// (`canonical/derivation.rs`, the guard of its `Rest::Folded` arm made `false`): the third
/// argument is asked for in four places.
#[test]
fn a_derived_member_that_names_the_rest_twice_is_emitted_in_proportion_to_its_arity() {
    let measured = |arity: usize, last: &str| {
        let source = format!(
            "{}type Wide\n  = End\n  | Wide{} {last}\n\ninstance Check Wide where\n  derived\n",
            indoc! {r#"
                module Test exposing (Check, Wide)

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

            "#},
            " Int".repeat(arity - 1),
        );
        let package = emitted_package(&[&source]);
        let text = function_of(
            text_of(&package, "Test"),
            "$instance$test_project$Test$Check$test_project$Test$Wide$check",
        );
        assert_eq!(text.contains("for (;;"), last == "Wide", "{}", text);
        for argument in 1..arity {
            let call = format!("$check($a{argument})");
            assert_eq!(text.matches(&call).count(), 1, "{} in:\n{}", call, text);
        }
        text.chars().filter(|c| !c.is_whitespace()).count()
    };

    for last in ["Int", "Wide"] {
        let four = measured(4, last);
        let step = measured(5, last) - four;
        // The names of the later arguments and functions are a digit longer.
        assert!(
            measured(12, last) <= four + 8 * (step + 20),
            "{} and {} a step, then {}",
            four,
            step,
            measured(12, last)
        );
    }
}

/// A record walked by a class whose member answers with a function, and whose `combine` is
/// written with that function's parameter, is a function for each part's answer.
///
/// Mutation-checked by emitting a `Fun` as its body alone in `Emitter::expression`.
#[test]
fn a_record_walked_into_a_function_emits() {
    let package = emitted_package(&[indoc! {r#"
        module Lib exposing (HashWith, run)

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

        run : { a : Int, b : Int, c : Int } -> Int
        run r =
          hashWith r 1
    "#}]);

    let text = text_of(&package, "Lib");
    assert_eq!(
        function_of(text, "$spec$0$hashWith"),
        indoc! {r#"
            function $spec$0$hashWith($value, $p1) {
              return (() => {
              const $scrutinee = $curry($instance$test_project$Lib$HashWith$zelkova_core$Basics$Int$hashWith, 2)($value.a);
              {
                const $3$x = $scrutinee;
                return (() => {
              const $scrutinee = $p1;
              {
                const $4$n = $scrutinee;
                return $3$x((($0$extra) => (() => {
              const $scrutinee = $curry($instance$test_project$Lib$HashWith$zelkova_core$Basics$Int$hashWith, 2)($value.b);
              {
                const $1$x = $scrutinee;
                return (() => {
              const $scrutinee = $0$extra;
              {
                const $2$n = $scrutinee;
                return $1$x($instance$test_project$Lib$HashWith$zelkova_core$Basics$Int$hashWith($value.c, $2$n));
              }
            })();
              }
            })())($4$n));
              }
            })();
              }
            })();
            }
        "#}
    );
}

/// A facade signature written through an imported alias emits the boundary check of the
/// type the alias names, effectful and `unsafe` alike.
///
/// Mutation-checked by building `Type::Type` for an alias in `Type::from_parser_type`: the
/// aliased facade no longer canonicalizes.
#[test]
fn a_facade_behind_an_alias_emits_what_its_expansion_does() {
    let mut interfaces = HashMap::from([
        basics_interface(),
        task_interface(),
        result_interface(),
        string_interface(),
    ]);
    let lib = checked_against(
        indoc! {r#"
            module Lib exposing (Effect, Pair)

            import Task exposing (Task, Failure)
            import Result exposing (Result)

            type alias Effect a = Task (Result Failure a)

            type alias Pair = (Int, Bool)
        "#},
        interfaces.clone(),
    );
    interfaces.insert(lib.canonical.name.name().clone(), lib.to_interface(None));

    let aliased = checked_against(
        indoc! {r#"
            module foreign Test exposing (swap, run)

            import Lib exposing (Effect, Pair)

            unsafe swap : Pair -> Pair

            run : Int -> Effect Pair
        "#},
        interfaces.clone(),
    );
    let written = checked_against(
        indoc! {r#"
            module foreign Test exposing (swap, run)

            import Task exposing (Task, Failure)
            import Result exposing (Result)

            unsafe swap : (Int, Bool) -> (Int, Bool)

            run : Int -> Task (Result Failure (Int, Bool))
        "#},
        interfaces,
    );

    assert_eq!(emit(&aliased), emit(&written));
}

/// The text `facade` emits as over `lib`, with `list` — a `List` of `zelkova-core`, in reach
/// of both — among the unions of the build, and `Task`, `Failure` and `Result` in reach.
fn facade_over_list(list: &str, lib: &str, facade: &str) -> String {
    let list = check_module(
        &PackageName::core(),
        &core_basics_interfaces(),
        &parse_source(list),
    )
    .unwrap_or_else(|error| panic!("expected List to check, got {:?}", error));
    let mut interfaces = HashMap::from([
        basics_interface(),
        char_interface(),
        maybe_interface(),
        task_interface(),
        result_interface(),
        (list.canonical.name.name().clone(), list.to_interface(None)),
    ]);
    let lib = checked_against(lib, interfaces.clone());
    interfaces.insert(lib.canonical.name.name().clone(), lib.to_interface(None));
    let facade = checked_against(facade, interfaces);

    zelkova_js::emit(&facade, true, &Unions::of([&list, &lib, &facade]))
        .unwrap_or_else(|errors| panic!("expected the facade to emit, got {:?}", errors))
}

/// `std/core`'s `List`, the source [`facade_over_list`] is given for the list itself.
const CORE_LIST: &str = include_str!("../../../std/core/src/List.zel");

/// The unions the list tests below name.
const LIST_HOLDERS: &str = indoc! {r#"
    module Lib exposing (Pair(..), Own(..), List(..))

    type Pair a b
      = Pair a b
      | Neither

    type Own a
      = Own a

    type List a
      = Nil
      | Cons a (List a)
"#};

/// A list is handed to an `unsafe` companion as an array and read back as one: the argument
/// is converted ahead of the `try`, into a `const` the call is given in its place, and the
/// result is checked as an array and then converted. `Int`, beside it, is passed as it is.
///
/// Mutation-checked by answering `None` at the head of `Conversions::convert`: `$argument1`
/// and both conversions go missing. And by pushing the converted argument into the call
/// itself, inside the `try`.
#[test]
fn a_list_crosses_an_unsafe_facade_as_an_array_both_ways() {
    let text = facade_over_list(
        CORE_LIST,
        LIST_HOLDERS,
        indoc! {r#"
            module foreign Test exposing (drop)

            import List exposing (List)

            unsafe drop : Int -> List Bool -> List Bool
        "#},
    );

    assert_eq!(
        text,
        indoc! {r#"
            import { $abort, $arrayToList, $isArrayOf, $listToArray } from "../zelkova.mjs";
            import { drop as $companion$drop } from "./Test.companion.mjs";

            function drop(a, b) {
              const $argument1 = $listToArray(b);
              let $returned;
              try {
                $returned = $companion$drop(a, $argument1);
              } catch ($thrown) {
                return $abort("`Test.drop`'s companion threw" + ($thrown instanceof Error ? ": " + $thrown.message : " a value that is not an `Error`"));
              }
              return $isArrayOf($returned, ($v0) => typeof $v0 === "boolean") ? $arrayToList($returned) : $abort("`Test.drop`'s companion returned a value its declared type, `List Bool`, does not admit");
            }

            export { drop };
        "#}
    );
}

/// An effectful facade converts its argument inside the `Task`'s run function, so each run
/// makes an array, and hands `$effect` the conversion of the payload after the continuation.
/// The conversion of a record is an object literal, parenthesised as an arrow's body.
///
/// Mutation-checked by building `$argument0` ahead of the `return`, and by building the last
/// argument of `$effect` without `arrow`.
#[test]
fn an_effectful_facade_converts_a_list_each_time_its_task_runs() {
    let text = facade_over_list(
        CORE_LIST,
        LIST_HOLDERS,
        indoc! {r#"
            module foreign Test exposing (read)

            import List exposing (List)
            import Task exposing (Task, Failure)
            import Result exposing (Result)

            read : List Bool -> Task (Result Failure { items : List Bool })
        "#},
    );

    assert!(
        text.contains(indoc! {r#"
            function read(a) {
              return {$: "Task", a: ($k) => {
                const $argument0 = $listToArray(a);
                return $effect(() => $companion$read($argument0), "#}),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            ", \"Test.read\", $k, ($returned) => ({items: $arrayToList($returned.items)}));"
        ),
        "got:\n{}",
        text
    );
}

/// A union is converted by a function of its own, named by which of its arguments hold a
/// list and taking the conversion of each of those: only the constructor holding one is
/// built again, and an argument that holds none is the same value.
///
/// Mutation-checked by leaving `places` out of `conversion`'s name, which makes the two uses
/// of `Pair` one function, and by pushing a case for every constructor in
/// `Conversions::union`, which builds `Neither` again.
#[test]
fn a_union_is_converted_by_the_arguments_that_hold_a_list() {
    let text = facade_over_list(
        CORE_LIST,
        LIST_HOLDERS,
        indoc! {r#"
            module foreign Test exposing (first, second)

            import List exposing (List)
            import Lib exposing (Pair)

            unsafe first : Pair (List Int) Int -> Int
            unsafe second : Pair Int (List (List Int)) -> Int
        "#},
    );

    assert!(
        text.contains(indoc! {r#"
            function $send$test_project$Lib$Pair$0($v0, $p0) {
              switch ($v0.$) {
                case "Pair":
                  return {$: "Pair", a: $p0($v0.a), b: $v0.b};
                default:
                  return $v0;
              }
            }

            function $send$test_project$Lib$Pair$1($v0, $p1) {
              switch ($v0.$) {
                case "Pair":
                  return {$: "Pair", a: $v0.a, b: $p1($v0.b)};
                default:
                  return $v0;
              }
            }
        "#}),
        "got:\n{}",
        text
    );
    assert!(
        text.contains(
            "$send$test_project$Lib$Pair$1(a, ($v0) => $listToArray($v0, ($v1) => $listToArray($v1)))"
        ),
        "got:\n{}",
        text
    );
}

/// A union with a constructor ending in itself is converted by a loop, which builds each
/// such value with its last field to be filled and fills it on the next turn. A
/// constructor whose recursive argument is not the last one calls the function on it.
///
/// Mutation-checked by answering `false` in `ends_in_itself`.
#[test]
fn a_union_ending_in_itself_is_converted_by_a_loop() {
    let text = facade_over_list(
        CORE_LIST,
        indoc! {r#"
            module Lib exposing (Chain(..))

            import List exposing (List)

            type Chain
              = End
              | Link (List Int) Chain
              | Fork Chain Int
        "#},
        indoc! {r#"
            module foreign Test exposing (length)

            import Lib exposing (Chain)

            unsafe length : Chain -> Int
        "#},
    );

    assert!(
        text.contains(indoc! {r#"
            function $send$test_project$Lib$Chain($v0) {
              const $root = {a: undefined};
              let $into = $root;
              let $field = "a";
              for (;;) {
                switch ($v0.$) {
                  case "Link": {
                    const $built = {$: "Link", a: $listToArray($v0.a), b: undefined};
                    $into[$field] = $built;
                    $into = $built;
                    $field = "b";
                    $v0 = $v0.b;
                    continue;
                  }
                  case "Fork":
                    $into[$field] = {$: "Fork", a: $send$test_project$Lib$Chain($v0.a), b: $v0.b};
                    return $root.a;
                  default:
                    $into[$field] = $v0;
                    return $root.a;
                }
              }
            }
        "#}),
        "got:\n{}",
        text
    );
}

/// A type no list is in is passed and returned as it is, whatever unions it names, and so is
/// a module's own `List`, which shares nothing with `std/core`'s but its spelling.
///
/// Mutation-checked by comparing the unqualified name alone in `Unions::is_list`, and by
/// answering `true` for a union in `Conversions::known_to_hold`: a conversion is emitted
/// either way.
#[test]
fn a_type_with_no_list_in_it_is_not_converted() {
    let text = facade_over_list(
        CORE_LIST,
        LIST_HOLDERS,
        indoc! {r#"
            module foreign Test exposing (same)

            import Lib exposing (Pair, Own)

            unsafe same : Pair (Own Int) (Int, Bool) -> Lib.List Int -> Lib.List Int
        "#},
    );

    assert!(text.contains("$companion$same(a, b)"), "got:\n{}", text);
    assert!(
        text.contains("$is$test_project$Lib$List($returned, ($v0) => "),
        "got:\n{}",
        text
    );
    for conversion in ["$send$", "$receive$", "$argument", "ToArray", "ToList"] {
        assert!(!text.contains(conversion), "got:\n{}", text);
    }
}

/// The `List` of a `zelkova-core` fork that declares other constructors is an ordinary
/// union: the runtime's conversions build and read `Nil` and `Cons a (List a)`, which that
/// program has none of.
///
/// Mutation-checked by answering `true` in `Unions::is_list` once the name matches.
#[test]
fn a_forked_list_of_another_shape_crosses_as_its_union() {
    let text = facade_over_list(
        indoc! {r#"
            module List exposing (List)

            type List a
              = Nil
              | Cons (List a) a
        "#},
        LIST_HOLDERS,
        indoc! {r#"
            module foreign Test exposing (back)

            import List exposing (List)

            unsafe back : List Bool -> List Bool
        "#},
    );

    assert!(text.contains("$companion$back(a)"), "got:\n{}", text);
    assert!(
        text.contains("$is$zelkova_core$List$List($returned, ($v0) => typeof $v0 === \"boolean\") ? $returned :"),
        "got:\n{}",
        text
    );
}
