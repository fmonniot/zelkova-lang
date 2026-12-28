//! The unused-import warning: which `import` lines, and which names on one, a module is
//! told it never uses, and which ones it is not.
//!
//! Most tests check a package of whole modules with the real checker, so a case that
//! claims an import is needed is one the rest of the compiler accepts.

use std::collections::HashMap;

use indoc::indoc;
use zelkova_compiler::canonical::{self, Warning};
use zelkova_compiler::name::Name;
use zelkova_compiler::{
    CompilationWarning, Interface, PackageName, PhaseError, check_module, check_module_recovering,
    dependencies::Outcome,
};

mod support;

use support::*;

/// One of everything an `exposing` list can name.
const WIDGET: &str = indoc! {r#"
    module Widget exposing (Size(..), Pair, Label, Ranked, Box(..), label, size, (<+>), same)

    type Size = Small | Large

    type Box a = Box a

    type alias Pair = (Size, Size)

    type Label = Label

    class Ranked a where
      rank : a -> a -> a

      derived rank
        matched = True
        differed _ _ = False
        combine x y = x

    infix left 6 (<+>) = add

    add : Size -> Size -> Size
    add a b = a

    label : Label
    label = Label

    size : Size
    size = Small

    instance Ranked Size where
      rank a b = True

    same : a -> a
    same x = x
"#};

/// [`WIDGET`], whose class has a derivation that checks at `Bool` answers.
fn widget() -> String {
    WIDGET.replace("rank : a -> a -> a", "rank : a -> a -> Bool")
}

/// Check `sources` as one package, insisting that every module checks, and return the
/// message of each warning about `Main`.
fn warnings(sources: &[&str]) -> Vec<String> {
    let modules = check_package_modules(sources);
    module_named(&modules, "Main")
        .canonical
        .warnings
        .iter()
        .map(PhaseError::message)
        .collect()
}

/// The warnings about a module `Main` that holds `import` and `body`, beside [`widget`].
fn main_warnings(import: &str, body: &str) -> Vec<String> {
    let main = format!("module Main exposing ()\n\n{}\n\n{}\n", import, body);
    warnings(&[&widget(), &main])
}

/// `ERR-10`'s acceptance: an exposed name nothing references is found, whether the line is
/// used some other way or not at all.
///
/// Mutation-checked by returning an empty list from `unused_imports`.
#[test]
fn an_import_nothing_references_is_reported() {
    for import in [
        "import Widget",
        "import Widget as W",
        "import Widget exposing ()",
        "import Widget exposing (..)",
        "import Widget exposing (label)",
        "import Widget exposing (label, Size(..), (<+>), Ranked)",
    ] {
        assert_eq!(
            main_warnings(import, "x = 1"),
            vec!["the import of `Widget` is never used"],
            "{}",
            import
        );
    }
}

/// The other half: an import whose every name is referenced gives nothing, in each place a
/// name can be written.
///
/// Mutation-checked one lookup at a time, by not recording it in the environment: values,
/// types, constructors, operators and classes each turn a case red, and so does leaving
/// `qualified_by` answering `false`.
#[test]
fn an_import_used_in_any_way_is_not_reported() {
    for (import, body) in [
        // A value, bare, qualified and through an alias.
        ("import Widget exposing (label)", "x = label"),
        ("import Widget", "x = Widget.label"),
        ("import Widget as W", "x = W.label"),
        ("import Widget exposing (..)", "x = label"),
        // A type, in an annotation, a declaration, an alias, and written qualified.
        ("import Widget exposing (Size)", "f : Size -> Int\nf x = 1"),
        ("import Widget", "f : Widget.Size -> Int\nf x = 1"),
        ("import Widget exposing (Size)", "type Own = Own Size"),
        (
            "import Widget exposing (Size)",
            "type alias Own = (Size, Size)",
        ),
        ("import Widget exposing (Pair)", "f : Pair -> Int\nf x = 1"),
        ("import Widget exposing (..)", "f : Pair -> Int\nf x = 1"),
        // `Size(..)`, for its type alone, or for a constructor in an expression or a
        // pattern alone.
        (
            "import Widget exposing (Size(..))",
            "f : Size -> Int\nf x = 1",
        ),
        ("import Widget exposing (Size(..))", "x = Small"),
        (
            "import Widget exposing (Label, Box(..))",
            "f : Label -> Int\nf x = 1\n\ng (Box a) = a",
        ),
        ("import Widget", "g (Widget.Box a) = a"),
        ("import Widget exposing (..)", "x = Small"),
        // An operator, applied, on its own, and with everything exposed.
        ("import Widget exposing ((<+>), size)", "x = size <+> size"),
        ("import Widget exposing ((<+>))", "x = (<+>)"),
        ("import Widget exposing (..)", "x = (<+>)"),
        // A class, in a context and an instance head, or for a member alone, which may
        // also be exposed on its own.
        (
            "import Widget exposing (Ranked)",
            "f : Ranked a => a -> a\nf x = x",
        ),
        ("import Widget", "f : Widget.Ranked a => a -> a\nf x = x"),
        (
            "import Widget exposing (Ranked)",
            "type Own = Own\n\ninstance Ranked Own where\n  rank a b = True",
        ),
        (
            "import Widget exposing (Ranked)",
            "type Own = Own\n\ninstance Ranked Own where\n  derived",
        ),
        (
            "import Widget exposing (Ranked)",
            "class Ranked a => Higher a where\n  higher : a -> a",
        ),
        (
            "import Widget exposing (Ranked, size)",
            "x = rank size size",
        ),
        ("import Widget exposing (rank, size)", "x = rank size size"),
        (
            "import Widget exposing (..)",
            "f : Ranked a => a -> a\nf x = x",
        ),
        // Inside a class signature, a derivation and an instance's binding.
        (
            "import Widget exposing (Size)",
            "class Measured a where\n  measure : a -> Size",
        ),
        (
            "import Widget exposing (same)",
            "class Flat a where\n  flat : a -> a -> Bool\n\n  derived flat\n    matched = same True\n    differed _ _ = False\n    combine x y = x",
        ),
        (
            "import Widget exposing (same)",
            "type Own = Own\n\nclass Flat a where\n  flat : a -> a\n\ninstance Flat Own where\n  flat x = same x",
        ),
        // Inside a `case`, under a name bound by the branch, and in a `let`.
        (
            "import Widget exposing (Size(..), size)",
            "f x =\n  case x of\n    Small ->\n      1\n\n    other ->\n      2\n\ny = size",
        ),
    ] {
        assert_eq!(
            main_warnings(import, body),
            Vec::<String>::new(),
            "{}\n\n{}",
            import,
            body
        );
    }
}

/// The type of an `infix` declaration's function is read before anything else is, and a
/// facade's signatures by a path of their own; a name used only there is used.
///
/// Mutation-checked by not recording a type lookup.
#[test]
fn a_name_only_an_infix_function_or_a_facade_uses_is_used() {
    assert_eq!(
        main_warnings(
            "import Widget exposing (Pair)",
            "infix left 5 (<!>) = join\n\njoin : Int -> Int -> Pair\njoin a b = join a b",
        ),
        Vec::<String>::new()
    );

    let facade = "module foreign Main exposing (go)\n\nimport Widget exposing (Label, Size)\n\nunsafe go : Label -> Int\n";
    assert_eq!(
        warnings(&[&widget(), facade]),
        vec!["`Size` is imported from `Widget` and never used"]
    );
}

/// A line that is used some other way is reported for the names on it that are not, all in
/// one warning, and a use of the qualified spelling is no use of the bare one.
///
/// Mutation-checked by keeping the used entries instead of the unused ones, and by reading
/// `Upper(_, Public)` as used only for its type name.
#[test]
fn the_unused_names_of_a_line_in_use_are_named_together() {
    assert_eq!(
        main_warnings(
            "import Widget exposing (label, size, Size(..), (<+>), Ranked)",
            "x = label"
        ),
        vec!["`size`, `Size(..)`, `(<+>)` and `Ranked` are imported from `Widget` and never used"]
    );
    assert_eq!(
        main_warnings("import Widget exposing (label)", "x = Widget.label"),
        vec!["`label` is imported from `Widget` and never used"]
    );
    // A parameter stands in front of the import.
    //
    // Mutation-checked by asking the parent before the scope's own bindings in
    // `ScopedEnvironment::find_value`, which records the parameter as a use.
    assert_eq!(
        main_warnings(
            "import Widget exposing (label, size)",
            "f label = label\n\ny = size"
        ),
        vec!["`label` is imported from `Widget` and never used"]
    );
    // Asking how many constructors a type has names none of them.
    //
    // Mutation-checked by reading the constructors in `refutable_part` with
    // `find_type_constructor`, which marks every constructor in scope as used.
    assert_eq!(
        main_warnings(
            "import Widget exposing (Size(..), Box(..), same)",
            "f x =\n  let\n    (Box y) = x\n  in\n  same y"
        ),
        vec!["`Size(..)` is imported from `Widget` and never used"]
    );
}

/// An `exposing (..)` nothing uses bare, on a line used qualified, names nothing to take
/// out and is not reported.
///
/// Mutation-checked by dropping `!used_otherwise` from the condition for a whole line.
#[test]
fn an_open_import_used_qualified_is_not_reported() {
    assert_eq!(
        main_warnings("import Widget exposing (..)", "x = Widget.label"),
        Vec::<String>::new()
    );
}

/// Each line gets its own warning, in the order the lines are written, and the entries of
/// one in the order they are.
///
/// Mutation-checked by reversing `imports` in `unused_imports`.
#[test]
fn warnings_are_in_source_order() {
    let main = indoc! {r#"
        module Main exposing ()

        import Zed
        import Widget exposing (size, label, Size)
        import Alpha

        x = label
    "#};
    assert_eq!(
        warnings(&[
            &widget(),
            "module Zed exposing ()\n\nz = 1\n",
            "module Alpha exposing ()\n\na = 1\n",
            main,
        ]),
        vec![
            "the import of `Zed` is never used",
            "`size` and `Size` are imported from `Widget` and never used",
            "the import of `Alpha` is never used",
        ]
    );
}

/// A warning is a diagnostic of its own severity: the line, or each unused name, under a
/// primary caret, and what to do about it as a note.
///
/// Mutation-checked by rendering `as_diagnostic` at an error's severity, and by labelling
/// only the first unused name.
#[test]
fn a_warning_renders_at_its_own_severity_under_what_it_is_about() {
    use codespan_reporting::diagnostic::{LabelStyle, Severity};

    let main = indoc! {r#"
        module Main exposing ()

        import Widget exposing (size, label, Size)
        import Zed as Z

        x = label
    "#};
    let modules = check_package_modules(&[&widget(), "module Zed exposing ()\n\nz = 1\n", main]);
    let file = {
        let mut sources = zelkova_compiler::source::SourceFiles::new();
        let ids = zelkova_compiler::source::load_package_sources_into(
            &std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../std/core"),
            zelkova_compiler::source::SourceRoot::Src,
            None,
            &zelkova_compiler::source::Overlay::new(),
            &mut sources,
        )
        .expect("std/core loads");
        ids[0]
    };
    let rendered: Vec<_> = module_named(&modules, "Main")
        .canonical
        .warnings
        .iter()
        .map(|warning| {
            let diagnostic = CompilationWarning {
                warning: warning.clone(),
                module: Name::new("Main"),
                file: Some(file),
            }
            .as_diagnostic();
            assert_eq!(diagnostic.severity, Severity::Warning);
            let underlined: Vec<&str> = diagnostic
                .labels
                .iter()
                .map(|label| {
                    assert_eq!(label.style, LabelStyle::Primary);
                    &main[label.range.clone()]
                })
                .collect();
            (diagnostic.message, underlined, diagnostic.notes)
        })
        .collect();

    assert_eq!(
        rendered,
        vec![
            (
                "[Main] `size` and `Size` are imported from `Widget` and never used".to_string(),
                vec!["size", "Size"],
                vec!["take them out of the `exposing` list".to_string()],
            ),
            (
                "[Main] the import of `Zed` is never used".to_string(),
                vec!["import Zed as Z"],
                vec!["delete the line".to_string()],
            ),
        ]
    );
}

/// A module canonicalization found an error in is told of no unused import: the name that
/// did not resolve may be the use. So is one in a scope an import left incomplete, and one
/// with a declaration that did not parse. An error of the typer leaves the warning, since
/// every name has resolved by then.
///
/// Mutation-checked by computing the warnings whatever `errors` holds (the first two cases)
/// and whatever `is_incomplete` answers (the last two).
#[test]
fn a_module_with_an_unresolved_name_or_an_incomplete_scope_is_not_warned() {
    let interfaces: HashMap<Name, Interface> = check_package_modules(&[&widget()])
        .iter()
        .map(|module| {
            (
                module.canonical.name.name().clone(),
                module.to_interface(None),
            )
        })
        .chain([basics_interface(), char_interface()])
        .collect();
    let found = |interfaces: &HashMap<Name, Interface>, source: &str| {
        let Outcome::Module(module, errors) =
            check_module_recovering(&test_package(), interfaces, &parse_source(source))
        else {
            panic!("a module always comes back");
        };
        (module.canonical.warnings, errors.len())
    };

    let unresolved = "module Main exposing ()\n\nimport Widget exposing (label)\n\nx = lable\n";
    assert_eq!(found(&interfaces, unresolved), (vec![], 1));

    let missing =
        "module Main exposing ()\n\nimport Widget exposing (label)\nimport Nowhere\n\nx = 1\n";
    assert_eq!(found(&interfaces, missing), (vec![], 1));

    let mut incomplete = interfaces.clone();
    if let Some(widget) = incomplete.get_mut(&Name::new("Widget")) {
        widget.incomplete = true;
    }
    let unused = "module Main exposing ()\n\nimport Widget exposing (label)\n\nx = 1\n";
    assert_eq!(found(&incomplete, unused), (vec![], 0));

    let parsed =
        parser_recovering("module Main exposing ()\n\nimport Widget\n\ntype = 1\n\nx = 1\n");
    let canonical::Canonicalized { module, errors } =
        canonical::canonicalize_recovering(&test_package(), &interfaces, &parsed);
    assert!(errors.is_empty(), "got {:?}", errors);
    assert_eq!(module.warnings, vec![]);

    let mistyped =
        "module Main exposing ()\n\nimport Widget exposing (label)\n\nx : Int\nx = 'a'\n";
    let (warnings, errors) = found(&interfaces, mistyped);
    assert_eq!((warnings.len(), errors), (1, 1));
}

/// What parsed of `source`, some declaration of which does not parse.
fn parser_recovering(source: &str) -> zelkova_syntax::parser::Module {
    let file =
        codespan_reporting::files::SimpleFile::new("Main.zel".to_string(), source.to_string());
    let parsed = zelkova_syntax::parser::parse_recovering(&file);
    assert!(!parsed.failures.is_empty(), "a declaration does not parse");
    parsed.module.expect("the header parses")
}

/// A default import the file does not write is not its business. One it writes is reported
/// like any other, unless the line keeps out of scope something the default would bring in:
/// deleting it would then change what the module means, so only its unused names are.
///
/// Mutation-checked by making `is_narrowed_by` answer `false` (the narrowing lines are
/// reported whole) and `true` (the full ones are not), and by leaving the alias out of it.
#[test]
fn a_written_default_import_is_reported_unless_it_narrows_the_default() {
    let whole = |module: &str| vec![format!("the import of `{}` is never used", module)];

    assert_eq!(main_warnings("", "x = 'a'"), Vec::<String>::new());

    assert_eq!(
        main_warnings("import Basics exposing (..)", "x = 'a'"),
        whole("Basics")
    );
    assert_eq!(
        main_warnings("import Char exposing (Char)", "x = 1"),
        whole("Char")
    );
    assert_eq!(
        main_warnings("import Char exposing (..)", "x = 1"),
        whole("Char")
    );

    assert_eq!(
        main_warnings("import Basics", "x = 'a'"),
        Vec::<String>::new()
    );
    assert_eq!(
        main_warnings("import Basics as B", "x = 'a'"),
        Vec::<String>::new()
    );
    assert_eq!(
        main_warnings("import Basics as B exposing (..)", "x = 'a'"),
        Vec::<String>::new()
    );
    assert_eq!(
        main_warnings("import Basics exposing (Int, Bool)", "x : Int\nx = 1"),
        vec!["`Bool` is imported from `Basics` and never used"]
    );
    assert_eq!(
        main_warnings("import Basics exposing (Int)", "x = 'a'"),
        vec!["`Int` is imported from `Basics` and never used"]
    );
}

/// The type a default import exposes is not reported on a line used some other way. Without
/// it the line would still replace the default, and `Maybe` and `Just` would be out of scope.
/// Another entry of the line is reported as ever, and so is a line nothing uses.
///
/// Mutation-checked by making `DefaultImport::exposes_itself` answer `false`, and by
/// counting the used entries only once it has taken its own out, which loses the last case.
#[test]
fn the_type_a_default_import_exposes_is_not_reported_on_a_used_line() {
    let maybe = indoc! {r#"
        module Maybe exposing (Maybe(..), map, withDefault)

        type Maybe a = Just a | Nothing

        map : Maybe a -> Maybe a
        map m = m

        withDefault : a -> Maybe a -> a
        withDefault a m = a
    "#};
    let main_warnings = |import: &str, body: &str| {
        let main = format!("module Main exposing ()\n\n{}\n\n{}\n", import, body);
        warnings(&[maybe, &main])
    };
    let none = Vec::<String>::new();

    for line in [
        "import Maybe exposing (Maybe(..))",
        "import Maybe exposing (Maybe)",
    ] {
        assert_eq!(
            main_warnings(line, "x = Maybe.withDefault 1"),
            none,
            "{line}"
        );
    }
    assert_eq!(
        main_warnings(
            "import Maybe as M exposing (Maybe(..))",
            "x = M.withDefault 1"
        ),
        none
    );
    assert_eq!(
        main_warnings(
            "import Maybe exposing (Maybe(..), map)",
            "x = Maybe.withDefault 1"
        ),
        vec!["`map` is imported from `Maybe` and never used"]
    );
    assert_eq!(
        main_warnings("import Maybe exposing (Maybe(..))", "x = 'a'"),
        vec!["the import of `Maybe` is never used"]
    );
}

/// The two checks of an import that brings an instance and nothing the module names. With
/// `import Colour` the line is reported, and without it the module still checks: `Palette`,
/// which is where the `Colour` comes from, carries the instance too.
///
/// Mutation-checked by treating every import that carries an instance as one that matters.
#[test]
fn an_import_that_only_brings_an_instance_is_unused_and_can_go() {
    let same = "module Same exposing (Same)\n\nclass Same a where\n  same : a -> a -> Bool\n";
    let colour = indoc! {r#"
        module Colour exposing (Colour(..))

        import Same exposing (Same)

        type Colour = Red | Blue

        instance Same Colour where
          same a b = True
    "#};
    let palette = "module Palette exposing (primary)\n\nimport Colour exposing (Colour(..))\n\nprimary : Colour\nprimary = Red\n";
    let main = indoc! {r#"
        module Main exposing ()

        import Colour
        import Palette
        import Same exposing (same)

        x = same Palette.primary Palette.primary
    "#};

    assert_eq!(
        warnings(&[same, colour, palette, main]),
        vec!["the import of `Colour` is never used"]
    );
    let without = main.replace("import Colour\n", "");
    assert_eq!(
        warnings(&[same, colour, palette, &without]),
        Vec::<String>::new()
    );
}

/// A derived instance reads a union's constructors off the module that declares it, which
/// has to be imported whether or not anything names it: the head may reach the union
/// through an alias of another module.
///
/// Mutation-checked by not recording the declaration `find_union` answers.
#[test]
fn an_import_only_a_derivation_reads_is_used() {
    let colour = "module Colour exposing (Colour(..))\n\ntype Colour = Red | Blue\n";
    let palette = "module Palette exposing (Hue)\n\nimport Colour exposing (Colour)\n\ntype alias Hue = Colour\n";
    let main = indoc! {r#"
        module Main exposing ()

        import Colour
        import Palette exposing (Hue)

        class Flat a where
          flat : a -> a -> Bool

          derived flat
            matched = True
            differed _ _ = False
            combine x y = x

        instance Flat Hue where
          derived
    "#};
    assert_eq!(warnings(&[colour, palette, main]), Vec::<String>::new());
}

/// The interfaces of `modules`, each checked as a module of `zelkova-core` in order, and
/// the warnings about the last of them.
fn core_warnings(modules: &[&str]) -> Vec<Warning> {
    let core = PackageName::core();
    let mut interfaces = HashMap::new();
    let mut warnings = Vec::new();
    for source in modules {
        let module = check_module(&core, &interfaces, &parse_source(source))
            .unwrap_or_else(|error| panic!("expected a module that checks, got {:?}", error));
        interfaces.insert(
            module.canonical.name.name().clone(),
            module.to_interface(None),
        );
        warnings = module.canonical.warnings;
    }
    warnings
}

/// A module of `zelkova-core` receives no default imports, so the `List` behind a list
/// literal or pattern and the `Basics` behind a prefix `-` are ones it imports and need not
/// name.
///
/// Mutation-checked by not recording the declaration `declared_union` answers, and then
/// `declared_value`.
#[test]
fn an_import_only_a_list_or_a_negation_needs_is_used() {
    let list = "module List exposing (List)\n\ntype List a = Nil | Cons a (List a)\n";
    for body in [
        "x = [1, 2]",
        "x = []",
        "f [a] = 1\nf _ = 2",
        "f (a :: b) = 1\nf _ = 2",
    ] {
        let main = format!("module Main exposing ()\n\nimport List\n\n{}\n", body);
        assert_eq!(core_warnings(&[list, &main]), vec![], "{}", body);
    }
    let main = "module Main exposing ()\n\nimport List\n\nx = 1\n";
    assert_eq!(core_warnings(&[list, main]).len(), 1);

    let basics = "module Basics exposing (Int, negate)\n\ntype Int = Int\n\nnegate : Int -> Int\nnegate x = x\n";
    let main = "module Main exposing ()\n\nimport Basics\n\nf x = -x\n";
    assert_eq!(core_warnings(&[basics, main]), vec![]);
}

/// In `zelkova-core` a literal has a type no import supplied, so an instance declared beside
/// a scalar may arrive through a line nothing names. Such a line is not reported: here the
/// module does not check without it.
///
/// Mutation-checked by making `matters_unused` answer `false` for a module of
/// `zelkova-core`.
#[test]
fn an_import_that_brings_a_scalars_instance_to_core_is_not_reported() {
    let same = "module Same exposing (Same)\n\nclass Same a where\n  same : a -> a\n";
    let basics = "module Basics exposing (Int)\n\nimport Same exposing (Same)\n\ntype Int = Int\n\ninstance Same Int where\n  same x = x\n";
    let main =
        "module Main exposing ()\n\nimport Basics\nimport Same exposing (same)\n\nx = same 1\n";

    assert_eq!(core_warnings(&[same, basics, main]), vec![]);

    let core = PackageName::core();
    let mut interfaces = HashMap::new();
    for source in [same, basics] {
        let module = check_module(&core, &interfaces, &parse_source(source)).expect("checks");
        interfaces.insert(
            module.canonical.name.name().clone(),
            module.to_interface(None),
        );
    }
    let without = main.replace("import Basics\n", "");
    assert!(check_module(&core, &interfaces, &parse_source(&without)).is_err());
}
