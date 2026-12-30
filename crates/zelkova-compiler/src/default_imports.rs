//! The imports every module gets without writing them.
//!
//! Zelkova's standard library is reachable from a module that imports nothing:
//! `Int`, `Bool`, `True`, `+` and `<|` resolve in a file whose only declaration is
//! `x = 1 + 2`, and `Maybe`, `Just`, `List.map` and `String.length` resolve there
//! too. [*The default
//! imports*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports) is the rule; this
//! module is the list it names, plus the two questions asked of that list.
//!
//! # Why the list lives here and not in canonicalization
//!
//! Two phases need it, for two halves of one behaviour.
//! `canonical::environment::new_environment`
//! turns each entry into a [`parser::Import`] and runs it through `process_import`
//! ahead of the module's own, so a name arriving implicitly is indistinguishable
//! from one written by hand. [`dependencies::ModuleWalker::new`](crate::dependencies::ModuleWalker::new)
//! adds the matching edge to the import graph, because a module can only resolve
//! against an [`Interface`] that already exists — so
//! `Basics` has to be *checked* before the module that never named it, and nothing
//! but the dependency graph decides that order.
//!
//! Neither phase owns the other, and a copy of the list in each would be two lists.
//! So it sits beside them both, in a module that is the list and nothing else.
//!
//! # Where the cycle does not happen
//!
//! `Basics` cannot implicitly import `Basics`, and `Maybe` implicitly importing
//! `Result` importing `Maybe` is exactly the loop
//! [`dependencies`](crate::dependencies) exists to reject. What keeps the
//! graph acyclic is a property of the *package*, not of any one entry: `zelkova-core`
//! — the package the eight belong to — is the exception, and it is all-or-nothing.
//! No module of it receives any of the eight, not the eight themselves and not the
//! facades they are built from, so nothing in the package can ever close a loop
//! through an implicit edge.
//! [`PackageName::is_core`](crate::PackageName::is_core) is that question,
//! asked of the package's own name rather than of its module names:
//! [`resolve::visible_modules`](crate::resolve::visible_modules) rejects any
//! package other than `zelkova-core` that declares one of the eight, before any module
//! of it is compiled, so a package this is true for is `zelkova-core` by construction
//! rather than merely by what it happens to contain. Every module of every other
//! package receives all eight, whatever it imports and whatever imports it. [*The
//! default imports*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports) is the rule in
//! full, and [`DEC-17`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-17.md) is why it is scoped to the
//! package rather than judged from the import graph.
//!
//! `zelkova-core`'s own modules write every import they use — `Basics.zel`,
//! `Maybe.zel`, `Result.zel` and `Bitwise.zel` already do — which is what makes the
//! exception affordable: nothing in the package spends an entry it does not receive.
//!
//! [`implicit_imports`] and `dependencies::add_default_import_edges` are asked the
//! same question rather than each deriving their own answer: both take an `is_core`
//! argument that traces back to one `PackageName::is_core` call, so a package is
//! exempt to `new_environment` exactly when it is to `ModuleWalker::new`.
//!
//! # An implicit import is never a diagnostic
//!
//! A synthesised import has no source text behind it, so its span is
//! [`NodeSpan::none`] and any error raised from it would render with no caret — a
//! message about an `import` line the user never wrote. [`implicit_imports`]
//! therefore applies an entry only when the package genuinely provides what that
//! entry asks for: the module has to have been checked already, and a `Maybe(..)`
//! or `List` entry additionally has to find that type declared in the interface,
//! and a `Maybe(..)` entry has to find its constructors exposed.
//! Anything missing is left out, and the names it would have brought fail at the
//! place they are *used*, with a caret under them.
//!
//! That is what makes the list land in stages without a second change: `Char` is
//! an `.ignored` file under `std/core/src` today, so its entry does nothing, and
//! starts working on the day the module compiles — `List`'s, `String`'s and
//! `Task`'s already do, since `LANG-46`, `LANG-73` and `LANG-74`.

use super::Interface;
use super::name::Name;
use std::collections::HashMap;
use zelkova_syntax::parser;
use zelkova_syntax::position::NodeSpan;

/// What a default import makes available **unqualified**, beyond the qualified
/// spelling that every import provides.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unqualified {
    /// `exposing (..)` — everything the module exposes.
    Everything,
    /// `exposing (<Module>)` — the type the module is named after, without its
    /// constructors.
    Type,
    /// `exposing (<Module>(..))` — that type together with its constructors.
    TypeAndVariants,
    /// No `exposing` clause at all: the module's names are reachable only under
    /// its own prefix.
    Nothing,
}

/// One entry of the default import list.
///
/// [`Unqualified::Type`] and [`Unqualified::TypeAndVariants`] name no type of
/// their own because every entry using them exposes a type spelled exactly like
/// its module — `List` from `List`, `Maybe` from `Maybe`, `Result` from `Result`,
/// `Task` from `Task`, `Char` from `Char`, `String` from `String`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DefaultImport {
    pub module: &'static str,
    pub unqualified: Unqualified,
}

/// The eight modules every Zelkova module behaves as though it began by importing.
///
/// This is [*The default
/// imports*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports) verbatim, in the
/// order the chapter writes them. `Maybe` and `Result` bring their constructors
/// because matching on them is the ordinary way to use them; `List`, `Task`, `Char`
/// and `String` come as bare types because their modules' functions read better
/// qualified.
pub const DEFAULT_IMPORTS: &[DefaultImport] = &[
    DefaultImport {
        module: "Basics",
        unqualified: Unqualified::Everything,
    },
    DefaultImport {
        module: "List",
        unqualified: Unqualified::Type,
    },
    DefaultImport {
        module: "Maybe",
        unqualified: Unqualified::TypeAndVariants,
    },
    DefaultImport {
        module: "Result",
        unqualified: Unqualified::TypeAndVariants,
    },
    DefaultImport {
        module: "Task",
        unqualified: Unqualified::Type,
    },
    DefaultImport {
        module: "Char",
        unqualified: Unqualified::Type,
    },
    DefaultImport {
        module: "String",
        unqualified: Unqualified::Type,
    },
    DefaultImport {
        module: "Tuple",
        unqualified: Unqualified::Nothing,
    },
];

impl DefaultImport {
    /// This entry's module name.
    pub fn name(&self) -> Name {
        Name::new(self.module)
    }

    /// The `import` this entry stands for, as though it had been written at the
    /// top of the file.
    ///
    /// The span is [`NodeSpan::none`]: there is no source text behind it, and a
    /// diagnostic that would have underlined this line renders without a caret
    /// rather than pointing at an arbitrary one.
    pub fn to_import(&self) -> parser::Import {
        let name = self.name();
        let exposed = |privacy| {
            parser::Exposing::Explicit(vec![parser::Exposed::bare(parser::ExposedKind::Upper(
                name.clone(),
                privacy,
            ))])
        };

        let exposing = match self.unqualified {
            Unqualified::Everything => parser::Exposing::Open,
            Unqualified::Type => exposed(parser::Privacy::Private),
            Unqualified::TypeAndVariants => exposed(parser::Privacy::Public),
            // What the grammar builds for an `import` with no `exposing` clause.
            Unqualified::Nothing => parser::Exposing::Explicit(vec![]),
        };

        parser::Import {
            name,
            alias: None,
            exposing,
            span: NodeSpan::none(),
        }
    }

    /// Whether `written`, an `import` of this entry's module, leaves out of scope something
    /// this entry would have brought in: the module's own name as a qualifier, which an
    /// alias replaces, or a bare name. Writing such a line has an effect though nothing
    /// uses it, and deleting it brings the names back.
    pub(crate) fn is_narrowed_by(&self, written: &parser::Import) -> bool {
        let exposes = |public: bool| match &written.exposing {
            parser::Exposing::Open => true,
            parser::Exposing::Explicit(entries) => entries.iter().any(|entry| {
                matches!(
                    &entry.kind,
                    parser::ExposedKind::Upper(name, privacy)
                        if *name == self.name()
                            && (!public || *privacy == parser::Privacy::Public)
                )
            }),
        };

        written.alias.is_some()
            || !match self.unqualified {
                Unqualified::Everything => matches!(written.exposing, parser::Exposing::Open),
                Unqualified::Type => exposes(false),
                Unqualified::TypeAndVariants => exposes(true),
                Unqualified::Nothing => true,
            }
    }

    /// Whether `kind`, an entry of an `import` of this entry's module, is the type this
    /// entry exposes by itself: the `Maybe(..)` of `import Maybe exposing (Maybe(..))`.
    /// Taken off the line it is not merely gone, as any other name would be: the line still
    /// replaces this entry, so a name the module had for free leaves its scope.
    pub(crate) fn exposes_itself(&self, kind: &parser::ExposedKind) -> bool {
        matches!(
            self.unqualified,
            Unqualified::Type | Unqualified::TypeAndVariants
        ) && matches!(kind, parser::ExposedKind::Upper(name, _) if *name == self.name())
    }

    /// Whether `interface` provides what this entry asks of it.
    ///
    /// An `exposing (Maybe(..))` entry against a module that declares no `Maybe`
    /// would raise [`EnvError::UnionNotFound`](crate::canonical::environment::EnvError::UnionNotFound)
    /// from an `import` nobody wrote. Rather than report that, the entry is
    /// dropped — see this module's documentation.
    ///
    /// The test for a [`Unqualified::Type`] or [`Unqualified::TypeAndVariants`]
    /// entry is that the interface declares a **union** of the module's own name.
    /// That is what `Maybe`, `Result` and `List` are, and `Char` and `String`, whose
    /// declarations in `std/core` are each a one-constructor union of their own name, as
    /// is [`Task`](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#effects). The chapter does
    /// not oblige `Task` to be a union: a type alias satisfies this entry too, and if it
    /// were a type the compiler knows without a declaration, this entry would be
    /// silently dropped and nothing here would go red.
    ///
    /// A [`Unqualified::TypeAndVariants`] entry also needs the module to expose that
    /// union's constructors — `Maybe(..)` in its header, not a bare `Maybe` — since
    /// asking for constructors a module withholds raises
    /// [`EnvError::ConstructorsNotExposed`](crate::canonical::environment::EnvError::ConstructorsNotExposed),
    /// which would be another diagnostic about an `import` nobody wrote.
    fn satisfied_by(&self, interface: &Interface) -> bool {
        let name = self.name();
        match self.unqualified {
            Unqualified::Everything | Unqualified::Nothing => true,
            Unqualified::Type => {
                interface.unions.contains_key(&name) || interface.aliases.contains_key(&name)
            }
            Unqualified::TypeAndVariants => {
                interface.unions.contains_key(&name) && !interface.opaque_unions.contains(&name)
            }
        }
    }
}

/// Whether `module` is one of the modules the default imports name.
///
/// Such a module receives none of them when its package is `zelkova-core`
/// ([`implicit_imports`]) — the only package a module of this name may belong to,
/// since [`resolve::visible_modules`](crate::resolve::visible_modules)
/// rejects any other package that declares one (see this module's documentation).
pub fn is_default(module: &Name) -> bool {
    DEFAULT_IMPORTS
        .iter()
        .any(|default| default.module == module.as_str())
}

/// The imports a module gets without writing them, given what it *did* write and
/// which interfaces are available to it.
///
/// Empty whenever `is_core` is set — every module of `zelkova-core` gets none of
/// the eight, including the ones named on the list themselves. That is why this
/// no longer takes the module's own name: a module named on the list can only
/// belong to `zelkova-core`
/// ([`resolve::visible_modules`](crate::resolve::visible_modules) rejects
/// it everywhere else), so the caller's package-level answer already covers it and
/// there is nothing left for a per-module check to add. Otherwise this returns one
/// [`parser::Import`] per entry that `written` does not already name and that
/// `interfaces` can satisfy — a written `import` of a default module **replaces**
/// the implicit one, so `import Maybe as M` means `M.map` and nothing else.
pub fn implicit_imports(
    written: &[parser::Import],
    interfaces: &HashMap<Name, Interface>,
    is_core: bool,
) -> Vec<parser::Import> {
    if is_core {
        return Vec::new();
    }

    DEFAULT_IMPORTS
        .iter()
        .filter(|default| {
            let name = default.name();
            if written.iter().any(|import| import.name == name) {
                return false;
            }
            interfaces
                .get(&name)
                .is_some_and(|interface| default.satisfied_by(interface))
        })
        .map(DefaultImport::to_import)
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::canonical::{Type, TypeConstructor, UnionType};
    use crate::name::QualName;
    use crate::{ModuleName, PackageName};
    use std::collections::HashSet;

    /// An interface named `module`, declaring a union of the same name when
    /// `with_union` — which is what a `Maybe(..)`-shaped entry needs to find.
    fn interface(module: &str, with_union: bool) -> (Name, Interface) {
        let mut unions = HashMap::new();
        if with_union {
            unions.insert(
                Name::new(module),
                UnionType {
                    span: NodeSpan::none(),
                    variables: vec![],
                    variants: vec![TypeConstructor {
                        name: "Just".into(),
                        type_parameters: vec![Type::Variable("a".into())],
                        // The union shares its module's name, so the declaration
                        // it names is `Maybe.Maybe`.
                        tpe: QualName::in_module(PackageName::core(), module, module),
                    }],
                },
            );
        }

        (
            Name::new(module),
            Interface {
                module_name: ModuleName::new(
                    PackageName::new("zelkova-core").unwrap(),
                    Name::new(module),
                ),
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
                derivable_classes: HashSet::new(),
                classes: HashMap::new(),
                instances: Vec::new(),
                file: None,
                incomplete: false,
            },
        )
    }

    fn interfaces(entries: Vec<(Name, Interface)>) -> HashMap<Name, Interface> {
        entries.into_iter().collect()
    }

    fn names(imports: &[parser::Import]) -> Vec<String> {
        imports.iter().map(|i| i.name.to_string()).collect()
    }

    /// Only the entries the package actually provides are applied.
    ///
    /// Mutation-checked by dropping the `interfaces.get(..)` filter in
    /// `implicit_imports`: every one of the eight comes back instead of the two.
    #[test]
    fn only_available_modules_are_implicitly_imported() {
        let available = interfaces(vec![interface("Basics", false), interface("Tuple", false)]);

        assert_eq!(
            names(&implicit_imports(&[], &available, false)),
            vec!["Basics".to_string(), "Tuple".to_string()]
        );
    }

    /// `LANG-57`: a module of a package that is `zelkova-core` gets none of the
    /// eight — not only the modules named on the list, but every module beside
    /// them too — while an otherwise identical module of a package that is not
    /// `zelkova-core` still gets everything it can satisfy.
    ///
    /// Mutation-checked by dropping the `is_core` guard in `implicit_imports`: the
    /// `true` case then comes back with `Basics` (and anything else `available` can
    /// satisfy) instead of nothing.
    #[test]
    fn a_core_package_gets_no_implicit_imports() {
        let available = interfaces(vec![
            interface("Basics", false),
            interface("Maybe", true),
            interface("Result", true),
        ]);

        assert!(implicit_imports(&[], &available, true).is_empty());
        assert!(!implicit_imports(&[], &available, false).is_empty());
    }

    /// A written import of a default module replaces the implicit one, so the two
    /// cannot both register the same names and turn every use into an
    /// `AmbiguousVariables`.
    ///
    /// Mutation-checked by dropping the `written.iter().any(..)` filter: `Basics`
    /// comes back alongside the one the module wrote.
    #[test]
    fn a_written_import_replaces_the_implicit_one() {
        let available = interfaces(vec![interface("Basics", false), interface("Tuple", false)]);
        let written = vec![parser::Import {
            name: "Basics".into(),
            alias: None,
            exposing: parser::Exposing::Open,
            span: NodeSpan::none(),
        }];

        assert_eq!(
            names(&implicit_imports(&written, &available, false)),
            vec!["Tuple".to_string()]
        );
    }

    /// A module that happens to be named `Maybe` but declares no `Maybe` type
    /// cannot satisfy `exposing (Maybe(..))`, and the entry is dropped rather than
    /// reported from an `import` line nobody wrote.
    ///
    /// Mutation-checked by making `satisfied_by` return `true` unconditionally:
    /// `Maybe` reappears in the list, and `process_import` would then raise a
    /// caret-less `UnionNotFound`.
    #[test]
    fn an_entry_the_module_cannot_satisfy_is_dropped() {
        let with_type = interfaces(vec![interface("Maybe", true)]);
        let without_type = interfaces(vec![interface("Maybe", false)]);

        assert_eq!(
            names(&implicit_imports(&[], &with_type, false)),
            vec!["Maybe".to_string()]
        );
        assert!(implicit_imports(&[], &without_type, false).is_empty());
    }

    /// A `Maybe(..)`-shaped entry against a module exposing `Maybe` opaquely is
    /// dropped too, since `process_import` would reject the constructors it asks
    /// for. A bare-type entry asks for none, so the same opacity leaves `List`'s
    /// applied.
    ///
    /// Mutation-checked by dropping the `opaque_unions` test from the
    /// `TypeAndVariants` arm of `satisfied_by`: `Maybe` comes back alongside `List`.
    #[test]
    fn a_constructor_entry_against_an_opaque_type_is_dropped() {
        let opaque = |module: &str| {
            let (name, mut interface) = interface(module, true);
            interface.opaque_unions.insert(name.clone());
            (name, interface)
        };
        let available = interfaces(vec![opaque("Maybe"), opaque("List")]);

        assert_eq!(
            names(&implicit_imports(&[], &available, false)),
            vec!["List".to_string()]
        );
    }

    /// The shape each entry is turned into: `Basics` open, `Maybe` with its
    /// constructors, `List` without, `Tuple` qualified only.
    #[test]
    fn each_entry_builds_the_import_the_chapter_writes() {
        let of = |module: &str| {
            DEFAULT_IMPORTS
                .iter()
                .find(|d| d.module == module)
                .unwrap_or_else(|| panic!("`{}` is on the default import list", module))
                .to_import()
        };

        assert_eq!(of("Basics").exposing, parser::Exposing::Open);
        assert_eq!(
            of("Maybe").exposing,
            parser::Exposing::Explicit(vec![parser::Exposed::bare(parser::ExposedKind::Upper(
                "Maybe".into(),
                parser::Privacy::Public
            ))])
        );
        assert_eq!(
            of("List").exposing,
            parser::Exposing::Explicit(vec![parser::Exposed::bare(parser::ExposedKind::Upper(
                "List".into(),
                parser::Privacy::Private
            ))])
        );
        assert_eq!(of("Tuple").exposing, parser::Exposing::Explicit(vec![]));
        assert!(of("Tuple").alias.is_none());
        // A synthesised import has no source text behind it.
        assert!(of("Tuple").span.span().is_none());
    }
}
