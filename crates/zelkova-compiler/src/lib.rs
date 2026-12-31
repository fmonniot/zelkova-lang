//! The Zelkova compiler
//!
//!
//!# How to compile a package ?
//!
//! Note: an interface is built for every module that canonicalizes and kept for whatever
//! imports it within its package; a package that checks also offers its modules'
//! interfaces to the packages that depend on it. What is still missing is emitting one,
//! so a dependency is compiled from source on every build.
//!
//! 1. Read the package's `zelkova.toml` manifest, and resolve the build: every package
//!    reachable through `dependencies`, plus the root package's `test-dependencies`, each
//!    ordered after the packages it depends on. Steps 2 to 6 then run once per package —
//!    bar the ones only `test-dependencies` reaches, which a build that did not ask for
//!    the tests resolves and leaves uncompiled — over the two source roots: `src/` and,
//!    for the root package when its tests were asked for, `tests/`, beside its own
//!    manifest. The root's `tests/` is compiled last, after the packages only
//!    `test-dependencies` reach, since one of those may depend on the root's `src/`.
//!    Before a package's modules are checked, the whole map of module names it can
//!    import is built — its own, plus each
//!    direct dependency's public modules under that package's namespace or, unwrapped,
//!    under their own names — and a name two modules both answer to stops that package
//!    there. When the root's tests are compiled its map holds its `test-dependencies`'
//!    modules too, which is why the files of each of those are read and parsed before any
//!    module of the root is checked.
//! 2. Collect all `*.zelkova` files with their path name relatives to the root.
//! 3. Create a `SourceFiles` mapping from `ModuleName` to `parser::Module`.
//!     1. module names are deduced from file name
//!     2. parsing is done through `parser::parse_recovering`, which reports every
//!        declaration that fails rather than only the first. A file whose header parsed
//!        keeps its module, with a record of each declaration that failed; one whose
//!        header did not is still a module its importers find, holding nothing
//!     3. Verify that `parser::Module.name` match the one from the file system
//! 4. Build a dependency graphs from the modules import
//!     1. build it
//!     2. Verify there is no cyclic relation between modules
//! 5. Following the deps graph,
//!     1. canonicalize each modules. A declaration that does not canonicalize costs the
//!        module that declaration and nothing else, an import that does not resolve costs
//!        it that import and nothing else, and the module publishes its `Interface` to
//!        the modules checked after it, whatever the checks find in it. A not-found
//!        error that only restates one of those failures is not reported again
//!        (`canonical::canonicalize_recovering`)
//!     1. check each module (type check, exhaustiveness, etc…), and build the `ir::Module`
//!        a backend reads out of the canonical module and what the typer solved. The IR
//!        is built whether or not a declaration was broken or rejected, and lists each
//!        such one as unchecked
//!     1. Bonus point to parallelize the tree branches which are not dependent on each others
//! 6. Report. Each phase returns every error it found, `check_module_recovering` tags those with
//!    the module they came from, and `check_package` accumulates them across modules and
//!    hands them back with the file database and every status line, printing nothing.
//!    See the `PhaseError` trait for what a phase error owes the `Diagnostic` it renders
//!    as. A warning is not among them: canonicalization leaves it on the module, and
//!    `check_package` hands back those of the package it was asked for in a list apart.
//!
//! Every step is `check_package`'s, which writes nothing anywhere. Emitting a build that
//! checked, writing it and printing what the check found are the `driver` module's.
//!

use codespan_reporting::diagnostic::{Diagnostic, Label, Severity};
use log::debug;
use std::collections::{HashMap, HashSet};
use std::path::{Path, PathBuf};

pub mod canonical;
// Public because it is a rule about the language rather than an implementation detail of
// one phase, and because two phases read it: canonicalization synthesises the imports, and
// `dependencies` puts the matching edges in the import graph.
pub mod default_imports;
// Public so that `crates/zelkova/tests/pipeline.rs` can drive `ModuleWalker::check_in_order` with the
// real `check_module_recovering`, which is the only seam that observes the modules that checked
// successfully alongside the ones that failed (`BUG-2`) — `compile_package` only reports
// them to stderr. `dependencies::Error` was already reachable from the public
// `CompilationError::DependenciesError`, so this names an existing part of the API
// rather than widening it.
pub mod dependencies;
// Public for the same reason as `dependencies`: `exhaustiveness::Error` is
// reachable from the public `CompilationError::Exhaustiveness`, so the module
// that defines it has to be nameable. It also puts the last phase module on the
// same footing as `canonical`, `typer` and `parser`.
pub mod exhaustiveness;
// Public because it is the compiler's hand-off to a backend and `check_module` returns one.
pub mod ir;
// Public for the same reason as `source` and `dependencies` — `manifest::ManifestError` is
// reachable from the public `CompilationError::Manifest`.
pub mod manifest;
pub mod name;
// Public for the same reason as `manifest`: `program::Error` is reachable from the public
// `CompilationError::Program`.
pub mod program;
// Public for the same reason as `manifest`: `resolve::Error` is reachable from the public
// `CompilationError::Resolution`.
pub mod resolve;
// Public for the same reason as `default_imports`: it is a rule about the language rather
// than an implementation detail of one phase.
pub mod scalars;
pub mod source;
pub mod typer;
mod utils;

use name::{Name, QualName};
use source::files::{SourceFileError, SourceFileId};
use source::{Overlay, SourceFiles};
use zelkova_syntax::parser;
use zelkova_syntax::position::{BytePos, NodeSpan, Span};

// TODO Move PackageName and ModuleName into the name module
/// A package name: one flat identifier, ASCII lowercase letters, digits and hyphens,
/// starting with a letter, with every hyphen followed by a letter —
/// [`docs/spec/packages.md`](https://francois.monniot.eu/zelkova-lang/spec/packages.html#the-manifest)'s whole rule for
/// `name`. That shape is what keeps a package name and a module name from ever being
/// confused (one is lowercase-with-hyphens, the other uppercase-with-dots), and what makes
/// the namespace a package's name derives unambiguous.
///
/// The only way to build one is [`PackageName::new`], which rejects anything that does not
/// match the rule — there is no way to hold a `PackageName` that manifest validation would
/// have refused.
#[derive(Eq, PartialEq, Hash, Debug, Clone)]
pub struct PackageName(String);

/// `PackageName::new` refused this string; it names the input so a caller can report it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidPackageName(pub String);

impl PackageName {
    /// Build a `PackageName`, or say why `name` is not one.
    pub fn new<S: Into<String>>(name: S) -> Result<PackageName, InvalidPackageName> {
        let name = name.into();
        if is_legal_package_name(&name) {
            Ok(PackageName(name))
        } else {
            Err(InvalidPackageName(name))
        }
    }

    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// `zelkova-core`, [`resolve::CORE_PACKAGE`]: the one package the compiler names
    /// on its own, because it is where the [scalars] are declared.
    ///
    /// Built without going through [`PackageName::new`]'s check, so that naming a scalar
    /// needs no `unwrap`; that the constant passes the check is a unit test.
    pub fn core() -> PackageName {
        PackageName(resolve::CORE_PACKAGE.to_string())
    }

    /// Whether this is `zelkova-core`, the one package the default imports and the
    /// scalar seeding they are replaced by both key themselves on
    /// ([`DEC-17`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-17.md) decision 4) — and, since
    /// [`resolve::visible_modules`] rejects any other package that declares one of
    /// the eight, the only package that can be shaped like it.
    pub fn is_core(&self) -> bool {
        self.0 == resolve::CORE_PACKAGE
    }

    /// The prefix this package's modules are named through from outside it: the name
    /// split at its hyphens, each piece capitalised, joined —
    /// [*The namespace*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#the-namespace). `acme-widgets` is
    /// `AcmeWidgets`, `todo` is `Todo`.
    ///
    /// It is a [`Name`] and not a [`PackageName`]: what comes back is a module-name
    /// prefix, and the whole point of the shape rule above is that the two are never
    /// confusable. Distinct package names give distinct namespaces, which is what lets
    /// two wrapped dependencies keep out of each other's way with nothing checked.
    ///
    /// A package never writes its own namespace, so nothing inside the package being
    /// compiled goes through here: [`resolve::visible_modules`] is the one caller, and
    /// it applies this only to a *dependency*'s modules.
    pub fn namespace(&self) -> Name {
        let mut namespace = String::with_capacity(self.0.len());

        for piece in self.0.split('-') {
            let mut characters = piece.chars();
            if let Some(first) = characters.next() {
                namespace.extend(first.to_uppercase());
                namespace.push_str(characters.as_str());
            }
        }

        Name::new(namespace)
    }
}

impl std::fmt::Display for PackageName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// ASCII lowercase letters, digits and hyphens; starts with a letter; every hyphen is
/// immediately followed by a letter (so no leading, trailing or doubled hyphen, and no
/// hyphen before a digit).
fn is_legal_package_name(name: &str) -> bool {
    match name.chars().next() {
        Some(c) if c.is_ascii_lowercase() => {}
        _ => return false,
    }

    for (i, c) in name.char_indices() {
        if c == '-' {
            match name[i + 1..].chars().next() {
                Some(next) if next.is_ascii_lowercase() => {}
                _ => return false,
            }
        } else if !(c.is_ascii_lowercase() || c.is_ascii_digit()) {
            return false;
        }
    }

    true
}

/// A module name represent
#[derive(Eq, PartialEq, Hash, Debug, Clone)]
pub struct ModuleName {
    package: PackageName,
    name: Name, // including dots
}

impl ModuleName {
    pub fn new(package: PackageName, name: Name) -> ModuleName {
        ModuleName { package, name }
    }

    pub fn name(&self) -> &Name {
        &self.name
    }

    /// The package that declares this module.
    pub fn package(&self) -> &PackageName {
        &self.package
    }

    /// The name `name`, as declared by this module of this package.
    pub fn qualify_name(&self, name: &Name) -> QualName {
        QualName::in_module(self.package.clone(), self.name.as_str(), name.as_str())
    }

    fn as_human_string(&self) -> String {
        format!("{}:{}", self.package, self.name)
    }
}

/// A byte span paired with the file it was written in.
///
/// [`NodeSpan`] is enough for an error about the module a phase is currently
/// checking, because [`check_package`] supplies that one file id for the whole
/// diagnostic at render time (see [`PhaseError`] and [`SpanLabel`]). A span pulled
/// out of an [`Interface`] cannot rely on that: it was written in the *exporting*
/// module's file, which is not necessarily the file being rendered, so the id has
/// to travel with the span instead of being attached later. This is that pair —
/// [`Interface::source_span`] is how one gets built.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct SourceSpan {
    pub file: SourceFileId,
    pub span: Span<BytePos>,
}

/// An interface is trim down version of a module.
///
/// We use it when translating a local source AST into its canonical form as
/// an optimization technique. Instead of parsing every source files on each
/// file compilation, we save the publicly exposed information of a successfully
/// parsed module and only load this information on module depending on it.
///
/// All `Interface` indices are using non-qualified names. To get the qualified
/// version, simply use `I.module_name.qualify_name(&name)`.
//
// `Clone` because one interface reaches more than one place: a public module of a
// dependency is inserted into the environment of every package that imports it, under
// whichever spelling that package names it by (`resolve::visible_modules`). The
// interface itself is the same either way — a spelling is the importer's, and what an
// `Interface` carries is the module's own name.
#[derive(Debug, Clone)]
pub struct Interface {
    pub module_name: ModuleName,
    /// Each value's type, the context its annotation wrote, where its declaration was
    /// written and how many parameters it is emitted with: a
    /// [`canonical::ValueSignature`].
    pub values: HashMap<Name, canonical::ValueSignature>,
    /// Every union type the module exposes, opaquely or not. An opaque one — see
    /// [`opaque_unions`](Self::opaque_unions) — is here with its `variants` emptied.
    pub unions: HashMap<Name, canonical::UnionType>,
    /// The names in [`unions`](Self::unions) that the module exposes *opaquely*: a
    /// bare `Size` in its `exposing` header rather than `Size(..)`.
    ///
    /// An opaque entry's `variants` is empty, but an empty `variants` does not by
    /// itself mean the constructors were withheld: an opaque scalar's declaration
    /// (`type Int = Int`) is written with none, so `Int(..)` would publish an empty
    /// list that is not here. This set is what says the constructors were withheld.
    /// `canonical::environment::process_import` reads it to reject a
    /// `Size(..)` import entry for such a type, and
    /// [`default_imports`] to leave out a default import
    /// asking for constructors the module does not expose.
    ///
    /// [`canonical::Module::to_interface`] fills it. A hand-built interface that leaves
    /// it empty exposes every union it holds with whatever `variants` it carries.
    pub opaque_unions: HashSet<Name>,
    /// The whole declaration of each union in [`opaque_unions`](Self::opaque_unions),
    /// constructors included, keyed the same way.
    ///
    /// Name resolution never reads it: what an importer can *name* is
    /// [`unions`](Self::unions), where an opaque union has no constructors, and a
    /// derived instance reads its type's constructors off that same map ([`DEC-27`
    /// decision
    /// 2](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-27.md#2--the-constructors-are-read-off-what-the-declaring-module-exposes)).
    /// It is for the phases after canonicalization, which meet a constructor the
    /// compiler named by its declaration rather than through scope — a list literal's
    /// `Nil` and `Cons` ([`scalars::LIST`]) — and need its place and its type all the
    /// same. [`declared_unions`](Self::declared_unions) is how they read it, and
    /// [`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md) is why it is a map of its own.
    ///
    /// It also holds each union the module does not expose at all, when the module
    /// exposes a class that carries a derivation: the derivation may build or match its
    /// constructors, in a derived instance of an importing module. Such a union has no
    /// entry in [`unions`](Self::unions), so it has no name an importer can write.
    ///
    /// [`canonical::Module::to_interface`] fills it. A hand-built interface that leaves
    /// it empty declares an opaque union with no constructors to every phase.
    pub opaque_declarations: HashMap<Name, canonical::UnionType>,
    /// Every type alias the module exposes, each with the type it names. That type is
    /// canonical, so every name in it means in an importer what it means in the declaring
    /// module, a type that module does not expose included.
    pub aliases: HashMap<Name, canonical::TypeAlias>,
    /// infixes is a map from the operator symbol to its information
    pub infixes: HashMap<Name, canonical::Infix>,
    /// The signature of an exposed infix's own backing function, keyed by that
    /// function's unqualified name — populated only when the function is *not*
    /// separately present in [`values`](Self::values), i.e. the header exposes
    /// the operator but not the function by name (`infix left 6 (+) = add`,
    /// header exposing `(+)` and not `add`, is `std/core`'s own shape for every
    /// operator it declares).
    ///
    /// `canonical::environment::imported_infix` is what needs it: an operator is
    /// resolved through its `infix` declaration, and the declaration alone names
    /// the backing function without saying anything about its type. Whichever of
    /// the two maps holds it, that is where the type comes from — and for an
    /// operator whose function is not separately exposed, this is the only one
    /// that can.
    ///
    /// Nothing else reads it, and in particular nothing inserts it into an
    /// importing module's scope under its own name: a function that backs an
    /// exposed operator is importable by name only when the header says so too
    /// (`BUG-9`), and then it is [`values`](Self::values) that carries it.
    pub infix_functions: HashMap<Name, canonical::ValueSignature>,
    /// The signature of each value a derivation of an exposed class names that is not in
    /// [`values`](Self::values), by its unqualified name: a derived instance in an
    /// importing module holds the derivation's bindings, so it is checked against these
    /// ([*What a derivation may
    /// name*](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-a-derivation-may-name)).
    ///
    /// Only the type checker reads it. Like [`infix_functions`](Self::infix_functions),
    /// which may hold the same function, it makes no name importable.
    pub derivation_values: HashMap<Name, canonical::ValueSignature>,
    /// Every class the module does not expose whose member a derivation of an exposed
    /// class names, for the same derived instance. Only the type checker reads it, so the
    /// class and its members cannot be named.
    pub derivation_classes: HashMap<Name, canonical::ClassSignature>,
    /// The values and unions of other modules that the derivations of the exposed classes
    /// name, and the classes those derivations bring with them
    /// ([`canonical::DerivationImports::classes`]). A module that derives one of those classes may be unable to import the
    /// module declaring one of them, being in a package that does not depend on its package,
    /// or the declaring module being private. Only the type checker reads it, so none of it
    /// can be named. A hand-built interface that leaves it empty asks a deriving module to
    /// reach each declaration through an interface of its own.
    pub derivation_imports: canonical::DerivationImports,
    /// Every superclass, transitively, of each class the module exposes, by its
    /// declaration's name, whichever module declares it and whether or not any module
    /// exposes it. A constraint on an exposed class [provides its
    /// superclasses](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#superclasses), and reaching
    /// one above a class the importer cannot name takes that class's signature.
    ///
    /// The type checker and canonicalization's check of a written context on a derived
    /// instance read it for the superclasses of a class, and the type checker for whether a
    /// class in it is derivable. It puts no class and no member in scope.
    pub superclasses: HashMap<QualName, canonical::ClassSignature>,
    /// Every class the module declares and exposes, by name, with its members and the
    /// derivations it carries, which are what an importer writes a `derived` instance's
    /// members out of. A member is not in [`values`](Self::values): an importer reaches it
    /// through its class.
    pub classes: HashMap<Name, canonical::ClassSignature>,
    /// Every class known in the module whose instances can be derived
    /// ([`ClassSignature::derivable`](canonical::ClassSignature::derivable)), by its
    /// declaration's name: the ones the module declares, exposed or not, and every one an
    /// import brought the news of. Each comes with the names of its direct superclasses,
    /// which a record satisfying the class has to satisfy too.
    ///
    /// The `exposing` header does not filter it, and it travels through every import,
    /// transitively, as [`instances`](Self::instances) does. A module can meet a class only
    /// in the context of an imported value or instance, its declaring module being of a
    /// package it does not depend on, and whether the class walks a record's fields decides
    /// whether a record satisfies that context ([*Records and
    /// derivation*](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-and-derivation)).
    /// The type checker reads both halves, and the inference of a derived instance's
    /// context reads the names of the derivable classes. It holds names and no signature, and
    /// makes nothing nameable. A hand-built interface that leaves it empty withholds nothing
    /// from [`classes`](Self::classes), whose derivable entries count as well.
    pub derivable_classes: HashMap<QualName, Vec<QualName>>,
    /// Every instance in scope in the module: the ones it declares, and every one an
    /// import brought into it.
    ///
    /// The one part of an interface the module's `exposing` header does not filter. An
    /// instance has no name an importer could write, and it is in scope wherever its
    /// class and its type are, so it travels through every import, transitively, whether
    /// or not the importer named anything ([Type
    /// classes](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#declaring-an-instance)). Each entry
    /// records the module that declared it, which is what recognises the same instance
    /// arriving by two routes as one.
    pub instances: Vec<canonical::PublishedInstance>,
    /// Every union known in the module to hold a function type or a `Task` in one of its
    /// constructors, at any depth, by its declaration's name: the ones the module declares,
    /// and every one an import brought the news of.
    ///
    /// The `exposing` header does not filter it, and it travels through every import,
    /// transitively, as [`instances`](Self::instances) does: a type the module exposes, or
    /// an alias, can hold a union it does not, declared in a module an importer never
    /// names. Only the check of a `module foreign` facade's signatures reads it, and it
    /// makes nothing nameable. A hand-built interface that leaves it empty says every union
    /// it carries may cross.
    pub uncrossable_unions: HashMap<QualName, canonical::Uncrossable>,
    /// The file this interface's module was read from, when the caller knows it.
    ///
    /// It is what makes a diagnostic about an imported name able to underline that
    /// name's *own* source rather than merely naming its module. Nothing inside a
    /// module check can supply it: a phase only ever sees one module and never
    /// learns its [`SourceFileId`] (see [`PhaseError`]). Driver code does, so
    /// [`canonical::Module::to_interface`] takes it as an argument, and its one
    /// caller — [`dependencies::ModuleWalker::check_in_order`], which like
    /// [`check_package`] is a driver loop and already holds the file each module
    /// came from — passes it there. A hand-built interface, as every test below
    /// `check_module` constructs, passes `None`; [`Interface::source_span`] then has
    /// no file to pair a span with and returns `None`, so the diagnostic degrades to
    /// no secondary label rather than a wrong one.
    pub file: Option<SourceFileId>,
    /// A name looked up in this interface and not found may be one its module declares
    /// and could not publish.
    ///
    /// [`canonical::Module::to_interface`] copies the module's own
    /// [`incomplete`](canonical::Module::incomplete), which is set when the module's
    /// scope was incomplete or when a declaration's annotation did not canonicalize or
    /// may be a chunk that failed to parse. [`Interface::unavailable`], the stand-in for a
    /// module whose header did not parse, sets it. An importer that names something this
    /// interface lacks reports nothing about it, because the failure that made the name
    /// missing has already been reported against the module ([`DEC-23` decision
    /// 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#3--an-error-that-restates-a-reported-failure-is-dropped-by-a-flag-on-the-scope)),
    /// and the importer's own scope is incomplete in turn. A hand-built interface
    /// leaves it `false`.
    pub incomplete: bool,
}

impl Interface {
    /// The interface of a module whose header did not parse: it holds nothing, and is
    /// [incomplete](Self::incomplete), so an importer finds the module and reports
    /// nothing about what it does not find in it. `file` is the file the module was read
    /// from.
    ///
    /// The header's syntax error is the one that stands behind every name missing from
    /// it, and is reported with the package, which therefore publishes nothing: the
    /// stand-in is only ever seen by the modules of its own package.
    pub fn unavailable(module_name: ModuleName, file: SourceFileId) -> Interface {
        Interface {
            module_name,
            values: HashMap::new(),
            unions: HashMap::new(),
            opaque_unions: HashSet::new(),
            opaque_declarations: HashMap::new(),
            aliases: HashMap::new(),
            infixes: HashMap::new(),
            infix_functions: HashMap::new(),
            derivation_values: HashMap::new(),
            derivation_classes: HashMap::new(),
            derivation_imports: canonical::DerivationImports::default(),
            superclasses: HashMap::new(),
            classes: HashMap::new(),
            derivable_classes: HashMap::new(),
            instances: Vec::new(),
            uncrossable_unions: HashMap::new(),
            file: Some(file),
            incomplete: true,
        }
    }

    /// Every union this interface carries, each with its whole declaration: the entry
    /// of [`unions`](Self::unions), or, for an opaque one, its entry of
    /// [`opaque_declarations`](Self::opaque_declarations) when that holds one, and then
    /// the entries of that map for unions the module does not expose.
    ///
    /// What a phase after canonicalization reads to know every constructor of a union in
    /// reach, whether or not an importer could have named it. Canonicalization reads it
    /// only to answer `Environment::declared_union`, for a constructor the compiler names
    /// by its declaration; no name a program writes resolves through it.
    pub fn declared_unions(&self) -> impl Iterator<Item = (&Name, &canonical::UnionType)> {
        self.unions
            .iter()
            .map(|(name, union)| (name, self.opaque_declarations.get(name).unwrap_or(union)))
            .chain(
                self.opaque_declarations
                    .iter()
                    .filter(|(name, _)| !self.unions.contains_key(name)),
            )
    }

    /// Pair a [`NodeSpan`] taken from this interface's own data — a value's
    /// declaration, a [`canonical::UnionType`]'s or [`canonical::Infix`]'s `span`
    /// field — with the file it was written in, when both halves are known.
    ///
    /// Both halves are needed: a `NodeSpan` with nothing behind it (a hand-built
    /// test value) or an interface with no attached file (same) leaves nothing
    /// honest to build, and `None` is that answer — the caller renders no label
    /// rather than one pointing at byte 0 of the wrong file.
    pub fn source_span(&self, span: NodeSpan) -> Option<SourceSpan> {
        match (self.file, span.span()) {
            (Some(file), Some(span)) => Some(SourceSpan { file, span }),
            _ => None,
        }
    }
}

/// One underlined region of the user's source, and what to say about it.
///
/// # `file`: when a label is not about the module under check
///
/// A [`codespan_reporting::diagnostic::Label`] needs a file id as well as a byte range. Most
/// labels don't carry one themselves: a phase only ever sees one module, so its
/// spans belong to the file that module was read from, and [`check_package`] —
/// the only place that knows which file that is — supplies it for the whole
/// diagnostic at render time. `file: None` is that case, and it covers everything
/// built before `ERR-5`.
///
/// `Some` is the escape hatch: a label built from a [`SourceSpan`] cloned out of an
/// [`Interface`] (via [`Interface::source_span`]) already carries its own file,
/// generally a *different* one from the module being checked — "the annotation you
/// are contradicting is over there, in `Basics`" — and that id is used verbatim
/// instead of the diagnostic's.
///
/// `primary` is the rustc distinction, and it applies independently of `file`: the
/// caret under the thing that is wrong is primary even when it is local, and
/// "defined here" in another file is secondary even though it is the only label
/// pointing into that file.
#[derive(Debug, Clone, PartialEq)]
pub struct SpanLabel {
    pub span: Span<BytePos>,
    pub message: String,
    pub primary: bool,
    pub file: Option<SourceFileId>,
}

/// What a compiler phase owes the diagnostic reporter.
///
/// Each phase keeps its own error type — one enum for the whole compiler would make
/// every phase depend on the vocabulary of every other. What they have to share is
/// the ability to describe themselves in the user's terms, because
/// [`CompilationError::as_diagnostic`] is the only place a `Diagnostic` is ever
/// built and it has no phase-specific knowledge to fall back on. Dumping
/// `format!("{:?}", e)` into a note is exactly what this trait replaces: a `Debug`
/// dump names Rust types, not source constructs.
///
/// # How much a span can say, and where that stops
///
/// Every production in `grammar.lalrpop` that builds a node captures `@L`/`@R`, so
/// declarations, expressions, patterns and types all know where they were written,
/// and canonicalization copies that onto the node it builds. An error raised from one
/// of those construction sites returns a [`SpanLabel`] from
/// [`labels`](PhaseError::labels) and gets a caret under the text it is about — an
/// unresolvable name is underlined at the identifier, not across the declaration
/// containing it.
///
/// Not every error can. `labels` defaults to empty and that is a real answer, not a
/// stub: an error raised while walking a node the grammar does not span — an
/// `import`'s `exposing` list, say — has nowhere to point, and renders as message-plus-notes
/// with no caret, exactly as every phase after parsing used to. An error that groups
/// others (`canonical::Error::Many`, `EnvironmentErrors`) has no position of its own
/// and flattens its members' labels instead, the way it already flattens their
/// messages.
///
/// The typer is the phase that has to work for this, and it does: it does not check
/// the canonical AST but a term language of its own, so it carries each canonical
/// node's span into that language, each constraint records the term and the *reason*
/// it came from, and `unify` reports the origin of the constraint it failed on. A
/// type error therefore underlines the sub-expression that disagrees and adds a
/// secondary label under the annotation that says what was expected (`ERR-4`).
///
/// `parser::Error` is still the one phase error that does not go through this trait
/// at all — it builds its own labelled `Diagnostic` through `parser::Error::diagnostic`.
///
/// # The two ways a label learns its `SourceFileId`
///
/// A phase still never knows the id of the file the module it is checking came
/// from — that half is unchanged, and stays attached by `compile_package`, the only
/// place that knows it, the way `CompilationError::Source` already works. A
/// [`SpanLabel`] with `file: None` — everything built before `ERR-5` — means
/// exactly that: "in the module under check", resolved at render time.
///
/// That is right for an error entirely about one module and cannot cover a
/// diagnostic that also names something written elsewhere — "the annotation you
/// are contradicting is over there, in `Basics`". For that, `file` carries its own
/// [`SourceFileId`] instead, taken from a [`SourceSpan`] cloned out of an
/// [`Interface`] via [`Interface::source_span`]. An `Interface` can offer that
/// because it is not a phase: it is built by driver code
/// (`dependencies::ModuleWalker::check_in_order`) that already has the file the
/// module it just checked came from, and stamps it onto the `Interface` before
/// handing it to whoever imports next. `canonical::Type` still carries no span of
/// its own — seeing why is worth a look at that type's own documentation.
pub trait PhaseError {
    /// One line naming what went wrong, in the vocabulary of the user's source.
    ///
    /// This is rendered as the diagnostic's headline, so it has to read on its own:
    /// no `{:?}`, no Rust type names.
    fn message(&self) -> String;

    /// Supporting detail, one string per rendered note. Empty by default.
    fn notes(&self) -> Vec<String> {
        Vec::new()
    }

    /// The regions of the user's source this error is about, if it knows any.
    ///
    /// Empty — the default — means this error has no position to point at, and it
    /// renders as message-plus-notes with no caret. See the trait's documentation.
    fn labels(&self) -> Vec<SpanLabel> {
        Vec::new()
    }

    /// This error's message followed by its notes.
    ///
    /// A `Diagnostic` has one headline, so an error that ends up inside a group —
    /// several errors from one phase, or a variant like `canonical::Error::Many`
    /// that wraps others — has to give up its headline and become notes. This is
    /// that demotion, in one place, so a group cannot silently drop the message of
    /// a member it swallowed.
    fn message_and_notes(&self) -> Vec<String> {
        std::iter::once(self.message())
            .chain(self.notes())
            .collect()
    }

    /// The errors this one groups, or none when it is a single error.
    ///
    /// [`message`](PhaseError::message), [`notes`](PhaseError::notes) and
    /// [`labels`](PhaseError::labels) already say everything a group's members say, as
    /// one diagnostic. This is for [`CompilationError::reports`], which gives each member
    /// a diagnostic of its own.
    fn members(&self) -> Vec<&dyn PhaseError> {
        Vec::new()
    }
}

/// So that a list of borrowed errors renders through [`phase_diagnostic`] as a list of
/// owned ones does.
impl<E: PhaseError + ?Sized> PhaseError for &E {
    fn message(&self) -> String {
        (**self).message()
    }

    fn notes(&self) -> Vec<String> {
        (**self).notes()
    }

    fn labels(&self) -> Vec<SpanLabel> {
        (**self).labels()
    }

    fn members(&self) -> Vec<&dyn PhaseError> {
        (**self).members()
    }
}

/// Turn `SpanLabel`s into the `codespan_reporting::Label`s a `Diagnostic` renders.
///
/// `fallback` is the file a label with none of its own resolves to — the module
/// currently being checked, when the caller has one. So `fallback` is a fallback
/// rather than a gate: a label needs *some* file, because a byte range on its own
/// does not say which file to underline, but a [`SpanLabel`] carrying its own
/// [`SpanLabel::file`] already has one and renders whether or not `fallback` is
/// `Some`. Only a label with neither is a byte range nobody can place, and that one
/// is dropped rather than guessed at.
///
/// This is the one place that distinction is applied; [`phase_diagnostic`] (a
/// fallback file, from the module under check), [`plain_diagnostic`] and the
/// `Resolution` arm of `CompilationError::as_diagnostic_in` (`ERR-16`), neither with a
/// fallback, since neither has a single module — go through it.
fn spans_to_labels(
    labels: Vec<SpanLabel>,
    fallback: Option<SourceFileId>,
) -> Vec<Label<SourceFileId>> {
    labels
        .into_iter()
        .filter_map(|l| {
            // A label with its own file — a `SourceSpan` cloned out of an
            // `Interface`, or (`ERR-6`) a `CycleEdge`'s file — points into that
            // file instead of falling back. That is the whole mechanism `ERR-5`
            // adds: everything built before it left `file` `None` and relied on
            // `fallback` here.
            let label_file = l.file.or(fallback)?;
            let range = l.span.to_range();
            let label = if l.primary {
                Label::primary(label_file, range)
            } else {
                Label::secondary(label_file, range)
            };
            Some(label.with_message(l.message))
        })
        .collect()
}

/// Render the errors one phase produced for one module.
///
/// A `Diagnostic` has room for exactly one headline, so a lone error gets to be that
/// headline and a group is summarised instead, with every message demoted to a note.
/// `phase` names the phase in that summary line ("canonical", "type", …).
///
/// `file` is the module's source file when the caller knows it, and it is handed
/// straight to `spans_to_labels` as the fallback that function describes: a label
/// of its own — the cross-module ones `ERR-5` added — renders regardless, so a
/// `CompilationError` built by hand, as the tests in this module do, loses only the
/// labels about the module under check. [`check_package`] always wraps in
/// [`CompilationError::InFile`] and so loses none.
///
/// Both branches attach labels: only the headline demotion differs between one error
/// and a group, and an error that got swallowed into a note still knows where it was.
///
/// Public because [`CompilationError::as_diagnostic`] shares it with
/// `zelkova::BuildError::as_diagnostic`, which renders the driver's own per-module
/// errors through it.
pub fn phase_diagnostic<E: PhaseError>(
    module: &Name,
    phase: &str,
    errors: &[E],
    file: Option<SourceFileId>,
) -> Diagnostic<SourceFileId> {
    let labels =
        |errors: &[E]| spans_to_labels(errors.iter().flat_map(|e| e.labels()).collect(), file);

    match errors {
        [only] => Diagnostic::error()
            .with_message(format!("[{}] {}", module, only.message()))
            .with_labels(labels(errors))
            .with_notes(only.notes()),
        many => Diagnostic::error()
            .with_message(format!(
                "[{}] {} {} error{}",
                module,
                many.len(),
                phase,
                if many.len() == 1 { "" } else { "s" }
            ))
            .with_labels(labels(many))
            .with_notes(many.iter().flat_map(|e| e.message_and_notes()).collect()),
    }
}

/// Render an error that belongs to no one module — a path on disk, a program that could
/// not be started, a name two modules claim — as its message and its notes, with each
/// label that names its own file.
///
/// `zelkova::BuildError::as_diagnostic` calls it for the errors of writing and running a
/// build, and [`CompilationError`] for the errors a check raises about a whole package.
pub fn plain_diagnostic<E: PhaseError>(error: &E) -> Diagnostic<SourceFileId> {
    Diagnostic::error()
        .with_message(error.message())
        .with_labels(spans_to_labels(error.labels(), None))
        .with_notes(error.notes())
}

/// One error of a check as a diagnostic of its own, with the place it is about when no
/// label says: what a reader that shows each error where it is needs, such as a language
/// server. [`CompilationError::reports`] builds them.
#[derive(Debug, Clone)]
pub struct Report {
    pub diagnostic: Diagnostic<SourceFileId>,
    pub place: Place,
}

/// What a [`Report`] is about, whether or not its diagnostic has a label.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Place {
    /// The module read from this file of [`PackageCheck::sources`].
    Module(SourceFileId),
    /// A path that is not in the file database: a manifest, a file or a directory that
    /// could not be read. Nothing says it exists.
    Path(PathBuf),
    /// No one file: a circle of packages, or an error whose module has no known file.
    Build,
}

/// Every way checking a package can fail, tagged with the phase that failed.
///
/// What can go wrong once a package has checked — emitting it, writing it, running it —
/// is `zelkova::BuildError`'s, which wraps this.
///
/// Each phase-carrying variant holds *all* the errors that phase produced for one
/// module rather than only the first, plus the module's [`Name`], which is what
/// `as_diagnostic` puts in front of the message. Rendering goes through
/// [`PhaseError`]; see that trait for why no variant here carries a span.
#[derive(Debug)]
pub enum CompilationError {
    /// The package's `zelkova.toml` is missing, malformed, or fails one of its own
    /// field-level rules (an illegal `name`, a dependency entry naming no source, …).
    ///
    /// Raised before [`LoadingFiles`](CompilationError::LoadingFiles) even runs — a
    /// package's source root is derived from its manifest, so there is nothing to walk
    /// until the manifest is known good — with one exception:
    /// [`PrivateModuleNotFound`](manifest::ManifestError::PrivateModuleNotFound) needs the
    /// package's parsed modules and is pushed after them, and
    /// [`MainModuleNotFound`](manifest::ManifestError::MainModuleNotFound) needs its checked
    /// ones and is pushed after those.
    ///
    /// It carries no [`SourceFileId`] either way. A manifest error's location is a byte
    /// range in `zelkova.toml`, and that file is never read into the database, so each
    /// error names its manifest in its own message instead.
    Manifest(Vec<manifest::ManifestError>),
    /// The build could not be resolved: a dependency that could not be obtained or
    /// read, a circular package graph, or two modules answering to one name in one
    /// package.
    ///
    /// Like [`Manifest`](CompilationError::Manifest) it carries no
    /// [`SourceFileId`]: what each of these errors is about is a `zelkova.toml`, which
    /// is not a file the database holds, so each names its manifest in its own message.
    /// The graph half is raised before any source is loaded and goes back to the caller
    /// unrendered; the name-collision half is pushed onto [`check_package`]'s
    /// accumulator once the packages' modules are known, and stops that package being
    /// compiled.
    Resolution(Vec<resolve::Error>),
    LoadingFiles(Vec<SourceFileError>),
    Source(parser::Error, SourceFileId),
    Canonical(Vec<canonical::Error>, Name),
    /// Type checking failed for the named module.
    Type(Vec<typer::Error>, Name),
    /// Exhaustiveness checking failed for the named module: a `case` whose branches,
    /// or a binding whose clauses, do not cover the type they match.
    Exhaustiveness(Vec<exhaustiveness::Error>, Name),
    /// The named module is its package's `main`, checked, and is not fit to be a
    /// program's entry point ([`program`]).
    Program(Vec<program::Error>, Name),
    DependenciesError(dependencies::Error),

    /// An error together with the file the module it belongs to was read from.
    ///
    /// A phase never knows its [`SourceFileId`], so the labels its errors produce are
    /// byte ranges with no file attached. This is where the two halves are put
    /// together, and it has exactly one constructor: [`check_package`], which is
    /// the only place that knows which file a module was parsed from. Nothing else
    /// should build it — an id guessed anywhere else would underline the wrong file.
    InFile(Box<CompilationError>, SourceFileId),
}

impl CompilationError {
    /// Turn this error into the diagnostic the user reads.
    ///
    /// This and [`reports`](Self::reports), which builds each diagnostic through the same
    /// functions, are the compiler's only rendering points — nothing else builds a
    /// `Diagnostic` from a phase error, and `zelkova::BuildError::as_diagnostic` calls this
    /// for every error of the check. It is public so
    /// that a test can assert on what the user is actually shown, rather than on
    /// `is_err()`: what a failure *says* is the behaviour this method exists for.
    pub fn as_diagnostic(&self) -> Diagnostic<SourceFileId> {
        self.as_diagnostic_in(None)
    }

    /// The name of the module this error belongs to, when it has one.
    ///
    /// [`check_package`] uses it to look up the file the module was read from, which
    /// is how an [`InFile`](CompilationError::InFile) wrapper gets its id.
    pub fn module(&self) -> Option<&Name> {
        match self {
            CompilationError::Canonical(_, module)
            | CompilationError::Type(_, module)
            | CompilationError::Exhaustiveness(_, module)
            | CompilationError::Program(_, module) => Some(module),
            CompilationError::InFile(inner, _) => inner.module(),
            _ => None,
        }
    }

    /// `as_diagnostic`, carrying the file the error's module was read from.
    ///
    /// `file` is `None` until an [`InFile`](CompilationError::InFile) wrapper supplies
    /// one, which only [`check_package`] builds. Everything downstream of that
    /// distinction is in `phase_diagnostic`, where it serves as the fallback file for
    /// labels that do not name one themselves.
    fn as_diagnostic_in(&self, file: Option<SourceFileId>) -> Diagnostic<SourceFileId> {
        match self {
            // The one arm that changes `file`, and the only one that can: it is the
            // only variant that carries an id.
            CompilationError::InFile(inner, id) => inner.as_diagnostic_in(Some(*id)),
            // The one phase that carries spans renders its own labelled diagnostic.
            CompilationError::Source(err, file_id) => err.diagnostic(*file_id),
            // Only `PrivateModuleNotFound` and `MainModuleNotFound` ever reach this arm:
            // every other `ManifestError` is raised before the file database exists and
            // goes back to the caller unrendered. Those two are pushed after parsing, so a
            // database does exist here — but the location they want is a byte range in
            // `zelkova.toml`, which is not a file that database holds, so they render with
            // no label and each error names itself and its manifest in a note.
            CompilationError::Manifest(errors) => Diagnostic::error()
                .with_message("Error in the package manifest")
                .with_notes(errors.iter().flat_map(|e| e.message_and_notes()).collect()),
            // A resolution error is mostly about a manifest, the same as the arm above, and
            // renders the same way for those: no label, because `zelkova.toml` is not in
            // the file database. The two about a `.zel` file label it, each label naming
            // its own file, so no fallback file is needed and a group flattens its
            // members' labels the way it flattens their messages. A lone error keeps its
            // own headline — the collision message names both the module and the package,
            // and burying it under a summary line would cost the user the one sentence
            // that says what to change.
            CompilationError::Resolution(errors) => match errors.as_slice() {
                [only] => plain_diagnostic(only),
                many => Diagnostic::error()
                    .with_message(format!(
                        "{} error{} while resolving the build",
                        many.len(),
                        if many.len() == 1 { "" } else { "s" }
                    ))
                    .with_labels(spans_to_labels(
                        many.iter().flat_map(|e| e.labels()).collect(),
                        None,
                    ))
                    .with_notes(many.iter().flat_map(|e| e.message_and_notes()).collect()),
            },
            // Loading failures are not attached to a module — there is no module yet,
            // and each error names its own file instead.
            CompilationError::LoadingFiles(errors) => Diagnostic::error()
                .with_message("Error while loading the package files")
                .with_notes(errors.iter().flat_map(|e| e.message_and_notes()).collect()),
            CompilationError::Canonical(errors, module) => {
                phase_diagnostic(module, "canonical", errors, file)
            }
            CompilationError::Type(errors, module) => {
                phase_diagnostic(module, "type", errors, file)
            }
            CompilationError::Exhaustiveness(errors, module) => {
                phase_diagnostic(module, "exhaustiveness", errors, file)
            }
            CompilationError::Program(errors, module) => {
                phase_diagnostic(module, "program", errors, file)
            }
            // A dependency cycle belongs to the package, not to any one module, so it
            // does not go through `phase_diagnostic` — there is no module to supply
            // the fallback file that helper takes. Its labels don't need one: each
            // `CycleEdge` (`ERR-6`) carries the file the `import` forming it was
            // written in, and `plain_diagnostic` drops a label with no file of its own
            // (an edge `ModuleWalker::new` couldn't map back to a file) rather than
            // guess at one.
            CompilationError::DependenciesError(err) => plain_diagnostic(err),
        }
    }

    /// Every error this one holds, each as a diagnostic of its own and with the place it
    /// is about.
    ///
    /// [`as_diagnostic`](Self::as_diagnostic) draws one diagnostic for everything a phase
    /// found in a module, which reads well in a terminal and gives an editor one headline
    /// for carets in several places. Here each error, and each member of a group
    /// ([`PhaseError::members`]), keeps its own headline and labels. An error alone in its
    /// phase reads the same both ways, except for a manifest's and a file's that could not
    /// be read, whose headline `as_diagnostic` replaces with a general one.
    pub fn reports(&self) -> Vec<Report> {
        self.reports_in(None)
    }

    /// `reports`, carrying the file the error's module was read from, as
    /// `as_diagnostic_in` does.
    fn reports_in(&self, file: Option<SourceFileId>) -> Vec<Report> {
        fn plain<E: PhaseError>(error: &E, place: Place) -> Report {
            Report {
                diagnostic: plain_diagnostic(error),
                place,
            }
        }

        fn split<'a>(error: &'a dyn PhaseError, into: &mut Vec<&'a dyn PhaseError>) {
            let members = error.members();
            if members.is_empty() {
                into.push(error);
            }
            for member in members {
                split(member, into);
            }
        }

        fn of_phase<E: PhaseError>(
            module: &Name,
            phase: &str,
            errors: &[E],
            file: Option<SourceFileId>,
        ) -> Vec<Report> {
            let mut each = Vec::new();
            for error in errors {
                split(error, &mut each);
            }
            each.iter()
                .map(|error| Report {
                    diagnostic: phase_diagnostic(module, phase, std::slice::from_ref(error), file),
                    place: file.map_or(Place::Build, Place::Module),
                })
                .collect()
        }

        match self {
            CompilationError::InFile(inner, id) => inner.reports_in(Some(*id)),
            CompilationError::Source(err, id) => vec![Report {
                diagnostic: err.diagnostic(*id),
                place: Place::Module(*id),
            }],
            CompilationError::Manifest(errors) => errors
                .iter()
                .map(|e| plain(e, Place::Path(e.manifest_path().to_path_buf())))
                .collect(),
            CompilationError::Resolution(errors) => errors
                .iter()
                .map(|e| {
                    let manifest = e.manifest_path().map(Path::to_path_buf);
                    plain(e, manifest.map_or(Place::Build, Place::Path))
                })
                .collect(),
            CompilationError::LoadingFiles(errors) => errors
                .iter()
                .map(|e| plain(e, Place::Path(e.path().to_path_buf())))
                .collect(),
            CompilationError::Canonical(errors, module) => {
                of_phase(module, "canonical", errors, file)
            }
            CompilationError::Type(errors, module) => of_phase(module, "type", errors, file),
            CompilationError::Exhaustiveness(errors, module) => {
                of_phase(module, "exhaustiveness", errors, file)
            }
            CompilationError::Program(errors, module) => of_phase(module, "program", errors, file),
            CompilationError::DependenciesError(err) => vec![plain(err, Place::Build)],
        }
    }

    fn from(err: parser::Error, source_id: SourceFileId) -> Self {
        CompilationError::Source(err, source_id)
    }
}

// There is deliberately no `From<typer::Error>` or `From<exhaustiveness::Error>`
// here. Both used to exist and neither could be written honestly: a `CompilationError`
// needs the name of the module its error belongs to, and a phase error does not know
// it. `From` has nowhere to get it from, so the two impls lost information instead —
// one discarded the error and the other panicked. `check_module_recovering` is the one place that
// knows both halves, so that is where the conversion happens (see `ERR-2` in
// `docs/tickets/README.md`).

impl From<dependencies::Error> for CompilationError {
    fn from(err: dependencies::Error) -> Self {
        CompilationError::DependenciesError(err)
    }
}

impl From<Vec<SourceFileError>> for CompilationError {
    fn from(errors: Vec<SourceFileError>) -> Self {
        CompilationError::LoadingFiles(errors)
    }
}

impl From<Vec<manifest::ManifestError>> for CompilationError {
    fn from(errors: Vec<manifest::ManifestError>) -> Self {
        CompilationError::Manifest(errors)
    }
}

impl From<Vec<resolve::Error>> for CompilationError {
    fn from(errors: Vec<resolve::Error>) -> Self {
        CompilationError::Resolution(errors)
    }
}

/// Something the check found worth telling the user that does not stop the package from
/// checking: a [`canonical::Warning`], with the module it was found in and that module's
/// file.
///
/// It is a type of its own, and not a severity on [`CompilationError`], so that no list of
/// errors can hold one: whether a build failed stays the question of whether a list of
/// errors is empty, and never of what is in it.
#[derive(Debug, Clone)]
pub struct CompilationWarning {
    pub warning: canonical::Warning,
    pub module: Name,
    pub file: Option<SourceFileId>,
}

impl CompilationWarning {
    /// Turn this warning into the diagnostic the user reads: what [`phase_diagnostic`]
    /// makes of any phase's finding, at a warning's severity.
    pub fn as_diagnostic(&self) -> Diagnostic<SourceFileId> {
        let found = std::slice::from_ref(&self.warning);
        let mut diagnostic = phase_diagnostic(&self.module, "canonical", found, self.file);
        diagnostic.severity = Severity::Warning;
        diagnostic
    }
}

/// Which of the root package's source roots a build compiles.
///
/// A package has two, `src/` and `tests/`, and only the first is ever compiled for a
/// package that is being depended on: a dependency's `tests/` is not read, not resolved
/// and not observable ([*Tests*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#tests)). So this is a
/// property of the build rather than of a package, and it applies to the package the
/// compiler was pointed at.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TestRoot {
    /// `src/` alone.
    Skipped,
    /// Both roots. The modules under `tests/` are checked against the package's own
    /// modules — the private ones included — and the public modules of both dependency
    /// maps.
    Compiled,
}

/// One module of a build the check built a tree for, with the file it was read from and
/// the source root it was read under. Which list of [`PackageCheck`] holds it says
/// whether it checked.
pub struct CheckedSource {
    /// The module, as [`check_module_recovering`] handed it back.
    pub module: CheckedModule,
    /// The file it was read from, which an error's labels about it point into. `None` for
    /// no module today, since only a module that parsed from a file can be checked.
    pub file: Option<SourceFileId>,
    /// The directory of the source root it was read under — a package's `src/` or
    /// `tests/`. A facade's companion sits below it at the same path the facade does
    /// ([*A facade names a boundary, not a
    /// backend*](https://francois.monniot.eu/zelkova-lang/spec/interop.html#a-facade-names-a-boundary-not-a-backend)), and
    /// nothing here looks for one: that is the build's business, not the check's.
    pub root_dir: PathBuf,
}

/// One status line of a check, in the order the check reached it: `parsed 8 modules`,
/// `checked modules: [..]`, or what failed in either.
///
/// [`check_package`] records these rather than printing them.
/// `zelkova::compile_package` prints each one to stderr, after `success` or
/// `failure` in bold green or red, before anything else it prints.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Status {
    /// Whether the phase it reports got through without an error.
    pub success: bool,
    /// The line after `success` or `failure`.
    pub text: String,
}

/// What [`check_package`] found: everything a build needs to emit, and everything that
/// went wrong, with nothing printed and nothing written.
pub struct PackageCheck {
    /// The package the check was pointed at.
    pub package: PackageName,
    /// Every error the check accumulated, across every package of the build. Empty means
    /// the build checked. Each renders through [`CompilationError::as_diagnostic`], whose
    /// labels index into [`sources`](PackageCheck::sources).
    pub errors: Vec<CompilationError>,
    /// Every warning about a module of [`package`](PackageCheck::package), in the order
    /// their files were read and, within a file, in source order. They say nothing about
    /// whether the build checked: [`errors`](PackageCheck::errors) alone does.
    ///
    /// A dependency's modules have none here, a `test-dependency`'s included: whoever is
    /// checking this package cannot act on one, and the check of that package itself
    /// reports it. The root's `tests/` are its own, and are read when they are checked.
    pub warnings: Vec<CompilationWarning>,
    /// The one file database of the build: every file of every package that was read,
    /// which is what every [`SourceFileId`] in [`errors`](PackageCheck::errors) and in the
    /// modules below indexes into.
    pub sources: SourceFiles,
    /// Every module that checked of every package the plain build holds — the root's
    /// `src/` and its `dependencies`, direct or not — dependencies first. A package whose
    /// own `src/` was checked and reported an error in it contributes none of its
    /// modules here: the ones it built a tree for are in
    /// [`failing`](PackageCheck::failing). A package that was never checked, because a
    /// dependency did not compile, its sources could not be read or two of its modules
    /// claim one name, has its modules in no list at all. An error from the package's
    /// `main` alone ([`program`] has the check) leaves its modules here.
    pub modules: Vec<CheckedSource>,
    /// Every module that checked of every package the build reaches through the root's
    /// `test-dependencies` alone. Empty unless the tests were checked
    /// ([`check_package_with_tests`]).
    pub test_dependency_modules: Vec<CheckedSource>,
    /// Every module of the root's `tests/` that checked. Empty unless the tests were
    /// checked, and unless the root's `src/` checked.
    pub test_modules: Vec<CheckedSource>,
    /// Every module the check built a tree for and put in none of
    /// [`modules`](PackageCheck::modules),
    /// [`test_dependency_modules`](PackageCheck::test_dependency_modules) and
    /// [`test_modules`](PackageCheck::test_modules): each module of a package whose own
    /// `src/` was checked and reported an error, whether or not the module has an error
    /// of its own, and each module of the root's `tests/` that came back with errors. A
    /// module of a package that was not checked at all is in none of them, for the
    /// reasons [`modules`](PackageCheck::modules) lists.
    ///
    /// They are for a reader that wants the typed tree of a file with errors in it, such
    /// as an editor, and never for a backend: an emitting build reads the three lists
    /// above, and an IR built here lists every declaration canonicalization recorded as
    /// broken or the typer rejected in [`ir::Module::unchecked`], which no backend emits
    /// ([`DEC-23` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)).
    pub failing: Vec<CheckedSource>,
    /// The status lines of the check, in order.
    pub status: Vec<Status>,
}

/// Check the package rooted at `package_dir` and every package it depends on, as
/// `zelkova::compile_package` does, and hand back what was found without printing
/// or writing anything.
///
/// This is the checking half of every `compile_package` variant: they call it, then print
/// its [`status`](PackageCheck::status) lines, emit and write a build that checked, and
/// render every error. It reads every manifest from disk and every `.zel` source of the build
/// from `overlay` where it holds the file and from disk otherwise ([`Overlay`] has the
/// rules, and the CLI half passes an empty one), and nothing else: it does not look for a
/// facade's companion, which only a build that emits needs. It never writes to stderr, to stdout or to disk, and never builds a
/// `Diagnostic` — a caller that wants one asks each error for it.
///
/// `Err` is an error raised before there is a build to check — the root's manifest, or
/// the resolution of its dependencies — and comes with no file database, since no source
/// was read. Every later error is in [`PackageCheck::errors`], and an `Ok` whose `errors`
/// is not empty is a package that did not check.
///
/// The root's `tests/` is not checked; [`check_package_with_tests`] is that check.
pub fn check_package(
    package_dir: &Path,
    overlay: &Overlay,
) -> Result<PackageCheck, CompilationError> {
    check(package_dir, TestRoot::Skipped, overlay)
}

/// [`check_package`], checking the root package's `tests/` as well as its `src/`, as
/// `zelkova::compile_package_with_tests` does.
pub fn check_package_with_tests(
    package_dir: &Path,
    overlay: &Overlay,
) -> Result<PackageCheck, CompilationError> {
    check(package_dir, TestRoot::Compiled, overlay)
}

/// The checking half of a build, behind [`check_package`] and [`check_package_with_tests`]:
/// every step of this module's documentation, for every package of the build, recording
/// what it finds.
fn check(
    package_dir: &Path,
    tests: TestRoot,
    overlay: &Overlay,
) -> Result<PackageCheck, CompilationError> {
    // The status line of every phase, in order, for the caller to print or not.
    let mut status: Vec<Status> = Vec::new();

    // Step 1: read and validate the root package's manifest. This is the one failure
    // that cannot be deferred to the usual accumulate-and-render path, because it
    // happens before that path exists: the source root itself is derived from the
    // manifest, so there is no build to walk, no accumulator and no file database yet.
    // It goes back to the caller as `Err`, and the driver returns it unrendered. Every
    // failure after the accumulator below is created goes onto it instead, this package's
    // source loading included.
    debug!("phase: read package manifest");
    let manifest = manifest::load(package_dir)?;
    // The package the compiler was pointed at, which is the one whose `tests/` root
    // this build compiles — every other package in the build is here because something
    // depends on it, and a dependency's tests are never compiled.
    let root_package = manifest.name.clone();

    // Step 1b: resolve the build. Every package reachable from this one's two dependency
    // maps, each ordered after the packages it depends on, so an
    // `Interface` a package needs always exists by the time that package is
    // compiled. The union is resolved whether or not the tests are being compiled, so
    // that one version of each package and an acyclic graph are settled once for the
    // build. A dependency's own manifest is read here, so this is raised before any
    // source is loaded and goes back unrendered for the same reason the manifest above
    // does.
    debug!("phase: resolve the build");
    let build = resolve::resolve(package_dir, manifest)?;

    // Every package this build reaches only through `test-dependencies` — never through
    // the plain `dependencies` graph. None of them is compiled by the first loop below.
    //
    // A build that did not ask for the tests has no use for a `test-dependency` at all:
    // no module here can import one, since a `test-dependency`'s modules are held out of
    // the environment `src/` is checked against. Compiling it anyway would parse and
    // check a package the user never reached for, record its status lines, and fail this
    // build on an error inside it. One that did ask for the tests compiles it in the
    // second loop — the tests need its interface — but does not write it.
    let test_only = resolve::test_only_packages(&build, &root_package);

    // Further steps will produce errors. We aggregate them here and hand them back,
    // rather than stopping on the first one, so that a single broken module doesn't hide
    // the diagnostics of every other module.
    //
    // They are kept as typed `CompilationError`s and not as already-rendered
    // `Diagnostic`s for two reasons: `as_diagnostic` stays the single rendering point,
    // and the accumulation is still meaningful as a return value — an empty vector is
    // what makes the driver return `Ok`.
    let mut errors: Vec<CompilationError> = vec![];

    // One file database for the whole build, so that a diagnostic about any module of
    // any package renders against the file it was written in. `SourceFileId` is an
    // index into this one database, and it travels inside `Interface`s that outlive
    // the package they came from (`ERR-5`), which is exactly why there is one
    // database and not one per package.
    let mut sources = SourceFiles::new();

    // What each compiled package offers its dependents: its public modules'
    // `Interface`s, keyed by the module's name *within* that package. The spelling a
    // depending package reaches one by — `AcmeWidgets.Size`, or `Size` when it
    // unwraps — belongs to that package alone and is applied by `compile_in_build`.
    let mut published: HashMap<PackageName, HashMap<Name, Interface>> = HashMap::new();

    // Every module that checked, from every package that belongs in the build's output,
    // which the driver holds back from emission until the whole build is known to have
    // checked: a module cannot be written while another may still fail. A
    // `test-dependency`-only package is compiled when
    // the tests ask for it, but its modules never land here — only the first loop below
    // extends it.
    let mut checked: Vec<CheckedSource> = Vec::new();

    // Every module of each test-only package that checked. Stays empty for a build that
    // did not ask for the tests.
    let mut test_dependency_modules: Vec<CheckedSource> = Vec::new();

    // Every module of the root's `tests/` that checked. Stays empty for a build that did
    // not ask for the tests, or whose root `src/` did not check.
    let mut test_modules: Vec<CheckedSource> = Vec::new();

    // Every module the check built a tree for that none of the three lists above holds.
    let mut failing: Vec<CheckedSource> = Vec::new();

    // The root package's `tests/` is compiled apart from its `src/`, after every
    // test-only package, because a test-only package may depend on the root: that edge
    // names the root's `src/`, and the root's `tests/` in turn needs the test-only
    // package ([*`test-dependencies`*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#test-dependencies)).
    // So the build runs in three steps: every package the plain graph reaches, the root's
    // `src/` last among them; then each test-only package, which sees the root through
    // `published` like any other dependency; then the root's `tests/`, against what its
    // `src/` left here.
    let mut root_tests: Option<(&resolve::ResolvedPackage, TestsEnvironment)> = None;

    // The root's direct `test-dependencies` that none of its `dependencies` reaches, and so
    // that are not compiled by the time the root is, read and parsed
    // ahead of their own turn: `compile_in_build` needs the names they expose before it
    // checks the root's `src/`. Each is taken back out when it is compiled, so no package
    // is read twice.
    let mut read_ahead: HashMap<PackageName, Option<ParsedRoot>> = HashMap::new();

    for package in &build {
        if test_only.contains(&package.name) {
            debug!(
                "phase: defer package {} — reached through `test-dependencies` alone",
                package.name
            );
            continue;
        }

        debug!("phase: compile package {}", package.name);

        let tests = if package.name == root_package {
            tests
        } else {
            TestRoot::Skipped
        };

        if let Some(compiled) = compile_in_build(
            package,
            &build,
            &published,
            tests,
            overlay,
            &mut read_ahead,
            &mut sources,
            &mut errors,
            &mut failing,
            &mut status,
        ) {
            published.insert(package.name.clone(), compiled.public);
            checked.extend(compiled.modules);
            if let Some(environment) = compiled.tests {
                root_tests = Some((package, environment));
            }
        }
    }

    // `None` unless the tests were asked for and the root's `src/` checked, and in the
    // second case the failure is already reported: its tests would only be blamed for a
    // type the package never managed to declare. A test-only package is in the build for
    // the tests alone, so it is not compiled either — one that depends on the root would
    // only add a `DependencyNotCompiled` saying what the root's own errors already say.
    // What reading one ahead found wrong with it is in `errors` either way.
    if let Some((root, environment)) = root_tests {
        for package in build.iter().filter(|p| test_only.contains(&p.name)) {
            debug!("phase: compile package {} for the tests", package.name);

            // Compiled and published so the tests can be checked against it. Nothing
            // outside a package's own tests reads its modules, so they never join
            // `checked` — the plain build's output tree — but they do join
            // `test_dependency_modules`, which only the test tree reads.
            if let Some(compiled) = compile_in_build(
                package,
                &build,
                &published,
                TestRoot::Skipped,
                overlay,
                &mut read_ahead,
                &mut sources,
                &mut errors,
                &mut failing,
                &mut status,
            ) {
                published.insert(package.name.clone(), compiled.public);
                test_dependency_modules.extend(compiled.modules);
            }
        }

        debug!("phase: compile the tests of package {}", root.name);
        test_modules = compile_tests(
            root,
            &build,
            &published,
            environment,
            &mut errors,
            &mut failing,
            &mut status,
        );
    }

    let warnings = root_warnings(
        &root_package,
        checked.iter().chain(&test_modules).chain(&failing),
    );

    Ok(PackageCheck {
        package: root_package,
        errors,
        warnings,
        sources,
        modules: checked,
        test_dependency_modules,
        test_modules,
        failing,
        status,
    })
}

/// The warnings [`PackageCheck::warnings`] holds: those of each module of `modules` that
/// `root` declares, in the order it says.
fn root_warnings<'a>(
    root: &PackageName,
    modules: impl Iterator<Item = &'a CheckedSource>,
) -> Vec<CompilationWarning> {
    let mut warnings: Vec<CompilationWarning> = modules
        .filter(|source| source.module.canonical.name.package() == root)
        .flat_map(|source| {
            let canonical = &source.module.canonical;
            canonical.warnings.iter().map(|warning| CompilationWarning {
                warning: warning.clone(),
                module: canonical.name.name().clone(),
                file: source.file,
            })
        })
        .collect();
    // Stable, so one module's warnings stay in source order.
    warnings.sort_by_key(|warning| warning.file);
    warnings
}

/// Pair each checked module of one source root with the file it was read from and
/// `root_dir`, the source root's own directory, `src/` or `tests/`.
///
/// Shared by [`compile_in_build`] (over `src/`) and [`compile_tests`] (over `tests/`),
/// which differ only in which root's directory and file map they pass.
fn to_checked_sources(
    checked: Vec<CheckedModule>,
    root_dir: &Path,
    module_files: &HashMap<Name, SourceFileId>,
) -> Vec<CheckedSource> {
    checked
        .into_iter()
        .map(|module| CheckedSource {
            file: module_files.get(module.canonical.name.name()).copied(),
            root_dir: root_dir.to_path_buf(),
            module,
        })
        .collect()
}

/// What [`compile_in_build`] hands back for a package whose every module checked.
struct CompiledPackage {
    /// What it offers its dependents: its public modules' `Interface`s, keyed by each
    /// module's name within the package.
    public: HashMap<Name, Interface>,
    /// Every module of it that was compiled, to be emitted once the whole build is known
    /// to have checked.
    modules: Vec<CheckedSource>,
    /// What [`compile_tests`] needs to check this package's `tests/` later. `Some` only
    /// when [`compile_in_build`] was handed [`TestRoot::Compiled`].
    tests: Option<TestsEnvironment>,
}

/// What [`compile_in_build`] leaves behind for a package's `tests/`, which is parsed
/// alongside `src/` and checked in a later step of the build ([`compile_tests`]) once
/// every test-only package is compiled.
struct TestsEnvironment {
    /// Every interface `src/` was checked against or produced: the package's own modules,
    /// the private ones and the facades included, and its `dependencies`' public modules
    /// under the spelling this package names them by. A test module sees all of it.
    interfaces: HashMap<Name, Interface>,
    /// The modules of `tests/`, as the parser left them.
    modules: Vec<parser::Module>,
    /// Every module name `tests/` can import, the `test-dependencies`' modules included,
    /// as [`resolve::visible_modules`] built it before `src/` was checked.
    visible: HashMap<Name, resolve::ModuleOrigin>,
    /// The file each module of either root was parsed from.
    module_files: HashMap<Name, SourceFileId>,
}

/// Compile the `src/` root of one package of a resolved build, and hand back what it
/// offers its dependents and the modules it compiled.
///
/// `published` holds what every package compiled before this one offers — this
/// package's dependencies among them, since `check` calls this for a package only
/// once everything it depends on has had its turn. `sources` and `errors` are the
/// build's, not this package's: every module of every package renders against one file
/// database, and every error from any package makes the build fail.
///
/// `tests` says whether this package's `tests/` root is compiled later in the build. It
/// is [`TestRoot::Compiled`] for the package the compiler was pointed at, when the
/// caller asked for tests, and for no other package in the build. With
/// [`TestRoot::Compiled`] this function reads and parses `tests/`, so that a module name
/// the two roots share is reported before `src/` is checked, but checks none of it: it
/// hands back the parsed modules in the [`TestsEnvironment`] that [`compile_tests`]
/// checks them against. A test module that fails to parse fails this package, the same
/// as one of `src/` would. For the same reason it reads and parses the `src/` of each
/// `test-dependency` not in `published`, and leaves it in `read_ahead` for the call that
/// compiles that package. What it finds wrong with one is pushed onto `errors` and does
/// not fail this package. The two roots are
/// two environments: a module under `src/` sees neither a test module nor a
/// `test-dependency`'s — an import naming one is a module that does not exist, the same
/// as a private module of another package.
///
/// `None` means this package did not check and publishes nothing. It always comes with
/// at least one error already pushed onto `errors` — a dependency that did not compile,
/// sources that could not be read, a name claimed twice, or a failure in one of this
/// package's own modules — so a package that publishes nothing can never be read as one
/// that compiled. A package whose modules failed publishes nothing to its dependents:
/// they would otherwise be checked against half a package and report errors belonging
/// to a module they never wrote. Within the package it is otherwise: a module with an
/// error in it was still checked against the interfaces of the modules before it, and
/// every module of `src/` the check built a tree for, checked or not, is pushed onto
/// `failing` ([`PackageCheck::failing`]).
///
/// There is deliberately no error return. Every way this can fail is a diagnostic about
/// one package of a build whose other packages may already have accumulated diagnostics
/// of their own, and a `Result` here is an invitation to `?` those out of
/// `zelkova::compile_package` past its reporting loop — which is the "nothing is
/// rendered and then dropped" the accumulator exists to prevent.
// Ten parameters, three over clippy's limit. They are the build, what it published and read
// ahead, and the four accumulators a package's check appends to; none of them groups with
// another without a type that exists only to pass them along.
#[allow(clippy::too_many_arguments)]
fn compile_in_build(
    package: &resolve::ResolvedPackage,
    build: &[resolve::ResolvedPackage],
    published: &HashMap<PackageName, HashMap<Name, Interface>>,
    tests: TestRoot,
    overlay: &Overlay,
    read_ahead: &mut HashMap<PackageName, Option<ParsedRoot>>,
    sources: &mut SourceFiles,
    errors: &mut Vec<CompilationError>,
    failing: &mut Vec<CheckedSource>,
    status: &mut Vec<Status>,
) -> Option<CompiledPackage> {
    let mut errors_before = errors.len();

    // Step 1: what this package is compiled against. Only its *direct* dependencies:
    // a package listed in a dependency's manifest and not in this one's is in the
    // build and is not importable here
    // (`docs/spec/packages.md#only-direct-dependencies-are-usable`).
    //
    // `test-dependencies` are not among them. They are resolved into the build whether or
    // not the tests are compiled (`docs/spec/packages.md#test-dependencies`), and join
    // the environment in `compile_tests`, which checks `tests/` alone.
    let mut dependencies = direct_dependencies(
        package,
        package.manifest.dependencies.iter(),
        build,
        published,
        errors,
    )?;

    // Steps 2 to 3.b. A package read ahead of its turn has had its errors pushed already,
    // whether its sources could not be read (`None`) or a file of it did not parse.
    let parsed = match read_ahead.remove(&package.name) {
        Some(parsed) => parsed?,
        None => read_root(
            package,
            source::SourceRoot::Src,
            overlay,
            sources,
            errors,
            status,
        )?,
    };

    // `tests/` is read and parsed here, ahead of anything in `src/` being checked, even
    // though it is checked last in the build (`compile_tests`): the two roots share one
    // set of module names, and a collision between them has to be reported before any
    // module of the package is compiled (step 3.d below). A package that holds no
    // `tests/` directory at all is a package with no tests rather than a failure —
    // unlike `src/`, which every package has.
    let parsed_tests = match tests {
        TestRoot::Skipped => None,
        TestRoot::Compiled => Some(read_root(
            package,
            source::SourceRoot::Tests,
            overlay,
            sources,
            errors,
            status,
        )?),
    };

    // Step 3.c
    // TODO Include this into the parser::parse() function (w/ module name as argument) ?

    // `private-modules` can only be checked against the package's real modules once they
    // are parsed, which is why this lives here rather than inside `manifest::load` — every
    // other manifest error is known from the manifest text alone. What the list is *for*
    // is a few lines down: a module it names is kept out of what this package publishes.
    //
    // It is checked against `src/` alone. The list says what the package does not ship,
    // and a test module is not shipped by anything, so naming one there names a module
    // this package does not hold — the same answer whether or not the tests are being
    // compiled.
    //
    // A file whose header failed to parse contributes no module, so with one the list of
    // modules the package holds is known to be short. Checking against it then blames the
    // manifest for the parser's failure, and the parse error is already on its way to the
    // user, so the check is skipped entirely rather than run on a list it cannot trust.
    if parsed.headless.is_empty() {
        let held_modules: std::collections::HashSet<&Name> =
            parsed.modules.iter().map(|m| &m.name).collect();
        let missing_private_modules: Vec<manifest::ManifestError> = package
            .manifest
            .private_modules
            .iter()
            .filter(|name| !held_modules.contains(name))
            .cloned()
            .map(|name| manifest::ManifestError::PrivateModuleNotFound {
                manifest_path: package.manifest_path(),
                name,
            })
            .collect();
        if !missing_private_modules.is_empty() {
            errors.push(CompilationError::Manifest(missing_private_modules));
        }
    }

    // Step 3.d: the whole map of module names this package can import, built before
    // anything is canonicalized. A name two modules both answer to is the manifest's
    // doing, not any one file's, and a header that does not match its file's path is one
    // file's; both are reported here, with a local module named after a default import,
    // and no module of the package is canonicalized, type checked or checked for
    // exhaustiveness (`docs/spec/packages.md#two-modules-under-one-name-is-an-error`,
    // `docs/spec/modules.md#the-name-and-the-file`).
    //
    // The files have been read and parsed by this point, because `local_modules` is
    // taken from the parsed module headers. `SourceFile` derives a module name from the
    // relative path alone, so this could run one step earlier, against the walk; the
    // reason it does not is that the parsed header is what every other phase calls a
    // module by.
    //
    // Whichever roots this build read are in the list, `src/` first — the order a
    // collision between the two reads best in — because the two share one set of names:
    // `src/Model.zel` and `tests/Model.zel` are both `Model`, and the chapter calls that
    // the same error as two modules of one root answering to one name
    // (`docs/spec/packages.md#source-roots`). A `tests/` root is read [when this
    // package's own tests are run and at no other
    // time](https://francois.monniot.eu/zelkova-lang/spec/packages.html#tests), so an ordinary build has not read the
    // second file and has nothing to report.
    //
    // A build that compiles the tests has the `test-dependencies`' modules in the map as
    // well. One of those may depend on this package, so what it publishes is not known
    // yet; the names it exposes are, from its parse alone.
    let mut local_modules = parsed.local_modules.clone();
    if let Some(parsed_tests) = &parsed_tests {
        local_modules.extend(parsed_tests.local_modules.iter().cloned());

        // Another package's errors, which are not a reason to publish nothing of this one.
        let errors_of_this_package = errors.len();
        dependencies.extend(test_dependency_modules(
            package, build, published, overlay, read_ahead, sources, errors, status,
        ));
        errors_before += errors.len() - errors_of_this_package;
    }
    let visible = match resolve::visible_modules(package, &local_modules, &dependencies) {
        Ok(visible) => visible,
        // As with the uncompiled-dependency case in `direct_dependencies`, the diagnostic
        // is the whole report: a second, shorter copy on the status line said nothing it
        // does not.
        Err(collisions) => {
            errors.push(CompilationError::Resolution(collisions));
            return None;
        }
    };

    // Each dependency's public modules enter the environment under the spelling this
    // package names them by, and under no other: a wrapped dependency's `Size` is
    // `AcmeWidgets.Size` here and nothing else, an unwrapped one's is `Size` and
    // nothing else. The `Interface` is the same either way — it carries the module's
    // own name, never the spelling — which is what keeps two packages that spell one
    // dependency differently agreeing about every type in it.
    //
    // `visible` can hold a `test-dependency`'s modules, and one a plain dependency depends
    // on is published by now, so the plain dependencies are picked out by name: `src/`
    // sees no other.
    let mut interfaces: HashMap<Name, Interface> = HashMap::new();
    insert_dependency_interfaces(
        package,
        &visible,
        published,
        |origin| package.manifest.dependencies.contains_key(origin),
        &mut interfaces,
    );

    // A module whose header did not parse still exists, under the name its path gives
    // it, and an importer of it finds an interface that holds nothing and is incomplete.
    // The header's syntax error is the one error that stands behind everything the
    // importer then does not report, and it fails this package, so the stand-in is
    // never published. A name a parsed module declares is that module's, and so is a name
    // a dependency's interface already holds: a headless file named like one is a
    // collision whatever its header says, and the dependency's interface is the better
    // guess for every importer, which keeps the errors of those importers that the
    // header's syntax error does not explain.
    for (name, file) in &parsed.headless {
        if parsed.module_files.contains_key(name) || interfaces.contains_key(name) {
            continue;
        }
        let module_name = ModuleName {
            package: package.name.clone(),
            name: name.clone(),
        };
        interfaces.insert(name.clone(), Interface::unavailable(module_name, *file));
    }

    // Whether this package is exempt from the default imports, and so receives none
    // of them, is `package.name.is_core()` — a property of the package's own name,
    // not of which modules either root happens to hold. So it cannot differ between
    // `src/` and `tests/`, or between a build that compiles the tests and one that
    // does not: both roots, and both walkers, are handed `&package.name` directly
    // rather than a flag computed once and threaded through.

    // Steps 4 and 5.
    let RootCheck {
        checked: can_mods,
        failing: failing_mods,
    } = check_root(
        package,
        source::SourceRoot::Src,
        &parsed.modules,
        &parsed.module_files,
        &mut interfaces,
        errors,
        status,
    );

    // A companion sits beside its facade's source, under the same path below the
    // source root that the facade's own emitted module has below its package's output
    // directory.
    //
    // Only `src/` feeds `checked` here — the plain build's output tree. A module of
    // `tests/` checks like any other but is not this package's, so it is not among
    // these: it joins the test tree's own modules later, in `compile_tests`.
    let root_dir = package.root.join(source::SourceRoot::Src.directory());
    let checked: Vec<CheckedSource> = to_checked_sources(can_mods, &root_dir, &parsed.module_files);

    // A package with an error publishes nothing and emits nothing, so none of its modules
    // joins `checked` — but each one the check built a tree for is handed back, for a
    // reader that wants the tree of a file with an error in it.
    if parsed.failures > 0 || errors.len() != errors_before {
        failing.extend(checked);
        failing.extend(to_checked_sources(
            failing_mods,
            &root_dir,
            &parsed.module_files,
        ));
        return None;
    }

    // Step 5b: a program's entry point ([`program`]). It runs only once every module of
    // `src/` has checked, since the check reads the type inference solved for `main`, and
    // for every package of the build that declares `main` — the root and any dependency
    // alike; `program`'s documentation says why.
    //
    // A failure here fails the build, and the package is still published: its interfaces
    // are sound, and a dependent checked against them reports only its own errors.
    if let Some(main) = &package.manifest.main {
        check_main(package, main, &checked, errors);
    }

    // Step 6: what this package offers whoever depends on it. A name that would have
    // reached a module it does not expose is simply absent from a dependent's map, so it
    // fails there as a module that does not exist.
    //
    // `interfaces` still holds the dependencies' seeded above; only this package's own
    // modules are looked up, which is what stops it re-exporting a dependency's module as
    // one of its own (`docs/spec/packages.md#what-a-package-boundary-cannot-rename`).
    let public = exposed_modules(package, &parsed)
        .into_iter()
        .filter_map(|name| {
            let interface = interfaces.get(&name)?.clone();
            Some((name, interface))
        })
        .collect();

    // `tests/` is checked against everything `src/` was checked against or produced —
    // the private modules included, since `interfaces` holds every module of the
    // package and the `private-modules` filter applies only to what is published.
    let tests = parsed_tests.map(|parsed_tests| {
        let mut module_files = parsed.module_files;
        module_files.extend(parsed_tests.module_files);
        TestsEnvironment {
            interfaces,
            modules: parsed_tests.modules,
            visible,
            module_files,
        }
    });

    Some(CompiledPackage {
        public,
        modules: checked,
        tests,
    })
}

/// Check the module the manifest's `main` names among `checked`, the modules of
/// `package`'s `src/` that checked, and push what is wrong with it onto `errors`.
///
/// A name matching no module of `src/` is the manifest's error, not a module's, so it is a
/// [`ManifestError::MainModuleNotFound`](manifest::ManifestError::MainModuleNotFound) and
/// renders with no location. `checked` holds `src/` alone, which is what keeps a module
/// under `tests/` from counting. Anything wrong with the module it finds is a
/// [`CompilationError::Program`] carrying that module's file, so its labels point into it.
fn check_main(
    package: &resolve::ResolvedPackage,
    main: &Name,
    checked: &[CheckedSource],
    errors: &mut Vec<CompilationError>,
) {
    let Some(entry) = checked
        .iter()
        .find(|to_emit| to_emit.module.canonical.name.name() == main)
    else {
        errors.push(CompilationError::Manifest(vec![
            manifest::ManifestError::MainModuleNotFound {
                manifest_path: package.manifest_path(),
                name: main.clone(),
            },
        ]));
        return;
    };

    if let Err(error) = program::check(&entry.module) {
        let error = CompilationError::Program(vec![error], main.clone());
        errors.push(match entry.file {
            Some(file) => CompilationError::InFile(Box::new(error), file),
            None => error,
        });
    }
}

/// Check the `tests/` root of the package the compiler was pointed at, which
/// [`compile_in_build`] already parsed into `environment`, against what its `src/` left
/// there and the public modules of both its dependency maps.
///
/// `check` calls this after the package's `src/` and after every test-only package,
/// because a test-only package may depend on this one
/// ([*`test-dependencies`*](https://francois.monniot.eu/zelkova-lang/spec/packages.html#test-dependencies)): `published`
/// then holds every package `tests/` can name. Only for a package whose `src/` checked —
/// a package whose own modules did not check cannot say anything true about its tests,
/// since every one of them would be blamed for a type the package never managed to
/// declare.
///
/// Every `tests/` module that checked, as a [`CheckedSource`] — the same shape
/// [`compile_in_build`] hands back for `src/` — so the test tree
/// (`zelkova::compile_package_with_tests`) can write them beside it. Empty, with
/// nothing published or emitted, for a package one of whose `test-dependencies` did not
/// compile. A test module is checked like any other and a failure in one fails the build,
/// but nothing outside the package's own tests reads it, so it is never published to a
/// dependent. A test module that came back with errors is pushed onto `failing` ([`PackageCheck::failing`]).
fn compile_tests(
    package: &resolve::ResolvedPackage,
    build: &[resolve::ResolvedPackage],
    published: &HashMap<PackageName, HashMap<Name, Interface>>,
    environment: TestsEnvironment,
    errors: &mut Vec<CompilationError>,
    failing: &mut Vec<CheckedSource>,
    status: &mut Vec<Status>,
) -> Vec<CheckedSource> {
    let TestsEnvironment {
        mut interfaces,
        modules,
        visible,
        module_files,
    } = environment;

    // Every test-dependency has to have compiled. The plain ones did, or this package's
    // `src/` would not have been checked.
    if direct_dependencies(
        package,
        package.manifest.test_dependencies.iter(),
        build,
        published,
        errors,
    )
    .is_none()
    {
        return Vec::new();
    }

    // A `test-dependency`'s modules are available to `tests/` and to nothing else, so
    // they join the environment here and never in `compile_in_build`. The plain
    // dependencies' are already in it, from `src/`.
    let test_dependencies: std::collections::HashSet<&PackageName> =
        package.manifest.test_dependencies.keys().collect();
    insert_dependency_interfaces(
        package,
        &visible,
        published,
        |origin| test_dependencies.contains(origin),
        &mut interfaces,
    );

    let RootCheck {
        checked: can_mods,
        failing: failing_mods,
    } = check_root(
        package,
        source::SourceRoot::Tests,
        &modules,
        &module_files,
        &mut interfaces,
        errors,
        status,
    );

    // A facade under `tests/` places its companion the way any other facade does — beside
    // its own source — under `tests/` here rather than `src/`
    // (`docs/spec/interop.md#testing-a-companion`).
    let root_dir = package.root.join(source::SourceRoot::Tests.directory());
    failing.extend(to_checked_sources(failing_mods, &root_dir, &module_files));
    to_checked_sources(can_mods, &root_dir, &module_files)
}

/// The direct dependencies named by `entries`, each as the package being compiled sees
/// it, sorted by name so that a build reports two broken entries in the same order
/// every run.
///
/// `None` when one of them is in the build and did not compile — resolution succeeded,
/// or we would not be here. Its own diagnostics say why; the
/// [`DependencyNotCompiled`](resolve::Error::DependencyNotCompiled) this pushes says
/// which package was left uncompiled because of it, so a user reading a wall of errors
/// from a dependency knows why nothing was said about the package they asked for.
///
/// No status line goes with it. A status line reports a phase this package got through;
/// a package abandoned before its first phase has none, and the diagnostic already says
/// the same sentence in the same words.
fn direct_dependencies<'b, 'e>(
    package: &resolve::ResolvedPackage,
    entries: impl Iterator<Item = (&'e PackageName, &'e manifest::Dependency)>,
    build: &'b [resolve::ResolvedPackage],
    published: &HashMap<PackageName, HashMap<Name, Interface>>,
    errors: &mut Vec<CompilationError>,
) -> Option<Vec<resolve::DependencyModules<'b>>> {
    let mut entries: Vec<(&PackageName, &manifest::Dependency)> = entries.collect();
    entries.sort_by(|left, right| left.0.as_str().cmp(right.0.as_str()));

    let mut dependencies: Vec<resolve::DependencyModules<'b>> = Vec::new();
    for (name, entry) in entries {
        let resolved = build.iter().find(|candidate| &candidate.name == name);
        let public = published.get(name);

        match (resolved, public) {
            (Some(resolved), Some(public)) => dependencies.push(resolve::DependencyModules {
                package: resolved,
                wrapped: entry.wrapped,
                modules: public.keys().cloned().collect(),
            }),
            _ => {
                errors.push(CompilationError::Resolution(vec![
                    resolve::Error::DependencyNotCompiled {
                        package: package.name.clone(),
                        dependency: name.clone(),
                    },
                ]));
                return None;
            }
        }
    }

    Some(dependencies)
}

/// The `test-dependencies` of `package`, each as `package` sees it, before any module of
/// `package` is checked and so before most of them are compiled.
///
/// One in `published` — a plain dependency depends on it too — offers what is there. Any
/// other is read and parsed here, for the names it [exposes](exposed_modules), and left in
/// `read_ahead` for [`compile_in_build`] to compile. One whose sources could not be read
/// is left there as `None`, with its error pushed, and is not in the list handed back:
/// nothing says what it exposes.
// The same parameters as `compile_in_build`, which this is a step of.
#[allow(clippy::too_many_arguments)]
fn test_dependency_modules<'b>(
    package: &resolve::ResolvedPackage,
    build: &'b [resolve::ResolvedPackage],
    published: &HashMap<PackageName, HashMap<Name, Interface>>,
    overlay: &Overlay,
    read_ahead: &mut HashMap<PackageName, Option<ParsedRoot>>,
    sources: &mut SourceFiles,
    errors: &mut Vec<CompilationError>,
    status: &mut Vec<Status>,
) -> Vec<resolve::DependencyModules<'b>> {
    let mut found = Vec::new();

    // In `build`'s order, so that two broken ones are reported in the same order every run.
    for dependency in build {
        let Some(entry) = package.manifest.test_dependencies.get(&dependency.name) else {
            continue;
        };

        let modules = match published.get(&dependency.name) {
            Some(public) => Some(public.keys().cloned().collect()),
            None => {
                let parsed = read_root(
                    dependency,
                    source::SourceRoot::Src,
                    overlay,
                    sources,
                    errors,
                    status,
                );
                let exposed = parsed
                    .as_ref()
                    .map(|parsed| exposed_modules(dependency, parsed));
                read_ahead.insert(dependency.name.clone(), parsed);
                exposed
            }
        };

        found.extend(modules.map(|modules| resolve::DependencyModules {
            package: dependency,
            wrapped: entry.wrapped,
            modules,
        }));
    }

    found
}

/// The names of the modules `package` exposes, read from `parsed`, its `src/`: every module
/// except the ones `private-modules` names and every `module foreign` facade, which is
/// package-internal by its own declaration whatever the manifest says
/// (`docs/spec/packages.md#what-a-package-exposes`, `docs/spec/interop.md`).
///
/// It decides both what a compiled package publishes and, for a `test-dependency` that is
/// not compiled yet, which names it can collide on.
///
/// A module whose name its own package's check refuses — one that is not its path's, or
/// one reserved for `zelkova-core` — is left out, so that a dependent does not report a
/// collision on it ahead of that error. A package holding one publishes nothing. A file
/// whose header did not parse is left out too: the header is what says whether the module
/// is a facade.
fn exposed_modules(package: &resolve::ResolvedPackage, parsed: &ParsedRoot) -> Vec<Name> {
    parsed
        .modules
        .iter()
        .zip(&parsed.local_modules)
        .filter(|(module, local)| {
            !module.binding_foreign
                && !package.manifest.private_modules.contains(&module.name)
                && local.name == local.path_name
                && (package.name.is_core() || !default_imports::is_default(&module.name))
        })
        .map(|(module, _)| module.name.clone())
        .collect()
}

/// Add to `interfaces` every module of `visible` that belongs to a dependency whose name
/// `include` accepts, under the spelling `visible` keys it by.
///
/// This package's own modules are skipped: `check_root` inserts each one as it is
/// checked, under the name it declares.
fn insert_dependency_interfaces(
    package: &resolve::ResolvedPackage,
    visible: &HashMap<Name, resolve::ModuleOrigin>,
    published: &HashMap<PackageName, HashMap<Name, Interface>>,
    include: impl Fn(&PackageName) -> bool,
    interfaces: &mut HashMap<Name, Interface>,
) {
    for (spelling, origin) in visible {
        if origin.package == package.name || !include(&origin.package) {
            continue;
        }

        if let Some(interface) = published
            .get(&origin.package)
            .and_then(|modules| modules.get(&origin.module))
        {
            interfaces.insert(spelling.clone(), interface.clone());
        }
    }
}

/// The modules of one source root as the parser left them.
struct ParsedRoot {
    modules: Vec<parser::Module>,
    /// Which file each module was parsed from. This is the only point in the compiler
    /// where both halves are in scope at once — a phase is handed a module and never
    /// learns where it came from — so the mapping is recorded here and used by
    /// `check_root` to wrap the check errors in `InFile`, which is what lets their labels
    /// render.
    module_files: HashMap<Name, SourceFileId>,
    /// Every module the root declares, in the order `modules` holds them, with the file
    /// that declared it. A name two files both answer to loses one of them in
    /// `module_files`, so the collision check is given this list instead.
    local_modules: Vec<resolve::LocalModule>,
    /// How many files failed to parse, each already reported. A file counts once
    /// however many of its declarations failed.
    failures: usize,
    /// Every file whose module header did not parse, under the module name its path
    /// gives it ([`source::files::SourceFile::module_name`]). Such a file contributes no
    /// module, and these are the names it is still known by.
    headless: Vec<(Name, SourceFileId)>,
}

/// Read every file of one source root of `package` and parse it, pushing every error onto
/// `errors` and the parse's line onto `status`.
///
/// `None` is a root whose files could not all be read. The error goes onto `errors` like
/// any other rather than being returned, because other packages of the build may already
/// have pushed theirs. It names a path and has no span, so it renders against the shared
/// database whether or not this root added a file to it.
fn read_root(
    package: &resolve::ResolvedPackage,
    root: source::SourceRoot,
    overlay: &Overlay,
    sources: &mut SourceFiles,
    errors: &mut Vec<CompilationError>,
    status: &mut Vec<Status>,
) -> Option<ParsedRoot> {
    debug!("phase: load and parse {} of package {}", root, package.name);
    let loaded = source::load_package_sources_into(
        &package.root,
        root,
        Some(&package.name),
        overlay,
        sources,
    );
    let ids = match loaded {
        Ok(ids) => ids,
        Err(error) => {
            errors.push(error);
            return None;
        }
    };

    let parsed = parse_root(&ids, sources, errors);
    let what = match root {
        source::SourceRoot::Src => "modules",
        source::SourceRoot::Tests => "test modules",
    };
    record_parse_status(&parsed, what, status);
    Some(parsed)
}

/// Parse every file of `ids`, pushing every syntax error of each file that has any onto
/// `errors`.
///
/// A file is parsed past its first error (`parser::parse_recovering`), so each of its
/// failing declarations is reported. It counts once in `failures` however many it has.
/// Its module is kept whenever the header parsed, holding every declaration that parsed
/// and a record of each that did not ([`parser::Module::failed`]), which canonicalization
/// reads as broken or as making the scope incomplete. A file whose header did not parse
/// contributes no module, and is listed in `headless` instead.
fn parse_root(
    ids: &[SourceFileId],
    sources: &SourceFiles,
    errors: &mut Vec<CompilationError>,
) -> ParsedRoot {
    let mut parsed = ParsedRoot {
        modules: vec![],
        module_files: HashMap::new(),
        local_modules: vec![],
        failures: 0,
        headless: vec![],
    };

    for (id, file) in sources.iter().filter(|(id, _)| ids.contains(id)) {
        let parser::Parsed { module, failures } = parser::parse_recovering(file.file());

        if !failures.is_empty() {
            parsed.failures += 1;
            errors.extend(
                failures
                    .into_iter()
                    .map(|failure| CompilationError::from(failure.error, id)),
            );
        }

        match module {
            Some(module) => {
                parsed.module_files.insert(module.name.clone(), id);
                parsed.local_modules.push(resolve::LocalModule {
                    name: module.name.clone(),
                    path_name: file.module_name(),
                    file: file.package_path(),
                    file_id: id,
                });
                parsed.modules.push(module);
            }
            None => parsed.headless.push((file.module_name(), id)),
        }
    }

    parsed
}

/// The status line for one root's parse: `parsed 8 modules`, or how many failed. The
/// first number is the files that parsed whole.
fn record_parse_status(parsed: &ParsedRoot, what: &str, status: &mut Vec<Status>) {
    let count = parsed
        .modules
        .iter()
        .filter(|module| module.failed.is_empty())
        .count();
    if parsed.failures == 0 {
        status.push(Status {
            success: true,
            text: format!("parsed {} {}", count, what),
        });
    } else {
        status.push(Status {
            success: false,
            text: format!(
                "parsed {} {}, {} failed to parse",
                count, what, parsed.failures
            ),
        });
    }
}

/// The modules of one source root that [`check_root`] built a tree for.
struct RootCheck {
    /// The modules that checked.
    checked: Vec<CheckedModule>,
    /// The modules that came back with errors beside them.
    failing: Vec<CheckedModule>,
}

/// Order the modules of one source root by their imports and check each one, against
/// `interfaces` and every module of the root checked before it.
///
/// Every module the check built a tree for is inserted into `interfaces` and handed
/// back, apart into the ones that checked and the ones that came back with errors; every
/// error goes onto `errors`, tagged with the file its module was read from.
///
/// A module is among the ones that checked when it parsed whole, its error list is empty
/// and [`canonical::Module::incomplete`] is false. The error list alone is not enough, for
/// three reasons that all end in a module with an empty list:
///
/// - a module with a declaration that failed to parse has that syntax error reported
///   apart, by `parse_root`, and canonicalization reports nothing more about the
///   declaration;
/// - a module whose every error was a not-found restating a failure of another module
///   has declarations with no IR;
/// - a module that imports an [incomplete](Interface::incomplete) interface was checked
///   in a scope where an error of its own could have been dropped, so it cannot be
///   claimed as checked even when its tree is whole and none of its declarations is
///   broken.
///
/// A module with a declaration in [`canonical::Module::broken`], or with a hole in one
/// of its declarations, is never among the ones that checked either, and needs no
/// condition of its own: a declaration is only recorded as broken, and a name is only a
/// hole, beside a syntax error, beside an error that is in the list, or beside one that
/// was dropped, and a dropped error is one raised in an incomplete scope.
fn check_root(
    package: &resolve::ResolvedPackage,
    root: source::SourceRoot,
    modules: &[parser::Module],
    module_files: &HashMap<Name, SourceFileId>,
    interfaces: &mut HashMap<Name, Interface>,
    errors: &mut Vec<CompilationError>,
    status: &mut Vec<Status>,
) -> RootCheck {
    let mut root_check = RootCheck {
        checked: Vec::new(),
        failing: Vec::new(),
    };

    debug!("phase: Build module dependency graph ({})", root);
    // A cycle leaves us with no order to check the modules in, so the check phase is
    // skipped — but the error goes through the same reporting path as the others
    // instead of returning early unrendered.
    let walker =
        match dependencies::ModuleWalker::new_for_root(modules, module_files, &package.name) {
            Ok(walker) => walker,
            Err(err) => {
                errors.push(err.into());
                return root_check;
            }
        };

    debug!("phase: Check modules ({})", root);

    // Step 5: Follow graph and call check_module_recovering on each
    //
    // `check_in_order` checks every module regardless of earlier failures and hands back
    // one outcome per module (see `docs/tickets/README.md`, `BUG-2`).
    // `check_module_recovering` always answers `Outcome::Module`: the module with the
    // errors found in it, which is empty for a module that checked and for one whose errors
    // were all dropped in an incomplete scope. `Outcome::Failed` is the walker's answer
    // for a checker with nothing to publish, and only `dependencies.rs`'s own tests have
    // one; the arm below keeps the walker generic. The errors flow into `errors` below so
    // a failing module keeps making the build return `Err`.
    //
    // `module_files` is also how each module's `Interface` learns which file it came
    // from (`Interface::file`, `ERR-5`): this is the one place that knows both the
    // module and its file, so `check_in_order` takes the map and stamps it onto every
    // interface it inserts as it goes.
    let outcomes = walker.check_in_order(
        &package.name,
        interfaces,
        module_files,
        check_module_recovering,
    );

    let unparsed: HashSet<&Name> = modules
        .iter()
        .filter(|module| !module.failed.is_empty())
        .map(|module| &module.name)
        .collect();

    let mut check_errors = Vec::new();
    let mut failed = 0;
    for outcome in outcomes {
        match outcome {
            dependencies::Outcome::Module(module, module_errors)
                if module_errors.is_empty()
                    && !module.canonical.incomplete
                    && !unparsed.contains(module.canonical.name.name()) =>
            {
                root_check.checked.push(module)
            }
            dependencies::Outcome::Module(module, module_errors) => {
                failed += 1;
                root_check.failing.push(module);
                check_errors.extend(module_errors);
            }
            dependencies::Outcome::Failed(error) => {
                failed += 1;
                check_errors.push(error);
            }
        }
    }

    let what = match root {
        source::SourceRoot::Src => "modules",
        source::SourceRoot::Tests => "test modules",
    };
    let names: Vec<String> = root_check
        .checked
        .iter()
        .map(|m| m.canonical.name.as_human_string())
        .collect();

    if failed == 0 {
        status.push(Status {
            success: true,
            text: format!("checked {}: {:#?}", what, names),
        });
    } else {
        status.push(Status {
            success: false,
            text: format!(
                "checked {}: {:#?} ({} failed to check)",
                what, names, failed
            ),
        });
    }

    // Tag each error with the file its module was read from, so the spans its phase
    // produced have something to point into. A module with no entry — there is none
    // today, since only a module that parsed can be checked — stays unwrapped and
    // renders exactly as it did before spans existed.
    errors.extend(check_errors.into_iter().map(|error| {
        match error.module().and_then(|name| module_files.get(name)) {
            Some(id) => CompilationError::InFile(Box::new(error), *id),
            None => error,
        }
    }));

    root_check
}

/// Take a parsed module file within the ecosystem and apply all checks to it
///
/// [`check_module_recovering`], reduced to a module that either checked or did not: a
/// module that came back with errors is `Err` with the first of them.
pub fn check_module(
    package: &PackageName,
    interfaces: &HashMap<Name, Interface>,
    source: &parser::Module,
) -> Result<CheckedModule, CompilationError> {
    match check_module_recovering(package, interfaces, source) {
        dependencies::Outcome::Failed(error) => Err(error),
        dependencies::Outcome::Module(module, errors) => match errors.into_iter().next() {
            None => Ok(module),
            Some(error) => Err(error),
        },
    }
}

/// Apply every check to one parsed module, and hand back the module the checks built
/// beside everything they found wrong with it.
///
/// The module always comes back, as [`Outcome::Module`](dependencies::Outcome::Module):
/// an import that does not resolve is an error beside it and not a reason for there to
/// be none. It holds every declaration that canonicalized, whatever canonicalization, the
/// typer and the exhaustiveness check say, with a [`CompilationError::Canonical`], a
/// [`CompilationError::Type`] and a [`CompilationError::Exhaustiveness`] for whichever
/// of them reported anything. An empty error list does not say that the module checked
/// whole: a not-found error raised in an [incomplete](canonical::Module::incomplete)
/// scope is dropped, so a module can come back with no error and with declarations in
/// [`canonical::Module::broken`] or holding a hole; the driver reads the flag beside the
/// list.
///
/// Its IR holds a typed declaration for every value the typer did not reject, and lists
/// each rejected one, and each declaration canonicalization recorded in [`canonical::Module::broken`], in [`ir::Module::unchecked`] with
/// [`reported`](ir::Unchecked::reported) set, which no backend emits. Each binding of a
/// class's derivation that did not check is in [`ir::Module::unchecked_derivations`], and a
/// backend refuses the module while one is. A name that did not
/// resolve stands in a typed declaration as a [hole](ir::TypedTermKind::Hole), which no
/// backend emits either.
///
/// TODO canonicalization must happens before checkings, because type check (at least)
/// will require access to other modules canonical representation.
/// That probably mean moving the `canonical::canonicalize` call out of this function
///
/// Whether `source`'s package is exempt from the default imports is not decided
/// here: `canonical::canonicalize_recovering` derives it from `package` itself
/// ([`PackageName::is_core`]), so this function needs nothing beyond the package it
/// already receives — which is why `check` in
/// [`ModuleWalker::check_in_order`](dependencies::ModuleWalker::check_in_order) can
/// carry this as a plain `fn` pointer over the package alone.
pub fn check_module_recovering(
    package: &PackageName,
    interfaces: &HashMap<Name, Interface>,
    source: &parser::Module,
) -> dependencies::Outcome<CheckedModule, CompilationError> {
    // - desugar ~?~ *!*
    // Should I have an intermediate AST before type checking ?
    // This could actually be useful to have something optimized for
    // the type checker. It would also be something that can be used
    // as an information dump for dependencies (keep types solved as
    // a result and don't type checks those modules more than once).
    //
    // Each phase accumulates its own errors and hands back all of them; this is where
    // they are tagged with the module they came from, because a phase only ever sees
    // one module and has no reason to carry its name around.
    let canonical::Canonicalized {
        module: mut canonical,
        errors: canonical_errors,
    } = canonical::canonicalize_recovering(package, interfaces, source);

    let mut errors = Vec::new();
    if !canonical_errors.is_empty() {
        errors.push(CompilationError::Canonical(
            canonical_errors,
            source.name.clone(),
        ));
    }

    // - type checking and inference
    //
    // The typer answers with the types it solved — one `ir::Solved` per declaration,
    // carrying a type on every node of the ones it could type and saying why for the
    // ones it could not, the ones it rejected included. Not logged on the way out:
    // `infer_annotated` already dumps each declaration's term under `debug`, and
    // `typer::type_check_recovering` is `pub`, so a test that wants the map calls it
    // directly. It reads the same interfaces canonicalization resolved this module's
    // imports against, for the types of what they declare.
    let typer::TypeCheck {
        solved,
        instances,
        rejected_derivations,
        unchecked_derivations,
        derivations,
        errors: type_errors,
    } = typer::type_check_recovering(&canonical, interfaces);
    // The class carries that a derivation of it was rejected into the interface, so a
    // module deriving an instance from it does not report the same mistake again.
    for class in rejected_derivations {
        if let Some(class) = canonical.classes.get_mut(&class) {
            class.signature.derivations_rejected = true;
        }
    }
    // The declarations the typer rejected, by the name each error was found in.
    let rejected: HashSet<Name> = type_errors
        .iter()
        .map(|error| error.declaration.clone())
        .collect();
    if !type_errors.is_empty() {
        errors.push(CompilationError::Type(type_errors, source.name.clone()));
    }

    // verify that the branches of each `case`, and the clauses of each binding, cover the
    // type they match.
    //
    // A `case` in a declaration the typer rejected is left to that error, and so are the
    // declaration's clauses: what a `case`'s branches cover is a question about the type of
    // its scrutinee, and the typer has just said that type was never settled. Asked anyway,
    // it would tell the user to add a branch to a `case` that is ill-typed. A binding of an instance or of a derivation is
    // known by the member it defines, so a rejected binding also drops what is found in a
    // declaration of the same name; the typer's error is beside it either way.
    if let Err(mut exhaustiveness_errors) = exhaustiveness::check(&canonical, interfaces) {
        exhaustiveness_errors.retain(|error| {
            let exhaustiveness::Error::NonExhaustiveMatch { value, .. } = error;
            !rejected.contains(value)
        });
        if !exhaustiveness_errors.is_empty() {
            errors.push(CompilationError::Exhaustiveness(
                exhaustiveness_errors,
                source.name.clone(),
            ));
        }
    }

    // - the shape a backend reads. Built here because this is the last frame holding
    // both the canonical module and what the typer solved from it, and nothing after
    // this point needs either half separately. Built whether or not anything above
    // reported an error, since a module with errors still has a typed tree for every
    // declaration the typer did not reject.
    let ir = ir::build(
        &canonical,
        solved,
        instances,
        unchecked_derivations,
        derivations,
    );

    let spellings = typer::Spellings::of(&canonical.name, interfaces);

    dependencies::Outcome::Module(
        CheckedModule {
            canonical,
            ir,
            spellings,
        },
        errors,
    )
}

/// One module the checks built a tree for, in both the forms the compiler still needs
/// it. Whether it passed them is said beside it: by [`check_module`]'s `Ok`, or by the
/// empty error list of [`check_module_recovering`]'s
/// [`Outcome::Module`](dependencies::Outcome::Module).
///
/// The two halves answer different questions and neither is derivable from the other.
/// [`canonical`](Self::canonical) is what an [`Interface`] is built from, so the modules
/// that import this one are checked against it; [`ir`](Self::ir) is what a backend
/// reads, and carries the solved types, the name kinds, the arities and the constructor
/// positions that emission needs and name resolution never did.
#[derive(Debug)]
pub struct CheckedModule {
    pub canonical: canonical::Module,
    pub ir: ir::Module,
    /// How this module's package spells each module that was in reach when it was
    /// checked, which [`ir::specialise`] writes the types of an error in this module by.
    pub(crate) spellings: typer::Spellings,
}

impl CheckedModule {
    /// This module's [`Interface`] — [`canonical::Module::to_interface`], which is the
    /// half of a checked module that crosses a module boundary.
    ///
    /// Inherent so that a caller holding a `CheckedModule` reaches it without importing
    /// [`Checked`]; the body is that trait's, so there is only one to keep correct.
    pub fn to_interface(&self, file: Option<SourceFileId>) -> Interface {
        Checked::to_interface(self, file)
    }
}

/// What [`dependencies::ModuleWalker::check_in_order`] needs of whatever its checker
/// hands back: a name to key the module by, and the interface the modules after it are
/// checked against.
///
/// It is a trait because the walker drives more than one checker. The compiler's is
/// [`check_module_recovering`], which answers with a [`CheckedModule`]; `crates/zelkova-compiler/tests/spec.rs` drives the
/// same walker with a checker that only canonicalizes, because a spec example is judged
/// on the errors each phase reports and there is nothing to emit from it.
pub trait Checked {
    /// The module's own name, package included.
    fn name(&self) -> &ModuleName;

    /// The trimmed-down view the modules that import this one are checked against.
    ///
    /// `file` is where this module was read from, when the caller knows it — see
    /// [`Interface::file`].
    fn to_interface(&self, file: Option<SourceFileId>) -> Interface;
}

impl Checked for canonical::Module {
    fn name(&self) -> &ModuleName {
        &self.name
    }

    fn to_interface(&self, file: Option<SourceFileId>) -> Interface {
        canonical::Module::to_interface(self, file)
    }
}

impl Checked for CheckedModule {
    fn name(&self) -> &ModuleName {
        &self.canonical.name
    }

    fn to_interface(&self, file: Option<SourceFileId>) -> Interface {
        self.canonical.to_interface(file)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Every clause of the package-name rule, accepted and rejected side by side.
    ///
    /// The hyphen half is the reason this table exists: a name is read left to right and
    /// each hyphen has to be followed by an ASCII lowercase letter, which is what keeps
    /// `acme-widgets` from colliding with a package called `acme` holding a `widgets`
    /// something. `Not_Legal`, the only rejection the pipeline tests reach, fails on its
    /// first character and never enters the loop at all.
    ///
    /// Mutation-checked by dropping the `is_ascii_lowercase()` guard on the character
    /// after a hyphen (`a-`, `a--b` and `a-1` go green) and, separately, by starting the
    /// first-character check from `is_ascii_alphanumeric()` (`1a` goes green).
    #[test]
    fn a_package_name_is_lowercase_ascii_with_hyphens_between_letters() {
        let cases = [
            ("a", true),
            ("core", true),
            ("zelkova-core", true),
            ("a-b-c", true),
            ("html2", true),
            ("a1-b2", true),
            ("", false),
            ("-a", false),
            ("a-", false),
            ("a--b", false),
            ("a-1", false),
            ("1a", false),
            ("Core", false),
            ("Not_Legal", false),
            ("with space", false),
            ("zelkøva", false),
        ];

        for (name, legal) in cases {
            assert_eq!(
                is_legal_package_name(name),
                legal,
                "{:?} should {} a legal package name",
                name,
                if legal { "be" } else { "not be" }
            );
        }
    }

    /// `PackageName::core` skips `PackageName::new`'s check, so the check is run here
    /// instead: the one package name the compiler builds on its own is a legal one.
    #[test]
    fn the_core_package_name_is_a_legal_one() {
        assert_eq!(
            PackageName::new(resolve::CORE_PACKAGE),
            Ok(PackageName::core())
        );
    }

    /// Canonicalization failures are errors, and used to be rendered as warnings.
    ///
    /// The severity is part of how a failure reaches the user, so it is pinned
    /// here rather than left to the eye. Mutation-checked by putting
    /// `Diagnostic::warning()` back in the `Canonical` arm of `as_diagnostic`.
    #[test]
    fn canonical_errors_render_as_errors() {
        let error = CompilationError::Canonical(
            vec![canonical::Error::NoBindings(
                zelkova_syntax::position::NodeSpan::none(),
            )],
            "Test".into(),
        );

        assert_eq!(error.as_diagnostic().severity, Severity::Error);
    }

    /// Same as above for dependency errors — a module cycle is not a warning.
    ///
    /// Mutation-checked by putting `Diagnostic::warning()` back in the
    /// `DependenciesError` arm of `as_diagnostic`.
    #[test]
    fn dependency_errors_render_as_errors() {
        let error = CompilationError::DependenciesError(dependencies::Error::CycleDetected(vec![
            dependencies::Cycle {
                path: vec!["A".into(), "B".into()],
                others: vec![],
                edges: vec![],
            },
        ]));

        assert_eq!(error.as_diagnostic().severity, Severity::Error);
    }

    /// A dependency cycle names the modules in it, and names them as a loop.
    ///
    /// This arm used to say "Dependencies error messages are not implemented yet"
    /// with `format!("{:?}", err)` in a note, so the module names only ever reached
    /// the user inside a `Debug` dump. Mutation-checked by dropping the
    /// write-back-to-the-start in `dependencies::Error::notes`, which turns the
    /// trailing `-> A` assertion red.
    #[test]
    fn dependency_cycle_notes_spell_out_the_loop() {
        let error = CompilationError::DependenciesError(dependencies::Error::CycleDetected(vec![
            dependencies::Cycle {
                path: vec!["A".into(), "B".into()],
                others: vec![],
                edges: vec![],
            },
        ]));

        let diagnostic = error.as_diagnostic();

        assert_eq!(diagnostic.message, "1 circular dependency between modules");
        assert_eq!(diagnostic.notes, vec!["cycle: A -> B -> A".to_string()]);
    }

    /// `ERR-2`: `exhaustiveness::Error` was `pub enum Error {}` — uninhabited — and
    /// `From<exhaustiveness::Error> for CompilationError` was `todo!()`. The
    /// conversion could not fire only because the error could not be built; the
    /// first error the real checker reported would have panicked the compiler.
    ///
    /// This builds the error by hand, so it pins the rendering alone; the checker
    /// producing one is `crates/zelkova-compiler/tests/typer.rs`'s. Mutation-checked by
    /// collapsing `exhaustiveness::Error::message` to a constant string, which drops the
    /// value's name out of the headline and turns the message assertion red.
    #[test]
    fn exhaustiveness_errors_render_as_errors() {
        let error = CompilationError::Exhaustiveness(
            vec![exhaustiveness::Error::NonExhaustiveMatch {
                value: "describe".into(),
                position: exhaustiveness::Position::Case,
                span: zelkova_syntax::position::NodeSpan::none(),
                missing: vec!["Square".into(), "Triangle _".into()],
            }],
            "Test".into(),
        );

        let diagnostic = error.as_diagnostic();

        assert_eq!(diagnostic.severity, Severity::Error);
        assert_eq!(
            diagnostic.message,
            "[Test] the `case` expression in `describe` does not cover every value of the type it matches"
        );
        assert_eq!(
            diagnostic.notes[0],
            "no branch matches: Square, Triangle _".to_string()
        );
    }

    /// A phase that reported several errors renders all of them, not just the first.
    ///
    /// `Diagnostic` has one headline, so a group is summarised and every message
    /// becomes a note. Mutation-checked by making `phase_diagnostic` render only
    /// `errors[0]`, which drops the second note.
    #[test]
    fn several_phase_errors_all_reach_the_notes() {
        let error = CompilationError::Canonical(
            vec![
                canonical::Error::NoBindings(zelkova_syntax::position::NodeSpan::none()),
                canonical::Error::TypeDeclared(
                    "Shape".into(),
                    zelkova_syntax::position::NodeSpan::none(),
                ),
            ],
            "Test".into(),
        );

        let diagnostic = error.as_diagnostic();

        assert_eq!(diagnostic.message, "[Test] 2 canonical errors");
        assert_eq!(diagnostic.notes.len(), 2, "notes: {:?}", diagnostic.notes);
        assert!(
            diagnostic.notes[1].contains("Shape"),
            "the second error must survive, got {:?}",
            diagnostic.notes
        );
    }
}
