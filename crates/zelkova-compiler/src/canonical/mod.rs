//! The canonical representation of a zelkova programs is a translation of a local
//! source into the broader world.
//!
//! This phase is where we integrate the local parsed module into the rest of the
//! program. We do the following steps:
//!
//! - Resolve all imports
//! - Qualify all `Name` (eg. a local value `test` in a `Mod.A` module will be renamed `Mod.A.test`)
//! - Checks that exported names are actually present in the module
//! - Checks there is none cyclic dependency between this module and others (Might be done earlier, let's see)
//!
//! Note that we use `HashMap`'s a lot in this module's structures. This is because later phases will
//! want to have cheap access to the different components of a `Module`.
//!
//! TODO Rename this to core ? I feel it's going to be te main internal representation of the language.
use super::Interface;
use super::PhaseError;
use super::SpanLabel;
use super::resolve::CORE_PACKAGE;
use super::scalars;
use super::{ModuleName, PackageName};
use crate::typer::Spellings;
use crate::utils::{collect_accumulate, collect_partial};
use log::{debug, trace};
use petgraph::Direction;
use petgraph::graph::{DiGraph, NodeIndex};
use std::cmp::Reverse;
use std::collections::BinaryHeap;
use std::collections::{BTreeMap, HashMap, HashSet};
use zelkova_syntax::parser;

mod aliases;
mod boundary;
pub use boundary::Uncrossable;
use boundary::{Form, Held, held, imported_holder};
mod clashes;
mod classes;
pub use classes::{
    Class, ClassSignature, Constraint, DeclarationSite, Derivation, DerivationBindings,
    DerivationRole, HeadName, Instance, InstanceHead, InstanceName, InstanceSignature, Member,
    PublishedInstance,
};
mod derivation;
pub use derivation::DerivationImports;
pub use derivation::{
    DerivationSignatureProblem, DerivedContextGap, DerivedPart, DerivedRequirement,
    DerivedShapeProblem,
};
mod environment;
/// Part of [`Error::AmbiguousVariables`] and [`Error::AmbiguousVariants`]'s public
/// shape, so it is re-exported alongside the error rather than left behind a
/// private module.
pub use environment::ImportOrigin;
/// Part of [`Error::AmbiguousOperatorPrecedence`]'s public shape, so it is
/// re-exported alongside the error rather than left behind a private module.
pub use environment::InfixDeclaration;
pub use environment::PrefixMiss;
use environment::{
    DeclaredValue, EnvError, Environment, InfixEntry, InfixFunction, Provided, RootEnvironment,
    ValueType, new_environment, suggest_name, unimported_prefix,
};

mod unused_imports;
pub use unused_imports::Warning;

// Some elements which are common to both AST
use crate::name::{Name, QualName};
use crate::source::files::SourceFileId;
pub use aliases::TypeAlias;
pub use parser::Associativity;
use zelkova_syntax::position::{DeclarationSpans, NodeSpan};
use zelkova_syntax::tuple::Tuple;

// begin AST

/// A resolved module
#[derive(Debug)]
pub struct Module {
    pub name: ModuleName,
    pub exports: Exports,
    /// Where the header's `exposing (...)` was written — `parser::Module::exposing_span`,
    /// carried through. A diagnostic about what the module exposes as a whole points here.
    pub exposing_span: NodeSpan,
    /// Operator name to infix details
    pub infixes: HashMap<Name, Infix>,
    pub types: HashMap<Name, UnionType>,
    /// Every `type alias` declaration that canonicalized, by name. Nothing after
    /// canonicalization reads one but [`to_interface`](Self::to_interface): every use has
    /// been replaced by the type it names.
    pub aliases: HashMap<Name, TypeAlias>,
    /// Every `class` declaration that canonicalized, by name. A member is not in
    /// [`values`](Self::values): it has a signature and no body, and the class carries it.
    pub classes: HashMap<Name, Class>,
    /// The signature of every class of another module this module's imports brought one
    /// for: each class they expose, and each superclass they carry
    /// ([`Interface::superclasses`]). [`to_interface`](Self::to_interface) reads it for
    /// the superclasses of the module's own classes that other modules declare.
    pub imported_classes: HashMap<QualName, ClassSignature>,
    /// What each class's derivations name of other modules, by the class's name.
    /// [`to_interface`](Self::to_interface) publishes it for the classes the header
    /// exposes.
    pub derivation_imports: HashMap<Name, DerivationImports>,
    /// Every `instance` declaration that passed every check, in source order.
    pub instances: Vec<Instance>,
    /// Every instance this module's imports brought into scope, each once.
    /// [`to_interface`](Self::to_interface) publishes them beside the module's own, which
    /// is what carries an instance to every module that can reach its declaring one.
    pub imported_instances: Vec<PublishedInstance>,
    /// Every union this module's imports know to hold a type that may not cross into a
    /// companion, by its declaration's name. [`to_interface`](Self::to_interface)
    /// publishes them beside the module's own.
    pub imported_uncrossable_unions: HashMap<QualName, Uncrossable>,
    /// Every class this module's imports know to be derivable, by its declaration's name,
    /// with its direct superclasses. [`to_interface`](Self::to_interface) publishes them
    /// beside the module's own.
    pub imported_derivable_classes: HashMap<QualName, Vec<QualName>>,
    /// How this module writes each constructor in scope, by the union that declares it and
    /// the constructor's own name; a constructor no name of the module reaches has no
    /// entry. Read by `exhaustiveness::check` to name a missing constructor.
    pub constructor_spellings: HashMap<(QualName, Name), Name>,
    pub values: HashMap<Name, Value>,
    /// The value declarations that were written and have no canonical form, sorted by name.
    ///
    /// A declaration is here when its annotation or its body did not canonicalize, or, in
    /// a facade, when its signature was rejected by the per-declaration checks; an error
    /// beside the module says which. It is also here when a declaration chunk that failed
    /// to parse names it ([`parser::Module::failed`]), whatever else of it parsed; the
    /// syntax error says why, and only its annotation, when one parsed, is checked. The
    /// checks that run on the whole signature list before those (`FacadeConstrained` and
    /// a facade's malformed context, `UnsafeOutsideFacade`) report an error and leave the
    /// declaration where the per-declaration checks put it. Outside a facade, a context
    /// is part of its annotation, and a declaration whose context does not resolve is
    /// here with no type.
    /// Every other value declaration is in [`values`](Self::values), and no name is in
    /// both. What survives of one is its annotation, when that canonicalized:
    /// [`to_interface`](Self::to_interface) exposes it and the typer declares it, so a
    /// caller of a broken declaration is checked against the type it was written with.
    pub broken: Vec<Broken>,
    /// True when this module is a `module foreign` facade.
    /// Such modules have synthetic placeholder bodies and must not be type-checked.
    pub binding_foreign: bool,
    /// Whether a name could be missing from this module for a reason already reported.
    ///
    /// Set when the module's scope ended incomplete: an import did not resolve, an
    /// import resolved to an [`Interface`] whose own
    /// [`incomplete`](Interface::incomplete) is set, a `type`, `infix`, `class` or
    /// `instance` declaration failed, or a declaration chunk that names nothing failed to
    /// parse. Also set when a
    /// value declaration was written with an annotation that did not canonicalize, or is
    /// named by a chunk that failed to parse and has no type, since its annotation may be
    /// that chunk: those are the two ways a name goes missing from
    /// [`to_interface`](Self::to_interface) while the module's own scope is whole.
    /// [`to_interface`](Self::to_interface) copies it to [`Interface::incomplete`].
    pub incomplete: bool,
    /// What canonicalization found worth telling the user that is no error, in source
    /// order. The module is as sound with one as without. Always empty beside an error of
    /// canonicalization, since a name that did not resolve may be the use a warning would
    /// say is missing; an error of a later phase leaves it alone.
    ///
    /// On the module, and not beside the errors in [`Canonicalized`], so that a list of
    /// errors is never one that may hold something else.
    pub warnings: Vec<Warning>,
}

/// A value declaration canonicalization rejected, recorded in [`Module::broken`].
#[derive(Debug, Clone, PartialEq)]
pub struct Broken {
    pub name: Name,
    /// Where what parsed of the declaration was written: [`parser::Function::spans`], the
    /// annotations and the bindings that parsed. They can stand apart, which is one of the
    /// ways a declaration is broken, and then this holds several spans; none of them covers
    /// another declaration. Empty when nothing of it parsed, because only
    /// [`failed_chunks`](Self::failed_chunks) declare it.
    pub spans: DeclarationSpans,
    /// Where each chunk that failed to parse and would have declared this name was
    /// written, in source order, each on its own. Empty when none did: the declaration
    /// is broken for an error of its own.
    pub failed_chunks: Vec<NodeSpan>,
    /// The type of the declaration's annotation, when it has one and both that type and
    /// its context canonicalized; `None` when either failed.
    pub tpe: Option<Type>,
    /// The constraints written in front of that annotation's `=>`, each resolved, in
    /// the order written; empty when `tpe` is `None`. Beside the type and not inside
    /// it, as on [`Value::TypedValue`].
    pub context: Vec<Constraint>,
    /// Where that annotation was written; `NodeSpan::none()` when `tpe` is `None`.
    pub annotation_span: NodeSpan,
}

impl Broken {
    /// `function`, recorded as broken, with `annotation` as its annotation's type and
    /// context when those canonicalized.
    fn of(function: &parser::Function, annotation: Option<(Type, Vec<Constraint>)>) -> Broken {
        let (tpe, context, annotation_span) = match annotation {
            Some((tpe, context)) => (Some(tpe), context, function.annotation_span),
            None => (None, Vec::new(), NodeSpan::none()),
        };

        Broken {
            name: function.name.clone(),
            spans: function.spans.clone(),
            failed_chunks: Vec::new(),
            tpe,
            context,
            annotation_span,
        }
    }
}

/// What an [`Interface`] publishes of a value: where it was declared, its type, the
/// constraints its annotation wrote in front of that type, and how many parameters it is
/// emitted with.
///
/// One struct rather than a map per field, so an entry cannot have a type and lack the
/// context or the arity it was written with: an importer's call to a constrained function
/// is checked against this entry, and an empty [`context`](Self::context) here means the
/// function is unconstrained. A value an interface publishes always has an
/// [`arity`](Self::arity); there is no second map for one to be missing from.
#[derive(Debug, Clone, PartialEq)]
pub struct ValueSignature {
    /// Where the declaration was written, so a diagnostic about a name found in an
    /// interface can point at the declaration, not just name it: [`Value::span`], or the
    /// first of [`Broken::spans`] for one its module recorded as broken.
    pub span: NodeSpan,
    /// The annotation's resolved constraints, in the order written.
    pub context: Vec<Constraint>,
    pub tpe: Type,
    /// How many parameters the value is emitted with: [`Module::emitted_arity`].
    ///
    /// An importer reads it for the same reason the module declaring the value reads its
    /// own declarations' arities: a call supplying that many arguments is a direct call,
    /// and a partial application, or a use as a value of one taking two or more, goes
    /// through the runtime's `$curry`
    /// ([`DEC-18` decision
    /// 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#3--a-function-emits-as-a-plain-n-ary-function-and-currying-is-a-runtime-helper)).
    /// The typer's translation is where it is read, into
    /// [`ir::ReferenceKind::Foreign`](crate::ir::ReferenceKind::Foreign).
    ///
    /// What this makes impossible is an entry with *no* arity, not one with a wrong
    /// one: the field is public, [`unconstrained`](ValueSignature::unconstrained) takes
    /// any count, and nothing checks the count against the type's arrows. A value its
    /// module recorded in [`Module::broken`] has no parameters to count and is published
    /// with 0, and a hand-built interface in a test writes 0 whatever the type, so its
    /// calls read as partial. Neither is emitted: a build holding a broken value has
    /// failed and writes nothing, so no call site acts on the number today.
    pub arity: usize,
}

impl ValueSignature {
    /// The signature of a value declared at `span` with the type `tpe`, no constraint,
    /// and `arity` parameters.
    pub fn unconstrained(span: NodeSpan, tpe: Type, arity: usize) -> ValueSignature {
        ValueSignature {
            span,
            context: Vec::new(),
            tpe,
            arity,
        }
    }
}

/// What [`canonicalize_recovering`] built of a module, beside every error it reported.
#[derive(Debug)]
pub struct Canonicalized {
    /// The module, holding every declaration that canonicalized. A value declaration
    /// that did not is in [`Module::broken`]; a `type`, `infix`, `class` or `instance`
    /// declaration that did not is in neither.
    pub module: Module,
    /// Every error canonicalization reported. Empty exactly when [`canonicalize`] would
    /// answer `Ok` with [`module`](Self::module).
    ///
    /// An error is left out of it only when another stands behind it: a not-found error
    /// raised in an [incomplete](Module::incomplete) scope restates the failure that made
    /// the scope incomplete (`without_restated`), and nothing about a declaration a chunk
    /// that failed to parse names is said beyond its annotation's own errors, since the
    /// syntax error stands for it. A declaration that every error was left out of is
    /// either still absent from the module, because the error broke it, or present holding
    /// a hole for a name that did not resolve ([`Value::holds_hole`]). So empty here does
    /// not mean [`Module::broken`] is empty, that [`Module::incomplete`] is false, nor that
    /// no value holds a hole.
    pub errors: Vec<Error>,
}

impl Module {
    /// Build the trimmed-down view of this module other modules import against.
    ///
    /// `file` is the [`SourceFileId`] this module was read from, which is what lets
    /// a later module's diagnostic point back into *this* module's source — see
    /// [`Interface::file`](super::Interface::file). It is a parameter rather than
    /// something this method could work out because a `canonical::Module` does not
    /// know it: only driver code does, and the sole caller
    /// (`dependencies::ModuleWalker::check_in_order`) is driver code that has the
    /// map from module name to file in hand. A caller with nothing to give — every
    /// test that hand-builds an interface — passes `None`, and
    /// [`Interface::source_span`](super::Interface::source_span) then declines to
    /// build a cross-module label rather than building one at the wrong place.
    ///
    /// # What the `exposing (...)` header removes here
    ///
    /// This is the only place a module's own [`Exports`] is read, and reading it
    /// here is what makes a declaration left out of the header private (`BUG-9`).
    /// `self.values`, `self.types` and `self.infixes` stay complete — the typer,
    /// exhaustiveness and every later phase run against the whole
    /// [`Module`](Self), because a private declaration is still callable from
    /// inside the module that wrote it. Only this external view is trimmed, and
    /// only by three rules:
    ///
    /// - a value reaches the interface when the header exposes its name as
    ///   [`ExportType::Value`], on top of the requirement that it carry a type
    ///   annotation (`Value::TypedValue`). `do_exports` reports an exposed,
    ///   unannotated declaration (`SPEC-5`), and the declaration is left out
    ///   here. A [`Broken`] declaration the header exposes reaches the
    ///   interface the same way when its annotation canonicalized, with that
    ///   annotation as its type, so an importer is checked against it;
    /// - an infix reaches it when the header exposes the operator;
    /// - a union type reaches it when the header names it either way, but a
    ///   `Size` entry ([`ExportType::UnionPrivate`]) hands over the declaration
    ///   with its `variants` emptied, and records its name in
    ///   [`Interface::opaque_unions`]. That is the opaque type: importers still
    ///   get the name and its type variables — [`Interface::unions`] is where
    ///   `process_import`'s `Privacy::Private` arm reads the arity from — and no
    ///   constructor to build or match one with. The whole declaration is kept
    ///   apart in [`Interface::opaque_declarations`], which name resolution never
    ///   reads and the phases after canonicalization do
    ///   ([`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md)).
    ///
    /// A type alias reaches it when the header names it ([`ExportType::Alias`]), with the
    /// type it names, which may be one the header does not expose.
    ///
    /// A class reaches it, with every member and the derivations it carries, when the
    /// header names it ([`ExportType::Class`]). The signature of each value those
    /// derivations name and the header does not expose goes with it, in
    /// [`Interface::derivation_values`]; so does each unexposed class whose member they
    /// name, in [`Interface::derivation_classes`], and, when the class carries a
    /// derivation, every union the header leaves out, in
    /// [`Interface::opaque_declarations`]. No importer can name any of them
    /// ([Type classes](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-a-derivation-may-name)).
    ///
    /// What those derivations name of other modules, and the classes a module checking
    /// them has to know, go into [`Interface::derivation_imports`], so that a module which
    /// cannot import a declaring one still checks them.
    ///
    /// The signature of every superclass, transitively, of the classes it exposes goes
    /// into [`Interface::superclasses`], another module's included.
    ///
    /// [`Exports::Everything`] — a `exposing (..)` header — exposes every
    /// declaration with every constructor, so nothing is dropped in that case.
    ///
    /// # What the header does not remove
    ///
    /// Every instance reaches the interface: the module's own, and every one its imports
    /// brought into scope ([`imported_instances`](Self::imported_instances)). An instance
    /// has no name for a header to list, and it has to be in scope in every module that
    /// can reach the module declaring it, through however many imports, so each module
    /// passes on what it received
    /// ([Type classes](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#declaring-an-instance)).
    ///
    /// Every union that may not cross into a companion reaches it too, the module's own
    /// and its imports' alike ([`Interface::uncrossable_unions`]): an exposed type can hold
    /// one the header leaves out.
    ///
    /// So does the name of every derivable class and of its superclasses, the module's own
    /// and its imports' alike ([`Interface::derivable_classes`]): an exposed value or an
    /// instance can require a class the importer has no other account of.
    ///
    /// An exposed infix whose backing function is not itself separately exposed
    /// — `infix left 6 (+) = add` with `(+)` in the header and `add` not, which
    /// is every operator `std/core` declares — still needs `add`'s type
    /// reachable, or an importer that brings `(+)` into scope has no type to
    /// give a use of it. [`Interface::infix_functions`] carries exactly that,
    /// kept out of `values` itself so `add` stays unreachable under its own
    /// name. `add` has to carry an annotation for that, which `do_exports` holds an
    /// exposed operator to as it holds an exposed value, so an operator over an
    /// annotated function of this module finds that signature here. An operator over a
    /// function whose annotation did not canonicalize publishes none (that
    /// declaration's own error is the one reported), and neither does one over a class
    /// member, which an importer finds through [`Interface::classes`] when the header
    /// exposes the class.
    pub fn to_interface(&self, file: Option<SourceFileId>) -> super::Interface {
        let values: HashMap<Name, ValueSignature> = self
            .values
            .keys()
            .chain(self.broken.iter().map(|broken| &broken.name))
            .filter(|name| self.exports.exposes(name, &ExportType::Value))
            // An exposed, unannotated declaration is an error `do_exports` has reported
            // (`SPEC-5`, `BUG-14`); it has no type to publish, and neither has a broken
            // one whose annotation did not canonicalize.
            .filter_map(|name| self.declared_signature(name))
            .collect();

        let mut opaque_unions = HashSet::new();
        let mut opaque_declarations = HashMap::new();
        let unions: HashMap<Name, UnionType> = self
            .types
            .iter()
            .filter_map(|(name, union)| match self.exports.union_visibility(name) {
                UnionVisibility::Hidden => None,
                UnionVisibility::Transparent => Some((name.clone(), union.clone())),
                UnionVisibility::Opaque => {
                    opaque_unions.insert(name.clone());
                    opaque_declarations.insert(name.clone(), union.clone());
                    Some((
                        name.clone(),
                        UnionType {
                            variables: union.variables.clone(),
                            variants: Vec::new(),
                            span: union.span,
                        },
                    ))
                }
            })
            .collect();

        let aliases = self
            .aliases
            .iter()
            .filter(|(name, _)| self.exports.exposes(name, &ExportType::Alias))
            .map(|(name, alias)| (name.clone(), alias.clone()))
            .collect();

        let infixes: HashMap<Name, Infix> = self
            .infixes
            .iter()
            .filter(|(name, _)| self.exports.exposes(name, &ExportType::Infix))
            .map(|(name, infix)| (name.clone(), infix.clone()))
            .collect();

        // See `Interface::infix_functions`'s doc comment: only a backing function
        // *not* already reaching `values` on its own needs a supplementary entry
        // here — one that is already exposed by name is inserted twice
        // otherwise, which `insert_foreign_value` reads as the same value
        // imported from two places.
        let infix_functions: HashMap<Name, ValueSignature> = infixes
            .values()
            .filter(|infix| !values.contains_key(&infix.function_name))
            .filter_map(|infix| self.declared_signature(&infix.function_name))
            .collect();

        let classes: HashMap<Name, ClassSignature> = self
            .classes
            .iter()
            .filter(|(name, _)| self.exports.exposes(name, &ExportType::Class))
            .map(|(name, class)| (name.clone(), class.signature.clone()))
            .collect();

        let superclasses = derivation::superclass_closure(
            classes
                .values()
                .flat_map(|class| &class.superclasses)
                .map(|superclass| &superclass.class),
            // A class of this module is in `classes` here; any other is an import's.
            |name| {
                if classes::declaring_module(name) == self.name {
                    self.classes
                        .get(&name.unqualified_name())
                        .map(|class| &class.signature)
                } else {
                    self.imported_classes.get(name)
                }
            },
        );

        // What a derived instance in another module computes with and the header leaves
        // out: see `Interface::derivation_values`, `Interface::derivation_classes` and
        // `Interface::opaque_declarations`.
        let named: HashSet<Name> = classes
            .values()
            .flat_map(derivation::named_values)
            .map(|(name, _)| name)
            .collect();
        let derivation_values: HashMap<Name, ValueSignature> = named
            .iter()
            .filter(|name| !values.contains_key(name))
            .filter_map(|name| self.declared_signature(name))
            .collect();
        let derivation_classes = self
            .classes
            .iter()
            .filter(|(name, class)| {
                !classes.contains_key(name)
                    && class
                        .signature
                        .members
                        .iter()
                        .any(|member| named.contains(&member.name))
            })
            .map(|(name, class)| (name.clone(), class.signature.clone()))
            .collect();
        // A derivation can build or match a constructor of any union of the module, so an
        // exposed derivation takes every union the header leaves out along.
        if classes.values().any(|class| !class.derivations.is_empty()) {
            opaque_declarations.extend(
                self.types
                    .iter()
                    .filter(|(name, _)| !unions.contains_key(name))
                    .map(|(name, union)| (name.clone(), union.clone())),
            );
        }

        let mut derivation_imports = DerivationImports::default();
        for (name, imports) in &self.derivation_imports {
            if classes.contains_key(name) {
                derivation_imports.extend(imports);
            }
        }

        let mut derivable_classes = self.imported_derivable_classes.clone();
        derivable_classes.extend(
            self.classes
                .iter()
                .filter(|(_, class)| class.signature.derivable())
                .map(|(name, class)| {
                    let superclasses = class
                        .signature
                        .superclasses
                        .iter()
                        .map(|superclass| superclass.class.clone())
                        .collect();
                    (self.name.qualify_name(name), superclasses)
                }),
        );

        let instances = self
            .instances
            .iter()
            .map(|instance| PublishedInstance {
                signature: instance.signature.clone(),
                source: file.and_then(|file| {
                    instance
                        .signature
                        .span
                        .span()
                        .map(|span| super::SourceSpan { file, span })
                }),
            })
            .chain(self.imported_instances.iter().cloned())
            .collect();

        let mut uncrossable_unions = self.imported_uncrossable_unions.clone();
        uncrossable_unions.extend(boundary::uncrossable_unions(
            &self.name,
            &self.types,
            &self.imported_uncrossable_unions,
        ));

        super::Interface {
            module_name: self.name.clone(),
            values,
            unions,
            opaque_unions,
            opaque_declarations,
            aliases,
            infixes,
            infix_functions,
            derivation_values,
            classes,
            derivation_classes,
            derivation_imports,
            superclasses,
            derivable_classes,
            instances,
            uncrossable_unions,
            file,
            incomplete: self.incomplete,
        }
    }

    /// The annotation this module declares `name` with, context included, and where the
    /// declaration was written: an annotated value's, or a [`Broken`] one's whose
    /// annotation canonicalized.
    fn declared_signature(&self, name: &Name) -> Option<(Name, ValueSignature)> {
        let signature = match self.values.get(name) {
            Some(value @ Value::TypedValue { tpe, context, .. }) => ValueSignature {
                span: value.span(),
                context: context.clone(),
                tpe: tpe.clone(),
                arity: self.emitted_arity(value),
            },
            Some(Value::Value { .. }) => return None,
            None => {
                let broken = self.broken.iter().find(|broken| &broken.name == name)?;
                ValueSignature {
                    span: broken.spans.first(),
                    context: broken.context.clone(),
                    tpe: broken.tpe.clone()?,
                    // No parameters to count: see `ValueSignature::arity`.
                    arity: 0,
                }
            }
        };

        Some((name.clone(), signature))
    }

    /// How many parameters `value`, one of this module's declarations, is emitted with:
    /// the count a call has to supply to be a direct call.
    ///
    /// For a declaration with a body that is [`Value::arity`], the parameters it was
    /// written with. A `module foreign` facade's declaration is a signature with no
    /// parameters to count, and its forwarding function takes one parameter per arrow in
    /// the signature ([`Type::arrow_count`]), the [plain parameter
    /// list](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-javascript-companion) its companion's
    /// export takes.
    ///
    /// [`to_interface`](Self::to_interface) publishes it as each exported value's
    /// [`ValueSignature::arity`], so that an importer's call site is saturated at the
    /// same count this module's own call sites are.
    pub fn emitted_arity(&self, value: &Value) -> usize {
        match value {
            Value::TypedValue { tpe, .. } if self.binding_foreign => tpe.arrow_count(),
            value => value.arity(),
        }
    }
}

#[derive(Debug, PartialEq)]
pub enum Exports {
    Everything,
    /// Non qualified name to its export type
    Specifics(HashMap<Name, ExportType>),
}

impl Exports {
    /// Whether the `exposing (...)` header exposes `name` *as* `kind`.
    ///
    /// The kind is part of the question rather than a detail of the answer
    /// because the three namespaces a module exports into are separate: a
    /// header naming `map` exposes the value `map`, and says nothing about an
    /// operator or a type that happened to share the spelling. Union types ask
    /// [`union_visibility`](Self::union_visibility) instead, which has a third
    /// answer for the opaque case.
    pub(crate) fn exposes(&self, name: &Name, kind: &ExportType) -> bool {
        match self {
            Exports::Everything => true,
            Exports::Specifics(specifics) => specifics.get(name) == Some(kind),
        }
    }

    /// How far a union type declared in this module crosses the module boundary.
    fn union_visibility(&self, name: &Name) -> UnionVisibility {
        match self {
            Exports::Everything => UnionVisibility::Transparent,
            Exports::Specifics(specifics) => match specifics.get(name) {
                Some(ExportType::UnionPublic) => UnionVisibility::Transparent,
                Some(ExportType::UnionPrivate) => UnionVisibility::Opaque,
                Some(ExportType::Value)
                | Some(ExportType::Infix)
                | Some(ExportType::Class)
                | Some(ExportType::Alias)
                | None => UnionVisibility::Hidden,
            },
        }
    }
}

/// The three answers [`Exports::union_visibility`] can give for one of the
/// module's own union types, in the order a reader of an `exposing (...)` list
/// meets them: no entry at all, a bare `Size` entry, a `Size(..)` entry.
#[derive(Debug)]
enum UnionVisibility {
    /// Not in the header: other modules cannot name the type at all.
    Hidden,
    /// `Size` — the type's name and arity cross the boundary, its constructors
    /// do not.
    Opaque,
    /// `Size(..)` — the declaration crosses whole, constructors included.
    Transparent,
}

#[derive(Debug, PartialEq)]
pub enum ExportType {
    Value,
    Infix,
    UnionPublic,
    UnionPrivate,
    /// A class, named bare in the header, which exposes it with every member.
    Class,
    /// A type alias, named bare in the header.
    Alias,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Infix {
    pub associativity: Associativity,
    pub precedence: u8,
    pub function_name: Name,
    /// Where the `infix` declaration this came from was written.
    pub span: NodeSpan,
}

#[derive(Debug, Clone, PartialEq)]
pub struct UnionType {
    pub variables: Vec<Name>,
    pub variants: Vec<TypeConstructor>,
    /// Where the `type` declaration this came from was written.
    pub span: NodeSpan,
}

// TODO Once we have most of the pipeline built, revisit the decision of
// having Vec<Type> + Type instead of Type::Arrow(Box<Type>, Box<Type>)
// as it's essentially what a constructor is, a function from parameter
// to the resulting type.
// Later me: well, that's only true at the type level. The value also need
// to tag what variant it represent.
#[derive(Debug, Clone, PartialEq)]
pub struct TypeConstructor {
    /// Constructor name. eg. in `type A = B`, the name is `B`
    pub name: Name,
    /// The types of the parameters
    pub type_parameters: Vec<Type>,
    /// The type's name once constructed, qualified by the package and module that
    /// declared it — `Widget.Size` for a `type Size = …` written in `Widget`.
    ///
    /// Qualified for the same reason [`Type::Type`]'s head is (`AST-4`): a
    /// constructor travels into every module that imports it, and the type it
    /// builds has to stay the declaring module's type there. The `Type` this
    /// field is turned into at a use site — `Expression::from_parser`'s
    /// `TypeConstructor` arm — is built straight out of it, so the two agree by
    /// construction.
    pub tpe: QualName,
}

/// A canonical type.
///
/// # Why there is no span on this type, or on [`TypeConstructor`]
///
/// Every other canonical node this module builds carries a [`NodeSpan`] taken from
/// the parser node it came from. A `Type` deliberately does not.
///
/// The reason `ERR-3` recorded is that a `Type` does not always come from the module
/// being canonicalized: `Type::from_parser_type` resolves a name through the
/// `Environment`, which clones types straight out of the [`Interface`]s of the
/// modules this one imports, so the `Type` handed back may well have been *written
/// in a different file* — and a bare span on it would be read as a position in the
/// importing module's source. `ERR-5` settled that half: a [`SpanLabel`] can now
/// carry a file of its own, so "written in another file" is no longer the obstacle.
///
/// The other half is unfinished work, not an impossibility. `parser::Type` carries a
/// [`NodeSpan`] per node like every other parser node, and `Type::from_parser_type`
/// is the recursive walk over it — `tpe.span` is in hand at every level, and each
/// branch of an `Arrow` arrives as its own spanned `parser::Type`. Those spans are
/// discarded here by choice. Keeping them means a span field on every canonical
/// `Type` node, plus a decision about what a `Type` cloned out of an `Environment`
/// should then report — where it was written, or where it was used. Nobody has
/// written that.
///
/// What exists instead is coarser and enough for the diagnostics that exist: the
/// *declaration* a `Type` is the type of — [`Value`]'s own `span`, [`UnionType`]'s,
/// [`Infix`]'s — is what a diagnostic wants to underline ("defined here"), not a
/// position inside the type expression itself. [`Interface::values`] pairs each
/// value's `Type` with that declaration's [`NodeSpan`], and
/// [`Interface::source_span`] pairs it with the file, once [`Interface::file`] is
/// set. A type error still points at the whole declaration that failed rather than
/// the sub-expression that disagrees, which is `ERR-4`, a separate limit in the
/// typer's own `Term`/`Constraint` translation.
#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    Variable(Name),
    /// A named type applied to its arguments, the name being the [`QualName`] of
    /// the declaration it resolved to.
    ///
    /// The module is part of the identity of the type, not decoration on it: a
    /// `type Size` in `Widget` and a `type Size` in `Gadget` are two types, and
    /// two values of them are interchangeable nowhere. Carrying only the
    /// spelling made them one value here, which is what `AST-4` closed. The
    /// package is part of it for the same reason: a local `Size` and a wrapped
    /// dependency's, reached as `AcmeWidgets.Size`, both declare `Size.Size`.
    ///
    /// The name is the *declaration's*, never the spelling that reached it.
    /// `import Widget as W` followed by `W.Size` records `Widget.Size`, the same
    /// rule [name resolution](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html) states for
    /// values: an alias names a route to a declaration and not a second
    /// declaration. A dependency's namespace is a route too.
    Type(QualName, Vec<Type>),
    /// A [record type](https://francois.monniot.eu/zelkova-lang/spec/records.html#the-type): each label, and the type
    /// of the field it names.
    ///
    /// A map rather than the list the source wrote, because [a record type is a set
    /// of fields](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-record-type-is-a-set-of-fields): `{ a :
    /// Int, b : Char }` and `{ b : Char, a : Int }` are one type, and are one value
    /// here. The map is ordered by label ([`Name`]'s `Ord`), so walking it is the
    /// label order two spellings of a type agree on. A label appears once:
    /// `Type::from_parser_type` reports a repeated one as [`Error::RepeatedLabel`]
    /// and builds no `Record`.
    Record(BTreeMap<Name, Type>),
    Arrow(Box<Type>, Box<Type>),
    /// A tuple type. Zelkova keeps Elm's restriction of two or three elements,
    /// which [`Tuple`] carries in its shape.
    Tuple(Tuple<Type>),
    /// [The unit type](https://francois.monniot.eu/zelkova-lang/spec/types.html#the-unit-type), `()`.
    ///
    /// A form of its own rather than a [`Type::Type`] naming a declaration: `()` is
    /// syntax, declared nowhere and resolved through no environment, so no module can
    /// declare a type that shares its spelling and there is no name for a lookup to
    /// find. Contrast the [`scalars`], which are declared in `std/core` and known by
    /// the qualified name of that declaration.
    Unit,
}

impl Type {
    /// The one conversion in this module that reads a span and produces none.
    ///
    /// `parser::Type` carries a [`NodeSpan`] like every other parser node, and it is
    /// dropped here on purpose — see this type's documentation for why a canonical
    /// `Type` holds no span at all, and what `ERR-5` built instead.
    fn from_parser_type(env: &dyn Environment, tpe: &parser::Type) -> Result<Type, Error> {
        match &tpe.kind {
            parser::TypeKind::Unqualified(name, vars) => {
                let args = vars
                    .iter()
                    .map(|t| Type::from_parser_type(env, t))
                    .collect::<Result<Vec<_>, Error>>()?;

                match env.find_type(name) {
                    // Two imports expose this spelling, so there is no one type to
                    // build: the name is reported with each of them, and the arguments
                    // are not compared with an arity none of them is singled out for.
                    Some(ambiguous @ Provided::Many(_)) => Err(Error::AmbiguousTypes(
                        name.clone(),
                        ambiguous.candidates(),
                        tpe.span,
                    )),
                    // `name` resolves to a declared type: `args` is what was
                    // written after it, and has to match the declaration's own
                    // arity (`BUG-17`) — nothing else here re-derives that check.
                    // The head is the *declaration's* qualified name, not the one
                    // written: `Lib.Option`, `Option` and an alias' `L.Option` are
                    // three spellings of one entry, and every one of them records
                    // the module that declared it.
                    Some(Provided::Own(declared) | Provided::One(declared, _))
                        if declared.arity() == args.len() =>
                    {
                        // An alias is replaced by the type it names, which is all any
                        // later phase sees of it.
                        Ok(match &declared.alias {
                            Some(body) => aliases::expand(body, &declared.variables, &args),
                            None => Type::Type(declared.name.clone(), args),
                        })
                    }
                    Some(Provided::Own(declared) | Provided::One(declared, _)) => {
                        Err(Error::TypeArityMismatch(
                            name.clone(),
                            declared.arity(),
                            args.len(),
                            tpe.span,
                        ))
                    }
                    // `name` resolves to nothing, so there is no type here to
                    // build one out of. The name is reported as written, dotted
                    // prefix and all: a written `W.Thing` says which *route* was
                    // written and not which module declared anything — under
                    // `import Widget as W` that half is an alias — so there is no
                    // module to attribute it to, and quoting the spelling back is
                    // what lets the reader find it in their own source.
                    //
                    // A qualified `name` whose prefix qualifies no import is reported
                    // as a problem with the prefix (`ModuleNotImported`, whose
                    // `PrefixMiss` says whether an `import` is missing, the module is
                    // this one, or an alias hides the name), not as a missing type
                    // (`ERR-26`); the type environment is keyed by the spelling as
                    // written, so the lookup above cannot tell the two apart.
                    //
                    // Otherwise the suggestion is drawn from every type name in
                    // scope, and `suggest_name` keeps a qualified `name` to
                    // candidates of the same prefix (`ERR-15`).
                    None => Err(match unimported_prefix(name, env) {
                        Some((module, miss)) => Error::ModuleNotImported(module, tpe.span, miss),
                        None => Error::TypeNotFound(
                            name.clone(),
                            tpe.span,
                            suggest_name(name, env.type_names().into_iter()),
                        ),
                    }),
                }
            }
            parser::TypeKind::Arrow(t1, t2) => Ok(Type::Arrow(
                Box::new(Type::from_parser_type(env, t1)?),
                Box::new(Type::from_parser_type(env, t2)?),
            )),
            parser::TypeKind::Variable(n) => Ok(Type::Variable(n.clone())),
            parser::TypeKind::Tuple(tuple) => Ok(Type::Tuple(
                tuple.try_map(|t| Type::from_parser_type(env, t))?,
            )),
            parser::TypeKind::Unit => Ok(Type::Unit),
            parser::TypeKind::Record(fields) => {
                repeated_labels(fields, RecordForm::Type)?;

                let fields = fields
                    .iter()
                    .map(|field| {
                        Ok((
                            field.label.clone(),
                            Type::from_parser_type(env, &field.value)?,
                        ))
                    })
                    .collect::<Result<BTreeMap<_, _>, Error>>()?;

                Ok(Type::Record(fields))
            }
        }
    }

    /// How many arguments a value of this type takes before its result is not a
    /// function: the length of its arrow spine. `Int -> Int -> Bool` is 2, `Int` is 0.
    pub fn arrow_count(&self) -> usize {
        match self {
            Type::Arrow(_, result) => 1 + result.arrow_count(),
            _ => 0,
        }
    }

    // TODO Write some tests
    fn to_linear_types(tpe: &Type) -> Vec<Type> {
        match tpe {
            Type::Arrow(a, b) => {
                let mut next = Type::to_linear_types(b);

                next.insert(0, *a.clone());

                next
            }
            _ => vec![tpe.clone()],
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    Value {
        name: Name,
        patterns: Vec<Pattern>,
        body: Expression,
        /// Where the declaration was written, annotation and body together.
        spans: DeclarationSpans,
    },
    TypedValue {
        name: Name,
        patterns: Vec<(Pattern, Type)>,
        body: Expression,
        tpe: Type,
        /// The constraints the annotation wrote in front of `=>`, each resolved to its
        /// class, in the order written; empty for an annotation with no `=>`.
        ///
        /// A field beside `tpe` and not a case of [`Type`],
        /// which keeps a context out of every match over a type. Nothing needs one
        /// *inside* a type: a constraint stands only at the front of an annotation, and
        /// a [member signature carries
        /// none](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#declaring-a-class). Always empty in a
        /// facade, whose context is [`Error::FacadeConstrained`] and is not resolved.
        context: Vec<Constraint>,
        /// True when the annotation was written `unsafe name : Type`.
        ///
        /// The word is only meaningful on a facade signature, where it declares a
        /// plain function in place of the effect a facade declares by default —
        /// see [Foreign interoperability](https://francois.monniot.eu/zelkova-lang/spec/interop.html). Only a
        /// module whose `binding_foreign` is set can carry it: [`canonicalize`]
        /// reports [`Error::UnsafeOutsideFacade`] for one written anywhere else,
        /// so this is `false` on every value of an ordinary module.
        marked_unsafe: bool,
        /// Where the declaration was written, annotation and body together.
        spans: DeclarationSpans,
        /// Where the `name : Type` annotation alone was written.
        ///
        /// [`Type`] itself carries no span — it may have been cloned out of another
        /// module's `Interface` — so this is the only thing that can answer "where
        /// was the expected type declared". A type error uses it for the secondary
        /// label that says the annotation is what the body is being held to.
        annotation_span: NodeSpan,
    },
}

impl Value {
    /// The one place a diagnostic about this declaration points at, whichever variant it
    /// is: the first of its [`spans`](Self::spans) that holds a binding, with the annotation
    /// when that stands with it.
    ///
    /// The typer falls back to this when a type error has no finer position of its
    /// own — see `typer::Error::labels`.
    pub fn span(&self) -> NodeSpan {
        match self {
            Value::Value { spans, .. } => spans.first(),
            Value::TypedValue {
                spans,
                annotation_span,
                ..
            } => spans.first_with_binding(*annotation_span),
        }
    }

    /// Everywhere this declaration was written, whichever variant it is. That is one span
    /// but for a declaration with a chunk that failed to parse between two of its clauses.
    pub fn spans(&self) -> &DeclarationSpans {
        match self {
            Value::Value { spans, .. } | Value::TypedValue { spans, .. } => spans,
        }
    }

    /// How many parameters this declaration was written with.
    ///
    /// This is the count of patterns on the left of the `=`, and deliberately not the
    /// number of arrows in the declaration's type: `f : Int -> Int -> Int` written `f a =
    /// add a` has arity 1, and returns a function for the second argument.
    ///
    /// The rule lives here rather than at any of its readers because they feed fields a
    /// backend reads together, from different phases. `typer`'s `Translation` uses it as
    /// the callee's arity at every call site naming this declaration, which is what
    /// decides [`ir::Saturation`](crate::ir::Saturation); `ir::build` uses it as
    /// [`ir::Declaration::arity`](crate::ir::Declaration::arity), the count a
    /// direct call has to supply; and [`Module::to_interface`] publishes it, through
    /// [`Module::emitted_arity`], as [`ValueSignature::arity`] for a module that imports
    /// the declaration. Copies that drifted apart would mark a call site saturated at a
    /// count the emitted function does not take. A facade signature has no patterns to
    /// count, and [`Module::emitted_arity`] reads its arrows instead.
    pub fn arity(&self) -> usize {
        // Two arms rather than an or-pattern: a `TypedValue`'s patterns each carry the
        // type the annotation gave them, so the two fields are different types.
        match self {
            Value::Value { patterns, .. } => patterns.len(),
            Value::TypedValue { patterns, .. } => patterns.len(),
        }
    }

    /// Whether the declaration's parameters or body hold a hole, an
    /// [`ExpressionKind::Hole`] or a [`PatternKind::Hole`] — a name that did not resolve, or
    /// a constructor pattern that cannot be read as one.
    ///
    /// A hole is made only where the error for it was raised, and that error is either
    /// reported or dropped in an [incomplete](Module::incomplete) scope, where the failure
    /// that made the scope incomplete stands in its place
    /// ([`DEC-23` decision 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)). So a declaration for which this
    /// is true always has an error standing behind it, which is what
    /// [`ir::Unchecked::reported`](crate::ir::Unchecked::reported) asks of an entry.
    /// A facade signature has no body, and the body of a `TypedValue` is read the same way
    /// a `Value`'s is.
    pub fn holds_hole(&self) -> bool {
        match self {
            Value::Value { patterns, body, .. } => {
                patterns.iter().any(pattern_holds_hole) || expression_holds_hole(body)
            }
            Value::TypedValue { patterns, body, .. } => {
                patterns
                    .iter()
                    .any(|(pattern, _)| pattern_holds_hole(pattern))
                    || expression_holds_hole(body)
            }
        }
    }
}

/// Whether `expr` is a hole or holds one in any subexpression or `case` pattern. The
/// walk is [`collect_top_level_refs`]'s, looking for a different kind.
fn expression_holds_hole(expr: &Expression) -> bool {
    match &expr.kind {
        ExpressionKind::Hole => true,
        ExpressionKind::VarTopLevel(_)
        | ExpressionKind::VarLocal(_)
        | ExpressionKind::VarKernel(_)
        | ExpressionKind::VarForeign(_, _, _)
        | ExpressionKind::VarConstructor(_, _)
        | ExpressionKind::Char(_)
        | ExpressionKind::String(_)
        | ExpressionKind::Int(_)
        | ExpressionKind::Float(_)
        | ExpressionKind::Unit
        // A label is not a name, so it never resolves and is never a hole.
        | ExpressionKind::Accessor(_, _) => false,
        ExpressionKind::Access(record, _, _) => expression_holds_hole(record),
        ExpressionKind::Apply(a, b, _) => expression_holds_hole(a) || expression_holds_hole(b),
        ExpressionKind::If(cond, then, els) => {
            expression_holds_hole(cond) || expression_holds_hole(then) || expression_holds_hole(els)
        }
        ExpressionKind::Case(scrutinee, branches) => {
            expression_holds_hole(scrutinee)
                || branches.iter().any(|branch| {
                    pattern_holds_hole(&branch.pattern) || expression_holds_hole(&branch.expression)
                })
        }
        ExpressionKind::Let(bindings, body) => {
            bindings.iter().any(|binding| match binding {
                LetBinding::Value(value) => value.holds_hole(),
                LetBinding::Destructure { pattern, body, .. } => {
                    pattern_holds_hole(pattern) || expression_holds_hole(body)
                }
            }) || expression_holds_hole(body)
        }
        ExpressionKind::Lambda(parameter, body) => {
            pattern_holds_hole(parameter) || expression_holds_hole(body)
        }
        ExpressionKind::Tuple(tuple) => tuple.iter().any(expression_holds_hole),
        ExpressionKind::Record(fields) => fields
            .iter()
            .any(|field| expression_holds_hole(&field.value)),
        ExpressionKind::Update(record, fields) => {
            expression_holds_hole(record)
                || fields
                    .iter()
                    .any(|field| expression_holds_hole(&field.value))
        }
    }
}

/// Whether `pattern` is a hole or holds one in any argument or element.
fn pattern_holds_hole(pattern: &Pattern) -> bool {
    match &pattern.kind {
        PatternKind::Hole(_) => true,
        PatternKind::Constructor { args, .. } => args.iter().any(pattern_holds_hole),
        PatternKind::Tuple(tuple) => tuple.iter().any(pattern_holds_hole),
        PatternKind::Record(fields) => fields
            .iter()
            .any(|field| pattern_holds_hole(&field.pattern)),
        PatternKind::Anything
        | PatternKind::Variable(_)
        | PatternKind::Int(_)
        | PatternKind::Float(_)
        | PatternKind::Char(_)
        | PatternKind::String(_)
        | PatternKind::Unit => false,
    }
}

/// A canonical pattern, and where it was written.
///
/// Same shape as [`parser::Pattern`] — a [`NodeSpan`] beside a kind — and for the
/// same reason: the children stay plain `Pattern`s, so a reader matches `&p.kind`.
#[derive(Debug, Clone, PartialEq)]
pub struct Pattern {
    pub span: NodeSpan,
    pub kind: PatternKind,
}

#[derive(Debug, Clone, PartialEq)]
pub enum PatternKind {
    Anything,
    Variable(Name), // TODO Name or QualName ?
    Int(i64),
    Float(f64),
    Char(char),
    String(String),
    /// A tuple pattern. Zelkova keeps Elm's restriction of two or three
    /// elements, which [`Tuple`] carries in its shape.
    Tuple(Tuple<Pattern>),
    /// The unit pattern, `()`: it matches the one value of the unit type and binds
    /// nothing.
    Unit,

    Constructor {
        ctor: TypeConstructor,
        args: Vec<Pattern>,
    },
    /// A constructor pattern that cannot be read as one — its constructor did not resolve,
    /// or it gives a number of arguments other than the one the constructor was declared
    /// with ([`Error::ConstructorArityMismatch`]), or it is a list pattern in a module that
    /// cannot read `List` ([`Error::ListUnavailable`], [`Error::ListConstructorMissing`]) —
    /// with the patterns written as its arguments. The error saying so has been reported, or dropped in an
    /// [incomplete](Module::incomplete) scope, and the declaration is kept ([`DEC-23`
    /// decision
    /// 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#6--an-unresolved-name-inside-a-sound-body-is-a-typed-hole)).
    ///
    /// The arguments are kept so that the names they bind are still in scope in the
    /// branch or the body the pattern governs, and a use of one there is not reported as a
    /// second missing name.
    Hole(Vec<Pattern>),
    /// A [record pattern](https://francois.monniot.eu/zelkova-lang/spec/records.html#record-patterns), `{ label =
    /// pattern, … }`: the fields it names, each with the pattern its value is matched
    /// against, in the order they were written. The `{ label }` shorthand is not a form
    /// of its own: the grammar desugared it to `label = label`.
    ///
    /// The entries name a **subset** of the record's fields, so this is not the whole
    /// field set a [`Type::Record`] is, and it is not keyed by label the way that one
    /// is. No label appears twice — `Pattern::from_parser` reports a repeated one as
    /// [`Error::RepeatedLabel`] — and what the pattern matches does not depend on the
    /// order of its entries. They are kept as the source wrote them, as a tuple's
    /// elements are, and `ScopedEnvironment::expose_pattern` walks them in that order.
    /// Each entry keeps its label's span, which is where a diagnostic about that field
    /// points.
    ///
    /// Refutable exactly when one of its entries' patterns is (`{ x }` cannot fail,
    /// `{ x = 0 }` can). Nothing here records that, and nothing may read a record
    /// pattern as irrefutable for being a record.
    Record(Vec<PatternField>),
}

/// One entry of a [record pattern](PatternKind::Record): the label it names, where the
/// label alone was written, and the pattern that field's value is matched against.
#[derive(Debug, Clone, PartialEq)]
pub struct PatternField {
    pub label: Name,
    /// Where the label alone was written; the pattern carries its own span. For the
    /// `{ label }` shorthand the two are the same text.
    pub label_span: NodeSpan,
    pub pattern: Pattern,
}

impl Pattern {
    /// A pattern canonicalized from source, keeping the parser node's position.
    pub fn new(span: NodeSpan, kind: PatternKind) -> Pattern {
        Pattern { span, kind }
    }

    /// A pattern with no position — hand-built by a test. See [`NodeSpan`].
    pub fn bare(kind: PatternKind) -> Pattern {
        Pattern {
            span: NodeSpan::none(),
            kind,
        }
    }

    /// The canonical form of `p`, or the first error that kept it from having one.
    ///
    /// A constructor that does not resolve is not such an error: its `VariantNotFound` is
    /// pushed onto `unresolved` and the pattern becomes a [`PatternKind::Hole`] holding its
    /// arguments, canonicalized as a resolved constructor's are. So is a resolved
    /// constructor given the wrong number of arguments, with
    /// [`Error::ConstructorArityMismatch`] pushed instead.
    ///
    /// A bracket pattern and a cons pattern become the constructor patterns they stand for
    /// ([`list_pattern`], [`cons_pattern`]) and no node of their own, so nothing after this
    /// meets a list pattern.
    fn from_parser(
        p: &parser::Pattern,
        env: &dyn Environment,
        unresolved: &mut Vec<Error>,
    ) -> Result<Pattern, Error> {
        let kind = match &p.kind {
            parser::PatternKind::Anything => PatternKind::Anything,
            parser::PatternKind::Variable(name) => PatternKind::Variable(name.clone()),
            parser::PatternKind::Literal(parser::Literal::Int(i)) => PatternKind::Int(*i),
            parser::PatternKind::Literal(parser::Literal::Float(f)) => PatternKind::Float(*f),
            parser::PatternKind::Literal(parser::Literal::Char(c)) => PatternKind::Char(*c),
            parser::PatternKind::Literal(parser::Literal::String(s)) => {
                PatternKind::String(s.clone())
            }
            parser::PatternKind::Tuple(tuple) => {
                PatternKind::Tuple(tuple.try_map(|p| Pattern::from_parser(p, env, unresolved))?)
            }
            parser::PatternKind::Unit => PatternKind::Unit,
            parser::PatternKind::List(elements) => {
                let elements = elements
                    .iter()
                    .map(|element| Pattern::from_parser(element, env, unresolved))
                    .collect::<Result<Vec<_>, Error>>()?;

                return Ok(list_pattern(p.span, elements, env, unresolved));
            }
            parser::PatternKind::Cons(first, rest) => {
                let first = Pattern::from_parser(first, env, unresolved)?;
                let rest = Pattern::from_parser(rest, env, unresolved)?;

                return Ok(cons_pattern(p.span, first, rest, env, unresolved));
            }
            parser::PatternKind::Constructor(name, args) => {
                // `p.span` covers the constructor and its arguments, but the carets of a
                // name that does not resolve — not found, ambiguous, or under a prefix
                // that is not imported — sit under the name alone, as an expression's do.
                // The name's span is the first `name.len()` bytes of the pattern's: a pattern of this kind starts
                // at its name (parentheses build no node, so `(Circl n)` has the span of
                // `Circl n`), and a name is one unbroken run of source, a qualified one
                // included, with no space around its dots. A span counts bytes, as
                // `len` does. A pattern whose span began before its name would need the
                // name's own position in the parser AST instead.
                let name_span = p.span.prefix(name.as_str().len());
                let ctor = match env.find_type_constructor(name) {
                    Some(Provided::Own(ctor) | Provided::One(ctor, _)) => Some(ctor.clone()),
                    // Reported where it is written, as an unresolved name is, so the
                    // arguments are still read and what they bind stays in scope.
                    Some(ambiguous @ Provided::Many(_)) => {
                        unresolved.push(Error::AmbiguousVariants(
                            name.clone(),
                            ambiguous.candidates(),
                            name_span,
                        ));
                        None
                    }
                    None => {
                        if let Some((module, miss)) = unimported_prefix(name, env) {
                            unresolved.push(Error::ModuleNotImported(module, name_span, miss));
                        } else {
                            let suggestion =
                                suggest_name(name, env.type_constructor_names().into_iter());
                            unresolved.push(Error::VariantNotFound(
                                reported_name(name, env),
                                name_span,
                                suggestion,
                                is_import_prefix(name, env),
                            ));
                        }
                        None
                    }
                };

                let args = args
                    .iter()
                    .map(|p| Pattern::from_parser(p, env, unresolved))
                    .collect::<Result<Vec<_>, Error>>()?;

                match ctor {
                    // The count is the declaration's, so it is checked here, where the
                    // resolved constructor is in hand. A pattern that gives another
                    // number is a hole, as one whose constructor did not resolve is:
                    // nothing downstream can say which argument a short or long pattern
                    // stands for, and the names its arguments bind stay in scope.
                    Some(ctor) if ctor.type_parameters.len() != args.len() => {
                        unresolved.push(Error::ConstructorArityMismatch(
                            ctor.tpe.sibling(&ctor.name),
                            ctor.type_parameters.len(),
                            args.len(),
                            p.span,
                        ));
                        PatternKind::Hole(args)
                    }
                    Some(ctor) => PatternKind::Constructor { ctor, args },
                    None => PatternKind::Hole(args),
                }
            }
            // Every entry's pattern is canonicalized before the labels are compared, as a
            // record's fields are in `Field::from_parser`, so a constructor that does not
            // resolve in one is pushed onto `unresolved` whether or not a label repeats.
            parser::PatternKind::Record(fields) => {
                let entries = fields
                    .iter()
                    .map(|field| {
                        Ok(PatternField {
                            label: field.label.clone(),
                            label_span: field.label_span,
                            pattern: Pattern::from_parser(&field.value, env, unresolved)?,
                        })
                    })
                    .collect::<Result<Vec<_>, Error>>()?;

                repeated_labels(fields, RecordForm::Pattern)?;

                PatternKind::Record(entries)
            }
        };

        Ok(Pattern::new(p.span, kind))
    }
}

/// A canonical expression, and where it was written.
///
/// Same shape as [`parser::Expression`] — a [`NodeSpan`] beside a kind — and for the
/// same reason: the children stay `Box<Expression>`, so a reader matches `&e.kind`.
#[derive(Debug, Clone, PartialEq)]
pub struct Expression {
    pub span: NodeSpan,
    pub kind: ExpressionKind,
}

// TODO Find a way to detect recursive functions (even indirect recursivity,
// eg. `a` calls `b` calls `a`)
/// Expression is an optimized version for checks and caches.
///
/// Elm declare those expressions:
/// ```haskell
/// data Expr_
///   = VarLocal Name
///   | VarTopLevel ModuleName.Canonical Name
///   | VarKernel Name Name
///   | VarForeign ModuleName.Canonical Name Annotation
///   | VarCtor CtorOpts ModuleName.Canonical Name Index.ZeroBased Annotation
///   | VarDebug ModuleName.Canonical Name Annotation
///   | VarOperator Name ModuleName.Canonical Name Annotation -- CACHE real name for optimization
///   | Chr ES.String
///   | Str ES.String
///   | Int Int
///   | Float EF.Float
///   | List [Expr]
///   | Negate Expr
///   | Binop Name ModuleName.Canonical Name Annotation Expr Expr -- CACHE real name for optimization
///   | Lambda [Pattern] Expr
///   | Call Expr [Expr]
///   | If [(Expr, Expr)] Expr
///   | Let Def Expr
///   | LetRec [Def] Expr
///   | LetDestruct Pattern Expr Expr
///   | Case Expr [CaseBranch]
///   | Accessor Name
///   | Access Expr (A.Located Name)
///   | Update Name Expr (Map.Map Name FieldUpdate)
///   | Record (Map.Map Name Expr)
///   | Unit
///   | Tuple Expr Expr (Maybe Expr)
/// ```
#[derive(Debug, Clone, PartialEq)]
pub enum ExpressionKind {
    VarLocal(Name),
    VarTopLevel(QualName),
    VarKernel(QualName),
    /// A value another module declares, named by that module, beside the package that
    /// declares it. The package is what a backend builds the import path from: a
    /// module's name is unique within its package and not across a build, and the
    /// output keeps one directory per package
    /// ([`DEC-18` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#5--output-is-written-per-package-beside-the-root-manifest)).
    VarForeign(QualName, PackageName, Type),
    /// A union constructor, named by the package and module that declared its union
    /// whichever module the reference is written in. The [`QualName`] carries the
    /// package: `AcmeWidgets.Size.Small` and a local `Size.Small` are two constructors.
    VarConstructor(QualName, Type),
    Char(char),
    String(String),
    Int(i64),
    Float(f64),
    // List
    /// One argument applied to one function; `f a b` is `Apply(Apply(f, a), b)`. The
    /// [`ApplyForm`] says what the source wrote that this application was built from.
    Apply(Box<Expression>, Box<Expression>, ApplyForm),
    If(Box<Expression>, Box<Expression>, Box<Expression>),
    /// [`let bindings in expression`](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#let--in): the
    /// bindings, in the order the source wrote them, and the expression after `in`.
    ///
    /// The bindings are mutually recursive, so the order here is only the source's:
    /// [`let_groups`] is the order they depend on each other in. Every name one of them
    /// binds is a [`VarLocal`](ExpressionKind::VarLocal) in every binding's body and in
    /// the expression, and nowhere outside the `let`.
    Let(Vec<LetBinding>, Box<Expression>),
    /// A [lambda](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#lambdas), `\x -> e`: its one parameter and
    /// its body, in which every variable of the parameter is a
    /// [`VarLocal`](ExpressionKind::VarLocal). `\x y -> e` is two of these, nested.
    ///
    /// The parameter cannot fail: `Expression::from_parser` reports one that can as
    /// [`Error::RefutableLambdaPattern`].
    Lambda(Box<Pattern>, Box<Expression>),
    Case(Box<Expression>, Vec<CaseBranch>),
    /// An [accessor](https://francois.monniot.eu/zelkova-lang/spec/records.html#the-accessor), `.name`, the function
    /// reading that field: the label, and where the label alone was written.
    ///
    /// The label names no declaration, so nothing about it is resolved here: [labels
    /// are not values](https://francois.monniot.eu/zelkova-lang/spec/records.html#labels-are-not-values), and which
    /// record the label belongs to is decided by the type the accessor is read against.
    Accessor(Name, NodeSpan),
    /// A [field access](https://francois.monniot.eu/zelkova-lang/spec/records.html#reading-a-field), `r.name`: the
    /// record, the label, and where the label alone was written. The label is not
    /// resolved here either, for the reason an [`Accessor`](ExpressionKind::Accessor)'s
    /// is not.
    Access(Box<Expression>, Name, NodeSpan),
    /// A [record](https://francois.monniot.eu/zelkova-lang/spec/records.html#building-a-record), `{ label = expr, … }`,
    /// its fields in the order they were written.
    ///
    /// A list and not a map, as [`Type::Record`] is: each field is a subexpression,
    /// and [subexpressions are evaluated left to
    /// right](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation), so `{ b = f
    /// x, a = g y }` calls `f` first and a backend has to be able to see that. Only the
    /// set of labels is order-independent, and no label appears twice:
    /// `Expression::from_parser` reports a repeated one as [`Error::RepeatedLabel`].
    Record(Vec<Field>),
    /// An [update](https://francois.monniot.eu/zelkova-lang/spec/records.html#updating-a-record), `{ expr | label =
    /// expr, … }`: the record being updated, and the fields replaced in it in the order
    /// they were written, for the reason a [`Record`](ExpressionKind::Record)'s are.
    Update(Box<Expression>, Vec<Field>),
    /// The unit value, `()`.
    Unit,
    /// A tuple expression. Zelkova keeps Elm's restriction of two or three
    /// elements, which [`Tuple`] carries in its shape.
    Tuple(Tuple<Expression>),
    /// A value or a constructor that did not resolve, inside a body that otherwise
    /// canonicalized. The error saying so has been reported, or dropped in an
    /// [incomplete](Module::incomplete) scope, and the declaration is kept, so the rest of
    /// its body is still checked ([`DEC-23` decision
    /// 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#6--an-unresolved-name-inside-a-sound-body-is-a-typed-hole)).
    Hole,
}

/// What the source wrote that an [`Apply`](ExpressionKind::Apply) was built from.
///
/// Canonicalization builds a list literal out of applications of `Cons`
/// ([`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md)), and nothing after it learns about lists:
/// this is not a list node, it says "this application is one element's". The one reader
/// is the typer, which finds a literal and its elements by it (`constraint::list_literal`)
/// and blames a type error in the literal in the vocabulary of brackets
/// (`Reason::ListElement`) rather than of an application the user did not write. It
/// is carried on the node through the typer's term and the IR, as
/// [`CaseForm`](crate::ir::CaseForm) is; only the typer reads it, and no backend does.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum ApplyForm {
    /// An application the source wrote, or one it wrote as an operator or a prefix `-`.
    #[default]
    Call,
    /// One of the two applications that put an element on the front of the rest of a
    /// list literal: `Cons` to the element, and the result to the rest.
    ListElement,
}

/// One field of a [record](ExpressionKind::Record) or an
/// [update](ExpressionKind::Update): a label, where the label was written, and the
/// expression it was given.
#[derive(Debug, Clone, PartialEq)]
pub struct Field {
    pub label: Name,
    /// Where the label alone was written; the value carries its own span.
    pub label_span: NodeSpan,
    pub value: Expression,
}

impl Field {
    /// The canonical form of `fields`, a record's or an update's, in the order they
    /// were written. Every value is canonicalized before the labels are compared, so a
    /// name that does not resolve in one is pushed onto `unresolved` whether or not a
    /// label is repeated; a repeated label is then the error returned.
    fn from_parser(
        fields: &[parser::Field<parser::Expression>],
        form: RecordForm,
        env: &dyn Environment,
        unresolved: &mut Vec<Error>,
    ) -> Result<Vec<Field>, Error> {
        let canonical = fields
            .iter()
            .map(|field| {
                Ok(Field {
                    label: field.label.clone(),
                    label_span: field.label_span,
                    value: Expression::from_parser(&field.value, env, unresolved)?,
                })
            })
            .collect::<Result<Vec<_>, Error>>()?;

        repeated_labels(fields, form)?;

        Ok(canonical)
    }
}

/// One binding of a [`let`](ExpressionKind::Let).
///
/// A binding written with a name is the [`Value`] a module's declaration of the same
/// text canonicalizes to, its annotation folded in as a module's is: a binding takes
/// [any form a declaration takes](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#let--in), and reusing the
/// declaration's shape is what keeps the two from drifting. A destructuring binding has
/// no top-level counterpart and is its own case.
#[derive(Debug, Clone, PartialEq)]
pub enum LetBinding {
    /// `name patterns = body`, with its annotation when it has one. A `TypedValue`'s
    /// context is always empty and it is never `marked_unsafe`: `Expression::from_parser`
    /// rejects both in a `let`.
    Value(Value),
    /// `pattern = body`. The pattern cannot fail: `Expression::from_parser` rejects one
    /// that can with [`Error::RefutableLetPattern`].
    Destructure {
        pattern: Pattern,
        body: Expression,
        /// The pattern through the end of the body.
        span: NodeSpan,
    },
}

impl LetBinding {
    /// Every name the binding puts in scope: a value's own name, or each variable of a
    /// destructuring pattern, in the order written.
    pub fn bound_names(&self) -> Vec<Name> {
        match self {
            LetBinding::Value(Value::Value { name, .. })
            | LetBinding::Value(Value::TypedValue { name, .. }) => vec![name.clone()],
            LetBinding::Destructure { pattern, .. } => pattern_variables(pattern),
        }
    }

    /// Where the binding was written, its annotation included when it stands with it
    /// ([`Value::span`]).
    pub fn span(&self) -> NodeSpan {
        match self {
            LetBinding::Value(value) => value.span(),
            LetBinding::Destructure { span, .. } => *span,
        }
    }

    /// Whether the binding names no parameter: a destructuring binding, or a value
    /// binding with no pattern before its `=`.
    fn is_parameterless(&self) -> bool {
        match self {
            LetBinding::Value(value) => is_parameterless(value),
            LetBinding::Destructure { .. } => true,
        }
    }

    /// The expression the binding's value is computed from, and the names its own
    /// parameters bind around it.
    fn body_and_parameters(&self) -> (&Expression, Vec<Name>) {
        match self {
            LetBinding::Value(Value::Value { patterns, body, .. }) => {
                (body, patterns.iter().flat_map(pattern_variables).collect())
            }
            LetBinding::Value(Value::TypedValue { patterns, body, .. }) => (
                body,
                patterns
                    .iter()
                    .flat_map(|(pattern, _)| pattern_variables(pattern))
                    .collect(),
            ),
            LetBinding::Destructure { body, .. } => (body, Vec::new()),
        }
    }
}

/// Every variable `pattern` binds, at any depth, in the order written.
pub fn pattern_variables(pattern: &Pattern) -> Vec<Name> {
    pattern_binders(pattern)
        .into_iter()
        .map(|(name, _)| name)
        .collect()
}

/// Every variable `pattern` binds, at any depth, in the order written, each with the span
/// of the occurrence that binds it.
fn pattern_binders(pattern: &Pattern) -> Vec<(Name, NodeSpan)> {
    fn walk(pattern: &Pattern, into: &mut Vec<(Name, NodeSpan)>) {
        match &pattern.kind {
            PatternKind::Variable(name) => into.push((name.clone(), pattern.span)),
            PatternKind::Tuple(tuple) => tuple.iter().for_each(|p| walk(p, into)),
            PatternKind::Constructor { args, .. } | PatternKind::Hole(args) => {
                args.iter().for_each(|p| walk(p, into))
            }
            PatternKind::Record(fields) => fields.iter().for_each(|f| walk(&f.pattern, into)),
            PatternKind::Anything
            | PatternKind::Int(_)
            | PatternKind::Float(_)
            | PatternKind::Char(_)
            | PatternKind::String(_)
            | PatternKind::Unit => {}
        }
    }

    let mut binders = Vec::new();
    walk(pattern, &mut binders);
    binders
}

/// One [`Error::PatternNameRepeated`] for each variable that `patterns` bind a second
/// time, which are the patterns of one binding position: a `case` branch's one pattern,
/// or every parameter of one declaration between them. Each repeat names the first
/// occurrence in the order written, so `f a a a` is two errors, both against the first
/// `a`.
fn repeated_binders<'a>(patterns: impl IntoIterator<Item = &'a Pattern>) -> Vec<Error> {
    let mut first: HashMap<Name, NodeSpan> = HashMap::new();
    let mut errors = Vec::new();
    for pattern in patterns {
        for (name, span) in pattern_binders(pattern) {
            match first.get(&name) {
                Some(earlier) => errors.push(Error::PatternNameRepeated(name, span, *earlier)),
                None => {
                    first.insert(name, span);
                }
            }
        }
    }
    errors
}

/// The bindings of one `let`, grouped and ordered the way they depend on each other: one
/// group per strongly-connected component of the graph that has an edge from a binding to
/// each binding of the same `let` its body names, every group after the groups it
/// depends on. A group is one binding unless bindings name each other in a cycle.
///
/// A name is read the way `local_references` reads it, so a parameter or a pattern of
/// the body that shadows a binding's name is no edge. The order is fixed by the source:
/// among groups with no path between them the one whose first binding was written first
/// comes first, and a group lists its bindings in the order written.
///
/// The type checker generalises one group at a time in this order, splitting a cycle that
/// holds an annotated binding, and
/// `Expression::from_parser` rejects a cyclic group that holds a parameterless
/// binding (`docs/spec/evaluation-semantics.md`, *`let` follows the same rule*).
pub fn let_groups(bindings: &[LetBinding]) -> Vec<Vec<usize>> {
    let mut owner: HashMap<Name, usize> = HashMap::new();
    for (index, binding) in bindings.iter().enumerate() {
        for name in binding.bound_names() {
            owner.entry(name).or_insert(index);
        }
    }
    let names: HashSet<Name> = owner.keys().cloned().collect();

    let mut graph: DiGraph<usize, ()> = DiGraph::new();
    let nodes: Vec<NodeIndex> = (0..bindings.len()).map(|i| graph.add_node(i)).collect();

    for (index, binding) in bindings.iter().enumerate() {
        let (body, parameters) = binding.body_and_parameters();
        let mut in_scope = names.clone();
        for parameter in &parameters {
            in_scope.remove(parameter);
        }

        let mut referenced = HashSet::new();
        local_references(body, &in_scope, &mut referenced);

        let mut targets: Vec<usize> = referenced
            .iter()
            .filter_map(|n| owner.get(n).copied())
            .collect();
        targets.sort_unstable();
        for target in targets {
            graph.update_edge(nodes[index], nodes[target], ());
        }
    }

    // `make_acyclic` drops the edges inside a component, so the condensation is a DAG,
    // and its nodes keep the bindings each component holds.
    let condensed = petgraph::algo::condensation(graph, true);

    let mut unsatisfied: Vec<usize> = condensed
        .node_indices()
        .map(|idx| condensed.edges_directed(idx, Direction::Outgoing).count())
        .collect();
    let first = |idx: NodeIndex| condensed[idx].iter().copied().min().unwrap_or_default();
    let mut ready: BinaryHeap<Reverse<(usize, NodeIndex)>> = condensed
        .node_indices()
        .filter(|idx| unsatisfied[idx.index()] == 0)
        .map(|idx| Reverse((first(idx), idx)))
        .collect();

    let mut groups = Vec::new();
    while let Some(Reverse((_, idx))) = ready.pop() {
        let mut group = condensed[idx].clone();
        group.sort_unstable();
        groups.push(group);

        for dependent in condensed.neighbors_directed(idx, Direction::Incoming) {
            let count = &mut unsatisfied[dependent.index()];
            *count = count.saturating_sub(1);
            if *count == 0 {
                ready.push(Reverse((first(dependent), dependent)));
            }
        }
    }

    groups
}

/// Every name of `names` that `expr` refers to as a local, skipping the places an inner
/// binding position shadows it: a `case` branch's pattern, a lambda's parameter, and an
/// inner `let`'s bindings and their parameters.
fn local_references(expr: &Expression, names: &HashSet<Name>, out: &mut HashSet<Name>) {
    let without = |shadowing: &[Name]| -> HashSet<Name> {
        let mut inner = names.clone();
        for name in shadowing {
            inner.remove(name);
        }
        inner
    };

    match &expr.kind {
        ExpressionKind::VarLocal(name) => {
            if names.contains(name) {
                out.insert(name.clone());
            }
        }
        ExpressionKind::VarTopLevel(_)
        | ExpressionKind::VarKernel(_)
        | ExpressionKind::VarForeign(_, _, _)
        | ExpressionKind::VarConstructor(_, _)
        | ExpressionKind::Char(_)
        | ExpressionKind::String(_)
        | ExpressionKind::Int(_)
        | ExpressionKind::Float(_)
        | ExpressionKind::Unit
        | ExpressionKind::Accessor(_, _)
        | ExpressionKind::Hole => {}
        ExpressionKind::Access(record, _, _) => local_references(record, names, out),
        ExpressionKind::Apply(a, b, _) => {
            local_references(a, names, out);
            local_references(b, names, out);
        }
        ExpressionKind::If(cond, then, els) => {
            local_references(cond, names, out);
            local_references(then, names, out);
            local_references(els, names, out);
        }
        ExpressionKind::Case(scrutinee, branches) => {
            local_references(scrutinee, names, out);
            for branch in branches {
                let inner = without(&pattern_variables(&branch.pattern));
                local_references(&branch.expression, &inner, out);
            }
        }
        ExpressionKind::Let(bindings, body) => {
            let bound: Vec<Name> = bindings.iter().flat_map(LetBinding::bound_names).collect();
            let inner = without(&bound);
            for binding in bindings {
                let (value, parameters) = binding.body_and_parameters();
                let mut scope = inner.clone();
                for parameter in &parameters {
                    scope.remove(parameter);
                }
                local_references(value, &scope, out);
            }
            local_references(body, &inner, out);
        }
        ExpressionKind::Lambda(parameter, body) => {
            local_references(body, &without(&pattern_variables(parameter)), out);
        }
        ExpressionKind::Tuple(tuple) => tuple.iter().for_each(|e| local_references(e, names, out)),
        ExpressionKind::Record(fields) => fields
            .iter()
            .for_each(|field| local_references(&field.value, names, out)),
        ExpressionKind::Update(record, fields) => {
            local_references(record, names, out);
            fields
                .iter()
                .for_each(|field| local_references(&field.value, names, out));
        }
    }
}

/// Which of the four record forms a [`Error::RepeatedLabel`] was found in.
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum RecordForm {
    /// A record type, `{ label : Type, … }`.
    Type,
    /// A record, `{ label = expr, … }`.
    Record,
    /// An update, `{ expr | label = expr, … }`.
    Update,
    /// A record pattern, `{ label = pattern, … }`, the `{ label }` shorthand included.
    Pattern,
}

/// Every field of `fields` whose label an earlier field already has, each as an
/// [`Error::RepeatedLabel`] at its own label and naming the first field's: `Ok` when
/// there is none, the one error when there is one, and [`Error::Many`] of them when
/// there are several. A label written three times is two errors, both naming the
/// first.
fn repeated_labels<T>(fields: &[parser::Field<T>], form: RecordForm) -> Result<(), Error> {
    let mut first: HashMap<&Name, NodeSpan> = HashMap::new();
    let mut errors = vec![];

    for field in fields {
        match first.get(&field.label) {
            Some(earlier) => errors.push(Error::RepeatedLabel(
                field.label.clone(),
                form,
                field.label_span,
                *earlier,
            )),
            None => {
                first.insert(&field.label, field.label_span);
            }
        }
    }

    if errors.is_empty() {
        Ok(())
    } else {
        Err(one_or_many(errors))
    }
}

impl Expression {
    /// An expression canonicalized from source, keeping the parser node's position.
    pub fn new(span: NodeSpan, kind: ExpressionKind) -> Expression {
        Expression { span, kind }
    }

    /// An expression with no position: hand-built by a test, or synthesised by the
    /// compiler with nothing in the user's text behind it. See [`NodeSpan`].
    pub fn bare(kind: ExpressionKind) -> Expression {
        Expression {
            span: NodeSpan::none(),
            kind,
        }
    }

    /// The canonical form of `e`, or the first error that kept it from having one.
    ///
    /// A value or a constructor that does not resolve is not such an error: its
    /// `VariableNotFound` or `VariantNotFound` is pushed onto `unresolved` and the node
    /// becomes an [`ExpressionKind::Hole`], and so is an operator written alone, `(+++)`,
    /// that does not resolve. Every other failure is returned, among them an ambiguous
    /// name, which did resolve, and, in an infix chain, an operator that does not resolve
    /// or a chain that cannot be associated, either of which leaves the chain with no
    /// shape to put a hole in.
    fn from_parser(
        e: &parser::Expression,
        env: &dyn Environment,
        unresolved: &mut Vec<Error>,
    ) -> Result<Expression, Error> {
        // Every arm builds a kind and every kind gets `e.span`, so a name the
        // environment cannot resolve is underlined where it was written rather than
        // somewhere up the tree.
        let kind = match &e.kind {
            parser::ExpressionKind::Lit(parser::Literal::Int(i)) => ExpressionKind::Int(*i),
            parser::ExpressionKind::Lit(parser::Literal::Float(f)) => ExpressionKind::Float(*f),
            parser::ExpressionKind::Lit(parser::Literal::Char(c)) => ExpressionKind::Char(*c),
            parser::ExpressionKind::Lit(parser::Literal::String(s)) => {
                ExpressionKind::String(s.clone())
            }
            parser::ExpressionKind::Variable(name) => {
                let Some(found) = env.find_value(name) else {
                    if let Some((module, miss)) = unimported_prefix(name, env) {
                        unresolved.push(Error::ModuleNotImported(module, e.span, miss));
                        return Ok(Expression::new(e.span, ExpressionKind::Hole));
                    }
                    let suggestion = suggest_name(name, env.value_names().into_iter());
                    unresolved.push(Error::VariableNotFound(
                        reported_name(name, env),
                        e.span,
                        suggestion,
                    ));
                    return Ok(Expression::new(e.span, ExpressionKind::Hole));
                };

                match found {
                    ValueType::Local => ExpressionKind::VarLocal(name.clone()),
                    ValueType::TopLevel => {
                        ExpressionKind::VarTopLevel(env.module_name().qualify_name(name))
                    }
                    // Named by the package and module that declared the value, `m`. The
                    // written spelling is bare for an exposed value and carries a module
                    // or an alias for a qualified one (`Js.Basics.add`), and only its
                    // last segment is the value's own name.
                    ValueType::Foreign(m, _source, tpe, _origin) => {
                        let declared = name.last_segment();
                        ExpressionKind::VarForeign(
                            m.qualify_name(&declared),
                            m.package().clone(),
                            tpe.clone(),
                        )
                    }
                    ValueType::Foreigns(candidates) => {
                        return Err(Error::AmbiguousVariables(
                            name.clone(),
                            candidates.clone(),
                            e.span,
                        ));
                    }
                }
            }
            parser::ExpressionKind::TypeConstructor(name) => {
                let ctor = match env.find_type_constructor(name) {
                    Some(Provided::Own(ctor) | Provided::One(ctor, _)) => ctor,
                    Some(ambiguous @ Provided::Many(_)) => {
                        unresolved.push(Error::AmbiguousVariants(
                            name.clone(),
                            ambiguous.candidates(),
                            e.span,
                        ));
                        return Ok(Expression::new(e.span, ExpressionKind::Hole));
                    }
                    None => {
                        if let Some((module, miss)) = unimported_prefix(name, env) {
                            unresolved.push(Error::ModuleNotImported(module, e.span, miss));
                            return Ok(Expression::new(e.span, ExpressionKind::Hole));
                        }
                        let suggestion =
                            suggest_name(name, env.type_constructor_names().into_iter());
                        unresolved.push(Error::VariantNotFound(
                            reported_name(name, env),
                            e.span,
                            suggestion,
                            is_import_prefix(name, env),
                        ));
                        return Ok(Expression::new(e.span, ExpressionKind::Hole));
                    }
                };

                let tpe = if ctor.type_parameters.is_empty() {
                    Type::Type(ctor.tpe.clone(), vec![])
                } else {
                    // TODO Rework that part. ctor.types is only for the type parameters of the constructor, not for the overall type.
                    let mut iter = ctor.type_parameters.iter().rev();
                    let first = iter.next().unwrap().clone();

                    // TODO tests this, 99.999% I'm wrong about it (like everytime I try to implement arrows, plus
                    // the foldr in this particular case)
                    let tpe = iter.fold(first, |acc, t| {
                        Type::Arrow(Box::new(t.clone()), Box::new(acc))
                    });

                    Type::Arrow(
                        Box::new(Type::Type(ctor.tpe.clone(), vec![])),
                        Box::new(tpe),
                    )
                };

                // Named by the package and module that declared the union, the way
                // `VarForeign` is named by the ones that declared the value — not by the
                // spelling the source wrote, which is bare for an exposed constructor and
                // carries the importer's alias or a dependency's namespace for a
                // qualified one.
                let name = ctor.tpe.sibling(&ctor.name);

                ExpressionKind::VarConstructor(name, tpe)
            }
            parser::ExpressionKind::Application(a, b) => {
                let a = Expression::from_parser(a, env, unresolved)?;
                let b = Expression::from_parser(b, env, unresolved)?;

                ExpressionKind::Apply(Box::new(a), Box::new(b), ApplyForm::Call)
            }
            parser::ExpressionKind::InfixChain(first, rest) => {
                let first = Expression::from_parser(first, env, unresolved)?;

                let rest = rest
                    .iter()
                    .map(|(op_name, op_span, operand)| {
                        let op = resolve_infix_operator(op_name, *op_span, env)?;
                        let operand = Expression::from_parser(operand, env, unresolved)?;
                        Ok((op, operand))
                    })
                    .collect::<Result<Vec<_>, Error>>()?;

                let mut rest = rest.into_iter().peekable();
                let reassociated = reassociate_infix_chain(first, &mut rest, 0)?;

                reassociated.kind
            }
            // `(+)` is the operator on its own, so it resolves exactly as one position of
            // an `InfixChain` does and becomes the same reference to the function its
            // `infix` declaration names. No node of its own survives, so nothing after
            // this phase reads an operator as a value. The span handed to the lookup is
            // the node's, parentheses included, which is where a `VariableNotFound` or
            // an `AmbiguousOperators` puts its caret. Unlike a chain position, a lone
            // operator leaves a shape to put a hole in, so a name that does not resolve
            // is reported and replaced by one as a `Variable` is (DEC-23 decision 6); an
            // ambiguous operator is returned, as an ambiguous variable is.
            parser::ExpressionKind::Operator(name) => {
                match resolve_infix_operator(name, e.span, env) {
                    Ok(resolved) => resolved.expr.kind,
                    Err(error @ Error::VariableNotFound(..)) => {
                        unresolved.push(error);
                        return Ok(Expression::new(e.span, ExpressionKind::Hole));
                    }
                    Err(error) => return Err(error),
                }
            }
            parser::ExpressionKind::Negate(minus, operand) => {
                let operand = Expression::from_parser(operand, env, unresolved)?;
                return Ok(negation(e.span, *minus, operand, env, unresolved));
            }
            parser::ExpressionKind::Tuple(tuple) => ExpressionKind::Tuple(
                tuple.try_map(|e| Expression::from_parser(e, env, unresolved))?,
            ),
            parser::ExpressionKind::Unit => ExpressionKind::Unit,
            parser::ExpressionKind::List(elements) => {
                let elements = elements
                    .iter()
                    .map(|element| Expression::from_parser(element, env, unresolved))
                    .collect::<Result<Vec<_>, Error>>()?;

                return Ok(list_literal(e.span, elements, env, unresolved));
            }
            parser::ExpressionKind::Case(expr, branches) => {
                let expr = Expression::from_parser(expr, env, unresolved)?;

                let b = branches.iter().map::<Result<CaseBranch, Error>, _>(|cb| {
                    let pattern = Pattern::from_parser(&cb.pattern, env, unresolved)?;
                    let mut scoped = env.new_scope();

                    unresolved.extend(repeated_binders([&pattern]));
                    scoped.expose_pattern(&pattern);

                    let expression = Expression::from_parser(&cb.expression, &scoped, unresolved)?;

                    Ok(CaseBranch {
                        pattern,
                        expression,
                        span: cb.span,
                        of_clause: false,
                    })
                });

                let branches = collect_accumulate(b)?;

                ExpressionKind::Case(Box::new(expr), branches)
            }
            parser::ExpressionKind::If(cond, then, els) => {
                let cond = Expression::from_parser(cond, env, unresolved)?;
                let then = Expression::from_parser(then, env, unresolved)?;
                let els = Expression::from_parser(els, env, unresolved)?;

                ExpressionKind::If(Box::new(cond), Box::new(then), Box::new(els))
            }
            parser::ExpressionKind::Record(fields) => ExpressionKind::Record(Field::from_parser(
                fields,
                RecordForm::Record,
                env,
                unresolved,
            )?),
            // The record being updated is canonicalized ahead of its fields, the order
            // it is written and evaluated in.
            parser::ExpressionKind::Update(record, fields) => {
                let record = Expression::from_parser(record, env, unresolved)?;
                let fields = Field::from_parser(fields, RecordForm::Update, env, unresolved)?;

                ExpressionKind::Update(Box::new(record), fields)
            }
            parser::ExpressionKind::Access(record, label, label_span) => ExpressionKind::Access(
                Box::new(Expression::from_parser(record, env, unresolved)?),
                label.clone(),
                *label_span,
            ),
            parser::ExpressionKind::Accessor(label, label_span) => {
                ExpressionKind::Accessor(label.clone(), *label_span)
            }
            parser::ExpressionKind::Let(bindings, body) => {
                canonicalize_let(bindings, body, env, unresolved)?
            }
            // A parameter that can fail still binds its names, so the body is read whether or
            // not there is an error for the pattern.
            parser::ExpressionKind::Lambda(parameter, body) => {
                let parameter = Pattern::from_parser(parameter, env, unresolved)?;
                let mut scoped = env.new_scope();

                unresolved.extend(repeated_binders([&parameter]));
                unresolved
                    .extend(refutable_part(&parameter, env).map(Error::RefutableLambdaPattern));
                scoped.expose_pattern(&parameter);

                let body = Expression::from_parser(body, &scoped, unresolved)?;

                ExpressionKind::Lambda(Box::new(parameter), Box::new(body))
            }
        };

        Ok(Expression::new(e.span, kind))
    }
}

/// The name-bound bindings of one `let`, gathered by name as `Module::from_declarations`
/// gathers a module's: the annotation, when there is one, and every binding of the name.
struct LetName<'a> {
    /// The position in the `let` of the first binding or annotation of the name.
    order: usize,
    name: &'a Name,
    annotation: Option<&'a parser::FunType>,
    /// Where `annotation` stands in relation to the first binding of the name, `None` when
    /// there is no annotation.
    placement: Option<&'a parser::Placement>,
    /// Whether the `let` annotates the name more than once.
    annotated_twice: bool,
    bindings: Vec<&'a parser::FunBinding>,
    /// The position in the `let` of each of `bindings`, one for one, which is what
    /// [`stray_clauses`] reads to find a clause written apart from the one before it.
    positions: Vec<usize>,
    /// Every annotation and binding of the name in source order, each with its position in
    /// the `let` and where it was written.
    pieces: Vec<(usize, NodeSpan)>,
}

/// The canonical form of `let bindings in body`, or every error that kept it from
/// having one, as [`Error::Many`] when there are several.
///
/// The bindings are mutually recursive (`docs/spec/expressions.md`, *`let … in`*), so
/// this is two passes, as [`do_values`] is for a module's top level: every name the
/// bindings bind goes into one scope first, and every body — and the expression after
/// `in` — is then read in that scope. An annotation is gathered with the binding of its
/// name wherever the two stand in the `let`, and is then held to standing directly above
/// it ([`Error::AnnotationApart`], read off [`parser::Placement`]). A name the `let`
/// annotates twice, or whose clauses stand apart, is not judged for placement.
///
/// A `let` binds each name once ([`Error::LetNameRepeated`]); an annotation needs a
/// binding ([`Error::NoBindings`]), and a function may be written as several clauses, as at
/// the top level ([`clauses_body`]), which stand together as a declaration's do
/// ([`Error::ClauseStandsApart`], one for each clause that does not directly follow the one
/// before it: any other binding of the `let`, or an annotation, the name's own included,
/// stands between them); an annotation of a name a
/// destructuring pattern binds has no binding of its own to describe
/// ([`Error::LetAnnotationOfPatternVariable`]); `unsafe` is a facade's
/// word ([`Error::UnsafeOutsideFacade`]); a destructuring pattern cannot fail
/// ([`Error::RefutableLetPattern`]); and a cycle among the bindings is an error when it
/// holds a parameterless one ([`Error::SelfDependency`]). An annotation that writes a
/// context is [`Error::LetAnnotationContext`]. A type variable in one is left as written:
/// which variable it is depends on the annotations around the `let`, which the type
/// checker reads.
fn canonicalize_let(
    bindings: &[parser::LetBinding],
    body: &parser::Expression,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Result<ExpressionKind, Error> {
    let mut errors = Vec::new();
    let mut named: Vec<LetName> = Vec::new();
    let mut destructures = Vec::new();

    // Where each name was first bound, for the error about the second.
    let mut first_bound: HashMap<Name, NodeSpan> = HashMap::new();
    // The names destructuring patterns bind, and the pattern that binds each.
    let mut pattern_bound: HashMap<Name, NodeSpan> = HashMap::new();
    let mut bind =
        |name: &Name, span: NodeSpan, errors: &mut Vec<Error>| match first_bound.get(name) {
            Some(first) => errors.push(Error::LetNameRepeated(name.clone(), span, *first)),
            None => {
                first_bound.insert(name.clone(), span);
            }
        };

    for (order, binding) in bindings.iter().enumerate() {
        match binding {
            parser::LetBinding::Annotation(annotation, placement) => {
                match named.iter_mut().find(|n| n.name == &annotation.name) {
                    Some(entry) => match entry.annotation {
                        Some(first) => {
                            entry.annotated_twice = true;
                            errors.push(Error::LetNameRepeated(
                                annotation.name.clone(),
                                annotation.span,
                                first.span,
                            ));
                        }
                        None => {
                            entry.annotation = Some(annotation);
                            entry.placement = Some(placement);
                            entry.pieces.push((order, annotation.span));
                        }
                    },
                    None => named.push(LetName {
                        order,
                        name: &annotation.name,
                        annotation: Some(annotation),
                        placement: Some(placement),
                        annotated_twice: false,
                        bindings: Vec::new(),
                        positions: Vec::new(),
                        pieces: vec![(order, annotation.span)],
                    }),
                }
            }
            parser::LetBinding::Function(function) => {
                match named.iter_mut().find(|n| n.name == &function.name) {
                    Some(entry) => {
                        if entry.bindings.is_empty() {
                            bind(&function.name, function.span, &mut errors);
                        }
                        entry.bindings.push(function);
                        entry.positions.push(order);
                        entry.pieces.push((order, function.span));
                    }
                    None => {
                        bind(&function.name, function.span, &mut errors);
                        named.push(LetName {
                            order,
                            name: &function.name,
                            annotation: None,
                            placement: None,
                            annotated_twice: false,
                            bindings: vec![function],
                            positions: vec![order],
                            pieces: vec![(order, function.span)],
                        });
                    }
                }
            }
            parser::LetBinding::Destructure {
                pattern,
                body,
                span,
            } => {
                let pattern = match Pattern::from_parser(pattern, env, unresolved) {
                    Ok(pattern) => pattern,
                    Err(error) => {
                        errors.push(error);
                        continue;
                    }
                };
                for name in pattern_variables(&pattern) {
                    bind(&name, pattern.span, &mut errors);
                    pattern_bound.entry(name).or_insert(pattern.span);
                }
                if let Some(refutable) = refutable_part(&pattern, env) {
                    errors.push(Error::RefutableLetPattern(refutable));
                }
                destructures.push((order, pattern, body, *span));
            }
        }
    }

    // Every name is in scope in every body, its own included.
    let mut scope = env.new_scope();
    for entry in &named {
        scope.insert_local_value(entry.name);
    }
    for (_, pattern, _, _) in &destructures {
        scope.expose_pattern(pattern);
    }

    let mut canonical = Vec::new();

    for entry in &named {
        // An annotation with no binding of its own, of a name a pattern binds: not the
        // missing body `let_value` would say.
        if let (true, Some(annotation), Some(pattern)) = (
            entry.bindings.is_empty(),
            entry.annotation,
            pattern_bound.get(entry.name),
        ) {
            errors.push(Error::LetAnnotationOfPatternVariable(
                entry.name.clone(),
                annotation.span,
                *pattern,
            ));
            continue;
        }

        let clauses: Vec<NodeSpan> = entry.bindings.iter().map(|b| b.pattern.span).collect();
        let placed: Vec<(usize, NodeSpan)> = entry
            .positions
            .iter()
            .copied()
            .zip(clauses.iter().copied())
            .collect();
        let apart = stray_clauses(entry.name, &placed, &clauses);
        if !apart.is_empty() {
            errors.extend(apart);
            continue;
        }

        if let (false, Some(annotation), Some(placement)) =
            (entry.annotated_twice, entry.annotation, entry.placement)
            && placement.annotation_directly_above == Some(false)
        {
            errors.push(Error::AnnotationApart(
                entry.name.clone(),
                annotation.span,
                placement.first_binding,
            ));
            continue;
        }

        match let_value(entry, &scope, unresolved) {
            Ok(value) => canonical.push((entry.order, LetBinding::Value(value))),
            Err(error) => errors.push(error),
        }
    }

    for (order, pattern, body, span) in destructures {
        match Expression::from_parser(body, &scope, unresolved) {
            Ok(body) => canonical.push((
                order,
                LetBinding::Destructure {
                    pattern,
                    body,
                    span,
                },
            )),
            Err(error) => errors.push(error),
        }
    }

    let body = Expression::from_parser(body, &scope, unresolved);

    // Back in the order written, which is the order the source shows a reader.
    canonical.sort_by_key(|(order, _)| *order);
    let canonical: Vec<LetBinding> = canonical.into_iter().map(|(_, binding)| binding).collect();

    errors.extend(let_cycles(&canonical));

    match (errors.len(), body) {
        (0, Ok(body)) => Ok(ExpressionKind::Let(canonical, Box::new(body))),
        (_, body) => {
            errors.extend(body.err());
            Err(one_or_many(errors))
        }
    }
}

/// The value one name of a `let` binds, its annotation folded in, read in `scope`.
fn let_value(
    entry: &LetName,
    scope: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Result<Value, Error> {
    // A chunk that failed to parse is a top-level declaration, so none stands in a `let`.
    let spans = DeclarationSpans::gather(&entry.pieces, &[]);
    let span = spans.first_with_binding(entry.annotation.map_or(NodeSpan::none(), |a| a.span));

    if entry.bindings.is_empty() {
        return Err(Error::NoBindings(span));
    }

    let annotation = match entry.annotation {
        None => None,
        Some(annotation) if annotation.marked_unsafe => {
            return Err(Error::UnsafeOutsideFacade(
                entry.name.clone(),
                annotation.span,
            ));
        }
        Some(annotation) if annotation.context.is_some() => {
            return Err(Error::LetAnnotationContext(
                entry.name.clone(),
                annotation.span,
            ));
        }
        Some(annotation) => Some((
            Type::from_parser_type(scope, &annotation.tpe)?,
            annotation.span,
        )),
    };

    let clauses: Vec<&parser::Match> = entry.bindings.iter().map(|b| &b.pattern).collect();
    let (patterns, body) = clauses_body(scope, entry.name, &clauses, span, unresolved)?;

    Ok(match annotation {
        None => Value::Value {
            name: entry.name.clone(),
            patterns,
            body,
            spans,
        },
        Some((tpe, annotation_span)) => {
            let linear = Type::to_linear_types(&tpe);
            if patterns.len() > tpe.arrow_count() {
                return Err(Error::BindingPatternsInvalidLen(span));
            }

            Value::TypedValue {
                name: entry.name.clone(),
                patterns: patterns.into_iter().zip(linear).collect(),
                body,
                tpe,
                context: Vec::new(),
                marked_unsafe: false,
                spans,
                annotation_span,
            }
        }
    })
}

/// The part of `pattern` that can fail to match, when there is one: a literal, or a
/// constructor of a union with more than one constructor in scope. `None` when the
/// pattern matches every value of its type, which is what a destructuring `let`
/// binding, and a lambda's parameter, has to do (`docs/spec/patterns.md`, *A pattern that can
/// fail, and one that cannot*).
///
/// A constructor is counted against the constructors `env` can name with the same type,
/// each name once. A union whose other constructors are out of scope cannot be named in
/// a pattern either: its constructors are exposed all together or not at all. The one
/// union a pattern reaches without naming its constructors is `List`'s, so a constructor of
/// a union that [`Environment::declared_union`] answers for is counted against that
/// declaration too, and a list pattern, which is a constructor pattern over `Nil` and
/// `Cons`, can fail like any other.
fn refutable_part(pattern: &Pattern, env: &dyn Environment) -> Option<NodeSpan> {
    match &pattern.kind {
        PatternKind::Anything | PatternKind::Variable(_) | PatternKind::Unit => None,
        // A hole has had its error reported, and it does not carry the constructor, so
        // nothing is known about how many siblings it has.
        PatternKind::Hole(args) => args.iter().find_map(|p| refutable_part(p, env)),
        PatternKind::Int(_)
        | PatternKind::Float(_)
        | PatternKind::Char(_)
        | PatternKind::String(_) => Some(pattern.span),
        PatternKind::Tuple(tuple) => tuple.iter().find_map(|p| refutable_part(p, env)),
        PatternKind::Record(fields) => fields.iter().find_map(|f| refutable_part(&f.pattern, env)),
        PatternKind::Constructor { ctor, args } => {
            let siblings: HashSet<Name> = env
                .constructors()
                .into_iter()
                .filter(|other| other.tpe == ctor.tpe)
                .map(|other| other.name.clone())
                .collect();
            let declared = env
                .declared_union(&ctor.tpe)
                .map_or(0, |union| union.variants.len());

            if siblings.len() > 1 || declared > 1 {
                Some(pattern.span)
            } else {
                args.iter().find_map(|p| refutable_part(p, env))
            }
        }
    }
}

/// One [`Error::SelfDependency`] per group of [`let_groups`] that is a cycle and holds a
/// parameterless binding, its members ordered as [`check_self_dependency`] orders a
/// module's. A destructuring binding is named by the first variable it binds.
fn let_cycles(bindings: &[LetBinding]) -> Vec<Error> {
    let mut errors = Vec::new();

    for group in let_groups(bindings) {
        let cyclic = match group.as_slice() {
            [only] => {
                let binding = &bindings[*only];
                let names: HashSet<Name> = binding.bound_names().into_iter().collect();
                let (body, parameters) = binding.body_and_parameters();
                let mut in_scope = names;
                for parameter in &parameters {
                    in_scope.remove(parameter);
                }
                let mut referenced = HashSet::new();
                local_references(body, &in_scope, &mut referenced);
                !referenced.is_empty()
            }
            _ => true,
        };
        let holds_binding = group.iter().any(|&i| bindings[i].is_parameterless());

        if !(cyclic && holds_binding) {
            continue;
        }

        let mut members: Vec<CycleMember> = group
            .iter()
            .filter_map(|&i| {
                let binding = &bindings[i];
                Some(CycleMember {
                    name: binding.bound_names().into_iter().next()?,
                    span: binding.span(),
                    function: !binding.is_parameterless(),
                })
            })
            .collect();
        members.sort_by(|l, r| {
            l.function
                .cmp(&r.function)
                .then_with(|| l.name.as_str().cmp(r.name.as_str()))
        });

        errors.push(Error::SelfDependency(members));
    }

    errors
}

/// An operator, resolved against the infix environment: one position of an
/// `ExpressionKind::InfixChain`, or an operator written alone in parentheses. Its own
/// `Infix` (precedence, associativity, and where it was declared) alongside the
/// canonical `Expression` it resolves to as a value — a reference to the function its
/// `infix` declaration names, qualified with the module that wrote that declaration.
/// `reassociate_infix_chain` consults `infix` to decide how to nest, and `span` and
/// `expr` to build the invented `Application` nodes; an operator written alone uses
/// only `expr`.
struct ResolvedInfixOp {
    name: Name,
    /// Where the operator itself was written — not its `infix` declaration.
    span: NodeSpan,
    expr: Expression,
    infix: Infix,
    /// Where the `infix` declaration was written, and in which module's file —
    /// the operator may well have been declared by an imported module, in which
    /// case `infix.span` is a byte range in *that* module's source. See
    /// [`InfixDeclaration`].
    declaration: InfixDeclaration,
}

/// The name a "cannot find" error reports for `name`, which did not resolve in `env`.
///
/// A qualified spelling (`Widget.label`) is reported as written: its prefix names the module
/// the user asked, which is not the module being checked, and prefixing that one too would
/// name a value that exists nowhere. An unqualified name is looked up in the module being
/// checked, so it is reported under it (`Main.label`).
///
/// Not for an operator, which has no qualified spelling: its name may hold a `.` that
/// separates nothing.
fn reported_name(name: &Name, env: &dyn Environment) -> Name {
    if name.as_str().contains('.') {
        name.clone()
    } else {
        env.module_name().qualify_name(name).to_name()
    }
}

/// Whether `name`, a constructor's spelling that did not resolve, is a bare name that an
/// import put in scope as a module qualifier, which is what [`Error::VariantNotFound`]'s
/// last field records (`ERR-19`). The ticket's rule is about a bare name, so a dotted
/// spelling is never one, even when it is itself an import's qualifier: with `import Data`
/// and `import Data.Maybe`, `Data.Maybe` is, and the note `Error::notes` builds names
/// `name.last_segment()`, which would be `Maybe`, not the module written. A dotted spelling
/// is deliberately excluded, and gets no note.
/// An aliased import registers the alias and not the module's own name, so the module's own
/// name is not one (`has_import_prefix`).
fn is_import_prefix(name: &Name, env: &dyn Environment) -> bool {
    !name.as_str().contains('.') && env.has_import_prefix(name.as_str())
}

/// Resolves an operator, whether one position of an `InfixChain` or written alone in
/// parentheses, into the function its `infix` declaration names, plus the `Infix`
/// re-association needs (which a lone operator does not read).
///
/// The `infixes` map is the whole of an operator's scope: nothing else can hold
/// a key spelled like one, since a function's own name always comes from
/// `VarIdent`, a distinct token from `Op`. So `find_infix` failing is exactly
/// "no operator by that name is in scope", and gets the `VariableNotFound` a
/// reader would expect for a name they wrote and nothing declares. An operator two
/// imports expose is [`Error::AmbiguousOperators`]; it has no qualified spelling, so the
/// error's note sends the reader to their `import` lines.
///
/// The function behind the operator is resolved from the entry
/// ([`InfixFunction`]) rather than looked up in the scope the operator is *used*
/// in. An operator has no qualified spelling, so naming it in an `exposing` list
/// is the only way to reach one across a module boundary, and whether the
/// exporting module's backing function is separately in scope is neither the
/// importer's choice nor visible to them. The resulting `VarTopLevel`/`VarForeign`
/// is qualified with the module that wrote the `infix` declaration and names the
/// function, not the operator symbol, so it matches the binding a later phase
/// looks it up against.
fn resolve_infix_operator(
    name: &Name,
    span: NodeSpan,
    env: &dyn Environment,
) -> Result<ResolvedInfixOp, Error> {
    let entry = match env.find_infix(name) {
        Some(Provided::Own(entry) | Provided::One(entry, _)) => entry.clone(),
        Some(ambiguous @ Provided::Many(_)) => {
            return Err(Error::AmbiguousOperators(
                name.clone(),
                ambiguous.candidates(),
                span,
            ));
        }
        None => {
            let suggestion = suggest_name(name, env.value_names().into_iter());
            return Err(Error::VariableNotFound(
                env.module_name().qualify_name(name).to_name(),
                span,
                suggestion,
            ));
        }
    };

    let function_name = &entry.infix.function_name;
    let kind = match &entry.function {
        InfixFunction::Local => {
            ExpressionKind::VarTopLevel(env.module_name().qualify_name(function_name))
        }
        InfixFunction::Imported(module, tpe) => ExpressionKind::VarForeign(
            module.qualify_name(function_name),
            module.package().clone(),
            tpe.clone(),
        ),
        // The exporting module's interface carries no type for the backing
        // function (one that exposes an operator over an unannotated function
        // is rejected where it is written, so this is an interface missing the
        // signature some other way). The name that
        // failed to resolve is the function's, and that is what is reported —
        // the operator is in scope, and saying otherwise would send the reader
        // to check their own `import` line.
        InfixFunction::ImportedUntyped(module) => {
            return Err(Error::VariableNotFound(
                module.qualify_name(function_name).to_name(),
                span,
                None,
            ));
        }
    };

    Ok(ResolvedInfixOp {
        name: name.clone(),
        span,
        expr: Expression::new(span, kind),
        infix: entry.infix,
        declaration: entry.declaration,
    })
}

/// Re-associates a flat run of operator applications into a tree of
/// `Application` nodes, in one pass over the operators — no operator or operand
/// is visited twice — using precedence climbing (a standard algorithm; see e.g.
/// https://en.wikipedia.org/wiki/Operator-precedence_parser#Precedence_climbing_method).
///
/// `min_prec` is the lowest precedence this call is willing to fold into `lhs`;
/// the outer, top-level call passes 0, admitting every operator. A recursive
/// call raises it to bind only the tighter operators that belong on the right
/// of the operator being folded — `op.infix.precedence + 1` for strictly higher
/// precedence, or `op.infix.precedence` itself when the next operator ties and
/// both associate right, which is what lets a right-associative run keep
/// folding at the same level (`a <| b <| c` → `a <| (b <| c)`).
///
/// Two adjacent operators of equal precedence are rejected rather than guessed
/// at unless they agree — both `left` (fold `lhs`, the usual case) or both
/// `right` (recurse into `rhs`). Anything else — a `left` against a `right`, or
/// either against an `infix non` operator, including one against itself — is
/// `Error::AmbiguousOperatorPrecedence`: nothing here says which one should
/// bind first, and guessing would silently pick a grouping the user did not
/// write.
fn reassociate_infix_chain(
    mut lhs: Expression,
    rest: &mut std::iter::Peekable<impl Iterator<Item = (ResolvedInfixOp, Expression)>>,
    min_prec: u8,
) -> Result<Expression, Error> {
    while let Some((op, mut rhs)) = rest.next_if(|(op, _)| op.infix.precedence >= min_prec) {
        loop {
            let next_min = match rest.peek() {
                None => None,
                Some((next_op, _)) => {
                    if next_op.infix.precedence > op.infix.precedence {
                        Some(op.infix.precedence + 1)
                    } else if next_op.infix.precedence == op.infix.precedence {
                        match (op.infix.associativity, next_op.infix.associativity) {
                            (Associativity::Left, Associativity::Left) => None,
                            (Associativity::Right, Associativity::Right) => {
                                Some(op.infix.precedence)
                            }
                            _ => {
                                return Err(Error::AmbiguousOperatorPrecedence(
                                    AmbiguousOperator::new(&op),
                                    AmbiguousOperator::new(next_op),
                                    op.span.merge(next_op.span),
                                ));
                            }
                        }
                    } else {
                        None
                    }
                }
            };

            match next_min {
                Some(min) => rhs = reassociate_infix_chain(rhs, rest, min)?,
                None => break,
            }
        }

        lhs = apply_infix(op, lhs, rhs);
    }

    Ok(lhs)
}

/// Builds the two `Application` nodes one step of infix re-association adds,
/// following the same span convention the grammar's right-recursive rewrite
/// used before this: the partial application of the operator to `lhs` — a node
/// with nothing in the user's text of its own — takes the operator's own span,
/// and the outer application, which stands for `lhs op rhs` as the user wrote
/// it, spans from wherever `lhs` starts to wherever `rhs` ends.
fn apply_infix(op: ResolvedInfixOp, lhs: Expression, rhs: Expression) -> Expression {
    let span = lhs.span.merge(rhs.span);

    let partial = Expression::new(
        op.span,
        ExpressionKind::Apply(Box::new(op.expr), Box::new(lhs), ApplyForm::Call),
    );

    Expression::new(
        span,
        ExpressionKind::Apply(Box::new(partial), Box::new(rhs), ApplyForm::Call),
    )
}

/// One side of an [`Error::AmbiguousOperatorPrecedence`]: the operator as the user
/// spelled it, how its `infix` declaration said it associates, and where that
/// declaration was written.
///
/// `associativity` is carried rather than re-derived because the message depends on
/// it — an `infix non` operator does not chain at all, where a `left` against a
/// `right` is a choice the user can make with parentheses — and the error outlives
/// the environment the declaration was looked up in.
#[derive(Debug)]
pub struct AmbiguousOperator {
    pub name: Name,
    pub associativity: Associativity,
    pub declaration: InfixDeclaration,
}

impl AmbiguousOperator {
    fn new(op: &ResolvedInfixOp) -> Self {
        AmbiguousOperator {
            name: op.name.clone(),
            associativity: op.infix.associativity,
            declaration: op.declaration,
        }
    }

    fn is_non_associative(&self) -> bool {
        self.associativity == Associativity::None
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct CaseBranch {
    pub pattern: Pattern,
    pub expression: Expression,
    /// The whole branch, pattern and expression together.
    pub span: NodeSpan,
    /// Whether this branch is a clause of a declaration written as several
    /// (`clauses_body`) rather than a branch the source wrote under `case … of`. Every
    /// branch of one `case` has the same value.
    ///
    /// The `case` those clauses become is the canonical form's own: the source has no
    /// `case` there, and a check that spoke of one, or of the tuple `pack` made of the
    /// parameters, would speak of something the user did not write. This marker is how
    /// `exhaustiveness::check` tells one apart: it reads such a `case` for the clauses'
    /// own patterns ([`clause_patterns`](Self::clause_patterns)) and words its error as one
    /// about the declaration. The typer turns it into
    /// [`CaseForm::Clauses`](crate::ir::CaseForm::Clauses), for the same reason.
    pub of_clause: bool,
}

impl CaseBranch {
    /// The patterns of the clause this branch was built from, one for each of its
    /// `arity` parameters: `pack` undone. `None` for a branch the source wrote under
    /// `case … of`, or whose pattern does not have the shape `pack` gives `arity` of them.
    pub fn clause_patterns(&self, arity: usize) -> Option<Vec<&Pattern>> {
        if !self.of_clause {
            return None;
        }

        let mut patterns = Vec::with_capacity(arity);
        let mut packed = &self.pattern;
        loop {
            match (arity.checked_sub(patterns.len())?, &packed.kind) {
                (1, _) => {
                    patterns.push(packed);
                    return Some(patterns);
                }
                (2, PatternKind::Tuple(Tuple::Two(first, second))) => {
                    patterns.extend([&**first, &**second]);
                    return Some(patterns);
                }
                (3.., PatternKind::Tuple(Tuple::Three(first, second, rest))) => {
                    patterns.extend([&**first, &**second]);
                    packed = rest;
                }
                _ => return None,
            }
        }
    }
}

// end AST

/// Which spelling of a list [`Error::ListUnavailable`] and [`Error::ListConstructorMissing`]
/// were reported for. Each is read as the `Cons` chain over `Nil` that [`scalars::LIST`]
/// declares, and a message names the form the user wrote.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ListForm {
    /// A list literal, `[a, b]`, an expression.
    Literal,
    /// A bracket pattern, `[a, b]`.
    BracketPattern,
    /// A cons pattern, `first :: rest`.
    ConsPattern,
}

impl ListForm {
    /// The form with the article it is introduced by, as a message's subject.
    fn subject(self) -> &'static str {
        match self {
            ListForm::Literal => "a list literal",
            ListForm::BracketPattern => "a list pattern",
            ListForm::ConsPattern => "a cons pattern",
        }
    }

    /// What the form does with a `List`: a literal builds one and a pattern matches one.
    fn verb(self) -> &'static str {
        match self {
            ListForm::Literal => "builds",
            ListForm::BracketPattern | ListForm::ConsPattern => "matches",
        }
    }

    /// How the form reaches the constructors: a literal builds a `List` out of them and
    /// a pattern matches one by them.
    fn through(self) -> &'static str {
        match self {
            ListForm::Literal => "out of",
            ListForm::BracketPattern | ListForm::ConsPattern => "by",
        }
    }

    /// The form without its article, for a label.
    fn noun(self) -> &'static str {
        match self {
            ListForm::Literal => "list",
            ListForm::BracketPattern => "list pattern",
            ListForm::ConsPattern => "cons pattern",
        }
    }

    /// The punctuation the form is written with and the verb that agrees with it, which
    /// a note opens on.
    fn punctuation(self) -> (&'static str, &'static str) {
        match self {
            ListForm::Literal => ("`[` and `]`", "are"),
            ListForm::BracketPattern => ("`[` and `]` in a pattern", "are"),
            ListForm::ConsPattern => ("`::` in a pattern", "is"),
        }
    }
}

/// Everything canonicalization can reject.
///
/// # Why only some variants carry a span
///
/// A variant carries a [`NodeSpan`] when its construction site has one in hand — it
/// is looking at a `parser::Import`, `parser::Infix`, `parser::UnionType`,
/// `parser::Function` or `parser::Exposed`, all of which the grammar gives a span.
/// Those are the variants a diagnostic can put a caret under, and today that is every
/// variant below except three: the two group variants, `EnvironmentErrors` and
/// `Many`, have no position of their own and flatten their members' labels instead;
/// and `InvalidTupleSize` carries none for an unrelated reason — see its own doc
/// comment. Writing `NodeSpan::none()` into a variant that lacks a real position
/// would say "this error has a position we happen not to know", which is a lie;
/// leaving the field off says "this error has nowhere to point", which is true, and
/// the reporter renders it as message-plus-notes with no caret.
#[derive(Debug)]
pub enum Error {
    /// A name in the `module … exposing (…)` header that this module does not declare,
    /// and where that name was written (`ERR-9`).
    ///
    /// The modules are the ones an import took the name from, when the name is in scope
    /// through an import: `notes` says so, since the label alone ("not declared
    /// anywhere in this module") reads as wrong beside the `import` line that names it
    /// (`ERR-24`). Each carries whether the file wrote that `import` or the default
    /// import list supplied it, so the note does not send the reader looking for a line
    /// they never wrote (`ERR-30`). Two or more are a value two imports both bring in;
    /// the list is empty for a name nothing brought in, and for a type, class or
    /// operator two imports both expose, which the raise sites do not list.
    ExportNotFound(Name, ExportType, Vec<(ModuleName, ImportOrigin)>, NodeSpan),
    /// A value exposed by this module — named explicitly in its `exposing` list,
    /// or implicitly by `exposing (..)` — whose declaration carries no type
    /// annotation (`SPEC-5`: an exposed declaration must be annotated).
    ///
    /// The first [`NodeSpan`] is where the `exposing` list names it — a real
    /// position for an explicit list, `NodeSpan::none()` for `exposing (..)`,
    /// which names nothing individually and so has no per-value span to point
    /// at (`parser::Exposing::Open` carries none at all). The second is the
    /// declaration's own span, always real: `labels()` falls back to it as the
    /// primary label when the first is absent, rather than pointing nowhere.
    ExportedValueNotAnnotated(Name, NodeSpan, NodeSpan),
    EnvironmentErrors(Vec<EnvError>),
    /// (infix, function), and where the `infix` declaration was written
    InfixReferenceInvalidValue(Name, Name, NodeSpan),
    /// The function an `infix` declaration names has no type annotation
    /// ([`docs/spec/declarations.md`'s *The function is declared in the same
    /// module*](https://francois.monniot.eu/zelkova-lang/spec/declarations.html#the-function-is-declared-in-the-same-module)):
    /// the operator, the function, the `infix` declaration's span and the function's. Not
    /// raised for a function the `exposing` header reaches, which is
    /// [`ExportedValueNotAnnotated`](Error::ExportedValueNotAnnotated).
    InfixFunctionNotAnnotated(Name, Name, NodeSpan, NodeSpan),
    /// A value a derivation of an exposed class names, which the module does not expose,
    /// has no type annotation ([*What a derivation may
    /// name*](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-a-derivation-may-name)):
    /// the value, the class, where the derivation names it and the declaration's span. Not
    /// raised for a value the `exposing` header names, which is
    /// [`ExportedValueNotAnnotated`](Error::ExportedValueNotAnnotated), nor for the
    /// function of an `infix` declaration, which is
    /// [`InfixFunctionNotAnnotated`](Error::InfixFunctionNotAnnotated) or, through an
    /// exposed operator, `ExportedValueNotAnnotated`.
    DerivationValueNotAnnotated(Name, Name, NodeSpan, NodeSpan),
    /// The declared type of the function an `infix` declaration names takes fewer than
    /// two arguments: the operator, the function, the arguments it does take, the `infix`
    /// declaration's span and the annotation's (a class member's signature).
    InfixFunctionNotBinary(Name, Name, usize, NodeSpan, NodeSpan),
    /// A second `infix` declaration of one operator in a module
    /// ([`docs/spec/declarations.md`'s *An operator has one `infix`
    /// declaration*](https://francois.monniot.eu/zelkova-lang/spec/declarations.html#an-operator-has-one-infix-declaration)):
    /// the operator, the second declaration's span and the first's. The first declaration
    /// is the one the module keeps; the second is not recorded. An operator declared three
    /// times gives two of these, each naming the first. A first declaration whose function
    /// does not exist still counts as the first, so it gives an `InfixReferenceInvalidValue`
    /// and its repeat an `InfixDeclaredTwice`; the repeat's own function is not checked.
    InfixDeclaredTwice(Name, NodeSpan, NodeSpan),
    /// Infix re-association (`reassociate_infix_chain`) found two adjacent
    /// operators of equal precedence that do not agree how to group: the left
    /// one, the right one, and the ambiguous pair's own span — from the left
    /// operator through the right one.
    ///
    /// Three shapes reach this, and [`PhaseError::message`] says which:
    /// `left.name == right.name` is one `infix non` operator chained with
    /// itself (`a == b == c`); either side being `infix non` against a
    /// different operator is a non-associative operator that does not chain at
    /// all (`a < b > c`); and a `left` against a `right` is the genuine
    /// disagreement about which side groups first (`a << b >> c`).
    AmbiguousOperatorPrecedence(AmbiguousOperator, AmbiguousOperator, NodeSpan),
    BindingPatternsInvalidLen(NodeSpan),
    /// A `module foreign` facade declaring a body: the declaration's name, the span of its
    /// first clause, and where its signature was, which is [`NodeSpan::none`] when it has
    /// none. The first clause's span starts at its first parameter and leaves the name out
    /// (`x = x` for `f x = x`, `= 1` for a constant).
    ///
    /// [Foreign interoperability](https://francois.monniot.eu/zelkova-lang/spec/interop.html) lets a facade hold signatures
    /// only, the code behind each being its companion's. One error for a declaration,
    /// whatever its clauses, since it is the declaration that is not allowed in a facade.
    FacadeBindingDeclared(Name, NodeSpan, NodeSpan),
    /// A declaration of no parameters written as more than one clause: its name, and where
    /// the repeated clause and the first were written. One error per repeated clause, each
    /// naming the first, so a name written three times is two.
    ///
    /// [Declarations](https://francois.monniot.eu/zelkova-lang/spec/declarations.html#clauses) gives a declaration of no
    /// parameters exactly one clause: a second clause would be one no value can reach,
    /// and a repeated bare name is the commonest way to write one twice by accident.
    ParameterlessClauseRepeated(Name, NodeSpan, NodeSpan),
    /// A clause of a declaration of several that stands apart from the clause before it:
    /// the declaration's name, where the stray clause was written, and where each of the
    /// declaration's other clauses was.
    ///
    /// [Declarations](https://francois.monniot.eu/zelkova-lang/spec/declarations.html#the-clauses-stand-together) makes a
    /// declaration's clauses consecutive, with nothing between them but blank lines and
    /// comments, because their order decides which is tried first. One error for each
    /// clause that does not directly follow the one before it, so a declaration split in
    /// two places is two errors, and the clauses that do follow it are not blamed.
    /// Whatever stands between, even the declaration's own annotation, makes them apart.
    /// A `let` binding's clauses are held to the same rule among the `let`'s bindings
    /// ([*`let … in`*](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#let--in)).
    ClauseStandsApart(Name, NodeSpan, Vec<NodeSpan>),
    /// A name annotated more than once: the name, where the repeated annotation was
    /// written, and where the first was. One error for each annotation after the first,
    /// each naming the first, so a name annotated three times is two.
    ///
    /// [Where an annotation goes](https://francois.monniot.eu/zelkova-lang/spec/types.html#where-an-annotation-goes) gives a
    /// declaration at most one annotation, so what its type is has one answer.
    AnnotationRepeated(Name, NodeSpan, NodeSpan),
    /// An annotation that is not written on the line directly above the declaration, or the
    /// `let` binding, it annotates: the name, where the annotation was written, and where
    /// the first clause was, its name included.
    ///
    /// [Where an annotation goes](https://francois.monniot.eu/zelkova-lang/spec/types.html#where-an-annotation-goes) puts
    /// the annotation directly above its declaration with nothing between them: not another
    /// declaration, or in a `let` another binding, not a comment, not a blank line. A
    /// comment after the annotation on its own line is a comment between them. An
    /// annotation written below its declaration is this error too.
    AnnotationApart(Name, NodeSpan, NodeSpan),
    /// A declaration with a type annotation and no body, and where the annotation
    /// was written — which is the only part of it there is to point at.
    NoBindings(NodeSpan),
    /// A name used as a value that nothing in scope declares, where it was
    /// written — the identifier alone, not the declaration around it — and,
    /// when one name in scope is a close enough typo-distance match, a
    /// suggestion for what was meant (`ERR-7`).
    ///
    /// The name is the one the message reports. For a name the user wrote (see
    /// `reported_name`) it is the spelling as written when qualified (`Widget.label`,
    /// or `W.label` under `import Widget as W`), and the name under this module when
    /// unqualified (`Main.label`), where the module being checked is the one that was
    /// asked; in that case it is a spelling, not an identity, and carries no package.
    /// The exception is an operator whose imported backing function has no type: the
    /// user wrote an operator, so the name is the function under the module that
    /// declares it (`Lib.add`), whatever alias the import gave that module.
    VariableNotFound(Name, NodeSpan, Option<Name>),
    /// A qualified name, of a value, of a constructor or of a type, whose prefix is no import's
    /// qualifier: the module it names is not imported, is imported under an alias and
    /// written by its own name, or is the module being checked, which does not import
    /// itself. Carries the prefix as written, where the whole qualified name was written
    /// — the caret goes under all of it, since the prefix alone has no span of its own —
    /// and which of those three it is ([`PrefixMiss`]), with a suggestion for the module
    /// that was meant when it is the first and one qualifier in scope is a close enough
    /// typo-distance match.
    ///
    /// The prefix is what failed, so this is what is reported instead of
    /// [`Error::VariableNotFound`], [`Error::VariantNotFound`] or [`Error::TypeNotFound`];
    /// those stay for a qualified name whose prefix does resolve and whose module exposes
    /// no such member.
    ModuleNotImported(Name, NodeSpan, PrefixMiss),
    /// A name exposed unqualified by more than one imported module, and where it
    /// was used. Each candidate module is paired with where the name is declared
    /// there — `Some` when that module's `Interface` knows both its file and the
    /// declaration's span, `None` for a hand-built interface (a test) or one built
    /// before its module's file was known (`ERR-5`) — and with whether that import
    /// was written by the module under check or supplied by [the default import
    /// list](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports), which a default
    /// entry participates in exactly as a written import does
    /// (`SPEC-32`/[`DEC-15`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md)); the note calls out
    /// a default contributor as implicit.
    AmbiguousVariables(
        Name,
        Vec<(ModuleName, Option<super::SourceSpan>, ImportOrigin)>,
        NodeSpan,
    ),
    /// A constructor used in an expression or a pattern that nothing in scope
    /// declares, where it was written, and an optional "did you mean …?"
    /// suggestion (`ERR-7`). The name is the one the message reports, as for
    /// [`Error::VariableNotFound`].
    ///
    /// The last field is `true` when the name is a bare one that is also a qualifier an
    /// import put in scope (`Maybe` after `import Maybe`, or `M` after `import Maybe as
    /// M`): a module is no constructor, so the user wrote a module name where a
    /// constructor goes, which [`PhaseError::notes`] says (`ERR-19`).
    VariantNotFound(Name, NodeSpan, Option<Name>, bool),
    /// A list literal or a list pattern, where it was written, in a module where `List` —
    /// the union a literal builds and a pattern matches ([`scalars::LIST`]) — is not in
    /// reach: no import of `std/core`'s `List` module, written or default, brought it in.
    ListUnavailable(NodeSpan, ListForm),
    /// A list literal or a list pattern, where it was written, in a module where `List` is
    /// in reach but its declaration has no constructor of the name and arity the form is
    /// read with: the constructor's name and the number of arguments it must take. The
    /// `List` of a `zelkova-core` fork that declares other variants is the one source of
    /// it.
    ListConstructorMissing(NodeSpan, &'static str, usize, ListForm),
    /// A prefix negation, `-e`, in a module where `Basics` — the module that declares the
    /// function a negation applies ([`scalars::NEGATE`]) — is not in reach: no import of
    /// `std/core`'s `Basics`, written or default, brought it in, and the module is not
    /// `Basics` itself. The span is the `-` alone.
    NegateUnavailable(NodeSpan),
    /// A prefix negation, `-e`, in a module where `Basics` is in reach — imported under any
    /// alias and exposing anything, or the module itself — but declares no `negate`. The
    /// `Basics` of a `zelkova-core` fork that leaves it out is the one source of it. The
    /// span is the `-` alone.
    NegateMissing(NodeSpan),
    /// A constructor exposed unqualified by more than one imported module, and where it
    /// was written, in an expression or a pattern. Each candidate is paired as in
    /// [`Error::AmbiguousVariables`]; the declaration a constructor is located by is the
    /// `type` declaration it is a variant of, since a variant has no span of its own.
    AmbiguousVariants(
        Name,
        Vec<(ModuleName, Option<super::SourceSpan>, ImportOrigin)>,
        NodeSpan,
    ),
    /// A type exposed unqualified by more than one imported module, and where it was
    /// written, in a type expression or the head of an instance. Each candidate is paired as
    /// in [`Error::AmbiguousVariables`], with the span of its `type` declaration.
    AmbiguousTypes(
        Name,
        Vec<(ModuleName, Option<super::SourceSpan>, ImportOrigin)>,
        NodeSpan,
    ),
    /// A class exposed unqualified by more than one imported module, and where it was
    /// written, as a constraint in an annotation's context or as the head of an instance.
    /// Each candidate is paired as in [`Error::AmbiguousVariables`], with the span of its
    /// `class` head.
    AmbiguousClasses(
        Name,
        Vec<(ModuleName, Option<super::SourceSpan>, ImportOrigin)>,
        NodeSpan,
    ),
    /// An operator exposed by more than one imported module, and where it was written. Each
    /// candidate is paired as in [`Error::AmbiguousVariables`], with the span of its `infix`
    /// declaration.
    ///
    /// An operator has no qualified spelling, so this is the one ambiguity whose fix is
    /// an edit to an `import` line, and the diagnostic says so.
    AmbiguousOperators(
        Name,
        Vec<(ModuleName, Option<super::SourceSpan>, ImportOrigin)>,
        NodeSpan,
    ),
    /// A tuple type, pattern or expression had a size other than 2 or 3 (the
    /// only sizes the language supports).
    ///
    /// Nothing constructs this today, and it is kept deliberately. Both ASTs
    /// now hold their tuples in [`Tuple`], which cannot represent another
    /// arity, and the grammar has one production per arity — so a bad tuple is
    /// a parse error and never reaches canonicalization. This variant is the
    /// designated rejection path should a future source of tuples (a REPL, a
    /// desugaring pass) build one from a list.
    InvalidTupleSize(usize),
    /// A class head that is not an uppercase name applied to exactly one type variable,
    /// and where the head was written, context excluded.
    InvalidClassHead(NodeSpan),
    /// A class declared where a type or an earlier class of the module already has its
    /// name, the two sharing [one namespace](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html#namespaces):
    /// the name, which kind of declaration had it first, the class's head line and the
    /// other declaration's.
    ClassNameTaken(Name, NameTakenBy, NodeSpan, NodeSpan),
    /// A class name — a superclass, an instance's class, a constraint in an instance's
    /// or an annotation's context — that nothing in scope declares: the name as
    /// written, and the constraint or the instance head it was written in.
    ClassNotFound(Name, NodeSpan),
    /// A constraint in a class head, an instance's context or an annotation's context
    /// whose argument is not one type variable, and the constraint's span.
    ConstraintNotOnVariable(NodeSpan),
    /// A constraint in a class head or an instance's context on a type variable the head
    /// does not bind: the variable, and where it was written.
    ConstraintVariableUnbound(Name, NodeSpan),
    /// A constraint in an annotation's context on a type variable the annotation's type
    /// does not mention, so no caller could say which type it meant: the variable, and
    /// where it was written.
    ConstraintVariableNotInType(Name, NodeSpan),
    /// A member signature written with a context of its own: the member, and the
    /// context's span. A member signature carries no constraint.
    MemberConstrained(Name, NodeSpan),
    /// A member signature marked `unsafe`, which only a facade signature may be: the
    /// member, and the signature's span, which starts at the word.
    MemberUnsafe(Name, NodeSpan),
    /// A member signature that never mentions the class variable, so no use of it could
    /// say which instance it meant: the member, the class, the class variable, and the
    /// signature's span.
    MemberMissesClassVariable(Name, Name, Name, NodeSpan),
    /// Two member signatures of one name in one class: the name, the second signature's
    /// span and the first's.
    MemberDeclaredTwice(Name, NodeSpan, NodeSpan),
    /// A member whose name another value of the module already has — a top-level
    /// declaration, or a member of another of its classes. A member is a top-level
    /// value of the module declaring its class. Carries the member, its class, the
    /// other class when the other is a member, the member's signature span and the
    /// other declaration's.
    MemberNameTaken(Name, Name, Option<Name>, NodeSpan, NodeSpan),
    /// A member named on its own in its module's `exposing` list, where it is exposed
    /// with its class or not at all: the member, its class, and the entry's span.
    MemberExposedAlone(Name, Name, NodeSpan),
    /// `Name(..)` in a module's `exposing` list naming one of its classes, which has no
    /// constructors: the class, and the entry's span.
    ClassExposedWithConstructors(Name, NodeSpan),
    /// An instance head that is not one of the forms
    /// [a head may take](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-an-instance-is-declared-for):
    /// what is wrong with it, and the span of the part that is.
    InvalidInstanceHead(InstanceHeadProblem, NodeSpan),
    /// An instance binding that names no member of the class: the binding's name, the
    /// class, and the binding's span.
    InstanceBindingNotMember(Name, Name, NodeSpan),
    /// A member of the class no binding of the instance defines: the member, the class,
    /// and the instance's head line.
    InstanceMemberMissing(Name, Name, NodeSpan),
    /// A member an instance binds twice: the member, the second binding's span and the
    /// first's.
    InstanceMemberBoundTwice(Name, NodeSpan, NodeSpan),
    /// An instance declared in a module that declares neither its class nor its head's
    /// type ([the orphan rule](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#where-an-instance-may-be-declared)):
    /// the instance's class and head, and its head line. The class and a declared head
    /// type each carry the module that declares them, which the message names.
    OrphanInstance(Box<InstanceName>, NodeSpan),
    /// A second instance of one class for one head name: that class and head, the
    /// second instance's head line, and where the first was declared.
    DuplicateInstance(Box<InstanceName>, NodeSpan, DeclarationSite),
    /// An instance of a class with a superclass, with no instance of the superclass for
    /// the same head name in scope: the instance's class and head, the superclass, and
    /// the instance's head line.
    MissingSuperclassInstance(Box<InstanceName>, QualName, NodeSpan),
    /// A `derived` in a class body for a name the class does not declare as a member: the
    /// name as written, the class, and where `derived name` was written.
    DerivationForNonMember(Name, Name, NodeSpan),
    /// A second `derived` for a member that has one: the member, the second derivation's
    /// span and the first's. A member has at most one.
    DerivationRepeated(Name, NodeSpan, NodeSpan),
    /// A derivation for a member whose signature cannot carry one: the member, what is
    /// wrong with the signature, where `derived member` was written and where the
    /// member's signature was.
    DerivationSignature(Name, DerivationSignatureProblem, NodeSpan, NodeSpan),
    /// A derivation without a binding its member's signature calls for: the binding, the
    /// member, and where `derived member` was written.
    DerivationBindingMissing(Name, Name, NodeSpan),
    /// A binding in a derivation that its member's signature does not call for: the
    /// binding, the member, the bindings the derivation takes, and the binding's span.
    DerivationBindingUnexpected(Name, Name, Vec<Name>, NodeSpan),
    /// A binding written twice in one derivation: the binding, the member, the second
    /// one's span and the first's.
    DerivationBindingRepeated(Name, Name, NodeSpan, NodeSpan),
    /// A binding in a derivation written with more parameters than the walk supplies it
    /// and the member's answer takes: the binding, the member, how many parameters it may
    /// take, and the binding's span. What it may take is the walk's own and one for each
    /// arrow of the member's `R`.
    DerivationBindingTakesTooMany(Name, Name, usize, NodeSpan),
    /// A class that derives some of its members and not the rest: the class, the members
    /// left out, and the class's head line.
    DerivationIncomplete(Name, Vec<Name>, NodeSpan),
    /// An instance asking to be derived for a class that is not derivable — one whose
    /// members do not all carry a derivation: the class, and the word `derived`.
    DerivedInstanceNotDerivable(Name, NodeSpan),
    /// A `derived` instance for a type with no shape for a walk to read: what is wrong, and
    /// the word `derived`.
    DerivedInstanceNoShape(DerivedShapeProblem, NodeSpan),
    /// A `derived` instance for a type holding an argument with no instance of the
    /// class: which argument, and the word `derived`.
    DerivedInstanceRequires(Box<DerivedRequirement>, NodeSpan),
    /// A context written on a `derived` instance that does not provide a constraint the
    /// type's arguments need: which constraint, the written context's span and the word
    /// `derived`.
    DerivedInstanceContextTooNarrow(Box<DerivedContextGap>, NodeSpan, NodeSpan),
    /// A type name applied to the wrong number of arguments: the name, its
    /// declaration's own arity, the number of arguments actually written, and
    /// `tpe.span` — the whole application, so the caret covers every argument
    /// along with the name (`BUG-17`).
    TypeArityMismatch(Name, usize, usize, NodeSpan),
    /// A constructor pattern that gives a number of argument patterns other than the one
    /// its `type` declaration gave the constructor: the constructor, the declared count,
    /// the given count, and the pattern's span, which covers the constructor and its
    /// arguments.
    ConstructorArityMismatch(QualName, usize, usize, NodeSpan),
    /// A type name written in a type expression that nothing in scope declares:
    /// the name exactly as it was written, and `tpe.span` — the application, so
    /// the caret covers the name along with whatever it was applied to.
    ///
    /// The declarations of the module under check are in scope here as much as
    /// its imports are, so this is a name neither half offers. Only the
    /// `TypeKind::Unqualified` arm of `Type::from_parser_type` and an instance head
    /// raise it: a type *variable* arrives as `TypeKind::Variable` and is bound by the
    /// annotation it appears in, so it resolves through nothing and cannot
    /// reach here. A qualified name whose prefix qualifies no import is
    /// [`Error::ModuleNotImported`] instead (`ERR-26`); this is what a qualified name
    /// whose prefix is live and whose module declares no such type gets.
    ///
    /// The third field is an optional "did you mean …?" suggestion, the nearest
    /// type name in scope by `suggest_name` (`ERR-15`).
    TypeNotFound(Name, NodeSpan, Option<Name>),
    /// Something other than a constructor name and its arguments written in a
    /// `type` declaration's variant position: what was written there, and that
    /// variant's own span rather than the declaration's, so the caret sits under
    /// the offending variant alone (`BUG-18`).
    InvalidVariant(InvalidVariantKind, NodeSpan),
    /// A type variable a variant uses that its `type` declaration does not bind
    /// ([`docs/spec/name-resolution.md`'s *Type
    /// variables*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html#type-variables)): the variable, the
    /// type the declaration declares, and the variant's own span. A variant using several
    /// unbound variables gives one of these for each, all at the variant's span.
    VariantVariableUnbound(Name, Name, NodeSpan),
    /// An opaque scalar's `type` declaration — `Basics.Int`, `Basics.Float`,
    /// `Char.Char` or `String.String` — whose body is something other than
    /// exactly its own name with no arguments (`LANG-59`,
    /// [`DEC-15` decision
    /// 2](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md#2--a-scalar-type-is-declared-in-zelkova-and-an-opaque-ones-declaration-names-itself)).
    /// Nothing in the language constructs or inspects a value of one of these
    /// four, so the declaration exists to be read rather than built from, and a
    /// body naming anything else — a different type, extra variants, arguments —
    /// would describe a representation the language does not have.
    ///
    /// Carries the declaration's qualified name and the whole declaration's span
    /// (`tpe.span`), the same position [`Error::InvalidVariant`] would rather than
    /// a per-variant one — the check runs on the shape of the whole variant list,
    /// not on one variant that is wrong among otherwise-good ones.
    InvalidScalarDeclaration(QualName, NodeSpan),
    /// A second `type` declaration of one name in a module
    /// ([`docs/spec/name-resolution.md`'s *A name is declared at
    /// most once*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html#a-name-is-declared-at-most-once)):
    /// the name, the second declaration's span and the first's. The first declaration is
    /// the one the module keeps, so its constructors still resolve; the second is not
    /// canonicalized. A name declared three times gives two of these, each naming the
    /// first.
    TypeDeclaredTwice(Name, NodeSpan, NodeSpan),
    /// Type aliases that name themselves, directly or through each other: each one of the
    /// cycle with where it was declared, in source order. Never empty.
    RecursiveAlias(Vec<(Name, NodeSpan)>),
    /// A type variable to the right of a type alias's `=` that the alias does not take:
    /// the variable, the alias, and where the right-hand side was written.
    AliasVariableUnbound(Name, Name, NodeSpan),
    /// An `exposing` entry `T(..)` naming a type alias, which has no constructors: the
    /// alias and the entry.
    AliasExposedWithConstructors(Name, NodeSpan),
    /// A value, type, constructor, operator or class this module declares that one or more
    /// of its imports also bring in unqualified ([*A top-level name comes from exactly one
    /// place*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html#a-top-level-name-comes-from-exactly-one-place)):
    /// the name, which of those it is, the declaration's span, and every import that
    /// supplies it.
    ///
    /// A class member is a value of this module, and is reported as one. A class shares the
    /// types namespace, so a declared type is also checked against an imported class and a
    /// declared class against an imported type, and is reported under its own kind. A constructor is
    /// reported against its variant, and a type whose own name is free is not reported for
    /// the constructor it has that collides. `imports` is never empty, and has more than one
    /// entry when several imports expose the name. Only an `import` the module wrote is
    /// one of them: a name the default import list supplies is replaced by the declaration
    /// without an error. The module keeps its own declaration, so a use of the name
    /// resolves to it and this is the only error the name causes.
    DeclarationClashesWithImport {
        name: Name,
        kind: ClashKind,
        declaration: NodeSpan,
        imports: Vec<ImportedName>,
    },
    /// Something other than a constraint written in front of an annotation's
    /// `=>`: what was written, and that piece's own span — one constraint of a
    /// parenthesised list rather than the whole context, so the caret sits under
    /// the part that is wrong.
    ///
    /// The grammar parses each element of a context as a type (see
    /// `parser::Context`), so every shape a type can take arrives here;
    /// `validate_context` is what narrows each one to a constraint.
    InvalidConstraint(InvalidConstraintKind, NodeSpan),
    /// A label given to two fields of one record type, record, update or record
    /// pattern: the label, which of the four forms it was found in, where the repeat
    /// was written and where the first field with that label was. Both spans are the
    /// label's alone, so the primary caret sits under the repeat and a secondary one
    /// under the first.
    ///
    /// [Records](https://francois.monniot.eu/zelkova-lang/spec/records.html) makes it an error in all four, once
    /// where it states it for [a record type](https://francois.monniot.eu/zelkova-lang/spec/records.html#the-type),
    /// [a record](https://francois.monniot.eu/zelkova-lang/spec/records.html#building-a-record),
    /// [an update](https://francois.monniot.eu/zelkova-lang/spec/records.html#updating-a-record) and
    /// [a record pattern](https://francois.monniot.eu/zelkova-lang/spec/records.html#record-patterns): a record type is
    /// a set of fields, a record and an update say each field's value once, and a
    /// record pattern says once what each field it names is matched against. One error
    /// per repeat, each naming the first, so a label written three times is two.
    RepeatedLabel(Name, RecordForm, NodeSpan, NodeSpan),

    // Binding module
    InfixDeclared(Name, NodeSpan),
    TypeDeclared(Name, NodeSpan),
    /// A `class` declaration in a `module foreign` facade, which holds signatures only:
    /// the class's head line.
    ClassDeclared(NodeSpan),
    /// An `instance` declaration in a `module foreign` facade: its head line.
    InstanceDeclared(NodeSpan),
    NoTypeInBinding(Name, NodeSpan),
    /// An annotation outside a `module foreign` facade was marked `unsafe`: the
    /// name it annotates, and the annotation's span — which the grammar takes
    /// from the modifier, so the caret starts on the word itself.
    ///
    /// `unsafe` asserts something about the companion behind a facade signature
    /// (`LANG-53`, [`DEC-12`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-12.md)). There is no
    /// companion behind an ordinary declaration for it to be a claim about, and
    /// accepting the word there would make it mean nothing in half the places it
    /// can be written.
    UnsafeOutsideFacade(Name, NodeSpan),
    /// A `module foreign` facade signature naming a type variable or a
    /// function type, in a parameter or in the result, once the arrows
    /// separating a facade's own parameters are stripped
    /// (`docs/spec/interop.md#what-a-facade-signature-may-not-name`): the
    /// value's name, which form was found, the constructor it was found in, and
    /// `function.annotation_span`.
    ///
    /// The constructor is the innermost one declaring the function type, as the
    /// facade's package spells it (`Spellings::spell`), when the signature does not write
    /// that type itself but names a union that holds it. A type variable is only ever
    /// written: the ones in a declaration are its own, each standing for an argument
    /// the signature wrote.
    ///
    /// The span is the whole annotation rather than the offending piece of it,
    /// because a canonical `Type` carries no span of its own — see
    /// `Type::from_parser_type`'s doc comment — and the annotation is the
    /// finest caret available without first teaching that conversion to keep
    /// per-node spans.
    FacadeTypeNotAdmitted(Name, FacadeRejectedKind, Option<Name>, NodeSpan),
    /// An unmarked `module foreign` facade signature whose result type — the
    /// last piece `facade_signature_pieces` returns, once
    /// `facade_rejection` has already accepted it — is not exactly
    /// `Task (Result Failure a)`: the value's name, and `function.annotation_span`.
    ///
    /// [An effectful facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)
    /// settles the shape: a facade declares an effect unless its signature is
    /// marked [`unsafe`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-unsafe-facade), and an
    /// effectful facade's result type must be exactly `Task (Result Failure a)`.
    /// Never raised for a signature `function.marked_unsafe` — `unsafe` removes
    /// the requirement, not the boundary check itself.
    ///
    /// The span is the whole annotation rather than the offending piece of it,
    /// for the same reason [`Error::FacadeTypeNotAdmitted`] uses it — a
    /// canonical `Type` carries no span of its own.
    FacadeResultNotEffect(Name, NodeSpan),
    /// `Task` named anywhere in a `module foreign` facade signature other than
    /// the whole of an unmarked facade's result: the value's name, the constructor
    /// holding it when it is a union's declaration that names it, as in
    /// [`Error::FacadeTypeNotAdmitted`], and `function.annotation_span`.
    ///
    /// [An effectful facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)
    /// confines `Task` to that one position — never as an argument, and never
    /// nested inside another type, whether or not the signature is marked
    /// [`unsafe`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-unsafe-facade). `Task` is
    /// recognised by the qualified name of its declaration
    /// (`is_task_declaration`) and never by spelling, so a module's own type
    /// named `Task` is an ordinary union here, not this.
    ///
    /// The span is the whole annotation, as [`Error::FacadeTypeNotAdmitted`]'s
    /// is.
    FacadeTaskMisplaced(Name, Option<Name>, NodeSpan),
    /// A `module foreign` facade signature written with a constraint context:
    /// the value's name, and the context's span.
    ///
    /// A facade is monomorphic — its signature names the types the code behind
    /// it really handles ([Type
    /// classes](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#a-constrained-function-may-not-be-a-foreign-facade),
    /// [`DEC-2` decision 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-2.md)) — and a constrained
    /// function is specialised per instance out of a body a facade does not have.
    /// Reported whatever the context's shape, a well-formed one included.
    FacadeConstrained(Name, NodeSpan),

    /// A parameterless binding that depends on itself — [evaluation
    /// semantics](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-may-not-depend-on-itself):
    /// such a binding is evaluated once, before the program runs, after everything it
    /// depends on, and a cycle through it describes no such order. *Depends on* is
    /// transitive mention: the declarations its body mentions, the ones *their* bodies
    /// mention, and so on, through functions as well as parameterless bindings — see
    /// `dependency_graph`.
    ///
    /// One entry per member of the cycle — every declaration of one strongly-connected
    /// component of that graph — each carrying its own declaration's span
    /// (`Value::span()`) and whether it is a function. Length 1 for a parameterless
    /// binding that mentions itself (`x = x`), length 2 or more for a cycle running
    /// through several declarations (`a = b` beside `b = a`, or `a = f 1` beside `f x =
    /// a`). `check_self_dependency` orders the members parameterless bindings first,
    /// then functions, each group by name, so the first entry is always a parameterless
    /// binding and the order is not an artifact of traversal. `labels()` gives that first
    /// entry the primary label and every other entry a secondary one.
    ///
    /// A cycle of functions only is never reported: a function's value exists before its
    /// body runs, so `f n = f n` and mutual recursion between two functions are untouched
    /// by this check.
    SelfDependency(Vec<CycleMember>),
    /// A name one `let` binds twice — by two bindings, by two variables of its
    /// destructuring patterns, or by two annotations — with where the second and the
    /// first were written.
    LetNameRepeated(Name, NodeSpan, NodeSpan),
    /// A name one binding position of a declaration or a `case` branch binds twice — within
    /// one pattern, a lambda's parameter included, or across the parameters of one declaration —
    /// with where the repeat and the first occurrence were written. One error per repeat, each
    /// naming the first, so a name written three times is two.
    ///
    /// [Patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#a-pattern-binds-each-name-once) makes every
    /// variable of one pattern position distinct, and a declaration's parameters one
    /// position between them. A `let`'s own bindings are held to the same rule by
    /// [`Error::LetNameRepeated`].
    PatternNameRepeated(Name, NodeSpan, NodeSpan),
    /// A destructuring `let` binding whose pattern can fail to match, and where the part
    /// of it that can fail was written: a literal, or a constructor of a union with other
    /// constructors.
    RefutableLetPattern(NodeSpan),
    /// A lambda's parameter whose pattern can fail to match, and where the part of it that
    /// can fail was written, as in [`RefutableLetPattern`](Error::RefutableLetPattern).
    RefutableLambdaPattern(NodeSpan),
    /// An annotation on a `let` binding that writes a context, which it cannot have
    /// ([*`let … in`*](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#let--in)), and where the annotation
    /// was written. A type variable in one is accepted.
    LetAnnotationContext(Name, NodeSpan),
    /// An annotation on a `let` binding, of a name that a destructuring pattern of the same
    /// `let` binds and no value or function binding does, with where the annotation was
    /// written and where the pattern was. A pattern's variables are not annotated one by one.
    LetAnnotationOfPatternVariable(Name, NodeSpan, NodeSpan),

    // Utility error
    Many(Vec<Error>),
}

/// One declaration of a cycle [`Error::SelfDependency`] reports.
#[derive(Debug, Clone)]
pub struct CycleMember {
    pub name: Name,
    /// Where the declaration was written, as `Value::span()` gives it: the whole of it when
    /// its annotation and bindings stand together, and one piece of it when they stand apart.
    pub span: NodeSpan,
    /// Whether the declaration names a parameter. A cycle is only ever reported when it
    /// holds at least one member for which this is `false`.
    pub function: bool,
}

/// What was written where a `type` declaration expected a variant — see
/// [`Error::InvalidVariant`].
///
/// A variant is a constructor name followed by zero or more type arguments, and
/// nothing else. The grammar does not enforce that: it parses a variant list with
/// the general `Type` production, so every shape a type expression can take reaches
/// `do_types`. This enum names the five that are not a variant, one per remaining
/// [`parser::TypeKind`], so each can say what it is in the words of the source.
#[derive(Debug, PartialEq, Clone)]
pub enum InvalidVariantKind {
    /// A name beginning with a lowercase letter, which the grammar reads as a type
    /// variable — `type Colour = red`, and a mistyped constructor name along with
    /// it. Carries the name so the message can quote it.
    LowercaseName(Name),
    /// A tuple type — `type Pair = (Int, Int)`.
    Tuple,
    /// The unit type — `type Nothing = ()`.
    Unit,
    /// A function type — `type Wrapper = Wrap Int -> Int`. The arrow is the *whole*
    /// variant rather than a suffix of it, `Wrap Int` being its left operand, so
    /// there is no constructor here to keep either.
    Arrow,
    /// A record type — `type Point = { x : Int }`. A record type is declared by no
    /// `type` declaration; one may sit inside a variant, `Point { x : Int }`.
    Record,
}

/// What was written in front of `=>` in place of a constraint — see
/// [`Error::InvalidConstraint`].
///
/// A constraint is an uppercase name applied to one or more type arguments, and a
/// context is one constraint or a parenthesised, comma-separated list of them
/// ([`parser::Context`]). This names every other shape an element of that list can
/// take, one per remaining [`parser::TypeKind`] case.
#[derive(Debug, PartialEq, Clone)]
pub enum InvalidConstraintKind {
    /// A type variable on its own — `a => a`.
    Variable(Name),
    /// An uppercase name with no argument — `Int => a`, and so each half of
    /// `(Int, Char) => a`. Carries the name so the message can quote it.
    Unapplied(Name),
    /// A function type — `Int -> Int => a`.
    Arrow,
    /// A tuple inside the parenthesised list — `((Eq a, Eq b), Eq c) => a`. The
    /// parser reads the outermost parentheses as the list, so only a tuple nested
    /// in it reaches here.
    Tuple,
    /// The unit type — `() => a`.
    Unit,
    /// A record type — `{ x : a } => a`.
    Record,
}

/// Which kind of name a declaration that [clashes with an
/// import](Error::DeclarationClashesWithImport) gives: the five tables an unqualified import
/// can put a name in.
#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub enum ClashKind {
    /// A function or a class member.
    Value,
    /// A `type` declaration.
    Type,
    /// A variant of a `type` declaration.
    Constructor,
    /// An operator an `infix` declaration gives a precedence.
    Operator,
    /// A `class` declaration.
    Class,
}

/// One import that brings a clashing name in — see
/// [`Error::DeclarationClashesWithImport`].
#[derive(Debug, Clone, PartialEq)]
pub struct ImportedName {
    /// The module the name was taken from.
    pub module: ModuleName,
    /// The qualifier the `import` line registers for `module`: its alias when it wrote one,
    /// the module's own name otherwise ([*Name
    /// resolution*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html)). It is what a qualified spelling
    /// of the imported name starts with.
    pub qualifier: Name,
    /// Where that module declared it: `Some` when its `Interface` knows both its file and
    /// the declaration's span, `None` for a hand-built interface (`ERR-5`).
    pub declared: Option<super::SourceSpan>,
    /// Where this module's own text brought it in.
    pub via: ImportedVia,
}

/// How a module's text brought an imported name in unqualified.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ImportedVia {
    /// The `exposing` entry that names it.
    Entry(NodeSpan),
    /// An `import` line that wrote `exposing (..)`, which brings in every name and has no
    /// entry of its own to point at.
    Line(NodeSpan),
    /// An `import` line whose list has no entry for the name, because a class the list
    /// does name brought it in: a class's members arrive with the class.
    Class(NodeSpan),
    /// The `T(..)` entry of a type that has the constructor: an entry that does not spell
    /// the constructor, but brings in it and every other constructor of `T` with the type.
    Constructors(NodeSpan),
}

/// What had a class's name first — see [`Error::ClassNameTaken`].
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum NameTakenBy {
    /// A `type` declaration of the same module.
    Type,
    /// An earlier `class` declaration of the same module.
    Class,
}

/// What is wrong with an instance head — see [`Error::InvalidInstanceHead`].
///
/// A head is a class name applied to one type, and that type is a declared type applied
/// to distinct variables, a tuple of distinct variables, or `()`.
#[derive(Debug, PartialEq, Clone)]
pub enum InstanceHeadProblem {
    /// Something other than a class name applied to a type — `instance a where`.
    NotAClass,
    /// The class applied to some number of types other than one — `instance Eq Int Char`.
    ClassApplied(usize),
    /// A bare type variable — `instance Eq a`.
    Variable(Name),
    /// A function type — `instance Eq (a -> b)`.
    Function,
    /// A record type.
    Record,
    /// An argument of the head's type that is not a type variable — `Int` in
    /// `instance Eq (Maybe Int)`.
    ArgumentNotVariable,
    /// A variable the head already bound — the second `a` of `instance Eq (Pair a a)`.
    RepeatedVariable(Name),
}

/// The two forms [What a facade signature may not
/// name](https://francois.monniot.eu/zelkova-lang/spec/interop.html#what-a-facade-signature-may-not-name)
/// rejects — see [`Error::FacadeTypeNotAdmitted`].
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum FacadeRejectedKind {
    /// A type variable, which excludes no value: there is nothing for a
    /// runtime predicate to decide.
    Variable,
    /// A function type, wherever it is found — as the signature's own result,
    /// nested inside a parameter, a tuple or a union's argument, or held by a
    /// constructor of a union the signature names.
    Function,
}

/// Canonicalization errors name source constructs — a value, a type, an operator —
/// so their messages can be written in the same words the user wrote.
///
/// The variants whose construction site had a declaration in hand also point at it;
/// see the enum's own documentation for why the others do not.
impl PhaseError for Error {
    fn message(&self) -> String {
        match self {
            Error::ExportNotFound(name, tpe, _, _) => format!(
                "`{}` is exposed by this module but no {} of that name is declared in it",
                name,
                export_type_noun(tpe)
            ),
            Error::ExportedValueNotAnnotated(name, _, _) => format!(
                "`{}` is exposed by this module but has no type annotation",
                name
            ),
            Error::EnvironmentErrors(errors) => match errors.as_slice() {
                [only] => only.message(),
                many => format!("{} of this module's imports could not be resolved", many.len()),
            },
            Error::InfixReferenceInvalidValue(infix, function, _) => format!(
                "the infix operator `{}` is declared as `{}`, which is not a value declared in this module",
                infix, function
            ),
            Error::InfixFunctionNotAnnotated(operator, function, _, _) => format!(
                "`{}` is declared as the function of the infix operator `{}` but has no type annotation",
                function, operator
            ),
            Error::DerivationValueNotAnnotated(value, class, _, _) => format!(
                "`{}` is named by a derivation of the exposed class `{}` but has no type annotation",
                value, class
            ),
            Error::InfixFunctionNotBinary(operator, function, arguments, _, _) => format!(
                "the infix operator `{}` needs a function of two arguments, but the type of `{}` takes {}",
                operator,
                function,
                if *arguments == 0 { "none" } else { "one" }
            ),
            Error::InfixDeclaredTwice(operator, _, _) => {
                format!("the infix operator `{}` is declared twice in this module", operator)
            }
            Error::AmbiguousOperatorPrecedence(left, right, _) => {
                // Three shapes, and the everyday one is the middle: `Basics`
                // declares six operators `infix non 4`, so `a < b > c` reaches
                // here with two *different* operators that do not disagree about
                // anything — both say they do not chain. Calling that a
                // disagreement about which side groups first would name a reason
                // that is not the reason.
                if left.name == right.name {
                    format!(
                        "`{}` is declared `infix non`, so it cannot be chained with itself without parentheses to say which application comes first",
                        left.name
                    )
                } else if left.is_non_associative() && right.is_non_associative() {
                    format!(
                        "`{}` and `{}` are both declared `infix non` at the same precedence, so neither groups the other and this needs parentheses",
                        left.name, right.name
                    )
                } else if left.is_non_associative() || right.is_non_associative() {
                    let (non, other) = if left.is_non_associative() {
                        (&left.name, &right.name)
                    } else {
                        (&right.name, &left.name)
                    };

                    format!(
                        "`{}` is declared `infix non`, so it does not chain with `{}` at the same precedence without parentheses",
                        non, other
                    )
                } else {
                    format!(
                        "`{}` and `{}` have the same precedence but disagree on which side groups first, so this needs parentheses to say which one applies first",
                        left.name, right.name
                    )
                }
            }
            Error::BindingPatternsInvalidLen(_) => {
                "the arguments of this declaration do not line up with its type annotation"
                    .to_owned()
            }
            Error::FacadeBindingDeclared(name, _, _) => format!(
                "`{}` has a body, and a facade declares signatures only",
                name
            ),
            Error::ParameterlessClauseRepeated(name, _, _) => format!(
                "`{}` is written more than once, and a declaration with no parameters has one clause",
                name
            ),
            Error::ClauseStandsApart(name, _, _) => format!(
                "a clause of `{}` stands apart from the clause before it",
                name
            ),
            Error::AnnotationRepeated(name, _, _) => {
                format!("`{}` has more than one type annotation", name)
            }
            Error::AnnotationApart(name, _, _) => format!(
                "the type annotation of `{}` is not on the line directly above its declaration",
                name
            ),
            Error::NoBindings(_) => {
                "this declaration has a type annotation but no body".to_owned()
            }
            Error::VariableNotFound(name, _, _) => {
                format!("cannot find a value named `{}`", name)
            }
            Error::ModuleNotImported(module, _, PrefixMiss::NotImported(_)) => {
                format!("no module named `{}` is imported", module)
            }
            Error::ModuleNotImported(module, _, PrefixMiss::OwnModule) => {
                format!("`{}` is the name of this module, which does not import itself", module)
            }
            Error::ModuleNotImported(module, _, PrefixMiss::ImportedAs(alias)) => {
                format!("`{}` is imported as `{}`, not as `{}`", module, alias, module)
            }
            Error::AmbiguousVariables(name, _, _) => {
                format!("`{}` is exposed by several imported modules", name)
            }
            Error::VariantNotFound(name, _, _, _) => {
                format!("cannot find a type constructor named `{}`", name)
            }
            Error::ListUnavailable(_, form) => format!(
                "{} {} a `List`, and the `List` module is not imported here",
                form.subject(),
                form.verb(),
            ),
            Error::NegateUnavailable(_) => "a `-` before an expression negates it with \
                 `Basics.negate`, and the `Basics` module is not imported here"
                .to_string(),
            Error::NegateMissing(_) => "a `-` before an expression negates it with \
                 `Basics.negate`, and the `Basics` in reach declares no `negate`"
                .to_string(),
            Error::ListConstructorMissing(_, constructor, arguments, form) => format!(
                "{} {} a `List` {} `{}`, and the `List` in reach declares no such constructor taking {}",
                form.subject(),
                form.verb(),
                form.through(),
                constructor,
                match arguments {
                    0 => "no arguments".to_owned(),
                    1 => "1 argument".to_owned(),
                    n => format!("{} arguments", n),
                }
            ),
            Error::AmbiguousVariants(name, _, _) => format!(
                "the type constructor `{}` is exposed by several imported modules",
                name
            ),
            Error::AmbiguousTypes(name, _, _) => format!(
                "the type `{}` is exposed by several imported modules",
                name
            ),
            Error::AmbiguousClasses(name, _, _) => format!(
                "the class `{}` is exposed by several imported modules",
                name
            ),
            Error::AmbiguousOperators(name, _, _) => format!(
                "the operator `{}` is exposed by several imported modules",
                name
            ),
            Error::InvalidTupleSize(size) => format!(
                "a tuple has two or three elements, this one has {}",
                size
            ),
            Error::InvalidClassHead(_) => {
                "a class head is the class's name applied to one type variable".to_owned()
            }
            Error::ClassNameTaken(name, NameTakenBy::Type, _, _) => format!(
                "`{}` is declared as both a type and a class, and the two share one namespace",
                name
            ),
            Error::ClassNameTaken(name, NameTakenBy::Class, _, _) => {
                format!("the class `{}` is declared twice", name)
            }
            Error::ClassNotFound(name, _) => format!("cannot find a class named `{}`", name),
            Error::ConstraintNotOnVariable(_) => {
                "a constraint is a class applied to one type variable".to_owned()
            }
            Error::ConstraintVariableUnbound(name, _) => format!(
                "the type variable `{}` is constrained, but the head does not bind it",
                name
            ),
            Error::ConstraintVariableNotInType(name, _) => format!(
                "the type variable `{}` is constrained, but the annotated type does not mention it",
                name
            ),
            Error::MemberConstrained(name, _) => format!(
                "the member `{}` is written with a constraint, and a member signature carries none",
                name
            ),
            Error::MemberUnsafe(name, _) => format!(
                "the member `{}` is marked `unsafe`, which only a signature in a `module foreign` facade may be",
                name
            ),
            Error::MemberMissesClassVariable(name, class, variable, _) => format!(
                "the member `{}` of `{}` never mentions the class variable `{}`, so no use of it could say which instance it means",
                name, class, variable
            ),
            Error::MemberDeclaredTwice(name, _, _) => {
                format!("the member `{}` is declared twice in this class", name)
            }
            Error::MemberNameTaken(name, class, Some(other), _, _) => format!(
                "`{}` is a member of both `{}` and `{}`",
                name, other, class
            ),
            Error::MemberNameTaken(name, class, None, _, _) => format!(
                "`{}` is a member of `{}` and is also declared as a value of this module",
                name, class
            ),
            Error::MemberExposedAlone(name, class, _) => format!(
                "`{}` is a member of `{}`, and a member is exposed with its class, not on its own",
                name, class
            ),
            Error::ClassExposedWithConstructors(name, _) => format!(
                "`{}` is a class, and a class has no constructors for `(..)` to expose",
                name
            ),
            Error::InvalidInstanceHead(problem, _) => match problem {
                InstanceHeadProblem::NotAClass => {
                    "an instance head is a class name applied to the type the instance is for"
                        .to_owned()
                }
                InstanceHeadProblem::ClassApplied(n) => format!(
                    "an instance head applies its class to one type, and this one applies it to {}",
                    n
                ),
                InstanceHeadProblem::Variable(name) => format!(
                    "an instance is for a type, and the type variable `{}` is not one",
                    name
                ),
                InstanceHeadProblem::Function => {
                    "an instance cannot be declared for a function type".to_owned()
                }
                InstanceHeadProblem::Record => {
                    "an instance cannot be declared for a record type".to_owned()
                }
                InstanceHeadProblem::ArgumentNotVariable => {
                    "every argument of an instance head's type must be a type variable"
                        .to_owned()
                }
                InstanceHeadProblem::RepeatedVariable(name) => format!(
                    "the type variable `{}` is written twice in this instance head",
                    name
                ),
            },
            Error::InstanceBindingNotMember(name, class, _) => {
                format!("`{}` is not a member of the class `{}`", name, class)
            }
            Error::InstanceMemberMissing(name, class, _) => format!(
                "this instance does not define `{}`, a member of the class `{}`",
                name, class
            ),
            Error::InstanceMemberBoundTwice(name, _, _) => {
                format!("this instance defines `{}` twice", name)
            }
            Error::OrphanInstance(instance, _) => match instance.head.module() {
                Some(head_module) => format!(
                    "`{}` is declared in `{}` and {} in `{}`; an instance may go in either",
                    instance.class.unqualified_name(),
                    instance.class.module_name(),
                    instance.head.describe(),
                    head_module.name()
                ),
                None => format!(
                    "`{}` is declared in `{}`, and an instance of it for {} may go only there",
                    instance.class.unqualified_name(),
                    instance.class.module_name(),
                    instance.head.describe()
                ),
            },
            Error::DuplicateInstance(instance, _, _) => format!(
                "`{}` already has an instance for {}",
                instance.class.unqualified_name(),
                instance.head.describe()
            ),
            Error::MissingSuperclassInstance(instance, superclass, _) => format!(
                "an instance of `{}` for {} needs an instance of its superclass `{}` for {}",
                instance.class.unqualified_name(),
                instance.head.describe(),
                superclass.unqualified_name(),
                instance.head.describe()
            ),
            Error::DerivationForNonMember(member, class, _) => format!(
                "`derived {}` is in the class `{}`, which has no member `{}`",
                member, class, member
            ),
            Error::DerivationRepeated(member, _, _) => {
                format!("the member `{}` has a derivation already", member)
            }
            Error::DerivationSignature(member, problem, _, _) => match problem {
                DerivationSignatureProblem::NoClassValue => format!(
                    "the member `{}` takes no value of the class's type, so there is none for a derivation to walk",
                    member
                ),
                DerivationSignatureProblem::ResultMentionsClassVariable => format!(
                    "the member `{}` answers with a type that mentions the class variable, which a derivation cannot build",
                    member
                ),
                DerivationSignatureProblem::Shape => format!(
                    "the signature of `{}` is neither a value of the class's type nor two, followed by an answer",
                    member
                ),
            },
            Error::DerivationBindingMissing(binding, member, _) => format!(
                "the derivation of `{}` has no `{}`",
                member, binding
            ),
            Error::DerivationBindingUnexpected(binding, member, takes, _) => format!(
                "`{}` is not a binding of the derivation of `{}`, which takes {}",
                binding,
                member,
                name_list(takes)
            ),
            Error::DerivationBindingRepeated(binding, member, _, _) => format!(
                "the derivation of `{}` defines `{}` twice",
                member, binding
            ),
            Error::DerivationBindingTakesTooMany(binding, member, most, _) => format!(
                "`{}` in the derivation of `{}` takes at most {}: the ones the walk gives it, and one for each arrow of the member's answer",
                binding,
                member,
                parameter_count(*most)
            ),
            Error::DerivationIncomplete(class, left_out, _) => format!(
                "the class `{}` derives some of its members and not {}, and an instance of it could only be half derived",
                class,
                name_list(left_out)
            ),
            Error::DerivedInstanceNotDerivable(class, _) => format!(
                "`{}` cannot be derived: not every member of it carries a derivation",
                class
            ),
            Error::DerivedInstanceNoShape(problem, _) => match problem {
                DerivedShapeProblem::Scalar(tpe) => format!(
                    "`{}` is a scalar type, which has no shape for a derivation to walk",
                    tpe
                ),
                DerivedShapeProblem::NoConstructors(tpe) => format!(
                    "the constructors of `{}` are not in scope, and a derivation is read off them",
                    tpe
                ),
                DerivedShapeProblem::UnitHasNoElement(class) => format!(
                    "`()` has no element for the derivation of `{}` to begin at",
                    class
                ),
            },
            Error::DerivedInstanceContextTooNarrow(gap, _, _) => {
                let part = match &gap.part {
                    DerivedPart::Variant(variant) => format!("`{}`", variant),
                    DerivedPart::Element(position) => format!("element {} of the tuple", position),
                };
                format!(
                    "{} holds a `{}`, which needs `{}` for the derived instance of `{}`, and the instance's context does not provide it",
                    part, gap.argument, gap.missing, gap.class
                )
            }
            Error::DerivedInstanceRequires(requirement, _) => {
                let part = match &requirement.part {
                    DerivedPart::Variant(variant) => format!("`{}`", variant),
                    DerivedPart::Element(position) => format!("element {} of the tuple", position),
                };
                if requirement.argument == requirement.missing {
                    if requirement.function {
                        format!(
                            "{} holds a function, `{}`, and no instance of `{}` can be declared for one",
                            part, requirement.missing, requirement.class
                        )
                    } else {
                        format!(
                            "{} holds a `{}`, which has no instance of `{}`",
                            part, requirement.missing, requirement.class
                        )
                    }
                } else {
                    format!(
                        "{} holds a `{}`, which needs an instance of `{}` for `{}`, and there is none",
                        part, requirement.argument, requirement.class, requirement.missing
                    )
                }
            }
            Error::TypeArityMismatch(name, declared, written, _) => format!(
                "`{}` takes {}, but is applied to {} here",
                name,
                type_argument_count(*declared),
                type_argument_count(*written)
            ),
            Error::ConstructorArityMismatch(name, declared, given, _) => format!(
                "`{}` takes {}, but this pattern gives {}",
                name.unqualified_name(),
                constructor_argument_count(*declared),
                given
            ),
            Error::TypeNotFound(name, _, _) => {
                format!("cannot find a type named `{}`", name)
            }
            Error::InvalidVariant(kind, _) => match kind {
                InvalidVariantKind::LowercaseName(name) => format!(
                    "`{}` is not a constructor name: a constructor name begins with an uppercase letter",
                    name
                ),
                InvalidVariantKind::Tuple => {
                    "a variant is a constructor name followed by its arguments, and this one is a tuple type"
                        .to_owned()
                }
                InvalidVariantKind::Unit => {
                    "a variant is a constructor name followed by its arguments, and this one is the unit type"
                        .to_owned()
                }
                InvalidVariantKind::Arrow => {
                    "a variant is a constructor name followed by its arguments, and this one is a function type"
                        .to_owned()
                }
                InvalidVariantKind::Record => {
                    "a variant is a constructor name followed by its arguments, and this one is a record type"
                        .to_owned()
                }
            },
            Error::VariantVariableUnbound(variable, tpe, _) => format!(
                "the type variable `{}` is used by a variant of `{}`, but the declaration does not bind it",
                variable, tpe
            ),
            Error::RecursiveAlias(members) => match members.as_slice() {
                [(name, _)] => format!("the type alias `{}` names itself", name),
                members => format!(
                    "the type aliases {} name each other",
                    members
                        .iter()
                        .map(|(name, _)| format!("`{}`", name))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            },
            Error::AliasVariableUnbound(variable, alias, _) => format!(
                "the type variable `{}` is used by the type alias `{}`, but the declaration does not bind it",
                variable, alias
            ),
            Error::AliasExposedWithConstructors(name, _) => format!(
                "`{}` is a type alias, and an alias has no constructors to expose",
                name
            ),
            Error::TypeDeclaredTwice(name, _, _) => {
                format!("the type `{}` is declared twice in this module", name)
            }
            Error::DeclarationClashesWithImport { name, kind, .. } => format!(
                "{} is declared in this module and also imported unqualified",
                match kind {
                    ClashKind::Value => format!("`{}`", name),
                    ClashKind::Type => format!("the type `{}`", name),
                    ClashKind::Constructor => format!("the type constructor `{}`", name),
                    ClashKind::Operator => format!("the operator `{}`", name),
                    ClashKind::Class => format!("the class `{}`", name),
                }
            ),
            Error::InvalidScalarDeclaration(name, _) => format!(
                "`{}` is an opaque scalar type, so its declaration must be exactly `type {} = {}`",
                name.to_name(),
                name.unqualified_name(),
                name.unqualified_name()
            ),
            Error::RepeatedLabel(label, form, _, _) => format!(
                "`{}` labels two fields of one {}, and a label may be given only once",
                label,
                match form {
                    RecordForm::Type => "record type",
                    RecordForm::Record => "record",
                    RecordForm::Update => "update",
                    RecordForm::Pattern => "record pattern",
                }
            ),
            Error::InvalidConstraint(kind, _) => match kind {
                InvalidConstraintKind::Variable(name) => format!(
                    "only constraints may be written before `=>`, and the type variable `{}` is not one",
                    name
                ),
                InvalidConstraintKind::Unapplied(name) => format!(
                    "only constraints may be written before `=>`, and `{}` on its own is not one",
                    name
                ),
                InvalidConstraintKind::Arrow => {
                    "only constraints may be written before `=>`, and a function type is not one"
                        .to_owned()
                }
                InvalidConstraintKind::Tuple => {
                    "only constraints may be written before `=>`, and a tuple inside the list of constraints is not one"
                        .to_owned()
                }
                InvalidConstraintKind::Record => {
                    "only constraints may be written before `=>`, and a record type is not one"
                        .to_owned()
                }
                InvalidConstraintKind::Unit => {
                    "only constraints may be written before `=>`, and the unit type is not one"
                        .to_owned()
                }
            },
            Error::InfixDeclared(name, _) => format!(
                "a `module foreign` facade cannot declare an infix operator, but declares `{}`",
                name
            ),
            Error::TypeDeclared(name, _) => format!(
                "a `module foreign` facade cannot declare a type, but declares `{}`",
                name
            ),
            Error::ClassDeclared(_) => {
                "a `module foreign` facade cannot declare a class".to_owned()
            }
            Error::InstanceDeclared(_) => {
                "a `module foreign` facade cannot declare an instance".to_owned()
            }
            Error::NoTypeInBinding(name, _) => format!(
                "`{}` has no type annotation, and a `module foreign` facade is annotations only",
                name
            ),
            Error::UnsafeOutsideFacade(name, _) => format!(
                "`{}` is marked `unsafe`, which only a signature in a `module foreign` facade may be",
                name
            ),
            Error::FacadeTypeNotAdmitted(name, kind, constructor, _) => format!(
                "`{}` is a `module foreign` facade signature naming {}, which no target can check at the boundary",
                name,
                named_or_held(
                    match kind {
                        FacadeRejectedKind::Variable => "a type variable",
                        FacadeRejectedKind::Function => "a function type",
                    },
                    constructor
                )
            ),
            Error::FacadeResultNotEffect(name, _) => format!(
                "`{}` is a `module foreign` facade signature with no `unsafe`, so it must return `Task (Result Failure a)`",
                name
            ),
            Error::FacadeTaskMisplaced(name, constructor, _) => format!(
                "`{}` names {} somewhere other than the whole of an unmarked facade's result",
                name,
                named_or_held("`Task`", constructor)
            ),
            Error::FacadeConstrained(name, _) => format!(
                "`{}` is a `module foreign` facade signature, and a facade signature may not carry a constraint",
                name
            ),
            // A one-binding cycle reads better as its own sentence than as "a
            // cycle of length one" — see the enum's own doc comment.
            // A larger cycle may hold functions, so it is described by its first member —
            // always a parameterless binding — and every member is named for what it is.
            Error::SelfDependency(members) => match members.as_slice() {
                [only] => format!(
                    "`{}` is a parameterless binding whose value depends on itself",
                    only.name
                ),
                [first, ..] => {
                    let mut named: Vec<String> = members
                        .iter()
                        .map(|member| {
                            if member.function {
                                format!("the function `{}`", member.name)
                            } else {
                                format!("`{}`", member.name)
                            }
                        })
                        .collect();
                    let last = named.pop().unwrap_or_default();
                    format!(
                        "`{}` needs its own value before it has one: {} and {} depend on each other",
                        first.name,
                        named.join(", "),
                        last
                    )
                }
                [] => "a parameterless binding depends on itself".to_owned(),
            },
            Error::LetNameRepeated(name, _, _) => {
                format!("`{}` is bound twice in one `let`", name)
            }
            Error::PatternNameRepeated(name, _, _) => {
                format!("`{}` is bound more than once in one binding position", name)
            }
            Error::RefutableLetPattern(_) => {
                "the pattern of this `let` binding can fail to match".to_owned()
            }
            Error::RefutableLambdaPattern(_) => {
                "the pattern of this lambda's parameter can fail to match".to_owned()
            }
            Error::LetAnnotationContext(name, _) => format!(
                "the annotation of `{}` has a context, which a `let` binding's annotation cannot have",
                name
            ),
            Error::LetAnnotationOfPatternVariable(name, _, _) => format!(
                "`{}` is bound by a pattern, and a `let` binding's annotation cannot describe a variable of one",
                name
            ),
            Error::Many(errors) => match errors.as_slice() {
                [only] => only.message(),
                many => format!("{} errors while canonicalizing this module", many.len()),
            },
        }
    }

    fn labels(&self) -> Vec<SpanLabel> {
        // One helper per shape: a variant either has a span and one thing to say
        // about it, or it delegates to the errors it wraps.
        let primary = |span: &NodeSpan, message: &str| match span.span() {
            Some(span) => vec![SpanLabel {
                span,
                message: message.to_owned(),
                primary: true,
                file: None,
            }],
            None => Vec::new(),
        };

        // A secondary label in the module under check, when the span has a position.
        let secondary = |span: &NodeSpan, message: String| {
            span.span().map(|span| SpanLabel {
                span,
                message,
                primary: false,
                file: None,
            })
        };

        // A secondary label pointing at where one ambiguous candidate is declared,
        // in *its own* module's file rather than the one being checked — the
        // mechanism `ERR-5` adds. `None` when that candidate's `Interface` cannot
        // say (a hand-built interface, or one built before its file was known)
        // yields no label for that candidate rather than one at the wrong place.
        let ambiguous_candidates =
            |candidates: &[(ModuleName, Option<super::SourceSpan>, ImportOrigin)]| {
                candidates
                    .iter()
                    .filter_map(|(module, source, _origin)| {
                        source.map(|s| SpanLabel {
                            span: s.span,
                            message: format!("also exposed here, by `{}`", module.name()),
                            primary: false,
                            file: Some(s.file),
                        })
                    })
                    .collect::<Vec<_>>()
            };

        match self {
            Error::ExportNotFound(name, _, _, span) => primary(
                span,
                &format!("`{}` is not declared anywhere in this module", name),
            ),
            Error::ExportedValueNotAnnotated(name, exposed_span, declared_span) => {
                let mut labels = primary(
                    exposed_span,
                    &format!("`{}` is exposed here but has no type annotation", name),
                );
                if labels.is_empty() {
                    // Reached only for `exposing (..)`: it names nothing
                    // individually, so there is no exposing-list position to put
                    // the primary label under — the declaration becomes the
                    // primary (and only) label instead of a secondary one.
                    labels = primary(
                        declared_span,
                        &format!(
                            "`{}` is exposed by `exposing (..)` but has no type annotation",
                            name
                        ),
                    );
                } else if let Some(span) = declared_span.span() {
                    labels.push(SpanLabel {
                        span,
                        message: "declared here, with no type annotation".to_owned(),
                        primary: false,
                        file: None,
                    });
                }
                labels
            }
            Error::InfixReferenceInvalidValue(_, _, span) => primary(span, "declared here"),
            Error::InfixFunctionNotAnnotated(operator, function, infix_span, declared_span) => {
                let mut labels = primary(
                    declared_span,
                    &format!("`{}` needs a type annotation", function),
                );
                labels.extend(secondary(
                    infix_span,
                    format!("`{}` is declared as `{}` here", operator, function),
                ));
                labels
            }
            Error::DerivationValueNotAnnotated(value, class, named_span, declared_span) => {
                let mut labels = primary(
                    named_span,
                    &format!("a derivation of `{}` names `{}` here", class, value),
                );
                labels.extend(secondary(
                    declared_span,
                    "declared here, with no type annotation".to_owned(),
                ));
                labels
            }
            Error::InfixFunctionNotBinary(operator, function, _, infix_span, annotation_span) => {
                let mut labels = primary(
                    annotation_span,
                    &format!("this type of `{}` takes fewer than two arguments", function),
                );
                labels.extend(secondary(
                    infix_span,
                    format!("`{}` is declared as `{}` here", operator, function),
                ));
                labels
            }
            Error::InfixDeclaredTwice(operator, span, first) => {
                let mut labels = primary(
                    span,
                    &format!("`{}` is declared a second time here", operator),
                );
                labels.extend(secondary(
                    first,
                    format!("`{}` is first declared here", operator),
                ));
                labels
            }
            // The two "declared here" labels go through `InfixDeclaration`, which
            // is what knows whether the declaration is in the module under check
            // or in an imported one. An operator's `infix` declaration is very
            // often not local — `Basics` declares every one the standard library
            // uses — and `Infix::span` is then a byte range in *that* module's
            // file, so a label built with `file: None` would underline unrelated
            // text in the importing module (`ERR-5` is the mechanism that avoids
            // it).
            Error::AmbiguousOperatorPrecedence(left, right, span) => {
                let mut labels = primary(span, "ambiguous without parentheses");

                labels.extend(
                    left.declaration
                        .label(format!("`{}` declared here", left.name)),
                );

                // Both sides naming the same operator is the `infix non`
                // self-conflict — they point at the very same declaration, so a
                // second label there would only repeat the first one.
                if left.name != right.name {
                    labels.extend(
                        right
                            .declaration
                            .label(format!("`{}` declared here", right.name)),
                    );
                }

                labels
            }
            // The four that name an identifier: the caret sits under the name the
            // user wrote, which is the whole point of spanning expressions and
            // patterns rather than only declarations. `VariableNotFound` and
            // `VariantNotFound` append their suggestion, when they have one, to
            // this same label rather than a free-floating note, so the caret and
            // the suggestion agree about which name is meant (`ERR-7`).
            Error::VariableNotFound(_, span, suggestion) => primary(
                span,
                &format!(
                    "no value of this name is in scope{}",
                    suggestion_suffix(suggestion)
                ),
            ),
            Error::ModuleNotImported(module, span, PrefixMiss::NotImported(suggestion)) => primary(
                span,
                &format!(
                    "the module `{}` is not imported{}",
                    module,
                    suggestion_suffix(suggestion)
                ),
            ),
            Error::ModuleNotImported(module, span, PrefixMiss::OwnModule) => primary(
                span,
                &format!("`{}` does not qualify this module's own names", module),
            ),
            Error::ModuleNotImported(module, span, PrefixMiss::ImportedAs(alias)) => primary(
                span,
                &format!("write `{}` where `{}` is written", alias, module),
            ),
            Error::AmbiguousVariables(_, candidates, span) => {
                let mut labels = primary(span, "this name is ambiguous");
                labels.extend(ambiguous_candidates(candidates));
                labels
            }
            Error::VariantNotFound(_, span, suggestion, _) => primary(
                span,
                &format!(
                    "no type constructor of this name is in scope{}",
                    suggestion_suffix(suggestion)
                ),
            ),
            Error::ListUnavailable(span, form) => {
                primary(span, &format!("this {} needs `List`", form.noun()))
            }
            Error::NegateUnavailable(span) => primary(span, "this negation needs `Basics`"),
            Error::NegateMissing(span) => {
                primary(span, "this negation needs `Basics` to declare `negate`")
            }
            Error::ListConstructorMissing(span, constructor, _, form) => primary(
                span,
                &format!(
                    "this {} needs `List` to declare `{}`",
                    form.noun(),
                    constructor
                ),
            ),
            Error::AmbiguousVariants(_, candidates, span) => {
                let mut labels = primary(span, "this type constructor is ambiguous");
                labels.extend(ambiguous_candidates(candidates));
                labels
            }
            Error::AmbiguousTypes(_, candidates, span) => {
                let mut labels = primary(span, "this type is ambiguous");
                labels.extend(ambiguous_candidates(candidates));
                labels
            }
            Error::AmbiguousClasses(_, candidates, span) => {
                let mut labels = primary(span, "this class is ambiguous");
                labels.extend(ambiguous_candidates(candidates));
                labels
            }
            Error::AmbiguousOperators(_, candidates, span) => {
                let mut labels = primary(span, "this operator is ambiguous");
                labels.extend(ambiguous_candidates(candidates));
                labels
            }
            Error::BindingPatternsInvalidLen(span) => primary(span, "declared here"),
            Error::FacadeBindingDeclared(name, binding, signature) => {
                let mut labels = primary(
                    binding,
                    &format!("the body of `{}` has no place here", name),
                );
                labels.extend(secondary(
                    signature,
                    format!(
                        "`{}` is a signature, and the code behind it is its companion's",
                        name
                    ),
                ));
                labels
            }
            Error::NoBindings(span) => primary(span, "this annotation has no body"),
            Error::ParameterlessClauseRepeated(name, repeat, first) => {
                let mut labels = primary(repeat, &format!("`{}` is defined again here", name));
                labels.extend(first.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("`{}` is first defined here", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            Error::ClauseStandsApart(name, stray, others) => {
                let mut labels = primary(
                    stray,
                    &format!(
                        "this clause of `{}` does not follow the one before it",
                        name
                    ),
                );
                labels.extend(others.iter().filter_map(|other| {
                    other.span().map(|s| SpanLabel {
                        span: s,
                        message: format!("another clause of `{}`", name),
                        primary: false,
                        file: None,
                    })
                }));
                labels
            }
            Error::AnnotationRepeated(name, repeat, first) => {
                let mut labels = primary(repeat, &format!("`{}` is annotated again here", name));
                labels.extend(first.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("`{}` is first annotated here", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            Error::AnnotationApart(name, annotation, declaration) => {
                let mut labels = primary(annotation, &format!("the annotation of `{}`", name));
                labels.extend(declaration.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("the declaration of `{}` it annotates", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            Error::InvalidClassHead(span) => primary(span, "not a class name and one variable"),
            Error::ClassNameTaken(name, taken_by, span, other) => {
                let mut labels = primary(span, &format!("the class `{}` is declared here", name));
                if let Some(other) = other.span() {
                    labels.push(SpanLabel {
                        span: other,
                        message: match taken_by {
                            NameTakenBy::Type => format!("the type `{}` is declared here", name),
                            NameTakenBy::Class => format!("`{}` is first declared here", name),
                        },
                        primary: false,
                        file: None,
                    });
                }
                labels
            }
            Error::ClassNotFound(_, span) => primary(span, "no class of this name is in scope"),
            Error::ConstraintNotOnVariable(span) => primary(
                span,
                "this constrains something other than one type variable",
            ),
            Error::ConstraintVariableUnbound(_, span) => primary(span, "not bound by the head"),
            Error::ConstraintVariableNotInType(_, span) => {
                primary(span, "not mentioned by the type after `=>`")
            }
            Error::MemberConstrained(_, span) => {
                primary(span, "a constraint on a member signature")
            }
            Error::MemberUnsafe(_, span) => primary(span, "marked `unsafe` here"),
            Error::MemberMissesClassVariable(_, _, variable, span) => primary(
                span,
                &format!("this signature does not mention `{}`", variable),
            ),
            Error::MemberDeclaredTwice(name, span, first) => {
                let mut labels =
                    primary(span, &format!("`{}` is declared a second time here", name));
                labels.extend(secondary(
                    first,
                    format!("`{}` is first declared here", name),
                ));
                labels
            }
            Error::MemberNameTaken(name, _, _, span, other) => {
                let mut labels = primary(span, &format!("the member `{}` is declared here", name));
                labels.extend(secondary(
                    other,
                    format!("`{}` is also declared here", name),
                ));
                labels
            }
            Error::MemberExposedAlone(_, class, span) => {
                primary(span, &format!("expose `{}` to expose this member", class))
            }
            Error::ClassExposedWithConstructors(_, span) => {
                primary(span, "a class has no constructors")
            }
            Error::InvalidInstanceHead(problem, span) => primary(
                span,
                match problem {
                    InstanceHeadProblem::NotAClass => "not a class applied to a type",
                    InstanceHeadProblem::ClassApplied(_) => {
                        "a class applied to other than one type"
                    }
                    InstanceHeadProblem::Variable(_) => "a type variable, where a type belongs",
                    InstanceHeadProblem::Function => "a function type",
                    InstanceHeadProblem::Record => "a record type",
                    InstanceHeadProblem::ArgumentNotVariable => "not a type variable",
                    InstanceHeadProblem::RepeatedVariable(_) => "already bound in this head",
                },
            ),
            Error::InstanceBindingNotMember(_, class, span) => {
                primary(span, &format!("not a member of `{}`", class))
            }
            Error::InstanceMemberMissing(name, _, span) => primary(
                span,
                &format!("this instance has no definition of `{}`", name),
            ),
            Error::InstanceMemberBoundTwice(name, span, first) => {
                let mut labels =
                    primary(span, &format!("`{}` is defined a second time here", name));
                labels.extend(secondary(
                    first,
                    format!("`{}` is first defined here", name),
                ));
                labels
            }
            Error::OrphanInstance(instance, span) => primary(
                span,
                &match instance.head.module() {
                    Some(head_module) => format!(
                        "declare this instance in `{}` or in `{}`",
                        instance.class.module_name(),
                        head_module.name()
                    ),
                    None => format!(
                        "declare this instance in `{}`",
                        instance.class.module_name()
                    ),
                },
            ),
            Error::DuplicateInstance(_, span, first) => {
                let mut labels = primary(span, "declared a second time here");
                labels.extend(first.label("first declared here".to_owned()));
                labels
            }
            Error::MissingSuperclassInstance(instance, superclass, span) => primary(
                span,
                &format!(
                    "no instance of `{}` for {} is in scope",
                    superclass.unqualified_name(),
                    instance.head.describe()
                ),
            ),
            Error::DerivationForNonMember(member, class, span) => primary(
                span,
                &format!("`{}` is not a member of `{}`", member, class),
            ),
            Error::DerivationRepeated(member, span, first) => {
                let mut labels =
                    primary(span, &format!("`{}` is derived a second time here", member));
                labels.extend(secondary(
                    first,
                    format!("`{}` is first derived here", member),
                ));
                labels
            }
            Error::DerivationSignature(_, problem, span, signature) => {
                let mut labels = primary(
                    span,
                    match problem {
                        DerivationSignatureProblem::NoClassValue => "no value to walk",
                        DerivationSignatureProblem::ResultMentionsClassVariable => {
                            "a derivation cannot build a value of the class's type"
                        }
                        DerivationSignatureProblem::Shape => "not a shape a derivation walks",
                    },
                );
                labels.extend(secondary(
                    signature,
                    "the signature of the member".to_owned(),
                ));
                labels
            }
            Error::DerivationBindingMissing(binding, _, span) => {
                primary(span, &format!("this derivation has no `{}`", binding))
            }
            Error::DerivationBindingUnexpected(binding, _, _, span) => {
                primary(span, &format!("`{}` is not taken here", binding))
            }
            Error::DerivationBindingRepeated(binding, _, span, first) => {
                let mut labels = primary(
                    span,
                    &format!("`{}` is defined a second time here", binding),
                );
                labels.extend(secondary(
                    first,
                    format!("`{}` is first defined here", binding),
                ));
                labels
            }
            Error::DerivationBindingTakesTooMany(_, _, most, span) => primary(
                span,
                &format!("more than the {} it may take", parameter_count(*most)),
            ),
            Error::DerivationIncomplete(_, left_out, span) => {
                primary(span, &format!("no derivation for {}", name_list(left_out)))
            }
            Error::DerivedInstanceNotDerivable(class, span) => {
                primary(span, &format!("`{}` does not say how it is derived", class))
            }
            Error::DerivedInstanceNoShape(_, span) => primary(span, "nothing to walk"),
            Error::DerivedInstanceContextTooNarrow(gap, context, derived) => {
                let mut labels = primary(
                    context,
                    &format!("this context does not provide `{}`", gap.missing),
                );
                labels.extend(secondary(
                    derived,
                    format!("the derivation needs `{}`", gap.missing),
                ));
                labels
            }
            Error::DerivedInstanceRequires(requirement, span) => {
                let mut labels = primary(
                    span,
                    &format!(
                        "this instance needs `{}` of `{}`",
                        requirement.class, requirement.missing
                    ),
                );
                labels.extend(
                    requirement
                        .declared
                        .label("the type is declared here".to_owned()),
                );
                labels
            }
            Error::TypeArityMismatch(name, declared, written, span) => primary(
                span,
                &format!(
                    "`{}` takes {}, this application has {}",
                    name,
                    type_argument_count(*declared),
                    type_argument_count(*written)
                ),
            ),
            Error::ConstructorArityMismatch(name, declared, given, span) => primary(
                span,
                &format!(
                    "`{}` is declared with {}, this pattern has {}",
                    name.unqualified_name(),
                    constructor_argument_count(*declared),
                    given
                ),
            ),
            Error::TypeNotFound(_, span, suggestion) => primary(
                span,
                &format!(
                    "no type of this name is in scope{}",
                    suggestion_suffix(suggestion)
                ),
            ),
            Error::InvalidVariant(kind, span) => primary(
                span,
                match kind {
                    InvalidVariantKind::LowercaseName(_) => "this begins with a lowercase letter",
                    InvalidVariantKind::Tuple => "a tuple type, written where a variant belongs",
                    InvalidVariantKind::Unit => "the unit type, written where a variant belongs",
                    InvalidVariantKind::Arrow => "a function type, written where a variant belongs",
                    InvalidVariantKind::Record => "a record type, written where a variant belongs",
                },
            ),
            Error::VariantVariableUnbound(variable, _, span) => primary(
                span,
                &format!("`{}` is not a parameter of the declaration", variable),
            ),
            Error::RecursiveAlias(members) => members
                .iter()
                .flat_map(|(name, span)| primary(span, &format!("`{}` is declared here", name)))
                .collect(),
            Error::AliasVariableUnbound(variable, _, span) => primary(
                span,
                &format!("`{}` is not a parameter of the alias", variable),
            ),
            Error::AliasExposedWithConstructors(_, span) => {
                primary(span, "exposed with `(..)` here")
            }
            Error::TypeDeclaredTwice(name, span, first) => {
                let mut labels =
                    primary(span, &format!("`{}` is declared a second time here", name));
                labels.extend(secondary(
                    first,
                    format!("`{}` is first declared here", name),
                ));
                labels
            }
            Error::DeclarationClashesWithImport {
                name,
                declaration,
                imports,
                ..
            } => {
                let mut labels = primary(declaration, &format!("`{}` is declared here", name));
                for import in imports {
                    let (via, message) = match import.via {
                        ImportedVia::Entry(span) => (
                            span,
                            format!(
                                "`{}` is imported here, from `{}`",
                                name,
                                import.module.name()
                            ),
                        ),
                        ImportedVia::Line(span)
                        | ImportedVia::Class(span)
                        | ImportedVia::Constructors(span) => (
                            span,
                            format!(
                                "this import brings in `{}` from `{}`",
                                name,
                                import.module.name()
                            ),
                        ),
                    };
                    labels.extend(secondary(&via, message));
                    if let Some(declared) = import.declared {
                        labels.push(SpanLabel {
                            span: declared.span,
                            message: format!(
                                "`{}` is declared here, in `{}`",
                                name,
                                import.module.name()
                            ),
                            primary: false,
                            file: Some(declared.file),
                        });
                    }
                }
                labels
            }
            Error::InvalidScalarDeclaration(name, span) => primary(
                span,
                &format!(
                    "an opaque scalar's body must be exactly `{}`, with no other variant and no arguments",
                    name.unqualified_name()
                ),
            ),
            Error::InvalidConstraint(kind, span) => primary(
                span,
                match kind {
                    InvalidConstraintKind::Variable(_) => {
                        "a type variable, written where a constraint belongs"
                    }
                    InvalidConstraintKind::Unapplied(_) => {
                        "a name with no argument, written where a constraint belongs"
                    }
                    InvalidConstraintKind::Arrow => {
                        "a function type, written where a constraint belongs"
                    }
                    InvalidConstraintKind::Tuple => "a tuple, written where a constraint belongs",
                    InvalidConstraintKind::Unit => {
                        "the unit type, written where a constraint belongs"
                    }
                    InvalidConstraintKind::Record => {
                        "a record type, written where a constraint belongs"
                    }
                },
            ),
            Error::RepeatedLabel(label, _, repeat, first) => {
                let mut labels =
                    primary(repeat, &format!("`{}` is given a second time here", label));
                if let Some(span) = first.span() {
                    labels.push(SpanLabel {
                        span,
                        message: format!("`{}` is first given here", label),
                        primary: false,
                        file: None,
                    });
                }
                labels
            }
            Error::InfixDeclared(_, span) => primary(span, "declared here"),
            Error::TypeDeclared(_, span) => primary(span, "declared here"),
            Error::ClassDeclared(span) => primary(span, "declared here"),
            Error::InstanceDeclared(span) => primary(span, "declared here"),
            Error::NoTypeInBinding(_, span) => primary(span, "declared here"),
            Error::UnsafeOutsideFacade(_, span) => primary(span, "marked `unsafe` here"),
            Error::FacadeTypeNotAdmitted(_, kind, constructor, span) => primary(
                span,
                match (kind, constructor) {
                    (_, Some(_)) => "this signature names a type that holds a function",
                    (FacadeRejectedKind::Variable, None) => "this signature names a type variable",
                    (FacadeRejectedKind::Function, None) => "this signature names a function type",
                },
            ),
            Error::FacadeResultNotEffect(_, span) => {
                primary(span, "this signature must return `Task (Result Failure a)`")
            }
            Error::FacadeTaskMisplaced(_, constructor, span) => primary(
                span,
                match constructor {
                    Some(_) => "this signature names a type that holds a `Task`",
                    None => "this signature names `Task` outside the one position it may occupy",
                },
            ),
            Error::FacadeConstrained(_, span) => {
                primary(span, "a constraint on a facade signature")
            }
            Error::SelfDependency(members) => members
                .iter()
                .enumerate()
                .filter_map(|(i, member)| {
                    let name = &member.name;
                    let message = if members.len() == 1 {
                        format!("`{}` refers to its own value here", name)
                    } else if i == 0 {
                        format!(
                            "`{}` depends on itself through the declarations it mentions",
                            name
                        )
                    } else if member.function {
                        format!("the function `{}` is also part of the cycle", name)
                    } else {
                        format!("`{}` is also part of the cycle", name)
                    };

                    member.span.span().map(|s| SpanLabel {
                        span: s,
                        message,
                        primary: i == 0,
                        file: None,
                    })
                })
                .collect(),
            Error::PatternNameRepeated(name, repeat, first) => {
                let mut labels = primary(repeat, &format!("`{}` is bound again here", name));
                labels.extend(first.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("`{}` is first bound here", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            Error::LetNameRepeated(name, second, first) => {
                let mut labels = primary(second, &format!("`{}` is bound again here", name));
                labels.extend(first.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("`{}` is first bound here", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            Error::RefutableLetPattern(span) | Error::RefutableLambdaPattern(span) => primary(
                span,
                "this part of the pattern does not match every value of its type",
            ),
            Error::LetAnnotationContext(_, span) => primary(span, "annotated here"),
            Error::LetAnnotationOfPatternVariable(name, annotation, pattern) => {
                let mut labels = primary(annotation, "annotated here");
                labels.extend(pattern.span().map(|s| SpanLabel {
                    span: s,
                    message: format!("`{}` is bound by this pattern", name),
                    primary: false,
                    file: None,
                }));
                labels
            }
            // A group has no position of its own; the errors it swallowed do.
            Error::EnvironmentErrors(errors) => errors.iter().flat_map(|e| e.labels()).collect(),
            Error::Many(errors) => errors.iter().flat_map(|e| e.labels()).collect(),
            _ => Vec::new(),
        }
    }

    fn notes(&self) -> Vec<String> {
        match self {
            Error::ExportNotFound(name, _, imports, _) if !imports.is_empty() => vec![format!(
                "`{}` is {}; a module exposes only what it declares itself",
                name,
                imported_from(imports)
            )],
            Error::InfixFunctionNotBinary(..) => vec![
                "an operator's function has a type of the shape `a -> b -> c`".to_owned(),
            ],
            Error::VariantNotFound(name, _, _, true) => vec![format!(
                "`{}` is an imported module, not a constructor; a name a module declares is written `{}.name`",
                name.last_segment(),
                name.last_segment()
            )],
            Error::ListUnavailable(_, form) => {
                let (punctuation, verb) = form.punctuation();
                vec![format!(
                    "{} {} read against the `List` type of the standard library's `List` module, which reaches a module through an import of it: the default one, or `import List`",
                    punctuation, verb
                )]
            }
            Error::NegateUnavailable(_) => vec![
                "`-e` is read as `negate e`, with the `negate` of the standard library's `Basics` module whatever else is in scope; `Basics` reaches a module through an import of it: the default one, or `import Basics`"
                    .to_string(),
            ],
            Error::NegateMissing(_) => vec![
                "`-e` is read as `negate e`, with the `negate` that the standard library's `Basics` module declares as a member of its `Number` class; a `zelkova-core` whose `Basics` declares no `negate` cannot read `-e`"
                    .to_string(),
            ],
            Error::ListConstructorMissing(_, _, _, form) => {
                let (punctuation, verb) = form.punctuation();
                vec![format!(
                    "{} {} read as the `Nil` and `Cons` of the `List` type in the standard library's `List` module, `type List a = Nil | Cons a (List a)`; a `zelkova-core` that declares `List` differently cannot read {}",
                    punctuation,
                    verb,
                    form.subject()
                )]
            }
            Error::FacadeBindingDeclared(..) => vec![
                "a facade holds signatures only: remove the body, and write the code the signature describes in the facade's companion file"
                    .to_owned(),
            ],
            Error::ParameterlessClauseRepeated(..) => vec![
                "a declaration may be written as several clauses only when each takes parameters, which the clauses tell apart"
                    .to_owned(),
            ],
            Error::ClauseStandsApart(..) => vec![
                "the clauses of a declaration, at the top level or in a `let`, are consecutive: only blank lines and comments may come between them, because the order they are written in is the order they are tried in"
                    .to_owned(),
            ],
            Error::AnnotationRepeated(..) => vec![
                "a declaration has at most one type annotation; remove all but one".to_owned(),
            ],
            Error::AnnotationApart(..) => vec![
                "a type annotation is written on the line directly above the declaration it annotates, with nothing between them: no other declaration or binding, no comment and no blank line"
                    .to_owned(),
            ],
            Error::UnsafeOutsideFacade(..) => vec![
                "`unsafe` asserts that the companion behind a facade signature is a function of its arguments and that it returns"
                    .to_owned(),
            ],
            Error::FacadeTypeNotAdmitted(..) => vec![
                "a facade signature may only name a type whose values a target can decide from the value alone, which admits the primitives, tuples, records and union types applied to admitted types"
                    .to_owned(),
            ],
            Error::RecursiveAlias(_) => vec![
                "an alias is another spelling of the type after its `=`; a recursive type is a `type` declaration, with a constructor"
                    .to_owned(),
            ],
            Error::AliasVariableUnbound(variable, alias, _) => vec![format!(
                "to use `{}`, add it to the parameters written after `{}`",
                variable, alias
            )],
            Error::AliasExposedWithConstructors(name, _) => {
                vec![format!("write `{}` without `(..)`", name)]
            }
            Error::VariantVariableUnbound(variable, tpe, _) => vec![format!(
                "a variant may use only the variables the declaration lists after the type's name; to use `{}`, add it to that list of `{}`",
                variable, tpe
            )],
            Error::InvalidConstraint(..) => vec![
                "a constraint is a class name followed by the type it constrains, as in `Comparable a`, and several are written in parentheses separated by commas, as in `(Comparable k, Eq v)`"
                    .to_owned(),
            ],
            Error::FacadeResultNotEffect(..) => vec![
                "a facade declares an effect unless its signature is marked `unsafe`, and an effectful facade's result type must be exactly `Task (Result Failure a)` — any other result type needs `unsafe` to write"
                    .to_owned(),
            ],
            Error::FacadeTaskMisplaced(..) => vec![
                "`Task` may appear only as the whole of an unmarked facade's result type — not as an argument, and not nested inside another type"
                    .to_owned(),
            ],
            Error::FacadeConstrained(..) => vec![
                "a facade signature names the types the code behind it really handles, so the constraint belongs on an ordinary function that calls the facade at those types"
                    .to_owned(),
            ],
            Error::DeclarationClashesWithImport {
                name,
                kind,
                imports,
                ..
            } => {
                let mut notes = vec![
                    "a module's own declarations and the names its imports expose unqualified are one scope, so neither shadows the other"
                        .to_owned(),
                ];
                notes.extend(imports.iter().map(|import| {
                    let module = import.module.name();
                    let qualifier = &import.qualifier;
                    // An operator has no qualified spelling, so the only fixes are to leave
                    // it out of the `import` or to rename the declaration.
                    if *kind == ClashKind::Operator {
                        return match import.via {
                            ImportedVia::Entry(_) => format!(
                                "drop `({name})` from the `exposing` list of `import {module}`, or rename the declaration: an operator has no qualified spelling to reach the imported one by"
                            ),
                            _ => format!(
                                "list in `import {module}` only the names this module needs, leaving out `({name})`, or rename the declaration: an operator has no qualified spelling to reach the imported one by"
                            ),
                        };
                    }
                    match import.via {
                        ImportedVia::Entry(_) => format!(
                            "drop `{name}` from the `exposing` list of `import {module}` and write `{qualifier}.{name}` where the imported one is meant, or rename the declaration"
                        ),
                        ImportedVia::Line(_) => format!(
                            "list in `import {module}` only the names this module needs, leaving out `{name}`, and write `{qualifier}.{name}` where the imported one is meant, or rename the declaration"
                        ),
                        ImportedVia::Class(_) => format!(
                            "`{name}` is a member of a class that `import {module}` lists, and a class's members come in with it: drop that class from the `exposing` list and write `{qualifier}.{name}` where the imported one is meant, or rename the declaration"
                        ),
                        ImportedVia::Constructors(_) => format!(
                            "`{name}` is a constructor of a type that `import {module}` lists with `(..)`, and a type's constructors come in with it: list the type without `(..)` or drop it from the `exposing` list, and write `{qualifier}.{name}` where the imported one is meant, or rename the declaration"
                        ),
                    }
                }));
                notes
            }
            Error::InvalidScalarDeclaration(..) => vec![
                "nothing in the language constructs or inspects a value of an opaque scalar, so its declaration exists to be read rather than built from"
                    .to_owned(),
            ],
            Error::OrphanInstance(..) => vec![
                "where neither the class nor the type is declared in this module, a type of this module's own that wraps the one wanted can be given the instance"
                    .to_owned(),
            ],
            Error::ModuleNotImported(module, _, PrefixMiss::NotImported(_)) => vec![format!(
                "a qualified name starts with the name of an import: add `import {}` to this module, or write the name the module is imported as",
                module
            )],
            Error::ModuleNotImported(module, _, PrefixMiss::OwnModule) => vec![format!(
                "a module's own names are in scope unqualified: write the name without `{}.`",
                module
            )],
            Error::ModuleNotImported(module, _, PrefixMiss::ImportedAs(alias)) => vec![format!(
                "an alias replaces the module's own name as the qualifier: write `{}.` where `{}.` is written",
                alias, module
            )],
            Error::AmbiguousVariables(_, candidates, _) => vec![ambiguous_note(candidates)],
            Error::AmbiguousVariants(_, candidates, _)
            | Error::AmbiguousTypes(_, candidates, _)
            | Error::AmbiguousClasses(_, candidates, _) => {
                vec![
                    ambiguous_note(candidates),
                    "write the name with the qualifier of the module it is meant from, or name it in the `exposing` list of one `import` only"
                        .to_owned(),
                ]
            }
            Error::AmbiguousOperators(_, candidates, _) => {
                let mut notes = vec![
                    ambiguous_note(candidates),
                    "an operator has no qualified spelling, so the only fix is to edit an `import` line: leave this operator out of the `exposing` list of all but one of them"
                        .to_owned(),
                ];
                // An implicit import has no `exposing` list to edit. Writing the import
                // replaces it ([*The default imports*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports)).
                for (module, _, _) in candidates
                    .iter()
                    .filter(|(_, _, origin)| *origin == ImportOrigin::Default)
                {
                    notes.push(format!(
                        "`{0}` is imported implicitly, so it has no `exposing` list to edit: write `import {0} exposing (…)` listing what this module uses from it, without this operator",
                        module.name()
                    ));
                }
                notes
            }
            Error::RefutableLetPattern(..) => vec![
                "a `let` has nowhere to go when its pattern does not match, so match on the value with `case … of` instead"
                    .to_owned(),
            ],
            Error::RefutableLambdaPattern(..) => vec![
                "a lambda has one body and nowhere to go when its parameter does not match, so take a variable and match on it with `case … of` in the body"
                    .to_owned(),
            ],
            Error::LetAnnotationContext(..) => vec![
                "remove the context, or move the binding to a declaration of its own, whose annotation can have one"
                    .to_owned(),
            ],
            Error::LetAnnotationOfPatternVariable(..) => vec![
                "leave the annotation out and let the pattern decide the type, or bind the variable with a binding of its own and annotate that"
                    .to_owned(),
            ],
            // A group renders as a summary, so every message it swallowed becomes a
            // note. A group of one is rendered by its own message and adds nothing.
            Error::EnvironmentErrors(errors) => match errors.as_slice() {
                [only] => only.notes(),
                many => many.iter().flat_map(|e| e.message_and_notes()).collect(),
            },
            Error::Many(errors) => match errors.as_slice() {
                [only] => only.notes(),
                many => many.iter().flat_map(|e| e.message_and_notes()).collect(),
            },
            _ => Vec::new(),
        }
    }

    fn members(&self) -> Vec<&dyn PhaseError> {
        match self {
            Error::EnvironmentErrors(errors) => errors.iter().map(|e| e as _).collect(),
            Error::Many(errors) => errors.iter().map(|e| e as _).collect(),
            _ => Vec::new(),
        }
    }
}

/// `form`, which a facade signature may not name, as a message names it: `form` itself when
/// the signature writes it, and "a type that holds a function type (in the constructor
/// `Handler.Handler`)" when a declaration holds it. The constructor is often one of a union
/// further down than any the signature names, so the words do not say whose it is.
fn named_or_held(form: &str, constructor: &Option<Name>) -> String {
    match constructor {
        Some(constructor) => format!(
            "a type that holds {} (in the constructor `{}`)",
            form, constructor
        ),
        None => form.to_owned(),
    }
}

/// A "did you mean `X`?" suffix for a label message, when a suggestion was
/// found — empty otherwise, so callers can always append the result without
/// checking `is_some()` first (`ERR-7`). Mirrors the identically-named helper
/// in `environment.rs`; kept separate rather than shared because the two
/// modules' `EnvError`/`Error` types are unrelated and neither should reach
/// into the other for a two-line formatter.
fn suggestion_suffix(suggestion: &Option<Name>) -> String {
    match suggestion {
        Some(name) => format!(" — did you mean `{}`?", name),
        None => String::new(),
    }
}

/// Where the note on an [`Error::ExportNotFound`] says a name came from: "imported from `A`
/// and `B`" for the imports the module wrote, "imported implicitly from `C`" for those the
/// default import list supplied, and "imported from `A`, and implicitly from `C`" for both
/// (`ERR-30`), the split [`ambiguous_note`] draws (`SPEC-32`). Each list is in the order
/// given. `imports` is never empty where this is called.
fn imported_from(imports: &[(ModuleName, ImportOrigin)]) -> String {
    let of_origin = |wanted: ImportOrigin| -> Vec<Name> {
        imports
            .iter()
            .filter(|(_, origin)| *origin == wanted)
            .map(|(module, _)| module.name().clone())
            .collect()
    };
    let written = of_origin(ImportOrigin::Written);
    let implicit = of_origin(ImportOrigin::Default);

    match (written.is_empty(), implicit.is_empty()) {
        (false, true) => format!("imported from {}", name_list(&written)),
        (true, false) => format!("imported implicitly from {}", name_list(&implicit)),
        (true, true) => "imported from nothing this module can see".to_owned(),
        (false, false) => format!(
            "imported from {}, and implicitly from {}",
            name_list(&written),
            name_list(&implicit)
        ),
    }
}

/// The `it is exposed by: …` note shared by `Error::AmbiguousVariables`,
/// `Error::AmbiguousVariants`, `Error::AmbiguousTypes`, `Error::AmbiguousClasses` and `Error::AmbiguousOperators` — one clause for the contributors the module wrote
/// an `import` for, one for those supplied by [the default import
/// list](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports) because it wrote
/// none. Naming the latter as implicit is what removes the surprise a module can
/// otherwise get from colliding with an import it never wrote (`SPEC-32`).
///
/// Every candidate this ever runs over comes from `ValueType::Foreigns` or `Provided::Many`,
/// so `written`/`implicit` are never both empty in practice — each has at
/// least two entries and each is one or the other — but the match is written to
/// say something sensible even if that stopped holding.
fn ambiguous_note(candidates: &[(ModuleName, Option<super::SourceSpan>, ImportOrigin)]) -> String {
    let name_of =
        |(m, _, _): &(ModuleName, Option<super::SourceSpan>, ImportOrigin)| m.name().to_string();
    let written: Vec<String> = candidates
        .iter()
        .filter(|(_, _, origin)| *origin == ImportOrigin::Written)
        .map(name_of)
        .collect();
    let implicit: Vec<String> = candidates
        .iter()
        .filter(|(_, _, origin)| *origin == ImportOrigin::Default)
        .map(name_of)
        .collect();

    match (written.is_empty(), implicit.is_empty()) {
        (false, true) => format!("it is exposed by: {}", written.join(", ")),
        (true, false) => format!("it is exposed implicitly by: {}", implicit.join(", ")),
        (true, true) => "it is exposed by nothing this module can see".to_owned(),
        (false, false) => format!(
            "it is exposed by: {}, and implicitly by {}",
            written.join(", "),
            implicit.join(", ")
        ),
    }
}

/// "1 type argument" or "N type arguments" — the two counts an
/// `Error::TypeArityMismatch` message quotes.
fn type_argument_count(n: usize) -> String {
    if n == 1 {
        "1 type argument".to_owned()
    } else {
        format!("{} type arguments", n)
    }
}

/// "no arguments", "1 argument" or "N arguments": what a constructor was declared with, as
/// an `Error::ConstructorArityMismatch` message quotes it.
fn constructor_argument_count(n: usize) -> String {
    match n {
        0 => "no arguments".to_owned(),
        1 => "1 argument".to_owned(),
        n => format!("{} arguments", n),
    }
}

/// "no parameters", "1 parameter" or "N parameters": what a derivation's binding may take.
fn parameter_count(n: usize) -> String {
    match n {
        0 => "no parameters".to_owned(),
        1 => "1 parameter".to_owned(),
        n => format!("{} parameters", n),
    }
}

/// The names of `names`, each in backticks, joined as a sentence does: `a`, `b` and `c`.
fn name_list(names: &[Name]) -> String {
    let quoted: Vec<String> = names.iter().map(|name| format!("`{}`", name)).collect();

    match quoted.split_last() {
        None => String::new(),
        Some((only, [])) => only.clone(),
        Some((last, rest)) => format!("{} and {}", rest.join(", "), last),
    }
}

/// How a name is exposed, said in the words the source uses for it.
fn export_type_noun(tpe: &ExportType) -> &'static str {
    match tpe {
        ExportType::Value => "value",
        ExportType::Infix => "infix operator",
        ExportType::UnionPublic | ExportType::UnionPrivate => "type",
        ExportType::Class => "class",
        ExportType::Alias => "type",
    }
}

impl From<Vec<EnvError>> for Error {
    fn from(errors: Vec<EnvError>) -> Self {
        Error::EnvironmentErrors(errors)
    }
}

impl From<Vec<Error>> for Error {
    fn from(errors: Vec<Error>) -> Self {
        Error::Many(errors)
    }
}

/// Every piece of a facade signature [`facade_rejection`] walks: its
/// parameters and its result, the top-level `Arrow`s separating them stripped
/// away first. A facade is itself a function, so those are the one place an
/// arrow is admitted — a parameter or a result that is itself a function type
/// is what [`facade_rejection`] then rejects. A facade constant has
/// no top-level arrow to strip, so it is returned whole, as its own one piece.
fn facade_signature_pieces(tpe: &Type) -> Vec<&Type> {
    match tpe {
        Type::Arrow(param, rest) => {
            let mut pieces = vec![param.as_ref()];
            pieces.extend(facade_signature_pieces(rest));
            pieces
        }
        _ => vec![tpe],
    }
}

/// What keeps `tpe` — one piece of a facade signature, as
/// [`facade_signature_pieces`] cuts it up — from being one of [the admitted
/// types](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary), and where it
/// sits, or `None` when it is one.
///
/// A bare `Type::Variable` or a `Type::Arrow` anywhere inside `tpe` is
/// rejected, the latter regardless of depth — a function type is inadmissible
/// wherever it is found, not only at the top of the signature, and that includes a
/// constructor of a union `tpe` names, which `uncrossable` answers for
/// ([`Uncrossable`]). `Task`'s own declaration is not asked about: where `Task` may be
/// written is [`contains_task`]'s question. `Type::Unit` is admitted: it has one
/// value, and the table gives it a predicate like any other admitted type.
fn facade_rejection(
    tpe: &Type,
    uncrossable: &HashMap<QualName, Uncrossable>,
) -> Option<(FacadeRejectedKind, Held)> {
    let each = |tpe: &Type| facade_rejection(tpe, uncrossable);
    match tpe {
        Type::Variable(_) => Some((FacadeRejectedKind::Variable, Held::Written)),
        Type::Arrow(_, _) => Some((FacadeRejectedKind::Function, Held::Written)),
        Type::Type(name, args) => args.iter().find_map(each).or_else(|| {
            if is_task_declaration(name) {
                return None;
            }
            imported_holder(uncrossable, name, Form::Function)
                .map(|constructor| (FacadeRejectedKind::Function, Held::By(constructor.clone())))
        }),
        Type::Tuple(tuple) => tuple.iter().find_map(each),
        Type::Record(fields) => fields.values().find_map(each),
        Type::Unit => None,
    }
}

/// Whether `name` is the declaration `module` of `zelkova-core` writes `item`
/// as — `is_core_declaration(name, "Task", "Failure")` for `Task.Failure`.
///
/// All three parts have to match, the same way [`scalars::Scalar::declares`]
/// recognises a scalar: a module named `Task` can only belong to
/// `zelkova-core` ([`default_imports`](super::default_imports)'s doc comment
/// says why), so this is what keeps a package's own `Task` module — were one
/// ever allowed — or a differently-named module's own `Task` type from being
/// misread as the one [`Error::FacadeResultNotEffect`] and
/// [`Error::FacadeTaskMisplaced`] care about.
fn is_core_declaration(name: &QualName, module: &str, item: &str) -> bool {
    name.package().as_str() == CORE_PACKAGE
        && name.module_name().as_str() == module
        && name.unqualified_name().as_str() == item
}

/// Whether `name` is `Task.Task`'s declaration.
fn is_task_declaration(name: &QualName) -> bool {
    is_core_declaration(name, "Task", "Task")
}

/// Whether `name` is `Result.Result`'s declaration.
fn is_result_declaration(name: &QualName) -> bool {
    is_core_declaration(name, "Result", "Result")
}

/// Whether `name` is `Task.Failure`'s declaration.
fn is_failure_declaration(name: &QualName) -> bool {
    is_core_declaration(name, "Task", "Failure")
}

/// Where `Task` — recognised by [`is_task_declaration`], never by spelling —
/// appears inside `tpe`, at the top or nested inside a tuple, a record's
/// fields, another type's arguments or a constructor of a union `tpe` names.
///
/// What [`Error::FacadeTaskMisplaced`] is raised from: `Task` may appear only
/// as the whole of an unmarked facade's result
/// (`docs/spec/interop.md#an-effectful-facade`), so every other piece of a
/// facade signature, and the payload inside an accepted `Task (Result Failure
/// a)` result, is walked with this rather than left to
/// [`facade_rejection`], which passes over `Task` itself.
fn contains_task(tpe: &Type, uncrossable: &HashMap<QualName, Uncrossable>) -> Option<Held> {
    held(tpe, Form::Task, &mut |union| {
        imported_holder(uncrossable, union, Form::Task).cloned()
    })
}

/// Whether `tpe`'s own outermost constructor is `Task` — true of `Task Int`
/// and of `Task (Result Failure a)` alike, and false of `Maybe (Task Int)`,
/// where `Task` is present but not in that position.
///
/// [`effectful_result_payload`] tells the two admitted shapes apart; this is
/// what lets the caller tell "the right shape with the wrong contents" apart
/// from "`Task` in a position that was never going to be it", which is what
/// distinguishes [`Error::FacadeResultNotEffect`] from
/// [`Error::FacadeTaskMisplaced`].
fn is_task_applied(tpe: &Type) -> bool {
    matches!(tpe, Type::Type(name, _) if is_task_declaration(name))
}

/// The payload `a` of `tpe`, when `tpe` is exactly the shape an unmarked
/// facade's result must be — `Task (Result Failure a)`, `Task`, `Result` and
/// `Failure` each recognised by the qualified name of their declaration and
/// never by spelling. `None` for any other shape, `Task Int` and
/// `Maybe (Task Int)` included — those are [`Error::FacadeResultNotEffect`],
/// not this function's business to name.
pub fn effectful_result_payload(tpe: &Type) -> Option<&Type> {
    let Type::Type(task, task_args) = tpe else {
        return None;
    };
    if !is_task_declaration(task) {
        return None;
    }
    let [result_tpe] = task_args.as_slice() else {
        return None;
    };
    let Type::Type(result, result_args) = result_tpe else {
        return None;
    };
    if !is_result_declaration(result) {
        return None;
    }
    let [failure_tpe, payload] = result_args.as_slice() else {
        return None;
    };
    let Type::Type(failure, failure_args) = failure_tpe else {
        return None;
    };
    if !is_failure_declaration(failure) || !failure_args.is_empty() {
        return None;
    }
    Some(payload)
}

/// Hold a facade signature `function`, whose type canonicalized to `tpe`, to what a
/// facade may declare: every piece one of the admitted types, `Task` nowhere but the
/// whole of an unmarked signature's result, and that result exactly
/// `Task (Result Failure a)` unless the signature is `unsafe`.
///
/// The first rule a signature breaks is its error. One bad signature does not hide the
/// next: the caller records this one as broken and goes on to the next.
///
/// `interfaces` is what the module is checked against, which is how a constructor an
/// error names is spelled.
fn check_facade_signature(
    function: &parser::Function,
    tpe: &Type,
    env: &RootEnvironment,
    interfaces: &HashMap<Name, Interface>,
) -> Result<(), Error> {
    let uncrossable = env.uncrossable_unions();
    let spelled = |held: Held| match held {
        Held::Written => None,
        Held::By(constructor) => Some(Name::new(
            Spellings::of(env.module_name(), interfaces).spell(&constructor),
        )),
    };
    let misplaced = |held: Held| {
        Err(Error::FacadeTaskMisplaced(
            function.name.clone(),
            spelled(held),
            function.annotation_span,
        ))
    };

    // Every parameter and the result — the arrows a facade's own
    // parameter list contributes stripped first, since a facade is
    // itself a function and that is the one place an arrow is
    // admitted — must be one of the admitted types
    // (`docs/spec/interop.md#which-types-may-cross-the-boundary`).
    // Walked once and reused below for the `Task`-placement check.
    let pieces = facade_signature_pieces(tpe);
    if let Some((kind, held)) = pieces
        .iter()
        .copied()
        .find_map(|piece| facade_rejection(piece, uncrossable))
    {
        return Err(Error::FacadeTypeNotAdmitted(
            function.name.clone(),
            kind,
            spelled(held),
            function.annotation_span,
        ));
    }

    // `Task` is confined to the whole of an unmarked facade's result
    // (`docs/spec/interop.md#an-effectful-facade`), so a parameter
    // piece may never hold one, whether or not the signature is
    // `unsafe`. Reached only once the loop above admits every piece,
    // so nothing here still hides a bare type variable or function
    // type for `contains_task` to misread.
    if let Some((&result, parameters)) = pieces.split_last() {
        if let Some(held) = parameters
            .iter()
            .copied()
            .find_map(|parameter| contains_task(parameter, uncrossable))
        {
            return misplaced(held);
        }

        // The result is held to the required effect shape unless the
        // signature says `unsafe` (`DEC-12` decision 1 and 7): an
        // unmarked facade's result must be exactly
        // `Task (Result Failure a)`, and `unsafe` is what removes that
        // requirement rather than any shape `facade_rejection`
        // already accepted. `Task` still may not appear anywhere else —
        // nested in the payload `a` above, nested under some other type
        // (`Maybe (Task Int)`), or anywhere at all in an `unsafe`
        // facade's result, which gets no exemption from this.
        //
        // `is_task_applied(result)` tells "the right shape with the
        // wrong contents" (`Task Int`) apart from "`Task` in a position
        // that was never going to be it" (`Maybe (Task Int)`), which is
        // what keeps the two error variants pointed at what each is
        // actually about.
        if function.marked_unsafe {
            if let Some(held) = contains_task(result, uncrossable) {
                return misplaced(held);
            }
        } else if is_task_applied(result) {
            match effectful_result_payload(result) {
                Some(payload) => {
                    if let Some(held) = contains_task(payload, uncrossable) {
                        return misplaced(held);
                    }
                }
                None => {
                    return Err(Error::FacadeResultNotEffect(
                        function.name.clone(),
                        function.annotation_span,
                    ));
                }
            }
        } else if let Some(held) = contains_task(result, uncrossable) {
            return misplaced(held);
        } else {
            return Err(Error::FacadeResultNotEffect(
                function.name.clone(),
                function.annotation_span,
            ));
        }
    }

    Ok(())
}

/// Check that every element of `context` — what an annotation wrote in front of
/// `=>`, already split into a list by the parser — is shaped like a constraint,
/// and hand back each constraint's class name and arguments.
///
/// A constraint here is an uppercase name applied to one or more arguments.
/// Nothing is resolved here: whether the name is a class, and whether its arguments
/// are types in scope, is not checked. A class head's, an instance's and an
/// annotation's constraints are resolved afterwards, by `classes::constraints`; a
/// facade signature's are not resolved at all. The list may be of any length. Every
/// malformed element is reported, each at its own span.
fn validate_context(
    context: &parser::Context,
) -> Result<Vec<(&Name, &[parser::Type])>, Vec<Error>> {
    collect_accumulate(context.constraints.iter().map(|constraint| {
        let kind = match &constraint.kind {
            parser::TypeKind::Unqualified(class, args) if !args.is_empty() => {
                return Ok((class, args.as_slice()));
            }
            parser::TypeKind::Unqualified(name, _) => {
                InvalidConstraintKind::Unapplied(name.clone())
            }
            parser::TypeKind::Variable(name) => InvalidConstraintKind::Variable(name.clone()),
            parser::TypeKind::Arrow(..) => InvalidConstraintKind::Arrow,
            parser::TypeKind::Tuple(..) => InvalidConstraintKind::Tuple,
            parser::TypeKind::Unit => InvalidConstraintKind::Unit,
            parser::TypeKind::Record(..) => InvalidConstraintKind::Record,
        };

        Err(Error::InvalidConstraint(kind, constraint.span))
    }))
}

/// Transform a given `parser::Module` into a `canonical::Module`, or into the errors
/// that kept it from being one.
///
/// [`canonicalize_recovering`], reduced to all-or-nothing: a module that came back with
/// errors is `Err` with all of them.
pub fn canonicalize(
    package: &PackageName,
    interfaces: &HashMap<Name, Interface>,
    source: &parser::Module,
) -> Result<Module, Vec<Error>> {
    let Canonicalized { module, errors } = canonicalize_recovering(package, interfaces, source);

    if errors.is_empty() {
        Ok(module)
    } else {
        Err(errors)
    }
}

/// Transform a given `parser::Module` into a `canonical::Module`, and hand it back
/// beside every error found on the way.
///
/// There is always a module. An import that does not resolve is reported as one
/// [`Error::EnvironmentErrors`] and costs the module that import and nothing else. A
/// declaration that does not canonicalize costs the module that declaration and nothing
/// else. A value declaration is recorded in [`Module::broken`], with its annotation when
/// that canonicalized; a `type`, `infix`, `class` or `instance` declaration is left out of
/// [`Module::types`], [`Module::infixes`], [`Module::classes`] or [`Module::instances`]. An
/// `exposing` entry that does not resolve is left out of [`Module::exports`].
///
/// # Declarations that failed to parse
///
/// `source` may be a module that parsed only in part ([`parser::Module::failed`]), and
/// each declaration chunk that failed has already been reported as a syntax error. A chunk
/// that names a value puts that name in scope, so a reference to it resolves, and the
/// value is recorded in [`Module::broken`] with no error of its own: its annotation, when
/// one parsed, is read and checked as any other's, and nothing else of it is. A chunk that
/// names nothing makes the scope incomplete before the first sub-pass runs ([`DEC-23`
/// decision
/// 4](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#4--one-name-is-read-off-a-failed-chunk-a-values)).
///
/// # Incomplete scopes
///
/// A scope is [incomplete](Module::incomplete) when a name could be missing from it for
/// a reason already reported, and a not-found error raised in one is dropped
/// ([`DEC-23` decision
/// 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#3--an-error-that-restates-a-reported-failure-is-dropped-by-a-flag-on-the-scope)).
/// Each sub-pass's errors are filtered by the flag as it stood **before** that sub-pass
/// ran: a declaration's own failure is reported, and what it makes incomplete is
/// everything after it. A failed `type alias` declaration makes the scope incomplete for
/// everything after the aliases but the `infix` declarations, which an alias supplies
/// nothing to, a failed `infix` declaration for
/// everything after the infixes, a failed `type` declaration for everything after the
/// types, a failed `class` declaration for the values, the bindings of the classes and
/// the instances, and the `exposing` list, a derivation that failed its checks for the
/// instances, and the `exposing` list, and a failed `instance` declaration for the
/// `exposing` list. A `module foreign` facade that declares a `type`, a `type alias` or an
/// `infix` is the
/// exception to the order: the declaration is never registered, so the scope is incomplete
/// from the facade's own signatures on. Dropping an error does not make
/// its declaration sound. A declaration the dropped error broke is left out all the same;
/// one whose only error was a name that did not resolve stays in [`Module::values`] holding
/// a hole ([`ExpressionKind::Hole`], [`PatternKind::Hole`]) for it, which no backend emits
/// and [`Value::holds_hole`] finds.
///
/// Whether this module is exempt from the default imports is not this function's
/// question to answer: `new_environment` derives it from `package` itself
/// ([`PackageName::is_core`]) once `name` is built.
pub fn canonicalize_recovering(
    package: &PackageName,
    interfaces: &HashMap<Name, Interface>,
    source: &parser::Module,
) -> Canonicalized {
    let name = ModuleName {
        package: package.clone(),
        name: source.name.clone(),
    };

    let mut errors: Vec<Error> = vec![];
    let (mut env, import_errors) = new_environment(&name, interfaces, &source.imports);
    if !import_errors.is_empty() {
        // Reported whole, and never filtered: this is the failure everything else
        // in an incomplete scope restates.
        errors.push(import_errors.into());
    }

    // The scope holds exactly what the imports put there, which is the one moment a
    // declared name can be compared with it: everything registered below replaces an
    // entry an import made. The declaration keeps the name, so this is all that is said
    // about it.
    errors.extend(clashes::import_clashes(&env, source));

    // A declaration that failed to parse has already been reported as a syntax error.
    // One that names a value puts the name in scope, so a reference to it resolves, and
    // the value is broken below with no error of its own. One that names nothing could
    // have declared any name at all, so the scope is incomplete from the first sub-pass
    // on ([`DEC-23` decision
    // 4](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#4--one-name-is-read-off-a-failed-chunk-a-values)).
    let unparsed = unparsed_values(source);
    for name in unparsed.keys() {
        env.insert_top_level_value(name.clone());
    }
    if source.failed.iter().any(|failed| failed.declares.is_none()) {
        env.set_incomplete();
    }

    // `unsafe` is a claim about the companion standing behind a facade signature,
    // so it has nothing to say on a declaration with a body above it. The grammar
    // accepts the word on any annotation — it has no way to know the module's
    // header — which leaves this as the only place that can reject one. Reported
    // for every marked declaration, then canonicalization carries on, so a module
    // with a stray `unsafe` still reports whatever else is wrong with it.
    if !source.binding_foreign {
        errors.extend(
            source
                .functions
                .iter()
                .filter(|f| f.marked_unsafe)
                .map(|f| Error::UnsafeOutsideFacade(f.name.clone(), f.annotation_span)),
        );
    }

    // A facade signature's context is checked for its shape and rejected here, and is
    // not resolved: a facade takes no constraint, so the classes it names do not matter.
    // Every other module's annotation context is resolved with the annotation, in
    // `annotation`, and kept on the canonical value beside the type
    // (`Value::TypedValue::context`, `Broken::context`), from where `to_interface`
    // publishes it. The type checker reads only the type after `=>`.
    if source.binding_foreign {
        for function in source.functions.iter() {
            if let Some(context) = &function.context {
                if let Err(malformed) = validate_context(context) {
                    errors.extend(malformed);
                }

                errors.push(Error::FacadeConstrained(
                    function.name.clone(),
                    context.span,
                ));
            }
        }
    }

    let (infixes, types, aliases, classes, instances, values, mut broken) = if source
        .binding_foreign
    {
        // A `module foreign` facade runs a parallel canonicalization process as the constraints are a bit different:
        // - Only functions without bindings are authorized.
        // - Infixes and types are forbidden.
        // The idea being to have the facade stand for the companion file shipped beside it.
        // Assuming Json types are part of the prelude, this should goes well with the restriction on what types are available for bindings.

        // Verify no infix present
        if !source.infixes.is_empty() {
            let e = source
                .infixes
                .iter()
                .map(|i| Error::InfixDeclared(i.operator.clone(), i.span));
            errors.extend(e);
        }
        // Verify no types present
        if !source.types.is_empty() {
            let e = source
                .types
                .iter()
                .map(|t| Error::TypeDeclared(t.name.clone(), t.span));
            errors.extend(e);
        }
        // A type or an operator the facade declared is never registered, so a signature that
        // names it would be reported missing: the scope is incomplete, which also reaches
        // the facade's interface and so its importers
        // ([`DEC-23` decision 3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)).
        errors.extend(
            source
                .aliases
                .iter()
                .map(|a| Error::TypeDeclared(a.name.clone(), a.span)),
        );
        if !source.infixes.is_empty() || !source.types.is_empty() || !source.aliases.is_empty() {
            env.set_incomplete();
        }
        // Nor classes and instances: a facade holds signatures only.
        errors.extend(
            source
                .classes
                .iter()
                .map(|class| Error::ClassDeclared(class.span)),
        );
        errors.extend(
            source
                .instances
                .iter()
                .map(|instance| Error::InstanceDeclared(instance.span)),
        );

        // Register each binding as a top-level value before resolving any of
        // them, the same as the non-`foreign` branch below — otherwise
        // `do_exports`'s existence check (`BUG-8`) would reject a facade
        // exposing its own declared binding, since nothing would have told
        // `env` the binding exists.
        for f in source.functions.iter() {
            env.insert_top_level_value(f.name.clone());
        }

        let check_signature = |function: &parser::Function, tpe: &Type| {
            check_facade_signature(function, tpe, &env, interfaces)
        };

        // Iterate on values. A signature that is rejected is recorded as broken, with
        // its type when that canonicalized.
        let iter = source.functions.iter().map(|function| {
            let tpe = function
                .tpe
                .as_ref()
                .map(|tpe| Type::from_parser_type(&env, tpe));

            // A signature written again is reported with the first one, which is held to
            // the facade rules as it would be alone: a repeat does not hide what is wrong
            // with the signature it repeats.
            let repeated = annotations_repeated(function);

            // A declaration a failed chunk names is broken whatever parsed of it, and
            // only its annotation, when one parsed, is checked: a missing signature or
            // a binding beside it may be the chunk that failed.
            if let Some(chunks) = unparsed.get(&function.name) {
                return Err(match tpe {
                    Some(Ok(tpe)) => {
                        let mut errors: Vec<Error> =
                            check_signature(function, &tpe).err().into_iter().collect();
                        errors.extend(repeated);
                        Rejected::unparsed(function, Some((tpe, Vec::new())), errors, chunks)
                    }
                    Some(Err(error)) => {
                        let mut errors = vec![error];
                        errors.extend(repeated);
                        Rejected::unparsed(function, None, errors, chunks)
                    }
                    None => Rejected::unparsed(function, None, repeated, chunks),
                });
            }

            // A signature written again is reported with a body beside it as well: the
            // signature's own error, the repeat, then the body's, so a facade author is told
            // of all of it at once.
            if !repeated.is_empty() {
                let binding = facade_binding_declared(function);
                return Err(match tpe {
                    Some(Ok(tpe)) => {
                        let mut errors: Vec<Error> =
                            check_signature(function, &tpe).err().into_iter().collect();
                        errors.extend(repeated);
                        errors.extend(binding);
                        Rejected::new(function, Some((tpe, Vec::new())), errors)
                    }
                    Some(Err(error)) => {
                        let mut errors = vec![error];
                        errors.extend(repeated);
                        errors.extend(binding);
                        Rejected::new(function, None, errors)
                    }
                    None => {
                        let mut errors = repeated;
                        errors.extend(binding);
                        Rejected::new(function, None, errors)
                    }
                });
            }

            // Make sure there is no binding
            if let Some(binding) = facade_binding_declared(function) {
                // The signature's own error is reported too, as `do_values` does for a
                // body beside a failed annotation: the annotation's first, then the
                // binding's. A missing signature is that error as well.
                return Err(match tpe {
                    Some(Ok(tpe)) => {
                        let mut errors: Vec<Error> =
                            check_signature(function, &tpe).err().into_iter().collect();
                        errors.push(binding);
                        Rejected::new(function, Some((tpe, Vec::new())), errors)
                    }
                    Some(Err(error)) => Rejected::new(function, None, vec![error, binding]),
                    None => Rejected::new(
                        function,
                        None,
                        vec![
                            Error::NoTypeInBinding(function.name.clone(), function.spans.first()),
                            binding,
                        ],
                    ),
                });
            }

            // Make sure there is a type
            let tpe = match tpe {
                Some(Ok(tpe)) => tpe,
                Some(Err(error)) => return Err(Rejected::new(function, None, vec![error])),
                None => {
                    return Err(Rejected::new(
                        function,
                        None,
                        vec![Error::NoTypeInBinding(
                            function.name.clone(),
                            function.spans.first(),
                        )],
                    ));
                }
            };

            match check_signature(function, &tpe) {
                Ok(()) => {}
                Err(error) => {
                    return Err(Rejected::new(
                        function,
                        Some((tpe, Vec::new())),
                        vec![error],
                    ));
                }
            }

            let name = function.name.clone();
            // TODO Think how it's going to be represented. Currently canonical values assume an expression is present
            //      I'd like to not introduce a trait or new struct for binding. Should we fake an expression or create
            //      a new type of value ? New type of value will be annoying for regular modules as they aren't present
            //      there. Fake expression might be ok as MVP. We have to make sure that binding module are removed from
            //      some phase of the compilation pipeline.
            let value = Value::TypedValue {
                name: name.clone(),
                patterns: vec![],
                // A `module foreign` facade has no body in the source, so this
                // stand-in has nothing to point at (see the TODO above).
                body: Expression::bare(ExpressionKind::Unit),
                tpe,
                // A facade's context is `FacadeConstrained`, reported above.
                context: Vec::new(),
                marked_unsafe: function.marked_unsafe,
                spans: function.spans.clone(),
                annotation_span: function.annotation_span,
            };

            Ok((name, value))
        });
        let (values, rejected): (HashMap<Name, Value>, Vec<Box<Rejected>>) = collect_partial(iter);
        let (broken, rejected_errors) = Rejected::split(rejected);
        errors.extend(without_restated(rejected_errors, env.is_incomplete()));

        (
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            Vec::new(),
            values,
            broken,
        )
    } else {
        // Because we are rewriting infixes in this phase, we must do this check before
        // resolving values.
        //
        // Each sub-pass below has its errors filtered by whether the scope was
        // incomplete when the sub-pass *started* (`without_restated`): the failure of a
        // declaration is reported, and what it makes incomplete is what comes after it.
        // A class member is a top-level value of this module, which is what lets an
        // `infix` declaration name one.
        let members: Vec<(&Name, &Name, NodeSpan)> = source
            .classes
            .iter()
            .filter_map(|class| match &class.head.kind {
                parser::TypeKind::Unqualified(name, _) => Some((name, class)),
                _ => None,
            })
            .flat_map(|(class_name, class)| {
                classes::member_names(class).map(move |(member, span)| (member, class_name, span))
            })
            .collect();

        // Every `type` declaration of this module is in scope for every one of
        // them, its own body included, so all of their names are registered
        // before any body is canonicalized. Doing it as `do_types` produced each
        // union instead would make a declaration resolvable only from the ones
        // written below it, and leave a self-referential declaration —
        // `type Never = JustOneMore Never` — naming a type nothing has heard of.
        // The name and its arity are all a use site needs; `insert_union_type`
        // below fills the constructors in once the bodies are built.
        //
        // Only a name's first declaration is registered, the one `do_types` keeps: a
        // repeat's arity would otherwise replace the first's, and the first's own
        // correct use of itself would be reported against the repeat's arity. A `type
        // alias` shares the namespace, so it can be that first declaration.
        let first = aliases::first_declarations(source);
        for tpe in source.types.iter() {
            if aliases::is_first(&first, &tpe.name, tpe.span) {
                env.insert_declared_type(&tpe.name, tpe.type_arguments.clone());
            }
        }

        // The aliases come before everything that reads a type, the `infix` check on a
        // signature's arguments included: each use is replaced by what the alias names.
        //
        // The infixes are filtered by the flag as it stood before the aliases: an alias
        // can supply no function, so one that failed restates none of their errors.
        let before_aliases = env.is_incomplete();
        let aliases::Aliases {
            aliases,
            errors: alias_errors,
            failed,
        } = aliases::do_aliases(&mut env, &source.aliases, &first);
        if failed {
            env.set_incomplete();
        }
        errors.extend(alias_errors);

        let (infixes, infix_errors, unannotated) =
            do_infixes(source, &mut env, &members, &unparsed);
        if infix_errors
            .iter()
            .any(|error| !matches!(error, Error::InfixDeclaredTwice(..)))
        {
            // The operator the declaration would have named is missing from the scope.
            // A repeat is no such error: the first declaration of its operator is kept, so
            // nothing is missing, and setting the flag would drop an unrelated not-found.
            env.set_incomplete();
        }
        errors.extend(without_restated(infix_errors, before_aliases));
        errors.extend(unannotated);

        let incomplete = env.is_incomplete();
        let (types, type_errors) = do_types(&env, &source.types, &first);
        if type_errors
            .iter()
            .any(|error| !matches!(error, Error::TypeDeclaredTwice(..)))
        {
            // The constructors the declaration would have named are missing from the
            // scope, and so is the type from the interface. A repeat is no such error:
            // the first declaration of its name is kept, with its constructors, so
            // nothing is missing, and setting the flag would drop an unrelated not-found.
            env.set_incomplete();
        }
        errors.extend(without_restated(type_errors, incomplete));

        for (n, t) in types.iter() {
            env.insert_union_type(n.clone(), t.clone());
        }

        trace!("Environment after do_types: {:#?}", env);

        // Every class name is registered before any class is read, so a superclass or an
        // instance can name one written further down the file. A class that fails leaves
        // its members, and the instances of it, missing from the scope.
        let incomplete = env.is_incomplete();
        let (declared, mut class_errors) =
            classes::declare_classes(&mut env, &source.classes, &first);
        let mut signatures = Vec::new();
        for (index, name, variable) in declared {
            let class = &source.classes[index];
            match classes::class_signature(&env, class, name, variable) {
                Ok(signature) => {
                    env.insert_class_signature(name, signature.clone());
                    signatures.push((class, name, signature));
                }
                Err(errors) => class_errors.extend(errors),
            }
        }
        if !class_errors.is_empty() {
            env.set_incomplete();
        }
        errors.extend(without_restated(class_errors, incomplete));
        // A member and a value sharing a name leave neither missing from the scope.
        errors.extend(member_clashes(&members, &source.functions, &unparsed));

        for (member, _, _) in members.iter() {
            env.insert_top_level_value((*member).clone());
        }

        // TODO Should I manage infixes rewrite here too ?
        // Yes I should do it here
        let incomplete = env.is_incomplete();
        let Values {
            values,
            broken,
            errors: value_errors,
        } = do_values(&mut env, &source.functions, &unparsed);
        errors.extend(without_restated(value_errors, incomplete));

        // A derivation's bindings and an instance's are ordinary values, and may name
        // any value of the module, so they are read once every value is in scope.
        let incomplete = env.is_incomplete();
        let mut unresolved = Vec::new();
        let mut derivation_errors = Vec::new();
        let mut canonical_classes = HashMap::new();
        for (class, name, mut signature) in signatures {
            let (derivations, errors) =
                derivation::class_derivations(&env, class, name, &signature, &mut unresolved);
            signature.derivations_rejected = !errors.is_empty();
            derivation_errors.extend(errors);
            signature.derivations = derivations;
            // An instance of the class, in this module, is read against the derivations.
            env.insert_class_signature(name, signature.clone());
            canonical_classes.insert(name.clone(), Class { signature });
        }
        // A failed derivation removes no name from the scope, so the scope stays as complete
        // as it was. The class carries that its derivations were rejected, which is what
        // keeps an instance asking to be derived from restating it.
        errors.extend(without_restated(derivation_errors, incomplete));

        let incomplete = env.is_incomplete();
        let mut binding_errors = Vec::new();
        let classes::Instances {
            instances,
            errors: instance_errors,
        } = classes::do_instances(&env, &source.instances, &mut unresolved);
        // An instance left out of the module is one an importer's scope will not have, and
        // some are left out with no error here: one of a class whose derivations were
        // rejected.
        if !instance_errors.is_empty() || instances.len() < source.instances.len() {
            env.set_incomplete();
        }
        binding_errors.extend(instance_errors);
        binding_errors.extend(unresolved);
        errors.extend(without_restated(binding_errors, incomplete));

        (
            infixes,
            types,
            aliases,
            canonical_classes,
            instances,
            values,
            broken,
        )
    };

    // A value only a failed chunk declares has no `parser::Function` for either branch
    // to have read, and nothing of it to keep but where it was written.
    broken.extend(
        unparsed
            .iter()
            .filter(|(name, _)| !source.functions.iter().any(|f| &f.name == *name))
            .map(|(name, chunks)| Broken {
                name: name.clone(),
                spans: DeclarationSpans::none(),
                failed_chunks: chunks.clone(),
                tpe: None,
                context: Vec::new(),
                annotation_span: NodeSpan::none(),
            }),
    );
    broken.sort_by(|left, right| left.name.as_str().cmp(right.name.as_str()));

    // A parameterless binding's value has to exist before it can be used, so a
    // cycle that holds one — through other bindings or through functions — is an
    // error (`docs/spec/evaluation-semantics.md#a-binding-may-not-depend-on-itself`).
    // Independent of exports, so this runs regardless of what `do_exports` below
    // finds.
    if let Err(err) = check_self_dependency(&values) {
        errors.extend(err);
    }

    // We do exports at the end, and verify that all exported value do
    // have a reference within the current module
    // A declaration that is broken and was written with no annotation is in neither
    // `values` nor `Broken::tpe`, so `do_exports` is told of it here: it is as exposed
    // and as unannotated as a sound `Value::Value`. A facade is left out: its unannotated
    // signature already is `NoTypeInBinding`. So is a declaration a failed chunk names,
    // whose annotation may be that chunk.
    let unannotated_broken: HashMap<Name, NodeSpan> = source
        .functions
        .iter()
        .filter(|f| {
            !source.binding_foreign
                && f.tpe.is_none()
                && !unparsed.contains_key(&f.name)
                && broken.iter().any(|b| b.name == f.name)
        })
        .map(|f| (f.name.clone(), f.spans.first()))
        .collect();
    let member_classes: HashMap<&Name, &Name> = classes
        .iter()
        .flat_map(|(class, c)| c.signature.members.iter().map(move |m| (&m.name, class)))
        .collect();
    let (exports, export_errors) = do_exports(
        &source.exposing,
        &env,
        &values,
        &unannotated_broken,
        &member_classes,
    );
    errors.extend(without_restated(export_errors, env.is_incomplete()));
    errors.extend(unannotated_derivation_values(
        &source.exposing,
        &exports,
        &classes,
        &infixes,
        &values,
        &unannotated_broken,
    ));

    // A declaration written with an annotation that did not canonicalize is recorded
    // with no type, and the interface cannot publish it. That is a name missing from
    // the interface while this module's own scope is whole, so it is a case the
    // environment's flag does not already say. A declaration a failed chunk names and
    // that has no type is the other: its annotation may be the chunk that failed.
    let annotation_failed = source
        .functions
        .iter()
        .any(|f| f.tpe.is_some() && broken.iter().any(|b| b.name == f.name && b.tpe.is_none()))
        || broken
            .iter()
            .any(|b| b.tpe.is_none() && unparsed.contains_key(&b.name));

    let readable = derivation::Readable {
        module: &name,
        classes: &classes,
        values: &values,
        broken: &broken,
        interfaces,
    };
    let derivation_imports = classes
        .iter()
        .map(|(class, declaration)| {
            let imports = derivation::imported_declarations(&declaration.signature, &readable);
            (class.clone(), imports)
        })
        .collect();

    let warnings = if errors.is_empty() && !env.is_incomplete() {
        unused_imports::unused_imports(&env, interfaces, &source.imports)
    } else {
        Vec::new()
    };

    Canonicalized {
        module: Module {
            name,
            exports,
            exposing_span: source.exposing_span,
            infixes,
            types,
            aliases,
            classes,
            instances,
            derivation_imports,
            imported_classes: env.imported_classes(),
            imported_instances: env.imported_instances().to_vec(),
            imported_uncrossable_unions: env.uncrossable_unions().clone(),
            imported_derivable_classes: env.imported_derivable_classes().clone(),
            constructor_spellings: env.constructor_spellings(),
            values,
            broken,
            binding_foreign: source.binding_foreign,
            incomplete: env.is_incomplete() || annotation_failed,
            warnings,
        },
        errors,
    }
}

/// Every value a declaration chunk of `source` that failed to parse names
/// ([`parser::Failed::declares`]), with where it was written: the span of each chunk
/// naming it, one apart from the next and in source order. They are not merged, since
/// the smallest span covering two chunks covers whatever is declared between them.
fn unparsed_values(source: &parser::Module) -> HashMap<Name, Vec<NodeSpan>> {
    let mut unparsed: HashMap<Name, Vec<NodeSpan>> = HashMap::new();
    for failed in &source.failed {
        if let Some(name) = &failed.declares {
            unparsed
                .entry(name.clone())
                .or_default()
                .push(NodeSpan::new(failed.span.start, failed.span.end));
        }
    }
    unparsed
}

/// The list literal `elements` were written in, at `span`: the `Cons` chain they spell out
/// around a `Nil` ([Lists](https://francois.monniot.eu/zelkova-lang/spec/lists.html#list-literals)), so `[a, b]` is
/// `Cons a (Cons b Nil)` and `[]` is `Nil`.
///
/// Both constructors are named by `List`'s declaration ([`scalars::LIST`]) and never
/// through scope: `std/core`'s `List` exposes neither, and a module that declares its
/// own `Cons` changes nothing about a literal. All a literal asks of the scope is that
/// the union be in reach, which an import of `List`, written or default, provides; when
/// it is not, [`Error::ListUnavailable`] is pushed onto `unresolved` and the literal is
/// a hole.
///
/// The union is read through [`Environment::declared_union`], which carries the
/// constructors an importer cannot name, and `Nil` must take no argument and `Cons` two,
/// as the type below says. A `zelkova-core` whose `List` declares anything else is
/// [`Error::ListConstructorMissing`], so the typer, which reads the same declaration
/// ([`Interface::opaque_declarations`], [`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md)), is
/// never handed a constructor it does not have.
///
/// `Nil` and each outermost application is given the literal's span, since neither was
/// written anywhere narrower; the `Cons` of an element, and its application to that
/// element, are given the element's, which is where an element that disagrees is blamed.
fn list_literal(
    span: NodeSpan,
    elements: Vec<Expression>,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Expression {
    let list = scalars::LIST.qual_name();
    if list_constructors(span, ListForm::Literal, env, unresolved).is_none() {
        return Expression::new(span, ExpressionKind::Hole);
    }

    let element = Type::Variable(Name::new("a"));
    let list_of = |element: &Type| Type::Type(list.clone(), vec![element.clone()]);
    let nil = Expression::new(
        span,
        ExpressionKind::VarConstructor(list.sibling(&Name::new(scalars::NIL)), list_of(&element)),
    );
    let cons_type = Type::Arrow(
        Box::new(element.clone()),
        Box::new(Type::Arrow(
            Box::new(list_of(&element)),
            Box::new(list_of(&element)),
        )),
    );
    let cons = list.sibling(&Name::new(scalars::CONS));

    elements.into_iter().rev().fold(nil, |rest, first| {
        // The `Cons` and the application of it to its element are given the element's
        // span, and only the outermost application the literal's. A type error in the
        // chain is blamed on the node being applied, so an element that disagrees with
        // the rest — whether or not it is a literal that blames itself — is where the
        // caret lands, and not the whole list. Both applications are marked
        // `ApplyForm::ListElement`, so the typer words the blame as the literal's
        // (`Reason::ListElement`) and not as an application's.
        let at_element = first.span;
        let constructor = Expression::new(
            at_element,
            ExpressionKind::VarConstructor(cons.clone(), cons_type.clone()),
        );
        let applied = Expression::new(
            at_element,
            ExpressionKind::Apply(
                Box::new(constructor),
                Box::new(first),
                ApplyForm::ListElement,
            ),
        );
        Expression::new(
            span,
            ExpressionKind::Apply(Box::new(applied), Box::new(rest), ApplyForm::ListElement),
        )
    })
}

/// The prefix negation written at `span`, its `-` at `minus`, of `operand`: `Basics.negate`
/// applied to it ([Expressions](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#prefix-negation)).
///
/// `negate` is named by its declaration, [`scalars::NEGATE`], through
/// [`Environment::declared_value`], and never through scope: a `negate` the module declares
/// or binds itself, or a `Basics` imported under an alias or exposing no `negate`, leaves `-e`
/// meaning the same thing. The reference takes the span of the `-`, the source it stands
/// for, so a type error blamed on it underlines what the user wrote. A module where
/// `Basics` is not in reach — no import of it, written or default, and not `Basics`
/// itself — is [`Error::NegateUnavailable`] pushed onto `unresolved`; one where it is and
/// declares no `negate` is [`Error::NegateMissing`]. Either way the negation is a hole, its
/// operand dropped once canonicalized ([`DEC-31`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-31.md)).
fn negation(
    span: NodeSpan,
    minus: NodeSpan,
    operand: Expression,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Expression {
    let negate = scalars::NEGATE.qual_name();
    let kind = match env.declared_value(&negate) {
        Some(DeclaredValue::TopLevel) => ExpressionKind::VarTopLevel(negate),
        Some(DeclaredValue::Foreign(tpe)) => {
            let package = negate.package().clone();
            ExpressionKind::VarForeign(negate, package, tpe.clone())
        }
        None => {
            let basics = ModuleName::new(negate.package().clone(), negate.module_name());
            unresolved.push(if env.module_in_reach(&basics) {
                Error::NegateMissing(minus)
            } else {
                Error::NegateUnavailable(minus)
            });
            return Expression::new(span, ExpressionKind::Hole);
        }
    };
    Expression::new(
        span,
        ExpressionKind::Apply(
            Box::new(Expression::new(minus, kind)),
            Box::new(operand),
            ApplyForm::Call,
        ),
    )
}

/// `Nil` and `Cons`, as `List` declares them, for the list literal or list pattern `form`
/// written at `span`; or, when the module cannot read one, the error saying why pushed
/// onto `unresolved` and `None`.
///
/// The union is read through [`Environment::declared_union`], which carries the
/// constructors an importer cannot name, and `Nil` must take no argument and `Cons` two. A
/// module where `List` is not in reach is [`Error::ListUnavailable`]; one where it is and
/// declares anything else is [`Error::ListConstructorMissing`], naming the first
/// constructor it lacks. A caller that is handed `None` builds a hole, so the typer, which
/// reads the same declaration ([`Interface::opaque_declarations`],
/// [`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md)), is never handed a constructor it does not
/// have.
fn list_constructors(
    span: NodeSpan,
    form: ListForm,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Option<(TypeConstructor, TypeConstructor)> {
    let Some(declaration) = env.declared_union(&scalars::LIST.qual_name()) else {
        unresolved.push(Error::ListUnavailable(span, form));
        return None;
    };
    let declared = |constructor: &str, arguments: usize| {
        declaration.variants.iter().find(|variant| {
            variant.name.as_str() == constructor && variant.type_parameters.len() == arguments
        })
    };
    let Some(nil) = declared(scalars::NIL, 0) else {
        unresolved.push(Error::ListConstructorMissing(span, scalars::NIL, 0, form));
        return None;
    };
    let Some(cons) = declared(scalars::CONS, 2) else {
        unresolved.push(Error::ListConstructorMissing(span, scalars::CONS, 2, form));
        return None;
    };
    Some((nil.clone(), cons.clone()))
}

/// The list pattern `elements` were written in at `span`, a bracket pattern: the `Cons`
/// chain they spell out around a `Nil` ([Lists](https://francois.monniot.eu/zelkova-lang/spec/lists.html#lists-in-patterns)),
/// so `[a, b]` is `Cons a (Cons b Nil)` and `[]` is `Nil`.
///
/// Both constructors are named by `List`'s declaration and never through scope, as
/// [`list_literal`] names them ([`list_constructors`] says what it takes of the
/// declaration). A pattern is a constructor pattern over them, so the typer, exhaustiveness
/// and the IR read it as any other and nothing after canonicalization learns about lists.
/// When `List` cannot be read the pattern is a [`PatternKind::Hole`] holding its elements,
/// which keeps the names they bind in scope.
///
/// The outermost `Cons` and the `Nil` are given the pattern's span, since neither was
/// written anywhere narrower, and a value that is not a list at all is blamed on the whole
/// pattern. The `Cons` that holds a later element is given that element's, as
/// [`list_literal`] gives the element's to its own.
fn list_pattern(
    span: NodeSpan,
    elements: Vec<Pattern>,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Pattern {
    let Some((nil, cons)) = list_constructors(span, ListForm::BracketPattern, env, unresolved)
    else {
        return Pattern::new(span, PatternKind::Hole(elements));
    };

    let nil = Pattern::new(
        span,
        PatternKind::Constructor {
            ctor: nil,
            args: Vec::new(),
        },
    );

    elements
        .into_iter()
        .enumerate()
        .rev()
        .fold(nil, |rest, (index, first)| {
            let at = if index == 0 { span } else { first.span };
            Pattern::new(
                at,
                PatternKind::Constructor {
                    ctor: cons.clone(),
                    args: vec![first, rest],
                },
            )
        })
}

/// The cons pattern `first :: rest` written at `span`: `Cons first rest`, read as
/// [`list_pattern`] reads a bracket pattern, and a [`PatternKind::Hole`] holding the two
/// when `List` cannot be read. The `Cons` is given the whole pattern's span.
fn cons_pattern(
    span: NodeSpan,
    first: Pattern,
    rest: Pattern,
    env: &dyn Environment,
    unresolved: &mut Vec<Error>,
) -> Pattern {
    match list_constructors(span, ListForm::ConsPattern, env, unresolved) {
        Some((_, cons)) => Pattern::new(
            span,
            PatternKind::Constructor {
                ctor: cons,
                args: vec![first, rest],
            },
        ),
        None => Pattern::new(span, PatternKind::Hole(vec![first, rest])),
    }
}

/// `errors` without the ones that only restate a failure already reported, when the scope
/// they were raised in is `incomplete`.
///
/// An incomplete scope is one where a name could be missing for a reason that has been
/// reported ([`Module::incomplete`]), so a name that is not found in it says nothing new:
/// `VariableNotFound`, `VariantNotFound`, `ListUnavailable`, `NegateUnavailable`,
/// `NegateMissing`, `ModuleNotImported`,
/// `TypeNotFound`, `ClassNotFound`, `ExportNotFound`, `InfixReferenceInvalidValue` and
/// `MissingSuperclassInstance` are
/// dropped, and every other error is kept. An
/// [`Error::Many`] is flattened into its members first, so a group holding one of each
/// keeps the member that is not a restatement. With `incomplete` false, `errors` comes
/// back untouched.
///
/// `InfixReferenceInvalidValue` is on that list although it is raised in one place only,
/// for an `infix` declaration naming a function this module does not declare, and so
/// restates nothing today: in an incomplete scope it is deferred, and the failure that
/// made the scope incomplete stands in the build. It would restate one if a function that
/// failed were ever left out of that function list.
///
/// `MissingSuperclassInstance` is on it because an instance that failed is published by
/// no interface, so a superclass instance its module wrote and could not keep is missing
/// from every importer's scope, and the module that wrote it has already said why.
///
/// Dropping an error does not make its declaration sound. A declaration the error broke
/// has already been left out of the module by the caller, and stays left out; one whose
/// error was a name that did not resolve keeps the hole standing for it, which no backend
/// emits.
fn without_restated(errors: Vec<Error>, incomplete: bool) -> Vec<Error> {
    if !incomplete {
        return errors;
    }

    fn flatten(error: Error, into: &mut Vec<Error>) {
        match error {
            Error::Many(members) => members.into_iter().for_each(|member| flatten(member, into)),
            error => into.push(error),
        }
    }

    let mut flat = Vec::new();
    for error in errors {
        flatten(error, &mut flat);
    }

    flat.retain(|error| {
        !matches!(
            error,
            Error::VariableNotFound(..)
                | Error::VariantNotFound(..)
                | Error::ListUnavailable(..)
                | Error::NegateUnavailable(..)
                | Error::NegateMissing(..)
                | Error::ModuleNotImported(..)
                | Error::TypeNotFound(..)
                | Error::ClassNotFound(..)
                | Error::ExportNotFound(..)
                | Error::InfixReferenceInvalidValue(..)
                | Error::MissingSuperclassInstance(..)
        )
    });
    flat
}

/// Whether `value` names no parameter — the kind of binding a cycle
/// [`check_self_dependency`] reports must hold, and the only kind
/// [`initialisation_order`] schedules. Both `Value` variants carry
/// their patterns under a different shape (`Vec<Pattern>` vs. `Vec<(Pattern,
/// Type)>`), so this is the one place that reaches past the difference to ask
/// how many there are.
fn is_parameterless(value: &Value) -> bool {
    match value {
        Value::Value { patterns, .. } => patterns.is_empty(),
        Value::TypedValue { patterns, .. } => patterns.is_empty(),
    }
}

/// Every `VarTopLevel` reference `expr` makes, walking every subexpression a
/// body can hold — a reference is a reference wherever it sits, including
/// inside a `case` branch or an `if` arm
/// (`docs/spec/evaluation-semantics.md#a-binding-may-not-depend-on-itself`).
///
/// `VarTopLevel` is the only expression kind this needs to look for: it is
/// what `Expression::from_parser`'s `Variable` arm produces for a name
/// `Environment::find_value` resolves to `ValueType::TopLevel`, which
/// `insert_top_level_value` sets only for a declaration of *this* module — a
/// local pattern binding resolves to `VarLocal` and an imported name to
/// `VarForeign`, neither of which this pass has any business following.
fn collect_top_level_refs(expr: &Expression, out: &mut Vec<(Name, NodeSpan)>) {
    match &expr.kind {
        ExpressionKind::VarTopLevel(qual) => out.push((qual.unqualified_name(), expr.span)),
        ExpressionKind::VarLocal(_)
        | ExpressionKind::VarKernel(_)
        | ExpressionKind::VarForeign(_, _, _)
        | ExpressionKind::VarConstructor(_, _)
        | ExpressionKind::Char(_)
        | ExpressionKind::String(_)
        | ExpressionKind::Int(_)
        | ExpressionKind::Float(_)
        | ExpressionKind::Unit
        // A label names no declaration.
        | ExpressionKind::Accessor(_, _)
        // A name that did not resolve names no declaration of this module.
        | ExpressionKind::Hole => {}
        ExpressionKind::Access(record, _, _) => collect_top_level_refs(record, out),
        ExpressionKind::Apply(a, b, _) => {
            collect_top_level_refs(a, out);
            collect_top_level_refs(b, out);
        }
        ExpressionKind::If(cond, then, els) => {
            collect_top_level_refs(cond, out);
            collect_top_level_refs(then, out);
            collect_top_level_refs(els, out);
        }
        ExpressionKind::Case(scrutinee, branches) => {
            collect_top_level_refs(scrutinee, out);
            for branch in branches {
                collect_top_level_refs(&branch.expression, out);
            }
        }
        // A `let`'s bindings run when the `let` is reached, so a reference inside one is
        // a reference of the body around it, as one in a `case` branch is.
        ExpressionKind::Let(bindings, body) => {
            for binding in bindings {
                collect_top_level_refs(binding.body_and_parameters().0, out);
            }
            collect_top_level_refs(body, out);
        }
        // A lambda's body runs only when the lambda is applied, which code that was handed
        // it can do, so its references are the enclosing body's (`dependency_graph`).
        ExpressionKind::Lambda(_, body) => collect_top_level_refs(body, out),
        ExpressionKind::Tuple(tuple) => {
            for e in tuple.iter() {
                collect_top_level_refs(e, out);
            }
        }
        ExpressionKind::Record(fields) => {
            for field in fields {
                collect_top_level_refs(&field.value, out);
            }
        }
        ExpressionKind::Update(record, fields) => {
            collect_top_level_refs(record, out);
            for field in fields {
                collect_top_level_refs(&field.value, out);
            }
        }
    }
}

/// The graph *depends on* is read off: one node per top-level declaration of `values`,
/// functions included, and an edge from `u` to `v` for every [`collect_top_level_refs`]
/// reference `u`'s body makes to `v`. A binding depends on everything it can reach along
/// these edges ([evaluation
/// semantics](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-with-no-parameters-is-evaluated-once)):
/// initialising a binding runs its body and whatever functions that body calls, and a
/// function can only be called by code that names it or was handed it by code that did,
/// so what can run while a binding is initialised is contained in what it reaches. The
/// relation over-approximates — `a = f` beside `f x = a` mentions `f` without calling it —
/// and [`DEC-19`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-19.md) is why that is the rule.
///
/// A reference to an imported name is never an edge: it never canonicalizes to
/// `VarTopLevel` in the first place (see [`collect_top_level_refs`]), and a cross-module
/// cycle is [`dependencies::ModuleWalker`](super::dependencies::ModuleWalker)'s to report.
/// A body that mentions `v` twice gives one edge.
///
/// Shared by [`check_self_dependency`], which asks which strongly-connected components hold
/// a parameterless binding and a cycle, [`initialisation_order`] (`GEN-7`), which orders
/// the components, and [`inference_groups`], which asks for the components of the
/// unannotated declarations alone — one edge set read by three passes, rather than three
/// graphs built from the same rule.
///
/// Nodes are added in name-sorted order, not `values`' raw `HashMap` iteration order, so
/// node indices — and everything `petgraph` derives from them, such as the order
/// `tarjan_scc` returns components in — depend on the names in the source rather than on
/// `values`' hash seed.
fn dependency_graph(values: &HashMap<Name, Value>) -> DiGraph<(&Name, &Value), ()> {
    let mut graph: DiGraph<(&Name, &Value), ()> = DiGraph::new();
    let mut nodes: HashMap<&Name, NodeIndex> = HashMap::new();

    let mut sorted: Vec<(&Name, &Value)> = values.iter().collect();
    sorted.sort_by(|(l, _), (r, _)| l.as_str().cmp(r.as_str()));

    for &(name, value) in &sorted {
        let idx = graph.add_node((name, value));
        nodes.insert(name, idx);
    }

    for &(name, value) in &sorted {
        let Some(&from) = nodes.get(name) else {
            continue;
        };

        let body = match value {
            Value::Value { body, .. } | Value::TypedValue { body, .. } => body,
        };

        let mut refs = Vec::new();
        collect_top_level_refs(body, &mut refs);

        for (referenced, _) in &refs {
            if let Some(&to) = nodes.get(referenced) {
                graph.update_edge(from, to, ());
            }
        }
    }

    graph
}

/// The declarations of `values` written without an annotation, grouped and ordered the way
/// their types are inferred: one group per strongly-connected component of
/// [`dependency_graph`] with the annotated declarations taken out, every group after the
/// groups it mentions. A group is one declaration unless declarations name each other in
/// a cycle, and lists its members by name.
///
/// An annotated declaration is no part of it because a reference to one reads its
/// annotation: it has a type before any body is read, so a cycle through it is no cycle
/// here. This is [`let_groups`]' question asked of a module.
pub(crate) fn inference_groups(values: &HashMap<Name, Value>) -> Vec<Vec<&Name>> {
    let graph = dependency_graph(values).filter_map(
        |_, &(name, value)| matches!(value, Value::Value { .. }).then_some(name),
        |_, _| Some(()),
    );

    // `tarjan_scc` returns a component after every component it has an edge to, and an
    // edge goes from a declaration to one it mentions.
    petgraph::algo::tarjan_scc(&graph)
        .into_iter()
        .map(|component| {
            let mut names: Vec<&Name> = component.into_iter().map(|idx| graph[idx]).collect();
            names.sort();
            names
        })
        .collect()
}

/// `LANG-35`: a strict, parameterless binding is evaluated once, before the program runs,
/// after everything it depends on — so a binding that depends on itself describes no such
/// order, whether the cycle is one binding long (`x = x`) or runs through other bindings
/// and functions (`a = f 1` beside `f x = a`).
///
/// Reports one [`Error::SelfDependency`] per strongly-connected component of
/// [`dependency_graph`] that both holds a parameterless binding and is a cycle: two or
/// more members, or one member with an edge to itself. `tarjan_scc` puts a single node in
/// its own component whether or not it has that edge, which is why the one-member case is
/// asked separately. A component of functions only is never reported — a function's value
/// exists before its body runs — so `isEven`/`isOdd` and `f n = f n` pass. A binding with
/// an edge to itself inside a larger component (`a = (a, b)` beside `b = a`) is reported
/// once, with that component.
///
/// Members are ordered parameterless bindings first, then functions, each group by name,
/// so the report does not depend on traversal order and its first member — the one the
/// message and the primary label are about — is always a parameterless binding.
fn check_self_dependency(values: &HashMap<Name, Value>) -> Result<(), Vec<Error>> {
    let graph = dependency_graph(values);

    let mut errors = Vec::new();

    for component in petgraph::algo::tarjan_scc(&graph) {
        let cyclic = match component.as_slice() {
            [only] => graph.contains_edge(*only, *only),
            _ => true,
        };
        let holds_binding = component.iter().any(|&idx| is_parameterless(graph[idx].1));

        if !(cyclic && holds_binding) {
            continue;
        }

        let mut members: Vec<CycleMember> = component
            .iter()
            .map(|&idx| {
                let (name, value) = graph[idx];
                CycleMember {
                    name: name.clone(),
                    span: value.span(),
                    function: !is_parameterless(value),
                }
            })
            .collect();
        members.sort_by(|l, r| {
            l.function
                .cmp(&r.function)
                .then_with(|| l.name.as_str().cmp(r.name.as_str()))
        });

        errors.push(Error::SelfDependency(members));
    }

    if errors.is_empty() {
        Ok(())
    } else {
        Err(errors)
    }
}

/// `GEN-7`: the order `module`'s parameterless bindings must be initialised in — each
/// only after every parameterless binding it depends on, through functions as well as
/// directly
/// (`docs/spec/evaluation-semantics.md#a-binding-with-no-parameters-is-evaluated-once`).
///
/// Reads [`dependency_graph`], the graph [`check_self_dependency`] (`LANG-35`) reads, and
/// orders its strongly-connected components dependency-first, keeping only the
/// parameterless bindings. A plain topological sort of the graph itself would not do: a
/// cycle of functions only is legal, and a topological sort refuses any cycle. So the
/// components are condensed to one node each, which is acyclic, and that is what is
/// sorted. Functions take part in the sort — an edge through one is still an edge — but
/// are left out of what comes back.
///
/// Among components with no path between them, the one whose smallest member name sorts
/// first comes first, so the order is fixed by the names in the source: two runs of the
/// compiler over one unchanged module produce the same order, and two independent
/// constants come back in name order.
///
/// After `check_self_dependency` accepts a module, every component holding a
/// parameterless binding is that binding alone, so each binding has one well-defined
/// place. `ir::build`, this function's sole caller, also builds a module canonicalization
/// reported errors for, and one of those can be the cycle `check_self_dependency`
/// rejected. A component holding several parameterless bindings does not panic — this
/// codebase holds `panic!`/`unwrap()`/`expect()` off every non-test path — its bindings
/// come back together, in name order. A module with an error is never emitted, so that
/// order is never run.
///
/// A `module foreign` facade has no parameterless declarations to order for this purpose:
/// `unsafe pi : Float` names a foreign binding directly, with no Zelkova body to place,
/// and is evaluated on whatever schedule the target gives it
/// (`docs/spec/interop.md#facade-constants`), so this returns the empty list for one
/// without inspecting its (structurally parameterless, but synthetic) values.
pub(crate) fn initialisation_order(module: &Module) -> Vec<Name> {
    if module.binding_foreign {
        return Vec::new();
    }

    // `make_acyclic` drops the edges inside a component, so the condensation is a DAG.
    let condensed = petgraph::algo::condensation(dependency_graph(&module.values), true);

    let first_name = |idx: NodeIndex| -> &str {
        condensed[idx]
            .iter()
            .map(|(name, _)| name.as_str())
            .min()
            .unwrap_or_default()
    };

    // An edge `u -> v` means `u` depends on `v`, so a component is ready once every edge
    // out of it has been satisfied. `condensation(g, true)` calls `update_edge` for every
    // original edge between two distinct components, which updates an existing
    // component-to-component edge's weight rather than duplicating it, so no parallel
    // edges between distinct components ever reach `condensed` — the count below and the
    // one edge released per neighbor in the loop are counting the same, already
    // deduplicated set.
    let mut unsatisfied: Vec<usize> = condensed
        .node_indices()
        .map(|idx| condensed.edges_directed(idx, Direction::Outgoing).count())
        .collect();

    let mut ready: BinaryHeap<Reverse<(&str, NodeIndex)>> = condensed
        .node_indices()
        .filter(|idx| unsatisfied[idx.index()] == 0)
        .map(|idx| Reverse((first_name(idx), idx)))
        .collect();

    let mut order = Vec::new();

    while let Some(Reverse((_, idx))) = ready.pop() {
        let mut bindings: Vec<&Name> = condensed[idx]
            .iter()
            .filter(|(_, value)| is_parameterless(value))
            .map(|(name, _)| *name)
            .collect();
        bindings.sort_by(|l, r| l.as_str().cmp(r.as_str()));
        order.extend(bindings.into_iter().cloned());

        for dependent in condensed.neighbors_directed(idx, Direction::Incoming) {
            let count = &mut unsatisfied[dependent.index()];
            *count = count.saturating_sub(1);
            if *count == 0 {
                ready.push(Reverse((first_name(dependent), dependent)));
            }
        }
    }

    order
}

/// What [`do_values`] made of a module's value declarations.
struct Values {
    /// Every declaration that canonicalized.
    values: HashMap<Name, Value>,
    /// Every declaration that did not, in declaration order.
    broken: Vec<Broken>,
    /// Why each of [`broken`](Self::broken) did not, one or two errors per declaration,
    /// and every name a declaration of either list could not resolve, in declaration
    /// order.
    errors: Vec<Error>,
}

/// Canonicalize every value declaration of a module that is not a facade.
///
/// A declaration's annotation is canonicalized first and on its own, so that an error
/// in the body cannot keep the annotation from being read. A declaration whose
/// annotation (when it has one) and body both canonicalize is a [`Value`]. One whose
/// annotation or body does not is [`Broken`], carrying its annotation when that
/// canonicalized, and every error of the two is reported: the annotation's, then the
/// body's. A declaration `unparsed` names — a chunk of it failed to parse — is
/// [`Broken`] whatever its body, with its annotation's error alone reported.
///
/// A name in the body that does not resolve does not stop the body canonicalizing: it
/// is a hole ([`ExpressionKind::Hole`], [`PatternKind::Hole`]), and its error is
/// reported after the declaration's others, whether the declaration is a [`Value`] or
/// [`Broken`].
fn do_values(
    env: &mut RootEnvironment,
    functions: &[parser::Function],
    unparsed: &HashMap<Name, Vec<NodeSpan>>,
) -> Values {
    // Before resolving expressions, we store the top-level values in the environment.
    // We do so first because their expression below could refer to them.
    for f in functions.iter() {
        env.insert_top_level_value(f.name.clone());
    }

    let mut values = HashMap::new();
    let mut broken = Vec::new();
    let mut errors = Vec::new();

    for function in functions {
        let mut unresolved = Vec::new();
        match value_declaration(env, function, unparsed, &mut unresolved) {
            Ok(value) => {
                values.insert(function.name.clone(), value);
            }
            Err(rejected) => {
                broken.push(rejected.broken);
                errors.extend(rejected.errors);
            }
        }
        errors.extend(unresolved);
    }

    Values {
        values,
        broken,
        errors,
    }
}

/// One value declaration of [`do_values`], or the declaration recorded as broken beside
/// the errors that say why. Every name its body could not resolve is pushed onto
/// `unresolved`, whichever it is.
fn value_declaration(
    env: &RootEnvironment,
    function: &parser::Function,
    unparsed: &HashMap<Name, Vec<NodeSpan>>,
    unresolved: &mut Vec<Error>,
) -> Result<Value, Box<Rejected>> {
    let annotation = annotation(env, function);

    // A declaration a failed chunk names is broken whatever parsed of it. Its body
    // is not read: a binding that parsed may be one of several, and a missing one
    // may be the chunk that failed, so nothing said about it would be news.
    if let Some(chunks) = unparsed.get(&function.name) {
        return Err(match annotation {
            Annotation::Absent => Rejected::unparsed(function, None, vec![], chunks),
            Annotation::Canonical(tpe, context) => {
                Rejected::unparsed(function, Some((tpe, context)), vec![], chunks)
            }
            Annotation::Failed(errors) => Rejected::unparsed(function, None, errors, chunks),
        });
    }

    match (annotation, value_body(env, function, unresolved)) {
        (Annotation::Absent, Ok((patterns, body))) => Ok(Value::Value {
            name: function.name.clone(),
            patterns,
            body,
            spans: function.spans.clone(),
        }),
        (Annotation::Canonical(tpe, context), Ok((patterns, body))) => {
            let linear = Type::to_linear_types(&tpe);

            // A binding names at most as many parameters as its annotation has arrows; the
            // arrows left over are the type its body produces.
            if patterns.len() > tpe.arrow_count() {
                // TODO Better error message
                debug!(
                    "linear = {:#?}\nbindings = {:#?} (patterns.len ({}) > arrows ({}))",
                    linear,
                    function.bindings,
                    patterns.len(),
                    tpe.arrow_count()
                );
                return Err(Rejected::new(
                    function,
                    Some((tpe, context)),
                    vec![Error::BindingPatternsInvalidLen(function.spans.first())],
                ));
            }

            let patterns = patterns.into_iter().zip(linear).collect();

            Ok(Value::TypedValue {
                name: function.name.clone(),
                patterns,
                body,
                tpe,
                context,
                // `do_values` only runs for a module that is not a facade,
                // and `canonicalize` has already rejected a marked
                // annotation there.
                marked_unsafe: false,
                spans: function.spans.clone(),
                annotation_span: function.annotation_span,
            })
        }
        (Annotation::Absent, Err(body_error)) => {
            Err(Rejected::new(function, None, vec![body_error]))
        }
        (Annotation::Canonical(tpe, context), Err(body_error)) => Err(Rejected::new(
            function,
            Some((tpe, context)),
            vec![body_error],
        )),
        (Annotation::Failed(mut errors), body) => {
            errors.extend(body.err());
            Err(Rejected::new(function, None, errors))
        }
    }
}

/// A value declaration recorded as broken, beside the errors that say why.
///
/// Boxed where it is the `Err` of a declaration's result, since a [`Broken`] carries a
/// whole [`Type`] and the `Ok` side is usually the one taken.
struct Rejected {
    broken: Broken,
    errors: Vec<Error>,
}

impl Rejected {
    /// `function`, recorded as broken with `annotation` as its annotation's type and
    /// context, because of `errors`.
    fn new(
        function: &parser::Function,
        annotation: Option<(Type, Vec<Constraint>)>,
        errors: Vec<Error>,
    ) -> Box<Rejected> {
        Box::new(Rejected {
            broken: Broken::of(function, annotation),
            errors,
        })
    }

    /// `function`, which a declaration chunk that failed to parse also declares, recorded
    /// as broken with `annotation` as its annotation's type and context, because of
    /// `errors` and of the syntax error already reported. Its [`spans`](Broken::spans) are
    /// what parsed, and `chunks`, the failed chunks naming it, are kept beside them.
    fn unparsed(
        function: &parser::Function,
        annotation: Option<(Type, Vec<Constraint>)>,
        errors: Vec<Error>,
        chunks: &[NodeSpan],
    ) -> Box<Rejected> {
        let mut rejected = Rejected::new(function, annotation, errors);
        rejected.broken.failed_chunks = chunks.to_vec();
        rejected
    }

    /// Every declaration of `rejected`, and every error behind them, in the same order.
    fn split(rejected: impl IntoIterator<Item = Box<Rejected>>) -> (Vec<Broken>, Vec<Error>) {
        let mut broken = Vec::new();
        let mut errors = Vec::new();
        for rejected in rejected {
            broken.push(rejected.broken);
            errors.extend(rejected.errors);
        }
        (broken, errors)
    }
}

/// What a value declaration's annotation canonicalized to, read apart from its body.
enum Annotation {
    /// The declaration has no annotation.
    Absent,
    /// The annotation's type, and the constraints of its context, each resolved.
    Canonical(Type, Vec<Constraint>),
    /// Every error in the annotation: its context's, in the order written, then its
    /// type's.
    Failed(Vec<Error>),
}

/// What `function`'s annotation canonicalizes to, read apart from its body.
///
/// Its context is resolved through the routine a class head's and an instance's go
/// through ([`classes::constraints`]), each constraint held to a variable the type after
/// `=>` mentions. An annotation with a bad constraint fails as one with a bad type does.
fn annotation(env: &RootEnvironment, function: &parser::Function) -> Annotation {
    let Some(written) = &function.tpe else {
        return Annotation::Absent;
    };

    let tpe = Type::from_parser_type(env, written);

    // A variable an alias drops is not one the type mentions.
    let mut mentioned = classes::written_variables(written);
    if let Ok(tpe) = &tpe {
        mentioned.retain(|variable| classes::mentions(tpe, variable));
    }
    let context = classes::constraints(
        env,
        function.context.as_ref(),
        &mentioned,
        Error::ConstraintVariableNotInType,
    );

    match (context, tpe) {
        (Ok(context), Ok(tpe)) => Annotation::Canonical(tpe, context),
        (context, tpe) => {
            let mut errors = context.err().unwrap_or_default();
            errors.extend(tpe.err());
            Annotation::Failed(errors)
        }
    }
}

/// The parameters and the body of `function`, a value declaration of a module that is
/// not a facade, or the first error that kept them from canonicalizing. Every name they
/// could not resolve is a hole, with its error pushed onto `unresolved`.
///
/// A declaration of several clauses is read by [`clauses_body`], once its clauses are
/// known to stand together ([`Error::ClauseStandsApart`], one error for each clause that
/// does not) and its annotation is known to be written where it belongs
/// ([`annotation_misplaced`]). Either error is reported in place of reading any body.
fn value_body(
    env: &RootEnvironment,
    function: &parser::Function,
    unresolved: &mut Vec<Error>,
) -> Result<(Vec<Pattern>, Expression), Error> {
    let apart = clauses_apart(function);
    let mut misplaced = annotation_misplaced(function, apart.is_empty());
    misplaced.extend(apart);
    if !misplaced.is_empty() {
        let first = misplaced.remove(0);
        unresolved.extend(misplaced);

        return Err(first);
    }

    let clauses: Vec<&parser::Match> = function.bindings.iter().collect();

    clauses_body(
        env,
        &function.name,
        &clauses,
        function.spans.first(),
        unresolved,
    )
}

/// One [`Error::ClauseStandsApart`] for each clause of `function` that does not directly
/// follow the clause before it among the module's declarations
/// ([`parser::Positions`]), in the order the clauses were written.
///
/// A clause is judged against the one before it only when both have a position:
/// `from_declarations` records one for every clause, which is the invariant
/// [`parser::Positions::bindings`] states, so for a function read from source that is all of
/// them. A `Function` built by hand with fewer positions than clauses (`Positions::default()`
/// has none) has its clauses past the last position left unjudged, with no index to read
/// out of range, since a place nobody recorded cannot be said to be apart.
fn clauses_apart(function: &parser::Function) -> Vec<Error> {
    let clauses: Vec<NodeSpan> = function.bindings.iter().map(|c| c.span).collect();
    let placed: Vec<(usize, NodeSpan)> = function
        .positions
        .bindings
        .iter()
        .copied()
        .zip(clauses.iter().copied())
        .collect();

    stray_clauses(&function.name, &placed, &clauses)
}

/// One [`Error::ClauseStandsApart`] for each of `placed` whose position is not the one
/// directly after the position of the clause before it, in the order the clauses were
/// written. `placed` is the clauses of `name` that have a position, with it, in order;
/// `clauses` is every clause of `name`, each of which but the stray one is named in its
/// error. A module's declarations ([`clauses_apart`]) and a `let`'s bindings
/// ([`canonicalize_let`]) count positions each in their own sequence, so whatever else
/// that sequence holds between two clauses makes them apart.
fn stray_clauses(name: &Name, placed: &[(usize, NodeSpan)], clauses: &[NodeSpan]) -> Vec<Error> {
    placed
        .windows(2)
        .enumerate()
        .filter(|(_, pair)| pair[1].0 != pair[0].0 + 1)
        .map(|(before, pair)| {
            let stray = before + 1;
            let others = clauses
                .iter()
                .enumerate()
                .filter(|(i, _)| *i != stray)
                .map(|(_, span)| *span)
                .collect();

            Error::ClauseStandsApart(name.clone(), pair[1].1, others)
        })
        .collect()
}

/// The [`Error::FacadeBindingDeclared`] for a facade declaration that has a body, or `None`
/// when it has none. A facade declares signatures only, so a body is an error whatever else
/// is wrong with the declaration.
fn facade_binding_declared(function: &parser::Function) -> Option<Error> {
    function.bindings.first().map(|clause| {
        Error::FacadeBindingDeclared(function.name.clone(), clause.span, function.annotation_span)
    })
}

/// One [`Error::AnnotationRepeated`] for each annotation of `function` after the first,
/// or else, when `clauses_together` and `function` has an annotation and a clause, one
/// [`Error::AnnotationApart`] if the annotation is not written on the line directly above
/// the first clause.
///
/// Directly above is read off [`parser::Placement`], which looks at the source text between
/// the end of the annotation and the start of the first clause: it must be one newline and
/// the clause's indentation, and nothing else. Whatever else can stand there is a violation,
/// whether it takes a line of its own (another declaration, a blank line, a comment) or
/// not (a comment after the annotation, on its own last line); a clause written above its
/// annotation leaves no such gap at all. The declarations' order
/// ([`parser::Positions::annotation`]) would add nothing: a blank line and a comment leave
/// it unchanged.
///
/// A repeated annotation is reported alone: which of the annotations the placement rule
/// would be measured from is the question the repeat leaves open. A declaration whose
/// clauses stand apart (`clauses_together` false) has that reported alone, since an
/// annotation written between two clauses is the one mistake both errors would describe.
/// A declaration with no clause is not judged for placement: that is a `module foreign`
/// facade's signature, or [`Error::NoBindings`]. A place nobody recorded — a `Function`
/// built by hand — is not judged either.
fn annotation_misplaced(function: &parser::Function, clauses_together: bool) -> Vec<Error> {
    if !function.repeated_annotations.is_empty() {
        return annotations_repeated(function);
    }
    if !clauses_together {
        return Vec::new();
    }

    let placement = &function.positions.placement;
    if placement.annotation_directly_above == Some(false) {
        vec![Error::AnnotationApart(
            function.name.clone(),
            function.annotation_span,
            placement.first_binding,
        )]
    } else {
        Vec::new()
    }
}

/// One [`Error::AnnotationRepeated`] for each annotation of `function` after the first,
/// in the order they were written.
fn annotations_repeated(function: &parser::Function) -> Vec<Error> {
    function
        .repeated_annotations
        .iter()
        .map(|repeat| {
            Error::AnnotationRepeated(function.name.clone(), *repeat, function.annotation_span)
        })
        .collect()
}

/// The prefix of a parameter [`clauses_body`] makes up: `$clause$0`, `$clause$1`, ….
///
/// A Zelkova identifier never holds a `$`, so no name the source wrote can be one. The
/// second `$` keeps it from the emitter's own `$` and a word (`$scrutinee`, `$k`), and a
/// word that is not a serial keeps it from a derived instance's `$3$x` binder.
const CLAUSE_PARAMETER: &str = "$clause$";

/// The parameters and the body of the declaration `name`, written as `clauses`, one
/// [`parser::Match`] each, or the first error that kept them from canonicalizing. `span` is
/// where the declaration was written, for the errors that name the declaration as a whole,
/// and is one run of its [`DeclarationSpans`]. The `case` made of several clauses has the one
/// span an expression has, which covers its branches, so a chunk that failed to parse
/// between two of the clauses is inside it.
///
/// Every clause names the same number of parameters ([`Error::BindingPatternsInvalidLen`]),
/// a declaration of no clause at all is [`Error::NoBindings`], and a declaration of no
/// parameters has one clause ([`Error::ParameterlessClauseRepeated`], one error for each
/// clause after the first, in place of reading any body).
///
/// A declaration of one clause is that clause, read by [`match_body`]. A declaration of
/// several is one function over *k* fresh parameters, `$clause$0` to `$clause$`*k − 1*,
/// whose body is a `case` over them with one branch for each clause, in the order
/// written, so that the clauses are tried in that order and each one's names are in scope
/// in its own body and no other's. Each clause is read by [`match_body`], so its patterns
/// are one binding position ([`Error::PatternNameRepeated`]). The branches' patterns and the
/// `case`'s scrutinee have the shape [`pack`] gives *k* elements: the element itself for
/// one, a tuple for two and three, and for more a tuple of the first two and the packing
/// of the rest. That keeps one `case` whatever the arity — a `case` per parameter would
/// have to try a later clause when an earlier parameter's match fails further in — within
/// the arities [`Tuple`] has.
///
/// Each branch is marked [`CaseBranch::of_clause`], so that [`exhaustiveness::check`] and the
/// typer speak of the declaration's clauses rather than of a `case`.
fn clauses_body(
    env: &dyn Environment,
    name: &Name,
    clauses: &[&parser::Match],
    span: NodeSpan,
    unresolved: &mut Vec<Error>,
) -> Result<(Vec<Pattern>, Expression), Error> {
    // TODO Better error message with position of mismatch
    let same_arity = clauses
        .iter()
        .all(|clause| clause.patterns.len() == clauses[0].patterns.len());

    if !same_arity {
        return Err(Error::BindingPatternsInvalidLen(span));
    }

    let (first, second, rest) = match clauses {
        [] => return Err(Error::NoBindings(span)),
        // One clause converts directly to canonical form.
        [only] => return match_body(env, only, unresolved),
        [first, second, rest @ ..] => (first, second, rest),
    };

    // A second clause of no parameters is one no value can reach, and a clause written
    // twice by accident looks just so.
    if first.patterns.is_empty() {
        let repeated = |repeat: &parser::Match| {
            Error::ParameterlessClauseRepeated(name.clone(), repeat.span, first.span)
        };
        unresolved.extend(rest.iter().map(|repeat| repeated(repeat)));

        return Err(repeated(second));
    }

    // Every clause is read, so one clause's error does not hide the next's; the first is
    // the one returned.
    let mut read = Vec::new();
    let mut first_failure = None;
    for clause in clauses {
        match match_body(env, clause, unresolved) {
            Ok((patterns, body)) => read.push((clause.span, patterns, body)),
            Err(error) if first_failure.is_none() => first_failure = Some(error),
            Err(error) => unresolved.push(error),
        }
    }
    if let Some(error) = first_failure {
        return Err(error);
    }

    // A parameter is blamed on the pattern the first clause wrote in its place.
    let names: Vec<(Name, NodeSpan)> = first
        .patterns
        .iter()
        .enumerate()
        .map(|(position, written)| {
            (
                Name::new(format!("{CLAUSE_PARAMETER}{position}")),
                written.span,
            )
        })
        .collect();

    let parameters: Vec<Pattern> = names
        .iter()
        .map(|(name, at)| Pattern::new(*at, PatternKind::Variable(name.clone())))
        .collect();

    let span = span.merge(rest.last().unwrap_or(second).span);
    let scrutinee = pack(
        names
            .iter()
            .map(|(name, at)| Expression::new(*at, ExpressionKind::VarLocal(name.clone())))
            .collect(),
        &|| Expression::new(span, ExpressionKind::Unit),
        &|tuple| Expression::new(span, ExpressionKind::Tuple(tuple)),
    );

    let branches = read
        .into_iter()
        .map(|(clause, patterns, body)| CaseBranch {
            pattern: pack(
                patterns,
                &|| Pattern::new(clause, PatternKind::Unit),
                &|tuple| Pattern::new(clause, PatternKind::Tuple(tuple)),
            ),
            expression: body,
            span: clause,
            of_clause: true,
        })
        .collect();

    let body = Expression::new(span, ExpressionKind::Case(Box::new(scrutinee), branches));

    Ok((parameters, body))
}

/// `nodes` as the one node a `case` over a declaration's parameters matches, or has a
/// branch match: `unit()` for none, the node itself for one, a tuple of two or three,
/// and for more the first two with the packing of the rest as the third.
/// [`CaseBranch::clause_patterns`] is the inverse.
fn pack<T>(nodes: Vec<T>, unit: &dyn Fn() -> T, tuple: &dyn Fn(Tuple<T>) -> T) -> T {
    let mut nodes = nodes.into_iter();

    match (nodes.next(), nodes.next(), nodes.next()) {
        (None, ..) => unit(),
        (Some(only), None, _) => only,
        (Some(first), Some(second), None) => tuple(Tuple::two(first, second)),
        (Some(first), Some(second), Some(third)) => {
            let rest: Vec<T> = nodes.collect();
            let third = if rest.is_empty() {
                third
            } else {
                pack(std::iter::once(third).chain(rest).collect(), unit, tuple)
            };
            tuple(Tuple::three(first, second, third))
        }
    }
}

/// The parameters and the body of one binding, its parameters in scope in its body, or
/// the first error that kept them from canonicalizing. Every name they could not resolve
/// is a hole, with its error pushed onto `unresolved`.
///
/// Every parameter is canonicalized, so the error of one does not hide the error of
/// another: the first is returned and each later one is pushed onto `unresolved`. A name
/// that two parameters bind is still reported when a third failed, but only among the
/// parameters that canonicalized: a parameter that failed has no pattern to read its
/// binders from, so a name it binds is not counted.
fn match_body(
    env: &dyn Environment,
    binding: &parser::Match,
    unresolved: &mut Vec<Error>,
) -> Result<(Vec<Pattern>, Expression), Error> {
    let mut scoped = env.new_scope();

    let mut patterns: Vec<Pattern> = Vec::new();
    let mut first_failure = None;
    for p in &binding.patterns {
        match Pattern::from_parser(p, env, unresolved) {
            Ok(pattern) => patterns.push(pattern),
            Err(error) if first_failure.is_none() => first_failure = Some(error),
            Err(error) => unresolved.push(error),
        }
    }

    // The parameters are one binding position between them, so a name two of them bind is
    // one error, found here rather than in the loop below, which sees one pattern at a time.
    unresolved.extend(repeated_binders(&patterns));
    if let Some(error) = first_failure {
        return Err(error);
    }
    for p in &patterns {
        scoped.expose_pattern(p);
    }

    // Maybe create a case_branch function and make it common with Expression::Case ?
    // Or maybe not at the case_branch level, as here we can have multiple patterns
    // whereas cases cannot.
    // eg. a: Int -> Int -> Int  ==>  a b c = b + c
    let body = Expression::from_parser(&binding.body, &scoped, unresolved)?;

    Ok((patterns, body))
}

/// One binding written inside a class or an instance body, canonicalized as an ordinary
/// value with no annotation.
fn binding_value(
    env: &RootEnvironment,
    binding: &parser::FunBinding,
    unresolved: &mut Vec<Error>,
) -> Result<Value, Error> {
    let (patterns, body) = match_body(env, &binding.pattern, unresolved)?;

    Ok(Value::Value {
        name: binding.name.clone(),
        patterns,
        body,
        spans: binding.span.into(),
    })
}

/// Every class member whose name another value of the module already has: a top-level
/// declaration, one a chunk that failed to parse names, or a member of an earlier class.
/// `members` is every member of every class the module writes, with its class and its
/// signature's span, in source order.
fn member_clashes(
    members: &[(&Name, &Name, NodeSpan)],
    functions: &[parser::Function],
    unparsed: &HashMap<Name, Vec<NodeSpan>>,
) -> Vec<Error> {
    let mut errors = Vec::new();

    for (index, (member, class, span)) in members.iter().enumerate() {
        let value = functions
            .iter()
            .find(|f| &f.name == *member)
            .map(|f| f.spans.first())
            .or_else(|| {
                unparsed
                    .get(*member)
                    .and_then(|chunks| chunks.first().copied())
            });

        if let Some(other) = value {
            errors.push(Error::MemberNameTaken(
                (*member).clone(),
                (*class).clone(),
                None,
                *span,
                other,
            ));
            continue;
        }

        // A member repeated inside one class is that class's own error.
        if let Some((_, other_class, other)) = members[..index]
            .iter()
            .find(|(earlier, earlier_class, _)| earlier == member && earlier_class != class)
        {
            errors.push(Error::MemberNameTaken(
                (*member).clone(),
                (*class).clone(),
                Some((*other_class).clone()),
                *span,
                *other,
            ));
        }
    }

    errors
}

/// The one error `errors` holds, or the group of them: a group of one would only be a
/// wrapper for a caller matching on the error it holds to see through.
fn one_or_many(mut errors: Vec<Error>) -> Error {
    if errors.len() == 1 {
        errors.remove(0)
    } else {
        Error::Many(errors)
    }
}

/// Canonicalize every `type` declaration of a module, keeping each one that canonicalized
/// beside the errors of those that did not.
fn do_types(
    env: &dyn Environment,
    types: &[parser::UnionType],
    first_of_each: &HashMap<&Name, NodeSpan>,
) -> (HashMap<Name, UnionType>, Vec<Error>) {
    let iter = types.iter().map(|tpe| {
        let tpe_name = tpe.name.clone();

        // The first declaration of a name is the one the module keeps: the second would
        // otherwise replace it in the map this returns, taking its constructors with it.
        if let Some(first) = first_of_each.get(&tpe_name)
            && !aliases::is_first(first_of_each, &tpe_name, tpe.span)
        {
            return Err(Error::TypeDeclaredTwice(tpe_name, tpe.span, *first));
        }

        // The declaration is this module's, so this is where its variants learn
        // which module the type they build belongs to (`AST-4`).
        let qualified_tpe_name = env.module_name().qualify_name(&tpe_name);
        let variables = tpe.type_arguments.clone();

        trace!("do_types(in:{:?})", tpe);

        // An opaque scalar's declaration writes only its own name and contributes
        // no constructor (`LANG-59`, `DEC-15` decision 2): nothing in the language
        // builds or inspects an `Int`, a `Float`, a `Char` or a `String`, so the
        // only body worth accepting is the one that says so. This runs on the
        // *qualified* name, the same way `scalars::Scalar::declares` always does —
        // a module other than the one a scalar is declared in shares its spelling
        // and nothing else (`BUG-26`), so its own `type Int = …` reaches the
        // ordinary path below untouched.
        if let Some(scalar) = scalars::opaque_scalar_of(&qualified_tpe_name) {
            let is_self_naming = matches!(
                tpe.variants.as_slice(),
                [variant] if matches!(
                    &variant.kind,
                    parser::TypeKind::Unqualified(name, args) if *name == tpe_name && args.is_empty()
                )
            );

            if !is_self_naming {
                return Err(Error::InvalidScalarDeclaration(
                    scalar.qual_name(),
                    tpe.span,
                ));
            }

            return Ok((
                tpe_name,
                UnionType {
                    variables,
                    variants: Vec::new(),
                    span: tpe.span,
                },
            ));
        }

        // A variant is a constructor name and its arguments, which the parser spells
        // `TypeKind::Unqualified`. It is the grammar's general `Type` production that
        // parses a variant list, though, so the five other kinds arrive here too —
        // and each is a declaration the user wrote that has no meaning, not a variant
        // this pass may leave out. Skipping one deletes a constructor from the
        // declaration and reports nothing, which was `BUG-18`.
        //
        // Every variant is checked, so each bad one is reported: `type T = c | (Int,
        // Int)` names both `c` and the tuple, and a variant using several unbound type
        // variables reports each. The enclosing `collect_partial` reports the next
        // `type` declaration independently.
        let variants: Vec<TypeConstructor> = collect_accumulate(tpe.variants.iter().map(|t| match &t.kind {
            // TODO It might actually make more sense to put Type::from_parser_type
            // on `Environment`.
            parser::TypeKind::Unqualified(name, vars) => {
                // A declaration's parameters are the binders of its variants' type
                // variables, and a variant may use those and no others. The variables
                // are read off the type as parsed, through every shape that can hold
                // one (`written_variables`), so this needs no canonical type and runs
                // beside the arguments' own resolution: a variant with a type that
                // does not resolve and a variable that is unbound reports both.
                let mut unbound = Vec::new();
                for variable in vars.iter().flat_map(classes::written_variables) {
                    if !variables.contains(variable) && !unbound.contains(&variable) {
                        unbound.push(variable);
                    }
                }

                let type_parameters = vars
                    .iter()
                    .map(|t| Type::from_parser_type(env, t))
                    .collect::<Result<Vec<_>, Error>>();

                // Each variant contributes a flat list, so the declaration's errors
                // are one group however many variables are unbound.
                let (type_parameters, mut errors) = match type_parameters {
                    Ok(type_parameters) => (type_parameters, Vec::new()),
                    Err(error) => (Vec::new(), vec![error]),
                };
                errors.extend(unbound.into_iter().map(|variable| {
                    Error::VariantVariableUnbound(variable.clone(), tpe_name.clone(), t.span)
                }));

                if errors.is_empty() {
                    Ok(TypeConstructor {
                        name: name.clone(),
                        type_parameters,
                        tpe: qualified_tpe_name.clone(),
                    })
                } else {
                    Err(errors)
                }
            }
            parser::TypeKind::Variable(name) => Err(vec![Error::InvalidVariant(
                InvalidVariantKind::LowercaseName(name.clone()),
                t.span,
            )]),
            parser::TypeKind::Tuple(_) => {
                Err(vec![Error::InvalidVariant(InvalidVariantKind::Tuple, t.span)])
            }
            parser::TypeKind::Unit => {
                Err(vec![Error::InvalidVariant(InvalidVariantKind::Unit, t.span)])
            }
            parser::TypeKind::Arrow(_, _) => {
                Err(vec![Error::InvalidVariant(InvalidVariantKind::Arrow, t.span)])
            }
            parser::TypeKind::Record(_) => {
                Err(vec![Error::InvalidVariant(InvalidVariantKind::Record, t.span)])
            }
        }))
        .map_err(|groups: Vec<Vec<Error>>| one_or_many(groups.into_iter().flatten().collect()))?;

        Ok((
            tpe_name,
            UnionType {
                variables,
                variants,
                span: tpe.span,
            },
        ))
    });

    collect_partial(iter)
}

/// Canonicalize every `infix` declaration of a module, registering each one that names a
/// function this module declares, or a member of one of its classes, `members`, whose
/// declared type takes two arguments or more. A function `unparsed` names is declared,
/// though nothing of it parsed. Beside them come the errors of the declarations that are
/// not registered, and then those of the registered ones whose function has no
/// annotation.
///
/// An unannotated function's operator is registered, since the operator works with the
/// type inferred for it. An operator over a function of fewer than two arguments is not,
/// so its uses are not reported a second time. A function the `exposing` header reaches is
/// left to `do_exports`, which reports the missing annotation itself.
fn do_infixes(
    source: &parser::Module,
    env: &mut RootEnvironment,
    members: &[(&Name, &Name, NodeSpan)],
    unparsed: &HashMap<Name, Vec<NodeSpan>>,
) -> (HashMap<Name, Infix>, Vec<Error>, Vec<Error>) {
    // Each operator's first declaration, so a second one can say where the first was.
    let mut declared: HashMap<Name, NodeSpan> = HashMap::new();
    let mut unannotated = Vec::new();

    let iter = source.infixes.iter().map(|infix| {
        let op_name = infix.operator.clone();
        let function_name = infix.function_name.clone();

        // The first declaration of an operator is the one the module keeps: the second
        // would otherwise replace it in the environment and in the map this returns. It is
        // recorded whether or not its function exists, so a repeat is reported either way.
        if let Some(first) = declared.get(&op_name) {
            return Err(Error::InfixDeclaredTwice(op_name, infix.span, *first));
        }
        declared.insert(op_name.clone(), infix.span);

        // A member's type is its class's signature, whatever else is declared under
        // its name.
        let member = members.iter().any(|(name, _, _)| **name == function_name);
        let function = source.functions.iter().find(|f| f.name == function_name);

        if !member && function.is_none() && !unparsed.contains_key(&function_name) {
            return Err(Error::InfixReferenceInvalidValue(
                op_name,
                function_name,
                infix.span,
            ));
        }

        let annotation = if member {
            member_signature(&source.classes, &function_name)
                .map(|signature| (&signature.tpe, signature.span))
        } else {
            function.and_then(|f| f.tpe.as_ref().map(|tpe| (tpe, f.annotation_span)))
        };

        match annotation {
            Some((tpe, annotation_span)) => {
                if let Some(arguments) = argument_count(env, tpe)
                    && arguments < 2
                {
                    return Err(Error::InfixFunctionNotBinary(
                        op_name,
                        function_name,
                        arguments,
                        infix.span,
                        annotation_span,
                    ));
                }
            }
            // The annotation of a function a failed chunk names may be that chunk.
            None => {
                if let Some(function) = function
                    && !unparsed.contains_key(&function_name)
                    && !exposing_reaches(&source.exposing, &op_name, &function_name)
                {
                    unannotated.push(Error::InfixFunctionNotAnnotated(
                        op_name.clone(),
                        function_name.clone(),
                        infix.span,
                        function.spans.first(),
                    ));
                }
            }
        }

        let infix = Infix {
            associativity: infix.associativity,
            precedence: infix.precedence,
            function_name,
            span: infix.span,
        };

        env.insert_local_infix(op_name.clone(), infix.clone());

        Ok((op_name, infix))
    });

    let (infixes, errors) = collect_partial(iter);
    (infixes, errors, unannotated)
}

/// The signature the first class of `classes` to declare the member `name` gives it.
fn member_signature<'a>(
    classes: &'a [parser::ClassDecl],
    name: &Name,
) -> Option<&'a parser::FunType> {
    classes
        .iter()
        .flat_map(|class| class.members.iter())
        .find_map(|member| match member {
            parser::ClassMember::Signature(signature) if signature.name == *name => Some(signature),
            _ => None,
        })
}

/// How many arguments the type `tpe` takes: the arrows written, and the ones a type alias
/// after the last of them names. `None` when that last type does not resolve, so the count is
/// not known; the annotation that holds it is what reports why.
fn argument_count(env: &dyn Environment, tpe: &parser::Type) -> Option<usize> {
    let mut tpe = tpe;
    let mut count = 0;
    while let parser::TypeKind::Arrow(_, result) = &tpe.kind {
        count += 1;
        tpe = result;
    }
    Type::from_parser_type(env, tpe)
        .ok()
        .map(|result| count + result.arrow_count())
}

/// Whether the module header exposes `function`, by its own name or through `operator`.
fn exposing_reaches(exposing: &parser::Exposing, operator: &Name, function: &Name) -> bool {
    match exposing {
        parser::Exposing::Open => true,
        parser::Exposing::Explicit(entries) => entries.iter().any(|entry| match &entry.kind {
            parser::ExposedKind::Lower(name) => name == function,
            parser::ExposedKind::Operator(name) => name == operator,
            parser::ExposedKind::Upper(..) => false,
        }),
    }
}

// The `Lower`, `Upper` and `Operator` arms below check that the name they name is one this
// module declares: such a name in a module's own `exposing (...)` header that nothing
// declares, or that only an import brought into scope, is `Error::ExportNotFound`
// (`docs/spec/modules.md#everything-exposed-must-be-declared-here`). `Upper`'s two arms
// differ only in which `ExportType` they report on success: `Privacy` governs whether the
// type's constructors are exposed, not whether the type itself exists, so both check
// existence the same way.
//
// What tells a declaration from an import differs by kind, each by what the environment
// already records. A value is `ValueType::Local`/`TopLevel` when this module declares it
// and `Foreign`/`Foreigns` when an import brought it in. A type and a class carry the
// qualified name of their declaration, and `declaring_module` of it is this module only
// for a declaration of its own (`declares_type`, `classes::declaring_module`). An operator's
// entry records how its backing function was resolved, and that is `InfixFunction::Local`
// only for an `infix` this module declares (`declared_infix`).
//
// An exposed operator publishes its backing function's type (`Interface::infix_functions`),
// so the `Operator` arm holds that function to the annotation rule the `Lower` arm holds
// an exposed value to, through the same `unannotated_declaration`: the error names the
// function and underlines the operator in the `exposing` list. `exposing (..)` reaches that
// function through `values`, which the `Open` arm below already checks.
//
// A declaration and an unqualified import of one name do not reach this check as two
// candidates: the declaration replaces the import's entry in `env` before any export is
// read, so such a name counts as declared here. That collision is an error of its own
// (`docs/spec/name-resolution.md#a-top-level-name-comes-from-exactly-one-place`), not
// something this function decides.
//
// `values` is this module's own declarations (from `do_values`/the facade iterator above),
// separate from `env`: `env.find_value` also answers `Some` for a name resolved through an
// import. A name reaches `Lower`'s annotation check only once the arm has established it is
// `TopLevel`/`Local`, so that check never has to consider an imported name.
//
// `unannotated_broken` is the declarations of this module that were written with no
// annotation and are in `Module::broken` — absent from `values`, so without it an exposed
// one would be accepted here and then be missing from the interface with nothing in this
// module to say why. Each is reported exactly as an unannotated `Value::Value` is.
//
// What comes back is the exports that resolved beside the errors of those that did not:
// for an explicit list, every entry that did not error, so a bad entry costs the module
// that entry alone; for `exposing (..)`, everything, beside an error per unannotated
// declaration.
//
// `member_classes` is each member of this module's own classes, to its class. A member is
// exposed with its class, and an entry naming one alone is an error.
fn do_exports(
    source_exposing: &parser::Exposing,
    env: &RootEnvironment,
    values: &HashMap<Name, Value>,
    unannotated_broken: &HashMap<Name, NodeSpan>,
    member_classes: &HashMap<&Name, &Name>,
) -> (Exports, Vec<Error>) {
    match source_exposing {
        // `exposing (..)` exposes every top-level declaration this module
        // makes, so `SPEC-5` applies to every one of them, not just those
        // named individually — and there is no per-name span in this header
        // to blame (`parser::Exposing::Open` carries none), so
        // `ExportedValueNotAnnotated`'s first span is `NodeSpan::none()` and
        // the declaration itself is what a diagnostic points at.
        parser::Exposing::Open => {
            let checked = values.values().map(|value| match value {
                Value::TypedValue { .. } => Ok(()),
                value @ Value::Value { name, .. } => Err(Error::ExportedValueNotAnnotated(
                    name.clone(),
                    NodeSpan::none(),
                    value.span(),
                )),
            });

            let ((), mut errors) = collect_partial(checked);
            errors.extend(unannotated_broken.iter().map(|(name, span)| {
                Error::ExportedValueNotAnnotated(name.clone(), NodeSpan::none(), *span)
            }));

            (Exports::Everything, errors)
        }
        parser::Exposing::Explicit(exposed) => {
            let specifics = exposed.iter().map(|exposed| match &exposed.kind {
                parser::ExposedKind::Lower(name) => {
                    if let Some(class) = member_classes.get(name) {
                        return Err(Error::MemberExposedAlone(
                            name.clone(),
                            (*class).clone(),
                            exposed.span,
                        ));
                    }

                    // Only a declaration of this module is exposed by it: a name an
                    // `import ... exposing (...)` brought in is `Foreign`/`Foreigns`,
                    // and is as much `ExportNotFound` as one nothing declares.
                    if !matches!(
                        env.find_value(name),
                        Some(ValueType::Local | ValueType::TopLevel)
                    ) {
                        return Err(Error::ExportNotFound(
                            name.clone(),
                            ExportType::Value,
                            imported_value_modules(env, name),
                            exposed.span,
                        ));
                    }

                    match unannotated_declaration(name, values, unannotated_broken) {
                        Some(span) => Err(Error::ExportedValueNotAnnotated(
                            name.clone(),
                            exposed.span,
                            span,
                        )),
                        None => Ok((name.clone(), ExportType::Value)),
                    }
                }
                // Privacy governs whether the type's constructors are exposed,
                // not whether the type itself exists — both arms check
                // existence the same way, and only the `ExportType` they
                // report on success differs.
                parser::ExposedKind::Upper(name, parser::Privacy::Public) => {
                    if declares_type(env, name) {
                        if declares_alias(env, name) {
                            Err(Error::AliasExposedWithConstructors(
                                name.clone(),
                                exposed.span,
                            ))
                        } else {
                            Ok((name.clone(), ExportType::UnionPublic))
                        }
                    } else if env.find_class(name).is_some() {
                        Err(Error::ClassExposedWithConstructors(
                            name.clone(),
                            exposed.span,
                        ))
                    } else {
                        Err(Error::ExportNotFound(
                            name.clone(),
                            ExportType::UnionPublic,
                            imported_type_modules(env, name),
                            exposed.span,
                        ))
                    }
                }
                parser::ExposedKind::Upper(name, parser::Privacy::Private) => {
                    if declares_type(env, name) {
                        if declares_alias(env, name) {
                            Ok((name.clone(), ExportType::Alias))
                        } else {
                            Ok((name.clone(), ExportType::UnionPrivate))
                        }
                    } else if let Some(provided) = env.find_class(name) {
                        // A class an import brought into scope is one this module
                        // may not re-export
                        // (docs/spec/modules.md#everything-exposed-must-be-declared-here).
                        // When two imports expose it there is no one module to name.
                        match provided.single() {
                            Some(class)
                                if classes::declaring_module(class) == *env.module_name() =>
                            {
                                Ok((name.clone(), ExportType::Class))
                            }
                            _ => Err(Error::ExportNotFound(
                                name.clone(),
                                ExportType::Class,
                                match provided {
                                    Provided::One(class, (_, _, origin)) => {
                                        vec![(classes::declaring_module(class), *origin)]
                                    }
                                    Provided::Own(_) | Provided::Many(_) => Vec::new(),
                                },
                                exposed.span,
                            )),
                        }
                    } else {
                        Err(Error::ExportNotFound(
                            name.clone(),
                            ExportType::UnionPrivate,
                            imported_type_modules(env, name),
                            exposed.span,
                        ))
                    }
                }
                parser::ExposedKind::Operator(name) => {
                    let Some(entry) = declared_infix(env, name) else {
                        return Err(Error::ExportNotFound(
                            name.clone(),
                            ExportType::Infix,
                            imported_infix_modules(env, name),
                            exposed.span,
                        ));
                    };

                    // The interface carries the backing function's type beside the
                    // operator (`Interface::infix_functions`), so a function with no
                    // annotation is refused here as it is when named in the list.
                    let function = &entry.infix.function_name;
                    match unannotated_declaration(function, values, unannotated_broken) {
                        Some(span) => Err(Error::ExportedValueNotAnnotated(
                            function.clone(),
                            exposed.span,
                            span,
                        )),
                        None => Ok((name.clone(), ExportType::Infix)),
                    }
                }
            });

            let (specifics, errors) = collect_partial(specifics);

            (Exports::Specifics(specifics), errors)
        }
    }
}

/// Whether `name` is a type this module declares, as opposed to one an import brought
/// into scope under that spelling: the [`TypeArity`](environment::TypeArity) a lookup
/// finds records the declaration's qualified name, so it is this module's when the module
/// that name carries is this one. A spelling two imports expose is no declaration of this
/// module's.
fn declares_type(env: &RootEnvironment, name: &Name) -> bool {
    env.find_type(name)
        .and_then(Provided::single)
        .is_some_and(|declared| classes::declaring_module(&declared.name) == *env.module_name())
}

/// Whether the type `name` in scope is a type alias.
fn declares_alias(env: &RootEnvironment, name: &Name) -> bool {
    env.find_type(name)
        .and_then(Provided::single)
        .is_some_and(|declared| declared.alias.is_some())
}

/// The imports that took the value `name` in, for the note on the `ExportNotFound` that
/// refuses to expose it: one, or every candidate when two imports both brought it in
/// (`ERR-30`), and none when no import did.
///
/// The candidates are in the order of their module names, each module once: a module cannot
/// be imported twice, but one `exposing` list can name a value twice, and
/// `ValueType::Foreigns` then holds that module twice. The order it keeps them in is an
/// accident of how the second import's entry is added to the first's, so the note does not
/// follow it; it therefore differs from the order `AmbiguousVariables` lists the same
/// candidates in.
fn imported_value_modules(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, ImportOrigin)> {
    match env.find_value(name) {
        Some(ValueType::Foreign(module, _, _, origin)) => vec![(module.clone(), *origin)],
        Some(ValueType::Foreigns(candidates)) => {
            let mut imports: Vec<(ModuleName, ImportOrigin)> = candidates
                .iter()
                .map(|(module, _, origin)| (module.clone(), *origin))
                .collect();
            imports.sort_by(|a, b| a.0.name().as_str().cmp(b.0.name().as_str()));
            imports.dedup();
            imports
        }
        Some(ValueType::Local | ValueType::TopLevel) | None => Vec::new(),
    }
}

/// The module declaring the type `name` when that is not this module, which is then the
/// module an import took it from: a module exposes only what it declares, so an interface
/// never re-exports a type. Empty too when two imports expose it: only a value lists its
/// candidates.
fn imported_type_modules(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, ImportOrigin)> {
    match env.find_type(name) {
        Some(Provided::One(declared, (_, _, origin))) => {
            let module = classes::declaring_module(&declared.name);
            if module == *env.module_name() {
                Vec::new()
            } else {
                vec![(module, *origin)]
            }
        }
        _ => Vec::new(),
    }
}

/// The module an import took the operator `name` from, or none when no import brought
/// it in, and when two did, as for a type.
fn imported_infix_modules(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, ImportOrigin)> {
    match env.find_infix(name) {
        Some(Provided::One(entry, (_, _, origin))) => match &entry.function {
            InfixFunction::Imported(module, _) | InfixFunction::ImportedUntyped(module) => {
                vec![(module.clone(), *origin)]
            }
            InfixFunction::Local => Vec::new(),
        },
        _ => Vec::new(),
    }
}

/// The entry of `name` when it is an operator this module declares an `infix` for, as
/// opposed to one an import brought into scope: `insert_local_infix` is the one place that
/// writes [`InfixFunction::Local`], and an import's entry is `Imported` or
/// `ImportedUntyped`.
fn declared_infix<'a>(env: &'a RootEnvironment, name: &Name) -> Option<&'a InfixEntry> {
    env.find_infix(name)
        .and_then(Provided::single)
        .filter(|entry| matches!(entry.function, InfixFunction::Local))
}

/// Every value with no annotation that a derivation of an exposed class names, once each,
/// blamed at the first place a derivation names it. An importer that derives the class
/// computes with the value, so it needs a type that was written
/// ([`DEC-33`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-33.md#2--a-value-it-names-is-annotated-when-the-class-is-exposed)).
///
/// A value the header names, and the function of an `infix` declaration, are left out:
/// [`do_exports`] and [`do_infixes`] report those. The header is read rather than
/// `exports`, which lacks an entry `do_exports` rejected. `exposing (..)` names every
/// value, so it leaves nothing here.
fn unannotated_derivation_values(
    exposing: &parser::Exposing,
    exports: &Exports,
    classes: &HashMap<Name, Class>,
    infixes: &HashMap<Name, Infix>,
    values: &HashMap<Name, Value>,
    unannotated_broken: &HashMap<Name, NodeSpan>,
) -> Vec<Error> {
    let parser::Exposing::Explicit(entries) = exposing else {
        return Vec::new();
    };
    let exposed_by_name = |value: &Name| {
        entries
            .iter()
            .any(|entry| matches!(&entry.kind, parser::ExposedKind::Lower(name) if name == value))
    };

    let mut named: Vec<(Name, NodeSpan, &Name)> = classes
        .iter()
        .filter(|(class, _)| exports.exposes(class, &ExportType::Class))
        .flat_map(|(class_name, class)| {
            derivation::named_values(&class.signature)
                .into_iter()
                .map(move |(value, span)| (value, span, class_name))
        })
        .collect();
    // `classes` is a `HashMap`: source order makes the first mention the one blamed.
    named.sort_by_key(|(_, span, _)| span.span().map(|span| span.start.0));

    let mut seen = HashSet::new();
    named
        .into_iter()
        .filter(|(value, _, _)| !exposed_by_name(value))
        .filter(|(value, _, _)| !infixes.values().any(|i| &i.function_name == value))
        .filter_map(|(value, named_at, class)| {
            let declared_at = unannotated_declaration(&value, values, unannotated_broken)?;
            seen.insert(value.clone()).then(|| {
                Error::DerivationValueNotAnnotated(value, class.clone(), named_at, declared_at)
            })
        })
        .collect()
}

/// Where this module declared `name` with no type annotation, if it did: a sound
/// `Value::Value`, or a broken declaration written without one (`unannotated_broken`).
/// `None` for an annotated declaration and for a name that is not among `values` at all
/// (one whose annotation was rejected, say), whose own error is already reported.
fn unannotated_declaration(
    name: &Name,
    values: &HashMap<Name, Value>,
    unannotated_broken: &HashMap<Name, NodeSpan>,
) -> Option<NodeSpan> {
    if let Some(span) = unannotated_broken.get(name) {
        return Some(*span);
    }
    match values.get(name) {
        Some(value @ Value::Value { .. }) => Some(value.span()),
        Some(Value::TypedValue { .. }) | None => None,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn not_found() -> Error {
        Error::TypeNotFound("T".into(), NodeSpan::none(), None)
    }

    fn no_bindings() -> Error {
        Error::NoBindings(NodeSpan::none())
    }

    /// A group is flattened before the filter reads it, so a member that is not a
    /// restatement survives its group, and a group holding only restatements leaves
    /// nothing behind. With the flag unset the list comes back as it went in, groups
    /// included.
    ///
    /// Mutation-checked by pushing a group through without flattening it: the group is
    /// kept whole and the first assertion goes red.
    #[test]
    fn without_restated_flattens_groups_and_keeps_what_is_not_a_missing_name() {
        let errors = vec![
            Error::Many(vec![
                Error::Many(vec![not_found(), no_bindings()]),
                not_found(),
            ]),
            Error::Many(vec![not_found()]),
        ];

        let kept = without_restated(errors, true);
        assert!(
            matches!(kept.as_slice(), [Error::NoBindings(_)]),
            "got {:?}",
            kept
        );

        let untouched = without_restated(vec![Error::Many(vec![not_found()])], false);
        assert!(
            matches!(untouched.as_slice(), [Error::Many(members)] if members.len() == 1),
            "got {:?}",
            untouched
        );
    }

    /// A function read from source has a position for each clause, and one with fewer is
    /// judged only as far as its positions go, never by indexing past them: the clause with no
    /// place is not blamed, and the ones that have one still are.
    ///
    /// Mutation-checked: replacing the `!=` in `clauses_apart`'s filter with `==` blames no
    /// clause, and the first assertion goes red.
    #[test]
    fn a_function_with_fewer_positions_than_clauses_is_judged_as_far_as_they_go() {
        let source = indoc::indoc! {r#"
            module Test exposing (..)
            type Flag = On | Off

            invert On =
              Off

            other =
              On

            invert Off =
              On

            invert x =
              x
        "#};
        let module = parser::parse(&codespan_reporting::files::SimpleFile::new(
            "Test.zel".to_owned(),
            source.to_owned(),
        ))
        .expect("should parse");
        let mut invert = module
            .functions
            .into_iter()
            .find(|f| f.name.as_str() == "invert")
            .expect("`invert` is declared");

        assert_eq!(invert.positions.bindings.len(), invert.bindings.len());
        assert_eq!(clauses_apart(&invert).len(), 1);

        invert.positions.bindings.truncate(2);
        assert_eq!(clauses_apart(&invert).len(), 1);

        invert.positions.bindings.truncate(1);
        assert!(clauses_apart(&invert).is_empty());

        invert.positions = parser::Positions::default();
        assert!(clauses_apart(&invert).is_empty());
    }
}
