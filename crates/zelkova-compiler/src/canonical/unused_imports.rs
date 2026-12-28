//! Which of a module's `import` lines, or of the names on one, nothing in the module uses.
//!
//! What a module uses is recorded by its [`RootEnvironment`] as names are looked up
//! ([`Uses`]), so a use is whatever canonicalization resolves: a value, a type, a
//! constructor, an operator or a class, written bare or qualified, anywhere in the
//! module, and a declaration the compiler reads without the source naming it, such as
//! the `List` a list literal builds. A name a local binding shadows is not a use of the
//! import.
//!
//! One `import` line gives at most one [`Warning`]. A line with nothing used is reported
//! whole; one with something used is reported for the entries of its `exposing` list that
//! are not. An entry is used under the bare spelling it brings in, or, for `Size(..)` and
//! a class, under that of any constructor or member that comes with it.
//!
//! # What is not reported
//!
//! - Anything in a module canonicalization reported an error in, or whose scope is
//!   incomplete: a name that did not resolve may be the use that is missing.
//! - A [default import](crate::default_imports) the file did not write. One it did write
//!   is an ordinary import, with one exception: writing the line replaces the default
//!   entry, so a line that brings in less than the entry does, or that gives an alias,
//!   takes names out of scope, and deleting it would put them back
//!   ([*The default imports*](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports)). Such a
//!   line is never reported whole. Nor is the entry the default itself has, the
//!   `Maybe(..)` of `import Maybe exposing (Maybe(..))`, reported on a line used some other
//!   way: without it the line would be such a narrower one.
//! - An `exposing (..)` none of whose names is used bare, on a line used some other way,
//!   and an alias nothing is written through on a line whose exposed names are used.
//! - A constructor or a class member that comes with a `Size(..)` or a class entry of
//!   which something else is used.
//!
//! # Instances
//!
//! A line whose module declares instances is reported like any other. An instance is in
//! scope wherever its class and its type are
//! ([*Declaring an instance*](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#declaring-an-instance)):
//! it is declared beside one of the two, and an interface carries every instance its
//! module's own imports brought it. So whatever brings the class and the type into the
//! module brings the instance too, and deleting an unused line takes none away that the
//! module could need.
//!
//! The scalar types are the exception, since a literal has one with no import behind it.
//! Every module but those of `zelkova-core` receives the import that carries a scalar's
//! instances, and in one of those an unused line is not reported whole when it carries an
//! instance declared beside a scalar and not beside its class.

use std::collections::HashMap;

use super::classes::{InstanceHead, declaring_module};
use super::environment::{Environment, RootEnvironment, Uses};
use super::{name_list, parser};
use crate::default_imports::{DEFAULT_IMPORTS, DefaultImport};
use crate::name::Name;
use crate::{Interface, PhaseError, SpanLabel, scalars};
use zelkova_syntax::position::NodeSpan;

/// Something canonicalization found worth telling the user that is no error: the module is
/// sound, and means what it would without it.
#[derive(Debug, Clone, PartialEq)]
pub enum Warning {
    /// Nothing in the module uses the import of this module, written there.
    UnusedImport(Name, NodeSpan),
    /// Nothing in the module uses these entries of the `exposing` list the import of
    /// `module` wrote, though the line itself is of use: each as written, with where.
    /// Never empty, and in source order.
    UnusedNames {
        module: Name,
        names: Vec<(Name, NodeSpan)>,
    },
}

impl PhaseError for Warning {
    fn message(&self) -> String {
        match self {
            Warning::UnusedImport(module, _) => {
                format!("the import of `{}` is never used", module)
            }
            Warning::UnusedNames { module, names } => format!(
                "{} {} imported from `{}` and never used",
                name_list(
                    &names
                        .iter()
                        .map(|(name, _)| name.clone())
                        .collect::<Vec<_>>()
                ),
                if names.len() == 1 { "is" } else { "are" },
                module
            ),
        }
    }

    fn notes(&self) -> Vec<String> {
        vec![match self {
            Warning::UnusedImport(..) => "delete the line".to_string(),
            Warning::UnusedNames { names, .. } => format!(
                "take {} out of the `exposing` list",
                if names.len() == 1 { "it" } else { "them" }
            ),
        }]
    }

    fn labels(&self) -> Vec<SpanLabel> {
        let label = |span: &NodeSpan, message: &str| {
            span.span().map(|span| SpanLabel {
                span,
                message: message.to_string(),
                primary: true,
                file: None,
            })
        };
        match self {
            Warning::UnusedImport(_, span) => label(span, "nothing in this module uses it")
                .into_iter()
                .collect(),
            Warning::UnusedNames { names, .. } => names
                .iter()
                .filter_map(|(_, span)| label(span, "never used"))
                .collect(),
        }
    }
}

/// The unused imports among `imports`, the lines a module wrote, in source order. `env` is
/// the module's scope once everything in the module has been resolved against it, with no
/// error; this module's documentation says what counts and what is left out.
pub(super) fn unused_imports(
    env: &RootEnvironment,
    interfaces: &HashMap<Name, Interface>,
    imports: &[parser::Import],
) -> Vec<Warning> {
    let uses = env.uses();

    imports
        .iter()
        .filter_map(|import| {
            let interface = interfaces.get(&import.name)?;
            let qualifier = import.alias.as_ref().unwrap_or(&import.name);
            let used_otherwise =
                uses.qualified_by(qualifier) || uses.modules.contains(&interface.module_name);

            let (nothing_exposed_used, unused) = match &import.exposing {
                parser::Exposing::Open => (!any_name_used(interface, &uses), Vec::new()),
                parser::Exposing::Explicit(entries) => {
                    let mut unused: Vec<&parser::Exposed> = entries
                        .iter()
                        .filter(|entry| !entry_used(&entry.kind, interface, &uses))
                        .collect();
                    let none_used = unused.len() == entries.len();
                    if let Some(default) = default_entry(env, import) {
                        unused.retain(|entry| !default.exposes_itself(&entry.kind));
                    }
                    (none_used, unused)
                }
            };

            if nothing_exposed_used && !used_otherwise && !matters_unused(env, import, interface) {
                Some(Warning::UnusedImport(import.name.clone(), import.span))
            } else if unused.is_empty() {
                None
            } else {
                Some(Warning::UnusedNames {
                    module: import.name.clone(),
                    names: unused
                        .into_iter()
                        .map(|entry| (written(&entry.kind), entry.span))
                        .collect(),
                })
            }
        })
        .collect()
}

/// The default import `import` replaces, if it does: a module of `zelkova-core` has none.
fn default_entry(env: &RootEnvironment, import: &parser::Import) -> Option<&'static DefaultImport> {
    if env.module_name().package().is_core() {
        return None;
    }
    DEFAULT_IMPORTS
        .iter()
        .find(|default| default.name() == import.name)
}

/// Whether deleting `import`, which nothing uses, could change what the module means: it
/// narrows a default import, or it carries an instance nothing else would. The module's
/// documentation has the reasons.
fn matters_unused(env: &RootEnvironment, import: &parser::Import, interface: &Interface) -> bool {
    if !env.module_name().package().is_core() {
        return default_entry(env, import).is_some_and(|default| default.is_narrowed_by(import));
    }

    interface.instances.iter().any(|published| {
        let signature = &published.signature;
        matches!(&signature.head, InstanceHead::Type(name, _) if scalars::scalar_of(name).is_some())
            && signature.module != declaring_module(&signature.class)
    })
}

/// Whether the module uses, under its bare spelling, anything `interface` exposes.
fn any_name_used(interface: &Interface, uses: &Uses) -> bool {
    interface
        .values
        .keys()
        .any(|name| uses.values.contains(name))
        || interface
            .infixes
            .keys()
            .any(|name| uses.operators.contains(name))
        || interface
            .aliases
            .keys()
            .any(|name| uses.types.contains(name))
        || interface
            .unions
            .keys()
            .any(|name| union_used(name, interface, uses))
        || interface
            .classes
            .keys()
            .any(|name| class_used(name, interface, uses))
}

/// Whether the module uses, under a bare spelling, anything the entry `kind` of an
/// `exposing` list brings in from `interface`.
fn entry_used(kind: &parser::ExposedKind, interface: &Interface, uses: &Uses) -> bool {
    match kind {
        parser::ExposedKind::Lower(name) => uses.values.contains(name),
        parser::ExposedKind::Operator(name) => uses.operators.contains(name),
        parser::ExposedKind::Upper(name, parser::Privacy::Private) => {
            uses.types.contains(name) || class_used(name, interface, uses)
        }
        parser::ExposedKind::Upper(name, parser::Privacy::Public) => {
            union_used(name, interface, uses)
        }
    }
}

/// Whether the module uses the union `name` of `interface` or one of the constructors the
/// interface exposes with it, bare.
fn union_used(name: &Name, interface: &Interface, uses: &Uses) -> bool {
    uses.types.contains(name)
        || interface.unions.get(name).is_some_and(|union| {
            union
                .variants
                .iter()
                .any(|variant| uses.constructors.contains(&variant.name))
        })
}

/// Whether the module uses the class `name` of `interface` or one of its members, bare.
fn class_used(name: &Name, interface: &Interface, uses: &Uses) -> bool {
    interface.classes.get(name).is_some_and(|class| {
        uses.classes.contains(name)
            || class
                .members
                .iter()
                .any(|member| uses.values.contains(&member.name))
    })
}

/// The entry `kind` as an `exposing` list writes it.
fn written(kind: &parser::ExposedKind) -> Name {
    match kind {
        parser::ExposedKind::Lower(name)
        | parser::ExposedKind::Upper(name, parser::Privacy::Private) => name.clone(),
        parser::ExposedKind::Upper(name, parser::Privacy::Public) => {
            Name::new(format!("{}(..)", name))
        }
        parser::ExposedKind::Operator(name) => Name::new(format!("({})", name)),
    }
}
