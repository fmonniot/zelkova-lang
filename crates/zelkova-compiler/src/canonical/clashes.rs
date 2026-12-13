//! A module's own declarations against the names its imports bring in unqualified.
//!
//! [*A top-level name comes from exactly one
//! place*](../../../docs/spec/name-resolution.md#a-top-level-name-comes-from-exactly-one-place)
//! makes the two one scope: a module that declares `label` and also imports `label`
//! unqualified is rejected, and neither shadows the other. [`import_clashes`] is that check.
//!
//! # When it runs
//!
//! Once, in `canonicalize_recovering`, directly after the imports have built the scope and
//! before the module registers a single name of its own: the scope then holds exactly what
//! the imports put there, so an entry under a declared name *is* a collision, and nothing
//! has yet replaced it. Every top-level name is checked in this one pass, which is what
//! reports a clash on a name nothing in the module uses — a declaration's body is not read.
//!
//! The registration that follows still lets the declaration take the name, as it always
//! did, so a use of it resolves to the module's own declaration and the clash is the only
//! thing reported about it.
//!
//! # What is looked at
//!
//! Only names an `import` line the module *wrote* brings in. A declaration may replace a
//! name the [default imports](../../../docs/spec/modules.md#the-default-imports) supply: a
//! module declaring its own `Int` or `Bool` declares an ordinary type that shares the name
//! ([*Scalar types*](../../../docs/spec/types.md#scalar-types)), which is also why a
//! `zelkova-core` module can declare the scalar it is given without an import.
//!
//! Values and types, which is what the scope's two tables hold under an unqualified
//! spelling an import can reach: a function's name, a class member's name (a member is a
//! top-level value), and a `type` declaration's name. Constructors, operators and classes
//! are tables of their own and are not read here.
//!
//! A name an import brings in under a qualifier (`Widget.label`) is never in conflict,
//! since no declaration has a dot in its name. What the scope holds unqualified for a
//! `zelkova-core` module's five scalar types is not an import, and a core module declaring
//! one of them — `Basics` declaring `Int` — is not a clash.
//!
//! # Where the import is
//!
//! The scope does not remember which `import` line a name came through, so each clash finds
//! it again: [`ImportedName::via`] is the `exposing` entry that names the value or type
//! when the line wrote one, and the line itself when it wrote `exposing (..)` (there is no
//! entry to point at, [`ImportedVia::Line`]) or reached the name through an entry that is not
//! its own — a class member comes in with its class ([`ImportedVia::Class`]), which the note
//! tells apart because its advice differs.

use super::environment::{Environment, RootEnvironment, ValueType};
use super::{ClashKind, Error, ImportedName, ImportedVia};
use crate::name::Name;
use crate::{Interface, ModuleName, SourceSpan};
use std::collections::{HashMap, HashSet};
use zelkova_syntax::parser;

/// One error for each value, class member or type this module declares that an import also
/// brings in unqualified, in the order the module declares them: values, then members,
/// then types. A name declared twice is reported once, against its first declaration.
pub(super) fn import_clashes(
    env: &RootEnvironment,
    interfaces: &HashMap<Name, Interface>,
    source: &parser::Module,
) -> Vec<Error> {
    let mut errors = Vec::new();
    let mut seen: HashSet<(ClashKind, &Name)> = HashSet::new();

    let values = source.functions.iter().map(|function| {
        // The annotation says more about the name than the whole declaration does, and a
        // function without one has only the merged span.
        let span = if function.annotation_span.span().is_some() {
            function.annotation_span
        } else {
            function.span
        };
        (&function.name, span)
    });
    let members = source.classes.iter().flat_map(super::classes::member_names);
    let declared = values
        .chain(members)
        .map(|(name, span)| (ClashKind::Value, name, span))
        .chain(
            source
                .types
                .iter()
                .map(|tpe| (ClashKind::Type, &tpe.name, tpe.span)),
        );

    for (kind, name, span) in declared {
        if !seen.insert((kind, name)) {
            continue;
        }
        let providers = match kind {
            ClashKind::Value => value_providers(env, name),
            ClashKind::Type => type_providers(env, interfaces, name),
        };
        if providers.is_empty() {
            continue;
        }
        // A module the file wrote no `import` for is supplied by the default import list,
        // which the declaration is allowed to replace: it has no entry or line to name,
        // and is left out.
        let imports: Vec<ImportedName> = providers
            .into_iter()
            .filter_map(|(module, declared)| {
                Some(ImportedName {
                    via: via(source, &module, kind, name)?,
                    module,
                    declared,
                })
            })
            .collect();
        if imports.is_empty() {
            continue;
        }
        errors.push(Error::DeclarationClashesWithImport {
            name: name.clone(),
            kind,
            declaration: span,
            imports,
        });
    }

    errors
}

/// The module each import that exposes the value `name` unqualified took it from, with
/// where that module declared it.
fn value_providers(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, Option<SourceSpan>)> {
    match env.find_value(name) {
        Some(ValueType::Foreign(module, declared, _, _)) => vec![(module.clone(), *declared)],
        Some(ValueType::Foreigns(candidates)) => candidates
            .iter()
            .map(|(module, declared, _)| (module.clone(), *declared))
            .collect(),
        Some(ValueType::Local | ValueType::TopLevel) | None => Vec::new(),
    }
}

/// The module the scope's unqualified type `name` was imported from, with where that module
/// declared it, or nothing when no import put it there.
///
/// The scope keeps one entry for a type name however many imports exposed it, so there is
/// at most one provider — the last to be processed, which is the one an unqualified use of
/// the name would have got. An entry that names this module's own declaration is the
/// scalar a `zelkova-core` module is given without writing an import, and is not a
/// provider.
fn type_providers(
    env: &RootEnvironment,
    interfaces: &HashMap<Name, Interface>,
    name: &Name,
) -> Vec<(ModuleName, Option<SourceSpan>)> {
    let Some(arity) = env.find_type(name) else {
        return Vec::new();
    };
    if arity.name == env.module_name().qualify_name(name) {
        return Vec::new();
    }
    let Some(interface) = interfaces.get(&arity.name.module_name()) else {
        return Vec::new();
    };
    // The provider is looked up by the declaration's own name, which is what the scope's
    // entry records whatever spelling reached it.
    let declared = interface
        .unions
        .get(&arity.name.unqualified_name())
        .and_then(|union| interface.source_span(union.span));
    vec![(interface.module_name.clone(), declared)]
}

/// How the module's text brought `name` in from `module`: the `exposing` entry naming it,
/// or the `import` line when it names no entry for it. `None` when the file wrote no line
/// for `module`, which is to say the default import list supplied it.
///
/// A module's imports are one line per module name, so the line is found by that name.
fn via(
    source: &parser::Module,
    module: &ModuleName,
    kind: ClashKind,
    name: &Name,
) -> Option<ImportedVia> {
    let line = source
        .imports
        .iter()
        .find(|import| import.name == *module.name())?;
    Some(match &line.exposing {
        parser::Exposing::Open => ImportedVia::Line(line.span),
        parser::Exposing::Explicit(entries) => {
            let entry = entries.iter().find(|entry| match (&entry.kind, kind) {
                (parser::ExposedKind::Lower(entry_name), ClashKind::Value) => entry_name == name,
                (parser::ExposedKind::Upper(entry_name, _), ClashKind::Type) => entry_name == name,
                _ => false,
            });
            match entry {
                Some(entry) => ImportedVia::Entry(entry.span),
                // Reached through something else the line wrote — a class's members come
                // with the class — so the line is the finest place there is.
                None => ImportedVia::Class(line.span),
            }
        }
    })
}
