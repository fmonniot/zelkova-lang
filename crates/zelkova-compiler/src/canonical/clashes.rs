//! A module's own declarations against the names its imports bring in unqualified.
//!
//! [*A top-level name comes from exactly one
//! place*](https://francois.monniot.eu/zelkova-lang/spec/name-resolution.html#a-top-level-name-comes-from-exactly-one-place)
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
//! name the [default imports](https://francois.monniot.eu/zelkova-lang/spec/modules.html#the-default-imports) supply: a
//! module declaring its own `Int` or `Bool` declares an ordinary type that shares the name
//! ([*Scalar types*](https://francois.monniot.eu/zelkova-lang/spec/types.html#scalar-types)), which is also why a
//! `zelkova-core` module can declare the scalar it is given without an import.
//!
//! Each of the scope's five tables of unqualified names an import can reach, against what
//! the module declares for it:
//!
//! - values: a function's name, and a class member's name (a member is a top-level value);
//! - types: the name of a `type` or `type alias` declaration;
//! - constructors: each variant of a `type` declaration;
//! - operators: an `infix` declaration's operator;
//! - classes: a `class` declaration's name.
//!
//! A class shares the types namespace, so a declared type is also checked against an imported
//! class and a declared class against an imported type, and either is reported under the
//! declaration's own kind.
//!
//! A type that collides only through one of its constructors is reported as a clash of that
//! constructor and not of the type: the type's own name is free, and the note advises on the
//! constructor. One that collides through both its name and a constructor is two errors.
//!
//! A name an import brings in under a qualifier (`Widget.label`) is never in conflict,
//! since no declaration has a dot in its name. What the scope holds unqualified for a
//! `zelkova-core` module's five scalar types is not an import, and a core module declaring
//! one of them — `Basics` declaring `Int` — is not a clash.
//!
//! # Where the import is
//!
//! The scope does not remember which `import` line a name came through, so each clash finds
//! it again: [`ImportedName::via`] is the `exposing` entry that names the value, type,
//! operator or class when the line wrote one, and the line itself when it wrote
//! `exposing (..)` (there is no entry to point at, [`ImportedVia::Line`]). A name the entry
//! that brings it in does not itself spell is reached through that entry, which the note
//! tells apart because its advice differs: a class member comes in with its class
//! ([`ImportedVia::Class`]), and a constructor with its type's `T(..)` entry
//! ([`ImportedVia::Constructors`]).
//!
//! The qualified spelling a note advises for the imported name starts with the qualifier the
//! line registers, [`ImportedName::qualifier`]: the line's alias when it wrote one, the
//! module's own name otherwise. The `import` the note names is the line as written, and keeps
//! the module's own name.

use super::environment::{Environment, Provided, RootEnvironment, ValueType};
use super::{ClashKind, Error, ImportedName, ImportedVia};
use crate::name::Name;
use crate::{ModuleName, SourceSpan};
use std::collections::HashSet;
use zelkova_syntax::parser;
use zelkova_syntax::position::NodeSpan;

/// One error for each value, class member, type, constructor, operator or class this module
/// declares that an import also brings in unqualified, in the order values, members, types,
/// constructors, operators, classes, and within each in the order the module declares them.
/// A name declared twice is reported once, against its first declaration.
pub(super) fn import_clashes(env: &RootEnvironment, source: &parser::Module) -> Vec<Error> {
    let mut errors = Vec::new();
    let mut seen: HashSet<(ClashKind, &Name)> = HashSet::new();

    let values = source.functions.iter().map(|function| {
        // The annotation says more about the name than the whole declaration does.
        let span = if function.annotation_span.span().is_some() {
            function.annotation_span
        } else {
            function.spans.first()
        };
        (&function.name, span)
    });
    let members = source.classes.iter().flat_map(super::classes::member_names);
    let constructors = source.types.iter().flat_map(|tpe| {
        // A variant that is not `Unqualified` is a declaration the type's own
        // canonicalization reports, and has no constructor to compare.
        tpe.variants
            .iter()
            .filter_map(|variant| match &variant.kind {
                parser::TypeKind::Unqualified(name, _) => Some((name, variant.span)),
                _ => None,
            })
    });
    let mut types: Vec<(&Name, NodeSpan)> = source
        .types
        .iter()
        .map(|tpe| (&tpe.name, tpe.span))
        .chain(source.aliases.iter().map(|alias| (&alias.name, alias.span)))
        .collect();
    types.sort_by_key(|(_, span)| span.span().map(|span| span.start.0));
    let classes = source
        .classes
        .iter()
        .filter_map(|class| Some((super::classes::class_name(class)?, class.span)));
    let declared = values
        .chain(members)
        .map(|(name, span)| (ClashKind::Value, name, span))
        .chain(
            types
                .into_iter()
                .map(|(name, span)| (ClashKind::Type, name, span)),
        )
        .chain(constructors.map(|(name, span)| (ClashKind::Constructor, name, span)))
        .chain(
            source
                .infixes
                .iter()
                .map(|infix| (ClashKind::Operator, &infix.operator, infix.span)),
        )
        .chain(classes.map(|(name, span)| (ClashKind::Class, name, span)));

    for (kind, name, span) in declared {
        if !seen.insert((kind, name)) {
            continue;
        }
        let providers = match kind {
            ClashKind::Value => value_providers(env, name),
            ClashKind::Type => [type_providers(env, name), class_providers(env, name)].concat(),
            ClashKind::Constructor => provided_by(env.find_type_constructor(name)),
            ClashKind::Operator => provided_by(env.find_infix(name)),
            ClashKind::Class => [class_providers(env, name), type_providers(env, name)].concat(),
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
                let (qualifier, via) = via(env, source, &module, kind, name)?;
                Some(ImportedName {
                    via,
                    qualifier,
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

/// The module each import that exposes the type `name` unqualified took it from, with where
/// that module declared it.
///
/// An entry that names this module's own declaration is the scalar a `zelkova-core` module
/// is given without writing an import, and is not a provider. One the scope holds as
/// ambiguous is every provider, as for a value.
fn type_providers(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, Option<SourceSpan>)> {
    match env.find_type(name) {
        Some(Provided::One(arity, _)) if arity.name == env.module_name().qualify_name(name) => {
            Vec::new()
        }
        Some(found @ (Provided::One(..) | Provided::Many(_))) => found
            .candidates()
            .into_iter()
            .map(|(module, declared, _)| (module, declared))
            .collect(),
        Some(Provided::Own(_)) | None => Vec::new(),
    }
}

/// The module each import that exposes the class `name` unqualified took it from. A class
/// shares the types namespace, so [`import_clashes`] reads this beside [`type_providers`] for
/// a declared type and for a declared class alike.
fn class_providers(env: &RootEnvironment, name: &Name) -> Vec<(ModuleName, Option<SourceSpan>)> {
    provided_by(env.find_class(name))
}

/// The module each import that exposes the entry of a table that holds [`Provided`] took it
/// from, with where that module declared it. A table that holds the module's own declaration
/// has none: [`import_clashes`] reads it before one is registered.
fn provided_by<T>(found: Option<&Provided<T>>) -> Vec<(ModuleName, Option<SourceSpan>)> {
    found
        .map(|found| {
            found
                .candidates()
                .into_iter()
                .map(|(module, declared, _)| (module, declared))
                .collect()
        })
        .unwrap_or_default()
}

/// How the module's text brought `name` in from `module`: the `exposing` entry naming it,
/// or the `import` line when it names no entry for it. `None` when the file wrote no line
/// for `module`, which is to say the default import list supplied it.
///
/// Alongside it comes the qualifier the line registers for the module, which is its alias
/// when it wrote one and the module's own name otherwise.
///
/// A module's imports are one line per module name, so the line is found by that name.
fn via(
    env: &RootEnvironment,
    source: &parser::Module,
    module: &ModuleName,
    kind: ClashKind,
    name: &Name,
) -> Option<(Name, ImportedVia)> {
    let line = source
        .imports
        .iter()
        .find(|import| import.name == *module.name())?;
    let qualifier = line.alias.clone().unwrap_or_else(|| line.name.clone());
    let via = match &line.exposing {
        parser::Exposing::Open => ImportedVia::Line(line.span),
        parser::Exposing::Explicit(entries) => {
            let entry = entries.iter().find(|entry| match (&entry.kind, kind) {
                (parser::ExposedKind::Lower(entry_name), ClashKind::Value) => entry_name == name,
                (parser::ExposedKind::Upper(entry_name, _), ClashKind::Type | ClashKind::Class) => {
                    entry_name == name
                }
                (parser::ExposedKind::Operator(entry_name), ClashKind::Operator) => {
                    entry_name == name
                }
                // A constructor is brought in by the `T(..)` entry of a type of that module
                // that has it, and by no entry that spells it.
                (
                    parser::ExposedKind::Upper(entry_name, parser::Privacy::Public),
                    ClashKind::Constructor,
                ) => env
                    .find_union(&module.qualify_name(entry_name))
                    .is_some_and(|union| {
                        union.variants.iter().any(|variant| variant.name == *name)
                    }),
                _ => false,
            });
            match (entry, kind) {
                (Some(entry), ClashKind::Constructor) => ImportedVia::Constructors(entry.span),
                (Some(entry), _) => ImportedVia::Entry(entry.span),
                // Reached through something else the line wrote — a class's members come
                // with the class — so the line is the finest place there is.
                (None, ClashKind::Value) => ImportedVia::Class(line.span),
                // Every other name an import reaches is spelled by an entry, so this is
                // not reached; the line is still the finest place there is.
                (None, _) => ImportedVia::Line(line.span),
            }
        }
    };
    Some((qualifier, via))
}
