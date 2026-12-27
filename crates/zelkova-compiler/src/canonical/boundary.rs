//! Which unions hold, somewhere in their constructors, a type that may not cross into a
//! companion.
//!
//! A facade's predicate for a union checks each constructor's arguments against the types
//! the declaration gives them ([Which types may cross the
//! boundary](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary)), so a
//! facade signature that names a union names everything its constructors hold, whether or
//! not the facade could name those constructors, or even import the module declaring the
//! next union down. [`uncrossable_unions`] answers for the unions of one module, and the
//! answers travel through every import, transitively, in
//! [`Interface::uncrossable_unions`](crate::Interface::uncrossable_unions): the module
//! that declares a union has every union it names in scope, and a facade that reaches the
//! union has only the verdict to look up.
//!
//! The verdict is a declaration's, with no argument applied to it. An argument the union is
//! applied to is written in the signature or in the constructor that names the union, and
//! is walked there, so what is left to ask of a declaration is what it holds under any
//! argument. That is also why a union that is recursive at an ever larger type
//! (`type Nest a = Nest (Nest (a, a))`) ends: each declaration is visited once.

use super::{Type, UnionType, is_task_declaration};
use crate::ModuleName;
use crate::name::{Name, QualName};
use std::collections::{HashMap, HashSet};

/// What one union's constructors hold that may not cross, as the innermost constructor
/// declaring it: for `type A = A B` and `type B = B (Int -> Int)`, both name `B`.
#[derive(Debug, Clone, PartialEq)]
pub struct Uncrossable {
    /// The constructor that holds a function type.
    pub function: Option<QualName>,
    /// The constructor that holds a `Task`.
    pub task: Option<QualName>,
}

/// A form of type that may not cross however deep it sits.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Form {
    Function,
    Task,
}

/// Where a type holds a [`Form`].
#[derive(Debug, PartialEq)]
pub(super) enum Held {
    /// In the type as it is written.
    Written,
    /// In the declaration of a union it names, under this constructor.
    By(QualName),
}

/// Every union among `types`, the ones `module` declares, that holds a function type or a
/// `Task` in a constructor, by its declaration's name. `imported` answers for the unions
/// `module` imported or reaches through an import.
///
/// `Task`'s own declaration holds a function and gets no entry: `Task` is recognised by
/// name wherever it is written, and says more than what it is made of.
pub(super) fn uncrossable_unions(
    module: &ModuleName,
    types: &HashMap<Name, UnionType>,
    imported: &HashMap<QualName, Uncrossable>,
) -> HashMap<QualName, Uncrossable> {
    let own: HashMap<QualName, &UnionType> = types
        .iter()
        .map(|(name, union)| (module.qualify_name(name), union))
        .collect();

    own.keys()
        .filter(|name| !is_task_declaration(name))
        .filter_map(|name| {
            let find = |form| holder(name, form, &own, imported, &mut HashSet::new());
            let found = Uncrossable {
                function: find(Form::Function),
                task: find(Form::Task),
            };
            (found.function.is_some() || found.task.is_some()).then(|| (name.clone(), found))
        })
        .collect()
}

/// The constructor under which the union `name` holds `form`, read off its declaration
/// when it is one of `own` and off `imported` otherwise. A union already in `seen` is
/// being read, or has been, and answers nothing.
fn holder(
    name: &QualName,
    form: Form,
    own: &HashMap<QualName, &UnionType>,
    imported: &HashMap<QualName, Uncrossable>,
    seen: &mut HashSet<QualName>,
) -> Option<QualName> {
    let Some(union) = own.get(name) else {
        return imported_holder(imported, name, form).cloned();
    };
    if !seen.insert(name.clone()) {
        return None;
    }

    union.variants.iter().find_map(|constructor| {
        constructor.type_parameters.iter().find_map(|argument| {
            match held(argument, form, &mut |union| {
                holder(union, form, own, imported, seen)
            })? {
                Held::Written => Some(name.sibling(&constructor.name)),
                Held::By(constructor) => Some(constructor),
            }
        })
    })
}

/// What `verdicts` says of the union `name` and `form`.
pub(super) fn imported_holder<'a>(
    verdicts: &'a HashMap<QualName, Uncrossable>,
    name: &QualName,
    form: Form,
) -> Option<&'a QualName> {
    let verdict = verdicts.get(name)?;
    match form {
        Form::Function => verdict.function.as_ref(),
        Form::Task => verdict.task.as_ref(),
    }
}

/// Where `tpe` holds `form`: as it is written, or under the constructor `declared` finds
/// for a union it names. `declared` is never asked about `Task`, which is a [`Form`] of its
/// own.
pub(super) fn held(
    tpe: &Type,
    form: Form,
    declared: &mut dyn FnMut(&QualName) -> Option<QualName>,
) -> Option<Held> {
    match tpe {
        Type::Arrow(_, _) if form == Form::Function => Some(Held::Written),
        Type::Arrow(param, rest) => {
            held(param, form, declared).or_else(|| held(rest, form, declared))
        }
        Type::Type(name, args) => {
            let is_task = is_task_declaration(name);
            if is_task && form == Form::Task {
                return Some(Held::Written);
            }
            args.iter()
                .find_map(|argument| held(argument, form, declared))
                .or_else(|| {
                    if is_task {
                        None
                    } else {
                        declared(name).map(Held::By)
                    }
                })
        }
        Type::Tuple(tuple) => tuple.iter().find_map(|tpe| held(tpe, form, declared)),
        Type::Record(fields) => fields.values().find_map(|tpe| held(tpe, form, declared)),
        Type::Variable(_) | Type::Unit => None,
    }
}
