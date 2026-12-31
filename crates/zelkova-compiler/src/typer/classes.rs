//! Class obligations: what a use of a constrained name asks of its types, and how the
//! answer is found once unification has run.
//!
//! A use of a name whose type has a context — a class member, whose context is its class,
//! or a function whose annotation wrote one — instantiates that context at the types the
//! use gave the name's variables. Each constraint becomes an [`Obligation`]: a class, a
//! type and an [`Origin`] naming the use. An obligation is not an equation, and `unify`
//! cannot answer it on sight: `Comparable t7` waits on what `t7` turns out to be. So
//! obligations are collected beside the equations (`constraint::Constraints`), left alone
//! while [`unify`](super::unifier::unify) and `read_fields` run, and [`discharge`]d
//! against the final substitution, in the order they were collected.
//!
//! # How an obligation is answered
//!
//! With the substitution applied, its type is one of three things.
//!
//! - **A declared type, a tuple or `()`.** [The head
//!   rule](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-an-instance-is-declared-for) makes the
//!   instance a lookup by the class and the name at the front of the type, with at most
//!   one answer. None is [`ErrorKind::NoInstance`]. An instance with a context asks more:
//!   its constraints, instantiated at the type's arguments, are obligations in their
//!   turn, so `Eq (Maybe Colour)` asks for `Eq Colour`. Each is on a strictly smaller
//!   type, so the asking stops.
//! - **A function type.** No instance can be declared for one, so the same error.
//! - **A record type.** A record is no instance's head, so there is no lookup to make. A
//!   class that carries a derivation walks a record field by field
//!   ([`records.md`](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-and-derivation)): the obligation
//!   is one obligation of the same class for each field's type, in label order, and each is
//!   answered as any other is. A field whose type has no instance is [`ErrorKind::NoInstance`]
//!   naming the field. A class that carries none has no way to answer for a record, and
//!   that is [`ErrorKind::NoRecordInstance`]. Whether a class carries one is known of every
//!   class a module in reach declares, exposed or not. A record satisfies a class only if
//!   it satisfies its superclasses, so each superclass, however many classes away, has to
//!   carry a derivation too, and one that carries none is
//!   [`ErrorKind::NoRecordInstance`] naming it. The fields are asked the class alone: what
//!   satisfies a class at a type satisfies its superclasses there.
//! - **A variable.** It is answered if a *given* provides it, and otherwise it is left for
//!   the declaration to account for: see below.
//!
//! # What is given
//!
//! The context an annotation wrote — or an instance wrote, for the bindings of its body —
//! is given inside the declaration, and not proved. A given is on a rigid variable: the one
//! the annotation's variable was translated to, which `unify` does not solve to a type (see
//! [`TypeVariable`]). It answers an obligation on that same variable and on nothing else. A
//! superclass is implied by its subclass, transitively, so `Comparable a` provides `Eq a`.
//!
//! **A given cannot follow its variable to a type.** `min : Comparable a => a -> a -> a`
//! over a body that makes `a` an `Int` never reaches an obligation: `unify` refuses to solve
//! `a`, and the declaration is [`ErrorKind::RigidVariable`] before any obligation is read.
//! So an obligation still on a variable of the declaration's type is on a rigid one, and
//! the only thing that answers it is a given on it.
//!
//! # What a variable that nothing provides is
//!
//! An obligation still on a variable, with no given on it, is one of four errors, told
//! apart because the fix differs.
//!
//! - The variable is one a `let` binding's annotation has of its own, so no context can be
//!   written on it ([`ErrorKind::LetVariableConstrained`]).
//! - The variable is part of the declaration's type and the declaration has an annotation:
//!   the annotation is missing the constraint ([`ErrorKind::MissingConstraint`]). An
//!   instance's binding counts as annotated, by its member's signature at the head. A
//!   variable of that signature the head does not bind is the same error written as
//!   [`Written::MemberSignature`](super::Written::MemberSignature), because no context of
//!   the instance can be on a variable the head does not bind.
//! - The variable is part of the declaration's type and the declaration has none: it
//!   needs one, because a constraint is never inferred
//!   ([`ErrorKind::ConstraintNeedsAnnotation`]).
//! - The variable is not part of the declaration's type: nothing determines the type the
//!   class is needed at, and no annotation on this declaration can
//!   ([`ErrorKind::UndeterminedConstraint`]).
//!
//! The obligations are read in the order they were collected, and the error reported is
//! the one whose obligation came first. A variable is not reported the moment it is met:
//! the error for a declaration with no annotation says everything the declaration has to
//! state, which takes every obligation on a variable of its type, so those are collected
//! first. A missing instance ends the reading at once unless a variable was met before it.

use super::{
    ErrorKind, Origin, Reason, RecordField, Substitution, Type, TypeLiteral, TypeVariable,
    VariableNames, Written, free_variables_in_order,
};
use crate::canonical::{
    ClassSignature, HeadName, InstanceHead, InstanceSignature, Module as CanonicalModule,
};
use crate::ir::Predicate;
use crate::name::{Name, QualName};
use crate::{Interface, scalars};
use std::collections::HashMap;
use zelkova_syntax::position::NodeSpan;
use zelkova_syntax::tuple::Tuple;

/// A class required of a type, and the use that required it.
///
/// Kept in order, in a `Vec`, for the reason `Constraint` is: an unordered collection
/// would make which of several unsatisfiable obligations is reported vary between runs,
/// and a set would drop the provenance of the duplicates it collapsed.
#[derive(Debug, Clone)]
pub(super) struct Obligation {
    pub(super) class: QualName,
    pub(super) tpe: Type,
    pub(super) origin: Origin,
}

impl Obligation {
    pub(super) fn new(predicate: Predicate, reason: Reason, span: NodeSpan) -> Obligation {
        Obligation {
            class: predicate.class,
            tpe: predicate.tpe,
            origin: Origin::new(reason, span),
        }
    }
}

/// Every class and instance a module can see: its own, and the ones its imports bring.
///
/// A class is found by the name of its declaration, which is what a constraint and an
/// instance both carry; an instance by its class and the name at the front of its head,
/// which [identify an instance](crate::canonical::HeadName) exactly.
pub(super) struct ClassTable<'a> {
    classes: HashMap<QualName, &'a ClassSignature>,
    instances: HashMap<(QualName, HeadName), &'a InstanceSignature>,
    /// Every class the imports know to be derivable, with its direct superclasses, which
    /// says both of a class `classes` holds no signature for: a constrained function can
    /// name one its module does not expose, or one of a package this module's does not
    /// depend on. `None` for a table of no module.
    imported_derivable: Option<&'a HashMap<QualName, Vec<QualName>>>,
}

impl<'a> ClassTable<'a> {
    /// The classes of `module` and of each interface it was checked against, and every
    /// instance in scope in `module`: its own and the ones its imports brought.
    ///
    /// An interface carries the signature of each class its module exposes, of each
    /// unexposed class whose member an exposed class's derivations name
    /// ([`Interface::derivation_classes`]), of each class those derivations bring with them
    /// ([`Interface::derivation_imports`]), and of every superclass
    /// of a class it exposes ([`Interface::superclasses`]), so the superclasses of a class a
    /// constraint can name here are followed all the way up. A class is derivable when its
    /// signature says so, or when an import brought the news of it
    /// ([`Module::imported_derivable_classes`](CanonicalModule::imported_derivable_classes)).
    pub(super) fn of(
        module: &'a CanonicalModule,
        interfaces: &'a HashMap<Name, Interface>,
    ) -> ClassTable<'a> {
        let mut classes = HashMap::new();
        for interface in interfaces.values() {
            for (name, signature) in &interface.superclasses {
                classes.insert(name.clone(), signature);
            }
            for (name, signature) in interface
                .classes
                .iter()
                .chain(&interface.derivation_classes)
            {
                classes.insert(interface.module_name.qualify_name(name), signature);
            }
            for (name, signature) in &interface.derivation_imports.classes {
                classes.insert(name.clone(), signature);
            }
        }
        for (name, class) in &module.classes {
            classes.insert(module.name.qualify_name(name), &class.signature);
        }

        // The module's own instances go in last, so that were one reachable by both
        // routes, the declaration in front of the typer is the one that answers.
        let mut instances = HashMap::new();
        let published = module
            .imported_instances
            .iter()
            .map(|published| &published.signature);
        let own = module.instances.iter().map(|instance| &instance.signature);
        for signature in published.chain(own) {
            instances.insert((signature.class.clone(), signature.head.name()), signature);
        }

        ClassTable {
            classes,
            instances,
            imported_derivable: Some(&module.imported_derivable_classes),
        }
    }

    /// A table that knows no class and no instance, for a caller with nothing to discharge
    /// against.
    pub(super) fn empty() -> ClassTable<'a> {
        ClassTable {
            classes: HashMap::new(),
            instances: HashMap::new(),
            imported_derivable: None,
        }
    }

    /// The signature of `class`, when it is this module's own, or a module in reach exposes
    /// it, publishes it for a derivation that names one of its members, or publishes it as
    /// a superclass.
    pub(super) fn class(&self, class: &QualName) -> Option<&'a ClassSignature> {
        self.classes.get(class).copied()
    }

    /// Whether `class` carries a derivation, which is what lets it answer for a record.
    fn derivable(&self, class: &QualName) -> bool {
        self.imported_derivable
            .is_some_and(|classes| classes.contains_key(class))
            || self.class(class).is_some_and(ClassSignature::derivable)
    }

    /// The direct superclasses of `class`: off its signature, or else off what the imports
    /// brought of a derivable class.
    fn superclasses(&self, class: &QualName) -> Vec<&'a QualName> {
        match self.class(class) {
            Some(signature) => signature
                .superclasses
                .iter()
                .map(|superclass| &superclass.class)
                .collect(),
            None => self
                .imported_derivable
                .and_then(|classes| classes.get(class))
                .map_or_else(Vec::new, |superclasses| superclasses.iter().collect()),
        }
    }

    /// The first superclass of `class`, however many classes away, that carries no
    /// derivation: depth first, in the order each head writes them.
    fn underivable_superclass(&self, class: &QualName) -> Option<&'a QualName> {
        let mut pending = self.superclasses(class);
        pending.reverse();
        let mut seen: Vec<&QualName> = Vec::new();

        while let Some(superclass) = pending.pop() {
            if seen.contains(&superclass) {
                continue;
            }
            seen.push(superclass);
            if !self.derivable(superclass) {
                return Some(superclass);
            }
            pending.extend(self.superclasses(superclass).into_iter().rev());
        }

        None
    }

    /// `class` required of `tpe`, and every superclass that implies, added to `into`.
    fn provide(&self, class: &QualName, tpe: &Type, into: &mut Vec<(QualName, Type)>) {
        if into.iter().any(|(c, t)| c == class && t == tpe) {
            return;
        }
        into.push((class.clone(), tpe.clone()));

        if let Some(signature) = self.class(class) {
            for superclass in &signature.superclasses {
                self.provide(&superclass.class, tpe, into);
            }
        }
    }
}

/// What a declaration's obligations are discharged against: its own type, and what it
/// was given.
pub(super) struct Declared<'a> {
    /// The declaration's type as `annotate` built it, before the substitution. Whether a
    /// variable is part of it is what tells [`ErrorKind::MissingConstraint`] and
    /// [`ErrorKind::ConstraintNeedsAnnotation`] from
    /// [`ErrorKind::UndeterminedConstraint`].
    pub(super) tpe: &'a Type,
    /// Whether the declaration wrote its type: an annotation, or the member signature an
    /// instance's binding is held to.
    pub(super) annotated: bool,
    /// What the annotation (or the instance's context) required of its variables, each a
    /// class and the variable it is on.
    pub(super) given: &'a [(QualName, TypeVariable)],
    /// The names the source wrote for the variables it constrained, which a message
    /// writes them by.
    pub(super) names: &'a [(TypeVariable, Name)],
    /// The variables of the declaration's type that no context of the declaration can be
    /// on: an instance binding's variables from its member's signature, which the head
    /// does not bind. Empty for everything else.
    pub(super) member_variables: &'a [TypeVariable],
    /// What a missing constraint would have to be written in.
    pub(super) written: Written,
}

/// An obligation left on a variable that nothing given provides.
struct Residual {
    class: QualName,
    variable: TypeVariable,
    origin: Origin,
}

/// Answer every obligation of a declaration against the final `substitution`, in the order
/// they were collected, or report the first that has no answer.
pub(super) fn discharge(
    table: &ClassTable,
    obligations: Vec<Obligation>,
    substitution: &Substitution,
    declared: &Declared,
) -> Result<(), ErrorKind> {
    if obligations.is_empty() {
        return Ok(());
    }

    // A given is on a rigid variable, which no substitution rewrites.
    let mut given = Vec::new();
    for (class, variable) in declared.given {
        table.provide(class, &Type::Variable(variable.clone()), &mut given);
    }

    let mut residuals: Vec<Residual> = Vec::new();

    for obligation in obligations {
        let predicate = Predicate {
            class: obligation.class,
            tpe: substitution.apply_type(&obligation.tpe),
        };

        // An instance that does not exist is reported where it is found, but only once
        // nothing earlier is left waiting: the first obligation in order is the one named.
        if let Err(error) = entail(
            table,
            &given,
            predicate,
            &obligation.origin,
            None,
            None,
            &mut residuals,
        ) {
            if residuals.is_empty() {
                return Err(error);
            }
            break;
        }
    }

    let Some(first) = residuals.first() else {
        return Ok(());
    };

    let signature = substitution.apply_type(declared.tpe);
    let in_type = free_variables_in_order(&signature);
    let names = names_for(declared, substitution, &in_type);
    let origin = Box::new(first.origin.clone());

    // A rigid variable the declaration's type does not hold is one a `let` binding's
    // annotation wrote: nothing can be given on it, since that annotation has no context.
    if !in_type.contains(&first.variable) && first.variable.is_rigid() {
        return Err(ErrorKind::LetVariableConstrained {
            class: first.class.clone(),
            variable: first.variable.spelling(),
            origin,
        });
    }

    if !in_type.contains(&first.variable) {
        return Err(ErrorKind::UndeterminedConstraint {
            class: first.class.clone(),
            origin,
        });
    }

    if declared.annotated {
        // A variable the member's signature binds is the signature's to constrain: adding
        // it to the instance's context would be a constraint on a variable the head does
        // not bind.
        let of_member = declared.member_variables.iter().any(|variable| {
            substitution.apply_type(&Type::Variable(variable.clone()))
                == Type::Variable(first.variable.clone())
        });
        let written = if of_member {
            Written::MemberSignature
        } else {
            declared.written
        };

        return Err(ErrorKind::MissingConstraint {
            class: first.class.clone(),
            variable: name_of(&first.variable, &names),
            written,
            origin,
        });
    }

    // What the declaration has to state is every constraint it was found to need, on the
    // variables its type holds, each once.
    let mut needed: Vec<(&QualName, &TypeVariable)> = Vec::new();
    for residual in &residuals {
        let pair = (&residual.class, &residual.variable);
        if in_type.contains(&residual.variable) && !needed.contains(&pair) {
            needed.push(pair);
        }
    }
    let constraints: Vec<String> = needed
        .iter()
        .map(|(class, variable)| {
            format!("{} {}", class.unqualified_name(), name_of(variable, &names))
        })
        .collect();
    let context = match constraints.as_slice() {
        [one] => one.clone(),
        many => format!("({})", many.join(", ")),
    };

    Err(ErrorKind::ConstraintNeedsAnnotation {
        class: first.class.clone(),
        stated: format!("{} => {}", context, super::WithNames(&signature, &names)),
        origin,
    })
}

/// Answer `predicate`, which has the final substitution applied, or push what it leaves
/// on a variable onto `residuals`.
///
/// `needed_by` is the obligation of the use itself when `predicate` is one of its
/// instance's constraints, so that an error says what asked for it. `field` is the field
/// of a record `predicate` was asked of, when it is a part of walking one.
fn entail(
    table: &ClassTable,
    given: &[(QualName, Type)],
    predicate: Predicate,
    origin: &Origin,
    needed_by: Option<&Predicate>,
    field: Option<&RecordField>,
    residuals: &mut Vec<Residual>,
) -> Result<(), ErrorKind> {
    let no_instance = |predicate: &Predicate| ErrorKind::NoInstance {
        class: predicate.class.clone(),
        tpe: Box::new(predicate.tpe.clone()),
        needed_by: needed_by.map(|required| Box::new(required.clone())),
        field: field.map(|field| Box::new(field.clone())),
        origin: Box::new(origin.clone()),
    };

    let variable = match &predicate.tpe {
        Type::Variable(variable) => variable,
        // No instance can be declared for a function type, by the head rule.
        Type::Fun { .. } => return Err(no_instance(&predicate)),
        // A record is no instance's head, so there is nothing to look up: a class that says
        // how it is derived walks the record's fields, in label order, and asks the same
        // class of each.
        Type::Record(fields) => {
            if !table.derivable(&predicate.class) {
                return Err(ErrorKind::NoRecordInstance {
                    class: predicate.class.clone(),
                    record: Box::new(predicate.tpe.clone()),
                    superclass_of: None,
                    origin: Box::new(origin.clone()),
                });
            }
            if let Some(superclass) = table.underivable_superclass(&predicate.class) {
                return Err(ErrorKind::NoRecordInstance {
                    class: superclass.clone(),
                    record: Box::new(predicate.tpe.clone()),
                    superclass_of: Some(Box::new(predicate.class.clone())),
                    origin: Box::new(origin.clone()),
                });
            }

            let through = Origin::new(Reason::RecordField, origin.span);
            for (label, tpe) in fields {
                let required = Predicate {
                    class: predicate.class.clone(),
                    tpe: tpe.clone(),
                };
                let of = RecordField {
                    label: label.clone(),
                    tpe: tpe.clone(),
                    record: predicate.tpe.clone(),
                };
                entail(
                    table,
                    given,
                    required,
                    &through,
                    needed_by,
                    Some(&of),
                    residuals,
                )?;
            }

            return Ok(());
        }
        _ => {
            let Some((head, arguments)) = head_of(&predicate.tpe) else {
                return Err(no_instance(&predicate));
            };
            let Some(instance) = table.instances.get(&(predicate.class.clone(), head)) else {
                return Err(no_instance(&predicate));
            };

            let variables = instance.head.variables();
            if variables.len() != arguments.len() {
                return Err(no_instance(&predicate));
            }

            // What the instance asks of the type's arguments, in turn. Each is asked at
            // the span of the use that started it, and says which obligation of that use
            // it is a part of.
            let derived = Origin::new(Reason::InstanceContext, origin.span);
            let top = needed_by.unwrap_or(&predicate);
            for constraint in &instance.context {
                let Some(position) = variables
                    .iter()
                    .position(|variable| **variable == constraint.variable)
                else {
                    continue;
                };

                let Some(argument) = arguments.get(position) else {
                    continue;
                };
                let required = Predicate {
                    class: constraint.class.clone(),
                    tpe: argument.clone(),
                };
                entail(
                    table,
                    given,
                    required,
                    &derived,
                    Some(top),
                    field,
                    residuals,
                )?;
            }

            return Ok(());
        }
    };

    if given
        .iter()
        .any(|(class, tpe)| class == &predicate.class && tpe == &predicate.tpe)
    {
        return Ok(());
    }

    residuals.push(Residual {
        class: predicate.class,
        variable: variable.clone(),
        origin: origin.clone(),
    });

    Ok(())
}

/// The name at the front of `tpe` an instance is looked up by, and the types that name is
/// applied to — the ones an instance's head variables stand for. `None` for a type no
/// instance can be declared for.
pub(crate) fn head_of(tpe: &Type) -> Option<(HeadName, Vec<Type>)> {
    match tpe {
        Type::Literal(literal) => {
            let scalar = match literal {
                TypeLiteral::Int => scalars::INT,
                TypeLiteral::Float => scalars::FLOAT,
                TypeLiteral::Char => scalars::CHAR,
                TypeLiteral::String => scalars::STRING,
            };
            Some((HeadName::Type(scalar.qual_name()), Vec::new()))
        }
        Type::Adt(name, arguments) => Some((HeadName::Type(name.clone()), arguments.clone())),
        Type::Tuple(Tuple::Two(a, b)) => Some((
            HeadName::TwoTuple,
            vec![a.as_ref().clone(), b.as_ref().clone()],
        )),
        Type::Tuple(Tuple::Three(a, b, c)) => Some((
            HeadName::ThreeTuple,
            vec![a.as_ref().clone(), b.as_ref().clone(), c.as_ref().clone()],
        )),
        Type::Unit => Some((HeadName::Unit, Vec::new())),
        Type::Variable(_) | Type::Fun { .. } | Type::Record(_) => None,
    }
}

/// The name a message writes each variable of the declaration's type by: the one its
/// annotation wrote where it wrote one, and otherwise a letter no annotation variable
/// has.
///
/// The names an annotation wrote belong to the variables it was translated to, and a
/// variable of the solved type is what one of those was solved to.
fn names_for(
    declared: &Declared,
    substitution: &Substitution,
    in_type: &[TypeVariable],
) -> VariableNames {
    let mut names = VariableNames::new();

    for (variable, name) in declared.names {
        if let Type::Variable(solved) = substitution.apply_type(&Type::Variable(variable.clone())) {
            names.entry(solved).or_insert_with(|| name.to_string());
        }
    }

    let mut next = 0;
    for variable in in_type {
        if names.contains_key(variable) {
            continue;
        }
        let name = loop {
            let candidate = letter(next);
            next += 1;
            if !names.values().any(|taken| taken == &candidate) {
                break candidate;
            }
        };
        names.insert(variable.clone(), name);
    }

    names
}

/// The `n`th variable name: `a` to `z`, then `a1`, `b1`, and on.
pub(super) fn letter(n: usize) -> String {
    let letter = char::from(b'a' + (n % 26) as u8);
    match n / 26 {
        0 => letter.to_string(),
        round => format!("{}{}", letter, round),
    }
}

/// `variable` as `names` writes it, or as an inference variable when it has no name.
fn name_of(variable: &TypeVariable, names: &VariableNames) -> String {
    names
        .get(variable)
        .cloned()
        .unwrap_or_else(|| format!("t{}", variable.id))
}

/// The type an instance is for, as the typer reads it: the head's declared type applied
/// to one variable per parameter, a tuple of variables, or `()`. Each of the head's
/// variables is entered into `variables` under its written name.
pub(crate) fn instance_head_type(
    head: &InstanceHead,
    variables: &mut HashMap<String, TypeVariable>,
    counter: &mut u32,
) -> Type {
    let variable = |name: &Name| crate::canonical::Type::Variable(name.clone());

    let canonical = match head {
        InstanceHead::Type(name, parameters) => {
            crate::canonical::Type::Type(name.clone(), parameters.iter().map(variable).collect())
        }
        InstanceHead::Tuple(tuple) => {
            crate::canonical::Type::Tuple(tuple.map(|name| variable(name)))
        }
        InstanceHead::Unit => crate::canonical::Type::Unit,
    };

    super::canonical_type_to_typer_type(&canonical, variables, counter)
}
