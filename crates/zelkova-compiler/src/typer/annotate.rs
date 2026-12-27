//! Give every node of a [`Term`] a type variable, keeping the position it came with.
//!
//! This is where spans enter the typed side of the typer: a [`TypedTerm`] is built
//! from a [`Term`] node and takes its `span` verbatim. `constraint::collect` reads
//! them off the typed term when it decides what each constraint is about, so nothing
//! below this point ever has to go looking for a position again.

use super::{
    CaseForm, ErrorKind, Field, LetTerm, Local, Term, TermKind, TermPattern, TermPatternKind, Type,
    TypeBinder, TypedLetTerm, TypedTerm, TypedTermKind, Types, constraint, free_variables_in_order,
    unifier,
};
use crate::ir::Reference;
use zelkova_syntax::position::NodeSpan;
use zelkova_syntax::tuple::Tuple;

pub(super) fn annotate(term: Term, types: &mut Types) -> Result<TypedTerm, ErrorKind> {
    let span = term.span;
    // Every arm below builds a kind and a type, and the span is copied over once,
    // here — an arm that forgot to carry it would silently cost a caret.
    let (tpe, kind) = match term.kind {
        TermKind::Int(value) => (types.fresh_var(), TypedTermKind::Int(value)),
        TermKind::Char(value) => (types.fresh_var(), TypedTermKind::Char(value)),
        TermKind::String(value) => (types.fresh_var(), TypedTermKind::String(value)),
        TermKind::Float(value) => (types.fresh_var(), TypedTermKind::Float(value)),
        TermKind::Unit => (types.fresh_var(), TypedTermKind::Unit),
        // A name that did not resolve has no type to look up: a fresh variable takes
        // whatever type the node around it requires.
        TermKind::Hole => (types.fresh_var(), TypedTermKind::Hole),
        TermKind::Fun { param, body } => {
            let param = TypeBinder::new(param, types.fresh_var());
            let shadowed = types.add_binder(param.clone());

            let body = annotate(*body, types);
            // The parameter is in scope in the body and nowhere after it: a `let`-bound
            // function's parameter would otherwise stand in for a same-named binder of
            // the `let`'s own scope once the binding has been read.
            types.restore_binder(&param.name, shadowed);
            let body = body?;

            (
                types.fresh_var(),
                TypedTermKind::Fun {
                    param,
                    body: Box::new(body),
                },
            )
        }
        TermKind::Identifier(reference) => identifier(reference, false, span, types)?,
        TermKind::EmptyList(reference) => identifier(reference, true, span, types)?,
        TermKind::Apply {
            fun,
            arg,
            saturation,
            form,
        } => {
            let fun = Box::new(annotate(*fun, types)?);
            let arg = Box::new(annotate(*arg, types)?);

            (
                types.fresh_var(),
                TypedTermKind::Apply {
                    fun,
                    arg,
                    saturation,
                    self_tail_call: false,
                    form,
                },
            )
        }
        TermKind::If {
            cond,
            true_branch,
            false_branch,
        } => {
            let cond = Box::new(annotate(*cond, types)?);
            let true_branch = Box::new(annotate(*true_branch, types)?);
            let false_branch = Box::new(annotate(*false_branch, types)?);

            (
                types.fresh_var(),
                TypedTermKind::If {
                    cond,
                    true_branch,
                    false_branch,
                },
            )
        }
        // An annotated binder is in scope throughout the `let`, each use at an instance
        // of its annotation. The rest go one group at a time, in the order
        // `TermKind::Let` holds them: a group's binders are in scope in its own values
        // at one type each, then the group is solved and generalised (`generalise`), and
        // only then are its names in scope for the groups after it and for the body,
        // each use at an instance. A binder shadows what an enclosing scope bound under its name until the `let` ends.
        TermKind::Let { groups, body } => {
            let mut shadowed = Vec::new();
            let annotated = annotate_let(groups, *body, types, &mut shadowed);
            // Restored whether or not the `let` annotated, as the `Fun` arm does.
            for (name, previous) in shadowed.into_iter().rev() {
                types.restore_binder(&name, previous);
            }
            let (groups, body) = annotated?;

            (
                types.fresh_var(),
                TypedTermKind::Let {
                    groups,
                    body: Box::new(body),
                },
            )
        }
        TermKind::Tuple(Tuple::Two(a, b)) => {
            let elements = Tuple::two(annotate(*a, types)?, annotate(*b, types)?);
            (types.fresh_var(), TypedTermKind::Tuple(elements))
        }
        TermKind::Tuple(Tuple::Three(a, b, c)) => {
            let elements = Tuple::three(
                annotate(*a, types)?,
                annotate(*b, types)?,
                annotate(*c, types)?,
            );
            (types.fresh_var(), TypedTermKind::Tuple(elements))
        }
        TermKind::Case {
            scrutinee,
            branches,
            form,
        } => {
            let scrutinee = Box::new(annotate(*scrutinee, types)?);
            let mut typed_branches = Vec::new();
            for (mut pattern, body) in branches {
                if form == CaseForm::Clauses {
                    type_clause_parameters(&mut pattern, &scrutinee);
                }
                // Every name this pattern introduces, at any depth. A variable at the
                // top binds the scrutinee's type variable; one inside a constructor or a
                // tuple binds the type its position carries.
                let new_bindings = pattern.bindings(&scrutinee.tpe);
                let shadowed: Vec<_> = new_bindings
                    .iter()
                    .map(|(name, tpe)| {
                        let previous = types.add_binder(TypeBinder::new(name.clone(), tpe.clone()));
                        (name, previous)
                    })
                    .collect();
                let typed_body = Box::new(annotate(*body, types)?);
                // Restore scope: put back what each binding shadowed, last first, so a
                // name an enclosing scope bound is bound again for the branches after
                // this one.
                for (name, previous) in shadowed.into_iter().rev() {
                    types.restore_binder(name, previous);
                }
                typed_branches.push((pattern, typed_body));
            }
            (
                types.fresh_var(),
                TypedTermKind::Case {
                    scrutinee,
                    branches: typed_branches,
                    form,
                },
            )
        }
        TermKind::Record(fields) => (
            types.fresh_var(),
            TypedTermKind::Record(annotate_fields(fields, types)?),
        ),
        TermKind::Update { record, fields } => {
            let record = Box::new(annotate(*record, types)?);
            let fields = annotate_fields(fields, types)?;
            (types.fresh_var(), TypedTermKind::Update { record, fields })
        }
        TermKind::Access {
            record,
            label,
            label_span,
        } => {
            let record = Box::new(annotate(*record, types)?);
            (
                types.fresh_var(),
                TypedTermKind::Access {
                    record,
                    label,
                    label_span,
                },
            )
        }
        // An accessor is a function, from a record type it cannot name to the type of a
        // field of it, so its type is built here as that arrow between two fresh
        // variables rather than equated with one by a constraint. `constraint::collect`
        // reads the two halves back off it for the `FieldConstraint` that relates them,
        // which is the only thing that does: nothing else knows they are a record and
        // one of its fields.
        TermKind::Accessor { label, label_span } => (
            Type::Fun {
                param_tpe: Box::new(types.fresh_var()),
                return_tpe: Box::new(types.fresh_var()),
            },
            TypedTermKind::Accessor { label, label_span },
        ),
    };

    Ok(TypedTerm { span, tpe, kind })
}

/// The type and typed kind of a use of `reference`, written at `span`.
fn identifier(
    reference: Reference,
    empty_list: bool,
    span: NodeSpan,
    types: &mut Types,
) -> Result<(Type, TypedTermKind), ErrorKind> {
    match types.by_name(&reference.name) {
        // The one error `annotate` can raise, and the span is the whole of what
        // `ERR-4` changed about it: the name is underlined where it was written.
        None => Err(ErrorKind::UnboundVariable {
            name: reference.name,
            span,
        }),
        Some((tpe, context)) => Ok((
            tpe,
            TypedTermKind::Identifier {
                reference,
                context,
                empty_list,
            },
        )),
    }
}

/// Give each parameter's position in a clause's packed `pattern` the type of the parameter
/// itself, read off `scrutinee`, the parameters packed the same way.
///
/// A name a clause binds is then bound at its parameter's type directly, and each of the
/// clause's patterns is held to that type, as a declaration's one parameter is. The packed
/// pattern has the packed parameters' very type, so no error is about the packing.
/// `scrutinee`'s leaves are the parameters' names, so a tuple pattern the source wrote as a
/// parameter is met at a leaf and left alone.
fn type_clause_parameters(pattern: &mut TermPattern, scrutinee: &TypedTerm) {
    if let (TermPatternKind::Tuple { elements }, TypedTermKind::Tuple(parameters)) =
        (&mut pattern.kind, &scrutinee.kind)
    {
        for (element, parameter) in elements.iter_mut().zip(parameters.iter()) {
            element.tpe = parameter.tpe.clone();
            type_clause_parameters(&mut element.pattern, parameter);
        }
    }
}

/// The fields of a record or an update, each value annotated, in the order written.
fn annotate_fields(
    fields: Vec<Field<Term>>,
    types: &mut Types,
) -> Result<Vec<Field<TypedTerm>>, ErrorKind> {
    fields
        .into_iter()
        .map(|field| {
            Ok(Field {
                label: field.label,
                label_span: field.label_span,
                value: annotate(field.value, types)?,
            })
        })
        .collect()
}

/// The groups and the body of a `let`, annotated with its binders in scope. Every binder
/// added is pushed onto `shadowed` with what it replaced, for the caller to restore in
/// reverse once the `let` ends, which it does whether or not this succeeds.
fn annotate_let(
    groups: Vec<Vec<LetTerm>>,
    body: Term,
    types: &mut Types,
    shadowed: &mut Vec<(String, Option<Local>)>,
) -> Result<(Vec<Vec<TypedLetTerm>>, TypedTerm), ErrorKind> {
    let mut typed_groups = Vec::new();

    for binding in groups.iter().flatten() {
        if let Some(annotation) = &binding.annotation {
            shadowed.push((
                binding.name.clone(),
                types.add_annotated_binder(&binding.name, annotation),
            ));
        }
    }

    for group in groups {
        let typed = annotate_group(group, types, shadowed)?;
        generalise(&typed, types)?;
        typed_groups.push(typed);
    }

    Ok((typed_groups, annotate(body, types)?))
}

/// The bindings of one group, annotated with every binder of the group in scope in every
/// value, each at one type. Every binder added is pushed onto `shadowed`, as
/// [`annotate_let`] says.
///
/// A group is one of a `let`, or a module's unannotated declarations that mention each
/// other (`infer_group`).
pub(super) fn annotate_group(
    group: Vec<LetTerm>,
    types: &mut Types,
    shadowed: &mut Vec<(String, Option<Local>)>,
) -> Result<Vec<TypedLetTerm>, ErrorKind> {
    let mut binders = Vec::new();
    for binding in &group {
        let (binder, previous) = match &binding.annotation {
            Some(annotation) => (
                TypeBinder::new(binding.name.clone(), annotation.tpe.clone()),
                types.add_annotated_binder(&binding.name, annotation),
            ),
            None => {
                let binder = TypeBinder::new(binding.name.clone(), types.fresh_var());
                let previous = types.add_binder(binder.clone());
                (binder, previous)
            }
        };
        shadowed.push((binding.name.clone(), previous));
        binders.push(binder);
    }

    let mut typed = Vec::new();
    for (binding, binder) in group.into_iter().zip(binders) {
        let value = annotate(binding.value, types)?;
        // Read with the value's own binders out of scope again, so what is left is what
        // encloses the binding.
        if let Some(annotation) = &binding.annotation {
            types.hold_in(&binding.name, annotation);
        }

        typed.push(TypedLetTerm {
            binder,
            annotation: binding.annotation.map(|annotation| annotation.span),
            value,
        });
    }

    Ok(typed)
}

/// Solve one group of a `let` on its own and bind each of its names to its type,
/// generalised over every variable no use outside the group can still decide.
///
/// This is let-polymorphism, and it is why a group is solved here, before the rest of
/// the declaration is even annotated: a variable can only be generalised once the
/// group's own equations have said all they will about it. The equations are collected
/// from the group's values as `constraint::collect` collects them, with each binder's own
/// equations, and solved alone. They are collected again with the whole declaration's
/// later, so the solution here decides nothing the declaration's would not.
///
/// A variable is kept, not generalised, when
///
/// - another binder in scope shares it: a parameter of the enclosing function, or a
///   binding of an earlier group that was not generalised over it. A use of that binder
///   can still decide it.
/// - a field constraint or a class obligation of the group mentions it. Neither is
///   answered until the whole declaration has been solved, so a use at a fresh copy
///   would escape it. A constraint is never inferred
///   (`docs/spec/type-classes.md`, *A constraint is never inferred*), and a variable a
///   class is required of is decided by the uses of the binding instead.
///
/// A rigid variable is also left alone, as a guard and not as a case that decides anything:
/// a rigid variable reaches an unannotated group's type only through a binder of an
/// enclosing scope, and `shared_variables` keeps that binder's variable already. No test can
/// tell the filter is there.
///
/// An annotated binding is not generalised here: it was bound at its annotation's type,
/// generalised over the annotation's own variables, before its value was read. What is
/// checked here is that the group's equations leave those variables inside the binding
/// ([`Types::check_let_variables`]).
fn generalise(group: &[TypedLetTerm], types: &mut Types) -> Result<(), ErrorKind> {
    let mut equations = Vec::new();
    let mut undecided = Vec::new();
    let mut hole_types = Vec::new();

    for binding in group {
        equations.extend(constraint::let_binding_equations(binding));

        let constraint::Constraints {
            equations: own,
            fields,
            obligations,
            holes,
        } = constraint::collect(&binding.value);
        equations.extend(own);
        for field in fields {
            undecided.push(field.record);
            undecided.push(field.field);
        }
        undecided.extend(obligations.into_iter().map(|obligation| obligation.tpe));
        hole_types.extend(holes);
    }

    let substitution = unifier::unify(equations)?;
    // Kept for the later groups too, which have none of this group's equations.
    types
        .holes
        .extend(hole_types.iter().map(|hole| substitution.apply_type(hole)));
    undecided.extend(hole_types);
    types.check_let_variables(&substitution)?;

    let names: Vec<String> = group.iter().map(|b| b.binder.name.clone()).collect();
    let mut kept = types.shared_variables(&substitution, &names);
    for tpe in &undecided {
        kept.extend(free_variables_in_order(&substitution.apply_type(tpe)));
    }

    for binding in group.iter().filter(|b| b.annotation.is_none()) {
        let tpe = substitution.apply_type(&binding.binder.tpe);
        let quantified = free_variables_in_order(&tpe)
            .into_iter()
            .filter(|variable| !variable.is_rigid() && !kept.contains(variable))
            .collect();
        types.generalise_binder(&binding.binder.name, tpe, quantified);
    }

    Ok(())
}
