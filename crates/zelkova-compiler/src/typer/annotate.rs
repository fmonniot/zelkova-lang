//! Give every node of a [`Term`] a type variable, keeping the position it came with.
//!
//! This is where spans enter the typed side of the typer: a [`TypedTerm`] is built
//! from a [`Term`] node and takes its `span` verbatim. `constraint::collect` reads
//! them off the typed term when it decides what each constraint is about, so nothing
//! below this point ever has to go looking for a position again.

use super::{ErrorKind, Field, Term, TermKind, Type, TypeBinder, TypedTerm, TypedTermKind, Types};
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
            types.add_binder(param.clone());

            let body = annotate(*body, types)?;

            (
                types.fresh_var(),
                TypedTermKind::Fun {
                    param,
                    body: Box::new(body),
                },
            )
        }
        TermKind::Identifier(reference) => match types.by_name(&reference.name) {
            // The one error `annotate` can raise, and the span is the whole of what
            // `ERR-4` changed about it: the name is underlined where it was written.
            None => {
                return Err(ErrorKind::UnboundVariable {
                    name: reference.name,
                    span,
                })
            }
            Some((tpe, context)) => (tpe, TypedTermKind::Identifier { reference, context }),
        },
        TermKind::Apply {
            fun,
            arg,
            saturation,
        } => {
            let fun = Box::new(annotate(*fun, types)?);
            let arg = Box::new(annotate(*arg, types)?);

            (
                types.fresh_var(),
                TypedTermKind::Apply {
                    fun,
                    arg,
                    saturation,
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
        TermKind::Let {
            binding,
            value,
            body,
        } => {
            let binding_tpe = types.fresh_var();
            let binding = TypeBinder::new(binding, binding_tpe);
            let value = Box::new(annotate(*value, types)?);

            // scoping: We need to add the binding before evaluating the body but after the value
            types.add_binder(binding.clone());
            let body = Box::new(annotate(*body, types)?);

            (
                types.fresh_var(),
                TypedTermKind::Let {
                    binding,
                    value,
                    body,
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
            for (pattern, body) in branches {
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
