//! Turn a typed term into the constraints its shape requires, each with its reason.
//!
//! This is where a constraint's [`Reason`] is chosen, because this is the last place
//! the *structure* of the expression is still visible: by the time `unify` has a pair
//! of types in hand, nothing says whether they were brought together by an annotation,
//! by two branches of an `if`, or by an argument being passed.
//!
//! Two rules hold at every site below, and both are load-bearing for diagnostics:
//!
//! - a term's own constraints come before its children's, so that a type known from
//!   the outside — a declaration's annotation, and through it a function's parameter
//!   and result types — has been substituted into the inner constraints before any of
//!   them is solved. The failure is then reported at the innermost thing that
//!   disagrees, which is the sub-expression the user has to change, and the chain of
//!   substitutions that got there leads back to the annotation (see
//!   [`Origin::left_from`]). Collecting children first inverts that: the body settles
//!   on its own type first and the mismatch surfaces at the whole function.
//! - the sides of a constraint are ordered declared-first where the source has a
//!   declared side, because that is the order the headline reads them out in (see
//!   [`Constraint`]).
//!
//! A field access, an update's fields, an accessor and a record pattern's entries say
//! something about a record type that is not an equation, and are collected into a list of
//! their own, read after the equations are solved — a record pattern's entries, when their
//! record type is known by then, among them — see [`FieldConstraint`]. That list is
//! in the order the labels were written, a nested record pattern's included, which is not
//! the first rule's order: an access's record comes before its own label.

use super::classes::Obligation;
use super::{
    CaseForm, Cause, Constraint, FieldConstraint, Reason, RecordUse, Side, SubPattern, TermPattern,
    TermPatternKind, Type, TypeLiteral, TypedLetTerm, TypedTerm, TypedTermKind, bool_type,
    list_type,
};
use crate::canonical::ApplyForm;
use zelkova_syntax::tuple::Tuple;

pub(super) fn collect(term: &TypedTerm) -> Constraints {
    let mut constraints = Constraints::default();
    walk(term, &mut constraints);
    constraints
}

/// The equations between a `let` binding's binder and its value. An annotated binder is
/// the annotation's type, so they are the annotation's ([`annotation_equations`]);
/// otherwise there is one, written value-first, so that the side named by the span — the
/// value — is `left`. `annotate` solves a group's equations with these before the rest of
/// the declaration's.
pub(super) fn let_binding_equations(binding: &TypedLetTerm) -> Vec<Constraint> {
    match binding.annotation {
        Some(annotation) => annotation_equations(
            &binding.binder.tpe,
            &binding.value,
            Cause {
                reason: Reason::Annotation,
                span: annotation,
                link: None,
                untyped: false,
            },
        ),
        None => vec![Constraint::new(
            binding.value.tpe.clone(),
            binding.binder.tpe.clone(),
            Reason::LetBinding,
            binding.value.span,
        )],
    }
}

/// The equations that hold `value` to `declared`, the type `because` gives it: a
/// declaration's or a `let` binding's annotation, or what stands for one over a binding of
/// an instance or a derivation. The declared side is `left`.
///
/// One equation between the two types says all of it, and is blamed on `because`. It is
/// the only one unless the body is a bare name or a bare accessor. [`walk`] writes no
/// equation for either, so a body of the wrong type would have nothing at its own span to be
/// blamed: what it has to be is then an equation at that span, carrying [`Reason::Name`],
/// whose declared side is explained by `because`.
///
/// The body is what is left of `value` and `declared` once each parameter is taken off
/// both. The parameters are given their declared types first, so that `f x = x` compares
/// the type declared for `x` with the one declared for the result. These equations only
/// restate what the `FunctionShape` ones say, and reach the body before them.
pub(super) fn annotation_equations(
    declared: &Type,
    value: &TypedTerm,
    because: Cause,
) -> Vec<Constraint> {
    let equation = |declared: &Type, inferred: &Type| {
        Constraint::new(
            declared.clone(),
            inferred.clone(),
            because.reason,
            because.span,
        )
    };

    let mut result = declared;
    let mut body = value;
    let mut parameters = Vec::new();
    while let (
        Type::Fun {
            param_tpe,
            return_tpe,
        },
        TypedTermKind::Fun { param, body: inner },
    ) = (result, &body.kind)
    {
        parameters.push(equation(param_tpe, &param.tpe));
        result = return_tpe;
        body = inner;
    }

    if !matches!(
        body.kind,
        TypedTermKind::Identifier { .. } | TypedTermKind::Accessor { .. }
    ) {
        return vec![equation(declared, &value.tpe)];
    }

    let mut name = Constraint::new(result.clone(), body.tpe.clone(), Reason::Name, body.span);
    name.origin.rewritten(Side::Left, because);
    if parameters.is_empty() {
        // The body is the whole value, so its equation is the whole of what is said.
        return vec![name];
    }

    let mut equations = vec![equation(declared, &value.tpe)];
    equations.extend(parameters);
    equations.push(name);
    equations
}

/// Push `term`'s constraints, then its children's, onto `out`.
fn walk(term: &TypedTerm, out: &mut Constraints) {
    let tpe = &term.tpe;
    let span = term.span;

    match &term.kind {
        TypedTermKind::Int(_) => {
            // A literal written without a point is an `Int`, whatever it is used at.
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Literal(TypeLiteral::Int),
                Reason::Literal,
                span,
            ));
        }
        TypedTermKind::Char(_) => {
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Literal(TypeLiteral::Char),
                Reason::Literal,
                span,
            ));
        }
        TypedTermKind::String(_) => {
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Literal(TypeLiteral::String),
                Reason::Literal,
                span,
            ));
        }
        TypedTermKind::Float(_) => {
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Literal(TypeLiteral::Float),
                Reason::Literal,
                span,
            ));
        }
        TypedTermKind::Unit => {
            out.equations
                .push(Constraint::new(tpe.clone(), Type::Unit, Reason::Unit, span));
        }
        TypedTermKind::Fun { param, body } => {
            let param_tpe = Box::new(param.tpe.clone());
            let return_tpe = Box::new(body.tpe.clone());
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Fun {
                    param_tpe,
                    return_tpe,
                },
                Reason::FunctionShape,
                span,
            ));

            walk(body, out);
        }
        // A use of a name whose type has a context asks something of the types the use
        // gave the name's variables: one obligation per constraint, at the use. Nothing
        // is an equation, and nothing is answered here — see `classes::discharge`. What
        // an annotation says of a body that is a name is `annotation_equations`'.
        TypedTermKind::Identifier { context, .. } => {
            out.obligations.extend(context.iter().map(|predicate| {
                Obligation::new(predicate.clone(), Reason::InstanceRequired, span)
            }));
        }
        // A name that did not resolve constrains nothing: its type is solved by whatever
        // constrains the node around it. Its type is remembered all the same, for the one
        // question asked of it later (see `Constraints::holes`).
        TypedTermKind::Hole => out.holes.push(tpe.clone()),
        TypedTermKind::Apply { fun, arg, form, .. } => {
            if let Some(first) = first_element(term) {
                return list_literal(term, first, out);
            }

            out.equations
                .push(application_equation(tpe, fun, arg, *form));
            walk(fun, out);
            walk(arg, out);
        }
        TypedTermKind::If {
            cond,
            true_branch,
            false_branch,
        } => {
            // If put a constraint on the condition and the branches should resolve to the same type
            out.equations.push(Constraint::new(
                cond.tpe.clone(),
                bool_type(),
                Reason::IfCondition,
                cond.span,
            ));
            out.equations.push(Constraint::new(
                true_branch.tpe.clone(),
                tpe.clone(),
                Reason::IfBranch,
                true_branch.span,
            ));
            out.equations.push(Constraint::new(
                false_branch.tpe.clone(),
                tpe.clone(),
                Reason::IfBranch,
                false_branch.span,
            ));

            walk(cond, out);
            walk(true_branch, out);
            walk(false_branch, out);
        }
        TypedTermKind::Let { groups, body } => {
            // The let expression has the body type, and a mismatch is blamed at the body.
            out.equations.push(Constraint::new(
                tpe.clone(),
                body.tpe.clone(),
                Reason::LetBody,
                body.span,
            ));
            // Each binder has the type of its value. An annotated one's binder is the
            // annotation's type, so the equations are the annotation's, declared side
            // first; otherwise it is written value-first, so that the side named by
            // the span — the value — is `left`.
            for binding in groups.iter().flatten() {
                out.equations.extend(let_binding_equations(binding));
            }

            for binding in groups.iter().flatten() {
                walk(&binding.value, out);
            }
            walk(body, out);
        }
        TypedTermKind::Case {
            scrutinee,
            branches,
            form,
        } => {
            // A parameter written as a pattern is matched the way a `case` is, and a
            // mismatch there is reported as the parameter's rather than a `case`'s:
            // its pattern is the parameter's, and its one branch is the declaration's
            // body. The clauses of a declaration are too, whatever packs their parameters:
            // each parameter's position already has the parameter's type
            // (`annotate::type_clause_parameters`), so the equation of the packed pattern
            // always holds, and one that fails is a single parameter's.
            let (pattern_reason, branch_reason) = match form {
                CaseForm::Expression => (Reason::CasePattern, Reason::CaseBranch),
                CaseForm::Clauses => (Reason::ClausePattern, Reason::ClauseBody),
                CaseForm::Parameter => (Reason::ParameterPattern, Reason::DeclarationBody),
                CaseForm::LambdaParameter => (Reason::ParameterPattern, Reason::LambdaBody),
                // The one branch's body is the variable the binding destructures to.
                CaseForm::Destructure => (Reason::LetPattern, Reason::LetBinding),
            };

            // Every branch's own constraints, all of them, before any child is walked
            // — including the scrutinee, which is a child like the branch bodies are.
            // Walking it first was this arm's one departure from the rule the module
            // doc states, and it showed: a `case` on a compound expression reported
            // its pattern mismatch against a constraint from inside the scrutinee
            // rather than against the pattern.
            for (pattern, body) in branches {
                // Each pattern constrains the scrutinee type. The pattern is what the
                // caret should sit under, so the pattern's type is `left`.
                pattern_constraints(pattern, &scrutinee.tpe, pattern_reason, None, out);
                // Every branch must return the case expression's type. Pushed after the
                // pattern's constraint, which is what links the names the pattern binds
                // to the scrutinee: a tuple pattern's elements are fresh variables until
                // it is solved, and a branch constraint solved first would settle them
                // from the `case`'s type and blame the pattern for a wrong body.
                out.equations.push(Constraint::new(
                    body.tpe.clone(),
                    tpe.clone(),
                    branch_reason,
                    body.span,
                ));
            }

            walk(scrutinee, out);
            for (_, body) in branches {
                walk(body, out);
            }
        }
        TypedTermKind::Tuple(elements) => {
            // The tuple type must equal the tuple of its element types.
            let element_types = match elements {
                Tuple::Two(a, b) => Tuple::two(a.tpe.clone(), b.tpe.clone()),
                Tuple::Three(a, b, c) => Tuple::three(a.tpe.clone(), b.tpe.clone(), c.tpe.clone()),
            };
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Tuple(element_types),
                Reason::TupleElements,
                span,
            ));

            for elem in elements.iter() {
                walk(elem, out);
            }
        }
        TypedTermKind::Record(fields) => {
            // The record's type is the set of its fields' types. Labels are unique —
            // canonicalization reports a repeated one — so no field is lost to the map.
            let field_types = fields
                .iter()
                .map(|field| (field.label.clone(), field.value.tpe.clone()))
                .collect();
            out.equations.push(Constraint::new(
                tpe.clone(),
                Type::Record(field_types),
                Reason::RecordFields,
                span,
            ));

            for field in fields {
                walk(&field.value, out);
            }
        }
        TypedTermKind::Update { record, fields } => {
            // The one equation an update writes: it has the type of the record it
            // updates. What it says about that type's fields is not an equation, and is
            // read once unification has run (see `FieldConstraint`).
            out.equations.push(Constraint::new(
                tpe.clone(),
                record.tpe.clone(),
                Reason::Update,
                span,
            ));

            walk(record, out);
            for field in fields {
                out.fields.push(FieldConstraint {
                    record: record.tpe.clone(),
                    label: field.label.clone(),
                    field: field.value.tpe.clone(),
                    form: RecordUse::Update,
                    reason: Reason::UpdateField,
                    read_at: None,
                    form_span: span,
                    label_span: field.label_span,
                    field_span: field.value.span,
                });
                walk(&field.value, out);
            }
        }
        TypedTermKind::Access {
            record,
            label,
            label_span,
        } => {
            // No equation at all: the access's type is the field's, and the field is
            // only known once the record's type is (see `FieldConstraint`). The record
            // is walked first, so that the field constraints of a chain `r.a.b` are in
            // the order their labels were written.
            walk(record, out);
            out.fields.push(FieldConstraint {
                record: record.tpe.clone(),
                label: label.clone(),
                field: tpe.clone(),
                form: RecordUse::Access,
                reason: Reason::Access,
                read_at: None,
                form_span: span,
                label_span: *label_span,
                field_span: span,
            });
        }
        TypedTermKind::Accessor { label, .. } => {
            // `annotate` gives an accessor the type `record -> field` and no other, so
            // the two halves are read back off it here.
            if let Type::Fun {
                param_tpe,
                return_tpe,
            } = tpe
            {
                out.fields.push(FieldConstraint {
                    record: *param_tpe.clone(),
                    label: label.clone(),
                    field: *return_tpe.clone(),
                    form: RecordUse::Accessor,
                    reason: Reason::Accessor,
                    read_at: None,
                    form_span: span,
                    label_span: span,
                    field_span: span,
                });
            }
        }
    };
}

/// The equation of an application of type `tpe`: `fun` is a function from `arg`'s type to
/// it.
///
/// The span is the *applied* expression's, not the whole application's: "the expression
/// being applied" is only useful pointing at the thing being applied. An application a list
/// literal was canonicalized into is blamed as the literal's element, since the user wrote
/// none.
fn application_equation(
    tpe: &Type,
    fun: &TypedTerm,
    arg: &TypedTerm,
    form: ApplyForm,
) -> Constraint {
    Constraint::new(
        fun.tpe.clone(),
        Type::Fun {
            param_tpe: Box::new(arg.tpe.clone()),
            return_tpe: Box::new(tpe.clone()),
        },
        match form {
            ApplyForm::Call => Reason::Application,
            ApplyForm::ListElement => Reason::ListElement,
        },
        fun.span,
    )
}

/// The first element of `term`, when `term` is a list literal or what is left of one after
/// some of its elements, and has an element.
///
/// Canonicalization marks both applications of an element
/// ([`ApplyForm::ListElement`]): the outer one, whose function is the inner one, is the
/// list; the inner one is `Cons` with the element put in it.
fn first_element(term: &TypedTerm) -> Option<&TypedTerm> {
    let TypedTermKind::Apply {
        fun,
        form: ApplyForm::ListElement,
        ..
    } = &term.kind
    else {
        return None;
    };
    match &fun.kind {
        TypedTermKind::Apply {
            arg,
            form: ApplyForm::ListElement,
            ..
        } => Some(arg),
        _ => None,
    }
}

/// Push the constraints of a list literal whose first element is `first`.
///
/// The equations of its applications are about its elements, so the literal has one of its
/// own, ahead of theirs: it is a list of its first element's type. When the context wants
/// something that is not a list, that is what fails, at the whole literal; when it wants a
/// list of something else, a component of the equation fails, and is blamed on the first
/// element.
///
/// The outermost application then builds that list type and not `literal.tpe`, which the
/// equation has made the same type. Naming `literal.tpe` there would credit the whole
/// literal with the type its first element gives the others.
///
/// The rest of the literal is part of it and not a literal of its own, so it gets no such
/// equation.
fn list_literal(literal: &TypedTerm, first: &TypedTerm, out: &mut Constraints) {
    let mut built = list_type(first.tpe.clone());

    let mut whole = Constraint::new(
        literal.tpe.clone(),
        built.clone(),
        Reason::Literal,
        literal.span,
    );
    whole.origin.component = Some(Cause {
        reason: Reason::ListElement,
        span: first.span,
        link: None,
        untyped: false,
    });
    out.equations.push(whole);

    let mut list = literal;
    while let TypedTermKind::Apply {
        fun,
        arg: rest,
        form: form @ ApplyForm::ListElement,
        ..
    } = &list.kind
    {
        out.equations
            .push(application_equation(&built, fun, rest, *form));
        walk(fun, out);
        built = rest.tpe.clone();
        list = rest;
    }
    walk(list, out);
}

/// Everything a declaration's term requires of its types: the equations `unify` solves
/// in order, the field constraints read after them, and the class obligations read after
/// those.
///
/// The three are kept apart because they are solved apart — see [`FieldConstraint`] for
/// why a field constraint is not an equation, and `classes` for why an obligation is
/// neither. Each list is in the order it was collected, which for the equations is the
/// order the module doc states, for the field constraints the order their labels were
/// written, and for the obligations the order the names that raised them were met.
#[derive(Debug, Default)]
pub(super) struct Constraints {
    pub(super) equations: Vec<Constraint>,
    pub(super) fields: Vec<FieldConstraint>,
    pub(super) obligations: Vec<Obligation>,
    /// The type of every hole in the term, and of every argument of a constructor pattern
    /// that did not resolve. A field constraint whose record type nothing supplied, and
    /// which the name's real type could have, is not reported: the error that the name
    /// did not resolve already stands behind it, and is the one the user has to fix. `unifier::unknown` says which constraints those are, and why only
    /// those ([`DEC-23` decisions 3 and
    /// 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#6--an-unresolved-name-inside-a-sound-body-is-a-typed-hole)).
    pub(super) holes: Vec<Type>,
}

/// The constraints a pattern places on `against`, the type of the value it is matched
/// against: the scrutinee's for a branch's own pattern, and the type its position
/// carries for a constructor's argument, a tuple's element or a record pattern's entry.
///
/// The pattern's own constraint comes first, then its sub-patterns', left to right and
/// depth first. A variable or `_` constrains nothing: a variable's type is `against`
/// already, as `TermPattern::bindings` gives it. A constructor pattern that cannot be
/// read as one, a hole, constrains nothing of its own either, its arguments are constrained as a
/// constructor's are, and their types are holes (see [`Constraints::holes`]). A
/// sub-pattern is held to the type of its position exactly as a branch's pattern is held
/// to the scrutinee's, so a nested constructor of the wrong type is blamed on the nested
/// pattern, at its own span.
///
/// A record pattern's own constraint is not an equation: it names a subset of the
/// record's fields, so it cannot build the record type `against` has to equal. Each entry
/// is a [`FieldConstraint`] on `against` instead, read as `FieldConstraint`'s *A record
/// pattern* says, and pushed onto the field list just before its own sub-pattern's
/// constraints and after the previous entry's: the field list is in the order the labels
/// were written at any depth. `entry` is the index of the entry whose sub-pattern this is,
/// and the place its `read_at` is set to is the one just after this pattern's own
/// equation.
fn pattern_constraints(
    pattern: &TermPattern,
    against: &Type,
    reason: Reason,
    entry: Option<usize>,
    out: &mut Constraints,
) {
    let start = out.equations.len();
    let (own, subs): (Option<Type>, Vec<&SubPattern>) = match &pattern.kind {
        TermPatternKind::Literal { tpe, .. } => (Some(tpe.clone()), vec![]),
        TermPatternKind::Unit => (Some(Type::Unit), vec![]),
        TermPatternKind::Constructor {
            ctor,
            adt_args,
            args,
        } => (
            Some(Type::Adt(ctor.union.clone(), adt_args.clone())),
            args.iter().collect(),
        ),
        TermPatternKind::Tuple { elements } => (
            Some(Type::Tuple(elements.map(|element| element.tpe.clone()))),
            elements.iter().collect(),
        ),
        TermPatternKind::Bind(_) | TermPatternKind::Anything => (None, vec![]),
        // A constructor pattern that cannot be read as one, a hole, says nothing about the
        // type it would have built, and its arguments are constrained as a constructor's are. What it would
        // have said about each argument is the hole's: a record pattern written as one
        // has its record type in what the constructor's real type would have supplied.
        TermPatternKind::Hole { args } => {
            out.holes.extend(args.iter().map(|arg| arg.tpe.clone()));
            (None, args.iter().collect())
        }
        // Each entry's own field constraint, then its sub-pattern's constraints, before
        // the next entry's: pre-order, as for the equations, so that in `{ a = { b }, d }`
        // the field list holds `a`, `b`, `d` — the order the labels were written — and
        // a failure of `b`'s is the one reported before `d`'s, as in the tuple
        // `({ b }, { d })`.
        TermPatternKind::Record { fields } => {
            for field in fields {
                out.fields.push(FieldConstraint {
                    record: against.clone(),
                    label: field.label.clone(),
                    field: field.value.tpe.clone(),
                    form: RecordUse::Pattern,
                    reason: entry_reason(&field.value),
                    read_at: None,
                    form_span: pattern.span,
                    label_span: field.label_span,
                    field_span: field.value.pattern.span,
                });
                let entry = out.fields.len() - 1;
                pattern_constraints(
                    &field.value.pattern,
                    &field.value.tpe,
                    reason,
                    Some(entry),
                    out,
                );
            }
            (None, vec![])
        }
    };

    // The entry this pattern is the sub-pattern of is read as soon as the pattern's own
    // equation has fixed the type of the position, and before anything the pattern's own
    // sub-patterns, or the branch body, say of it. That is the place the entry's
    // sub-pattern has already been held to the field's type at, so a mismatch between
    // them is still blamed on the sub-pattern; and what the entry's name or names are
    // bound at is the field's by the time the body is solved.
    if let Some(entry) = entry {
        out.fields[entry].read_at = Some(start + usize::from(own.is_some()));
    }
    if let Some(own) = own {
        out.equations
            .push(Constraint::new(own, against.clone(), reason, pattern.span));
    }
    for sub in subs {
        pattern_constraints(&sub.pattern, &sub.tpe, reason, None, out);
    }
}

/// The reason a record pattern's entry's equation carries, which decides the note of a
/// failure of it.
///
/// A name written as the entry is constrained by nothing but the body's uses of it, since
/// a variable constrains nothing (see [`pattern_constraints`]): the entry's equation can
/// only fail because a use needs another type than the field's. A pattern that binds no
/// name has nothing but itself deciding its type, so a failure is its own. Any other
/// pattern can fail either way.
fn entry_reason(entry: &SubPattern) -> Reason {
    match &entry.pattern.kind {
        TermPatternKind::Bind(_) => Reason::RecordPatternBinding,
        _ if entry.pattern.bindings(&entry.tpe).is_empty() => Reason::RecordPatternEntry,
        _ => Reason::RecordPatternEntryWithBindings,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ir::{Reference, Saturation};
    use crate::typer::*;
    use zelkova_syntax::position::NodeSpan;

    /// Build a typed term with no position — these tests are about which constraints
    /// come out and why, not about where. `NodeSpan`'s `PartialEq` is blind, so the
    /// `Reason` is the part of an `Origin` these assertions actually pin.
    fn typed(tpe: Type, kind: TypedTermKind) -> TypedTerm {
        TypedTerm {
            span: NodeSpan::none(),
            tpe,
            kind,
        }
    }

    fn identifier(tpe: Type, name: &str) -> TypedTerm {
        typed(
            tpe,
            TypedTermKind::Identifier {
                reference: Reference::local(name),
                context: Vec::new(),
            },
        )
    }

    fn collect_equations(term: &TypedTerm) -> Vec<Constraint> {
        collect(term).equations
    }

    fn constraint(left: Type, right: Type, reason: Reason) -> Constraint {
        Constraint::new(left, right, reason, NodeSpan::none())
    }

    /// `Basics.Bool`, written out rather than taken from [`bool_type`].
    ///
    /// Which package and module declared the union is the whole of its identity, so an
    /// assertion built from the function under test would hold for any name that
    /// function picked — including a bare `Bool`, which would make every module's own
    /// `Bool` an `if` condition ([`DEC-15`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md) decision 1).
    fn basics_bool() -> Type {
        Type::Adt(
            crate::name::QualName::in_module(crate::PackageName::core(), "Basics", "Bool"),
            vec![],
        )
    }

    #[test]
    fn constrains_int() {
        let t1 = Type::Variable(TypeVariable::flexible(1));

        // An integer literal constrains to `Int`, and to nothing wider.
        let expected = vec![constraint(
            t1.clone(),
            Type::Literal(TypeLiteral::Int),
            Reason::Literal,
        )];

        let int = typed(t1, TypedTermKind::Int(42));

        assert_eq!(collect_equations(&int), expected);
    }

    #[test]
    fn constrains_function() {
        let t1 = Type::Variable(TypeVariable::flexible(1));
        let t2 = Type::Variable(TypeVariable::flexible(2));
        let t3 = Type::Variable(TypeVariable::flexible(3));

        // t1 === t2 -> t3 (eg. fn type === arg type -> body type )
        let expected = vec![constraint(
            t1.clone(),
            Type::Fun {
                param_tpe: Box::new(t2.clone()),
                return_tpe: Box::new(t3.clone()),
            },
            Reason::FunctionShape,
        )];

        let body = identifier(t3, "b");
        let fun = typed(
            t1,
            TypedTermKind::Fun {
                param: TypeBinder::new("b".to_string(), t2),
                body: Box::new(body),
            },
        );

        assert_eq!(collect_equations(&fun), expected);
    }

    #[test]
    fn constrains_variable() {
        let t1 = Type::Variable(TypeVariable::flexible(1));

        let b = identifier(t1, "a");

        assert_eq!(collect_equations(&b), vec![]);
    }

    #[test]
    fn constrains_apply() {
        let t1 = Type::Variable(TypeVariable::flexible(1));
        let t2 = Type::Variable(TypeVariable::flexible(2));
        let t3 = Type::Variable(TypeVariable::flexible(3));

        // t2 === t3 -> t1 (eg. fn type === arg type -> apply type )
        let expected = vec![constraint(
            t2.clone(),
            Type::Fun {
                param_tpe: Box::new(t3.clone()),
                return_tpe: Box::new(t1.clone()),
            },
            Reason::Application,
        )];

        let fun = identifier(t2, "fn");
        let arg = identifier(t3, "arg");
        let apply = typed(
            t1,
            TypedTermKind::Apply {
                fun: Box::new(fun),
                arg: Box::new(arg),
                saturation: Saturation::Partial,
                self_tail_call: false,
                form: ApplyForm::Call,
            },
        );

        assert_eq!(collect_equations(&apply), expected);
    }

    #[test]
    fn constrains_if() {
        let t1 = Type::Variable(TypeVariable::flexible(1));
        let t2 = Type::Variable(TypeVariable::flexible(2));
        let t3 = Type::Variable(TypeVariable::flexible(3));
        let t4 = Type::Variable(TypeVariable::flexible(4));

        // t2 === Basics.Bool (eg. the condition needs to be a boolean)
        // t3 === t1   (eg. the if type is the same as the first branch)
        // t4 === t1   (eg. the if type is the same as the second branch)
        //
        // The reasons are asserted too: they are what a diagnostic says out loud, and
        // a condition reported as "every branch must have the same type" would be a
        // lie the types alone cannot catch.
        let expected = vec![
            constraint(t2.clone(), basics_bool(), Reason::IfCondition),
            constraint(t3.clone(), t1.clone(), Reason::IfBranch),
            constraint(t4.clone(), t1.clone(), Reason::IfBranch),
        ];

        let cond = Box::new(identifier(t2, "condition"));
        let true_branch = Box::new(identifier(t3, "if_true"));
        let false_branch = Box::new(identifier(t4, "if_false"));
        let if_else = typed(
            t1,
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            },
        );

        assert_eq!(collect_equations(&if_else), expected);
    }

    #[test]
    fn constrains_let() {
        let t1 = Type::Variable(TypeVariable::flexible(1));
        let t2 = Type::Variable(TypeVariable::flexible(2));
        let t3 = Type::Variable(TypeVariable::flexible(3));
        let t4 = Type::Variable(TypeVariable::flexible(4));

        // t1 === t4   (eg. let type === body type)
        // t3 === t2   (eg. value type === var type)
        let expected = vec![
            constraint(t1.clone(), t4.clone(), Reason::LetBody),
            constraint(t3.clone(), t2.clone(), Reason::LetBinding),
        ];

        let value = identifier(t3, "val");
        let body = Box::new(identifier(t4, "body"));
        let let_ = typed(
            t1,
            TypedTermKind::Let {
                groups: vec![vec![TypedLetTerm {
                    binder: TypeBinder::new("b".to_string(), t2),
                    annotation: None,
                    value,
                }]],
                body,
            },
        );

        assert_eq!(collect_equations(&let_), expected);
    }
}
