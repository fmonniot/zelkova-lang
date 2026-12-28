//! Which calls are self tail calls: the calls [the
//! chapter](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#recursion-and-tail-calls) promises run
//! in constant stack.
//!
//! [`mark`] walks one function's body carrying one bit, whether the node it is visiting is
//! in tail position. The bit is true at the body and is passed on by the chapter's four rules
//! and no others: to both arms of an `if`, to every branch body of a `case`, and to the
//! expression after `in` of a `let`, each when the node itself is in tail position. Every
//! other child — an argument, the function an argument is applied to, an operand (which is an
//! argument of the operator's function), a scrutinee, an `if`'s condition, a `let` binding's
//! value but for the one [below](#a-function-a-let-binds), a field — is visited with the bit
//! false. A `case` the translation built for a
//! parameter written as a pattern ([`CaseForm::Parameter`](super::CaseForm::Parameter)) is a
//! `case` like any other, so the body under the pattern is in tail position, as the
//! declaration's body is.
//!
//! An [`Apply`](TypedTermKind::Apply) node is marked when it is in tail position, it is
//! [`Saturated`](Saturation::Saturated) — it supplies the last of the
//! [`Declaration::arity`] arguments its callee takes — and the name at the head of its spine
//! is the function whose body is being walked, which the caller says by the predicate it
//! passes. Only the outermost node of a spine can be all of these: every inner node is the
//! function another node applies, which is not a tail position. An unsaturated self call in
//! tail position makes a function value rather than re-entering, so it is not marked. No
//! module that type-checks holds one — its type would have to be the declaration's result
//! type and also that type with the missing parameters in front — so the unit test that pins
//! it builds its term by hand.
//!
//! # What "the function whose body is being walked" is
//!
//! The mark is for a backend to emit a jump back to the top of the function it is emitting,
//! so it may only be set where the call is to that very function: one copy of a constrained
//! declaration calling another copy is two different functions of the emitted module, and a
//! jump between them miscompiles. Two passes set it, each with the identity it can see:
//!
//! - [`build`](super::build), for each declaration of [`Module::declarations`](super::Module::declarations):
//!   a [`TopLevel`](ReferenceKind::TopLevel) reference to the declaration's own name, whose
//!   context is the declaration's own [`context`](Declaration::context). For a declaration
//!   with no constraint both contexts are empty. For a constrained one, the annotation's
//!   variables are rigid while its body is checked, so a call at the declaration's own
//!   variables carries exactly the declaration's predicates, and a call at any other type —
//!   `f (n - 1) True` inside `f : Eq a => Int -> a -> Bool` — carries a different one and
//!   is not marked: it is the same declaration but, once specialised, not the same copy.
//! - [`specialise`](super::specialise), for each copy it makes, of a constrained declaration,
//!   of an instance's member or of a record's walk: a reference to that copy's own place in
//!   [`Module::specialisations`](super::Module::specialisations),
//!   [`Specialised`](ReferenceKind::Specialised) at its own index. The body it copies is
//!   rebuilt with every reference resolved, and each mark is worked out again on it, so a
//!   copy's marks name the copy. A call that `build` declined because it is at another type
//!   is marked in a copy where that type is the copy's own — `f` at `Bool` calling `f` at
//!   `Bool` — since that is the same function. A root it reads, a declaration with no
//!   context, keeps the marks `build` gave it: its body stays in its own module and its self
//!   reference carries no obligation, so the reference is the same `TopLevel` name after.
//!
//! [`specialise`](super::specialise) also marks the member of an instance that has no
//! context, which is not copied: a reference that is
//! [`InstanceMember`](ReferenceKind::InstanceMember) of that very binding. `build` never walks
//! an instance's member. Its binding is named for the class member it defines, so in the
//! module that declares the class a use of that member inside it is a `TopLevel` reference to
//! the binding's own qualified name, whichever instance answers it: `eq left right` in
//! `instance Eq a => Eq (Box a)` calls the instance at `a`. Which function a use reaches is
//! known once it is resolved, and only then. So a call from one copy of a member to the copy
//! at another type, to another member of the same instance or to the same member of another
//! instance is not marked. A call resolved to the binding or copy it is written in is, whatever
//! differs in the types no copy is keyed by.
//!
//! # A function a `let` binds
//!
//! A `let` binding is not a declaration of the module, and the chapter promises nothing for a
//! call made inside one, whose body runs in a function of its own. One such function's body can
//! be jumped to all the same, the one that takes nothing: the only binding of a `let` that is in
//! tail position, written with the one parameter `_`. Applied to `()` in tail position in the
//! expression after `in`, its value is the declaration's, so its body is in tail position too.
//! Where that body holds a marked call, the calls that reach it that way are marked as well, and
//! are jumps to that body.
//!
//! A derived member whose `combine` names the rest of the walk more than once is made of these
//! (`Generated::place_combine`), so one that ends in its last argument's own answer is a loop
//! however often `combine` names the rest.
//!
//! Any other use of the function is a call, and the marks in the function's body are not for
//! it: they hold where a marked call jumps to that body, and nowhere else.

use super::{
    Body, Predicate, Reference, ReferenceKind, Saturation, TermPattern, TermPatternKind,
    TypedLetTerm, TypedTerm, TypedTermKind,
};
use crate::name::QualName;
use zelkova_syntax::tuple::Tuple;

/// Set the self-tail-call mark of every [`Apply`](TypedTermKind::Apply) in `body`: true
/// where the node is a saturated call in tail position whose callee `is_self`
/// accepts, or a jump to the body of a function a `let` binds, false everywhere else.
///
/// `is_self` is handed the reference at the head of a spine and the context the use carries,
/// and says whether it names the function whose body this is. See the module's documentation
/// for the answers it is given.
pub(super) fn mark(body: &mut Body, is_self: impl Fn(&Reference, &[Predicate]) -> bool) {
    let walk = Walk { is_self };
    walk.term(&mut body.expression, true, &[]);
}

struct Walk<F> {
    is_self: F,
}

impl<F: Fn(&Reference, &[Predicate]) -> bool> Walk<F> {
    /// Visit `term`, which is not in tail position.
    fn off(&self, term: &mut TypedTerm) {
        self.term(term, false, &[]);
    }

    /// Visit `term`, which is in tail position when `tail` is, and answer whether a
    /// call was marked on a path to its value. `targets` names the functions in scope whose
    /// body a call in tail position jumps to.
    fn term(&self, term: &mut TypedTerm, tail: bool, targets: &[&str]) -> bool {
        let marked = tail && (self.is_self_call(term) || jumps(term, targets));

        match &mut term.kind {
            TypedTermKind::Int(_)
            | TypedTermKind::Char(_)
            | TypedTermKind::String(_)
            | TypedTermKind::Float(_)
            | TypedTermKind::Unit
            | TypedTermKind::Hole
            | TypedTermKind::Identifier { .. }
            | TypedTermKind::Accessor { .. } => {}
            TypedTermKind::Apply {
                fun,
                arg,
                self_tail_call,
                ..
            } => {
                *self_tail_call = marked;
                self.off(fun);
                self.off(arg);
            }
            // A function value's body is evaluated when the value is applied, not as the
            // declaration's value, so a call in it is never a tail call of the declaration.
            // `peel` has taken off the declaration's own parameters, so a `Fun` in tail position
            // is a lambda the declaration answers with.
            TypedTermKind::Fun { body, .. } => self.off(body),
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                self.off(cond);
                let when_true = self.term(true_branch, tail, targets);
                let when_false = self.term(false_branch, tail, targets);
                return when_true || when_false;
            }
            TypedTermKind::Let { groups, body } => {
                for binding in groups.iter_mut().flatten() {
                    self.off(&mut binding.value);
                }

                let mut targets = without(targets, |name| {
                    groups.iter().flatten().any(|b| b.binder.name == name)
                });
                if tail
                    && let Some((name, value)) = taking_nothing(groups)
                    && self.term(value, true, &targets)
                {
                    targets.push(name);
                }
                return self.term(body, tail, &targets);
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                ..
            } => {
                self.off(scrutinee);
                let mut any = false;
                for (pattern, branch) in branches.iter_mut() {
                    let targets = without(targets, |name| binds(pattern, name));
                    any |= self.term(branch, tail, &targets);
                }
                return any;
            }
            TypedTermKind::Tuple(tuple) => match tuple {
                Tuple::Two(a, b) => {
                    self.off(a);
                    self.off(b);
                }
                Tuple::Three(a, b, c) => {
                    self.off(a);
                    self.off(b);
                    self.off(c);
                }
            },
            TypedTermKind::Record(fields) => {
                for field in fields.iter_mut() {
                    self.off(&mut field.value);
                }
            }
            TypedTermKind::Update { record, fields } => {
                self.off(record);
                for field in fields.iter_mut() {
                    self.off(&mut field.value);
                }
            }
            TypedTermKind::Access { record, .. } => self.off(record),
        }

        marked
    }

    /// Whether `term` is a saturated call to the function `is_self` accepts. Tail position
    /// is the caller's half of the test.
    fn is_self_call(&self, term: &TypedTerm) -> bool {
        let TypedTermKind::Apply { saturation, .. } = &term.kind else {
            return false;
        };
        if *saturation != Saturation::Saturated {
            return false;
        }

        let mut head = term;
        while let TypedTermKind::Apply { fun, .. } = &head.kind {
            head = fun;
        }

        match &head.kind {
            TypedTermKind::Identifier { reference, context } => (self.is_self)(reference, context),
            _ => false,
        }
    }
}

/// The name and the body of the function `groups` bind, when it is their only binding and its
/// one parameter is `_`.
fn taking_nothing(groups: &mut [Vec<TypedLetTerm>]) -> Option<(&str, &mut TypedTerm)> {
    let [group] = groups else {
        return None;
    };
    let [binding] = group.as_mut_slice() else {
        return None;
    };
    match &mut binding.value.kind {
        TypedTermKind::Fun { param, body } if param.name == "_" => {
            Some((&binding.binder.name, body))
        }
        _ => None,
    }
}

/// Whether `term` applies one of `targets` to `()` and to nothing else.
fn jumps(term: &TypedTerm, targets: &[&str]) -> bool {
    let TypedTermKind::Apply { fun, arg, .. } = &term.kind else {
        return false;
    };
    let TypedTermKind::Identifier { reference, .. } = &fun.kind else {
        return false;
    };
    reference.kind == ReferenceKind::Local
        && matches!(arg.kind, TypedTermKind::Unit)
        && targets.contains(&reference.name.as_str())
}

/// `targets` without the ones `bound` says are bound again.
fn without<'a>(targets: &[&'a str], bound: impl Fn(&str) -> bool) -> Vec<&'a str> {
    targets
        .iter()
        .filter(|name| !bound(name))
        .copied()
        .collect()
}

/// Whether `pattern` binds `name`.
fn binds(pattern: &TermPattern, name: &str) -> bool {
    match &pattern.kind {
        TermPatternKind::Bind(bound) => bound == name,
        TermPatternKind::Constructor { args, .. } | TermPatternKind::Hole { args } => {
            args.iter().any(|arg| binds(&arg.pattern, name))
        }
        TermPatternKind::Tuple { elements } => {
            elements.iter().any(|element| binds(&element.pattern, name))
        }
        TermPatternKind::Record { fields } => {
            fields.iter().any(|field| binds(&field.value.pattern, name))
        }
        TermPatternKind::Anything | TermPatternKind::Unit | TermPatternKind::Literal { .. } => {
            false
        }
    }
}

/// Whether `reference`, used with `context`, is the declaration `own` of the module being
/// built at its own instantiation: [`build`](super::build)'s answer to `is_self`.
pub(super) fn is_declaration(
    own: &QualName,
    own_context: &[Predicate],
    reference: &Reference,
    context: &[Predicate],
) -> bool {
    matches!(&reference.kind, ReferenceKind::TopLevel(name) if name == own)
        && context == own_context
}

#[cfg(test)]
mod tests {
    //! The one rule no source can reach: a module that type-checks never holds an unsaturated
    //! self call in tail position (see the module's documentation), so its term is built by
    //! hand. `crates/zelkova-compiler/tests/ir.rs` pins the rest from source.

    use super::*;
    use crate::PackageName;
    use crate::canonical::ApplyForm;
    use crate::ir::{Declaration, TypeBinder};
    use crate::name::Name;
    use crate::typer::Type;
    use zelkova_syntax::position::NodeSpan;

    fn own() -> QualName {
        QualName::in_module(PackageName::core(), "Test", "count")
    }

    fn term(kind: TypedTermKind) -> TypedTerm {
        TypedTerm {
            span: NodeSpan::none(),
            tpe: Type::Unit,
            kind,
        }
    }

    /// `count : Nat -> Nat -> Nat`, written with two parameters, whose whole body is `count
    /// acc` marked `saturation`.
    fn count_applied_once(saturation: Saturation) -> Declaration {
        let head = term(TypedTermKind::Identifier {
            reference: Reference {
                name: "count".to_owned(),
                kind: ReferenceKind::TopLevel(own()),
            },
            context: Vec::new(),
        });
        let call = term(TypedTermKind::Apply {
            fun: Box::new(head),
            arg: Box::new(term(TypedTermKind::Identifier {
                reference: Reference::local("acc"),
                context: Vec::new(),
            })),
            saturation,
            self_tail_call: false,
            form: ApplyForm::Call,
        });

        Declaration {
            name: Name::new("count"),
            arity: 2,
            tpe: Type::Unit,
            context: Vec::new(),
            body: Some(Body {
                parameters: vec![
                    TypeBinder::new("acc".to_owned(), Type::Unit),
                    TypeBinder::new("n".to_owned(), Type::Unit),
                ],
                expression: call,
            }),
            spans: NodeSpan::none().into(),
        }
    }

    fn marked(declaration: &mut Declaration) -> bool {
        if let Some(body) = declaration.body.as_mut() {
            mark(body, |reference, context| {
                is_declaration(&own(), &[], reference, context)
            });
        }
        matches!(
            declaration.body.as_ref().map(|body| &body.expression.kind),
            Some(TypedTermKind::Apply {
                self_tail_call: true,
                ..
            })
        )
    }

    /// A self call in tail position that supplies one of the two arguments is not marked. The
    /// same node marked saturated is, which is what makes the first assertion about
    /// saturation and nothing else.
    ///
    /// Mutation-checked by deleting the saturation test in `Walk::is_self_call`: the first
    /// assertion goes red.
    #[test]
    fn an_unsaturated_self_call_in_tail_position_is_not_marked() {
        assert!(!marked(&mut count_applied_once(Saturation::Partial)));
        assert!(marked(&mut count_applied_once(Saturation::Saturated)));
    }
}
