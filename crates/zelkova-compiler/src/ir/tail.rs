//! Which calls are self tail calls: the calls [the
//! chapter](../../../docs/spec/evaluation-semantics.md#recursion-and-tail-calls) promises run
//! in constant stack.
//!
//! [`mark`] walks one declaration's body carrying one bit, whether the node it is visiting is
//! in tail position. The bit is true at the body and is passed on by the chapter's four rules
//! and no others: to both arms of an `if`, to every branch body of a `case`, and to the
//! expression after `in` of a `let`, each when the node itself is in tail position. Every
//! other child — an argument, the function an argument is applied to, an operand (which is an
//! argument of the operator's function), a scrutinee, an `if`'s condition, a `let` binding's
//! value, a field — is visited with the bit false. A `case` the translation built for a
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
//! - [`specialise`](super::specialise), for each copy of a constrained declaration it makes:
//!   a reference to that copy's own place in [`Module::specialisations`](super::Module::specialisations),
//!   [`Specialised`](ReferenceKind::Specialised) at its own index. The body it copies is
//!   rebuilt with every reference resolved, and each mark is worked out again on it, so a
//!   copy's marks name the copy. A call that `build` declined because it is at another type
//!   is marked in a copy where that type is the copy's own — `f` at `Bool` calling `f` at
//!   `Bool` — since that is the same function. A root it reads, a declaration with no
//!   context, keeps the marks `build` gave it: its body stays in its own module and its self
//!   reference carries no obligation, so the reference is the same `TopLevel` name after.
//!
//! The member of an instance is never walked, in either pass. Its binding is named for the
//! class member it defines, so in the module that declares the class a call to that class
//! member inside it — `eq left right` in `instance Eq a => Eq (Box a)` — is a `TopLevel`
//! reference to the binding's own qualified name, and is a call to whichever instance answers
//! at the argument's type, which here is another. Whether a binding that
//! does call itself through its class at the same instance is covered by the chapter's "a call
//! to the declaration the call is written in" is open
//! ([`SPEC-43`](../../../docs/tickets/spec-43.md)); this pass reads the narrower answer, and
//! such a binding is not promised constant stack.
//!
//! A `let` binding is not a declaration of the module, and a call to one is never marked.

use super::{
    Declaration, Predicate, Reference, ReferenceKind, Saturation, TypedTerm, TypedTermKind,
};
use crate::name::QualName;
use zelkova_syntax::tuple::Tuple;

/// Set the self-tail-call mark of every [`Apply`](TypedTermKind::Apply) in `declaration`'s
/// body: true where the node is a saturated call in tail position whose callee `is_self`
/// accepts, false everywhere else.
///
/// `is_self` is handed the reference at the head of a spine and the context the use carries,
/// and says whether it names the function whose body this is. See the module's documentation
/// for the two answers it is given.
///
/// A declaration with no body — a facade signature — has nothing to mark.
pub(super) fn mark(
    declaration: &mut Declaration,
    is_self: impl Fn(&Reference, &[Predicate]) -> bool,
) {
    if let Some(body) = declaration.body.as_mut() {
        let walk = Walk { is_self };
        walk.term(&mut body.expression, true);
    }
}

struct Walk<F> {
    is_self: F,
}

impl<F: Fn(&Reference, &[Predicate]) -> bool> Walk<F> {
    /// Visit `term`, which is in tail position when `tail` is.
    fn term(&self, term: &mut TypedTerm, tail: bool) {
        let marked = tail && self.is_self_call(term);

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
                self.term(fun, false);
                self.term(arg, false);
            }
            // A function value's body is evaluated when the value is applied, not as the
            // declaration's value, so a call in it is never a tail call of the declaration.
            // `peel` has taken off the declaration's own parameters; the `Fun` reached today is
            // the value of a `let` binding written with parameters, which the `Let` arm below
            // visits with the bit false, so this arm is not what keeps `go x = count acc x`
            // unmarked yet. It is what will keep a lambda in tail position from carrying the
            // bit into its body.
            TypedTermKind::Fun { body, .. } => self.term(body, false),
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                self.term(cond, false);
                self.term(true_branch, tail);
                self.term(false_branch, tail);
            }
            TypedTermKind::Let { groups, body } => {
                for binding in groups.iter_mut().flatten() {
                    self.term(&mut binding.value, false);
                }
                self.term(body, tail);
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                ..
            } => {
                self.term(scrutinee, false);
                for (_, branch) in branches.iter_mut() {
                    self.term(branch, tail);
                }
            }
            TypedTermKind::Tuple(tuple) => match tuple {
                Tuple::Two(a, b) => {
                    self.term(a, false);
                    self.term(b, false);
                }
                Tuple::Three(a, b, c) => {
                    self.term(a, false);
                    self.term(b, false);
                    self.term(c, false);
                }
            },
            TypedTermKind::Record(fields) => {
                for field in fields.iter_mut() {
                    self.term(&mut field.value, false);
                }
            }
            TypedTermKind::Update { record, fields } => {
                self.term(record, false);
                for field in fields.iter_mut() {
                    self.term(&mut field.value, false);
                }
            }
            TypedTermKind::Access { record, .. } => self.term(record, false),
        }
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
    use crate::ir::{Body, TypeBinder};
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
            span: NodeSpan::none(),
        }
    }

    fn marked(declaration: &mut Declaration) -> bool {
        mark(declaration, |reference, context| {
            is_declaration(&own(), &[], reference, context)
        });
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
