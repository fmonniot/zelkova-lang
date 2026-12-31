//! Which calls are self tail calls: the calls [the
//! chapter](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#recursion-and-tail-calls) promises run
//! in constant stack.
//!
//! [`mark`] walks one declaration's body carrying whether the node it is visiting is in tail
//! position. It is in tail position at the body and stays so by the chapter's four rules and
//! no others: to both arms of an `if`, to every branch body of a `case`, and to the
//! expression after `in` of a `let`, each when the node itself is in tail position. Every
//! other child — an argument, the function an argument is applied to, an operand (which is an
//! argument of the operator's function), a scrutinee, an `if`'s condition, a `let` binding's
//! value, a field — is visited out of tail position. A function a `let` binds is walked as a
//! function of its own, [below](#a-function-a-let-binds). A `case` the translation built for a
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
//! The walk starts again at each function a `let` binds, at any depth: a binding whose value
//! begins with [`Fun`](TypedTermKind::Fun)s, as many parameters as [`local_function`] counts.
//! The body under them is in tail position of that function, and what is marked there is a
//! call of that binding's name that supplies exactly that many arguments. Such a head is a
//! [`Local`](ReferenceKind::Local) reference, which is what tells the mark apart from one of
//! the declaration's: a marked call with a local head is of the `let`-bound function of that
//! name in scope, and every other one is of the declaration. A name bound again, by a
//! parameter, a pattern or an inner `let`, is no longer the function. A call of the
//! declaration, of an outer `let`-bound function or of another binding of the same `let` is
//! not marked, and neither is a call inside a lambda. A local's node is
//! [`Partial`](Saturation::Partial), since the typer records no arity for one.
//!
//! The arity counts a lambda that is the whole of a binding's value, so `go x = \y -> …` is
//! the function of two parameters that `go x y = …` is, as a backend emits it.
//!
//! ## A function that takes nothing
//!
//! One `let`-bound function can also be jumped to from the function around it: the only
//! binding of a `let` that is in tail position, written with the one parameter `_`. Applied to
//! `()` in tail position in the expression after `in`, its value is that of the function
//! around it, so its body is in tail position of that function too. Where the body holds a
//! marked call of that function, or a jump to one further out, the calls that reach it this
//! way are marked as well, and are jumps to that body. The function around it is the
//! declaration or a `let`-bound function, whichever the `let` is written in.
//!
//! A binding that calls itself in tail position is not jumped to. It is a loop of its own,
//! and a call it makes to the function around it is a call, as for any `let`-bound function.
//! Its calls of itself are read in its own body alone: one written in the body of a function
//! it binds is not marked, though that function is one it jumps to.
//!
//! A derived member whose `combine` names the rest of the walk more than once is made of
//! functions that are jumped to (`Generated::place_combine`), so one that ends in its last
//! argument's own answer is a loop however often `combine` names the rest.
//!
//! Any other use of such a function is a call, and the marks in its body are not for it: they
//! hold where a marked call jumps to that body, and nowhere else.

use super::{
    Body, Predicate, Reference, ReferenceKind, Saturation, TermPattern, TermPatternKind,
    TypedLetTerm, TypedTerm, TypedTermKind,
};
use crate::name::QualName;
use zelkova_syntax::tuple::Tuple;

/// Set the self-tail-call mark of every [`Apply`](TypedTermKind::Apply) in `body`: true
/// where the node is a saturated call in tail position of the function whose body it is in,
/// the declaration or a `let`-bound function, or a jump to the body of a function a `let`
/// binds; false everywhere else.
///
/// `is_self` is handed the reference at the head of a spine and the context the use carries,
/// and says whether it names the declaration whose body this is. See the module's
/// documentation for the answers it is given.
pub(super) fn mark(body: &mut Body, is_self: impl Fn(&Reference, &[Predicate]) -> bool) {
    let walk = Walk { is_self };
    let scope = Scope {
        declaration: true,
        ..Scope::default()
    };
    walk.term(&mut body.expression, true, &scope);
}

/// The parameters and the body of the function a `let` binding's `value` is, and no
/// parameters for a value that is not a function: the source names of the [`Fun`]s the value
/// begins with, whether the binding wrote them as parameters or as a lambda's.
///
/// It stops ahead of a name that is already a parameter, since a JavaScript function's may not
/// repeat: `f x = \x -> x` is a function of one parameter that answers with a lambda.
///
/// [`Fun`]: TypedTermKind::Fun
pub fn local_function(value: &TypedTerm) -> (Vec<&str>, &TypedTerm) {
    let mut parameters: Vec<&str> = Vec::new();
    let mut rest = value;
    while let TypedTermKind::Fun { param, body } = &rest.kind {
        let name = param.name.as_str();
        if name != "_" && parameters.contains(&name) {
            break;
        }
        parameters.push(name);
        rest = body;
    }
    (parameters, rest)
}

/// The functions a call in tail position may be marked for.
#[derive(Clone, Default)]
struct Scope<'a> {
    /// Whether the function whose body is walked is the declaration.
    declaration: bool,
    /// The `let`-bound function whose body is walked, by name, with its arity.
    local: Option<(&'a str, usize)>,
    /// The functions taking nothing that a call in tail position jumps to.
    jumps: Vec<&'a str>,
    /// The function taking nothing whose body is being walked to see whether it can be
    /// jumped to, a call of which is a call of itself.
    candidate: Option<&'a str>,
}

impl<'a> Scope<'a> {
    /// `self` without the names `bound` says are bound again. The declaration is read by a
    /// top-level reference, which nothing shadows.
    fn without(&self, bound: impl Fn(&str) -> bool) -> Scope<'a> {
        Scope {
            declaration: self.declaration,
            local: self.local.filter(|(name, _)| !bound(name)),
            jumps: self
                .jumps
                .iter()
                .filter(|name| !bound(name))
                .copied()
                .collect(),
            candidate: self.candidate.filter(|name| !bound(name)),
        }
    }
}

/// Which calls a walk has marked on a path to a term's value.
#[derive(Clone, Copy, Default)]
struct Marks {
    /// A call of the function whose body is walked, or a jump.
    enclosing: bool,
    /// A call of [`Scope::candidate`].
    own: bool,
}

impl Marks {
    fn or(self, other: Marks) -> Marks {
        Marks {
            enclosing: self.enclosing || other.enclosing,
            own: self.own || other.own,
        }
    }
}

struct Walk<F> {
    is_self: F,
}

impl<F: Fn(&Reference, &[Predicate]) -> bool> Walk<F> {
    /// Visit `term`, which is not in tail position.
    fn off(&self, term: &mut TypedTerm) {
        self.term(term, false, &Scope::default());
    }

    /// Visit `term`, which is in tail position when `tail` is, and answer which calls were
    /// marked on a path to its value.
    fn term(&self, term: &mut TypedTerm, tail: bool, scope: &Scope) -> Marks {
        let marked = if tail {
            Marks {
                enclosing: (scope.declaration && self.is_self_call(term))
                    || scope
                        .local
                        .is_some_and(|(name, arity)| applies(term, name, arity))
                    || jumps(term, &scope.jumps),
                own: scope.candidate.is_some_and(|name| applies(term, name, 1)),
            }
        } else {
            Marks::default()
        };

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
                *self_tail_call = marked.enclosing || marked.own;
                self.off(fun);
                self.off(arg);
            }
            // A function value's body is evaluated when the value is applied, not as the
            // function's value, so a call in it is never a tail call of it. `peel` has taken
            // off the declaration's own parameters, and `function` a `let`-bound one's, so a
            // `Fun` here is a lambda.
            TypedTermKind::Fun { body, .. } => self.off(body),
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                self.off(cond);
                let when_true = self.term(true_branch, tail, scope);
                let when_false = self.term(false_branch, tail, scope);
                return when_true.or(when_false);
            }
            TypedTermKind::Let { groups, body } => {
                let jumped_to;
                match taking_nothing(groups) {
                    Some((name, value)) if tail => {
                        let mut inner = scope.without(|bound| bound == name);
                        inner.candidate = Some(name);
                        let marks = self.term(value, true, &inner);
                        jumped_to = (marks.enclosing && !marks.own).then(|| name.to_owned());
                        if marks.own && marks.enclosing {
                            // A loop of its own: walk it again as one, which unmarks its
                            // calls of the function around it.
                            let own = Scope {
                                local: Some((name, 1)),
                                ..Scope::default()
                            };
                            self.term(value, true, &own);
                        }
                    }
                    _ => {
                        jumped_to = None;
                        for binding in groups.iter_mut().flatten() {
                            self.function(&binding.binder.name, &mut binding.value);
                        }
                    }
                }

                let mut scope =
                    scope.without(|name| groups.iter().flatten().any(|b| b.binder.name == name));
                if let Some(name) = &jumped_to {
                    scope.jumps.push(name);
                }
                return self.term(body, tail, &scope);
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                ..
            } => {
                self.off(scrutinee);
                let mut any = Marks::default();
                for (pattern, branch) in branches.iter_mut() {
                    let scope = scope.without(|name| binds(pattern, name));
                    any = any.or(self.term(branch, tail, &scope));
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

    /// Visit `value`, which a `let` binds to `name`: as a function of its own when it is a
    /// function, and as a term out of tail position when it is not.
    fn function(&self, name: &str, value: &mut TypedTerm) {
        let (parameters, _) = local_function(value);
        let arity = parameters.len();
        if arity == 0 {
            return self.off(value);
        }
        let scope = Scope {
            local: (!parameters.contains(&name)).then_some((name, arity)),
            ..Scope::default()
        };

        self.under(value, arity, &scope);
    }

    /// Visit what stands under the first `parameters` [`Fun`](TypedTermKind::Fun)s of `term`,
    /// which is in tail position of the function they are the parameters of.
    fn under(&self, term: &mut TypedTerm, parameters: usize, scope: &Scope) {
        match &mut term.kind {
            TypedTermKind::Fun { body, .. } if parameters > 0 => {
                self.under(body, parameters - 1, scope)
            }
            _ => {
                self.term(term, true, scope);
            }
        }
    }

    /// Whether `term` is a saturated call to the declaration `is_self` accepts. Tail position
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
    if local_function(&binding.value).0 != ["_"] {
        return None;
    }
    match &mut binding.value.kind {
        TypedTermKind::Fun { body, .. } => Some((&binding.binder.name, body)),
        _ => None,
    }
}

/// Whether `term` applies the local `name` to `arity` arguments, neither more nor fewer.
fn applies(term: &TypedTerm, name: &str, arity: usize) -> bool {
    let mut supplied = 0;
    let mut head = term;
    while let TypedTermKind::Apply { fun, .. } = &head.kind {
        supplied += 1;
        head = fun;
    }
    supplied == arity
        && matches!(
            &head.kind,
            TypedTermKind::Identifier { reference, .. }
                if reference.kind == ReferenceKind::Local && reference.name == name
        )
}

/// Whether `term` applies one of `targets` to `()` and to nothing else.
fn jumps(term: &TypedTerm, targets: &[&str]) -> bool {
    matches!(&term.kind, TypedTermKind::Apply { arg, .. } if matches!(arg.kind, TypedTermKind::Unit))
        && targets.iter().any(|target| applies(term, target, 1))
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
