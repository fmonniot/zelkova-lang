//! The walk of a record: what a class's derivation makes of a member at a type that is the
//! head of no instance.
//!
//! [A record is walked field by field, in label
//! order](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-and-derivation), with the bindings its class's
//! derivation supplies. A derived instance for a union or a tuple has those bindings placed in
//! its members by canonicalization (`canonical/derivation.rs`'s `Generated`), where they are
//! checked with it. A record has no instance to be placed in, and which records a program walks
//! is a fact about the types of its uses, so [`specialise`](super::specialise) asks for a walk
//! when a use is at one and this module makes it: the same fold, over the typed bindings of
//! [`ClassDerivation`] rather than the canonical ones.
//!
//! # The shape
//!
//! For a member over two values, `eq : a -> a -> Bool` at `{ a : A, b : B }`, the walk is
//!
//! ```text
//! eq $left $right =
//!   combine (eq $left.a $right.a) (combine (eq $left.b $right.b) matched)
//! ```
//!
//! and for one over one value, `hash : a -> Int`, `combine (hash $value.a) (hash $value.b)`:
//! the fold begins at the first field's answer, which a record always has, since it has at
//! least one field. `differed` and `atConstructor` are never reached, because a record has no
//! constructor positions. The fields are those of the [`Type::Record`], whose map is in label
//! order, so two spellings of a record type are one walk and the order it was written in does
//! not matter.
//!
//! Each `eq $left.a $right.a` is a reference to the class's member that carries the obligation
//! `Eq A`, as any use of a member does. It is not resolved here: the pass that asks for a walk
//! reads the walk's body as it reads any copy, and resolves it at the field's type to an
//! instance's member, to a specialisation, or, for a field that is a record in turn, to the
//! walk of that record.
//!
//! # Placing a binding
//!
//! A binding is *placed*, not called, as
//! [the chapter](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#the-bindings-are-inlined-not-called) says
//! and `Generated` does: its body is copied into the walk with its parameters bound to what the
//! walk hands it. `combine`'s first parameter is bound once, by a `case` of one branch whose
//! scrutinee is the answer for one part, and its second is replaced by the rest of the walk at
//! each place the body names it
//! ([`DEC-24` decision 8](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-24.md#8--combines-first-parameter-is-a-value-and-its-second-is-the-rest-of-the-walk)).
//! Named more than once, a rest that holds another `combine` is a function a `let` binds, and
//! each mention a call of it, for the reason `canonical/derivation.rs` gives under *What the
//! code costs*.
//! The names a placed body binds are replaced by names of its own, `$3$x`, a serial and the
//! name the class wrote: no source file can write a `$`, so no placed binder is ever in the
//! scope of another binding of the same name, and what the rest of the walk names, `$left`,
//! `$right`, `$value` and the extra parameters, cannot be captured.
//!
//! A member whose answer `R` is a function type takes a parameter for each arrow, after the
//! values it walks (`$p1`, `$p2`, …), and the walk ends in an answer that is handed them. An
//! answer another part consumes is a function of its own when the binding that stands for it
//! is written with parameters the walk does not supply, and the IR has a [`Fun`] for it, where
//! `canonical/derivation.rs` writes a `let`.
//!
//! Every application this builds is [`Partial`](Saturation::Partial), which is always safe: a
//! call through a function value takes one argument at a time. A member's own applications are
//! given their saturation by the pass that resolves them.
//!
//! [`Fun`]: TypedTermKind::Fun

use std::collections::HashMap;

use super::{
    Body, CaseForm, ClassDerivation, Declaration, Field, Predicate, Reference, ReferenceKind,
    Saturation, SubPattern, TermPattern, TermPatternKind, TypeBinder, TypedLetTerm, TypedTerm,
    TypedTermKind,
};
use crate::canonical::{ApplyForm, DerivationRole};
use crate::name::QualName;
use crate::typer::Type;
use zelkova_syntax::position::NodeSpan;
use zelkova_syntax::tuple::Tuple;

const LEFT: &str = "$left";
const RIGHT: &str = "$right";
const VALUE: &str = "$value";

/// How many parameters the walk of `record` for `derivation` takes, or `None` when there is
/// no walk to make: the type is not a record, it has no field, or the derivation lacks a
/// binding its fold needs.
pub(super) fn arity(derivation: &ClassDerivation, record: &Type) -> Option<usize> {
    let Type::Record(fields) = record else {
        return None;
    };
    if fields.is_empty() || derivation.binding(DerivationRole::Combine).is_none() {
        return None;
    }
    if derivation.walks_two_values() {
        derivation.binding(DerivationRole::Matched)?;
    }

    let values = if derivation.walks_two_values() { 2 } else { 1 };
    Some(values + arrows(&derivation.result))
}

/// The member of `class` that `derivation` is for, at `record`: a declaration named for the
/// member whose parameters are the values it walks and then one for each arrow of the answer.
///
/// `None` exactly when [`arity`] is. The declaration is written as if in the module that
/// declares the class, so that a reader which carries a copy to another module rebases the
/// names it holds the way it does any copy.
pub(super) fn build(
    class: &QualName,
    derivation: &ClassDerivation,
    record: &Type,
) -> Option<Declaration> {
    let arity = arity(derivation, record)?;
    let Type::Record(fields) = record else {
        return None;
    };
    let combine = &derivation.binding(DerivationRole::Combine)?.body;
    let two = derivation.walks_two_values();

    let mut walk = Walker {
        span: derivation.span,
        serial: 0,
        replaced: 0,
    };

    let result = derivation.result.clone();
    let mut parameters: Vec<TypeBinder> = if two {
        vec![
            TypeBinder::new(LEFT.to_owned(), record.clone()),
            TypeBinder::new(RIGHT.to_owned(), record.clone()),
        ]
    } else {
        vec![TypeBinder::new(VALUE.to_owned(), record.clone())]
    };

    let mut extra_types = Vec::new();
    let mut after = &result;
    while let Type::Fun {
        param_tpe,
        return_tpe,
    } = after
    {
        extra_types.push(param_tpe.as_ref().clone());
        after = return_tpe;
    }
    let answer = after.clone();
    for (index, tpe) in extra_types.into_iter().enumerate() {
        parameters.push(TypeBinder::new(format!("$p{}", index + 1), tpe));
    }
    let extras: Vec<TypedTerm> = parameters[parameters.len() - arrows(&result)..]
        .iter()
        .map(|parameter| walk.local(&parameter.name, parameter.tpe.clone()))
        .collect();

    let member = class.sibling(&derivation.member);
    let mut parts: Vec<Part> = Vec::new();
    for (label, field) in fields {
        let call = |term: TypedTerm| -> TypedTerm {
            let mut function_type = result.clone();
            function_type = Type::Fun {
                param_tpe: Box::new(field.clone()),
                return_tpe: Box::new(function_type),
            };
            if two {
                function_type = Type::Fun {
                    param_tpe: Box::new(field.clone()),
                    return_tpe: Box::new(function_type),
                };
            }
            let reference = walk.term(
                function_type,
                TypedTermKind::Identifier {
                    reference: Reference {
                        name: format!("{}:{}", member.package(), member.to_name()),
                        kind: ReferenceKind::TopLevel(member.clone()),
                    },
                    context: vec![Predicate {
                        class: class.clone(),
                        tpe: field.clone(),
                    }],
                },
            );
            walk.apply(reference, term)
        };

        let read = |of: &str| -> TypedTerm {
            let record_term = walk.local(of, record.clone());
            walk.term(
                field.clone(),
                TypedTermKind::Access {
                    record: Box::new(record_term),
                    label: label.clone(),
                    label_span: walk.span,
                },
            )
        };

        let first = call(read(if two { LEFT } else { VALUE }));
        parts.push(Part::Plain(Box::new(if two {
            walk.apply(first, read(RIGHT))
        } else {
            first
        })));
    }
    if two {
        parts.push(Part::Placed(
            &derivation.binding(DerivationRole::Matched)?.body,
        ));
    }

    let expression = walk.fold(combine, parts, extras);

    let mut tpe = result;
    for parameter in parameters
        .iter()
        .take(arity - arrows(&derivation.result))
        .rev()
    {
        tpe = Type::Fun {
            param_tpe: Box::new(parameter.tpe.clone()),
            return_tpe: Box::new(tpe),
        };
    }

    Some(Declaration {
        name: derivation.member.clone(),
        arity,
        tpe,
        context: Vec::new(),
        body: Some(Body {
            parameters,
            expression: TypedTerm {
                span: expression.span,
                tpe: answer,
                kind: expression.kind,
            },
        }),
        spans: derivation.span.into(),
    })
}

/// How many arrows a type has along its right: how many parameters an answer of this type is
/// applied to before it is not a function.
fn arrows(tpe: &Type) -> usize {
    let mut count = 0;
    let mut rest = tpe;
    while let Type::Fun { return_tpe, .. } = rest {
        count += 1;
        rest = return_tpe;
    }
    count
}

/// The type of `tpe` applied to `count` arguments.
fn after(tpe: &Type, count: usize) -> Type {
    let mut rest = tpe;
    for _ in 0..count {
        match rest {
            Type::Fun { return_tpe, .. } => rest = return_tpe,
            _ => break,
        }
    }
    rest.clone()
}

/// One answer of a walk before it is folded: a term already built, or a binding of the
/// derivation and the arguments the walk hands it, none for `matched`.
enum Part<'a> {
    Plain(Box<TypedTerm>),
    Placed(&'a Body),
}

/// What a placed body's names stand for: the fresh name each local the body bound has, and
/// the one local that is replaced by a term.
#[derive(Clone, Default)]
struct Scope {
    renames: HashMap<String, String>,
    /// The second parameter of `combine`, and what is written for it: the rest of the walk,
    /// or a call of the function that holds it.
    replaced: Option<(String, TypedTerm)>,
}

impl Scope {
    /// `name`, bound again from here on, to `fresh`.
    fn rename(&mut self, name: &str, fresh: String) {
        self.renames.insert(name.to_owned(), fresh);
        // What a binder binds is what the name means now, and not what it replaced.
        if matches!(&self.replaced, Some((replaced, _)) if replaced == name) {
            self.replaced = None;
        }
    }
}

/// What `combine`'s second parameter stands for at one step of the fold.
enum Rest {
    /// The last part, which ends the walk and holds no other `combine`.
    Last(TypedTerm),
    /// The `combine` of every later part.
    Folded(TypedTerm),
}

impl Rest {
    fn into_term(self) -> TypedTerm {
        match self {
            Rest::Last(term) | Rest::Folded(term) => term,
        }
    }
}

struct Walker {
    /// Where `derived member` was written: the span of every node this builds.
    span: NodeSpan,
    /// How many fresh names the walk has used.
    serial: usize,
    /// How many mentions of the local a [`Scope`] replaces [`Walker::rewrite`] has met, which
    /// [`Walker::mentions`] reads.
    replaced: usize,
}

impl Walker {
    // ── Building terms ───────────────────────────────────────────────────────

    fn term(&self, tpe: Type, kind: TypedTermKind) -> TypedTerm {
        TypedTerm {
            span: self.span,
            tpe,
            kind,
        }
    }

    fn local(&self, name: &str, tpe: Type) -> TypedTerm {
        self.term(
            tpe,
            TypedTermKind::Identifier {
                reference: Reference::local(name),
                context: Vec::new(),
            },
        )
    }

    fn apply(&self, fun: TypedTerm, arg: TypedTerm) -> TypedTerm {
        let tpe = after(&fun.tpe, 1);
        self.term(
            tpe,
            TypedTermKind::Apply {
                fun: Box::new(fun),
                arg: Box::new(arg),
                saturation: Saturation::Partial,
                self_tail_call: false,
                form: ApplyForm::Call,
            },
        )
    }

    fn apply_all(&self, function: TypedTerm, arguments: Vec<TypedTerm>) -> TypedTerm {
        arguments.into_iter().fold(function, |function, argument| {
            self.apply(function, argument)
        })
    }

    /// A name for one binder a placed body introduces: `$` and a serial, then the name the
    /// class wrote — `$3$x`.
    fn fresh(&mut self, original: &str) -> String {
        let serial = self.serial;
        self.serial += 1;
        format!("${}${}", serial, original)
    }

    /// `body` under one `case` of one branch for each of `bound`, the first outermost: a name
    /// bound once, to the term it was given, which is evaluated where the `case` is.
    fn bind(&self, bound: Vec<(String, Type, TypedTerm)>, body: TypedTerm) -> TypedTerm {
        bound
            .into_iter()
            .rev()
            .fold(body, |body, (name, _, scrutinee)| {
                let tpe = body.tpe.clone();
                self.term(
                    tpe,
                    TypedTermKind::Case {
                        scrutinee: Box::new(scrutinee),
                        branches: vec![(
                            TermPattern {
                                span: self.span,
                                kind: TermPatternKind::Bind(name),
                            },
                            Box::new(body),
                        )],
                        form: CaseForm::Expression,
                    },
                )
            })
    }

    /// A function of one parameter for each of `types`, which `build` is given the references
    /// to and writes the body of. With none it is what `build` writes.
    fn lambda(
        &mut self,
        types: Vec<Type>,
        build: impl FnOnce(&mut Walker, Vec<TypedTerm>) -> TypedTerm,
    ) -> TypedTerm {
        if types.is_empty() {
            return build(self, Vec::new());
        }

        let names: Vec<String> = types.iter().map(|_| self.fresh("extra")).collect();
        let references: Vec<TypedTerm> = names
            .iter()
            .zip(&types)
            .map(|(name, tpe)| self.local(name, tpe.clone()))
            .collect();
        let body = build(self, references);

        names
            .into_iter()
            .zip(types)
            .rev()
            .fold(body, |body, (name, tpe)| {
                let function = Type::Fun {
                    param_tpe: Box::new(tpe.clone()),
                    return_tpe: Box::new(body.tpe.clone()),
                };
                self.term(
                    function,
                    TypedTermKind::Fun {
                        param: TypeBinder::new(name, tpe),
                        body: Box::new(body),
                    },
                )
            })
    }

    // ── The fold ─────────────────────────────────────────────────────────────

    /// `combine` folded over `parts`, right-nested: `combine p0 (combine p1 (… pn))`, with the
    /// last part standing for the rest of the walk where the one before it asks for it.
    ///
    /// The walk ends in the outermost `combine`, so that one is saturated with `extras`, the
    /// parameters the member takes beyond its values. Every other part is an `R` that
    /// something else consumes, and is placed as the value it is. The rests that are functions
    /// ([`Walker::place_combine`]) are each bound by a `let` around the whole of it, the last of
    /// the walk outermost, since each calls the one after it.
    fn fold(&mut self, combine: &Body, mut parts: Vec<Part>, extras: Vec<TypedTerm>) -> TypedTerm {
        // A record has a field, and the caller refused one that has none.
        let last = match parts.pop() {
            Some(last) => last,
            None => return self.term(Type::Unit, TypedTermKind::Unit),
        };
        if parts.is_empty() {
            return self.saturated(last, extras);
        }

        let mut functions = Vec::new();
        let mut rest = Rest::Last(self.value_of(last));
        while parts.len() > 1 {
            if let Some(part) = parts.pop() {
                let answer = self.value_of(part);
                rest = Rest::Folded(self.combine_value(combine, answer, rest, &mut functions));
            }
        }
        let walk = match parts.pop() {
            Some(first) => {
                let answer = self.value_of(first);
                self.place_combine(combine, answer, rest, extras, &mut functions)
            }
            None => rest.into_term(),
        };

        functions.into_iter().rev().fold(walk, |walk, function| {
            self.term(
                walk.tpe.clone(),
                TypedTermKind::Let {
                    groups: vec![vec![function]],
                    body: Box::new(walk),
                },
            )
        })
    }

    /// `part` as an `R`: a function when `R` is one, however many parameters its binding was
    /// written with.
    fn value_of(&mut self, part: Part) -> TypedTerm {
        match part {
            Part::Plain(term) => *term,
            Part::Placed(binding) => {
                let missing: Vec<Type> = binding
                    .parameters
                    .iter()
                    .map(|parameter| parameter.tpe.clone())
                    .collect();
                self.lambda(missing, |walk, parameters| walk.place(binding, parameters))
            }
        }
    }

    /// `part` applied to `extras`, the answer the walk ends at.
    fn saturated(&mut self, part: Part, extras: Vec<TypedTerm>) -> TypedTerm {
        match part {
            Part::Plain(term) => self.apply_all(*term, extras),
            Part::Placed(binding) => self.place(binding, extras),
        }
    }

    /// `combine` placed as an `R`, for the answer and rest it is given.
    fn combine_value(
        &mut self,
        combine: &Body,
        answer: TypedTerm,
        rest: Rest,
        functions: &mut Vec<TypedLetTerm>,
    ) -> TypedTerm {
        let missing: Vec<Type> = combine
            .parameters
            .iter()
            .skip(2)
            .map(|parameter| parameter.tpe.clone())
            .collect();
        self.lambda(missing, |walk, parameters| {
            walk.place_combine(combine, answer, rest, parameters, functions)
        })
    }

    // ── Placing a binding ────────────────────────────────────────────────────

    /// `binding` placed for `arguments`: each parameter bound, by a `case` of one branch, to
    /// the argument it receives, and any argument beyond the parameters applied to the body.
    ///
    /// Every parameter the binding was written with is given an argument: one that is not is
    /// an `R` the caller builds with [`Walker::lambda`].
    fn place(&mut self, binding: &Body, arguments: Vec<TypedTerm>) -> TypedTerm {
        let mut scope = Scope::default();
        let mut arguments = arguments.into_iter();
        let mut bound = Vec::new();
        for parameter in &binding.parameters {
            let Some(argument) = arguments.next() else {
                break;
            };
            let fresh = self.fresh(&parameter.name);
            scope.rename(&parameter.name, fresh.clone());
            bound.push((fresh, parameter.tpe.clone(), argument));
        }

        let body = self.rewrite(&binding.expression, &scope);
        let applied = self.apply_all(body, arguments.collect());
        self.bind(bound, applied)
    }

    /// `combine` placed for the answer to one part, the rest of the walk, and the `extras`
    /// the member takes beyond its values.
    ///
    /// The first parameter is bound once, to the answer. The second is replaced by the rest,
    /// wherever the body names it and nowhere else, so that the rest is evaluated where the
    /// body reaches it. A parameter after those is bound to the next of `extras`, and an
    /// extra beyond the parameters is applied to the body. A binding written with fewer
    /// parameters than the answer and the rest is applied to what it did not bind, which
    /// makes the rest an argument as a call would.
    ///
    /// Where the body names its second parameter more than once and the rest is itself a
    /// `combine`, the rest is written once, as the body of a function of no arguments that is
    /// added to `functions` for [`Walker::fold`] to bind, and each mention is a call of it, as
    /// `Generated::place_combine` has it.
    fn place_combine(
        &mut self,
        combine: &Body,
        answer: TypedTerm,
        rest: Rest,
        extras: Vec<TypedTerm>,
        functions: &mut Vec<TypedLetTerm>,
    ) -> TypedTerm {
        let mut scope = Scope::default();

        match combine.parameters.as_slice() {
            [] => {
                let placed = self.rewrite(&combine.expression, &scope);
                self.apply_all(placed, [vec![answer, rest.into_term()], extras].concat())
            }
            [first] => {
                let fresh = self.fresh(&first.name);
                scope.rename(&first.name, fresh.clone());
                let placed = self.rewrite(&combine.expression, &scope);
                let applied = self.apply_all(placed, [vec![rest.into_term()], extras].concat());
                self.bind(vec![(fresh, first.tpe.clone(), answer)], applied)
            }
            [first, second, after @ ..] => {
                let fresh = self.fresh(&first.name);
                scope.rename(&first.name, fresh.clone());
                let mut bound = vec![(fresh, first.tpe.clone(), answer)];

                // The second parameter names nothing in scope: where the body names it, the
                // rest of the walk is there.
                let written = match rest {
                    Rest::Folded(rest) if self.mentions(&combine.expression, &second.name) > 1 => {
                        let function = Type::Fun {
                            param_tpe: Box::new(Type::Unit),
                            return_tpe: Box::new(rest.tpe.clone()),
                        };
                        let binder = TypeBinder::new(self.fresh("rest"), function.clone());
                        let call = self.apply(
                            self.local(&binder.name, function.clone()),
                            self.term(Type::Unit, TypedTermKind::Unit),
                        );
                        let value = self.term(
                            function,
                            TypedTermKind::Fun {
                                param: TypeBinder::new("_".to_owned(), Type::Unit),
                                body: Box::new(rest),
                            },
                        );
                        functions.push(TypedLetTerm {
                            binder,
                            annotation: None,
                            value,
                        });
                        call
                    }
                    rest => rest.into_term(),
                };
                scope.replaced = Some((second.name.clone(), written));

                let mut extras = extras.into_iter();
                for parameter in after {
                    let Some(extra) = extras.next() else {
                        break;
                    };
                    let fresh = self.fresh(&parameter.name);
                    scope.rename(&parameter.name, fresh.clone());
                    bound.push((fresh, parameter.tpe.clone(), extra));
                }

                let placed = self.rewrite(&combine.expression, &scope);
                let applied = self.apply_all(placed, extras.collect());
                self.bind(bound, applied)
            }
        }
    }

    // ── Rewriting a placed body ──────────────────────────────────────────────

    /// How many times `body` names the local `name`, a mention of another local that shadows
    /// it left out: `body` is rewritten to count them, and the names that took are given back.
    fn mentions(&mut self, body: &TypedTerm, name: &str) -> usize {
        let (serial, before) = (self.serial, self.replaced);
        let scope = Scope {
            replaced: Some((name.to_owned(), self.term(Type::Unit, TypedTermKind::Unit))),
            ..Scope::default()
        };
        self.rewrite(body, &scope);
        self.serial = serial;

        self.replaced - before
    }

    /// `term` as it is placed here: every name it binds is a fresh one, a local `scope` renames
    /// is the name it is renamed to, and a reference to the local `scope` replaces is the term
    /// it replaces it with. Every node keeps the span and type it was checked with.
    fn rewrite(&mut self, term: &TypedTerm, scope: &Scope) -> TypedTerm {
        let kind = match &term.kind {
            TypedTermKind::Identifier { reference, context } => {
                if reference.kind == ReferenceKind::Local {
                    if let Some((replaced, with)) = &scope.replaced
                        && replaced == &reference.name
                    {
                        self.replaced += 1;
                        return with.clone();
                    }
                    let name = scope
                        .renames
                        .get(&reference.name)
                        .cloned()
                        .unwrap_or_else(|| reference.name.clone());
                    TypedTermKind::Identifier {
                        reference: Reference::local(name),
                        context: context.clone(),
                    }
                } else {
                    TypedTermKind::Identifier {
                        reference: reference.clone(),
                        context: context.clone(),
                    }
                }
            }
            TypedTermKind::Apply {
                fun,
                arg,
                saturation,
                self_tail_call,
                form,
            } => TypedTermKind::Apply {
                fun: Box::new(self.rewrite(fun, scope)),
                arg: Box::new(self.rewrite(arg, scope)),
                saturation: *saturation,
                self_tail_call: *self_tail_call,
                form: *form,
            },
            TypedTermKind::Fun { param, body } => {
                let mut inner = scope.clone();
                let fresh = self.fresh(&param.name);
                inner.rename(&param.name, fresh.clone());
                TypedTermKind::Fun {
                    param: TypeBinder::new(fresh, param.tpe.clone()),
                    body: Box::new(self.rewrite(body, &inner)),
                }
            }
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => TypedTermKind::If {
                cond: Box::new(self.rewrite(cond, scope)),
                true_branch: Box::new(self.rewrite(true_branch, scope)),
                false_branch: Box::new(self.rewrite(false_branch, scope)),
            },
            // A `let` binds its names in all of its bindings and in its body at once, so every
            // name is renamed before any of them is rewritten.
            TypedTermKind::Let { groups, body } => {
                let mut inner = scope.clone();
                let mut names: Vec<Vec<String>> = Vec::new();
                for group in groups {
                    let mut fresh_names = Vec::new();
                    for binding in group {
                        let fresh = self.fresh(&binding.binder.name);
                        inner.rename(&binding.binder.name, fresh.clone());
                        fresh_names.push(fresh);
                    }
                    names.push(fresh_names);
                }

                let groups = groups
                    .iter()
                    .zip(names)
                    .map(|(group, names)| {
                        group
                            .iter()
                            .zip(names)
                            .map(|(binding, name)| TypedLetTerm {
                                binder: TypeBinder::new(name, binding.binder.tpe.clone()),
                                annotation: binding.annotation,
                                value: self.rewrite(&binding.value, &inner),
                            })
                            .collect()
                    })
                    .collect();

                TypedTermKind::Let {
                    groups,
                    body: Box::new(self.rewrite(body, &inner)),
                }
            }
            TypedTermKind::Tuple(tuple) => TypedTermKind::Tuple(match tuple {
                Tuple::Two(a, b) => Tuple::two(self.rewrite(a, scope), self.rewrite(b, scope)),
                Tuple::Three(a, b, c) => Tuple::three(
                    self.rewrite(a, scope),
                    self.rewrite(b, scope),
                    self.rewrite(c, scope),
                ),
            }),
            TypedTermKind::Case {
                scrutinee,
                branches,
                form,
            } => TypedTermKind::Case {
                scrutinee: Box::new(self.rewrite(scrutinee, scope)),
                branches: branches
                    .iter()
                    .map(|(pattern, body)| {
                        // A branch binds its own names, which shadow what the scope renames
                        // or replaces.
                        let mut inner = scope.clone();
                        let pattern = self.rewrite_pattern(pattern, &mut inner);
                        (pattern, Box::new(self.rewrite(body, &inner)))
                    })
                    .collect(),
                form: *form,
            },
            TypedTermKind::Record(fields) => {
                TypedTermKind::Record(self.rewrite_fields(fields, scope))
            }
            TypedTermKind::Update { record, fields } => TypedTermKind::Update {
                record: Box::new(self.rewrite(record, scope)),
                fields: self.rewrite_fields(fields, scope),
            },
            TypedTermKind::Access {
                record,
                label,
                label_span,
            } => TypedTermKind::Access {
                record: Box::new(self.rewrite(record, scope)),
                label: label.clone(),
                label_span: *label_span,
            },
            kind @ (TypedTermKind::Int(_)
            | TypedTermKind::Char(_)
            | TypedTermKind::String(_)
            | TypedTermKind::Float(_)
            | TypedTermKind::Unit
            | TypedTermKind::Hole
            | TypedTermKind::Accessor { .. }) => kind.clone(),
        };

        TypedTerm {
            span: term.span,
            tpe: term.tpe.clone(),
            kind,
        }
    }

    fn rewrite_fields(
        &mut self,
        fields: &[Field<TypedTerm>],
        scope: &Scope,
    ) -> Vec<Field<TypedTerm>> {
        fields
            .iter()
            .map(|field| Field {
                label: field.label.clone(),
                label_span: field.label_span,
                value: self.rewrite(&field.value, scope),
            })
            .collect()
    }

    /// `pattern` as a placed body binds it: every variable is a fresh one, which `scope` now
    /// maps the written name to.
    fn rewrite_pattern(&mut self, pattern: &TermPattern, scope: &mut Scope) -> TermPattern {
        let kind = match &pattern.kind {
            TermPatternKind::Bind(name) => {
                let fresh = self.fresh(name);
                scope.rename(name, fresh.clone());
                TermPatternKind::Bind(fresh)
            }
            TermPatternKind::Constructor {
                ctor,
                adt_args,
                args,
            } => TermPatternKind::Constructor {
                ctor: ctor.clone(),
                adt_args: adt_args.clone(),
                args: args
                    .iter()
                    .map(|arg| self.rewrite_sub(arg, scope))
                    .collect(),
            },
            TermPatternKind::Tuple { elements } => TermPatternKind::Tuple {
                elements: match elements {
                    Tuple::Two(a, b) => {
                        let a = self.rewrite_sub(a, scope);
                        let b = self.rewrite_sub(b, scope);
                        Tuple::two(a, b)
                    }
                    Tuple::Three(a, b, c) => {
                        let a = self.rewrite_sub(a, scope);
                        let b = self.rewrite_sub(b, scope);
                        let c = self.rewrite_sub(c, scope);
                        Tuple::three(a, b, c)
                    }
                },
            },
            TermPatternKind::Hole { args } => TermPatternKind::Hole {
                args: args
                    .iter()
                    .map(|arg| self.rewrite_sub(arg, scope))
                    .collect(),
            },
            TermPatternKind::Record { fields } => TermPatternKind::Record {
                fields: fields
                    .iter()
                    .map(|field| Field {
                        label: field.label.clone(),
                        label_span: field.label_span,
                        value: self.rewrite_sub(&field.value, scope),
                    })
                    .collect(),
            },
            kind @ (TermPatternKind::Anything
            | TermPatternKind::Unit
            | TermPatternKind::Literal { .. }) => kind.clone(),
        };

        TermPattern {
            span: pattern.span,
            kind,
        }
    }

    fn rewrite_sub(&mut self, sub: &SubPattern, scope: &mut Scope) -> SubPattern {
        SubPattern {
            tpe: sub.tpe.clone(),
            pattern: self.rewrite_pattern(&sub.pattern, scope),
        }
    }
}
