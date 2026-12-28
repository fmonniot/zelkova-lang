//! Lowers a `case`'s branches into an explicit decision tree, so a backend walks one
//! rather than re-deriving, at emission time, which test distinguishes which branch and
//! what order they run in (`GEN-5`; see `docs/tickets/README.md`'s tombstone row).
//!
//! [`build`] is the pass. It reads a `case`'s branches exactly as
//! [`super::TypedTermKind::Case`] carries them — a `Vec<(TermPattern, Box<TypedTerm>)>`
//! in source order — and answers with the [`Decision`] a backend walks instead.
//! `TypedTermKind::Case`'s own shape does not change: the typer still wants a flat list,
//! to generate one set of constraints per branch, all against the same scrutinee type,
//! with an order that does not matter to it. This is a second, additional view of the
//! same branches, built once a backend is ready to emit them.
//!
//! # A chain, not a table
//!
//! [Conditional evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#conditional-evaluation)
//! tries a `case`'s branches in the order written and commits to the first that
//! matches, never another. [`build`] follows that literally. A [`Decision::Test`] checks
//! one value against one [`Outcome`]: `matched` is the rest of the same branch, and
//! `default` goes on to the branches after it — a chain, not a table grouping every
//! branch that tests the same value into one node. A backend that wants a `switch` can
//! flatten a run of `Test`s on the same occurrence itself.
//!
//! Two branches naming the same constructor, `Cons a _ -> a` then `Cons _ b -> b`, each
//! get a `Test` of their own, the second in the first's `default`. The second is dead —
//! any `Cons` value takes the first — but it is still built: telling that it is dead is
//! not this pass's question, and no phase asks it.
//!
//! # Recursive over a pattern's sub-patterns
//!
//! A branch's pattern is lowered by walking it, and then its sub-patterns, depth first
//! and left to right, each at the [`Occurrence`] that leads to it from the scrutinee. A
//! wildcard tests nothing and binds nothing, and neither does `()`, whose type has
//! one value, nor a constructor pattern that cannot be read as one (a hole), which has no case
//! to test for and is never emitted. A variable binds the value at its occurrence. A tuple tests nothing,
//! since a value of a tuple type is always a tuple, and goes on to its elements; a record
//! pattern tests nothing either, a record having one shape, and goes on to each entry's
//! field by its label, in the order the entries were written. A
//! literal or a constructor is a `Test` at its occurrence; a constructor then goes on
//! to its arguments. Every `Test` on the way down falls back, as its `default`, to the
//! tree for the branches after this one: a pattern that fails part-way through fails as
//! a whole.
//!
//! # A fallback is written once
//!
//! A branch that makes two or more tests has that many places to fall back from and one
//! tree to fall back to. The tree stands once, in a [`Decision::Shared`] around the
//! branch, and each of the branch's tests has [`Decision::Fallback`] as its `default`: go
//! on to that tree. A branch that makes one test holds the tree as that test's `default`,
//! and one that makes none has no use for it. So every branch's body and tests are in the
//! tree at most once, and its size is the *sum* over the branches of their tests. Were the
//! tree for the later branches copied into each `default` instead, the size would be the
//! *product*: sixteen branches over a pair of constructors would come to 2^16 copies of
//! the last fallback.
//!
//! The sharing is a node and not a pointer two parents hold, so whatever walks, compares
//! or prints a [`Decision`] by recursion visits each node once and does not have to know
//! which it has seen. It also has the shape a structured target wants: `branch` is a block
//! and a `Fallback` leaves it, which is a `br` in WebAssembly and in JavaScript is falling
//! off the end of an `if`.
//!
//! A sub-pattern may be any pattern, so a constructor or a literal nested inside another
//! pattern is a `Test` below [`Occurrence::Root`], and a binding may sit any number of
//! steps down. `crates/zelkova-compiler/tests/ir.rs` pins the tree built from source for
//! one; this module's own tests build the patterns by hand, to pin the walk alone.

use crate::name::Name;

use super::{Constructor, LiteralValue, TermPattern, TermPatternKind, Type, TypedTerm};

/// A path to one value reached from a `case`'s scrutinee: the scrutinee itself, or one
/// step inside another occurrence. A pattern nested `n` deep is reached by a path of `n`
/// [`Step`]s.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Occurrence {
    /// The scrutinee itself.
    Root,
    /// The value one step inside another occurrence.
    At(Box<Occurrence>, Step),
}

impl Occurrence {
    /// The occurrence one step further in: `self` is a constructor, a tuple or a record,
    /// and `step` says which of its positions.
    pub fn field(&self, step: Step) -> Occurrence {
        Occurrence::At(Box::new(self.clone()), step)
    }
}

/// One step of an [`Occurrence`]: which sub-value of a constructor, a tuple or a record.
/// A constructor's argument and a tuple's element are counted from zero the way
/// [`Constructor::index`] counts a case; a record's field is named by its label.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Step {
    ConstructorArgument(usize),
    TupleElement(usize),
    /// The field of a record with this label: where a [record
    /// pattern](super::TermPatternKind::Record)'s entry is matched.
    ///
    /// By label and not by position, since a record type is a set of fields with no
    /// order of its own (`typer::Type::Record`); the `ir` module's doc comment, *What
    /// this shape owes WebAssembly*, says which order a positional target reads them in.
    /// Reading one is a backend's to emit: `zelkova_js::emit` writes it as a property read.
    Field(Name),
}

/// The value a [`Decision::Test`] checks for.
#[derive(Debug, Clone, PartialEq)]
pub enum Outcome {
    /// The value was built by this constructor.
    Constructor(Constructor),
    /// The value equals this `Int`, `Float`, `Char`, `String` or `Bool`.
    Literal(LiteralValue),
}

/// One name a [`Decision::Leaf`] binds: the value at `occurrence`, of type `tpe`.
///
/// The type is the solved one the pattern carried. It is here because a backend with
/// more than one representation — WebAssembly's `i64`, `f64` and reference — reads
/// which one a value has off its type, and the leaf gives it no other way back to that
/// type short of working it out again from the scrutinee's.
#[derive(Debug, Clone, PartialEq)]
pub struct Binding {
    pub name: String,
    pub occurrence: Occurrence,
    pub tpe: Type,
}

/// The tree a `case`'s branches lower to: what test distinguishes which branch, in what
/// order they are tried, and the names each leaf binds.
///
/// `'a` is the lifetime of the [`TypedTerm`] the branches were built from: a leaf
/// borrows its branch's body rather than cloning it, since [`TypedTerm`] carries no
/// `Clone` impl. A body appears in at most one leaf (*A fallback is written once*, in this
/// module's doc comment).
///
/// Two trees are equal when they have the same shape and each pair of leaves borrows
/// the *same* body — compared by address, since [`TypedTerm`] has no `PartialEq`. That
/// is the equality a test wants: the leaf is the one built from this branch.
#[derive(Debug, Clone)]
pub enum Decision<'a> {
    /// Check the value at `scrutinee` against `outcome`: `matched` if it is that value,
    /// `default` if it is not. `default` is [`Decision::Fallback`] when the branch this
    /// test belongs to makes another, and the tree for the later branches when it does not.
    Test {
        scrutinee: Occurrence,
        outcome: Outcome,
        matched: Box<Decision<'a>>,
        default: Box<Decision<'a>>,
    },
    /// One branch that makes two or more tests, and the tree for the branches after it,
    /// which each of those tests falls back to: go through `branch`, and on to `fallback`
    /// on reaching a [`Decision::Fallback`] there.
    ///
    /// `branch` is that branch alone: [`Decision::Test`]s down to one [`Decision::Leaf`],
    /// with every `default` a `Fallback` and no `Shared` among them. So a `Fallback`
    /// belongs to the one `Shared` whose `branch` it is in, and needs no name to say so.
    Shared {
        branch: Box<Decision<'a>>,
        fallback: Box<Decision<'a>>,
    },
    /// A test of a [`Decision::Shared`]'s `branch` failed: go on to its `fallback`.
    Fallback,
    /// A branch matched: its bindings, each already named and given the occurrence to
    /// read it from, and its body.
    Leaf {
        bindings: Vec<Binding>,
        body: &'a TypedTerm,
    },
    /// No branch matches.
    ///
    /// [Coverage is checked, so nothing that can reach this leaf
    /// compiles](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#two-outcomes): a `case` with
    /// no branch for some value, and a declaration with no clause for one, are
    /// `exhaustiveness::Error::NonExhaustiveMatch`. The leaf
    /// is still built, after the last test of a `case` that does cover its type, because
    /// the tree is a chain of tests and has no way to know that the last one cannot fail;
    /// an unreachable leaf still has to
    /// [abort](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#when-a-program-aborts) rather
    /// than fall through to whatever follows it, and this is that leaf.
    Fail {
        /// The declaration the `case` was written in: what the description `$abort`
        /// takes (`runtime/js/zelkova.mjs`, added by `GEN-8`) is built from.
        ///
        /// This is whatever [`build`]'s caller passed, not something the tree finds:
        /// nothing in a `case`'s branches says which declaration they sit in, so naming
        /// it is the caller's contract — a backend walking a declaration's body has
        /// that declaration's name at hand. Neither the `$abort` call nor the
        /// description's exact wording is this pass's to write; walking a `Decision`
        /// to build them is `zelkova_js::emit`'s.
        declaration: Name,
    },
}

impl PartialEq for Decision<'_> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (
                Decision::Test {
                    scrutinee,
                    outcome,
                    matched,
                    default,
                },
                Decision::Test {
                    scrutinee: other_scrutinee,
                    outcome: other_outcome,
                    matched: other_matched,
                    default: other_default,
                },
            ) => {
                scrutinee == other_scrutinee
                    && outcome == other_outcome
                    && matched == other_matched
                    && default == other_default
            }
            (
                Decision::Shared { branch, fallback },
                Decision::Shared {
                    branch: other_branch,
                    fallback: other_fallback,
                },
            ) => branch == other_branch && fallback == other_fallback,
            (Decision::Fallback, Decision::Fallback) => true,
            (
                Decision::Leaf { bindings, body },
                Decision::Leaf {
                    bindings: other_bindings,
                    body: other_body,
                },
            ) => bindings == other_bindings && std::ptr::eq(*body, *other_body),
            (
                Decision::Fail { declaration },
                Decision::Fail {
                    declaration: other_declaration,
                },
            ) => declaration == other_declaration,
            _ => false,
        }
    }
}

/// Lower one `case`'s branches, in source order, into the [`Decision`] a backend walks.
///
/// `scrutinee` is the type of the value the `case` matches on — the solved type of
/// [`super::TypedTermKind::Case`]'s own `scrutinee` — which a variable written as a
/// whole branch's pattern binds. `branches` is that `case`'s own, in the same order. And
/// `declaration` names the value the `case` was written inside of, which is what a
/// [`Decision::Fail`] leaf, if the tree needs one, carries (see that field's doc).
pub fn build<'a>(
    scrutinee: &Type,
    branches: &'a [(TermPattern, Box<TypedTerm>)],
    declaration: &Name,
) -> Decision<'a> {
    let fail = Decision::Fail {
        declaration: declaration.clone(),
    };

    branches.iter().rev().fold(fail, |rest, (pattern, body)| {
        let (mut tests, bindings) = lower(scrutinee, pattern);
        let leaf = Decision::Leaf { bindings, body };
        let test = |(scrutinee, outcome), matched, default| Decision::Test {
            scrutinee,
            outcome,
            matched: Box::new(matched),
            default: Box::new(default),
        };

        if tests.len() > 1 {
            let branch = tests.into_iter().rev().fold(leaf, |matched, checked| {
                test(checked, matched, Decision::Fallback)
            });
            Decision::Shared {
                branch: Box::new(branch),
                fallback: Box::new(rest),
            }
        } else {
            match tests.pop() {
                Some(only) => test(only, leaf, rest),
                None => leaf,
            }
        }
    })
}

/// What one branch's `pattern` asks of a value of type `scrutinee`, and what it binds: its
/// tests in the order they are made, and its bindings in the order they are written.
fn lower(scrutinee: &Type, pattern: &TermPattern) -> (Vec<(Occurrence, Outcome)>, Vec<Binding>) {
    let mut tests = Vec::new();
    let mut bindings = Vec::new();
    // The sub-patterns not yet walked, each at its occurrence and with the type of the
    // value there, as a stack whose next entry is its last. So the parts of a pattern are
    // pushed in reverse: the next one walked is the first written.
    let mut pending = vec![(Occurrence::Root, scrutinee.clone(), pattern)];

    while let Some((occurrence, tpe, pattern)) = pending.pop() {
        match &pattern.kind {
            // The unit type has one value, so a value of it always matches `()`: no test,
            // and nothing to bind. A constructor pattern that cannot be read as one (a hole)
            // has no case to test for; no backend emits a tree built from one, since an error
            // stands behind it.
            TermPatternKind::Anything | TermPatternKind::Unit | TermPatternKind::Hole { .. } => {}
            TermPatternKind::Bind(name) => bindings.push(Binding {
                name: name.clone(),
                occurrence,
                tpe,
            }),
            TermPatternKind::Tuple { elements } => {
                let elements: Vec<_> = elements.iter().enumerate().collect();
                for (position, element) in elements.into_iter().rev() {
                    pending.push((
                        occurrence.field(Step::TupleElement(position)),
                        element.tpe.clone(),
                        &element.pattern,
                    ));
                }
            }
            TermPatternKind::Record { fields } => {
                for field in fields.iter().rev() {
                    pending.push((
                        occurrence.field(Step::Field(field.label.clone())),
                        field.value.tpe.clone(),
                        &field.value.pattern,
                    ));
                }
            }
            TermPatternKind::Literal { value, .. } => {
                tests.push((occurrence, Outcome::Literal(value.clone())));
            }
            TermPatternKind::Constructor { ctor, args, .. } => {
                for (position, arg) in args.iter().enumerate().rev() {
                    pending.push((
                        occurrence.field(Step::ConstructorArgument(position)),
                        arg.tpe.clone(),
                        &arg.pattern,
                    ));
                }
                tests.push((occurrence, Outcome::Constructor(ctor.clone())));
            }
        }
    }

    (tests, bindings)
}

#[cfg(test)]
mod tests {
    //! These build each [`TermPattern`] by hand, the shape `typer::translate_pattern`
    //! produces, and pin what [`build`] makes of it with no typer in the way.
    //! `crates/zelkova-compiler/tests/ir.rs` builds the same kind of tree from source.

    use super::*;
    use crate::PackageName;
    use crate::ir::{SubPattern, TypedTermKind};
    use crate::name::QualName;
    use crate::typer::TypeLiteral;
    use zelkova_syntax::position::NodeSpan;
    use zelkova_syntax::tuple::Tuple;

    fn int() -> Type {
        Type::Literal(TypeLiteral::Int)
    }

    fn maybe(of: Type) -> Type {
        Type::Adt(
            QualName::in_module(PackageName::core(), "Maybe", "Maybe"),
            vec![of],
        )
    }

    fn pattern(kind: TermPatternKind) -> TermPattern {
        TermPattern {
            span: NodeSpan::none(),
            kind,
        }
    }

    fn sub(tpe: Type, kind: TermPatternKind) -> SubPattern {
        SubPattern {
            tpe,
            pattern: pattern(kind),
        }
    }

    fn just() -> Constructor {
        Constructor {
            union: QualName::in_module(PackageName::core(), "Maybe", "Maybe"),
            name: Name::new("Just"),
            index: 0,
            arity: 1,
        }
    }

    fn just_pattern(of: Type, arg: SubPattern) -> TermPatternKind {
        TermPatternKind::Constructor {
            ctor: just(),
            adt_args: vec![of],
            args: vec![arg],
        }
    }

    fn body(value: i64) -> Box<TypedTerm> {
        Box::new(TypedTerm {
            span: NodeSpan::none(),
            tpe: int(),
            kind: TypedTermKind::Int(value),
        })
    }

    fn shared<'a>(branch: Decision<'a>, fallback: Decision<'a>) -> Decision<'a> {
        Decision::Shared {
            branch: Box::new(branch),
            fallback: Box::new(fallback),
        }
    }

    /// `Just (Just x) -> 1 ; _ -> 0` on a `Maybe (Maybe Int)`: the inner `Just` is a
    /// `Test` of its own, one step below the root, and `x` is bound two steps down, at the
    /// inner argument's type. Both `Test`s fall back to the wildcard branch's leaf, which
    /// stands once.
    ///
    /// Mutation-checked by having `lower`'s `Constructor` arm bind each argument's
    /// sub-pattern at `occurrence` rather than at `occurrence.field(..)`: the inner
    /// `Test`'s scrutinee comes out as the root, and the assertion goes red.
    #[test]
    fn a_nested_constructor_is_a_test_below_the_root() {
        let inner = sub(
            maybe(int()),
            just_pattern(int(), sub(int(), TermPatternKind::Bind("x".to_string()))),
        );
        let branches = vec![
            (pattern(just_pattern(maybe(int()), inner)), body(1)),
            (pattern(TermPatternKind::Anything), body(0)),
        ];

        let tree = build(&maybe(maybe(int())), &branches, &Name::new("f"));

        let fallback = Decision::Leaf {
            bindings: vec![],
            body: &branches[1].1,
        };
        let argument = Occurrence::Root.field(Step::ConstructorArgument(0));
        assert_eq!(
            tree,
            shared(
                Decision::Test {
                    scrutinee: Occurrence::Root,
                    outcome: Outcome::Constructor(just()),
                    matched: Box::new(Decision::Test {
                        scrutinee: argument.clone(),
                        outcome: Outcome::Constructor(just()),
                        matched: Box::new(Decision::Leaf {
                            bindings: vec![Binding {
                                name: "x".to_string(),
                                occurrence: argument.field(Step::ConstructorArgument(0)),
                                tpe: int(),
                            }],
                            body: &branches[0].1,
                        }),
                        default: Box::new(Decision::Fallback),
                    }),
                    default: Box::new(Decision::Fallback),
                },
                fallback
            )
        );
    }

    /// `(1, y, 2) -> 1 ; _ -> 0` on an `(Int, Int, Int)`: the tuple itself is not
    /// tested, its first and third elements are, in that order, and `y` is bound only
    /// once both tests have passed. The two `Test`s fall back to the wildcard branch's one
    /// leaf.
    ///
    /// Mutation-checked by pushing a tuple's elements onto `lower`'s stack in source
    /// order rather than reversed, so they are walked right to left: the third
    /// element's `Test` then comes first, and the assertion goes red.
    #[test]
    fn literals_inside_a_tuple_are_tested_at_their_elements_left_to_right() {
        let literal = |value| {
            sub(
                int(),
                TermPatternKind::Literal {
                    tpe: int(),
                    value: LiteralValue::Int(value),
                },
            )
        };
        let tuple = TermPatternKind::Tuple {
            elements: Tuple::three(
                literal(1),
                sub(int(), TermPatternKind::Bind("y".to_string())),
                literal(2),
            ),
        };
        let branches = vec![
            (pattern(tuple), body(1)),
            (pattern(TermPatternKind::Anything), body(0)),
        ];

        let tree = build(
            &Type::Tuple(Tuple::three(int(), int(), int())),
            &branches,
            &Name::new("f"),
        );

        let fallback = Decision::Leaf {
            bindings: vec![],
            body: &branches[1].1,
        };
        let element = |position| Occurrence::Root.field(Step::TupleElement(position));
        assert_eq!(
            tree,
            shared(
                Decision::Test {
                    scrutinee: element(0),
                    outcome: Outcome::Literal(LiteralValue::Int(1)),
                    matched: Box::new(Decision::Test {
                        scrutinee: element(2),
                        outcome: Outcome::Literal(LiteralValue::Int(2)),
                        matched: Box::new(Decision::Leaf {
                            bindings: vec![Binding {
                                name: "y".to_string(),
                                occurrence: element(1),
                                tpe: int(),
                            }],
                            body: &branches[0].1,
                        }),
                        default: Box::new(Decision::Fallback),
                    }),
                    default: Box::new(Decision::Fallback),
                },
                fallback
            )
        );
    }
}
