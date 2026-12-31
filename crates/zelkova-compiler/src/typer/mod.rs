//! This module contains the type checker pass of the language
//!
//! It works with the source AST and will perform two jobs:
//! - type checks the different declarations and expression
//! - infer the types when not declared in the source
//!
//! I have no idea how that works; so bear with me while I explore
//! the space, make mistake and (hopefully) learn something :)
//!
//! Some papers on type inference:
//! - <http://steshaw.org/hm/hindley-milner.pdf>
//! - <https://pdfs.semanticscholar.org/8983/233b3dff2c5b94efb31235f62bddc22dc899.pdf>
//! - <http://gallium.inria.fr/~fpottier/publis/fpottier-elaboration.pdf>
//! - <http://gallium.inria.fr/~fpottier/publis/emlti-final.pdf>
//!
//! A type inference problem consists of a type environment Γ , an expression t, and a type T of kind ?
//!
//! Constraint generation rules:
//!
//! - Equation 1: ⟦x : T⟧ = x ≼ T
//!   "x has type T if and only if T is an instance of the type scheme associated with x"
//!   Important part: There is no relation to the typing environment Γ, instead x appears free (and will be bound to Γ later)
//!
//! - Equation 2: ⟦λz.t : T⟧ = ∃X1X2.(let z : X1 in ⟦t : X2⟧ ∧ X1 → X2 ≤ T)
//!   "λz.t has type T if and only if, for some X1 and X2,
//!   (i) under the assumption that z has type X1, t has type X2, and
//!   (ii) T is a supertype of X1 → X2."
//!   z and t types must be fresh (can't generally guess them). They are _existentially_ bound because we are going to
//!   solve their values. Note that z is _not_ fresh in the condition (i).
//!
//! - Equation 3: ⟦t1 t2 : T⟧ = ∃X2.(⟦t1 : X2 → T⟧ ∧ ⟦t2 : X2⟧)
//!   "t1 t2 has type T if and only if, for some X2, t1 has type X2 → T and t2 has type X2"
//!
//! - Equation 4: ⟦let z = t1 in t2 : T⟧ = let z : ∀X[⟦t1 : X⟧].X in ⟦t2 : T⟧
//!   "let z = t1 in t2 has type T if and only if, under the assumption that z has every type X such that ⟦t1 : X⟧ holds, t2 has type T"
//!
//!
use super::canonical;
use super::canonical::Module;
use super::scalars;
use crate::ir::{
    CaseForm, Constructor, Field, LetAnnotation, LetTerm, LiteralValue, Predicate, Reference,
    ReferenceKind, Saturation, Solved, SolvedDerivation, SolvedInstance, SubPattern, Term,
    TermKind, TermPattern, TermPatternKind, TypeBinder, TypedLetTerm, TypedTerm, TypedTermKind,
    Unchecked, UncheckedDerivation, destructured_value, pattern_parameter,
};
use crate::name::{Name, QualName};
use crate::{Interface, ModuleName, PackageName, PhaseError, SpanLabel};
use log::debug;
use std::borrow::Cow;
use std::collections::{BTreeMap, HashMap, HashSet};
use zelkova_syntax::position::{BytePos, DeclarationSpans, NodeSpan, Span};
use zelkova_syntax::tuple::Tuple;

// ── Provenance ────────────────────────────────────────────────────────────────

/// Why two types were required to match.
///
/// A constraint on its own is a pair of types, which is everything inference needs
/// and nothing a reader can act on. The reason is what turns "cannot match `Bool`
/// with `Int`" into something located: *this branch* has type `Bool`, and `Int` is
/// what was expected *because of this annotation*. Elm calls this a `Reason`, rustc
/// an `ObligationCause`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Reason {
    /// A declaration's type annotation, which its body has to satisfy.
    Annotation,
    /// A literal's own type: `'a'` is a `Char`, and `[1]` is a `List` of something.
    Literal,
    /// A declaration's whole body, or a `let` binding's, is a name or an accessor, whose type
    /// has to be the one the annotation gives the body: `True` in `answer = True`, `.x` in
    /// `get = .x`. The name may be a value's, a constructor's or an operator's, and `[]` is one
    /// too, because it is canonicalized into `Nil`: the label says "value" to be true of all of
    /// these. Carried only where something declares the body's type
    /// (`constraint::annotation_equations`); a name or an accessor anywhere else is blamed as
    /// part of the expression around it.
    Name,
    /// A function's type is its parameter's type arrow its body's type.
    FunctionShape,
    /// What is applied has to be a function from the argument's type.
    Application,
    /// An element of a list literal has to have the type of the literal's other elements,
    /// and the one its context gives the elements of the whole. Carried, in place of
    /// [`Application`](Self::Application), by the two applications of `Cons` a literal is
    /// canonicalized into ([`canonical::ApplyForm::ListElement`]), so that a mismatch is blamed in
    /// the vocabulary of brackets and not of an application the source never wrote. Carried
    /// too by the component of a literal's own equation that is its elements' type.
    ///
    /// A literal that disagrees as a *whole* with its context (`bad : Int` / `bad = [1]`,
    /// `f [1]`) is a [`Literal`](Self::Literal) and not one of these
    /// (`constraint::list_literal`).
    ///
    /// It has no rule note, on purpose. An element can disagree with the context and not
    /// with the other elements (`bad : List Char` / `bad = [flag]`), and a note about
    /// elements would then displace the one that is about the error: the annotation's.
    ListElement,
    /// The condition of an `if` has to be a `Bool`.
    IfCondition,
    /// Every branch of an `if` has the type of the whole `if`.
    IfBranch,
    /// Every branch of a `case` has the type of the whole `case`.
    CaseBranch,
    /// A pattern has to match the type of the expression being matched on.
    CasePattern,
    /// A parameter written as a pattern has to match the type of the argument it takes.
    ParameterPattern,
    /// The body of a declaration that wrote a parameter as a pattern has the type the
    /// declaration returns. It is the one branch of the match that parameter became,
    /// and is reported as what the source wrote: a body, not a `case` branch.
    ///
    /// Also carried by the equation that gives a declaration without an annotation the type
    /// of its value, which the uses of its name in its own group are held to
    /// (`infer_group`).
    DeclarationBody,
    /// A pattern of one clause of a declaration written as several has to match the type of
    /// its parameter, which the annotation or an earlier clause decided.
    ClausePattern,
    /// The body of each clause of a declaration written as several has the type the
    /// declaration returns.
    ClauseBody,
    /// The body of a lambda that wrote its parameter as a pattern has the type the lambda
    /// returns: what [`DeclarationBody`](Self::DeclarationBody) is for a declaration's.
    LambdaBody,
    /// A `let` binding has the type of the value bound to it.
    LetBinding,
    /// The pattern of a destructuring `let` binding has to match the type of its value.
    LetPattern,
    /// A `let` has the type of its body.
    LetBody,
    /// A tuple's type is the tuple of its elements' types.
    TupleElements,
    /// `()` is the unit type's one value.
    Unit,
    /// A record's type is the record type of its fields' types.
    RecordFields,
    /// An update has the type of the record it updates.
    Update,
    /// A field's new value in an update has the type the field already has. Carried by
    /// the equation a `FieldConstraint` of an update becomes once its record type is
    /// known, at the value's span.
    UpdateField,
    /// A field access has the type of the field it reads. Carried by the equation a
    /// `FieldConstraint` of an access becomes, at the access's span.
    Access,
    /// An accessor's result has the type of the field it reads. Carried by the equation
    /// a `FieldConstraint` of an accessor becomes, at the accessor's span.
    Accessor,
    /// A record pattern's entry matches a value of the type its field has. Carried by the
    /// equation a `FieldConstraint` of a record pattern becomes, at the span of the
    /// entry's own pattern — `Celsius` in `{ taken = Celsius }` — when that pattern binds
    /// no name, so that nothing but the pattern decides the entry's type and a mismatch
    /// is the pattern's.
    RecordPatternEntry,
    /// [`RecordPatternEntry`](Self::RecordPatternEntry) for an entry whose pattern is a
    /// name, the binding in `{ taken }` or `{ taken = t }`. That name's type is constrained
    /// by nothing but the body's uses of it, so when the equation fails the pattern is
    /// not what disagrees with the field: a use is, and the note says so. The caret is
    /// under the binding. Only an entry read after the body's equations carries a failure
    /// of this kind: one whose record type is a variable where the entry sits is read
    /// then — as in a `case` over an application — and
    /// one read where it sits has the body's use blamed on the body.
    RecordPatternBinding,
    /// [`RecordPatternEntry`](Self::RecordPatternEntry) for an entry whose pattern is
    /// neither a name nor binding-free, `Box x` in `{ taken = Box x }`: either the pattern
    /// or a use of a name it binds can be what disagrees with the field, and nothing here
    /// tells which, so the note names both.
    RecordPatternEntryWithBindings,
    /// A use of a name whose type has a context. The context's constraints are
    /// instantiated at the types the use gave its variables, and each requires an
    /// instance of its class at that type. Carried by an `Obligation` and never by an
    /// equation, at the span of the use.
    InstanceRequired,
    /// An instance a use requires has a context of its own, and each of its constraints
    /// requires an instance in turn, at the type the instance was used at. Carried by an
    /// `Obligation` at the span of the use that started the chain.
    InstanceContext,
    /// A record's obligation is answered by one obligation for each of its fields, at the
    /// field's type. Carried by an `Obligation` at the span of the use that started the
    /// chain.
    RecordField,
    /// A class with a superclass requires an instance of the superclass at every type it
    /// has an instance for. Carried by an `Obligation` at the span of the instance
    /// declaration.
    SuperclassInstance,
    /// A binding of an instance has the type its class gave the member, at the type the
    /// instance is for. It is the reason of the equation the member's signature stands in
    /// for, at the span of the instance's head line, where an annotation would be.
    InstanceMember,
    /// A binding of a derivation has the type the chapter gives it over the member's
    /// answer type. It is the reason of the equation that type stands in for, at the span
    /// of `derived member`, where an annotation would be.
    DerivationBinding,
}

impl Reason {
    /// What goes under the caret when the constraint carrying this reason is the one
    /// that failed: what the underlined text *is*, in the vocabulary of the source.
    ///
    /// It names no type, and that is not terseness. By the time a constraint fails,
    /// `unify` has substituted solutions into both of its sides and may have
    /// decomposed it into a component of the types the source actually mentions — so
    /// neither side is reliably "the type of the text under this caret" any more.
    /// The headline already prints both types; a label that named the wrong one
    /// would be worse than a label that names none. The example that forced this:
    /// `answer : Int` with body `'a'` fails on the literal's own constraint *after*
    /// `Int` was substituted into it, and reading the type off that side produced
    /// "this literal has type `Int`".
    fn describes(&self) -> &'static str {
        match self {
            Reason::Annotation => "this type annotation",
            Reason::Literal => "this literal",
            Reason::Name => "this value",
            Reason::FunctionShape => "this function",
            Reason::Application => "the expression being applied",
            Reason::ListElement => "this element",
            Reason::IfCondition => "this condition",
            Reason::IfBranch => "this branch of the `if`",
            Reason::CaseBranch => "this branch of the `case`",
            Reason::CasePattern => "this pattern",
            Reason::ParameterPattern => "this pattern",
            Reason::DeclarationBody => "the body of this declaration",
            Reason::ClausePattern => "this pattern",
            Reason::ClauseBody => "the body of this clause",
            Reason::LambdaBody => "the body of this lambda",
            Reason::LetBinding => "the value bound here",
            Reason::LetPattern => "this pattern",
            Reason::LetBody => "the body of this `let`",
            Reason::TupleElements => "this tuple",
            Reason::Unit => "this unit value",
            Reason::RecordFields => "this record",
            Reason::Update => "this update",
            Reason::UpdateField => "this field's new value",
            Reason::Access => "this field access",
            Reason::Accessor => "this accessor",
            Reason::RecordPatternEntry
            | Reason::RecordPatternBinding
            | Reason::RecordPatternEntryWithBindings => "this field's pattern",
            Reason::InstanceRequired => "this use requires an instance",
            Reason::InstanceContext => "this use requires an instance, through another's context",
            Reason::RecordField => "this use requires an instance, through a record's field",
            Reason::SuperclassInstance => "this instance requires an instance of its superclass",
            Reason::InstanceMember => "this instance",
            Reason::DerivationBinding => "this derivation",
        }
    }

    /// Whether a constraint with this reason hands the type of one text on to another and
    /// gives it none: a branch or a clause to the whole construct, a lambda's body to its
    /// result, a value to its `let` binder. Between two variables such a constraint is only a link,
    /// so it is not what a diagnostic names as the source of a type supplied later
    /// (`Solution::rewrite`).
    ///
    /// An application and a list element also link two variables, and are not here: that
    /// the two have one type is what they require, and `1 + [1]` is explained by `+`.
    fn passes_through(&self) -> bool {
        matches!(
            self,
            Reason::IfBranch
                | Reason::CaseBranch
                | Reason::ClauseBody
                | Reason::LambdaBody
                | Reason::LetBinding
        )
    }

    /// Whether the text of a constraint with this reason gives its type by what is written
    /// in it, so that a failure inside that text is not explained by it: a branch does not
    /// say what the types inside it are. An `if` condition and an application do: the text
    /// is what requires the type, and a failure inside `if x + 1 then ..` is explained by
    /// the condition.
    fn gives_type_by_content(&self) -> bool {
        self.passes_through() || matches!(self, Reason::TupleElements | Reason::RecordFields)
    }

    /// What goes under the caret when this reason is not the failure itself but the
    /// explanation for one side of it — see [`Origin::explanation`].
    ///
    /// No type is interpolated here, deliberately. Provenance records which
    /// constraint brought a type into another one; it does not prove that the type
    /// printed in the failing constraint is still literally the one this constraint
    /// carried, and a label is not the place to guess.
    fn explains(&self) -> &'static str {
        match self {
            Reason::Annotation => "expected because of this type annotation",
            Reason::Literal => "expected because of this literal",
            Reason::Name => "expected because of this value",
            Reason::FunctionShape => "expected because of this function",
            Reason::Application => "expected because of this application",
            Reason::ListElement => "expected because of the other elements of this list",
            Reason::IfCondition => "expected because this is an `if` condition",
            Reason::IfBranch => "expected because of this branch",
            Reason::CaseBranch => "expected because of this branch",
            Reason::CasePattern => "expected because of this pattern",
            Reason::ParameterPattern => "expected because of this pattern",
            Reason::DeclarationBody => "expected because of this declaration's body",
            Reason::ClausePattern => "expected because of this pattern",
            Reason::ClauseBody => "expected because of this clause's body",
            Reason::LambdaBody => "expected because of this lambda's body",
            Reason::LetBinding => "expected because of this value",
            Reason::LetPattern => "expected because of this pattern",
            Reason::LetBody => "expected because of this `let` body",
            Reason::TupleElements => "expected because of this tuple",
            Reason::Unit => "expected because of this unit value",
            Reason::RecordFields => "expected because of this record",
            Reason::Update => "expected because of this update",
            Reason::UpdateField => "expected because of this field's new value",
            Reason::Access => "expected because of this field access",
            Reason::Accessor => "expected because of this accessor",
            Reason::RecordPatternEntry
            | Reason::RecordPatternBinding
            | Reason::RecordPatternEntryWithBindings => "expected because of this field's pattern",
            Reason::InstanceRequired => "an instance is required because of this use",
            Reason::InstanceContext => "an instance is required through another's context here",
            Reason::RecordField => "an instance is required through a record's field here",
            Reason::SuperclassInstance => "an instance is required because of this superclass",
            Reason::InstanceMember => "expected because this instance gives the member this type",
            Reason::DerivationBinding => {
                "expected because this derivation gives the binding this type"
            }
        }
    }

    /// The rule that was broken, when naming it says something the labels do not.
    fn note(&self) -> Option<&'static str> {
        match self {
            Reason::Annotation => {
                Some("a declaration's body must have the type its annotation declares")
            }
            Reason::IfCondition => Some("the condition of an `if` must be a `Bool`"),
            Reason::IfBranch => Some("every branch of an `if` must have the same type"),
            Reason::CaseBranch => Some("every branch of a `case` must have the same type"),
            Reason::CasePattern => Some(
                "every pattern of a `case` must match the type of the expression it matches on",
            ),
            Reason::ParameterPattern => {
                Some("a parameter's pattern must match the type of the argument it takes")
            }
            Reason::ClausePattern => Some(
                "in every clause of a declaration, a parameter's pattern must match the type of that parameter",
            ),
            Reason::ClauseBody => Some(
                "the body of every clause of a declaration must have the type the declaration returns",
            ),
            Reason::LetPattern => {
                Some("a `let` binding's pattern must match the type of the value it destructures")
            }
            Reason::Update => Some("an update has the type of the record it updates"),
            Reason::UpdateField => Some(
                "an update cannot change a field's type: each new value must have the type its field already has",
            ),
            Reason::Access => Some("a field access has the type of the field it reads"),
            Reason::Accessor => Some("an accessor returns the type of the field it reads"),
            Reason::RecordPatternEntry => {
                Some("each entry of a record pattern must match the type of the field it names")
            }
            Reason::RecordPatternBinding => Some(
                "a name a record pattern binds has the type of the field it names, and the body uses this one at another type",
            ),
            Reason::RecordPatternEntryWithBindings => Some(
                "either this entry does not match the type of the field it names, or the body uses a name it binds at another type than that field gives the name",
            ),
            Reason::InstanceMember => Some(
                "an instance's binding must have the type its class gives the member, at the type the instance is for",
            ),
            Reason::DerivationBinding => Some(
                "a derivation's binding has the type its role gives it over the type the member answers with",
            ),
            // The error that carries one of these says what is required and why, so a rule
            // note beside it would say it twice.
            Reason::InstanceRequired
            | Reason::InstanceContext
            | Reason::RecordField
            | Reason::SuperclassInstance => None,
            _ => None,
        }
    }
}

/// One piece of source text, and why it required a type: the answer to "where did
/// this type come from".
///
/// Deliberately flat — no chain. A cause aims to name the constraint that *introduced* a
/// type rather than one that relayed it, and that is arranged as the cause is built, by
/// `Origin::cause_of` and `unifier::unify_variable`, or when a variable that was only
/// linked is given its type, by `Solution::rewrite`, rather than by walking a chain
/// afterwards. A link that is never given a type through `rewrite`, and a part of a
/// compound type, can still carry the cause of a constraint that introduced no type.
// No `Eq`: `NodeSpan`'s `PartialEq` is deliberately blind (see its documentation), so
// equality here is a claim about the reason and not about the position.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Cause {
    /// Why that constraint required the two types to match.
    pub reason: Reason,
    /// The source text it is about.
    pub span: NodeSpan,
    /// The constraint that had linked the variable this one supplied a type to, when the
    /// two differ (`Solution::rewrite`). The link says which rule joins the two texts, so
    /// the rule note is read off it ([`rule`](Self::rule)), and its text is the one the
    /// type was supplied to ([`explains_beside`](Self::explains_beside)).
    link: Option<(Reason, NodeSpan)>,
    /// Whether this is the cause of a [bare link](Solution::is_bare_link) that rewrote
    /// the side of a constraint, or of a type solved from such a side. A link brought no
    /// type in, so a type read off the side is not credited to it
    /// (`unifier::unify_variable`).
    untyped: bool,
}

impl Cause {
    /// The reason whose rule note a diagnostic explained by this cause carries.
    fn rule(&self) -> Reason {
        self.link.map_or(self.reason, |(reason, _)| reason)
    }

    /// The text to draw this cause under, beside a primary label at `primary`, or `None`
    /// when it is not to be drawn:
    ///
    /// - its text holds the failure: the two are the same text, or the failure is inside
    ///   it, as inside the branch whose equation this is;
    /// - the failure is the whole of the text the type was supplied to through a link. In
    ///   `if c then 2 else Red` the failure is the whole of the branch `2`, and in
    ///   `if c then 3 else [1]` the whole of the branch `[1]`: each is one side of two
    ///   branches that disagree, and neither is said to expect the other's type. A failure
    ///   further in, as in `if c then 2 else idc Red`, is labelled.
    fn explains_beside(&self, primary: Span<BytePos>) -> Option<Span<BytePos>> {
        let span = self.span.span()?;
        let holds_the_failure = if self.reason.gives_type_by_content() {
            span.start.0 <= primary.start.0 && primary.end.0 <= span.end.0
        } else {
            span == primary
        };
        let failed_whole = self.link.and_then(|(_, link)| link.span()) == Some(primary);

        (!holds_the_failure && !failed_whole).then_some(span)
    }
}

/// Which side of a constraint a type sits on.
///
/// Unification is symmetric and does not care; provenance does. Whether a solved
/// type was read off the left or the right of the constraint that solved it is what
/// decides whether that constraint is where the type came from, or merely where a
/// substitution put it — see [`Origin::cause_of`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Side {
    Left,
    Right,
}

/// Where a constraint came from, and — once inference has moved types around — where
/// each of its two types came from.
#[derive(Debug, Clone, PartialEq)]
pub struct Origin {
    /// Why the two types were required to match.
    pub reason: Reason,
    /// The source text this constraint is about. A failure here draws its caret at
    /// this span.
    pub span: NodeSpan,
    /// The cause of the first solution to rewrite the left type, if any.
    ///
    /// `unify` solves a constraint by substituting a type for a variable and then
    /// applying that substitution to every constraint left. Once that has happened,
    /// this side holds a type this constraint never mentioned: it came from wherever
    /// the substitution did. That is the fact a reader needs — "`Int`, because of the
    /// annotation two lines up" — and it is what the secondary label of a type error
    /// renders.
    ///
    /// The *first* rewrite is kept and later ones are dropped, since later ones only
    /// rewrite what is already there. A first solution that is a bare link brought no
    /// type in: its cause is kept for the rule note, and marked so that a type read off
    /// this side is not credited to it (`Cause::untyped`).
    left_from: Option<Cause>,
    /// The same, for the right type.
    right_from: Option<Cause>,
    /// What a component of this constraint is about, when that is narrower than the whole.
    /// A list literal's constraint is about the literal, and a disagreement on the type of
    /// its elements is about its first element (`constraint::list_literal`). `None`
    /// everywhere else: a component is about the same text as the whole.
    component: Option<Cause>,
}

impl Origin {
    fn new(reason: Reason, span: NodeSpan) -> Origin {
        Origin {
            reason,
            span,
            left_from: None,
            right_from: None,
            component: None,
        }
    }

    /// This constraint, as the explanation for a type it introduced itself.
    fn own_cause(&self) -> Cause {
        Cause {
            reason: self.reason,
            span: self.span,
            link: None,
            untyped: false,
        }
    }

    /// Where the type on `side` came from: whatever rewrote that side, or — when
    /// nothing did — this constraint itself.
    ///
    /// This is the whole of the provenance rule, and it is a rule about *sides*.
    /// When `unify` solves `t := T` from a constraint, `T` was read off one side of
    /// it. If that side is a type the constraint was written with, the constraint is
    /// the answer. If a previous solution had rewritten that side, the constraint is
    /// only relaying a type, and the answer is whatever rewrote it — which is already
    /// flat, so the credit passes straight through and no chain is ever built.
    ///
    /// Crediting a constraint that merely relayed a type is how `result : Bool` /
    /// `result = not 42` came to blame the annotation: the `Bool` that `42` fails
    /// against is `not`'s parameter type, which the application constraint carries on
    /// its *left*, while the annotation had only rewritten its right.
    fn cause_of(&self, side: Side) -> Cause {
        let rewritten = match side {
            Side::Left => self.left_from,
            Side::Right => self.right_from,
        };

        rewritten.unwrap_or_else(|| self.own_cause())
    }

    /// Record that a solution rewrote one side of this constraint, keeping whatever
    /// was already recorded for that side. See [`Origin::left_from`].
    fn rewritten(&mut self, side: Side, cause: Cause) {
        let slot = match side {
            Side::Left => &mut self.left_from,
            Side::Right => &mut self.right_from,
        };

        if slot.is_none() {
            *slot = Some(cause);
        }
    }

    /// Where the type this constraint clashed on came from, when the constraint is
    /// not itself where it came from.
    ///
    /// This is what a diagnostic's secondary label and its rule note are both read
    /// off. The left side is preferred because that is the declared or expected side
    /// by convention (see `Constraint`), so "expected because of …" reads about the
    /// right one; the right side answers when only it was rewritten.
    pub fn explanation(&self) -> Option<Cause> {
        self.left_from.or(self.right_from)
    }

    /// Where the type of a [`Reason::Name`] constraint's body came from: a bare name's
    /// declaration or binder. An accessor's type is written by `annotate` and comes from
    /// nowhere else.
    ///
    /// Such a constraint is written with its declared side already explained
    /// (`constraint::annotation_equations`), so [`explanation`](Self::explanation)
    /// answers for that side and never for the body's, which is the other half of the
    /// disagreement. A diagnostic draws both.
    fn name_explanation(&self) -> Option<Cause> {
        match self.reason {
            Reason::Name => self.right_from,
            _ => None,
        }
    }
}

/// What went wrong, and — for everything unification can raise — where.
///
/// Each variant carries the [`Origin`] of the constraint that failed, so a type
/// error can put its caret under the sub-expression that disagrees instead of across
/// the declaration containing it. The declaration is still named by [`Error`], one
/// level up, which is the frame that knows it.
#[derive(Debug)]
pub enum ErrorKind {
    /// Two types were required to match and do not.
    ///
    /// The two are written in the order the message reads them out — declared side
    /// first where the source had one. Neither is reliably "the type of the text the
    /// origin points at": by the time a constraint fails, unification has substituted
    /// into both sides and may have decomposed the pair the source actually wrote.
    // The origins and the types are boxed because an `ErrorKind` is the `Err` half of
    // a `Result` threaded through the whole of `unify`, and every *successful* return
    // pays for the size of the largest variant. `Origin` carries a `Cause` per side,
    // and a `Type` carries a whole `QualName` for every union it names.
    UnificationFailed {
        left: Box<Type>,
        right: Box<Type>,
        origin: Box<Origin>,
    },
    /// A type variable that a `let` binding's annotation has of its own is in the type of
    /// something around the binding. The binding has to work for every choice of it, and
    /// what is around the binding has one type.
    LetVariableEscapes {
        /// The variable, as the annotation wrote it.
        variable: String,
        /// The annotation.
        origin: Box<Origin>,
    },
    /// A class is required of a type variable that a `let` binding's annotation has of its
    /// own, which [can have no
    /// context](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#let--in).
    LetVariableConstrained {
        class: QualName,
        /// The variable, as the annotation wrote it.
        variable: String,
        /// The use that requires the class.
        origin: Box<Origin>,
    },
    /// A type variable the declaration is universally quantified over — one its annotation
    /// wrote, or one of an instance's head or of the member signature an instance's
    /// binding is held to — would have to be a type of its own, which a declaration cannot
    /// ask of a variable that stands for every type a caller may choose
    /// ([*An annotation is a promise*](https://francois.monniot.eu/zelkova-lang/spec/types.html#an-annotation-is-a-promise)).
    ///
    /// Raised where `unify` meets a rigid variable and anything but that variable: a
    /// concrete type, or another rigid variable of the same declaration.
    RigidVariable {
        /// The variable as the source wrote it, `a`.
        variable: String,
        /// What the variable was written in.
        binder: Binder,
        /// What the body would need it to be, written with the source's names for the
        /// other rigid variables it holds. Boxed for the reason `UnificationFailed`'s
        /// types are.
        tpe: Box<Type>,
        origin: Box<Origin>,
    },
    /// A type variable would have to occur inside its own solution.
    CircularType {
        /// The type the variable would have had to contain itself in. Boxed for the
        /// reason above.
        tpe: Box<Type>,
        origin: Box<Origin>,
    },
    /// A name the typer's environment does not know. `type_check` turns this into a
    /// [`Solved::UnboundName`] rather than an [`Error`]; that variant says why.
    ///
    /// `name` is `environment_key`'s `package:Module.name` lookup key, copied
    /// verbatim from [`Reference::name`] — not a spelling. `message()`'s arm for this
    /// variant renders it as-is, which would print the package if this variant were
    /// ever surfaced as a rendered [`Error`]; today `type_check` never does that (see
    /// above), so the leak has no path to a user yet. Whoever gives this variant a
    /// live path — a warning about the declaration it skips, say — has to carry a
    /// displayable name (the bare local name, or a `QualName` rendered the way
    /// `Spellings` would) alongside this key rather than rendering it directly.
    UnboundVariable {
        name: String,
        /// Where the name was written.
        span: NodeSpan,
    },
    /// A field access, an update, an accessor or a record pattern whose record type
    /// nothing else in the declaration supplied: once unification had run over the whole
    /// declaration, the type it reads a field of was still a variable
    /// ([A use does not decide a record's type](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-use-does-not-decide-a-records-type)).
    ///
    /// `span` is the whole form — `person.name`, `{ r | x = 1 }`, `.name`, `{ name }` —
    /// since what is missing is a type for it, not a label in one.
    RecordTypeUnknown {
        label: Name,
        form: RecordUse,
        span: NodeSpan,
        /// What could supply the record type, which is what the note says.
        supplier: Supplier,
    },
    /// A field access, an update, an accessor or a record pattern naming a label the
    /// record type it is read against does not have. An update naming one is the update
    /// that would add a field ([Updating a record](https://francois.monniot.eu/zelkova-lang/spec/records.html#updating-a-record)).
    ///
    /// `span` is the label for an access, an update's field and a record pattern's entry,
    /// and the whole accessor for an accessor, whose label is all of it but the `.`.
    MissingField {
        /// The record type, as solved. Boxed for the reason `UnificationFailed`'s
        /// types are.
        record: Box<Type>,
        label: Name,
        form: RecordUse,
        span: NodeSpan,
        /// Where the record type came from — the annotation, typically — when something
        /// brought it in; the secondary label goes under it.
        because: Option<Cause>,
    },
    /// A field access, an update, an accessor or a record pattern whose record is not a
    /// record at all: the type it reads a field of was solved to a type of another form.
    ///
    /// `span` is where [`MissingField`](Self::MissingField)'s would be, and `because` is
    /// as there.
    NotARecord {
        tpe: Box<Type>,
        label: Name,
        form: RecordUse,
        span: NodeSpan,
        because: Option<Cause>,
    },
    /// A class is required of a type, and the type has no instance of it: a declared type,
    /// a tuple or `()` that no instance in reach is declared for, or a function type,
    /// which no instance can be.
    ///
    /// The type is the one the obligation had once unification was done, so it can be
    /// the argument of an instance's context rather than the type the use was at:
    /// [`needed_by`](Self::NoInstance::needed_by) is then the obligation the use raised,
    /// which asked for this one through an instance of its own.
    NoInstance {
        class: QualName,
        /// Boxed for the reason `UnificationFailed`'s types are.
        tpe: Box<Type>,
        needed_by: Option<Box<Predicate>>,
        /// The field of a record the type was found in, when the obligation came from
        /// walking a record: [a record is walked field by
        /// field](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-and-derivation), so a field whose type
        /// has no instance is what the error names.
        field: Option<Box<RecordField>>,
        origin: Box<Origin>,
    },
    /// A class is required of a record type, and the class carries no derivation to walk
    /// its fields with: a record is the head of no instance, so nothing else could answer.
    NoRecordInstance {
        class: QualName,
        /// The record type, boxed for the reason `UnificationFailed`'s types are.
        record: Box<Type>,
        /// The class that was required of the record, when `class` is a superclass of it.
        superclass_of: Option<Box<QualName>>,
        origin: Box<Origin>,
    },
    /// A class is required of a type variable the declaration's type holds, and the
    /// constraints its annotation (or an instance's context) wrote do not provide it: the
    /// constraint to add is the fix. The exception is a variable an instance binding's
    /// member signature binds, which no context of the instance can constrain:
    /// [`Written::MemberSignature`] says so.
    MissingConstraint {
        class: QualName,
        /// The variable as the source wrote it, `a`.
        variable: String,
        /// What is missing the constraint.
        written: Written,
        origin: Box<Origin>,
    },
    /// A class is required of a type variable the type of a declaration with no
    /// annotation holds. A constraint is never inferred
    /// ([`DEC-24` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-24.md#5--a-constraint-is-never-inferred)),
    /// so the declaration has to state it.
    ConstraintNeedsAnnotation {
        class: QualName,
        /// What the declaration has to state, constraints and type: `Eq a => a -> a ->
        /// Bool`.
        stated: String,
        origin: Box<Origin>,
    },
    /// A class is required of a type variable that is not part of the declaration's type.
    /// Nothing determines the type the class is needed at, and no annotation on this
    /// declaration can.
    UndeterminedConstraint {
        class: QualName,
        origin: Box<Origin>,
    },
    /// The declaration names something the typer was given no declaration of, so it
    /// cannot be turned into the typer's terms and nothing about it was checked.
    ///
    /// Not a mistake in the source: canonicalization resolved the name, so what it names
    /// is declared, and the typer reads each declaration in reach from the module and the
    /// interfaces it was handed (`Translation`). Raised where those two disagree — a
    /// `canonical::Module` type checked against a different set of interfaces than it was
    /// canonicalized against, or a canonicalization that resolved a name to something it
    /// never recorded. It is an error rather than a silent skip so that a module the
    /// typer could not read does not pass for one it checked.
    NotInReach {
        /// What the typer was not given.
        missing: Missing,
        /// Where the construct naming it was written.
        span: NodeSpan,
    },
}

/// What the typer was not given a declaration of, for [`ErrorKind::NotInReach`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Missing {
    /// A `VarKernel` reference. Nothing builds one: a facade is the way a module reaches
    /// JavaScript ([*Interop*](https://francois.monniot.eu/zelkova-lang/spec/interop.html)), and the typer reads no
    /// kernel name.
    KernelReference(QualName),
    /// The union a constructor in a pattern belongs to, which neither this module nor an
    /// interface in reach declares.
    Union(QualName),
    /// A constructor, written in an expression or a pattern, that no union in reach has a
    /// case of: the constructor's union is declared and has no case of that name, or the
    /// constructor builds `Basics.Bool` and is neither `True` nor `False`.
    Constructor(QualName),
    /// A value another module declares, which no interface in reach publishes.
    Value(QualName),
}

/// A field of a record, as an error about the walk of the record names it.
#[derive(Debug, Clone, PartialEq)]
pub struct RecordField {
    /// The field's label.
    pub label: Name,
    /// The type the field has in its record.
    pub tpe: Type,
    /// The record the field is in.
    pub record: Type,
}

/// What a constraint would have to be written in, for [`ErrorKind::MissingConstraint`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Written {
    /// A declaration's annotation.
    Annotation,
    /// An instance's context.
    InstanceContext,
    /// The signature of the class member an instance's binding defines: the variable is
    /// one the member's signature binds and the instance's head does not, so no context
    /// of the instance can constrain it.
    MemberSignature,
    /// A derivation's binding, which is given no context: none of its bindings mentions
    /// the class variable, so they stand for every type that derives the class.
    Derivation,
}

impl ErrorKind {
    /// The provenance of the constraint that failed, when the failure came from
    /// unification at all.
    fn origin(&self) -> Option<&Origin> {
        match self {
            ErrorKind::UnificationFailed { origin, .. }
            | ErrorKind::RigidVariable { origin, .. }
            | ErrorKind::LetVariableEscapes { origin, .. }
            | ErrorKind::LetVariableConstrained { origin, .. }
            | ErrorKind::CircularType { origin, .. }
            | ErrorKind::NoInstance { origin, .. }
            | ErrorKind::NoRecordInstance { origin, .. }
            | ErrorKind::MissingConstraint { origin, .. }
            | ErrorKind::ConstraintNeedsAnnotation { origin, .. }
            | ErrorKind::UndeterminedConstraint { origin, .. } => Some(origin.as_ref()),
            ErrorKind::UnboundVariable { .. }
            | ErrorKind::RecordTypeUnknown { .. }
            | ErrorKind::MissingField { .. }
            | ErrorKind::NotARecord { .. }
            | ErrorKind::NotInReach { .. } => None,
        }
    }

    /// The source text the error is about, where its primary caret goes.
    fn span(&self) -> NodeSpan {
        match self {
            ErrorKind::UnboundVariable { span, .. }
            | ErrorKind::RecordTypeUnknown { span, .. }
            | ErrorKind::MissingField { span, .. }
            | ErrorKind::NotARecord { span, .. }
            | ErrorKind::NotInReach { span, .. } => *span,
            kind => kind.origin().map_or(NodeSpan::none(), |origin| origin.span),
        }
    }

    /// The headline, naming each union the way `spellings` says the checked package
    /// reaches it when the message has to qualify one at all — see [`AdtNames`].
    fn message(&self, spellings: &Spellings) -> String {
        match self {
            ErrorKind::UnificationFailed { left, right, .. } => {
                // Two modules may each declare a union of the same name, and the
                // source spells both of them bare. Written that way the sentence
                // uses one word for two declarations and says nothing; the module
                // that declared each is what tells them apart, so both sides take
                // it — both, because a sentence that qualifies one side and not the
                // other reads as if only one of them had a module.
                if AdtNames::collide([left.as_ref(), right.as_ref()]) {
                    format!(
                        "cannot match `{}` with `{}`",
                        Qualified(left, spellings),
                        Qualified(right, spellings)
                    )
                } else {
                    format!("cannot match `{}` with `{}`", left, right)
                }
            }
            ErrorKind::LetVariableEscapes { variable, .. } => format!(
                "`{}` is a variable of this `let` binding's annotation alone, but something outside the binding would have to have that type",
                variable
            ),
            ErrorKind::LetVariableConstrained {
                class, variable, ..
            } => format!(
                "`{}` is required of `{}`, a variable of a `let` binding's annotation, which can have no context",
                class.unqualified_name(),
                variable
            ),
            ErrorKind::RigidVariable {
                variable,
                binder,
                tpe,
                ..
            } => {
                // An instance's head and the member signature its binding is held to each
                // write their own variables, and may write one alike: then the message says
                // whose each is, or `b` would have to be `b`.
                let other = free_variables_in_order(tpe).into_iter().find_map(|found| {
                    let found_binder = found.binder()?;
                    (found.spelling() == *variable && found_binder != *binder)
                        .then_some(found_binder)
                });

                match other {
                    Some(other) => format!(
                        "`{}` of {} stands for any type, but here it would have to be `{}`, where `{}` is {}",
                        variable,
                        binder.of_phrase(),
                        Spelled(tpe, spellings),
                        variable,
                        other.possessive()
                    ),
                    None => format!(
                        "`{}` stands for any type, but here it would have to be `{}`",
                        variable,
                        Spelled(tpe, spellings)
                    ),
                }
            }
            // One type, but it can hold the collision on its own: the variable's
            // solution is built out of whatever it was unified against, which may
            // be two same-named unions from two modules.
            ErrorKind::CircularType { tpe, .. } => {
                let qualified = Qualified(tpe, spellings);
                let tpe: &dyn std::fmt::Display = if AdtNames::collide([tpe.as_ref()]) {
                    &qualified
                } else {
                    &**tpe
                };

                format!(
                    "circular type: a type variable would have to contain itself in `{}`",
                    tpe
                )
            }
            // `name` is the internal environment key, not a spelling — see the
            // doc comment on `UnboundVariable` above. Unreachable today only because
            // nothing renders this variant as an `Error`.
            ErrorKind::UnboundVariable { name, .. } => {
                format!("cannot find a value named `{}`", name)
            }
            ErrorKind::RecordTypeUnknown { label, form, .. } => match form {
                RecordUse::Access => format!(
                    "cannot read the field `{}`: nothing in this declaration says which record type it is read from",
                    label.as_str()
                ),
                RecordUse::Accessor => format!(
                    "cannot type the accessor `.{}`: nothing in this declaration says which record type it reads",
                    label.as_str()
                ),
                RecordUse::Update => {
                    "cannot type this update: nothing in this declaration says which record type it updates"
                        .to_string()
                }
                RecordUse::Pattern => {
                    "cannot type this record pattern: nothing in this declaration says which record type it matches"
                        .to_string()
                }
            },
            ErrorKind::MissingField { record, label, .. } => format!(
                "the record type `{}` has no field `{}`",
                Spelled(record, spellings),
                label.as_str()
            ),
            ErrorKind::NotARecord { tpe, label, .. } => format!(
                "`{}` is not a record type, so it has no field `{}`",
                Spelled(tpe, spellings),
                label.as_str()
            ),
            ErrorKind::NoInstance {
                class,
                tpe,
                field: Some(field),
                ..
            } => {
                if tpe.as_ref() == &field.tpe {
                    format!(
                        "the field `{}` has type `{}`, which has no instance of `{}`",
                        field.label.as_str(),
                        Spelled(tpe, spellings),
                        class.unqualified_name()
                    )
                } else {
                    format!(
                        "the field `{}` has type `{}`, and there is no instance of `{}` for `{}`",
                        field.label.as_str(),
                        Spelled(&field.tpe, spellings),
                        class.unqualified_name(),
                        Spelled(tpe, spellings)
                    )
                }
            }
            ErrorKind::NoInstance { class, tpe, .. } => format!(
                "there is no instance of `{}` for `{}`",
                class.unqualified_name(),
                Spelled(tpe, spellings)
            ),
            ErrorKind::NoRecordInstance { class, record, .. } => format!(
                "there is no instance of `{}` for the record type `{}`",
                class.unqualified_name(),
                Spelled(record, spellings)
            ),
            ErrorKind::MissingConstraint {
                class,
                variable,
                written,
                ..
            } => format!(
                "`{} {}` is required here, and {} does not provide it",
                class.unqualified_name(),
                variable,
                match written {
                    Written::Annotation => "the annotation",
                    Written::InstanceContext => "the instance's context",
                    Written::MemberSignature => "the member's signature",
                    Written::Derivation => "the derivation, which is given no context,",
                }
            ),
            ErrorKind::ConstraintNeedsAnnotation { class, .. } => format!(
                "a type annotation is needed: `{}` is required of a type this declaration leaves open",
                class.unqualified_name()
            ),
            ErrorKind::UndeterminedConstraint { class, .. } => format!(
                "`{}` is required of a type nothing in this declaration determines",
                class.unqualified_name()
            ),
            ErrorKind::NotInReach { missing, .. } => match missing {
                Missing::KernelReference(name) => format!(
                    "cannot check the kernel reference `{}`: the type checker reads none",
                    name.to_name()
                ),
                Missing::Union(name) => format!(
                    "cannot check this pattern: the type checker was given no declaration of the type `{}`",
                    name.unqualified_name()
                ),
                Missing::Constructor(name) => format!(
                    "cannot check the constructor `{}`: no type in reach declares it",
                    name.unqualified_name()
                ),
                Missing::Value(name) => format!(
                    "cannot check the use of `{}`: no module in reach publishes it",
                    name.to_name()
                ),
            },
        }
    }

    /// Where the type `MissingField` and `NotARecord` read a field of came from, when
    /// something brought it in: the secondary label of each, as a mismatch's is.
    fn record_use_because(&self) -> Option<Cause> {
        match self {
            ErrorKind::MissingField { because, .. } | ErrorKind::NotARecord { because, .. } => {
                *because
            }
            _ => None,
        }
    }

    /// The caret of one of the three errors a `FieldConstraint` raises itself, which
    /// carry a span and no [`Origin`]: each is about a form rather than about two types.
    fn record_use_label(&self) -> Option<(NodeSpan, String)> {
        match self {
            ErrorKind::RecordTypeUnknown { span, .. } => {
                Some((*span, "its record type is not known here".to_string()))
            }
            ErrorKind::MissingField { label, span, .. } => Some((
                *span,
                format!("the record has no field `{}`", label.as_str()),
            )),
            ErrorKind::NotARecord {
                label,
                form: RecordUse::Pattern,
                span,
                ..
            } => Some((
                *span,
                format!(
                    "`{}` is matched against a type that is not a record",
                    label.as_str()
                ),
            )),
            ErrorKind::NotARecord { label, span, .. } => Some((
                *span,
                format!(
                    "`{}` is read from a type that is not a record",
                    label.as_str()
                ),
            )),
            _ => None,
        }
    }
}

/// A [`Type`] written the way a message about one type writes it: bare, unless two of
/// the unions it names share a spelling, and then each by its module (see [`AdtNames`]).
struct Spelled<'a>(&'a Type, &'a Spellings);

impl std::fmt::Display for Spelled<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if AdtNames::collide([self.0]) {
            self.0.write(f, AdtNames::Qualified(self.1), None)
        } else {
            self.0.write(f, AdtNames::Unqualified, None)
        }
    }
}

/// Types as one message lists them, `Box Colour, Int`: bare, unless two of the unions
/// named anywhere in the list share a spelling, and then every one by its module (see
/// [`AdtNames`]).
pub(crate) fn spelled_list(types: &[Type], spellings: &Spellings) -> String {
    let qualified = AdtNames::collide(types);
    types
        .iter()
        .map(|tpe| {
            if qualified {
                Qualified(tpe, spellings).to_string()
            } else {
                tpe.to_string()
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// A type error: what went wrong, where, and in which declaration.
///
/// # Where the positions come from
///
/// The typer does not check the canonical AST directly — it translates it into its
/// own [`Term`] language — but that translation now carries the canonical node's
/// [`NodeSpan`] along, and each constraint keeps the span of the term that produced
/// it. So a unification failure knows the sub-expression it is about, and
/// [`labels`](PhaseError::labels) draws the caret there.
///
/// The declaration's own span is still kept as `span`, for the one case that has no
/// finer answer: an error whose origin came from a hand-built term, or from a
/// canonical node the parser never spanned. Then the label degrades to the whole
/// declaration rather than disappearing.
#[derive(Debug)]
pub struct Error {
    pub kind: ErrorKind,
    /// Where the declaration the error was found in was written. Used only as the
    /// fallback described above.
    pub span: NodeSpan,
    /// That declaration's name, which is what the note names: in a module of a
    /// hundred declarations, a caret is not much use without it when the diagnostic
    /// is rendered without a file (see `compile_package`).
    pub declaration: Name,
    /// What `declaration` is: a value, a binding of an instance, or an instance.
    within: Within,
    /// How the checked package spells each module in reach, which is what a union is
    /// written by in [`message`](PhaseError::message) when it has to be qualified.
    spellings: Spellings,
}

/// What an [`Error`]'s `declaration` names, which is what its first note says.
#[derive(Debug, Clone, PartialEq)]
enum Within {
    /// A value of the module: `declaration` is its name.
    Value,
    /// A binding of an instance: `declaration` is the member it defines, and this is the
    /// instance, written as its head line is.
    Binding(String),
    /// An instance, checked as a whole: `declaration` is the instance, written as its head
    /// line is.
    Instance,
    /// A binding of a derivation in a class: `declaration` is the binding, and this is
    /// the member the derivation is for.
    Derivation(String),
}

/// Type errors are about types, and [`Type`]'s `Display` writes them the way the
/// source does — so the message can name both sides of a mismatch instead of
/// dumping the typer's internal representation.
impl PhaseError for Error {
    fn message(&self) -> String {
        self.kind.message(&self.spellings)
    }

    fn notes(&self) -> Vec<String> {
        let mut notes = vec![match &self.within {
            Within::Value => format!("in the declaration of `{}`", self.declaration),
            Within::Binding(instance) => format!(
                "in the binding of `{}` in the instance `{}`",
                self.declaration, instance
            ),
            Within::Instance => format!("in the instance `{}`", self.declaration),
            Within::Derivation(member) => format!(
                "in the binding `{}` of the derivation of `{}`",
                self.declaration, member
            ),
        }];

        // The rule that was broken, taken from the failing constraint and, if that
        // one has nothing to add, from what explains it. `if`'s "every branch must
        // have the same type" is on the branch constraint; "a body must have the
        // type its annotation declares" is on the annotation, which is normally the
        // explanation rather than the failure.
        // An escape's origin is the annotation of a `let` binding, and the rule
        // `Reason::Annotation` names is about a declaration's: its own note says it all.
        if let Some(origin) = self.kind.origin()
            && !matches!(self.kind, ErrorKind::LetVariableEscapes { .. })
        {
            let rule = origin
                .reason
                .note()
                .or_else(|| origin.explanation().and_then(|c| c.rule().note()));

            if let Some(rule) = rule {
                notes.push(rule.to_owned());
            }
        }

        match &self.kind {
            ErrorKind::UnificationFailed { left, right, .. } => {
                if let Some(difference) = label_difference(left, right) {
                    notes.push(difference);
                }
            }
            ErrorKind::LetVariableEscapes { variable, .. } => {
                // An instance's head writes variables where a reader can see them, and is
                // not an annotation.
                let head = match &self.within {
                    Within::Binding(_) => ", and an instance's head is not an annotation",
                    Within::Value | Within::Instance | Within::Derivation(_) => "",
                };
                notes.push(format!(
                    "a use of the binding chooses what `{}` is, so it cannot be the type of a parameter or a binding around it; a variable is an enclosing one only when an enclosing annotation writes its name{}",
                    variable, head
                ))
            }
            ErrorKind::LetVariableConstrained { .. } => notes.push(
                "a `let` binding's annotation cannot have a context: leave the annotation off, so that the uses of the binding decide its one type, or move the binding to a declaration of its own, whose annotation has the context, passing it what it reads from around it"
                    .to_string(),
            ),
            ErrorKind::RigidVariable {
                variable, binder, ..
            } => notes.push(match binder {
                Binder::InstanceHead => format!(
                    "a type variable of an instance stands for every type the instance may be used at, so its bindings cannot rely on `{}` being one particular type",
                    variable
                ),
                Binder::Annotation => format!(
                    "a type variable in an annotation stands for every type a caller may choose, so the body cannot rely on `{}` being one particular type",
                    variable
                ),
                Binder::MemberSignature => format!(
                    "a type variable of a member's signature stands for every type a caller of the member may choose, so a binding cannot rely on `{}` being one particular type",
                    variable
                ),
            }),
            ErrorKind::RecordTypeUnknown { supplier, .. } => {
                notes.push(
                    "a record's type is never worked out from the fields a declaration uses"
                        .to_string(),
                );
                notes.push(match supplier {
                    Supplier::Annotation => format!(
                        "a type annotation on `{}` would supply it",
                        self.declaration
                    ),
                    Supplier::AnnotationVariable => format!(
                        "the annotation on `{}` does not say which record type this is: it writes a type variable where the record type would be spelled out",
                        self.declaration
                    ),
                    Supplier::LetAnnotationVariable => {
                        "the annotation of the `let` binding does not say which record type this is: it writes a type variable where the record type would be spelled out"
                            .to_string()
                    }
                    Supplier::Body => format!(
                        "it is not part of `{}`'s type, so no annotation on `{}` could supply it",
                        self.declaration, self.declaration
                    ),
                    Supplier::Cycle => format!(
                        "`{}` is in a cycle of declarations without annotations, and none of them supplies the type of a record another one reads; a type annotation takes a declaration out of the cycle",
                        self.declaration
                    ),
                });
            }
            ErrorKind::MissingField {
                form: RecordUse::Update,
                ..
            } => notes.push(
                "an update cannot add a field: each label it names must already be a field of the record it updates"
                    .to_string(),
            ),
            ErrorKind::MissingField {
                form: RecordUse::Pattern,
                ..
            } => notes.push(
                "a record pattern names some of the fields of the record it matches, and each label it names must be one of them"
                    .to_string(),
            ),
            ErrorKind::NoRecordInstance {
                class,
                superclass_of,
                ..
            } => {
                if let Some(subclass) = superclass_of {
                    notes.push(format!(
                        "`{}` is a superclass of `{}`, which is required of the record",
                        class.unqualified_name(),
                        subclass.unqualified_name()
                    ));
                }
                notes.push(
                    "a record type is the head of no instance, so a class reaches one only by saying how it is derived, and a derivation walks a record's fields"
                        .to_string(),
                );
                notes.push(format!(
                    "`{}` carries no derivation",
                    class.unqualified_name()
                ));
            }
            ErrorKind::NoInstance {
                class,
                tpe,
                needed_by,
                field,
                ..
            } => {
                let class = class.unqualified_name();

                if let Some(field) = field {
                    notes.push(format!(
                        "`{}` is required of a record's fields, one at a time, in the order of their labels: this is the field `{}` of `{}`",
                        class,
                        field.label.as_str(),
                        Spelled(&field.record, &self.spellings)
                    ));
                }

                notes.push(match tpe.as_ref() {
                    Type::Fun { .. } => {
                        "a function type has no instances: no instance can be declared for one"
                            .to_string()
                    }
                    _ => format!(
                        "an instance of `{}` for this type is declared in the module that declares `{}` or in the module that declares the type, and none is in scope here",
                        class, class
                    ),
                });

                if let Some(required) = needed_by {
                    notes.push(format!(
                        "it is needed because `{}` is required here, and the instance of `{}` that answers that asks the same of this type",
                        predicate_text(required, &self.spellings),
                        required.class.unqualified_name()
                    ));
                }
            }
            ErrorKind::MissingConstraint {
                class,
                variable,
                written,
                ..
            } => notes.push(match written {
                Written::Annotation => format!(
                    "add `{} {}` to the constraints of the annotation on `{}`",
                    class.unqualified_name(),
                    variable,
                    self.declaration
                ),
                Written::InstanceContext => format!(
                    "add `{} {}` to the context of the instance",
                    class.unqualified_name(),
                    variable
                ),
                Written::MemberSignature => format!(
                    "`{}` is bound by the signature of the member and not by the head of the instance, so no context of the instance can constrain it: the binding has to hold for every `{}`, and cannot need `{} {}`; change the binding, or the member's signature",
                    variable,
                    variable,
                    class.unqualified_name(),
                    variable
                ),
                Written::Derivation => format!(
                    "a derivation's bindings carry no context, so the binding has to hold for every `{}` and cannot need `{} {}`; change the binding, or the member's signature",
                    variable,
                    class.unqualified_name(),
                    variable
                ),
            }),
            ErrorKind::ConstraintNeedsAnnotation { stated, .. } => {
                notes.push(
                    "a constraint is never inferred: it is part of a type only where an annotation writes it"
                        .to_string(),
                );
                notes.push(format!(
                    "`{}` is what the declaration has to state: `{} : {}`",
                    self.declaration, self.declaration, stated
                ));
            }
            ErrorKind::UndeterminedConstraint { .. } => notes.push(format!(
                "the type is not part of `{}`'s type, so no annotation on `{}` could say which it is",
                self.declaration, self.declaration
            )),
            ErrorKind::NotInReach {
                missing: Missing::KernelReference(_),
                ..
            } => notes.push(
                "nothing in the compiler builds a kernel reference, so this is a defect in the compiler and not in the source"
                    .to_string(),
            ),
            ErrorKind::NotInReach { .. } => notes.push(
                "the name resolved, so this is a defect in the compiler and not in the source: it was checked against fewer declarations than it was resolved against"
                    .to_string(),
            ),
            _ => (),
        }

        notes
    }

    /// A caret under the text that disagrees, and — when inference can say where the
    /// type it disagrees with came from — a second, secondary one under that.
    ///
    /// Falls back to underlining the whole declaration when the failing constraint
    /// has no position, which is what a term built by hand, or one translated from a
    /// canonical node with no span, produces.
    fn labels(&self) -> Vec<SpanLabel> {
        let mut labels = Vec::new();

        match &self.kind {
            ErrorKind::UnboundVariable { span, .. } => {
                if let Some(span) = span.span() {
                    labels.push(SpanLabel {
                        span,
                        message: "not found in this scope".to_owned(),
                        primary: true,
                        file: None,
                    });
                }
            }
            ErrorKind::NotInReach { span, .. } => {
                if let Some(span) = span.span() {
                    labels.push(SpanLabel {
                        span,
                        message: "the type checker cannot read this".to_owned(),
                        primary: true,
                        file: None,
                    });
                }
            }
            kind @ (ErrorKind::RecordTypeUnknown { .. }
            | ErrorKind::MissingField { .. }
            | ErrorKind::NotARecord { .. }) => {
                if let Some((span, message)) = kind.record_use_label()
                    && let Some(span) = span.span()
                {
                    labels.push(SpanLabel {
                        span,
                        message,
                        primary: true,
                        file: None,
                    });
                }

                // As a mismatch's below, and for the same two reasons drawn only beside
                // a primary label on other text.
                if let (Some(primary), Some(because)) = (labels.first(), kind.record_use_because())
                    && let Some(span) = because.explains_beside(primary.span)
                {
                    labels.push(SpanLabel {
                        span,
                        message: because.reason.explains().to_owned(),
                        primary: false,
                        file: None,
                    });
                }
            }
            kind => {
                if let Some(origin) = kind.origin() {
                    if let Some(span) = origin.span.span() {
                        labels.push(SpanLabel {
                            span,
                            message: origin.reason.describes().to_owned(),
                            primary: true,
                            file: None,
                        });
                    }

                    // Only worth drawing once the primary one exists: on its own it
                    // would be a caret under the annotation with nothing to contrast
                    // it against. `Cause::explains_beside` says which causes are not
                    // worth drawing at all.
                    if let (Some(primary), Some(because)) = (labels.first(), origin.explanation())
                        && let Some(span) = because.explains_beside(primary.span)
                    {
                        labels.push(SpanLabel {
                            span,
                            message: because.reason.explains().to_owned(),
                            primary: false,
                            file: None,
                        });
                    }

                    // The name's own side, unless it says nothing new: a parameter's
                    // type and the result's are often both the annotation's.
                    if !labels.is_empty()
                        && let Some(cause) = origin.name_explanation()
                        && let Some(span) = cause.span.span()
                        && labels.iter().all(|label| label.span != span)
                    {
                        labels.push(SpanLabel {
                            span,
                            message: "its type comes from here".to_owned(),
                            primary: false,
                            file: None,
                        });
                    }
                }
            }
        }

        if labels.is_empty()
            && let Some(span) = self.span.span()
        {
            labels.push(SpanLabel {
                span,
                message: format!("in `{}`", self.declaration),
                primary: true,
                file: None,
            });
        }

        labels
    }
}

/// The note for two record types that failed to unify because their label sets
/// differ, naming the labels each has that the other lacks; `None` for any other pair,
/// two record types of one label set included — they failed on a field's type, which
/// the headline names.
///
/// "First" and "second" are the headline's order, which is the constraint's.
fn label_difference(left: &Type, right: &Type) -> Option<String> {
    let (Type::Record(left), Type::Record(right)) = (left, right) else {
        return None;
    };

    let only = |of: &BTreeMap<Name, Type>, other: &BTreeMap<Name, Type>| -> Vec<String> {
        of.keys()
            .filter(|label| !other.contains_key(*label))
            .map(|label| format!("`{}`", label.as_str()))
            .collect()
    };
    let only_left = only(left, right);
    let only_right = only(right, left);

    let clause = |which: &str, labels: &[String], other: &str| {
        let fields = if labels.len() == 1 {
            "a field"
        } else {
            "fields"
        };
        format!(
            "the {} record type has {} {} that the {} does not",
            which,
            fields,
            labels.join(", "),
            other
        )
    };

    match (only_left.is_empty(), only_right.is_empty()) {
        (true, true) => None,
        (false, true) => Some(clause("first", &only_left, "second")),
        (true, false) => Some(clause("second", &only_right, "first")),
        (false, false) => Some(format!(
            "{}, and the second has {} {} that the first does not",
            clause("first", &only_left, "second"),
            if only_right.len() == 1 {
                "a field"
            } else {
                "fields"
            },
            only_right.join(", ")
        )),
    }
}

/// What [`type_check_recovering`] found in one module: an answer for every declaration,
/// and every error inference reported, side by side.
#[derive(Debug)]
pub struct TypeCheck {
    /// One [`Solved`] per declaration, keyed the way `module.values` is. A declaration
    /// inference reported an error for is here as [`Solved::Rejected`], and its error is
    /// in [`errors`](Self::errors).
    pub solved: HashMap<Name, Solved>,
    /// One entry per instance the module declares, in the order
    /// [`canonical::Module::instances`] holds them: what each is for and an answer for
    /// every binding of its body.
    pub instances: Vec<SolvedInstance>,
    /// The classes of this module with a derivation binding that was rejected, by name.
    /// The error is in [`errors`](Self::errors), at the class.
    pub rejected_derivations: Vec<Name>,
    /// Every binding of this module's classes' derivations that did not check, classes in
    /// the order of their names: one whose check reported an error, which is in
    /// [`errors`](Self::errors) — a binding the typer could not translate
    /// ([`ErrorKind::NotInReach`]) included — and one the typer walked past, a name its
    /// environment does not hold ([`Solved::UnboundName`]).
    pub unchecked_derivations: Vec<UncheckedDerivation>,
    /// Every binding of this module's classes' derivations that did check, classes in the
    /// order of their names, each derivation's bindings in the order the chapter lists them.
    pub derivations: Vec<SolvedDerivation>,
    /// Every error inference reported, one per rejected declaration, binding or instance.
    /// Empty means the module type checked.
    pub errors: Vec<Error>,
}

/// [`type_check_recovering`], reduced to a module that either type checked or did not:
/// the solved map when no declaration failed, every error otherwise.
pub fn type_check(
    module: &Module,
    interfaces: &HashMap<Name, Interface>,
) -> Result<HashMap<Name, Solved>, Vec<Error>> {
    let TypeCheck { solved, errors, .. } = type_check_recovering(module, interfaces);

    if errors.is_empty() {
        Ok(solved)
    } else {
        Err(errors)
    }
}

/// Type check one canonical module and hand back what it solved, reporting every value
/// whose inference produced a reportable error rather than stopping at the first — the
/// shape `compile_package` is built to accumulate.
///
/// # What comes back
///
/// One [`Solved`] per declaration, keyed the way `module.values` is, whether or not
/// any declaration failed. A declaration the typer could not type is present and says
/// so; none is ever merely absent, because absent is indistinguishable from
/// checked-and-fine to whatever reads this next
/// ([`DEC-18` decision 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md)). One that inference
/// reported an error for is [`Solved::Rejected`], with the error in
/// [`TypeCheck::errors`], so a module with a type error still has a typed term for
/// each of its other declarations
/// ([`DEC-23` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md)).
///
/// The term inside [`Solved::Typed`] is the one `annotate` built, with `unify`'s final
/// substitution applied to every node rather than to the declaration's own type alone.
/// That interior is the point — a backend needs the type of each sub-expression, not
/// just of the declaration containing it.
///
/// Every instance the module declares is answered for the same way, one
/// [`SolvedInstance`] each, with a [`Solved`] for each binding of its body: a binding is a
/// declaration whose annotation is the member's signature at the instance's type.
///
/// # Where an [`Error`] is built
///
/// Here, and only here: this is the last frame that holds the `canonical::Value`, so
/// it is the only one that knows the declaration's name and its span. What went
/// *wrong* and *where inside the declaration* comes up from inference on the
/// [`ErrorKind`]; see [`Error`].
///
/// # What a declaration is checked against
///
/// `interfaces` is the map `module` was canonicalized against. Every value and union
/// it exposes is put in the typer's environment beside this module's own, so a
/// declaration that forwards an imported value, builds an imported constructor or
/// matches on one is checked like any other. Each use of one of those names gets a
/// fresh instance of its declared type, so one declaration can use `Just` or
/// `Maybe.withDefault` at two types — see `Types`.
///
/// A declaration of this module written without an annotation is there too, at the type
/// inferred for it: those are inferred first, each after the ones it mentions, and
/// declarations that mention each other are inferred together (`infer_group`). One that
/// does not check has no type, and a declaration that mentions it is
/// [`Solved::UnboundName`]: not checked, and not blamed.
///
/// A name's entry is a context and a type (`Scheme`). A class member's is its
/// signature with its class's constraint in front, from the module's own classes and from
/// every imported interface's; a function's is its annotation's context and type. Each
/// use of one raises the obligations its context asks, which are answered once the
/// declaration's equations are solved — see the `classes` module.
pub fn type_check_recovering(module: &Module, interfaces: &HashMap<Name, Interface>) -> TypeCheck {
    // A `module foreign` facade uses synthetic placeholder bodies, so there is nothing
    // to infer — but every declaration still has to be accounted for, so each is
    // returned saying why it has no term.
    if module.binding_foreign {
        return TypeCheck {
            solved: module
                .values
                .keys()
                .map(|name| (name.clone(), Solved::NoBody))
                .collect(),
            instances: Vec::new(),
            rejected_derivations: Vec::new(),
            unchecked_derivations: Vec::new(),
            derivations: Vec::new(),
            errors: Vec::new(),
        };
    }

    // Start at a high offset to avoid collisions with the counter inside
    // Types::new() (which starts at 10) used during inference.
    let mut counter = 10_000u32;

    // First pass: build global env from every declared type in reach — the values
    // each imported interface exposes, then this module's own annotated values, broken
    // ones included. The unannotated ones join it as they are inferred, below.
    let mut global: HashMap<String, Scheme> = HashMap::new();

    // An imported value is keyed the way a `VarForeign` reference spells it: its name
    // qualified by the package and module that declared it ([`environment_key`]). That
    // is the only key, so it cannot collide with a local name or with a same-named value
    // of another module, in this package or another. An operator's backing function the
    // header did not expose by name is in `infix_functions` rather than `values`, and an
    // operator resolves to a `VarForeign` naming it all the same. A value only a class's
    // derivation names is in `derivation_values`, and a derived instance here refers to it;
    // a member of an unexposed class it names is in `derivation_classes`.
    for interface in interfaces.values() {
        for (name, signature) in interface
            .values
            .iter()
            .chain(&interface.infix_functions)
            .chain(&interface.derivation_values)
        {
            let scheme = scheme_of(&signature.tpe, &signature.context, &mut counter);
            let qname = interface.module_name.qualify_name(name);
            global.insert(environment_key(&qname), scheme);
        }

        // A member is in no interface's `values`: it travels with its class, and is
        // declared here the way a value is, under the name a `VarForeign` spells.
        for (class_name, signature) in interface
            .classes
            .iter()
            .chain(&interface.derivation_classes)
        {
            insert_members(
                &mut global,
                &interface.module_name,
                class_name,
                signature,
                &mut counter,
            );
        }

        // What a class's derivations name of modules this one may not import.
        let imports = &interface.derivation_imports;
        for (qname, signature) in &imports.values {
            let scheme = scheme_of(&signature.tpe, &signature.context, &mut counter);
            global.insert(environment_key(qname), scheme);
        }
        for (class, signature) in &imports.classes {
            let declaring = ModuleName::new(class.package().clone(), class.module_name());
            insert_members(
                &mut global,
                &declaring,
                &class.unqualified_name(),
                signature,
                &mut counter,
            );
        }
    }

    // This module's own classes' members, under the name a `VarTopLevel` spells.
    for (class_name, class) in &module.classes {
        insert_members(
            &mut global,
            &module.name,
            class_name,
            &class.signature,
            &mut counter,
        );
    }

    // A declaration canonicalization recorded as broken is declared by its annotation,
    // when that canonicalized, exactly as an annotated one is: a caller is checked
    // against the type the declaration was written with, whatever is wrong with its body.
    let annotated = module
        .values
        .iter()
        .filter_map(|(name, value)| match value {
            canonical::Value::TypedValue { tpe, context, .. } => Some((name, tpe, context)),
            canonical::Value::Value { .. } => None,
        });
    let broken = module
        .broken
        .iter()
        .filter_map(|broken| Some((&broken.name, broken.tpe.as_ref()?, &broken.context)));

    for (name, tpe, context) in annotated.chain(broken) {
        let scheme = scheme_of(tpe, context, &mut counter);
        // Add both qualified (e.g. "test-project:Test.not") and unqualified (e.g.
        // "not") names
        let qname = environment_key(&module.name.qualify_name(name));
        global.insert(qname, scheme.clone());
        global.insert(name.as_str().to_string(), scheme);
    }

    // What the canonical AST is read against: every union in reach, their
    // constructors and the arity of each of this module's declarations. See
    // [`Translation`].
    let translation = Translation::of(module, interfaces);

    // Second pass: add constructor types to global from every union in reach, this
    // module's own and every imported interface's alike.
    for (type_name, union_type) in &translation.unions {
        // Fresh type vars for each ADT type parameter (e.g. "a" in Maybe a)
        let mut adt_var_map: HashMap<String, TypeVariable> = HashMap::new();
        for tv_name in &union_type.variables {
            counter += 1;
            adt_var_map.insert(
                tv_name.as_str().to_string(),
                TypeVariable::flexible(counter),
            );
        }

        // Build result type: Adt(type_name, [TypeVar for each param])
        let result_args: Vec<Type> = union_type
            .variables
            .iter()
            .map(|v| Type::Variable(adt_var_map[v.as_str()].clone()))
            .collect();
        let result_type = Type::Adt(type_name.clone(), result_args);

        for ctor in &union_type.variants {
            let ctor_type = if ctor.type_parameters.is_empty() {
                result_type.clone()
            } else {
                let mut translate_var_map = adt_var_map.clone();
                let params: Vec<Type> = ctor
                    .type_parameters
                    .iter()
                    .map(|t| canonical_type_to_typer_type(t, &mut translate_var_map, &mut counter))
                    .collect();
                // Build Fun type: p1 -> p2 -> ... -> result_type
                params
                    .into_iter()
                    .rev()
                    .fold(result_type.clone(), |acc, p| Type::Fun {
                        param_tpe: Box::new(p),
                        return_tpe: Box::new(acc),
                    })
            };

            // Registered under the qualified name a `VarConstructor` spells —
            // "zelkova-core:Maybe.Just", named by the package and module that declared
            // the union — and, for this module's own unions only, under the bare name
            // too. A union of another package's module of the same name is not this
            // module's own: its `QualName` differs in the package.
            let qname = type_name.sibling(&ctor.name);
            if module.name.qualify_name(&type_name.unqualified_name()) == *type_name {
                global.insert(
                    ctor.name.as_str().to_string(),
                    Scheme::unconstrained(ctor_type.clone()),
                );
            }
            global.insert(environment_key(&qname), Scheme::unconstrained(ctor_type));
        }
    }

    // The constructor of `Basics.Position` builds the place of a constructor from an
    // `Int`. A module that declares `Position` has declared it above, and one that does
    // not still has a derived instance that builds one.
    let (position_name, _) = position_constructor();
    global
        .entry(environment_key(&position_name))
        .or_insert_with(|| {
            Scheme::unconstrained(Type::Fun {
                param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                return_tpe: Box::new(position_type()),
            })
        });

    let spellings = Spellings::of(&module.name, interfaces);
    let table = classes::ClassTable::of(module, interfaces);
    let mut errors: Vec<Error> = vec![];
    let mut solved: HashMap<Name, Solved> = HashMap::new();
    let value_error = |name: &Name, value: &canonical::Value, kind| Error {
        kind,
        span: value.span(),
        declaration: name.clone(),
        within: Within::Value,
        spellings: spellings.clone(),
    };

    // Third pass, first half: infer the declarations written without an annotation, each
    // group after the ones it mentions, and put each one's type in the environment for
    // everything checked after it. One that fails is left out, and a declaration that
    // mentions it is walked past ([`Solved::UnboundName`]) rather than blamed for it.
    for group in canonical::inference_groups(&module.values) {
        let mut names = Vec::new();
        let mut spans = Vec::new();
        let mut terms = Vec::new();
        for name in group {
            let value = &module.values[name];
            match value_to_term_and_annotation(value, &translation, &HashMap::new(), &mut counter) {
                Ok((term, _)) => {
                    terms.push(LetTerm {
                        name: environment_key(&module.name.qualify_name(name)),
                        annotation: None,
                        value: term,
                    });
                    names.push(name);
                    spans.push(value.spans().clone());
                }
                // Nothing was checked, and the error says why rather than the declaration
                // going missing: see [`ErrorKind::NotInReach`]. The rest of its group
                // mentions a name that has no type.
                Err(kind) => {
                    errors.push(value_error(name, value, kind));
                    solved.insert(name.clone(), Solved::Rejected);
                }
            }
        }

        match infer_group(terms, &spans, &global, &table) {
            Ok(terms) => {
                for (name, term) in names.into_iter().zip(terms) {
                    global.insert(
                        environment_key(&module.name.qualify_name(name)),
                        Scheme::unconstrained(term.tpe.clone()),
                    );
                    solved.insert(
                        name.clone(),
                        Solved::Typed {
                            term: Box::new(term),
                            context: Vec::new(),
                        },
                    );
                }
            }
            Err(GroupFailure::Unbound { name, span }) => {
                for member in names {
                    let name = name.clone();
                    solved.insert(member.clone(), Solved::UnboundName { name, span });
                }
            }
            Err(GroupFailure::Rejected(kinds)) => {
                for (member, kind) in kinds {
                    if let Some(name) = names.get(member) {
                        errors.push(value_error(name, &module.values[*name], kind));
                    }
                }
                for member in names {
                    solved.insert(member.clone(), Solved::Rejected);
                }
            }
        }
    }

    // Second half: check each annotated value. A value that fails is recorded and the pass
    // moves on, so one broken declaration cannot hide the others.
    //
    // In the order of their names, because each declaration's rigid variables are numbered
    // from `counter` and stay in the types that come back: an order that depended on the
    // hash map would number the same declaration differently from one run to the next.
    let mut annotated: Vec<(&Name, &canonical::Value)> = module
        .values
        .iter()
        .filter(|(_, value)| matches!(value, canonical::Value::TypedValue { .. }))
        .collect();
    annotated.sort_by(|left, right| left.0.cmp(right.0));
    for (name, value) in annotated {
        // The annotation is handed to inference rather than checked against its
        // result afterwards, which is what lets a mismatch *inside* the body know
        // that the type it failed against came from the annotation. Checking the two
        // whole types at the end could only ever say "this declaration is `Int` and
        // its body is something else", with the caret across the lot.
        let answer =
            value_to_term_and_annotation(value, &translation, &HashMap::new(), &mut counter)
                .and_then(|(term, annotation)| solve(term, annotation, &global, &table))
                // The declaration is answered for as well as reported, so the rest of the
                // module keeps the terms it solved.
                .unwrap_or_else(|kind| {
                    errors.push(value_error(name, value, kind));
                    Solved::Rejected
                });
        solved.insert(name.clone(), answer);
    }

    // Every error so far is a value's, and they are reported in the order of the values'
    // names whichever half found them.
    errors.sort_by(|left, right| left.declaration.cmp(&right.declaration));

    // Fourth pass: the derivations of this module's own classes. A derived instance carries
    // these bindings placed in its members, but a class that nothing derives has them
    // checked all the same, and an error in one is at the class, where it was written. It
    // runs before the instances so that an instance derived from a class whose derivation
    // is wrong does not report the same mistake again in the members it was given.
    let mut unchecked_derivations = Vec::new();
    let mut derivations = Vec::new();
    let rejected_derivations = DerivationCheck {
        global: &global,
        table: &table,
        translation: &translation,
        spellings: &spellings,
    }
    .of(
        module,
        &mut counter,
        &mut errors,
        &mut unchecked_derivations,
        &mut derivations,
    );
    let rejected: HashSet<QualName> = rejected_derivations
        .iter()
        .map(|class| module.name.qualify_name(class))
        .collect();

    // Fifth pass: every instance, which is checked as a declaration is — its bindings
    // are values whose annotation is the member's signature at the instance's type — and
    // as a whole, for the superclasses its class asks of it.
    let instances = module
        .instances
        .iter()
        .map(|instance| {
            let check = InstanceCheck {
                global: &global,
                table: &table,
                translation: &translation,
                spellings: &spellings,
                rejected: &rejected,
            };
            check.of(instance, &mut counter, &mut errors)
        })
        .collect();

    TypeCheck {
        solved,
        instances,
        rejected_derivations,
        unchecked_derivations,
        derivations,
        errors,
    }
}

/// Infer one declaration, or one binding of an instance, to the [`Solved`] it ends up as:
/// its typed term, or the entry saying it names a declaration that has no type. An error to
/// report is the `Err`.
fn solve(
    term: Term,
    annotation: Option<Annotation>,
    global: &HashMap<String, Scheme>,
    table: &classes::ClassTable,
) -> Result<Solved, ErrorKind> {
    match infer_annotated(term, global.clone(), annotation, table) {
        // An unbound variable here is a declaration that has no type, not a mistake of
        // this one — see [`Solved::UnboundName`].
        Err(ErrorKind::UnboundVariable { name, span }) => Ok(Solved::UnboundName { name, span }),
        Err(kind) => Err(kind),
        Ok((term, context)) => Ok(Solved::Typed {
            term: Box::new(term),
            context,
        }),
    }
}

/// Why [`infer_group`] typed none of a group's declarations.
enum GroupFailure {
    /// A member mentions a name the environment does not hold, so nothing of the group
    /// was checked.
    Unbound { name: String, span: NodeSpan },
    /// The errors to report, each with the position in the group of the member it was
    /// found in.
    Rejected(Vec<(usize, ErrorKind)>),
}

/// Infer the declarations of one group of [`canonical::inference_groups`] together, to a
/// typed term each, in the order given. Each term's `name` is the declaration's
/// [`environment_key`], which is what a reference to it spells.
///
/// A member mentions every other at one type, the way a declaration mentions itself, and
/// the caller generalises: nothing outside the group has a use of a member yet, so every
/// variable left in a member's type is quantified. `spans` is where each declaration was
/// written.
///
/// Each member is solved on its own first, with whatever it says of the others and nothing
/// of what they say of it. Its field constraints are read there, so no other member supplies
/// a record type to it. For what a caller would supply that is [the
/// rule](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-use-does-not-decide-a-records-type); for the type of a
/// member it calls, the chapter says nothing about a cycle (`SPEC-47`). Solving alone also
/// gives each member the error that is its own. Then the members are solved together, and what fails there is a
/// disagreement between two of them, blamed on the member whose text the failing
/// constraint is about.
///
/// The class obligations are read last, each member's own, against what the whole group
/// solved: a type another member determines is determined. One that nothing determines is
/// [`ErrorKind::ConstraintNeedsAnnotation`] at the member that raised it, so no scheme that
/// leaves here has a constraint.
fn infer_group(
    group: Vec<LetTerm>,
    spans: &[DeclarationSpans],
    global: &HashMap<String, Scheme>,
    table: &classes::ClassTable,
) -> Result<Vec<TypedTerm>, GroupFailure> {
    let mut types = Types::new();
    types.extends_with(global.clone());

    let typed = match annotate::annotate_group(group, &mut types, &mut Vec::new()) {
        Ok(typed) => typed,
        Err(ErrorKind::UnboundVariable { name, span }) => {
            return Err(GroupFailure::Unbound { name, span });
        }
        // `annotate` raises no other today.
        Err(kind) => return Err(GroupFailure::Rejected(vec![(0, kind)])),
    };

    // A member's own equations start with the one between its name and its value, so that a
    // use of it inside its own body is held to what its parameters and body say. The name's
    // type is on the left because that is the one `unify` solves: the value's keeps its own
    // variable, so nothing but a use of the name is explained by this equation.
    let binder_equation = |member: &TypedLetTerm| {
        Constraint::new(
            member.binder.tpe.clone(),
            member.value.tpe.clone(),
            Reason::DeclarationBody,
            member.value.span,
        )
    };

    let mut rejected = Vec::new();
    let mut solution = Substitution::empty();
    let mut equations: Vec<Constraint> = typed.iter().map(binder_equation).collect();
    let mut fields = Vec::new();
    let mut holes = Vec::new();
    let mut obligations = Vec::new();

    for (index, member) in typed.iter().enumerate() {
        let own = constraint::collect(&member.value);

        let mut own_equations = vec![binder_equation(member)];
        own_equations.extend(own.equations.iter().cloned());
        let declaration = unifier::Declaration {
            holes: &own.holes,
            declared: &member.value.tpe,
            annotated: false,
        };
        match unifier::solve(own_equations, placed_after(1, &own.fields), &declaration) {
            Ok(substitution) => solution = substitution,
            Err(mut kind) => {
                if let ErrorKind::RecordTypeUnknown { supplier, .. } = &mut kind
                    && typed.len() > 1
                    && *supplier == Supplier::Body
                {
                    *supplier = Supplier::Cycle;
                }
                rejected.push((index, kind));
            }
        }

        fields.extend(placed_after(equations.len(), &own.fields));
        equations.extend(own.equations);
        holes.extend(own.holes);
        obligations.push(own.obligations);
    }

    if !rejected.is_empty() {
        return Err(GroupFailure::Rejected(rejected));
    }

    // A group of one has just been solved whole.
    if let [first, _, ..] = typed.as_slice() {
        // Every field constraint was decided by its own member or is explained by a hole of
        // it, and more equations undo neither, so the type `declaration` gives is not read:
        // it only words the error for a constraint left undecided.
        let declaration = unifier::Declaration {
            holes: &holes,
            declared: &first.value.tpe,
            annotated: false,
        };
        solution = unifier::solve(equations, fields, &declaration)
            .map_err(|kind| GroupFailure::Rejected(vec![(blamed(spans, &kind), kind)]))?;
    }

    types
        .check_let_variables(&solution)
        .map_err(|kind| GroupFailure::Rejected(vec![(blamed(spans, &kind), kind)]))?;

    for (index, (member, obligations)) in typed.iter().zip(obligations).enumerate() {
        let declared = classes::Declared {
            tpe: &member.value.tpe,
            annotated: false,
            given: &[],
            names: &[],
            member_variables: &[],
            written: Written::Annotation,
        };
        if let Err(kind) = classes::discharge(table, obligations, &solution, &declared) {
            rejected.push((index, kind));
        }
    }

    if !rejected.is_empty() {
        return Err(GroupFailure::Rejected(rejected));
    }

    Ok(typed
        .into_iter()
        .map(|member| solution.apply_term(member.value))
        .collect())
}

/// The position in `spans` of the declaration `kind` is written in, or the first when it
/// says no place.
fn blamed(spans: &[DeclarationSpans], kind: &ErrorKind) -> usize {
    kind.span()
        .span()
        .and_then(|at| spans.iter().position(|written| written.enclose(at)))
        .unwrap_or(0)
}

/// `fields`, with the place each is read at moved along by the `before` equations its
/// declaration's own are put after.
fn placed_after(before: usize, fields: &[FieldConstraint]) -> Vec<FieldConstraint> {
    fields
        .iter()
        .map(|field| FieldConstraint {
            read_at: field.read_at.map(|at| at + before),
            ..field.clone()
        })
        .collect()
}

/// What an instance's bindings are checked under: the type the instance is for, where its
/// head line was written, and what its context gives of the head's variables.
struct InstanceScope<'a> {
    head: &'a Type,
    span: NodeSpan,
    given: &'a [(QualName, TypeVariable)],
    names: &'a [(TypeVariable, Name)],
}

/// What checking an instance reads besides the instance itself.
struct InstanceCheck<'a> {
    global: &'a HashMap<String, Scheme>,
    table: &'a classes::ClassTable<'a>,
    translation: &'a Translation<'a>,
    spellings: &'a Spellings,
    /// The classes of this module whose derivations this pass rejected.
    rejected: &'a HashSet<QualName>,
}

impl InstanceCheck<'_> {
    /// Check `instance`: each of its bindings against its member's signature at the
    /// instance's type, and the instance as a whole against the superclasses its class
    /// has. Errors are pushed onto `errors`.
    ///
    /// The instance's context is *given* in both, as an annotation's is inside a
    /// declaration: the variables the head binds are variables of the unification, a
    /// constraint of the context is on one of them, and an obligation on that same
    /// variable is answered by it.
    ///
    /// A derived instance is checked like any other. Canonicalization gave it the members
    /// its class's derivation stands for and the context its type's arguments need, so its
    /// superclasses are discharged against that context, and an error in a generated
    /// binding is on the span of the word `derived`. Where the class's derivations were
    /// rejected, in this module or the one that declares it, the class has the error and a
    /// derived instance's members, which are generated out of the derivation that failed,
    /// report none of their own.
    fn of(
        &self,
        instance: &canonical::Instance,
        counter: &mut u32,
        errors: &mut Vec<Error>,
    ) -> SolvedInstance {
        let signature = &instance.signature;

        let mut variables: HashMap<String, TypeVariable> = HashMap::new();
        let head = instance_head_type(&signature.head, &mut variables, counter);
        let head = make_rigid(head, &mut variables, Binder::InstanceHead);
        let given: Vec<(QualName, TypeVariable)> = signature
            .context
            .iter()
            .filter_map(|constraint| {
                Some((
                    constraint.class.clone(),
                    variables.get(constraint.variable.as_str())?.clone(),
                ))
            })
            .collect();
        let context = given
            .iter()
            .map(|(class, variable)| Predicate {
                class: class.clone(),
                tpe: Type::Variable(variable.clone()),
            })
            .collect();
        let mut names: Vec<(TypeVariable, Name)> = variables
            .iter()
            .map(|(name, variable)| (variable.clone(), Name::new(name.clone())))
            .collect();
        names.sort_by(|left, right| left.1.cmp(&right.1));

        let text = signature.to_string();
        let class = self.table.class(&signature.class);

        let mut rejected = false;
        let mut bindings = Vec::new();

        // The members of an instance derived from a class whose derivations were rejected
        // restate the class's error, so an error in one is left to it.
        let restated = instance.derived
            && (self.rejected.contains(&signature.class)
                || class.is_some_and(|class| class.derivations_rejected));

        if let Some(class) = class {
            let obligations = class
                .superclasses
                .iter()
                .map(|superclass| classes::Obligation {
                    class: superclass.class.clone(),
                    tpe: head.clone(),
                    origin: Origin::new(Reason::SuperclassInstance, signature.span),
                })
                .collect();

            let declared = classes::Declared {
                tpe: &head,
                annotated: true,
                given: &given,
                names: &names,
                member_variables: &[],
                written: Written::InstanceContext,
            };

            if let Err(kind) =
                classes::discharge(self.table, obligations, &Substitution::empty(), &declared)
            {
                rejected = true;
                errors.push(Error {
                    kind,
                    span: signature.span,
                    declaration: Name::new(text.clone()),
                    within: Within::Instance,
                    spellings: self.spellings.clone(),
                });
            }
        }

        for value in &instance.bindings {
            let canonical::Value::Value { name, .. } = value else {
                continue;
            };

            let scope = InstanceScope {
                head: &head,
                span: signature.span,
                given: &given,
                names: &names,
            };

            let answer = match self.binding(name, value, class, &scope, counter) {
                Ok(answer) => answer,
                Err(kind) => {
                    if !restated {
                        errors.push(Error {
                            kind,
                            span: value.span(),
                            declaration: name.clone(),
                            within: Within::Binding(text.clone()),
                            spellings: self.spellings.clone(),
                        });
                    }
                    Solved::Rejected
                }
            };
            bindings.push((name.clone(), answer));
        }

        SolvedInstance {
            head,
            context,
            bindings,
            rejected,
        }
    }

    /// One binding `name` of an instance's body, inferred against the signature of the
    /// member it defines, with the class variable replaced by the instance's head. The
    /// `Err` is the error to report: the binding does not translate, or inference rejected
    /// it.
    ///
    /// A binding with no member to be held to is [`Solved::Rejected`] and reports nothing
    /// here: its class did not canonicalize, does not have a member of that name, or has
    /// a member whose signature does not mention the class variable, and canonicalization
    /// has reported that.
    fn binding(
        &self,
        name: &Name,
        value: &canonical::Value,
        class: Option<&canonical::ClassSignature>,
        scope: &InstanceScope,
        counter: &mut u32,
    ) -> Result<Solved, ErrorKind> {
        let Some((class, member)) = class.and_then(|class| {
            class
                .members
                .iter()
                .find(|member| &member.name == name)
                .map(|member| (class, member))
        }) else {
            return Ok(Solved::Rejected);
        };

        let (term, _) =
            value_to_term_and_annotation(value, self.translation, &HashMap::new(), counter)?;

        // The member's signature has the class variable free in it. It is translated like
        // any annotation, and the variable it came out as is replaced by the head: every
        // other variable of the signature stays one of its own.
        let mut variables: HashMap<String, TypeVariable> = HashMap::new();
        let signature = canonical_type_to_typer_type(&member.tpe, &mut variables, counter);
        let signature = make_rigid(signature, &mut variables, Binder::MemberSignature);
        let Some(class_variable) = variables.get(class.variable.as_str()) else {
            return Ok(Solved::Rejected);
        };
        let tpe = Substitution::substitute(signature, class_variable, scope.head);

        // What the signature binds besides the class variable is the member's own, and is
        // written the way the class wrote it.
        let mut names = scope.names.to_vec();
        let mut member_variables = Vec::new();
        for (written, variable) in &variables {
            if variable != class_variable {
                names.push((variable.clone(), Name::new(written.clone())));
                member_variables.push(variable.clone());
            }
        }
        names.sort_by(|left, right| left.1.cmp(&right.1));

        // The head line stands where an annotation would: the span a mismatch with the
        // member's signature draws its second label under.
        let annotation = Annotation {
            tpe,
            span: scope.span,
            reason: Reason::InstanceMember,
            context: scope.given.to_vec(),
            names,
            member_variables,
            written: Written::InstanceContext,
        };

        solve(term, Some(annotation), self.global, self.table)
    }
}

/// `Basics.Position`'s one constructor, and where it sits: the compiler knows it by
/// name, as it knows the scalars ([`scalars::POSITION`]).
fn position_constructor() -> (QualName, Constructor) {
    let union = scalars::POSITION.qual_name();
    let name = Name::new(scalars::POSITION.name);

    (
        union.sibling(&name),
        Constructor {
            union,
            name,
            index: 0,
            arity: 1,
        },
    )
}

/// The type `Basics.Position`: what `differed` and `atConstructor` are handed.
fn position_type() -> Type {
    Type::Adt(scalars::POSITION.qual_name(), Vec::new())
}

/// What checking the derivations of a module's classes reads.
struct DerivationCheck<'a> {
    global: &'a HashMap<String, Scheme>,
    table: &'a classes::ClassTable<'a>,
    translation: &'a Translation<'a>,
    spellings: &'a Spellings,
}

impl DerivationCheck<'_> {
    /// Check the bindings of every derivation of `module`'s classes, each as a declaration
    /// annotated with the type the chapter gives its role over the type the member
    /// answers with — `matched : R`, `differed : Position -> Position -> R`,
    /// `atConstructor : Position -> R` and `combine : R -> R -> R`. Errors are pushed onto
    /// `errors`, classes in the order of their names. The classes with a binding that was
    /// rejected come back by name, in that order, and every binding that did not check,
    /// rejected or walked past, is pushed onto `unchecked`, and every binding that did is
    /// pushed onto `checked` with the term it was solved to.
    ///
    /// No context is given to a binding: none of them mentions the class variable, so each
    /// stands for every type that derives the class, and what one needs of a type is an
    /// instance in scope or an error. A variable the answer type holds is the member
    /// signature's own, and is rigid. `Comparable`'s `differed i j = compare i j` needs
    /// `Comparable Position`.
    fn of(
        &self,
        module: &Module,
        counter: &mut u32,
        errors: &mut Vec<Error>,
        unchecked: &mut Vec<UncheckedDerivation>,
        checked: &mut Vec<SolvedDerivation>,
    ) -> Vec<Name> {
        let mut classes: Vec<_> = module.classes.iter().collect();
        classes.sort_by(|left, right| left.0.cmp(right.0));

        let mut rejected = Vec::new();
        for (name, class) in classes {
            let before = errors.len();
            for derivation in &class.signature.derivations {
                for (role, value) in derivation.bindings.roles() {
                    // Unreachable today: a class's derivation bindings are built by
                    // `binding_value` (`canonical/derivation.rs`), which only builds
                    // `Value::Value`. The arm is the one place here that records nothing,
                    // so a second kind of value would pass for a checked binding.
                    let canonical::Value::Value { name: binding, .. } = value else {
                        continue;
                    };
                    let arity = value.arity();
                    match self.binding(derivation, role, value, counter) {
                        Ok(Solved::Typed { term, .. }) => {
                            checked.push(SolvedDerivation {
                                class: name.clone(),
                                member: derivation.member.clone(),
                                role,
                                term,
                                arity,
                                span: derivation.span,
                            });
                            continue;
                        }
                        // Walked past, for naming a declaration of this module that did not
                        // check. The error is that declaration's.
                        Ok(_) => {}
                        Err(kind) => {
                            errors.push(Error {
                                kind,
                                span: value.span(),
                                declaration: binding.clone(),
                                within: Within::Derivation(derivation.member.to_string()),
                                spellings: self.spellings.clone(),
                            });
                        }
                    }
                    unchecked.push(UncheckedDerivation {
                        class: name.clone(),
                        member: derivation.member.clone(),
                        binding: Unchecked {
                            name: binding.clone(),
                            spans: value.spans().clone(),
                            failed_chunks: Vec::new(),
                            reported: true,
                        },
                    });
                }
            }
            if errors.len() > before {
                rejected.push(name.clone());
            }
        }
        rejected
    }

    /// One binding of a derivation, inferred against the type its role has over the
    /// derivation's answer type, to what [`solve`] answers for it. The `Err` is the error to
    /// report: the binding does not translate, or inference rejected it.
    fn binding(
        &self,
        derivation: &canonical::Derivation,
        role: canonical::DerivationRole,
        value: &canonical::Value,
        counter: &mut u32,
    ) -> Result<Solved, ErrorKind> {
        let (term, _) =
            value_to_term_and_annotation(value, self.translation, &HashMap::new(), counter)?;

        let mut variables: HashMap<String, TypeVariable> = HashMap::new();
        let answer = canonical_type_to_typer_type(&derivation.result, &mut variables, counter);
        // A variable of the answer type is one the member's signature binds beyond the
        // class's, which every caller of the member chooses for itself: a binding is held
        // to every type it may stand for.
        let answer = make_rigid(answer, &mut variables, Binder::MemberSignature);
        let function = |parameters: Vec<Type>, result: Type| {
            parameters
                .into_iter()
                .rev()
                .fold(result, |result, parameter| Type::Fun {
                    param_tpe: Box::new(parameter),
                    return_tpe: Box::new(result),
                })
        };
        let tpe = match role {
            canonical::DerivationRole::Matched => answer.clone(),
            canonical::DerivationRole::Differed => {
                function(vec![position_type(), position_type()], answer.clone())
            }
            canonical::DerivationRole::AtConstructor => {
                function(vec![position_type()], answer.clone())
            }
            canonical::DerivationRole::Combine => {
                function(vec![answer.clone(), answer.clone()], answer.clone())
            }
        };

        let mut names: Vec<(TypeVariable, Name)> = variables
            .iter()
            .map(|(name, variable)| (variable.clone(), Name::new(name.clone())))
            .collect();
        names.sort_by(|left, right| left.1.cmp(&right.1));

        let annotation = Annotation {
            tpe,
            span: derivation.span,
            reason: Reason::DerivationBinding,
            context: Vec::new(),
            names,
            member_variables: Vec::new(),
            written: Written::Derivation,
        };

        solve(term, Some(annotation), self.global, self.table)
    }
}

/// The scheme a declared type and the context written in front of it make: the type as
/// the typer reads it, and each constraint on the variable it was translated to.
fn scheme_of(
    tpe: &canonical::Type,
    context: &[canonical::Constraint],
    counter: &mut u32,
) -> Scheme {
    let mut variables = HashMap::new();
    let tpe = canonical_type_to_typer_type(tpe, &mut variables, counter);
    let context = context
        .iter()
        .filter_map(|constraint| {
            Some(Predicate {
                class: constraint.class.clone(),
                tpe: Type::Variable(variables.get(constraint.variable.as_str())?.clone()),
            })
        })
        .collect();

    Scheme { context, tpe }
}

/// Declare the members of a class `module_name` declares, each under the name a
/// reference to it spells ([`environment_key`]): its signature, with the class's own
/// constraint in front.
fn insert_members(
    global: &mut HashMap<String, Scheme>,
    module_name: &ModuleName,
    class_name: &Name,
    class: &canonical::ClassSignature,
    counter: &mut u32,
) {
    let declared = module_name.qualify_name(class_name);

    for member in &class.members {
        let mut variables = HashMap::new();
        let tpe = canonical_type_to_typer_type(&member.tpe, &mut variables, counter);

        // Every member's signature mentions the class variable, so it is always found;
        // canonicalization rejects a class with a member that does not.
        let Some(variable) = variables.get(class.variable.as_str()) else {
            continue;
        };
        let context = vec![Predicate {
            class: declared.clone(),
            tpe: Type::Variable(variable.clone()),
        }];

        global.insert(
            environment_key(&module_name.qualify_name(&member.name)),
            Scheme { context, tpe },
        );
    }
}

// ── Translation helpers ───────────────────────────────────────────────────────

/// The key the typer's environment holds a declaration's type under: the package that
/// declares it, a `:`, then its qualified name — `zelkova-core:Maybe.withDefault`.
///
/// The package is in the key for the reason it is in a [`QualName`]: two packages may
/// each hold a module `Size`, and `Size.foo` alone would give both declarations one
/// entry, owned by whichever was inserted last. Neither a package name nor a module name
/// can contain a `:`, so no two declarations share a key, and no key is a bare name a
/// local is looked up by.
pub(crate) fn environment_key(qname: &QualName) -> String {
    format!("{}:{}", qname.package(), qname.to_name())
}

/// Union declarations, keyed by the qualified name of each declaration.
///
/// Keyed that way rather than by the spelling, so that a lookup answers "is this the
/// declaration that module named?" and not "is something spelled like that in reach?".
/// The two differ for every imported constructor whose type shares a name with a local
/// one, which is what `BUG-35` closed.
type Unions<'a> = HashMap<QualName, &'a canonical::UnionType>;

/// Everything the translation from the canonical AST reads besides the expression in
/// front of it.
///
/// Each of them answers a question the canonical node cannot: which union a constructor
/// belongs to and where in it, and how many arguments a call has to supply before it is a
/// direct call. All of them are facts of the module and of what it imports, which is why
/// they are gathered once here — the declaration being translated is the only thing that
/// changes between calls.
struct Translation<'a> {
    /// Every union in reach — this module's own, and every one an imported
    /// [`Interface`] exposes — keyed by the qualified name that identifies each
    /// declaration rather than by the spelling the `type` line wrote. A constructor
    /// carries the qualified name of the type it builds, so this key is what finds the
    /// declaration a constructor in a pattern belongs to — see [`translate_pattern`].
    ///
    /// An interface's union is its whole declaration ([`Interface::declared_unions`]),
    /// an opaque one's constructors included. No name an importer writes resolves to one
    /// of those, but a constructor the compiler names by its declaration does — a list
    /// literal's `Nil` and `Cons` ([`scalars::LIST`]) — and it is typed and placed like
    /// any other.
    unions: Unions<'a>,
    /// The constructors of every union in [`unions`](Self::unions), keyed the way a
    /// `VarConstructor` spells one, each with the place in its declaration both
    /// backends need.
    constructors: HashMap<QualName, Constructor>,
    /// How many parameters each of this module's declarations was written with.
    ///
    /// This is the callee's arity at a call site naming one of them, which is what
    /// decides an application's [`Saturation`]. The rule itself — parameter count, not
    /// arrow count — is [`canonical::Value::arity`], which `ir::build` reads too.
    arities: HashMap<Name, usize>,
    /// How many parameters each value an imported [`Interface`] exposes, or carries for a
    /// class's derivations, is emitted with
    /// ([`canonical::ValueSignature::arity`]), keyed the way a `VarForeign` spells it: its name
    /// qualified by the package and module that declared it.
    ///
    /// It is the same fact as [`arities`](Self::arities), recorded by the module that
    /// declared the value, so a call to it is saturated at the count its emitted function
    /// takes. It is also what [`ReferenceKind::Foreign`] carries, since a backend using an
    /// imported function as a value needs its arity too.
    foreign_arities: HashMap<QualName, usize>,
}

impl<'a> Translation<'a> {
    /// The translation for `module`, checked against `interfaces`.
    ///
    /// The interfaces' unions go in first and this module's own after them, so that if
    /// the map somehow held an interface of the module under check, the declarations
    /// in front of the typer are the ones that win.
    fn of(module: &'a Module, interfaces: &'a HashMap<Name, Interface>) -> Translation<'a> {
        let mut unions: Unions<'a> = HashMap::new();
        let mut foreign_arities = HashMap::new();

        for interface in interfaces.values() {
            for (name, union_type) in interface.declared_unions() {
                unions.insert(interface.module_name.qualify_name(name), union_type);
            }

            // Every value the typer's environment registers for this interface, so that
            // every `VarForeign` it can type has an arity here.
            for (name, signature) in interface
                .values
                .iter()
                .chain(&interface.infix_functions)
                .chain(&interface.derivation_values)
            {
                foreign_arities.insert(interface.module_name.qualify_name(name), signature.arity);
            }

            // A class member is in none of those three maps: it is no emitted function, and
            // `ir::specialise` resolves each use to an instance's member, so it has no
            // arity of its own to record. A `VarForeign` naming one still needs a count
            // here, and 0 is the one a call never reads as saturated.
            for class in interface
                .classes
                .values()
                .chain(interface.derivation_classes.values())
            {
                for member in &class.members {
                    foreign_arities.insert(interface.module_name.qualify_name(&member.name), 0);
                }
            }

            let imports = &interface.derivation_imports;
            for (name, union_type) in &imports.unions {
                unions.insert(name.clone(), union_type);
            }
            for (name, signature) in &imports.values {
                foreign_arities.insert(name.clone(), signature.arity);
            }
            for (name, class) in &imports.classes {
                for member in &class.members {
                    foreign_arities.insert(name.sibling(&member.name), 0);
                }
            }
        }

        for (name, union_type) in &module.types {
            unions.insert(module.name.qualify_name(name), union_type);
        }

        let mut constructors = constructors_of(&unions);
        // `Basics.Position`'s constructor is known whether or not an interface in reach
        // carries it, since a derived instance builds one and no module exposes it.
        let (position_name, position) = position_constructor();
        constructors.entry(position_name).or_insert(position);

        let arities = module
            .values
            .iter()
            .map(|(name, value)| (name.clone(), value.arity()))
            .collect();

        Translation {
            unions,
            constructors,
            arities,
            foreign_arities,
        }
    }

    /// A translation that knows these unions and nothing else: no arity is known, so
    /// every application of a declaration it produces is [`Saturation::Partial`], and a
    /// `VarForeign` has no term at all, since no interface publishes it.
    #[cfg(test)]
    fn of_types(unions: Unions<'a>) -> Translation<'a> {
        let constructors = constructors_of(&unions);

        Translation {
            unions,
            constructors,
            arities: HashMap::new(),
            foreign_arities: HashMap::new(),
        }
    }

    /// How many arguments the callee of an application spine takes, when this module
    /// knows.
    ///
    /// A declaration of this module, one of another module and a constructor each have
    /// one. `None` is what makes an application [`Saturation::Partial`], and it is the
    /// honest answer twice over: a local is a value rather than a declaration and has no
    /// arity at all, and a callee that is itself an expression — the result of a `case`,
    /// say — is a value too. A backend that cannot prove a call saturated goes through
    /// `$curry`, which is correct for both.
    fn callee_arity(&self, callee: &canonical::Expression) -> Option<usize> {
        match &callee.kind {
            // An imported declaration's arity first: this module may declare one of the
            // same unqualified name (see `canonical_expr_to_term`).
            canonical::ExpressionKind::VarTopLevel(qname) => self
                .foreign_arity(qname)
                .or_else(|| self.arities.get(&qname.unqualified_name()).copied()),
            canonical::ExpressionKind::VarForeign(qname, _, _) => self.foreign_arity(qname),
            canonical::ExpressionKind::VarConstructor(qname, _) => {
                self.constructors.get(qname).map(|ctor| ctor.arity)
            }
            _ => None,
        }
    }

    /// The arity of `qname`, a value another module declares, as its interface recorded
    /// it ([`canonical::ValueSignature::arity`]); `None` for one no interface in reach
    /// publishes.
    ///
    /// Every name canonicalization resolves to a `VarForeign` is one an interface in
    /// reach exposes, so for one `None` is not an answer a checked module gets: it is what
    /// a translation built from no interfaces ([`of_types`](Self::of_types)) says. For the
    /// name of a `VarTopLevel`, `None` says no interface publishes it, as for a
    /// declaration of the module being translated.
    fn foreign_arity(&self, qname: &QualName) -> Option<usize> {
        self.foreign_arities.get(qname).copied()
    }
}

/// Every constructor of `unions`, keyed the way a `VarConstructor` spells one: the
/// constructor's name qualified by the package and module that declared the union it
/// builds.
fn constructors_of(unions: &Unions) -> HashMap<QualName, Constructor> {
    let mut constructors = HashMap::new();

    for (union, union_type) in unions {
        for variant in crate::ir::variants_of(union_type) {
            // A union is named by its declaring package and module, so that is where
            // its constructors are named from too.
            let name = union.sibling(&variant.name);

            constructors.insert(
                name,
                Constructor {
                    union: union.clone(),
                    name: variant.name,
                    index: variant.index,
                    arity: variant.arity,
                },
            );
        }
    }

    constructors
}

/// Convert a canonical type to the typer's simplified Type representation.
///
/// Total: every variant of [`canonical::Type`] converts, a record's fields and a union's
/// arguments included, so there is no type this declines to read.
///
/// `var_map` maps named type variables (e.g. "a") to consistent TypeVariable
/// ids, so that `a -> a` produces the same variable on both sides.
///
/// # How a name decides which type it becomes
///
/// A [`canonical::Type::Type`] names its declaration in full — `Widget.Size`, not
/// `Size` (`AST-4`) — and the whole of that name is what picks the arm. A nullary
/// type whose qualified name is [a scalar the compiler
/// knows](super::scalars) becomes the matching [`Type::Literal`]; everything else
/// becomes a [`Type::Adt`], carrying that name whole.
///
/// For a name that resolved, that is the declaring module's. For one that resolved to
/// nothing it is the module under check, applied to the whole *written* spelling, dots
/// and all, because `Type::from_parser_type` hands the undivided name to
/// `ModuleName::qualify_name` rather than splitting a module half off it — so an
/// unresolved `Missing.Thing` written in `Test` arrives here as `Test.Missing.Thing`
/// and does not collapse onto the local `Test.Thing`.
pub(crate) fn canonical_type_to_typer_type(
    tpe: &canonical::Type,
    var_map: &mut HashMap<String, TypeVariable>,
    counter: &mut u32,
) -> Type {
    match tpe {
        canonical::Type::Variable(name) => {
            let tv = var_map.entry(name.as_str().to_string()).or_insert_with(|| {
                *counter += 1;
                TypeVariable::flexible(*counter)
            });
            Type::Variable(tv.clone())
        }
        canonical::Type::Arrow(a, b) => {
            let a = canonical_type_to_typer_type(a, var_map, counter);
            let b = canonical_type_to_typer_type(b, var_map, counter);
            Type::Fun {
                param_tpe: Box::new(a),
                return_tpe: Box::new(b),
            }
        }
        // `Tuple::map` keeps the arity attached to the value instead of
        // re-deriving it here, the same way the parser → canonical conversions
        // in `canonical/mod.rs` do.
        canonical::Type::Tuple(tuple) => {
            Type::Tuple(tuple.map(|elem| canonical_type_to_typer_type(elem, var_map, counter)))
        }
        canonical::Type::Unit => Type::Unit,
        // Label for label: the canonical map is already the set the typer's is.
        canonical::Type::Record(fields) => {
            let fields = fields
                .iter()
                .map(|(label, field)| {
                    (
                        label.clone(),
                        canonical_type_to_typer_type(field, var_map, counter),
                    )
                })
                .collect::<BTreeMap<_, _>>();
            Type::Record(fields)
        }
        canonical::Type::Type(name, args) => {
            if args.is_empty()
                && let Some(literal) = scalar_literal(name)
            {
                return Type::Literal(literal);
            }

            let converted: Vec<Type> = args
                .iter()
                .map(|a| canonical_type_to_typer_type(a, var_map, counter))
                .collect();
            Type::Adt(name.clone(), converted)
        }
    }
}

/// `tpe`, with every variable `variables` names made rigid, and `variables` updated to
/// hold the rigid ones.
///
/// `tpe` and `variables` are what [`canonical_type_to_typer_type`] built for a type the
/// declaration being checked is quantified over: an annotation, an instance's head, the
/// member signature an instance's binding is held to. Each variable keeps its `id` and
/// takes the name it was written by and the `binder` it was written in, so a given built from
/// `variables` afterwards is on the variable the type holds, and `unify` will solve none of
/// them. A variable already rigid is left as it is.
fn make_rigid(tpe: Type, variables: &mut HashMap<String, TypeVariable>, binder: Binder) -> Type {
    let mut tpe = tpe;
    for (written, variable) in variables.iter_mut() {
        if variable.is_rigid() {
            continue;
        }
        let rigid = variable
            .clone()
            .into_rigid(Name::new(written.clone()), binder);
        tpe = Substitution::substitute(tpe, variable, &Type::Variable(rigid.clone()));
        *variable = rigid;
    }
    tpe
}

/// The literal type the typer gives a [scalar](super::scalars), if `name` is the
/// qualified name of one it has a literal type for.
///
/// Four of the five appear here. [`scalars::BOOL`] does not: it is a scalar *and* an
/// ordinary union, so `Bool` in an annotation takes the [`Type::Adt`] path every other
/// declaration takes and meets `True` and `False` there. [`bool_type`] is the same type,
/// built for the three `Bool`s no source spells.
fn scalar_literal(name: &QualName) -> Option<TypeLiteral> {
    const LITERALS: &[(scalars::Scalar, TypeLiteral)] = &[
        (scalars::INT, TypeLiteral::Int),
        (scalars::FLOAT, TypeLiteral::Float),
        (scalars::CHAR, TypeLiteral::Char),
        (scalars::STRING, TypeLiteral::String),
    ];

    LITERALS
        .iter()
        .find(|(scalar, _)| scalar.declares(name))
        .map(|(_, literal)| literal.clone())
}

/// The type of a `Bool`: the union [`scalars::BOOL`] names, with no arguments.
///
/// `Bool` is [a scalar and an ordinary union at
/// once](https://francois.monniot.eu/zelkova-lang/spec/types.html#scalar-types) — the compiler knows its
/// representation and nothing about its structure — so this is the very type
/// `canonical_type_to_typer_type` produces for an annotation naming `Basics.Bool`, and
/// the type `Basics` registers `True` and `False` at.
///
/// An [`if` condition](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#if--then--else) needs a `Bool`
/// the source did not spell, and `translate_pattern` gives a `Basics.True` or
/// `Basics.False` pattern this type when it turns it into a test on its value. It
/// names `Basics.Bool` and nothing else, so a module declaring its own `type Bool`
/// does not satisfy an `if` ([`DEC-15`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-15.md) decisions 1
/// and 5).
pub(super) fn bool_type() -> Type {
    Type::Adt(scalars::BOOL.qual_name(), vec![])
}

/// The type a list literal has when its elements have type `element`: `List`'s union, which
/// a literal names whatever the module calls it
/// ([Lists](https://francois.monniot.eu/zelkova-lang/spec/lists.html#list-literals)).
fn list_type(element: Type) -> Type {
    Type::Adt(scalars::LIST.qual_name(), vec![element])
}

/// Convert a canonical expression to a Term, keeping the position it was written at.
///
/// An `Err` is [`ErrorKind::NotInReach`], and is what `type_check` reports for the
/// declaration: a `VarKernel` reference, which nothing builds; a constructor no union in
/// [`Translation`] has a case of; and a `VarForeign` no interface in [`Translation`]
/// publishes. No source reaches the last two, since canonicalization resolved each name
/// against the declarations [`Translation`] reads (a list literal names constructors the
/// compiler chose, and canonicalization has already checked that `List` declares them,
/// `ListConstructorMissing`), so each is an error rather than a skip: a declaration the
/// typer could not read is not one it checked. The test
/// `a_foreign_name_no_interface_publishes_has_no_term` pins that a missing arity is a
/// miss and not an arity of 0.
///
/// Every arm attaches `expr.span` to the term it builds. That is the whole of what
/// `ERR-4` needed from this function: a constraint can only point at a
/// sub-expression if the term that produced it remembers where it came from.
///
/// # What is recorded here and nowhere else
///
/// This is the only moment at which a reference's *kind* is known. A local, a
/// top-level, an imported value and a constructor are four different things to emit,
/// and the spelling each leaves behind is bare for one of them and qualified for the
/// rest — so a backend handed only the string could not tell them apart
/// ([`DEC-18` decision
/// 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#1--the-backend-reads-a-typed-ir-and-the-typer-is-what-produces-it)).
/// Each becomes a [`Reference`] carrying both the lookup key inference uses and what
/// the name is. An application spine records the same way whether it is
/// [saturated](Saturation), which is a question about the spine and not about any one
/// `Apply` node.
fn canonical_expr_to_term(
    expr: &canonical::Expression,
    translation: &Translation,
    variables: &AnnotationVariables,
    counter: &mut u32,
) -> Result<Term, ErrorKind> {
    let kind = match &expr.kind {
        // Carried at the canonical AST's own width: [`Int` is 64
        // bits](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#numbers), and a term is what
        // code is generated from, so narrowing here would emit a different number than
        // the one that was written.
        canonical::ExpressionKind::Int(i) => TermKind::Int(*i),
        canonical::ExpressionKind::Char(c) => TermKind::Char(*c),
        canonical::ExpressionKind::String(s) => TermKind::String(s.clone()),
        canonical::ExpressionKind::Float(f) => TermKind::Float(*f),
        canonical::ExpressionKind::VarLocal(name) => {
            TermKind::Identifier(Reference::local(name.as_str()))
        }
        // A declaration of this module, unless an interface publishes it. A derived
        // instance holds its class's bindings as they were canonicalized in the class's
        // module (`canonical::derivation`), so one written in another module names that
        // module's declarations this way, and each is an import here. Code generation
        // reads a `TopLevel` name by its unqualified part alone.
        canonical::ExpressionKind::VarTopLevel(qname) => TermKind::Identifier(Reference {
            name: environment_key(qname),
            kind: match translation.foreign_arity(qname) {
                Some(arity) => {
                    ReferenceKind::Foreign(qname.clone(), qname.package().clone(), arity)
                }
                None => ReferenceKind::TopLevel(qname.clone()),
            },
        }),
        // A value another module declares. Its type is the one its module's interface
        // declared, which `type_check` registers under this same qualified name.
        canonical::ExpressionKind::VarForeign(qname, package, _) => {
            TermKind::Identifier(Reference {
                name: environment_key(qname),
                kind: ReferenceKind::Foreign(
                    qname.clone(),
                    package.clone(),
                    translation
                        .foreign_arity(qname)
                        .ok_or_else(|| not_in_reach(Missing::Value(qname.clone()), expr.span))?,
                ),
            })
        }
        // A constructor builds a tagged value rather than reading a binding, so it
        // carries its place in its declaration. That place comes from the union,
        // which is in `translation.constructors` whether this module declared it or
        // an imported interface did. The type the canonical node carries is not read:
        // the one `type_check` registers is built from the union's own variables.
        canonical::ExpressionKind::VarConstructor(qname, _) => {
            let ctor = translation
                .constructors
                .get(qname)
                .ok_or_else(|| not_in_reach(Missing::Constructor(qname.clone()), expr.span))?;

            TermKind::Identifier(Reference {
                name: environment_key(qname),
                kind: ReferenceKind::Constructor(ctor.clone()),
            })
        }
        // The spine is walked as a whole rather than one node at a time, because
        // whether a call is saturated is a fact about the callee and the number of
        // arguments reaching it. Each node keeps its own canonical span, so a type
        // error still points where it did.
        canonical::ExpressionKind::Apply(_, _, _) => {
            let (callee, applications) = spine(expr);
            let arity = translation.callee_arity(callee);

            let mut term = canonical_expr_to_term(callee, translation, variables, counter)?;

            for (supplied, (application, argument, form)) in applications.into_iter().enumerate() {
                let argument = canonical_expr_to_term(argument, translation, variables, counter)?;
                // The node that consumes the callee's last argument is the direct
                // call; everything before it is a partial application and everything
                // after it applies whatever that call returned.
                let saturation = match arity {
                    Some(arity) if arity == supplied + 1 => Saturation::Saturated,
                    _ => Saturation::Partial,
                };

                term = Term {
                    span: application.span,
                    kind: TermKind::Apply {
                        fun: Box::new(term),
                        arg: Box::new(argument),
                        saturation,
                        form,
                    },
                };
            }

            return Ok(term);
        }
        canonical::ExpressionKind::If(cond, t, f) => {
            let cond = canonical_expr_to_term(cond, translation, variables, counter)?;
            let t = canonical_expr_to_term(t, translation, variables, counter)?;
            let f = canonical_expr_to_term(f, translation, variables, counter)?;
            TermKind::If {
                cond: Box::new(cond),
                true_branch: Box::new(t),
                false_branch: Box::new(f),
            }
        }
        canonical::ExpressionKind::Tuple(tuple) => {
            let elements = tuple
                .try_map(|elem| canonical_expr_to_term(elem, translation, variables, counter))?;
            TermKind::Tuple(elements)
        }
        canonical::ExpressionKind::Unit => TermKind::Unit,
        canonical::ExpressionKind::Case(scrutinee_expr, branches) => {
            let scrutinee =
                canonical_expr_to_term(scrutinee_expr, translation, variables, counter)?;
            let term_branches: Vec<(TermPattern, Box<Term>)> = branches
                .iter()
                .map(|cb| {
                    let pattern = translate_pattern(&cb.pattern, translation, counter)?;
                    let body =
                        canonical_expr_to_term(&cb.expression, translation, variables, counter)?;
                    Ok((pattern, Box::new(body)))
                })
                .collect::<Result<Vec<_>, ErrorKind>>()?;
            // Every branch of one `case` has the same marker.
            let form = if branches.iter().any(|branch| branch.of_clause) {
                CaseForm::Clauses
            } else {
                CaseForm::Expression
            };
            TermKind::Case {
                scrutinee: Box::new(scrutinee),
                branches: term_branches,
                form,
            }
        }
        // A name that did not resolve. Its error is canonicalization's, and the term
        // stands where the name was written so the rest of the body is still checked.
        canonical::ExpressionKind::Hole => TermKind::Hole,
        // The fields stay in the order they were written: only the record's type is a
        // set, and that is built from them by `constraint::collect`.
        canonical::ExpressionKind::Record(fields) => {
            TermKind::Record(translate_fields(fields, translation, variables, counter)?)
        }
        canonical::ExpressionKind::Update(record, fields) => TermKind::Update {
            record: Box::new(canonical_expr_to_term(
                record,
                translation,
                variables,
                counter,
            )?),
            fields: translate_fields(fields, translation, variables, counter)?,
        },
        canonical::ExpressionKind::Access(record, label, label_span) => TermKind::Access {
            record: Box::new(canonical_expr_to_term(
                record,
                translation,
                variables,
                counter,
            )?),
            label: label.clone(),
            label_span: *label_span,
        },
        canonical::ExpressionKind::Accessor(label, label_span) => TermKind::Accessor {
            label: label.clone(),
            label_span: *label_span,
        },
        canonical::ExpressionKind::Let(bindings, body) => TermKind::Let {
            groups: translate_let(bindings, translation, variables, counter)?,
            body: Box::new(canonical_expr_to_term(
                body,
                translation,
                variables,
                counter,
            )?),
        },
        // One `Fun`, with the match the parameter becomes when it is written as a pattern.
        canonical::ExpressionKind::Lambda(parameter, body) => {
            let body = canonical_expr_to_term(body, translation, variables, counter)?;
            let lambda = wrap_with_patterns(
                std::iter::once(parameter.as_ref()),
                body,
                CaseForm::LambdaParameter,
                translation,
                counter,
            )?;
            lambda.kind
        }
        // Nothing builds one, and the typer reads no kernel name.
        canonical::ExpressionKind::VarKernel(qname) => {
            return Err(not_in_reach(
                Missing::KernelReference(qname.clone()),
                expr.span,
            ));
        }
    };

    Ok(Term {
        span: expr.span,
        kind,
    })
}

/// The error for a name the typer was handed no declaration of, written at `span`.
fn not_in_reach(missing: Missing, span: NodeSpan) -> ErrorKind {
    ErrorKind::NotInReach { missing, span }
}

/// The bindings of a `let`, in the groups [`canonical::let_groups`] orders them in.
///
/// A value binding is translated as a declaration is ([`value_to_term_and_annotation`]),
/// and keeps its annotation's type and span. A destructuring binding `pattern = body`
/// becomes one binding of `body` under the name [`destructured_value`] gives it, then one
/// group per variable of the pattern, each the [`CaseForm::Destructure`] match `case
/// $letN of pattern -> variable`. A pattern with no variable, `_` alone apart, gets one
/// such group all the same, `case $letN of pattern -> $letN` under a second
/// [`destructured_value`] name, which is what holds the value to the pattern's type.
/// Canonicalization has rejected a
/// destructuring binding in a cycle, so its group is that binding alone, and the matches'
/// groups go straight after it, ahead of every group that can name them.
fn translate_let(
    bindings: &[canonical::LetBinding],
    translation: &Translation,
    annotated: &AnnotationVariables,
    counter: &mut u32,
) -> Result<Vec<Vec<LetTerm>>, ErrorKind> {
    let mut groups = Vec::new();

    for group in canonical::let_groups(bindings)
        .into_iter()
        .flat_map(|group| inference_order(bindings, group))
    {
        let mut terms = Vec::new();
        let mut variables = Vec::new();

        // A group lists its bindings in the order written, so reading `bindings` in that
        // order and keeping the ones the group names visits them as the group does.
        for binding in bindings
            .iter()
            .enumerate()
            .filter_map(|(index, binding)| group.contains(&index).then_some(binding))
        {
            match binding {
                canonical::LetBinding::Value(value) => {
                    let name = match value {
                        canonical::Value::Value { name, .. }
                        | canonical::Value::TypedValue { name, .. } => name,
                    };
                    let (term, annotation) =
                        value_to_term_and_annotation(value, translation, annotated, counter)?;
                    terms.push(LetTerm {
                        name: name.as_str().to_string(),
                        annotation: annotation.map(|a| LetAnnotation {
                            own: a
                                .names
                                .iter()
                                .filter(|(_, name)| !annotated.contains_key(name.as_str()))
                                .map(|(variable, _)| variable.clone())
                                .collect(),
                            tpe: a.tpe,
                            span: a.span,
                        }),
                        value: term,
                    });
                }
                canonical::LetBinding::Destructure { pattern, body, .. } => {
                    *counter += 1;
                    let destructured = destructured_value(*counter);
                    terms.push(LetTerm {
                        name: destructured.clone(),
                        annotation: None,
                        value: canonical_expr_to_term(body, translation, annotated, counter)?,
                    });

                    // What each match is bound under, and what its branch answers.
                    let mut matches: Vec<(String, String)> = canonical::pattern_variables(pattern)
                        .iter()
                        .map(|name| (name.as_str().to_string(), name.as_str().to_string()))
                        .collect();
                    // `_` alone takes a value of any type, so it has nothing to hold.
                    if matches.is_empty() && pattern.kind != canonical::PatternKind::Anything {
                        *counter += 1;
                        matches.push((destructured_value(*counter), destructured.clone()));
                    }

                    for (name, answer) in matches {
                        let span = pattern.span;
                        let local = |name: &str| Term {
                            span,
                            kind: TermKind::Identifier(Reference::local(name)),
                        };
                        let translated = translate_pattern(pattern, translation, counter)?;
                        variables.push(vec![LetTerm {
                            name,
                            annotation: None,
                            value: Term {
                                span,
                                kind: TermKind::Case {
                                    scrutinee: Box::new(local(&destructured)),
                                    branches: vec![(translated, Box::new(local(&answer)))],
                                    form: CaseForm::Destructure,
                                },
                            },
                        }]);
                    }
                }
            }
        }

        groups.push(terms);
        groups.extend(variables);
    }

    Ok(groups)
}

/// The groups one of [`canonical::let_groups`] is inferred as.
///
/// An annotated binding has its type before any body is read, so a cycle through it is no
/// cycle to inference, as for a module's declarations ([`canonical::inference_groups`]).
/// The unannotated bindings of `group` come first, grouped by how they mention each other,
/// and then each annotated one alone. A group that is a cycle holds functions only, so the
/// order of its parts does not change what is evaluated when.
fn inference_order(bindings: &[canonical::LetBinding], group: Vec<usize>) -> Vec<Vec<usize>> {
    let annotated = |index: &usize| {
        matches!(
            bindings.get(*index),
            Some(canonical::LetBinding::Value(
                canonical::Value::TypedValue { .. }
            ))
        )
    };
    if group.len() == 1 || !group.iter().any(annotated) {
        return vec![group];
    }

    let (annotated, rest): (Vec<usize>, Vec<usize>) = group.into_iter().partition(annotated);
    let subset: Vec<canonical::LetBinding> = rest
        .iter()
        .filter_map(|index| bindings.get(*index).cloned())
        .collect();

    canonical::let_groups(&subset)
        .into_iter()
        .map(|part| {
            part.into_iter()
                .filter_map(|position| rest.get(position).copied())
                .collect()
        })
        .chain(annotated.into_iter().map(|index| vec![index]))
        .collect()
}

/// The fields of a record or an update, in the order they were written, each with the
/// span of its label.
fn translate_fields(
    fields: &[canonical::Field],
    translation: &Translation,
    variables: &AnnotationVariables,
    counter: &mut u32,
) -> Result<Vec<Field<Term>>, ErrorKind> {
    fields
        .iter()
        .map(|field| {
            Ok(Field {
                label: field.label.clone(),
                label_span: field.label_span,
                value: canonical_expr_to_term(&field.value, translation, variables, counter)?,
            })
        })
        .collect()
}

/// An application spine: what is being applied, and the `Apply` nodes that apply it,
/// innermost first, each with the argument it supplies.
///
/// `f a b` is `Apply(Apply(f, a), b)` in the canonical AST, and one `Apply` node on its
/// own cannot say whether the call it is part of supplies everything `f` takes. This is
/// what turns the nesting back into a callee and a count. `applications[i]` supplies the
/// `i + 1`th argument, and the last of them is `expr` itself. Each also carries its
/// [`ApplyForm`](canonical::ApplyForm), which is read off the node and not worked out.
fn spine(
    expr: &canonical::Expression,
) -> (
    &canonical::Expression,
    Vec<(
        &canonical::Expression,
        &canonical::Expression,
        canonical::ApplyForm,
    )>,
) {
    let mut applications = Vec::new();
    let mut callee = expr;

    while let canonical::ExpressionKind::Apply(fun, argument, form) = &callee.kind {
        applications.push((callee, argument.as_ref(), *form));
        callee = fun;
    }

    applications.reverse();

    (callee, applications)
}

/// Translate a canonical pattern into a `TermPattern`. An `Err` is
/// [`ErrorKind::NotInReach`], for a pattern the term language cannot read because what it
/// names is not in [`Translation`]: a constructor of a union nobody declared, or one that
/// names no case of its declaration, or a sub-pattern that is itself one of those.
///
/// The pattern keeps its own span, separate from the branch body's: a `case` branch
/// whose pattern does not match what is being matched on is about the pattern, and
/// the caret belongs there rather than under the expression in the `case … of` line.
fn translate_pattern(
    pattern: &canonical::Pattern,
    translation: &Translation,
    counter: &mut u32,
) -> Result<TermPattern, ErrorKind> {
    let kind = match &pattern.kind {
        canonical::PatternKind::Anything => TermPatternKind::Anything,
        canonical::PatternKind::Variable(name) => {
            // The binding's actual type will be unified with the scrutinee type in annotate.
            TermPatternKind::Bind(name.as_str().to_string())
        }
        canonical::PatternKind::Int(value) => TermPatternKind::Literal {
            tpe: Type::Literal(TypeLiteral::Int),
            value: LiteralValue::Int(*value),
        },
        canonical::PatternKind::Char(value) => TermPatternKind::Literal {
            tpe: Type::Literal(TypeLiteral::Char),
            value: LiteralValue::Char(*value),
        },
        canonical::PatternKind::Float(value) => TermPatternKind::Literal {
            tpe: Type::Literal(TypeLiteral::Float),
            value: LiteralValue::Float(*value),
        },
        canonical::PatternKind::String(value) => TermPatternKind::Literal {
            tpe: Type::Literal(TypeLiteral::String),
            value: LiteralValue::String(value.clone()),
        },
        canonical::PatternKind::Unit => TermPatternKind::Unit,
        // `Basics`' own `True` and `False` are tested by value, as an `Int` or a
        // `Char` literal is, so a backend tests a `Bool` scrutinee by equality. The
        // type is the same one the constructor would have constrained the scrutinee
        // to. A module's own `type Bool = True | False` is not `Basics.Bool` and is
        // left alone.
        canonical::PatternKind::Constructor { ctor, args }
            if args.is_empty() && ctor.tpe == scalars::BOOL.qual_name() =>
        {
            let value = match ctor.name.as_str() {
                "True" => true,
                "False" => false,
                // `Basics.Bool` declares no other case.
                _ => {
                    return Err(not_in_reach(
                        Missing::Constructor(ctor.tpe.sibling(&ctor.name)),
                        pattern.span,
                    ));
                }
            };
            TermPatternKind::Literal {
                tpe: bool_type(),
                value: LiteralValue::Bool(value),
            }
        }
        canonical::PatternKind::Constructor { ctor, args } => {
            // Look up the parent union to get its type variables. `ctor.tpe` names
            // the declaration the constructor builds, module included, and `unions`
            // is keyed the same way — so this finds the one declaration the
            // constructor belongs to, this module's or an imported one.
            let union_type = translation
                .unions
                .get(&ctor.tpe)
                .ok_or_else(|| not_in_reach(Missing::Union(ctor.tpe.clone()), pattern.span))?;

            // Which case of that union this pattern matches. Unification needs only
            // the union; a decision tree and a WIT `variant` both need the case, and
            // the declaration is the only thing that can say where it sits.
            let index = union_type
                .variants
                .iter()
                .position(|variant| variant.name == ctor.name)
                .ok_or_else(|| {
                    not_in_reach(
                        Missing::Constructor(ctor.tpe.sibling(&ctor.name)),
                        pattern.span,
                    )
                })?;

            // Create fresh type vars for each ADT type parameter.
            let mut adt_var_map: HashMap<String, TypeVariable> = HashMap::new();
            for tv_name in &union_type.variables {
                *counter += 1;
                adt_var_map.insert(
                    tv_name.as_str().to_string(),
                    TypeVariable::flexible(*counter),
                );
            }

            // Build the ADT result type args from the fresh vars.
            let adt_args: Vec<Type> = union_type
                .variables
                .iter()
                .map(|v| Type::Variable(adt_var_map[v.as_str()].clone()))
                .collect();

            // Translate each constructor type parameter (reuses the same fresh vars).
            let param_types: Vec<Type> = ctor
                .type_parameters
                .iter()
                .map(|t| canonical_type_to_typer_type(t, &mut adt_var_map, counter))
                .collect();

            // One sub-pattern per argument, so an argument's position is its place in
            // the list.
            let args = args
                .iter()
                .zip(param_types)
                .map(|(arg_pattern, param_type)| {
                    translate_sub_pattern(arg_pattern, param_type, translation, counter)
                })
                .collect::<Result<Vec<_>, ErrorKind>>()?;

            TermPatternKind::Constructor {
                ctor: Constructor {
                    union: ctor.tpe.clone(),
                    name: ctor.name.clone(),
                    index,
                    arity: ctor.type_parameters.len(),
                },
                adt_args,
                args,
            }
        }
        // Each element gets a fresh type, and the matched value has to be the tuple of
        // them. An element is translated as a constructor's argument is (see
        // `translate_sub_pattern`).
        canonical::PatternKind::Tuple(elements) => {
            let elements = elements.try_map(|element| {
                *counter += 1;
                let tpe = Type::Variable(TypeVariable::flexible(*counter));
                translate_sub_pattern(element, tpe, translation, counter)
            })?;

            TermPatternKind::Tuple { elements }
        }
        // A constructor pattern that cannot be read as one (`canonical::PatternKind::Hole`):
        // the hole does not carry the constructor, so nothing here says what type it builds
        // or takes, and each argument is at a fresh type, translated as a resolved
        // constructor's argument is (see `translate_sub_pattern`).
        canonical::PatternKind::Hole(args) => {
            let args = args
                .iter()
                .map(|arg| {
                    *counter += 1;
                    let tpe = Type::Variable(TypeVariable::flexible(*counter));
                    translate_sub_pattern(arg, tpe, translation, counter)
                })
                .collect::<Result<Vec<_>, ErrorKind>>()?;

            TermPatternKind::Hole { args }
        }
        // Each entry's field gets a fresh type, and its pattern is translated as a
        // constructor's argument is (see `translate_sub_pattern`). Nothing is built here
        // for the record itself: the pattern names a subset of its fields, so its record
        // type is whatever the matched value turns out to be, and each entry is read
        // against it as `FieldConstraint` says.
        canonical::PatternKind::Record(entries) => {
            let fields = entries
                .iter()
                .map(|entry| {
                    *counter += 1;
                    let tpe = Type::Variable(TypeVariable::flexible(*counter));
                    Ok(Field {
                        label: entry.label.clone(),
                        label_span: entry.label_span,
                        value: translate_sub_pattern(&entry.pattern, tpe, translation, counter)?,
                    })
                })
                .collect::<Result<Vec<_>, ErrorKind>>()?;

            TermPatternKind::Record { fields }
        }
    };

    Ok(TermPattern {
        span: pattern.span,
        kind,
    })
}

/// A pattern written as a constructor's argument, a tuple's element or a record
/// pattern's entry, matched against a value of type `tpe`.
///
/// It is translated by [`translate_pattern`] like a pattern anywhere else, so any
/// pattern that translates at the top of a branch translates here too, at any depth, and
/// one that does not — a constructor of a union nobody declared, say — answers the same
/// `Err` here as it does there. A
/// refutable sub-pattern needs nothing of its own: `pattern_constraints` holds it to
/// `tpe` the way a branch's pattern is held to the scrutinee's type, and
/// `ir::decision_tree` tests it at its occurrence.
fn translate_sub_pattern(
    pattern: &canonical::Pattern,
    tpe: Type,
    translation: &Translation,
    counter: &mut u32,
) -> Result<SubPattern, ErrorKind> {
    Ok(SubPattern {
        tpe,
        pattern: translate_pattern(pattern, translation, counter)?,
    })
}

/// A declaration's type annotation, and where it was written.
///
/// The span is the annotation's alone — `answer : Int`, not the declaration it
/// heads — because it is drawn as the secondary label of a mismatch in the body, and
/// a span covering the body too would underline the thing it is meant to contrast
/// with.
///
/// An instance's binding has no annotation of its own: the member's signature at the
/// instance's type stands in for one, and the head line of the instance for its span.
///
/// The variables of `tpe` are rigid ([`make_rigid`]) for a declaration's annotation, for an
/// instance's binding, head and member signature alike, and for a derivation's binding, whose
/// type is the chapter's role type over the derivation's answer type: the variables there
/// are the member signature's own.
struct Annotation {
    tpe: Type,
    span: NodeSpan,
    /// The reason of the equation the annotation's type is one side of.
    reason: Reason,
    /// What the annotation requires of its variables — the `=>` in front of it, or the
    /// context of the instance — each a class and the variable of `tpe` it is on. These
    /// are *given* inside the declaration.
    context: Vec<(QualName, TypeVariable)>,
    /// The name the source wrote for each variable of `tpe`, sorted by name: what a
    /// message about a constraint writes the variable by.
    names: Vec<(TypeVariable, Name)>,
    /// The variables of `tpe` that `context` cannot be on: the ones a class member's
    /// signature binds besides the class's own, when `tpe` is an instance binding's. Empty
    /// for an annotation.
    member_variables: Vec<TypeVariable>,
    /// What a constraint missing from `context` would have to be written in.
    written: Written,
}

/// The rigid variable each name stands for in the annotations around a piece of code.
type AnnotationVariables = HashMap<String, TypeVariable>;

/// Convert a canonical Value into a (Term, optional annotation) pair.
/// The body is wrapped in nested Fun nodes for each parameter — see
/// [`wrap_with_patterns`].
/// Returns the [`ErrorKind::NotInReach`] of the first part of the body or of a
/// parameter's pattern that cannot be translated. The annotation cannot fail:
/// [`canonical_type_to_typer_type`] reads every canonical type.
///
/// The annotation's variables come back rigid ([`make_rigid`]), and its context is on them.
/// `enclosing` holds the variables of the annotations around `value`, which are there when
/// it is a `let` binding: a name of `value`'s annotation that is one of them is that
/// variable, and the body is translated with both in reach.
fn value_to_term_and_annotation(
    value: &canonical::Value,
    translation: &Translation,
    enclosing: &AnnotationVariables,
    counter: &mut u32,
) -> Result<(Term, Option<Annotation>), ErrorKind> {
    match value {
        canonical::Value::Value { patterns, body, .. } => {
            let body_term = canonical_expr_to_term(body, translation, enclosing, counter)?;
            let term = wrap_with_patterns(
                patterns.iter(),
                body_term,
                CaseForm::Parameter,
                translation,
                counter,
            )?;
            Ok((term, None))
        }
        canonical::Value::TypedValue {
            patterns,
            body,
            tpe,
            context,
            annotation_span,
            ..
        } => {
            let mut var_map = enclosing.clone();
            let tpe = canonical_type_to_typer_type(tpe, &mut var_map, counter);
            let tpe = make_rigid(tpe, &mut var_map, Binder::Annotation);

            let body_term = canonical_expr_to_term(body, translation, &var_map, counter)?;
            let pattern_iter = patterns.iter().map(|(p, _)| p);
            let term = wrap_with_patterns(
                pattern_iter,
                body_term,
                CaseForm::Parameter,
                translation,
                counter,
            )?;
            let given = context
                .iter()
                .filter_map(|constraint| {
                    Some((
                        constraint.class.clone(),
                        var_map.get(constraint.variable.as_str())?.clone(),
                    ))
                })
                .collect();
            let mut names: Vec<(TypeVariable, Name)> = var_map
                .iter()
                .map(|(name, variable)| (variable.clone(), Name::new(name.clone())))
                .collect();
            names.sort_by(|left, right| left.1.cmp(&right.1));

            let annotation = Annotation {
                tpe,
                span: *annotation_span,
                reason: Reason::Annotation,
                context: given,
                names,
                member_variables: Vec::new(),
                written: Written::Annotation,
            };
            Ok((term, Some(annotation)))
        }
    }
}

/// Wrap a body Term in nested Fun nodes for each parameter, outermost first: the parameters
/// of a declaration or a `let` binding, or the one a lambda takes.
///
/// A `Fun` binds one name, so a parameter written as a variable or `_` is bound as it
/// is. A parameter written as any other pattern is bound under the name
/// [`pattern_parameter`] gives its position, and matched by a single-branch
/// `Case` on that name, whose [`CaseForm`] is the caller's `form`: [`CaseForm::Parameter`]
/// for a declaration's or a `let` binding's parameters, [`CaseForm::LambdaParameter`] for a
/// lambda's one. `first (x, _) = x` is translated as
/// `first $0 = case $0 of (x, _) -> x` would be. The pattern goes through
/// [`translate_pattern`], the same translation a `case` branch's gets, so a parameter
/// admits exactly the patterns a branch does. Returns the pattern's `Err` when it does not.
///
/// Every `Fun` is outside every `Case`. That keeps the first `arity` nodes of the term
/// the declaration's parameters and nothing else, which is what `ir::build` reads them
/// off by. The `Case`s nest in parameter order, the first outermost. Canonicalization
/// rejects a name two parameters bind, so no body reads a name whose binder the nesting
/// order would decide.
///
/// Each `Fun` spans its parameter through the body it wraps, so a function whose
/// declared shape does not match its definition is underlined from the parameter
/// that starts it rather than across the annotation as well. A `Case` built here spans
/// its pattern alone: it is what the source wrote in place of a plain parameter.
fn wrap_with_patterns<'a>(
    patterns: impl Iterator<Item = &'a canonical::Pattern>,
    body: Term,
    form: CaseForm,
    translation: &Translation,
    counter: &mut u32,
) -> Result<Term, ErrorKind> {
    let body_span = body.span;
    let mut params: Vec<(String, NodeSpan)> = vec![];
    let mut matched: Vec<(String, TermPattern)> = vec![];

    for (position, pattern) in patterns.enumerate() {
        match &pattern.kind {
            canonical::PatternKind::Variable(name) => {
                params.push((name.as_str().to_string(), pattern.span))
            }
            canonical::PatternKind::Anything => params.push(("_".to_string(), pattern.span)),
            _ => {
                let name = pattern_parameter(position);
                let translated = translate_pattern(pattern, translation, counter)?;
                params.push((name.clone(), pattern.span));
                matched.push((name, translated));
            }
        }
    }

    let body = matched
        .into_iter()
        .rev()
        .fold(body, |acc, (name, pattern)| {
            let span = pattern.span;
            Term {
                span,
                kind: TermKind::Case {
                    scrutinee: Box::new(Term {
                        span,
                        kind: TermKind::Identifier(Reference::local(name)),
                    }),
                    branches: vec![(pattern, Box::new(acc))],
                    form,
                },
            }
        });

    let term = params
        .into_iter()
        .rev()
        .fold(body, |acc, (param, span)| Term {
            span: span.merge(body_span),
            kind: TermKind::Fun {
                param,
                body: Box::new(acc),
            },
        });

    Ok(term)
}

// The term language inference runs on is [`crate::ir`], and it is no longer
// only inference's. Every node carries the [`NodeSpan`] of the canonical node it was
// built from, so an error found down here can say where in the user's source it
// happened (`ERR-4`), and each carries what a backend reads off it — the kind of name a
// reference is, a call's saturation, a constructor's place in its declaration — because
// the translation below is the only place those are known. Inference reads none of
// them.

mod annotate;
mod classes;
mod constraint;
mod unifier;

pub(crate) use classes::{head_of, instance_head_type};

/// A type variable: a placeholder `unify` may solve to a type, or a **rigid** one, which it
/// may not.
///
/// A *flexible* variable is the inference variable of an expression, and the variable of a
/// declared type a use instantiates. A *rigid* variable is one the code being checked is
/// universally quantified over: the variables a declaration's annotation wrote, the ones a
/// `let` binding's annotation has of its own, or the variables of an instance's head and of
/// the member signature its bindings are held to (`make_rigid` makes them). It stands for every type a caller may choose, so it is
/// equal to itself and to nothing else, and `unifier::unify` raises
/// [`ErrorKind::RigidVariable`] where a body would need it to be anything more specific.
///
/// A rigid variable is a flexible one's `id` with the name the source wrote it by, which is
/// what a message writes it as. The `id` is what tells two variables apart: two rigid
/// variables may be written alike, as an instance's head and the member signature its
/// binding is held to each write their own.
///
/// A rigid variable belongs to the declaration whose body is checked: the types of the term
/// that comes back hold it, and nothing the environment holds for another declaration does.
/// What the environment holds for a use, a `Scheme`, is over flexible variables, which each
/// use instantiates fresh.
// TODO Copy ?
#[derive(Clone, Hash, PartialEq, Eq)]
pub struct TypeVariable {
    id: u32,
    /// The name the source wrote this variable by and what it wrote it in, when it is rigid.
    rigid: Option<(Name, Binder)>,
}

/// What a rigid variable was written in: the three kinds of declared type a body is held to.
#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub enum Binder {
    /// A declaration's or a `let` binding's annotation, or the answer type of a
    /// derivation's binding.
    Annotation,
    /// An instance's head.
    InstanceHead,
    /// The signature of a class member, for the variables it binds beyond the class's own:
    /// the signature an instance's binding is held to.
    MemberSignature,
}

impl Binder {
    /// `of` this binder, as a message writes whose a variable is.
    fn of_phrase(self) -> &'static str {
        match self {
            Binder::Annotation => "the annotation",
            Binder::InstanceHead => "the instance head",
            Binder::MemberSignature => "the member's signature",
        }
    }

    /// What a message calls this binder's variable when it says which of two alike it means.
    fn possessive(self) -> &'static str {
        match self {
            Binder::Annotation => "the annotation's",
            Binder::InstanceHead => "the instance head's",
            Binder::MemberSignature => "the member signature's",
        }
    }
}

impl TypeVariable {
    /// The flexible variable numbered `id`.
    fn flexible(id: u32) -> TypeVariable {
        TypeVariable { id, rigid: None }
    }

    /// This variable made rigid under `name`: same `id`, so it is the variable the
    /// annotation's type was translated with, now one `unify` will not solve.
    fn into_rigid(self, name: Name, binder: Binder) -> TypeVariable {
        TypeVariable {
            id: self.id,
            rigid: Some((name, binder)),
        }
    }

    /// What this variable was written in, when it is rigid.
    fn binder(&self) -> Option<Binder> {
        self.rigid.as_ref().map(|(_, binder)| *binder)
    }

    /// Whether `unify` may not solve this variable to another type.
    fn is_rigid(&self) -> bool {
        self.rigid.is_some()
    }

    /// How a message writes this variable when no name has been given for it: the name the
    /// source wrote, for a rigid one, and `t3` for a flexible one, as [`Type`]'s
    /// `Display` does.
    fn spelling(&self) -> String {
        match &self.rigid {
            Some((name, _)) => name.to_string(),
            None => format!("t{}", self.id),
        }
    }
}

impl std::fmt::Debug for TypeVariable {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match &self.rigid {
            None => write!(f, "TypeVariable#{}", self.id),
            Some((name, _)) => write!(f, "TypeVariable#{}(rigid {})", self.id, name),
        }
    }
}

/// The type of an [opaque scalar](https://francois.monniot.eu/zelkova-lang/spec/types.html#scalar-types): a type
/// nothing in the language builds or inspects, whose values arrive as literals.
///
/// `Bool` is not one of them: it is a scalar *and* an ordinary union, so its
/// type is a [`Type::Adt`] like any other union's, built by this module's `bool_type`.
#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum TypeLiteral {
    Int,
    Char,
    Float,
    String,
}

impl TypeLiteral {
    /// The qualified name of the declaration this literal stands for: `Basics.Int`,
    /// `Char.Char`, and so on. `scalar_literal` reads a name back to its literal; a unit
    /// test holds the two tables to each other.
    ///
    /// A message reads it to write a scalar the way it writes a union (see
    /// [`AdtNames`]); no phase decides anything by it.
    fn declaration(&self) -> QualName {
        match self {
            TypeLiteral::Int => scalars::INT,
            TypeLiteral::Char => scalars::CHAR,
            TypeLiteral::Float => scalars::FLOAT,
            TypeLiteral::String => scalars::STRING,
        }
        .qual_name()
    }
}

#[derive(Clone, Hash, PartialEq, Eq)]
pub enum Type {
    Literal(TypeLiteral),
    Variable(TypeVariable),
    Fun {
        param_tpe: Box<Type>,
        return_tpe: Box<Type>,
    },
    Tuple(Tuple<Type>),
    /// [The unit type](https://francois.monniot.eu/zelkova-lang/spec/types.html#the-unit-type), `()`, whose one
    /// value is also written `()`.
    ///
    /// A variant of its own, the way [`Type::Tuple`] is, rather than a [`Type::Adt`]
    /// known by the qualified name of a declaration the way `Bool` is: nothing
    /// declares `()`, it is a form of type expression and never a name, so there is
    /// no declaration to name and no same-spelled type it has to be told apart from.
    /// See `canonical::Type::Unit`.
    Unit,
    /// A named algebraic data type, e.g. `Maybe Int` declared in `Maybe` →
    /// `Adt(Maybe.Maybe, [Literal(Int)])`.
    ///
    /// The name is the declaring package's and module's, in full, because that is the
    /// identity of the type: `Widget.Size` and `Gadget.Size` are two types and a value
    /// of one is never a value of the other, and so are the `Size.Size` of two
    /// packages. The unifier's equality on this name is the only thing keeping them
    /// apart, so narrowing it to the spelling — which is what the typer used to carry —
    /// made every same-named declaration one type (`BUG-35`).
    /// [`Display`](std::fmt::Display) still writes the unqualified half, since that is
    /// how a module's source spells its own types.
    Adt(QualName, Vec<Type>),
    /// A [record type](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-record-type-is-a-set-of-fields): each
    /// label, and the type of the field it names.
    ///
    /// A map, for the reason `canonical::Type::Record` is one: a record type is a set of
    /// fields, so `{ x : Int, y : Int }` and `{ y : Int, x : Int }` are one value here and
    /// nothing downstream can tell the two spellings apart. The map is ordered by label,
    /// which is the order [`Display`](std::fmt::Display) writes the fields in.
    ///
    /// # How two record types unify
    ///
    /// They unify when they carry **the same set of labels** and each label's two field
    /// types unify; see `unify_one_constraint`. There is no row variable, and nothing
    /// ever adds a field to a record type: [records are
    /// closed](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-are-closed), so a variable only ever
    /// stands for a whole type, a record type included. Two record types with different
    /// label sets are a plain [`ErrorKind::UnificationFailed`], and its diagnostic names
    /// the labels each side has that the other lacks (see [`Error`]'s `notes`).
    ///
    /// Every walk over a type — substitution, the occurs check, instantiation, the zonk,
    /// and both renderings — goes into each field's type as it goes into a tuple's
    /// elements, and nothing else about a record is special to any of them.
    ///
    /// What does *not* produce one is a use of a record: an access, an update or an
    /// accessor says of a type only that it has some label, and is read against a record
    /// type something else supplied — see `FieldConstraint`.
    Record(BTreeMap<Name, Type>),
}

/// How the name of a [`Type::Adt`] or a [`Type::Literal`] is written out.
///
/// A type is normally quoted the way the source spells it, which for a union or a
/// scalar is its bare name. That is ambiguous exactly when one message names two
/// declarations that share a spelling, and [`ErrorKind::message`] switches to the
/// qualified form there. A scalar is a declaration like any other: a module's own
/// `type Int = MkInt` and `Basics.Int` share a spelling, and the message that names
/// both writes `Test.Int` against `Basics.Int`.
#[derive(Debug, Clone, Copy)]
enum AdtNames<'a> {
    /// `Size`.
    Unqualified,
    /// `Widget.Size`, or `AcmeWidgets.Size.Size`: the union's module as the checked
    /// package spells it, then its own name. [`Spellings`] also says how one it cannot
    /// import is written.
    Qualified(&'a Spellings),
}

impl AdtNames<'_> {
    /// Whether the types a single message is about have to be written qualified for
    /// that message to distinguish the declarations it names.
    ///
    /// The question is not whether the *types* are spelled alike — `A.Size` against
    /// `Lib.Size A.Size` renders as `Size` against `Size Size`, which differs as
    /// text while still using one word for three declarations. It is whether any two
    /// of the unions and scalars named anywhere in those types are different
    /// declarations with the same bare name; if so every union and scalar in the
    /// sentence is qualified, since qualifying only the colliding pair would read as
    /// if the rest had no module. A scalar counts by its own declaration
    /// ([`TypeLiteral::declaration`]), which is how a module's own `Int` is told from
    /// the `Int` of `Basics`; two scalars never share a bare name with each other.
    /// Two declarations may share their module's name too, when two packages each
    /// hold one, and they are still two: a [`QualName`] carries its package.
    fn collide<'t>(types: impl IntoIterator<Item = &'t Type>) -> bool {
        let mut names: Vec<Cow<QualName>> = Vec::new();

        for tpe in types {
            tpe.collect_adt_names(&mut names);
        }

        names.iter().enumerate().any(|(i, name)| {
            names[i + 1..]
                .iter()
                .any(|other| other != name && other.unqualified_name() == name.unqualified_name())
        })
    }
}

/// How the package being checked spells each module in reach: the key `compile_package`
/// stores that module's [`Interface`] under in the map it hands [`type_check`], and the
/// module under check's own name.
///
/// A qualified message writes a union by this spelling rather than by its declaring
/// module's own name, because the two differ for a wrapped dependency — and they have to
/// differ in the message whenever two packages each hold a module of the same name.
/// `AcmeWidgets.Size.Size` against `Size.Size` tells the two unions apart, and is what
/// the checked package's own source writes; `Size.Size` against `Size.Size` would not,
/// and the package name — `acme-widgets` — is a spelling no Zelkova source contains.
///
/// A module the checked package cannot import has no spelling in its source. One of its
/// unions is written with the declaring package's namespace, then the module and the
/// type, as a package that wraps that dependency would write it
/// ([`DEC-32` decision
/// 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-32.md#1--a-type-reachable-only-through-another-package-is-written-with-its-declaring-packages-namespace)).
#[derive(Debug, Clone, Default)]
pub(crate) struct Spellings(HashMap<ModuleName, Name>);

impl Spellings {
    /// The spellings of every module `interfaces` holds, plus `module`'s own.
    ///
    /// A module reachable by two spellings is written by the first in alphabetical
    /// order, so the message does not change between runs.
    pub(crate) fn of(module: &ModuleName, interfaces: &HashMap<Name, Interface>) -> Spellings {
        let mut spellings: HashMap<ModuleName, Name> = HashMap::new();

        for (spelling, interface) in interfaces {
            spellings
                .entry(interface.module_name.clone())
                .and_modify(|kept| {
                    if spelling.as_str() < kept.as_str() {
                        *kept = spelling.clone();
                    }
                })
                .or_insert_with(|| spelling.clone());
        }

        spellings.insert(module.clone(), module.name().clone());

        Spellings(spellings)
    }

    /// These spellings, and the own name of each of `modules` that is a module of
    /// `package` and has none. A package writes its own modules by their names.
    ///
    /// The map a module is checked against holds the modules of its package checked
    /// before it. A message about a whole build can name a type of one checked after it,
    /// which this gives its spelling.
    pub(crate) fn with_modules_of<'a>(
        mut self,
        package: &PackageName,
        modules: impl IntoIterator<Item = &'a ModuleName>,
    ) -> Spellings {
        for module in modules {
            if module.package() == package {
                self.0
                    .entry(module.clone())
                    .or_insert_with(|| module.name().clone());
            }
        }
        self
    }

    /// `name` as the checked package writes it: its module's spelling, then its own
    /// name.
    ///
    /// A module with no spelling here — one the checked package cannot import, whose
    /// union reached it through another module's signature — is written under its
    /// package's [namespace](PackageName::namespace): `AcmeWidgets.Size.Size`.
    /// `zelkova-core` is never wrapped, so one of its modules is written by its own name.
    /// When the checked package already spells another module with those words, they are
    /// that module's, and the union is written with its package's name instead,
    /// `acme-widgets:Size.Size`, the form a diagnostic names a package's file in.
    pub(crate) fn spell(&self, name: &QualName) -> String {
        let module = ModuleName::new(name.package().clone(), name.module_name());

        if let Some(spelling) = self.0.get(&module) {
            return format!("{}.{}", spelling, name.unqualified_name());
        }

        let unimported = if name.package().is_core() {
            name.module_name()
        } else {
            name.module_name()
                .qualify_with(name.package().namespace().to_string())
        };

        if self.0.values().any(|spelling| *spelling == unimported) {
            format!("{}:{}", name.package(), name.to_name())
        } else {
            format!("{}.{}", unimported, name.unqualified_name())
        }
    }
}

/// A [`Type`] written with every union named by its module, as the checked package
/// spells it.
///
/// The counterpart of `Type`'s own [`Display`](std::fmt::Display), which writes the
/// unqualified half.
struct Qualified<'a>(&'a Type, &'a Spellings);

impl std::fmt::Display for Qualified<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.write(f, AdtNames::Qualified(self.1), None)
    }
}

impl std::fmt::Debug for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Type::Literal(lit) => write!(f, "Lit({:?})", lit),
            Type::Variable(TypeVariable { id, rigid: None }) => write!(f, "Var(#{})", id),
            Type::Variable(TypeVariable {
                id,
                rigid: Some((name, _)),
            }) => write!(f, "Rigid({}#{})", name, id),
            Type::Fun {
                param_tpe,
                return_tpe,
            } => write!(f, "Fun({:?} -> {:?})", param_tpe, return_tpe),
            Type::Tuple(Tuple::Two(a, b)) => write!(f, "({:?}, {:?})", a, b),
            Type::Tuple(Tuple::Three(a, b, c)) => write!(f, "({:?}, {:?}, {:?})", a, b, c),
            Type::Unit => write!(f, "()"),
            Type::Adt(name, args) if args.is_empty() => write!(f, "{}", name.to_name()),
            Type::Adt(name, args) => write!(f, "{}({:?})", name.to_name(), args),
            Type::Record(fields) => {
                let fields: Vec<String> = fields
                    .iter()
                    .map(|(label, tpe)| format!("{}: {:?}", label.as_str(), tpe))
                    .collect();
                write!(f, "{{{}}}", fields.join(", "))
            }
        }
    }
}

/// Writes a type the way the source would spell it, so diagnostics can quote it.
///
/// This is deliberately not `Debug`: `Debug` prints the typer's own vocabulary
/// (`Lit(Int)`, `Var(#3)`), which is what you want at a breakpoint and never what
/// you want in a message the user reads. Inference variables have no source syntax
/// at all, so they are written `t3` — Elm's convention for an unsolved variable.
impl std::fmt::Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.write(f, AdtNames::Unqualified, None)
    }
}

impl Type {
    /// The type as a message writes one that has variables of no source's naming: each
    /// variable is a letter, `a` to `z` and on, in the order it first appears, where
    /// [`Display`](std::fmt::Display) writes the inference variable (`t10122`) that no
    /// source mentions. A type with no variable reads the same either way.
    pub(crate) fn written_with_letters(&self) -> String {
        let names: VariableNames = free_variables_in_order(self)
            .into_iter()
            .enumerate()
            .map(|(position, variable)| (variable, classes::letter(position)))
            .collect();
        WithNames(self, &names).to_string()
    }

    /// Every union and scalar named anywhere in this type, outermost first, appended
    /// to `out`.
    ///
    /// A union's arguments are types in their own right and may name unions of their
    /// own, so this recurses rather than reading the head alone. [`AdtNames::collide`]
    /// is what it exists for: deciding how to write a type means looking at every
    /// name the rendering will contain, not only the one at the top. A scalar is named
    /// by the declaration it stands for, which the literal does not hold, so it is
    /// built here and the names are owned where they have to be.
    fn collect_adt_names<'a>(&'a self, out: &mut Vec<Cow<'a, QualName>>) {
        match self {
            Type::Variable(_) | Type::Unit => {}
            Type::Literal(literal) => out.push(Cow::Owned(literal.declaration())),
            Type::Fun {
                param_tpe,
                return_tpe,
            } => {
                param_tpe.collect_adt_names(out);
                return_tpe.collect_adt_names(out);
            }
            Type::Tuple(Tuple::Two(a, b)) => {
                a.collect_adt_names(out);
                b.collect_adt_names(out);
            }
            Type::Tuple(Tuple::Three(a, b, c)) => {
                a.collect_adt_names(out);
                b.collect_adt_names(out);
                c.collect_adt_names(out);
            }
            Type::Adt(name, args) => {
                out.push(Cow::Borrowed(name));
                for arg in args {
                    arg.collect_adt_names(out);
                }
            }
            Type::Record(fields) => {
                for tpe in fields.values() {
                    tpe.collect_adt_names(out);
                }
            }
        }
    }

    /// The body of every rendering: the same text each time, except for how a union is
    /// named and how a variable is. See [`AdtNames`], and [`Display`](std::fmt::Display)
    /// for why unions are normally written bare.
    ///
    /// A variable is `t3` unless `variables` has a name for it, which is how a message
    /// writes the variables of an annotation the way the source did.
    fn write(
        &self,
        f: &mut std::fmt::Formatter<'_>,
        names: AdtNames,
        variables: Option<&VariableNames>,
    ) -> std::fmt::Result {
        /// The same, wrapped in parentheses.
        fn parenthesised(
            tpe: &Type,
            f: &mut std::fmt::Formatter<'_>,
            names: AdtNames,
            variables: Option<&VariableNames>,
        ) -> std::fmt::Result {
            write!(f, "(")?;
            tpe.write(f, names, variables)?;
            write!(f, ")")
        }

        match self {
            Type::Literal(literal) => match names {
                AdtNames::Unqualified => match literal {
                    TypeLiteral::Int => write!(f, "Int"),
                    TypeLiteral::Char => write!(f, "Char"),
                    TypeLiteral::Float => write!(f, "Float"),
                    TypeLiteral::String => write!(f, "String"),
                },
                AdtNames::Qualified(spellings) => {
                    write!(f, "{}", spellings.spell(&literal.declaration()))
                }
            },
            Type::Variable(variable) => match variables.and_then(|names| names.get(variable)) {
                Some(name) => write!(f, "{}", name),
                None => write!(f, "{}", variable.spelling()),
            },
            // The parameter of a function type is parenthesised when it is itself a
            // function, because `->` is right-associative: `(a -> b) -> c` and
            // `a -> b -> c` are different types.
            Type::Fun {
                param_tpe,
                return_tpe,
            } => {
                match **param_tpe {
                    Type::Fun { .. } => parenthesised(param_tpe, f, names, variables)?,
                    _ => param_tpe.write(f, names, variables)?,
                }
                write!(f, " -> ")?;
                return_tpe.write(f, names, variables)
            }
            Type::Tuple(Tuple::Two(a, b)) => {
                write!(f, "( ")?;
                a.write(f, names, variables)?;
                write!(f, ", ")?;
                b.write(f, names, variables)?;
                write!(f, " )")
            }
            Type::Tuple(Tuple::Three(a, b, c)) => {
                write!(f, "( ")?;
                a.write(f, names, variables)?;
                write!(f, ", ")?;
                b.write(f, names, variables)?;
                write!(f, ", ")?;
                c.write(f, names, variables)?;
                write!(f, " )")
            }
            Type::Unit => write!(f, "()"),
            Type::Adt(name, args) => {
                match names {
                    AdtNames::Unqualified => write!(f, "{}", name.unqualified_name())?,
                    AdtNames::Qualified(spellings) => write!(f, "{}", spellings.spell(name))?,
                }
                for arg in args {
                    // Same reason as above: an argument that is itself applied or a
                    // function needs parentheses to stay the same type when re-read.
                    write!(f, " ")?;
                    match arg {
                        Type::Adt(_, inner) if !inner.is_empty() => {
                            parenthesised(arg, f, names, variables)?
                        }
                        Type::Fun { .. } => parenthesised(arg, f, names, variables)?,
                        _ => arg.write(f, names, variables)?,
                    }
                }
                Ok(())
            }
            // The spelling [Records](https://francois.monniot.eu/zelkova-lang/spec/records.html#the-type) uses, the
            // fields in label order. The braces delimit it, so no position needs it
            // parenthesised, and a field's type is written as it is anywhere else.
            Type::Record(fields) => {
                write!(f, "{{ ")?;
                for (position, (label, tpe)) in fields.iter().enumerate() {
                    if position > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{} : ", label.as_str())?;
                    tpe.write(f, names, variables)?;
                }
                write!(f, " }}")
            }
        }
    }
}

/// Two types that have to match, and why.
///
/// # What the two sides mean
///
/// Unification treats them symmetrically; the order is a rendering convention, and
/// the only thing that reads it is the headline — *cannot match `left` with `right`*.
/// `collect` therefore writes the declared or expected side first where the source
/// has one (an annotation's type, a pattern's type) and the inferred side second, so
/// the sentence comes out in the order a reader expects.
///
/// What the sides are emphatically *not* is a way to tell which type belongs to the
/// text at `origin.span`. By the time a constraint fails, `unify` has substituted
/// other constraints' solutions into both sides, and may have decomposed it into a
/// component of the types the source mentioned. That is why the labels name the
/// [`Reason`] and leave the types to the headline — see [`Reason::describes`].
///
/// # Why these are held in a `Vec` and not a `HashSet`
///
/// They used to be a `HashSet<Constraint>`, back when a constraint was a bare pair of
/// types. An origin makes that collection wrong twice over. Deduplication now
/// discards *provenance*: two constraints with equal types but different origins are
/// one entry, and which origin survives is whichever was inserted first. And the
/// order a `HashSet` yields is unspecified, so which constraint `unify` reaches first
/// — and therefore which one is reported when several are unsatisfiable — would vary
/// between runs of the same compiler on the same file.
///
/// A `Vec` fixes both, and buys a third thing: source order. The annotation is
/// pushed first, so its type is substituted into the body's constraints before they
/// are solved, which is what lets a mismatch deep in the body say that `Int` came
/// from the annotation. The cost is that duplicate constraints are no longer
/// collapsed, which is a few more `unify` steps on terms that repeat a type.
#[derive(Debug, Clone, PartialEq)]
struct Constraint {
    left: Type,
    right: Type,
    origin: Origin,
}

impl Constraint {
    fn new(left: Type, right: Type, reason: Reason, span: NodeSpan) -> Constraint {
        Constraint {
            left,
            right,
            origin: Origin::new(reason, span),
        }
    }

    /// A constraint between two components of this one — the parameters of two
    /// function types being matched, say — which is about the same source text and
    /// was required for the same reason, unless the origin says what else its components
    /// are about (`Origin::component`).
    ///
    /// The origin is inherited whole, side provenance included: if a substitution
    /// rewrote the left type, it rewrote whatever the left type decomposes into. That
    /// is an over-approximation — a substitution that reached only the return half of
    /// an arrow is credited with the parameter half too — but it errs towards naming
    /// a constraint that did carry a type in, which is the direction that keeps a
    /// caret on the source rather than on the compiler's working.
    ///
    /// The narrower text is what a component that *fails* is about. A type the right side
    /// *supplies*, the literal's own for a list literal, is still credited to the whole:
    /// `push [flag] 1` wants a `Bool` because of `[flag]`, not of an element beside the `1`.
    fn component(&self, left: Type, right: Type) -> Constraint {
        let mut origin = self.origin.clone();
        if let Some(Cause { reason, span, .. }) = origin.component.take() {
            origin.rewritten(Side::Right, self.origin.own_cause());
            origin.reason = reason;
            origin.span = span;
        }

        Constraint {
            left,
            right,
            origin,
        }
    }
}

/// Which use of a record wrote a `FieldConstraint`. It decides what the constraint's
/// errors say and which text their carets are under; nothing about how the constraint
/// is solved depends on it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RecordUse {
    /// `record.label`.
    Access,
    /// `.label`, applied or not.
    Accessor,
    /// One field of `{ record | label = value }`.
    Update,
    /// One entry of a record pattern, `{ label = pattern }` or `{ label }`.
    Pattern,
}

/// What could supply the record type an [`ErrorKind::RecordTypeUnknown`] is missing —
/// which is what its note tells the reader to do about it. `unifier::unknown` decides it.
///
/// "Part of the declaration's type" means a variable of the declaration's solved type
/// — a parameter's, the result's, or inside either — or the field type of another use
/// whose record type is one: an annotation, unified with that type, would solve the
/// variable, and reading the use would solve the next.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Supplier {
    /// The declaration has no annotation, and the record type is part of its type: an
    /// annotation writing a record type there would supply it.
    Annotation,
    /// The record type is part of the declaration's type, and the declaration's
    /// annotation writes a type variable there — `f : a -> Int` with body `r.x` — or
    /// around it.
    AnnotationVariable,
    /// The record type is a variable of a `let` binding's own annotation, and is not part
    /// of the declaration's type.
    LetAnnotationVariable,
    /// The record type is not part of the declaration's type — `.x` passed where any
    /// value is taken, as in `first n .x` — so no annotation on the declaration could
    /// supply it, and only its body can.
    Body,
    /// As [`Body`](Self::Body), in a declaration inferred together with others it is in a
    /// cycle with (`infer_group`). An annotation does more there than write a type: it
    /// takes the declaration it is on out of the cycle.
    Cycle,
}

/// A type said to be a record holding `label`, with that field at `field`: what a field
/// access, an update, an accessor and each entry of a record pattern say about the record
/// they use.
///
/// # Why it is not a [`Constraint`]
///
/// `person.name` says of `person`'s type only that it has a `name`. That is not an
/// equation between two types this unifier can write: a record type names every field it
/// has ([records are closed](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-are-closed)), and there is
/// no row variable to stand for the fields `person.name` does not mention. Solving it
/// would mean inventing a record type out of the labels the declaration happens to touch,
/// which is exactly what [the language rules
/// out](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-use-does-not-decide-a-records-type): `nameOf person =
/// person.name` would take a record with one field. So a field constraint is never an
/// equation while its record type is unknown, and **nothing here ever solves a variable
/// standing for a record type**. The type has to come from somewhere else in the
/// declaration — its annotation, a record expression, a function of known type, a
/// constructor's argument — and the constraint only reads it.
///
/// # When it is read
///
/// After [`unifier::unify`] has solved every ordinary constraint of the declaration, by
/// `unifier::read_fields` — except a record pattern's entry, which `unifier::solve` reads
/// at its place among the equations when its record type is known there (*A record
/// pattern*, below). What supplies the record type may be written after the form
/// as well as before it, so a field constraint cannot be decided at the point
/// `constraint::collect` meets it; with the whole declaration solved, it can. Then, with
/// the substitution applied to `record`:
///
/// - **A record type holding `label`**: the constraint becomes the ordinary equation
///   between that field's type and `field`, solved at once and merged into the
///   substitution. A mismatch there is an [`ErrorKind::UnificationFailed`] with the
///   caret at `field_span` and the constraint's own `reason`.
/// - **A record type without it**: [`ErrorKind::MissingField`], at `label_span`. For an
///   update that is the update that would add a field.
/// - **Another type that is not a variable**: [`ErrorKind::NotARecord`], at
///   `label_span`. Each of these two carries what brought the record type in — the
///   probe's origin's cause for its left side — for a secondary label, as a mismatch's
///   explanation is.
/// - **Still a variable**: not decided yet. Reading another field constraint may solve
///   it: in `r.a.b` the record type of `.b` is the field type `.a` reads, and in `(.a
///   r).b` it is the accessor's result. So the constraints are read in passes, in the
///   order they were collected — which is the order their labels were written — each
///   pass seeing what the ones before it solved. A pass that decides none of the
///   constraints left is the end: nothing will ever supply their record types, and one
///   of them is [`ErrorKind::RecordTypeUnknown`], with the caret on the whole form —
///   unless a name that did not resolve, a hole, explains every one of them, its own
///   error standing already. `unifier::unknown` says which one and when a hole explains
///   it. Every pass decides at least one constraint or is the last, so the passes stop.
///
/// A record type only becomes *more* known as the passes go, never less, so whether a
/// declaration's field constraints are all satisfied does not depend on the order they
/// are read in. Which of several unknown ones is reported does not depend on it either
/// as long as one is the root the others wait on — `r.a` in an unannotated `r.a.b` or
/// `.b r.a` — and otherwise the order picks it, the same on every run. Only that one is
/// reported, as only a declaration's first failed equation is.
///
/// # Why there is nothing to generalise past
///
/// A declaration is put in the environment other declarations are checked against by
/// its annotation, or by the type inferred for it once its own field constraints have been
/// read; a group of unannotated declarations that mention each other is no exception, since
/// `infer_group` solves each member on its own first. So a field constraint is always read
/// inside the one declaration that wrote it, and a use of that declaration from another one
/// never supplies its record type — which is the rule as
/// [Records](https://francois.monniot.eu/zelkova-lang/spec/records.html#a-use-does-not-decide-a-records-type) states it.
/// Within a group it also means a member gets no record type from another's body
/// (`SPEC-47`).
/// A type variable an annotation writes, `get : { x : a } -> a`, is a variable inside a
/// record type and not a record type's variable, so `r.x` reads it; one written for the
/// record itself, `f : a -> Int` with body `r.x`, supplies no record type and is
/// [`ErrorKind::RecordTypeUnknown`].
///
/// The generalisation step inside a declaration, a `let` binding's (`annotate::generalise`),
/// keeps out every
/// variable a field constraint mentions. Generalising over one — a `let`-bound `get r =
/// r.x` used as `get { x = 1 }` — would copy the constraint's variable at each use, and the
/// constraint, waiting on the original, would never be decided. Kept out, the variable is
/// decided by the uses, inside the declaration that wrote the constraint, as above.
///
/// # A record pattern
///
/// A record pattern names a subset of a record's fields and says of the type it is matched
/// against what an accessor says of its argument's, once per entry: it is the fourth
/// [`RecordUse`], one field constraint per entry, whose `record` is the type the pattern
/// is matched against — a `case`'s scrutinee, a parameter's, or the type of the position
/// it is written in inside another pattern — and whose `field` is the entry's own type,
/// the one its sub-pattern is held to and a name it binds is bound at. `form_span` is the
/// whole pattern, `label_span` the entry's label and `field_span` the entry's own pattern,
/// so a mismatch between that pattern and the field's declared type is blamed on the
/// sub-pattern. `constraint::pattern_constraints` writes them in the order the labels were
/// written at any depth: each entry just before the entries of a record pattern nested in
/// it, and those before the next entry, so `{ a = { b }, d }` gives `a`, `b`, `d`. The
/// field types of a pattern nested in an entry, `{ centre = { x } }`, are therefore read
/// in turn as `r.a.b`'s are.
///
/// That is the mechanism unchanged, but not quite nothing more than a variant:
/// `constraint::pattern_constraints`, which `constraint::collect` reaches through `walk`,
/// pushes onto the field list as well as onto the equations, the equation a decided entry
/// becomes carries a [`Reason`] of its own — one of three, by whether the entry's pattern
/// is a name, binds none or binds some, since that decides what a failure of it can mean
/// and so what its note says — and the argument types of a constructor pattern that did
/// not resolve count as holes, since that constructor's real type is what would have
/// supplied a record pattern written as one of its arguments.
///
/// An entry is read where it sits in the equation sequence — see `read_at` — and not
/// after every equation: after the equation that holds its own pattern to the type of its
/// position, when it has one, and before the equations of its sub-patterns and of the
/// branch body. A record type that is a record by then gives the field's type to the
/// names the entry binds before the body is solved, so a body that uses one at another
/// type is reported at the body (`Reason::DeclarationBody`), as under a tuple pattern,
/// whose equation also comes first. It is a record by then, for one, where the pattern is
/// a parameter of a declaration with an annotation, whose equation is the first of the
/// declaration's, whether it is written as one clause or several. And an entry's own pattern that does not match the field's
/// type is reported at that pattern, whose equation has already fixed the entry's type.
/// `unifier::unify_reading` reads the entries so placed.
///
/// An entry whose record type is still a variable where it sits waits for the late read
/// with every other constraint, as in `case same person of { name } -> …`, whose scrutinee
/// gets its type from an equation written after the branches'. A failure of that read is blamed on the entry, with
/// [`Reason::RecordPatternBinding`] or [`Reason::RecordPatternEntryWithBindings`] saying a
/// use may be what failed.
///
/// # What else is read late
///
/// A class obligation is the other kind of constraint the solver can only answer once
/// unification has run: a third list beside this one in `constraint::Constraints`, read
/// by `classes::discharge` after `unifier::read_fields` in `infer_annotated` — after,
/// because reading a field can solve the variable an instance is looked up by. Reading an
/// obligation adds nothing to the substitution: an instance's context is more obligations
/// and never an equation, so no obligation can decide a field constraint, and the order of
/// the two reads has one direction only.
#[derive(Debug, Clone)]
struct FieldConstraint {
    /// The type said to be a record. Usually still a variable when collected.
    record: Type,
    label: Name,
    /// The type the field is used at: the access's own type, an update's new value's, an
    /// accessor's result, or a record pattern's entry's.
    field: Type,
    form: RecordUse,
    /// The reason the equation this constraint becomes carries, once its record type is
    /// known: [`Reason::Access`], [`Reason::Accessor`] or [`Reason::UpdateField`] for the
    /// first three forms, and for a record pattern's entry one of the three record
    /// pattern reasons, chosen by what the entry's own pattern binds.
    reason: Reason,
    /// Where in the equation sequence this constraint is read, when it is read before the
    /// equations are all solved: the number of equations the declaration's own list holds
    /// before it. `Some` for a record pattern's entry and `None` for the other three
    /// forms, which are read only after every equation. See *A record pattern*.
    read_at: Option<usize>,
    /// The whole form — the caret of [`ErrorKind::RecordTypeUnknown`].
    form_span: NodeSpan,
    /// The label for an access, an update and a record pattern's entry, and the whole
    /// accessor for an accessor — the caret of [`ErrorKind::MissingField`] and
    /// [`ErrorKind::NotARecord`].
    label_span: NodeSpan,
    /// The text whose type is `field` — the access, the new value, the accessor, the
    /// entry's own pattern — and the caret of a mismatch between it and the field's
    /// declared type.
    field_span: NodeSpan,
}

impl FieldConstraint {
    /// This constraint read against everything solved so far: the equation it has
    /// become, `None` while its record type is still a variable, or the error it is.
    ///
    /// The equation is written declared-first, as `Constraint` asks: the field's type in
    /// the record, then the type it is used at. Its origin is the one
    /// [`Substitution::apply`] gives a constraint between `record` and `field`, so the
    /// declared side is explained by whatever brought the record type in — the
    /// annotation, typically — and a mismatch can say so.
    fn read(&self, substitution: &Substitution) -> Result<Option<Constraint>, ErrorKind> {
        let probe = substitution.apply(&Constraint::new(
            self.record.clone(),
            self.field.clone(),
            self.reason,
            self.field_span,
        ));

        match &probe.left {
            Type::Variable(_) => Ok(None),
            Type::Record(fields) => match fields.get(&self.label) {
                Some(declared) => Ok(Some(Constraint {
                    left: declared.clone(),
                    right: probe.right,
                    origin: probe.origin,
                })),
                None => Err(ErrorKind::MissingField {
                    record: Box::new(probe.left.clone()),
                    label: self.label.clone(),
                    form: self.form,
                    span: self.label_span,
                    because: probe.origin.left_from,
                }),
            },
            other => Err(ErrorKind::NotARecord {
                tpe: Box::new(other.clone()),
                label: self.label.clone(),
                form: self.form,
                span: self.label_span,
                because: probe.origin.left_from,
            }),
        }
    }

    /// The error this constraint is when nothing ever supplied its record type.
    fn unknown(&self, supplier: Supplier) -> ErrorKind {
        ErrorKind::RecordTypeUnknown {
            label: self.label.clone(),
            form: self.form,
            span: self.form_span,
            supplier,
        }
    }
}

/// What one type variable was solved to, and where that type came from.
///
/// A variable solved to another flexible one has no type yet, only a link, and its cause
/// is that of the constraint that made the link. When a later solution gives it a type,
/// [`rewrite`](Self::rewrite) says which cause it has from then on.
///
/// The cause is not used by inference at all. It is carried so that when this
/// solution is substituted into another constraint and *that* constraint then fails,
/// the failure can say where the type it failed against came from — see
/// [`Origin::left_from`].
///
/// It is a [`Cause`] and not an `Origin` because the question it answers is already
/// settled: [`Origin::cause_of`] resolved, at the moment the variable was solved,
/// whether the solving constraint introduced this type or was handed it, and
/// [`rewrite`](Self::rewrite) replaces the cause of a link when the type arrives. Nothing
/// downstream has to walk anything.
// No `Eq`: a `Cause` holds a `NodeSpan`, whose `PartialEq` is deliberately blind
// (see its documentation), so equality here is a claim about the types and the
// reasons, not about the positions.
#[derive(Debug, PartialEq, Clone)]
struct Solution {
    tpe: Type,
    cause: Cause,
}

impl Solution {
    /// Whether the type is a flexible variable and no other, solved by a constraint that
    /// only [passes a type on](Reason::passes_through): a link that brings no type in.
    fn is_bare_link(&self) -> bool {
        self.cause.reason.passes_through()
            && matches!(&self.tpe, Type::Variable(link) if !link.is_rigid())
    }

    /// Rewrite the type with `newer`, the solutions of a later constraint.
    ///
    /// The type `newer` gives a [bare link](Self::is_bare_link) is credited to what
    /// supplied that type and not to the link. In `if c then 2 else let y = 1 in Red`,
    /// the two branches are linked through the `if`'s type before the literal gives it
    /// `Int`; the `else` branch's `Int` is the literal's.
    ///
    /// A compound type keeps its one cause, whatever later supplies the types of the
    /// variables inside it, so what fails against one of those parts is explained by the
    /// compound's cause (`ERR-52`).
    fn rewrite(&mut self, newer: &Substitution) {
        if let Type::Variable(link) = &self.tpe
            && !link.is_rigid()
            && self.cause.reason.passes_through()
            && let Some(solution) = newer.solutions.get(link)
            && !matches!(&solution.tpe, Type::Variable(next) if !next.is_rigid())
        {
            self.cause = Cause {
                link: self
                    .cause
                    .link
                    .or(Some((self.cause.reason, self.cause.span))),
                untyped: false,
                ..solution.cause
            };
        }
        self.tpe = newer.apply_type(&self.tpe);
    }
}

#[derive(Debug, PartialEq)]
struct Substitution {
    solutions: HashMap<TypeVariable, Solution>,
}

impl Substitution {
    // constructors

    fn empty() -> Substitution {
        Substitution {
            solutions: HashMap::new(),
        }
    }

    fn one(tvar: TypeVariable, tpe: Type, cause: Cause) -> Substitution {
        let mut sub = Substitution::empty();

        sub.solutions.insert(tvar, Solution { tpe, cause });

        sub
    }

    // methods

    /// Rewrite a constraint with everything solved so far, recording for each side
    /// which solution first reached it.
    ///
    /// "First" is by type variable id: ids are handed out as inference walks the term,
    /// so that order is roughly the order the user wrote things in. See
    /// [`apply_ranked`](Self::apply_ranked).
    fn apply(&self, c: &Constraint) -> Constraint {
        self.apply_ranked(c, |tvar| tvar.id)
    }

    /// [`apply`](Self::apply), with "first" being the solution whose variable has the
    /// lowest `rank`.
    ///
    /// The two sides are tracked apart, because that is what tells a relayed type
    /// from an introduced one later on — see [`Origin::cause_of`]. A solution that
    /// rewrites only the right side has said nothing about the left, and treating it
    /// as though it had is what made a type error blame an annotation that was not
    /// load-bearing.
    ///
    /// `rank` must be distinct for distinct variables: "first" has to mean the same
    /// thing on every run, or the secondary label of a diagnostic would move between
    /// compilations of an unchanged file.
    fn apply_ranked<K: Ord>(
        &self,
        c: &Constraint,
        rank: impl Fn(&TypeVariable) -> K,
    ) -> Constraint {
        let mut origin = c.origin.clone();

        for (side, tpe) in [(Side::Left, &c.left), (Side::Right, &c.right)] {
            let mut variables = HashSet::new();
            unifier::free_variables(tpe, &mut variables);
            // A solution that does not mention a variable a side uses rewrites
            // nothing there, and explains nothing about it either.
            let first = variables
                .iter()
                .filter_map(|tvar| self.solutions.get_key_value(tvar))
                .min_by_key(|(tvar, _)| rank(tvar));
            if let Some((_, solution)) = first {
                let cause = Cause {
                    untyped: solution.cause.untyped || solution.is_bare_link(),
                    ..solution.cause
                };
                origin.rewritten(side, cause);
            }
        }

        Constraint {
            left: self.apply_type(&c.left),
            right: self.apply_type(&c.right),
            origin,
        }
    }

    /// Rewrite every solved variable of `tpe`, in one walk of it.
    ///
    /// One walk is enough because no solution's type mentions a solved variable: the
    /// occurs check keeps a variable out of its own solution, and [`merge`](Self::merge)
    /// and `unifier::Solving::add` rewrite the older solutions as newer ones arrive.
    fn apply_type(&self, tpe: &Type) -> Type {
        match tpe {
            Type::Literal(_) | Type::Unit => tpe.clone(),
            Type::Variable(tvar) => match self.solutions.get(tvar) {
                Some(solution) => solution.tpe.clone(),
                None => tpe.clone(),
            },
            Type::Fun {
                param_tpe,
                return_tpe,
            } => Type::Fun {
                param_tpe: Box::new(self.apply_type(param_tpe)),
                return_tpe: Box::new(self.apply_type(return_tpe)),
            },
            Type::Tuple(Tuple::Two(a, b)) => {
                Type::Tuple(Tuple::two(self.apply_type(a), self.apply_type(b)))
            }
            Type::Tuple(Tuple::Three(a, b, c)) => Type::Tuple(Tuple::three(
                self.apply_type(a),
                self.apply_type(b),
                self.apply_type(c),
            )),
            Type::Adt(name, args) => Type::Adt(
                name.clone(),
                args.iter().map(|a| self.apply_type(a)).collect(),
            ),
            Type::Record(fields) => Type::Record(
                fields
                    .iter()
                    .map(|(label, tpe)| (label.clone(), self.apply_type(tpe)))
                    .collect(),
            ),
        }
    }

    /// Rewrite **every** type in a typed term with everything solved — the *zonk*.
    ///
    /// `annotate` gives each node a fresh inference variable and unification solves
    /// those variables somewhere else entirely, so until this runs a node's `tpe` is a
    /// `t17` that means nothing on its own. Applying the substitution to the root's
    /// type alone is enough to answer "what type is this declaration", which is all
    /// inference ever needed; it leaves every node below still holding a variable,
    /// which is not enough to generate code from
    /// ([`DEC-18` decision 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md)).
    ///
    /// The types a pattern carries are rewritten too: a constructor pattern's
    /// arguments and the bindings it introduces are the types the branch body's
    /// variables were bound at.
    fn apply_term(&self, term: TypedTerm) -> TypedTerm {
        let kind = match term.kind {
            kind @ (TypedTermKind::Int(_)
            | TypedTermKind::Char(_)
            | TypedTermKind::String(_)
            | TypedTermKind::Float(_)
            | TypedTermKind::Unit
            | TypedTermKind::Hole) => kind,
            TypedTermKind::Identifier { reference, context } => TypedTermKind::Identifier {
                reference,
                context: self.apply_predicates(context),
            },
            TypedTermKind::Fun { param, body } => TypedTermKind::Fun {
                param: self.apply_binder(param),
                body: Box::new(self.apply_term(*body)),
            },
            TypedTermKind::Apply {
                fun,
                arg,
                saturation,
                self_tail_call,
                form,
            } => TypedTermKind::Apply {
                fun: Box::new(self.apply_term(*fun)),
                arg: Box::new(self.apply_term(*arg)),
                saturation,
                self_tail_call,
                form,
            },
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => TypedTermKind::If {
                cond: Box::new(self.apply_term(*cond)),
                true_branch: Box::new(self.apply_term(*true_branch)),
                false_branch: Box::new(self.apply_term(*false_branch)),
            },
            TypedTermKind::Let { groups, body } => TypedTermKind::Let {
                groups: groups
                    .into_iter()
                    .map(|group| {
                        group
                            .into_iter()
                            .map(|binding| TypedLetTerm {
                                binder: self.apply_binder(binding.binder),
                                annotation: binding.annotation,
                                value: self.apply_term(binding.value),
                            })
                            .collect()
                    })
                    .collect(),
                body: Box::new(self.apply_term(*body)),
            },
            TypedTermKind::Tuple(Tuple::Two(a, b)) => {
                TypedTermKind::Tuple(Tuple::two(self.apply_term(*a), self.apply_term(*b)))
            }
            TypedTermKind::Tuple(Tuple::Three(a, b, c)) => TypedTermKind::Tuple(Tuple::three(
                self.apply_term(*a),
                self.apply_term(*b),
                self.apply_term(*c),
            )),
            TypedTermKind::Case {
                scrutinee,
                branches,
                form,
            } => TypedTermKind::Case {
                scrutinee: Box::new(self.apply_term(*scrutinee)),
                branches: branches
                    .into_iter()
                    .map(|(pattern, body)| {
                        (
                            self.apply_pattern(pattern),
                            Box::new(self.apply_term(*body)),
                        )
                    })
                    .collect(),
                form,
            },
            TypedTermKind::Record(fields) => TypedTermKind::Record(self.apply_fields(fields)),
            TypedTermKind::Update { record, fields } => TypedTermKind::Update {
                record: Box::new(self.apply_term(*record)),
                fields: self.apply_fields(fields),
            },
            TypedTermKind::Access {
                record,
                label,
                label_span,
            } => TypedTermKind::Access {
                record: Box::new(self.apply_term(*record)),
                label,
                label_span,
            },
            kind @ TypedTermKind::Accessor { .. } => kind,
        };

        TypedTerm {
            span: term.span,
            tpe: self.apply_type(&term.tpe),
            kind,
        }
    }

    /// Rewrite the type of each predicate: the context of a use, or a declaration's own,
    /// as it stands once everything is solved.
    fn apply_predicates(&self, predicates: Vec<Predicate>) -> Vec<Predicate> {
        predicates
            .into_iter()
            .map(|predicate| Predicate {
                class: predicate.class,
                tpe: self.apply_type(&predicate.tpe),
            })
            .collect()
    }

    fn apply_fields(&self, fields: Vec<Field<TypedTerm>>) -> Vec<Field<TypedTerm>> {
        fields
            .into_iter()
            .map(|field| Field {
                label: field.label,
                label_span: field.label_span,
                value: self.apply_term(field.value),
            })
            .collect()
    }

    fn apply_binder(&self, binder: TypeBinder) -> TypeBinder {
        TypeBinder {
            tpe: self.apply_type(&binder.tpe),
            name: binder.name,
        }
    }

    fn apply_pattern(&self, pattern: TermPattern) -> TermPattern {
        let kind = match pattern.kind {
            kind @ (TermPatternKind::Anything
            | TermPatternKind::Bind(_)
            | TermPatternKind::Unit) => kind,
            TermPatternKind::Literal { tpe, value } => TermPatternKind::Literal {
                tpe: self.apply_type(&tpe),
                value,
            },
            TermPatternKind::Constructor {
                ctor,
                adt_args,
                args,
            } => TermPatternKind::Constructor {
                ctor,
                adt_args: adt_args.iter().map(|a| self.apply_type(a)).collect(),
                args: args
                    .into_iter()
                    .map(|arg| self.apply_sub_pattern(arg))
                    .collect(),
            },
            TermPatternKind::Tuple { elements } => TermPatternKind::Tuple {
                elements: elements.map(|element| self.apply_sub_pattern(element.clone())),
            },
            TermPatternKind::Hole { args } => TermPatternKind::Hole {
                args: args
                    .into_iter()
                    .map(|arg| self.apply_sub_pattern(arg))
                    .collect(),
            },
            TermPatternKind::Record { fields } => TermPatternKind::Record {
                fields: fields
                    .into_iter()
                    .map(|field| Field {
                        label: field.label,
                        label_span: field.label_span,
                        value: self.apply_sub_pattern(field.value),
                    })
                    .collect(),
            },
        };

        TermPattern {
            span: pattern.span,
            kind,
        }
    }

    fn apply_sub_pattern(&self, sub: SubPattern) -> SubPattern {
        SubPattern {
            tpe: self.apply_type(&sub.tpe),
            pattern: self.apply_pattern(sub.pattern),
        }
    }

    fn substitute(tpe: Type, tvar: &TypeVariable, replacement: &Type) -> Type {
        match tpe {
            Type::Literal(_) | Type::Unit => tpe,
            Type::Fun {
                param_tpe,
                return_tpe,
            } => Type::Fun {
                param_tpe: Box::new(Substitution::substitute(*param_tpe, tvar, replacement)),
                return_tpe: Box::new(Substitution::substitute(*return_tpe, tvar, replacement)),
            },
            Type::Tuple(Tuple::Two(a, b)) => Type::Tuple(Tuple::two(
                Substitution::substitute(*a, tvar, replacement),
                Substitution::substitute(*b, tvar, replacement),
            )),
            Type::Tuple(Tuple::Three(a, b, c)) => Type::Tuple(Tuple::three(
                Substitution::substitute(*a, tvar, replacement),
                Substitution::substitute(*b, tvar, replacement),
                Substitution::substitute(*c, tvar, replacement),
            )),
            Type::Adt(name, args) => Type::Adt(
                name,
                args.into_iter()
                    .map(|a| Substitution::substitute(a, tvar, replacement))
                    .collect(),
            ),
            Type::Record(fields) => Type::Record(
                fields
                    .into_iter()
                    .map(|(label, tpe)| (label, Substitution::substitute(tpe, tvar, replacement)))
                    .collect(),
            ),
            Type::Variable(tvar2) if tvar == &tvar2 => replacement.clone(),
            tpe @ Type::Variable(_) => tpe,
        }
    }

    fn merge(&self, other: Substitution) -> Substitution {
        // Merging other in self means we apply `other` substitution to `self` solutions
        // When merging, we want `other` solutions to take precedences over `self` solutions

        let self_solutions = self.solutions.iter().map(|(k, v)| {
            let mut solution = v.clone();
            solution.rewrite(&other);
            (k.clone(), solution)
        });

        let mut sub = Substitution::empty();

        sub.solutions.extend(self_solutions);
        sub.solutions.extend(other.solutions);

        sub
    }
}

/// Does `tvar` appear anywhere inside `tpe`?
///
/// `unify_variable` uses it as the occurs check that keeps it from building an infinite
/// type.
fn occurs(tvar: &TypeVariable, tpe: &Type) -> bool {
    match tpe {
        Type::Fun {
            param_tpe,
            return_tpe,
        } => occurs(tvar, param_tpe) || occurs(tvar, return_tpe),
        Type::Tuple(tuple) => tuple.iter().any(|t| occurs(tvar, t)),
        Type::Adt(_, args) => args.iter().any(|a| occurs(tvar, a)),
        Type::Record(fields) => fields.values().any(|t| occurs(tvar, t)),
        Type::Variable(tvar2) => tvar == tvar2,
        _ => false,
    }
}

/// Every variable of `tpe`, each once, in the order it first appears.
fn free_variables_in_order(tpe: &Type) -> Vec<TypeVariable> {
    fn walk(tpe: &Type, into: &mut Vec<TypeVariable>) {
        match tpe {
            Type::Literal(_) | Type::Unit => (),
            Type::Variable(tvar) => {
                if !into.contains(tvar) {
                    into.push(tvar.clone());
                }
            }
            Type::Fun {
                param_tpe,
                return_tpe,
            } => {
                walk(param_tpe, into);
                walk(return_tpe, into);
            }
            Type::Tuple(tuple) => tuple.iter().for_each(|t| walk(t, into)),
            Type::Adt(_, args) => args.iter().for_each(|t| walk(t, into)),
            Type::Record(fields) => fields.values().for_each(|t| walk(t, into)),
        }
    }

    let mut variables = Vec::new();
    walk(tpe, &mut variables);
    variables
}

/// A [`Type`] written with its variables named, the way an annotation wrote them, and
/// every union bare.
struct WithNames<'a>(&'a Type, &'a VariableNames);

impl std::fmt::Display for WithNames<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.0.write(f, AdtNames::Unqualified, Some(self.1))
    }
}

/// A predicate written as the source writes a constraint's use: the class, then the type,
/// in parentheses when it is itself applied.
fn predicate_text(predicate: &Predicate, spellings: &Spellings) -> String {
    let applied = match &predicate.tpe {
        Type::Fun { .. } => true,
        Type::Adt(_, args) => !args.is_empty(),
        _ => false,
    };
    let tpe = Spelled(&predicate.tpe, spellings);

    if applied {
        format!("{} ({})", predicate.class.unqualified_name(), tpe)
    } else {
        format!("{} {}", predicate.class.unqualified_name(), tpe)
    }
}

/// The names in scope while one declaration is annotated, and the counter its fresh
/// type variables come from.
///
/// Two kinds of name, looked up differently:
///
/// - A **binder** — a parameter, a `case` binding, a `let` binding — is introduced by
///   the term being annotated. Its type is one type: every use of it shares its
///   variables, which is what lets inference learn a parameter's type from how the body
///   uses it. The one exception is the variables a `let` binding's type was generalised
///   over ([`Local::quantified`]): each use gets fresh ones for those, as it does for a
///   global's.
/// - A **global** — a declaration of this module or of an imported one, or a
///   constructor — comes from `type_check`'s environment. Its type is read as quantified
///   over every variable in it, and [`by_name`](Self::by_name) hands each use a copy
///   with those variables replaced by fresh ones. That is what lets one declaration use
///   `Just` at `Maybe Int` and `Nothing` at `Maybe Char`, or `identity` at two types.
///
/// Reading every variable of a global as quantified is only right because none of its
/// variables is shared with anything else in the environment: each global was translated
/// from a declared type — an annotation or a union — on its own, or is the type inferred for
/// an unannotated declaration, which `infer_group` solved with no other name in scope but
/// globals and its own group. A binder shadows a
/// global of the same name.
struct Types {
    counter: u32,
    env: HashMap<String, Local>,
    globals: HashMap<String, Scheme>,
    /// One entry for each annotated `let` binding with variables of its own, whose value
    /// has been annotated.
    held: Vec<Held>,
    /// The types of the holes in the `let` groups solved so far, each read through its
    /// group's own solution (`annotate::generalise`).
    holes: Vec<Type>,
}

/// The variables a `let` binding's annotation has of its own, and what they must not
/// reach: they stand for every type a use of the binding chooses, so nothing outside the
/// binding can have one in its type.
struct Held {
    own: Vec<TypeVariable>,
    /// The variables of the binders that were in scope around the binding's value.
    enclosing: HashSet<TypeVariable>,
    /// Where the annotation was written.
    span: NodeSpan,
}

/// What the typer's environment holds for a binder: its type, and the variables of it
/// that a use replaces with fresh ones. Only a `let` binding has any, the ones
/// `annotate` generalised it over; a parameter's or a pattern's type is one type.
#[derive(Debug, Clone)]
pub(super) struct Local {
    tpe: Type,
    quantified: Vec<TypeVariable>,
}

/// What the typer's environment holds for a global: a type, and the context its
/// constraints wrote in front of it.
///
/// Both are read as quantified over every variable in the type, and
/// [`Types::by_name`] instantiates them together — the same variable by the same fresh
/// one in the context as in the type — so that a use of `min : Comparable a => a -> a ->
/// a` at `Int` is one use of `a`. Each constraint of the context is on one of the type's
/// variables, since an annotation's constraint has to be: `canonical::Error::
/// ConstraintVariableNotInType`.
#[derive(Debug, Clone)]
struct Scheme {
    /// The constraints, in the order written, each a class and the variable of `tpe`
    /// it is required of.
    context: Vec<Predicate>,
    tpe: Type,
}

impl Scheme {
    /// A scheme with no constraint.
    fn unconstrained(tpe: Type) -> Scheme {
        Scheme {
            context: Vec::new(),
            tpe,
        }
    }
}

/// Names for type variables, for the messages that write a type the way an annotation
/// did.
type VariableNames = HashMap<TypeVariable, String>;

impl Types {
    fn new() -> Types {
        let counter = 10;
        let env = HashMap::new();
        let globals = HashMap::new();

        Types {
            counter,
            env,
            globals,
            held: Vec::new(),
            holes: Vec::new(),
        }
    }

    /// Bring a `let` binding into scope at its annotation's type, quantified over the
    /// annotation's own variables, and hand back what it shadows, as
    /// [`add_binder`](Self::add_binder) does.
    fn add_annotated_binder(&mut self, name: &str, annotation: &LetAnnotation) -> Option<Local> {
        self.env.insert(
            name.to_string(),
            Local {
                tpe: annotation.tpe.clone(),
                quantified: annotation.own.clone(),
            },
        )
    }

    /// Record that the own variables of `annotation`, on the binding `name`, stay inside
    /// it. Called while the binders around the binding's value are the ones in scope.
    fn hold_in(&mut self, name: &str, annotation: &LetAnnotation) {
        if annotation.own.is_empty() {
            return;
        }

        let enclosing = self.shared_variables(&Substitution::empty(), &[name.to_string()]);
        self.held.push(Held {
            own: annotation.own.clone(),
            enclosing,
            span: annotation.span,
        });
    }

    /// Reject a `substitution` under which the type of something around a `let` binding
    /// has one of the variables of the binding's own.
    ///
    /// A variable that the type of a hole in a `let` group also holds is passed over: the
    /// name that did not resolve has its error already, and could have resolved to a
    /// binding that works at any type.
    fn check_let_variables(&self, substitution: &Substitution) -> Result<(), ErrorKind> {
        let of_holes: HashSet<TypeVariable> = self
            .holes
            .iter()
            .flat_map(|hole| free_variables_in_order(&substitution.apply_type(hole)))
            .collect();

        for held in &self.held {
            for variable in &held.enclosing {
                let solved = substitution.apply_type(&Type::Variable(variable.clone()));
                if let Some(escaped) = free_variables_in_order(&solved)
                    .into_iter()
                    .find(|variable| held.own.contains(variable) && !of_holes.contains(variable))
                {
                    return Err(ErrorKind::LetVariableEscapes {
                        variable: escaped.spelling(),
                        origin: Box::new(Origin::new(Reason::Annotation, held.span)),
                    });
                }
            }
        }

        Ok(())
    }

    /// Put the declarations of an outer scope in reach, as globals.
    fn extends_with(&mut self, global: HashMap<String, Scheme>) {
        self.globals.extend(global)
    }

    fn fresh_var(&mut self) -> Type {
        self.counter += 1;

        Type::Variable(TypeVariable::flexible(self.counter))
    }

    /// Bring `binding` into scope, and hand back the type of the binder of the same name
    /// it shadows, if there was one, for [`restore_binder`](Self::restore_binder).
    fn add_binder(&mut self, binding: TypeBinder) -> Option<Local> {
        self.env.insert(
            binding.name,
            Local {
                tpe: binding.tpe,
                quantified: Vec::new(),
            },
        )
    }

    /// Bind `name` again, to `tpe` generalised over `quantified`, replacing the binder
    /// [`add_binder`](Self::add_binder) gave it while its `let` group was inferred.
    fn generalise_binder(&mut self, name: &str, tpe: Type, quantified: Vec<TypeVariable>) {
        self.env.insert(name.to_string(), Local { tpe, quantified });
    }

    /// End the scope of the binder `name`, which [`add_binder`](Self::add_binder) added
    /// over `shadowed`: the enclosing scope's binder of that name is in reach again, or
    /// the name is bound no more when there was none.
    fn restore_binder(&mut self, name: &str, shadowed: Option<Local>) {
        match shadowed {
            Some(local) => {
                self.env.insert(name.to_string(), local);
            }
            None => {
                self.env.remove(name);
            }
        }
    }

    /// Every variable some binder in scope shares with its uses, read through
    /// `substitution`: the type of each binder but the names of `except`, with the
    /// variables it was generalised over left out. A `let` group is generalised over
    /// none of these, since a use elsewhere can still decide them.
    fn shared_variables(
        &self,
        substitution: &Substitution,
        except: &[String],
    ) -> HashSet<TypeVariable> {
        self.env
            .iter()
            .filter(|(name, _)| !except.contains(name))
            .flat_map(|(_, local)| {
                free_variables_in_order(&substitution.apply_type(&local.tpe))
                    .into_iter()
                    .filter(|variable| !local.quantified.contains(variable))
                    .collect::<Vec<_>>()
            })
            .collect()
    }

    /// The type of one use of `name` — a binder's own type, or a fresh instance of a
    /// global's — and the constraints of that use: the global's context, instantiated
    /// with the same fresh variables as its type. A binder has none.
    ///
    /// Each constraint is an obligation of the use, which `constraint::collect` turns
    /// into one and `discharge` answers once unification is done.
    fn by_name(&mut self, name: &String) -> Option<(Type, Vec<Predicate>)> {
        if let Some(local) = self.env.get(name) {
            if local.quantified.is_empty() {
                return Some((local.tpe.clone(), Vec::new()));
            }

            let Local { tpe, quantified } = local.clone();
            let fresh: HashMap<TypeVariable, Type> = quantified
                .into_iter()
                .map(|variable| (variable, self.fresh_var()))
                .collect();
            return Some((Types::instantiate_only(tpe, &fresh), Vec::new()));
        }

        let scheme = self.globals.get(name)?.clone();
        let mut fresh = HashMap::new();
        let tpe = self.instantiate(scheme.tpe, &mut fresh);
        let context = scheme
            .context
            .into_iter()
            .map(|predicate| Predicate {
                class: predicate.class,
                tpe: self.instantiate(predicate.tpe, &mut fresh),
            })
            .collect();

        Some((tpe, context))
    }

    /// `tpe` with each variable `fresh` names replaced by its fresh one, and every other
    /// variable kept: a `let` binding's use, which shares the variables it was not
    /// generalised over with the binding.
    fn instantiate_only(tpe: Type, fresh: &HashMap<TypeVariable, Type>) -> Type {
        fresh.iter().fold(tpe, |tpe, (variable, replacement)| {
            Substitution::substitute(tpe, variable, replacement)
        })
    }

    /// `tpe` with each of its variables replaced by a fresh one, the same variable by
    /// the same fresh one throughout.
    fn instantiate(&mut self, tpe: Type, fresh: &mut HashMap<TypeVariable, Type>) -> Type {
        match tpe {
            Type::Literal(_) | Type::Unit => tpe,
            Type::Variable(tvar) => {
                if let Some(replacement) = fresh.get(&tvar) {
                    return replacement.clone();
                }
                let replacement = self.fresh_var();
                fresh.insert(tvar, replacement.clone());
                replacement
            }
            Type::Fun {
                param_tpe,
                return_tpe,
            } => Type::Fun {
                param_tpe: Box::new(self.instantiate(*param_tpe, fresh)),
                return_tpe: Box::new(self.instantiate(*return_tpe, fresh)),
            },
            Type::Tuple(Tuple::Two(a, b)) => Type::Tuple(Tuple::two(
                self.instantiate(*a, fresh),
                self.instantiate(*b, fresh),
            )),
            Type::Tuple(Tuple::Three(a, b, c)) => Type::Tuple(Tuple::three(
                self.instantiate(*a, fresh),
                self.instantiate(*b, fresh),
                self.instantiate(*c, fresh),
            )),
            Type::Adt(name, args) => Type::Adt(
                name,
                args.into_iter()
                    .map(|arg| self.instantiate(arg, fresh))
                    .collect(),
            ),
            Type::Record(fields) => Type::Record(
                fields
                    .into_iter()
                    .map(|(label, tpe)| (label, self.instantiate(tpe, fresh)))
                    .collect(),
            ),
        }
    }
}

/// infer the type of the given term given known function defined in the outer scopes.
/// This is a translation of the algorithm demonstrated by
/// [Ionut Gan at I T.A.K.E Unconference 2015](https://www.youtube.com/watch?v=oPVTNxiMcSU)
pub fn infer(term: Term, global: HashMap<String, Type>) -> Result<Type, ErrorKind> {
    let global = global
        .into_iter()
        .map(|(name, tpe)| (name, Scheme::unconstrained(tpe)))
        .collect();

    infer_annotated(term, global, None, &classes::ClassTable::empty()).map(|(term, _)| term.tpe)
}

/// [`infer`], with the declaration's type annotation as constraints of its own
/// (`constraint::annotation_equations`), and
/// answering with the whole solved term rather than only its type.
///
/// The annotation is put *first*, before the constraints the body generates, and that
/// ordering is the point of the function. `unify` solves constraints in order, so the
/// annotated type is substituted into the body's constraints before any of them are
/// solved; when one of them then fails, its [`Origin::explanation`] names the annotation,
/// and the diagnostic can say `Int` was expected *because of the annotation* rather
/// than merely that the declaration as a whole does not check.
///
/// The annotation's variables are rigid when it arrives (see [`TypeVariable`]), so `unify`
/// raises [`ErrorKind::RigidVariable`] where the body needs one of them to be a type of its
/// own, and a given of the annotation's context can only answer an obligation on the very
/// variable it is on.
///
/// The term handed back is zonked — see [`Substitution::apply_term`] — so every node
/// carries the type inference solved for it and not the variable `annotate` gave it.
/// Beside it comes the context the annotation required of its variables, each on the
/// rigid variable it was given on.
///
/// # The order of the steps
///
/// Equations first, then field constraints, then obligations — a record pattern's entry
/// is read among the equations, where `FieldConstraint` says. A field constraint can
/// solve the variable an instance is looked up by, so an obligation is read only once
/// both have run. Whether reading an instance's context can in turn decide a field
/// constraint does not arise: an obligation only reads the solution and adds nothing to
/// it.
fn infer_annotated(
    term: Term,
    global: HashMap<String, Scheme>,
    annotation: Option<Annotation>,
    table: &classes::ClassTable,
) -> Result<(TypedTerm, Vec<Predicate>), ErrorKind> {
    let mut env = Types::new();
    env.extends_with(global);

    let typed_term = annotate::annotate(term, &mut env)?;
    debug!("typed term: {:#?}", typed_term);

    let mut constraints = Vec::new();
    let annotated = annotation.is_some();
    let mut given = Vec::new();
    let mut names = Vec::new();
    let mut member_variables = Vec::new();
    let mut written = Written::Annotation;

    if let Some(annotation) = annotation {
        given = annotation.context;
        names = annotation.names;
        member_variables = annotation.member_variables;
        written = annotation.written;

        constraints.extend(constraint::annotation_equations(
            &annotation.tpe,
            &typed_term,
            Cause {
                reason: annotation.reason,
                span: annotation.span,
                link: None,
                untyped: false,
            },
        ));
    }

    let constraint::Constraints {
        equations,
        fields,
        holes,
        obligations,
    } = constraint::collect(&typed_term);
    // A field constraint is placed among the declaration's own equations, and the
    // annotation's, put ahead of them, move each one along.
    let placed = constraints.len();
    let fields = fields
        .into_iter()
        .map(|field| FieldConstraint {
            read_at: field.read_at.map(|at| at + placed),
            ..field
        })
        .collect();
    constraints.extend(equations);
    debug!("Constraints: {:#?}", constraints);

    // Field constraints are read as `FieldConstraint` says: a record pattern's entry
    // among the equations, the rest once every equation is solved.
    let declaration = unifier::Declaration {
        holes: &holes,
        declared: &typed_term.tpe,
        annotated,
    };
    let substitution = unifier::solve(constraints, fields, &declaration)?;
    // Again, now that the field constraints have been read too.
    env.check_let_variables(&substitution)?;

    // Read last, against the final substitution: see the `classes` module.
    classes::discharge(
        table,
        obligations,
        &substitution,
        &classes::Declared {
            tpe: &typed_term.tpe,
            annotated,
            given: &given,
            names: &names,
            member_variables: &member_variables,
            written,
        },
    )?;

    let context = given
        .iter()
        .map(|(class, variable)| Predicate {
            class: class.clone(),
            tpe: Type::Variable(variable.clone()),
        })
        .collect();

    Ok((substitution.apply_term(typed_term), context))
}

// TODO Once we have changed the Term to the zelkova primitives, rewrite the tests
// to use actual source code instead of AST. It's a pain to write them but it's even
// more of a pain to read them :)
// TODO Also write some assertions on the type instead of just printing XD
// TODO Import remaining tests. Plus the one for the modules above.
#[cfg(test)]
mod tests {
    use super::*;

    /// An error is blamed on the declaration that holds it in any of the places it is
    /// written, and not on one whose places it stands between.
    ///
    /// Mutation-checked by making `DeclarationSpans::enclose` ask the first run alone: the
    /// error in the second place of the second declaration is blamed on the first.
    #[test]
    fn an_error_in_a_later_place_of_a_declaration_is_blamed_on_it() {
        use zelkova_syntax::position::BytePos;

        let at = |start, end| NodeSpan::new(BytePos(start), BytePos(end));
        let spans = [
            DeclarationSpans::gather(&[(0, at(0, 10)), (3, at(60, 70))], &[]),
            DeclarationSpans::gather(&[(1, at(20, 30)), (2, at(40, 50))], &[]),
            DeclarationSpans::gather(&[(4, at(80, 90)), (6, at(100, 110))], &[]),
        ];
        let blame = |span| {
            let name = "x".to_string();
            blamed(&spans, &ErrorKind::UnboundVariable { name, span })
        };

        assert_eq!(blame(at(62, 65)), 0);
        assert_eq!(blame(at(42, 45)), 1);
        assert_eq!(blame(at(102, 105)), 2);
    }

    /// `TypeLiteral::declaration` and `scalar_literal` are two hand-written tables;
    /// this is what ties them together: each literal's declaration reads back as that
    /// literal. A new `TypeLiteral` variant has to be added to the list.
    ///
    /// Mutation-checked: pointing one `declaration` row at another scalar turns it red.
    #[test]
    fn a_literals_declaration_reads_back_as_the_literal() {
        for literal in [
            TypeLiteral::Int,
            TypeLiteral::Float,
            TypeLiteral::Char,
            TypeLiteral::String,
        ] {
            assert_eq!(
                scalar_literal(&literal.declaration()),
                Some(literal.clone()),
                "{literal:?}"
            );
        }
    }

    // These terms are written by hand rather than translated from source, so they
    // have no position — `Term::bare`. What they pin is inference, which does not
    // read spans; the tests that pin what a *diagnostic* points at go through real
    // source, in `crates/zelkova-compiler/tests/typer.rs`.
    fn int(i: i64) -> Term {
        Term::bare(TermKind::Int(i))
    }
    fn var(n: &str) -> Term {
        Term::bare(TermKind::Identifier(Reference::local(n)))
    }
    fn fun(arg: &str, body: Term) -> Term {
        Term::bare(TermKind::Fun {
            param: arg.to_owned(),
            body: Box::new(body),
        })
    }
    fn if_(cond: Term, true_branch: Term, false_branch: Term) -> Term {
        Term::bare(TermKind::If {
            cond: Box::new(cond),
            true_branch: Box::new(true_branch),
            false_branch: Box::new(false_branch),
        })
    }
    fn apply(fun: Term, arg: Term) -> Term {
        Term::bare(TermKind::Apply {
            fun: Box::new(fun),
            arg: Box::new(arg),
            saturation: Saturation::Partial,
            form: canonical::ApplyForm::Call,
        })
    }
    fn let_(binding: &str, value: Term, body: Term) -> Term {
        Term::bare(TermKind::Let {
            groups: vec![vec![LetTerm {
                name: binding.to_owned(),
                annotation: None,
                value,
            }]],
            body: Box::new(body),
        })
    }

    #[derive(Default)]
    struct Signature {
        counter: u8, // max 255 letters
        known: HashMap<u32, String>,
    }

    impl Signature {
        // Helper function to reduce boilerplate
        fn of_type(tpe: Type) -> String {
            let mut sig: Signature = Default::default();
            sig.type_signature(tpe)
        }

        fn type_signature(&mut self, tpe: Type) -> String {
            match tpe {
                Type::Literal(TypeLiteral::Int) => "Int".to_owned(),
                Type::Literal(TypeLiteral::Char) => "Char".to_owned(),
                Type::Literal(TypeLiteral::Float) => "Float".to_owned(),
                Type::Literal(TypeLiteral::String) => "String".to_owned(),
                Type::Unit => "()".to_owned(),
                Type::Variable(TypeVariable { id, .. }) => {
                    if let Some(name) = self.known.get(&id) {
                        name.clone()
                    } else {
                        let name = self.counter_as_letter();
                        self.counter += 1;

                        self.known.insert(id, name.clone());

                        name
                    }
                }
                Type::Fun {
                    param_tpe,
                    return_tpe,
                } => {
                    let is_param_fun = matches!(param_tpe.as_ref(), Type::Fun { .. });
                    let param = self.type_signature(*param_tpe);
                    let retur = self.type_signature(*return_tpe);

                    if is_param_fun {
                        format!("({}) -> {}", param, retur)
                    } else {
                        format!("{} -> {}", param, retur)
                    }
                }
                Type::Tuple(Tuple::Two(a, b)) => {
                    format!("({}, {})", self.type_signature(*a), self.type_signature(*b))
                }
                Type::Tuple(Tuple::Three(a, b, c)) => {
                    format!(
                        "({}, {}, {})",
                        self.type_signature(*a),
                        self.type_signature(*b),
                        self.type_signature(*c)
                    )
                }
                Type::Adt(name, args) if args.is_empty() => name.unqualified_name().to_string(),
                Type::Adt(name, args) => {
                    let arg_strs: Vec<String> =
                        args.into_iter().map(|a| self.type_signature(a)).collect();
                    format!("{} {}", name.unqualified_name(), arg_strs.join(" "))
                }
                Type::Record(fields) => {
                    let fields: Vec<String> = fields
                        .into_iter()
                        .map(|(label, tpe)| {
                            format!("{} : {}", label.as_str(), self.type_signature(tpe))
                        })
                        .collect();
                    format!("{{ {} }}", fields.join(", "))
                }
            }
        }

        fn counter_as_letter(&self) -> String {
            let m = self.counter % 26;
            let d = self.counter / 26;

            let m_char = (97 + m) as char; // 97 is 'a'
            let d_char = (96 + d) as char; // -1 because we start at 1

            if d > 0 {
                format!("{}{}", d_char, m_char)
            } else {
                format!("{}", m_char)
            }
        }
    }

    #[test]
    fn infer_identity_function() {
        let global = HashMap::new();
        let term = fun("a", var("a"));
        let infered = infer(term, global).unwrap();

        assert_eq!(Signature::of_type(infered), "a -> a".to_owned());
    }

    #[test]
    fn infer_const_function() {
        let global = HashMap::new();
        let term = fun("a", fun("b", var("a")));
        let infered = infer(term, global).unwrap();

        assert_eq!(Signature::of_type(infered), "a -> b -> a".to_owned());
    }

    #[test]
    fn infer_compose_function() {
        let global = HashMap::new();
        // \f -> \g -> \x -> f ( g x )
        let term = fun(
            "f",
            fun("g", fun("x", apply(var("f"), apply(var("g"), var("x"))))),
        );
        let infered = infer(term, global).unwrap();

        assert_eq!(
            Signature::of_type(infered),
            "(a -> b) -> (c -> a) -> c -> b".to_owned()
        );
    }

    #[test]
    fn infer_pred_function() {
        let global = HashMap::new();
        let term = fun("pred", if_(apply(var("pred"), int(1)), int(2), int(3)));
        let infered = infer(term, global).unwrap();

        // Integer literals infer as `Int`
        assert_eq!(
            Signature::of_type(infered),
            "(Int -> Bool) -> Int".to_owned()
        );
    }

    #[test]
    fn infer_increment_function() {
        let mut global = HashMap::new();
        // "+" -> Type.FUN(Type.INT, Type.FUN(Type.INT, Type.INT)),
        global.insert(
            "+".to_owned(),
            Type::Fun {
                param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                return_tpe: Box::new(Type::Fun {
                    param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                    return_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                }),
            },
        );
        let term = let_(
            "inc",
            fun("a", apply(apply(var("+"), var("a")), int(1))),
            apply(var("inc"), int(42)),
        );
        let infered = infer(term, global).unwrap();

        assert_eq!(Signature::of_type(infered), "Int".to_owned());
    }

    #[test]
    fn infer_incdec_function() {
        let mut global = HashMap::new();
        global.insert(
            "+".to_owned(),
            Type::Fun {
                param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                return_tpe: Box::new(Type::Fun {
                    param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                    return_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                }),
            },
        );
        global.insert(
            "-".to_owned(),
            Type::Fun {
                param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                return_tpe: Box::new(Type::Fun {
                    param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                    return_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                }),
            },
        );
        let term = let_(
            "inc",
            fun("a", apply(apply(var("+"), var("a")), int(1))),
            let_(
                "dec",
                fun("a", apply(apply(var("-"), var("a")), int(1))),
                apply(var("dec"), apply(var("inc"), int(42))),
            ),
        );
        let infered = infer(term, global).unwrap();

        assert_eq!(Signature::of_type(infered), "Int".to_owned());
    }

    #[test]
    fn infer_cannot_possible() {
        let mut global = HashMap::new();
        global.insert(
            "+".to_owned(),
            Type::Fun {
                param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                return_tpe: Box::new(Type::Fun {
                    param_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                    return_tpe: Box::new(Type::Literal(TypeLiteral::Int)),
                }),
            },
        );
        global.insert("True".to_owned(), bool_type());
        let term = apply(apply(var("+"), var("True")), int(1));
        assert!(infer(term, global).is_err());
    }

    // --- A constructor pattern finds only this module's own unions ------------

    /// The qualified name of `name` as declared by `module` of the package `main`.
    fn qual(module: &str, name: &str) -> QualName {
        QualName::in_module(crate::PackageName::new("main").unwrap(), module, name)
    }

    /// `Main`'s own unions, as `translate_pattern` receives them: one nullary
    /// `Main.Size`.
    fn main_size() -> (QualName, canonical::UnionType) {
        (
            qual("Main", "Size"),
            canonical::UnionType {
                span: NodeSpan::none(),
                variables: vec![],
                variants: vec![canonical::TypeConstructor {
                    name: "Big".into(),
                    type_parameters: vec![],
                    tpe: qual("Main", "Size"),
                }],
            },
        )
    }

    /// A nullary constructor pattern for `name`, building the union `tpe`.
    fn constructor_pattern(name: &str, tpe: QualName) -> canonical::Pattern {
        canonical::Pattern {
            span: NodeSpan::none(),
            kind: canonical::PatternKind::Constructor {
                ctor: canonical::TypeConstructor {
                    name: name.into(),
                    type_parameters: vec![],
                    tpe,
                },
                args: vec![],
            },
        }
    }

    /// The four things `canonical::ExpressionKind` calls a name stay four things in the
    /// IR.
    ///
    /// They used to be one: every one of them became `TermKind::Identifier(String)`, and
    /// the string is bare for a local and qualified for the other three, so nothing
    /// downstream could tell a parameter from an import from a constructor
    /// ([`DEC-18` decision
    /// 1](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#1--the-backend-reads-a-typed-ir-and-the-typer-is-what-produces-it)).
    ///
    /// Written against hand-built canonical expressions rather than against source, so
    /// that all four are read off one translation with no other module needing to be
    /// checked first.
    ///
    /// Mutation-checked by giving the `VarForeign` and `VarTopLevel` arms of
    /// `canonical_expr_to_term` the same `ReferenceKind`, which is the collapse this
    /// pins: the two assertions naming them then read the same value.
    #[test]
    fn the_four_kinds_of_name_stay_apart() {
        let (union_name, union) = main_size();
        let mut translation = Translation::of_types(HashMap::from([(union_name.clone(), &union)]));
        let lib = crate::PackageName::new("lib").unwrap();
        let lib_size = QualName::in_module(lib.clone(), "Lib", "size");
        translation.foreign_arities.insert(lib_size.clone(), 2);

        let reference = |kind: canonical::ExpressionKind| {
            let mut counter = 0;
            let expression = canonical::Expression::bare(kind);

            match canonical_expr_to_term(&expression, &translation, &HashMap::new(), &mut counter) {
                Ok(Term {
                    kind: TermKind::Identifier(reference),
                    ..
                }) => reference,
                other => panic!("expected a name, got {:?}", other),
            }
        };

        assert_eq!(
            reference(canonical::ExpressionKind::VarLocal("size".into())).kind,
            ReferenceKind::Local
        );
        assert_eq!(
            reference(canonical::ExpressionKind::VarTopLevel(qual("Main", "size"))).kind,
            ReferenceKind::TopLevel(qual("Main", "size"))
        );
        assert_eq!(
            reference(canonical::ExpressionKind::VarForeign(
                lib_size.clone(),
                lib.clone(),
                canonical::Type::Variable("a".into())
            ))
            .kind,
            ReferenceKind::Foreign(lib_size, lib, 2)
        );
        assert_eq!(
            reference(canonical::ExpressionKind::VarConstructor(
                qual("Main", "Big"),
                canonical::Type::Type(union_name.clone(), vec![])
            ))
            .kind,
            ReferenceKind::Constructor(Constructor {
                union: union_name,
                name: "Big".into(),
                index: 0,
                arity: 0,
            })
        );
    }

    /// A `VarForeign` no interface in the translation publishes has no term, rather than
    /// a term with an arity of 0: the translation answers [`Missing::Value`].
    ///
    /// The miss is what `canonical_expr_to_term`'s `ok_or_else` on `foreign_arity`
    /// produces; `type_check` reports it for the declaration holding it. A 0 would read as
    /// a real arity, which no call is ever saturated at but which an emitter could still
    /// act on.
    ///
    /// Mutation-checked by replacing that `ok_or_else` with `.unwrap_or(0)`, the fallback it
    /// replaced: the call returns a term and the assertion goes red.
    #[test]
    fn a_foreign_name_no_interface_publishes_has_no_term() {
        let translation = Translation::of_types(HashMap::new());
        let lib = crate::PackageName::new("lib").unwrap();
        let mut counter = 0;

        let size = QualName::in_module(lib.clone(), "Lib", "size");
        let expression = canonical::Expression::bare(canonical::ExpressionKind::VarForeign(
            size.clone(),
            lib,
            canonical::Type::Variable("a".into()),
        ));

        match canonical_expr_to_term(&expression, &translation, &HashMap::new(), &mut counter) {
            Err(ErrorKind::NotInReach {
                missing: Missing::Value(name),
                ..
            }) => assert_eq!(name, size),
            other => panic!("expected the value to be missing, got {:?}", other),
        }
    }

    /// The note on a [`ErrorKind::NotInReach`] does not say a kernel reference was "checked
    /// against fewer declarations than it was resolved against": the typer reads no kernel
    /// name, so there was no declaration to be short of.
    ///
    /// Mutation-checked by deleting the `Missing::KernelReference` arm of `notes`: the
    /// kernel assertion goes red, and the one for a value stays green.
    #[test]
    fn the_note_on_a_missing_declaration_fits_the_kernel_reference() {
        let error = |missing| Error {
            kind: ErrorKind::NotInReach {
                missing,
                span: NodeSpan::none(),
            },
            span: NodeSpan::none(),
            declaration: Name::new("main".to_string()),
            within: Within::Value,
            spellings: Spellings::default(),
        };
        let notes = |missing| error(missing).notes().join("\n");

        let kernel = notes(Missing::KernelReference(qual("Kernel", "add")));
        assert!(kernel.contains("builds a kernel reference"), "{}", kernel);
        assert!(!kernel.contains("fewer declarations"), "{}", kernel);

        let value = notes(Missing::Value(qual("Lib", "size")));
        assert!(value.contains("fewer declarations"), "{}", value);
    }

    /// The four ways a reference or a pattern names something the translation was handed no
    /// declaration of each come back as the [`Missing`] that says which, with the span of the
    /// construct that named it.
    ///
    /// Written against hand-built canonical nodes, since canonicalization resolves every
    /// name against what the translation reads and no source reaches any of them.
    ///
    /// Mutation-checked by giving each arm a skip again (`return Ok(...)` of a term that
    /// stands for nothing, or `Anything` for the pattern): the arm's assertion goes red, and
    /// only that one.
    #[test]
    fn a_name_the_translation_was_not_given_is_missing() {
        let (name, union) = main_size();
        let translation = Translation::of_types(HashMap::from([(name, &union)]));
        let mut counter = 0;
        let span = NodeSpan::none();

        let missing = |result: Result<_, ErrorKind>| match result {
            Err(ErrorKind::NotInReach { missing, .. }) => missing,
            other => panic!("expected a missing declaration, got {:?}", other),
        };
        let expression = |kind| {
            canonical_expr_to_term(
                &canonical::Expression::bare(kind),
                &translation,
                &HashMap::new(),
                &mut 0,
            )
            .map(|_| ())
        };

        // A kernel reference, which nothing builds.
        assert_eq!(
            missing(expression(canonical::ExpressionKind::VarKernel(qual(
                "Kernel", "add"
            )))),
            Missing::KernelReference(qual("Kernel", "add"))
        );

        // A constructor no union in reach has a case of.
        assert_eq!(
            missing(expression(canonical::ExpressionKind::VarConstructor(
                qual("Main", "Small"),
                canonical::Type::Type(qual("Main", "Size"), vec![])
            ))),
            Missing::Constructor(qual("Main", "Small"))
        );

        // A pattern naming a case its union does not declare.
        assert_eq!(
            missing(
                translate_pattern(
                    &constructor_pattern("Small", qual("Main", "Size")),
                    &translation,
                    &mut counter
                )
                .map(|_| ())
            ),
            Missing::Constructor(qual("Main", "Small"))
        );

        // `Basics.Bool` declares `True` and `False`, and a pattern naming another is tested
        // by value like those two, so it has no case to be tested as.
        assert_eq!(
            missing(
                translate_pattern(
                    &constructor_pattern("Maybe", scalars::BOOL.qual_name()),
                    &translation,
                    &mut counter
                )
                .map(|_| ())
            ),
            Missing::Constructor(scalars::BOOL.qual_name().sibling(&"Maybe".into()))
        );

        // A sub-pattern fails the pattern it is in.
        let nested = canonical::Pattern {
            span,
            kind: canonical::PatternKind::Constructor {
                ctor: canonical::TypeConstructor {
                    name: "Big".into(),
                    type_parameters: vec![canonical::Type::Unit],
                    tpe: qual("Main", "Size"),
                },
                args: vec![constructor_pattern("S", qual("A", "Size"))],
            },
        };
        assert_eq!(
            missing(translate_pattern(&nested, &translation, &mut counter).map(|_| ())),
            Missing::Union(qual("A", "Size"))
        );
    }

    /// `A.S` builds `A.Size`, and a `Main` that happens to declare its own `Size`
    /// is not where that union is found.
    ///
    /// `BUG-35`: the lookup narrowed the constructor's type to its unqualified half,
    /// so `A.S` found `Main.Size` and the pattern was translated at the local type.
    /// With no `A` in the translation, the lookup finds nothing at all.
    ///
    /// Mutation-checked by restoring the narrowed lookup
    /// (`unions` keyed by `Name`, `get(&ctor.tpe.unqualified_name())`): the
    /// pattern is then translated and the assertion goes red.
    #[test]
    fn an_imported_constructor_does_not_find_a_local_type_of_the_same_name() {
        let (name, union) = main_size();
        let translation = Translation::of_types(HashMap::from([(name, &union)]));
        let mut counter = 0;

        let pattern = constructor_pattern("S", qual("A", "Size"));

        match translate_pattern(&pattern, &translation, &mut counter) {
            Err(ErrorKind::NotInReach {
                missing: Missing::Union(name),
                ..
            }) => assert_eq!(name, qual("A", "Size")),
            other => panic!("`A.S` is not a constructor of `Main.Size`, got {:?}", other),
        }
    }

    /// The other half: `Main`'s own constructor still finds `Main`'s own union, so
    /// the test above is not passing because the lookup stopped finding anything.
    #[test]
    fn a_local_constructor_finds_its_own_type() {
        let (name, union) = main_size();
        let translation = Translation::of_types(HashMap::from([(name, &union)]));
        let mut counter = 0;

        let pattern = constructor_pattern("Big", qual("Main", "Size"));

        let translated = translate_pattern(&pattern, &translation, &mut counter)
            .expect("`Main.Big` is a constructor of `Main.Size`");

        match translated.kind {
            TermPatternKind::Constructor { ctor, .. } => {
                assert_eq!(ctor.union, qual("Main", "Size"));
            }
            other => panic!("expected a constructor pattern, got {:?}", other),
        }
    }

    // --- Display for Type ---------------------------------------------------

    fn int_t() -> Type {
        Type::Literal(TypeLiteral::Int)
    }
    fn bool_t() -> Type {
        bool_type()
    }
    fn char_t() -> Type {
        Type::Literal(TypeLiteral::Char)
    }
    fn fun_t(param: Type, ret: Type) -> Type {
        Type::Fun {
            param_tpe: Box::new(param),
            return_tpe: Box::new(ret),
        }
    }
    /// A union declared in a module called `Widget`, which is never what `Display`
    /// writes — the point of the tests below is that it writes the bare `name`.
    fn adt(name: &str, args: Vec<Type>) -> Type {
        Type::Adt(qual("Widget", name), args)
    }

    /// `Display for Type` is the text diagnostics quote back to the user, so its two
    /// parenthesisation rules and its inference-variable spelling are user-visible
    /// output. Nothing else pins them: the pipeline test that renders a type mismatch
    /// only ever reaches the `Literal` arms. Dropping a parenthesis here would print
    /// `Maybe Maybe Int`, which reads as a different type, with the suite still green.
    #[test]
    fn display_writes_types_the_way_the_source_spells_them() {
        let cases: Vec<(Type, &str)> = vec![
            // A function in *parameter* position is parenthesised, because `->` is
            // right-associative: `(a -> b) -> c` and `a -> b -> c` are different types.
            (
                fun_t(fun_t(int_t(), bool_t()), int_t()),
                "(Int -> Bool) -> Int",
            ),
            // In *return* position it is not, for the same reason: the chain already
            // re-reads as itself.
            (
                fun_t(int_t(), fun_t(bool_t(), char_t())),
                "Int -> Bool -> Char",
            ),
            // An applied `Adt` nested inside another needs parens to survive a re-read.
            (
                adt("Maybe", vec![adt("Maybe", vec![int_t()])]),
                "Maybe (Maybe Int)",
            ),
            // So does a function used as an `Adt` argument.
            (
                adt("Maybe", vec![fun_t(int_t(), bool_t())]),
                "Maybe (Int -> Bool)",
            ),
            // A *nullary* `Adt` argument does not: there is nothing to mis-group.
            (adt("List", vec![adt("Never", vec![])]), "List Never"),
            // And an applied `Adt` in parameter position does not either — application
            // binds tighter than `->`.
            (
                fun_t(adt("Maybe", vec![int_t()]), bool_t()),
                "Maybe Int -> Bool",
            ),
            (Type::Tuple(Tuple::two(int_t(), bool_t())), "( Int, Bool )"),
            (
                Type::Tuple(Tuple::three(int_t(), bool_t(), char_t())),
                "( Int, Bool, Char )",
            ),
            // Inference variables have no source syntax; Elm spells them `t{n}`.
            (Type::Variable(TypeVariable::flexible(7)), "t7"),
        ];

        for (tpe, expected) in cases {
            assert_eq!(format!("{}", tpe), expected, "rendering {:?}", tpe);
        }
    }

    /// The spellings of a package that imports the module of each of `names` under its
    /// own name.
    fn spellings_for(names: &[QualName]) -> Spellings {
        Spellings(
            names
                .iter()
                .map(|name| {
                    let module = name.module_name();
                    (
                        ModuleName::new(name.package().clone(), module.clone()),
                        module,
                    )
                })
                .collect(),
        )
    }

    /// `ErrorKind::CircularType` names one type, but the solution a variable would
    /// have had to contain itself in is built out of everything it was unified
    /// against — so one type is enough to hold two same-named declarations.
    ///
    /// Written by hand to name two declarations alike, from two modules; a circular type a
    /// source raises is `tests/typer.rs`'s to check.
    ///
    /// Mutation-checked by quoting `tpe` through `Display` unconditionally, the way
    /// the arm was first written, which reports *contain itself in `Box Size Size`*.
    #[test]
    fn a_circular_type_naming_two_modules_alike_qualifies_both() {
        let tpe = Type::Adt(
            qual("Lib", "Box"),
            vec![
                Type::Adt(qual("A", "Size"), vec![]),
                Type::Adt(qual("B", "Size"), vec![]),
            ],
        );

        let kind = ErrorKind::CircularType {
            tpe: Box::new(tpe),
            origin: Box::new(Origin::new(Reason::Annotation, NodeSpan::none())),
        };

        let spellings = spellings_for(&[qual("Lib", "Box"), qual("A", "Size"), qual("B", "Size")]);

        assert_eq!(
            kind.message(&spellings),
            "circular type: a type variable would have to contain itself in \
             `Lib.Box A.Size B.Size`"
        );
    }

    /// A sentence that has to qualify one scalar qualifies all of them, as it does a
    /// union: the `Float` beside each `Int` collides with nothing and is still written
    /// by its module, or it would read as a type with none.
    ///
    /// Written by hand because a unification failure is reported at the leaf where the
    /// two types first differ, so no source today puts a colliding scalar and a
    /// bystander in one message.
    ///
    /// Mutation-checked by writing a scalar bare in `Type::write` whatever the
    /// `AdtNames` it is given: `Float` comes back unqualified.
    #[test]
    fn a_scalar_beside_a_colliding_one_is_qualified_too() {
        let function = |int: Type| Type::Fun {
            param_tpe: Box::new(int),
            return_tpe: Box::new(Type::Literal(TypeLiteral::Float)),
        };

        let kind = ErrorKind::UnificationFailed {
            left: Box::new(function(Type::Adt(qual("Test", "Int"), vec![]))),
            right: Box::new(function(Type::Literal(TypeLiteral::Int))),
            origin: Box::new(Origin::new(Reason::Annotation, NodeSpan::none())),
        };

        let spellings = spellings_for(&[qual("Test", "Int")]);

        assert_eq!(
            kind.message(&spellings),
            "cannot match `Test.Int -> Basics.Float` with `Basics.Int -> Basics.Float`"
        );
    }

    /// Two different scalars never share a bare name, so a message naming both is
    /// not a collision and each is written the way the source spells it.
    ///
    /// Mutation-checked by making `AdtNames::collide` answer `true` whenever a scalar
    /// is named: this goes red with `Basics.Int` and `Basics.Float`.
    #[test]
    fn two_different_scalars_stay_unqualified() {
        let kind = ErrorKind::UnificationFailed {
            left: Box::new(Type::Literal(TypeLiteral::Int)),
            right: Box::new(Type::Literal(TypeLiteral::Float)),
            origin: Box::new(Origin::new(Reason::Annotation, NodeSpan::none())),
        };

        assert_eq!(
            kind.message(&Spellings::default()),
            "cannot match `Int` with `Float`"
        );
    }

    /// The counterpart: one declaration per spelling, so the type is quoted the way
    /// the source writes it.
    #[test]
    fn a_circular_type_with_no_collision_stays_unqualified() {
        let kind = ErrorKind::CircularType {
            tpe: Box::new(adt("Box", vec![adt("Size", vec![])])),
            origin: Box::new(Origin::new(Reason::Annotation, NodeSpan::none())),
        };

        assert_eq!(
            kind.message(&Spellings::default()),
            "circular type: a type variable would have to contain itself in `Box Size`"
        );
    }
}
