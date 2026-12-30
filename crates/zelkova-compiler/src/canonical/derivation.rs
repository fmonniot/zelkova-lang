//! Derivation: what a class says about how it is derived, and what a `derived` instance is
//! made of.
//!
//! [Type classes](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#an-instance-may-be-derived) is the
//! rule, and this module is its three halves, each run during canonicalization.
//!
//! # A derivation is checked where it is written
//!
//! [`class_derivations`] holds each `derived member` of a class body to what the chapter
//! asks of it: it names a member, once; the member's signature is `a -> a -> R` or
//! `a -> R` with `R` free of the class variable; its bindings are exactly the two or three
//! that signature calls for; and the derivations cover every member or none. What passes
//! is kept on the [`ClassSignature`], so an importing module reads it from the interface.
//!
//! # What a derived instance requires
//!
//! [`derive_all`] takes every `derived` instance of a module together. Each is read for
//! the shape its head gives a walk — a union's constructors, a tuple, `()` — and for what
//! every argument of every variant needs, which is an instance of the derived class at the
//! argument's type. An argument that is a variable of the head is a constraint on the
//! instance: that is the context, inferred. An argument of a concrete type needs an
//! instance in scope, and one that is an application needs the instance of its head and
//! whatever that instance's context asks of the arguments, down to the variables. One that
//! is a record needs what each of its fields needs, a record having no instance of its own.
//!
//! An instance that writes a context has that context and no other. What its arguments
//! need is still read, and each constraint of it has to be one the written context
//! provides, itself or through a class it is a superclass of ([`provides`]); one that is
//! not is [`Error::DerivedInstanceContextTooNarrow`].
//!
//! A recursive type asks for its own instance, and a group of types may ask for each
//! other's, so the instances being derived count as in scope with the contexts being
//! inferred, and the contexts are computed together as a fixed point: each starts empty
//! and grows by what the others' contexts ask, until nothing grows. A written context is
//! where its instance starts and stays. A context holds pairs of a class and one of the
//! head's variables, and the classes that can appear in one are not only the derived one:
//! a written or imported instance's context names whatever its parameters need, and that
//! is followed too. The set of such pairs is finite, the classes in scope times the
//! head's variables, so it stops. What the instance ends with is read off once more from
//! scratch, which is what makes its order the order the type's arguments are written in
//! and not the order the iteration happened to find them.
//!
//! # A derived instance is given its members
//!
//! The walk is written out as canonical code ([`Generated`]) and the instance carries it
//! as bindings, where a written instance's would be. From there the typer checks them
//! against the member's signature with the inferred context given, and nothing after
//! canonicalization knows the instance was derived.
//!
//! The class's bindings are *placed*, not called
//! ([*The bindings are inlined*](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#the-bindings-are-inlined-not-called)).
//! `combine`'s first parameter is bound once, by a `case` of one branch whose scrutinee is
//! the answer for one part, and its second is replaced by the rest of the walk, so that
//! the rest is evaluated where the body reaches it and nowhere else
//! ([`DEC-24` decision 8](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-24.md#8--combines-first-parameter-is-a-value-and-its-second-is-the-rest-of-the-walk)).
//! Where the body names its second parameter more than once, what stands at each mention is a
//! call of a function whose body is the rest ([*What the code costs*](#what-the-code-costs)).
//! `matched`, `differed` and `atConstructor` are placed the same way, their parameters
//! bound to the values the walk hands them.
//!
//! Three things make that safe.
//!
//! - **Capture.** The rest of the walk mentions the names the definition gave the
//!   arguments, and a class author's binding may bind any name a source file can spell.
//!   The names the definition gives are `$left`, `$right`, `$value`, `$a1`, `$b1`, and so
//!   on, and every name a placed body binds is replaced by one of its own, `$3$x`: a `$`, a
//!   serial and the name the class wrote. No source file can write a `$`, so no binding of
//!   a class can bind one of these. What that makes true is that no generated binder is ever
//!   in the scope of another binding of the same name, however many copies of a body nest in
//!   each other. A name is still bound in more than one place: each alternative of a walk
//!   binds `$a1`, `$b1` and so on in its own branch, and the last part of the walk is copied at
//!   every mention of `combine`'s second parameter, carrying the names it binds with it. Those
//!   are sibling scopes, in which nothing is captured. The JavaScript emitter leaves a name
//!   that is not a reserved word as it is, so each is an identifier there, and none is a name
//!   the emitter makes for itself: those are a `$` and a word (`$curry`), a `$` and digits,
//!   and names with a package, `companion` or `is` as their first segment, where the first
//!   segment of these is a serial.
//! - **`Position` values.** A constructor's place in its declaration is a value of
//!   `Basics.Position`, whose one constructor is exposed to no module. The definition
//!   names it by [`scalars::POSITION`], the way the compiler names a scalar, and never
//!   through scope.
//! - **Spans.** A class's bindings were written in the class's file and the instance is in
//!   another's, so a span carried over would point at unrelated text. Every node of a
//!   generated definition, the placed bodies included, is given the span of the word
//!   `derived`, which is where an error in one is blamed.
//!
//! A placed body may name what the class's module does not expose. That module's
//! interface carries, apart from what it exposes, the signature of each such value an
//! exposed class's derivations name
//! ([`Interface::derivation_values`](crate::Interface::derivation_values)), each such class
//! whose member they name
//! ([`Interface::derivation_classes`](crate::Interface::derivation_classes)) and the unions
//! it keeps to itself
//! ([`Interface::opaque_declarations`](crate::Interface::opaque_declarations)). It may also
//! name what the class's module imports, from a module the deriving one cannot import, so
//! the interface carries each of those declarations too,
//! with the classes that the named members and the contexts of the named values bring
//! ([`Interface::derivation_imports`](crate::Interface::derivation_imports)). The typer
//! checks the placed body against them all, and name resolution reads none of them.
//!
//! A placed reference to a declaration of the class's module keeps the [`ExpressionKind::VarTopLevel`]
//! it was canonicalized as there, whichever module it is placed in. [`crate::typer`]'s
//! translation is what makes it an import in another module, when the class's interface
//! publishes the declaration.
//!
//! # An answer that is a function
//!
//! `R` may be a function type: a member at `hashWith : a -> Int -> Int` has `R = Int ->
//! Int`, and its derivation may write `atConstructor p n = n`, a parameter for each arrow of
//! `R` beyond the walk's own. The generated member takes one more parameter for each arrow
//! (`$p1`, `$p2`, …), after the values it walks, and where the walk ends in an answer — the
//! outermost `combine`, `matched`, `differed` or `atConstructor` — that answer is placed
//! with them as the arguments past the walk's, so a binding's extra parameters are bound
//! to them as its own are to what the walk supplies.
//!
//! Every other answer is an `R` that something else consumes: the answer `combine` is handed
//! as its first argument, and the rest of the walk it is handed as its second. Where one of
//! those is a binding written with parameters the walk does not supply, it is a function, and is
//! written as a `let` of one function and that function's name
//! ([`Generated::lambda`]). A binding written without them, or with the walk's alone, is
//! placed as it always was, and a class whose `R` is not a function generates what it did.
//!
//! # What the code costs
//!
//! A constructor's arguments add code in proportion to their number, however often `combine`
//! names its second parameter, and three rules make that so ([`Generated::place_combine`]).
//!
//! - **Named once, the rest is written where it is named.** There is one copy.
//! - **Named more than once, the rest is a function.** A copy at each of `k` mentions would hold
//!   `k` copies of what follows it in turn, `k^n` for `n` arguments. The rest is written once
//!   instead, in a `let` ahead of the walk, `let $3$rest _ = … in …`, and each mention is
//!   `$3$rest ()`. A call is evaluated where the body reaches it, as a copy would be, and a path
//!   that reaches two mentions evaluates the rest twice, as it would two copies.
//! - **The last part is always written where it is named.** It is `matched`, or the last
//!   argument's own answer, and holds no `combine`, so its copies hold no others.
//!
//! The functions are bound one around the other and not each inside the one before, since
//! [`crate::typer`] solves a `let`'s bindings on their own and again with what encloses them.
//!
//! **A self tail call survives this.** A walk over one value that ends in the last argument's
//! own answer calls the member in tail position when that argument is of the type being derived,
//! which a function around the call would hide. [`crate::ir`]'s `tail` module reads through a
//! function that takes nothing, so the member is a loop there as it is with one mention.

use super::classes::mentions;
use super::environment::{Environment, RootEnvironment};
use super::{
    ApplyForm, Broken, CaseBranch, Class, ClassSignature, Constraint, DeclarationSite, Derivation,
    DerivationBindings, DerivationRole, Error, Expression, ExpressionKind, Field, HeadName,
    InstanceHead, LetBinding, Member, Pattern, PatternField, PatternKind, Type, TypeConstructor,
    UnionType, Value, ValueSignature, binding_value, collect_top_level_refs,
};
use crate::name::{Name, QualName};
use crate::{Interface, ModuleName, scalars};
use std::cell::Cell;
use std::collections::{HashMap, HashSet};
use std::convert::TryFrom;
use zelkova_syntax::parser;
use zelkova_syntax::position::NodeSpan;
use zelkova_syntax::tuple::Tuple;

// ── What a derivation names ──────────────────────────────────────────────────

/// Every name of the class's module that a derivation of `class` refers to, with where it
/// does: a value, or a member of a class that module declares. A name may appear more than
/// once. The order is the derivations', then `matched`, `differed` or `atConstructor`, then
/// `combine`.
pub(super) fn named_values(class: &ClassSignature) -> Vec<(Name, NodeSpan)> {
    let mut named = Vec::new();
    for derivation in &class.derivations {
        let bindings = match &derivation.bindings {
            DerivationBindings::Pair {
                matched,
                differed,
                combine,
            } => vec![matched, differed, combine],
            DerivationBindings::Single {
                at_constructor,
                combine,
            } => vec![at_constructor, combine],
        };
        for binding in bindings {
            collect_top_level_refs(value_parts(binding).1, &mut named);
        }
    }
    named
}

// ── What a derivation names of other modules ─────────────────────────────────

/// The declarations of modules other than the class's own that derivations name, each by
/// its declaration's name, and the classes those bring with them. A module that derives the
/// class may be unable to import the module declaring one, so the class module's
/// [`Interface`] carries them ([`Interface::derivation_imports`]) for the phases after
/// canonicalization. Nothing here is put in scope.
#[derive(Debug, Clone, Default)]
pub struct DerivationImports {
    /// The signature of each value named, an operator's function included.
    pub values: HashMap<QualName, ValueSignature>,
    /// Each class whose member is named, each class in the context of a value named, and
    /// every superclass of those, transitively. The class module's own classes are among
    /// them when a derivation reaches them this way.
    pub classes: HashMap<QualName, ClassSignature>,
    /// Each class reached the same way that no interface gives a signature for, and that
    /// its declaring module's lists as derivable: an unexposed class in the context of an
    /// exposed value.
    pub derivable: HashSet<QualName>,
    /// The whole declaration of each union a constructor is named of, in an expression
    /// or a pattern.
    pub unions: HashMap<QualName, UnionType>,
}

impl DerivationImports {
    /// Add every declaration of `other`.
    pub(super) fn extend(&mut self, other: &DerivationImports) {
        let DerivationImports {
            values,
            classes,
            derivable,
            unions,
        } = other;
        self.derivable.extend(derivable.iter().cloned());
        self.values
            .extend(values.iter().map(|(k, v)| (k.clone(), v.clone())));
        self.classes
            .extend(classes.iter().map(|(k, v)| (k.clone(), v.clone())));
        self.unions
            .extend(unions.iter().map(|(k, v)| (k.clone(), v.clone())));
    }
}

/// Each class `seeds` names, and every superclass of one, transitively, with the signature
/// `signature_of` has for it. A class it has none for is left out: its declaration did not
/// canonicalize, or nothing in reach publishes it.
pub(super) fn superclass_closure<'a>(
    seeds: impl IntoIterator<Item = &'a QualName>,
    signature_of: impl Fn(&QualName) -> Option<&'a ClassSignature>,
) -> HashMap<QualName, ClassSignature> {
    let mut closure = HashMap::new();
    let mut pending: Vec<&QualName> = seeds.into_iter().collect();
    while let Some(name) = pending.pop() {
        if closure.contains_key(name) {
            continue;
        }
        if let Some(signature) = signature_of(name) {
            pending.extend(signature.superclasses.iter().map(|above| &above.class));
            closure.insert(name.clone(), signature.clone());
        }
    }
    closure
}

/// The declarations of the module being canonicalized, and of what it can import, that
/// [`imported_declarations`] reads.
pub(super) struct Readable<'a> {
    pub(super) module: &'a ModuleName,
    pub(super) classes: &'a HashMap<Name, Class>,
    pub(super) values: &'a HashMap<Name, Value>,
    pub(super) broken: &'a [Broken],
    pub(super) interfaces: &'a HashMap<Name, Interface>,
}

impl<'a> Readable<'a> {
    /// The interface of the module declaring `name`, when that is not this module.
    fn declaring(&self, name: &QualName) -> Option<&'a Interface> {
        let declaring = ModuleName::new(name.package().clone(), name.module_name());
        if declaring == *self.module {
            return None;
        }
        self.interfaces
            .values()
            .find(|interface| interface.module_name == declaring)
    }

    /// What the class `name` declares: this module's own, or one an interface carries.
    fn class(&self, name: &QualName) -> Option<&'a ClassSignature> {
        let unqualified = name.unqualified_name();
        if ModuleName::new(name.package().clone(), name.module_name()) == *self.module {
            return self.classes.get(&unqualified).map(|class| &class.signature);
        }
        self.declaring(name)
            .and_then(|interface| {
                interface
                    .classes
                    .get(&unqualified)
                    .or_else(|| interface.derivation_classes.get(&unqualified))
            })
            .or_else(|| {
                self.interfaces.values().find_map(|interface| {
                    interface
                        .superclasses
                        .get(name)
                        .or_else(|| interface.derivation_imports.classes.get(name))
                })
            })
    }

    /// The context of this module's own value `name`.
    fn own_context(&self, name: &Name) -> &'a [Constraint] {
        match self.values.get(name) {
            Some(Value::TypedValue { context, .. }) => context,
            Some(Value::Value { .. }) => &[],
            None => self
                .broken
                .iter()
                .find(|broken| &broken.name == name)
                .map_or(&[], |broken| &broken.context),
        }
    }
}

/// What the derivations of `class` name of other modules, and the classes a module checking
/// them has to know: see [`DerivationImports`]. `readable` is the module that declares
/// `class`, with the interfaces it was canonicalized against.
pub(super) fn imported_declarations(
    class: &ClassSignature,
    readable: &Readable,
) -> DerivationImports {
    let mut references = References::default();
    for derivation in &class.derivations {
        for (_, value) in derivation.bindings.roles() {
            references.value(value);
        }
    }

    let mut imports = DerivationImports::default();
    let mut seeds: Vec<QualName> = Vec::new();
    for name in references.values {
        let Some(interface) = readable.declaring(&name) else {
            continue;
        };
        let unqualified = name.unqualified_name();
        if let Some(signature) = interface
            .values
            .get(&unqualified)
            .or_else(|| interface.infix_functions.get(&unqualified))
        {
            seeds.extend(signature.context.iter().map(|on| on.class.clone()));
            imports.values.insert(name, signature.clone());
        } else if let Some(class) = interface.classes.iter().find_map(|(class, signature)| {
            signature
                .members
                .iter()
                .any(|member| member.name == unqualified)
                .then(|| name.sibling(class))
        }) {
            seeds.push(class);
        }
    }
    // A value or class member of this module is published by its own interface, but the
    // classes it asks of its caller may be another module's.
    for name in references.own {
        let unqualified = name.unqualified_name();
        seeds.extend(
            readable
                .own_context(&unqualified)
                .iter()
                .map(|on| on.class.clone()),
        );
        seeds.extend(
            readable
                .classes
                .iter()
                .filter(|(_, class)| {
                    class
                        .signature
                        .members
                        .iter()
                        .any(|member| member.name == unqualified)
                })
                .map(|(class, _)| name.sibling(class)),
        );
    }
    imports.classes = superclass_closure(&seeds, |name| readable.class(name));
    imports.derivable = seeds
        .iter()
        .chain(
            imports
                .classes
                .values()
                .flat_map(|class| &class.superclasses)
                .map(|superclass| &superclass.class),
        )
        .filter(|name| !imports.classes.contains_key(name))
        .filter(|name| {
            readable.declaring(name).is_some_and(|interface| {
                interface
                    .derivable_classes
                    .contains(&name.unqualified_name())
            })
        })
        .cloned()
        .collect();

    // The union of a constructor is found by the constructor's name: the type a
    // `VarConstructor` holds is not the same shape wherever one is built.
    for name in references.constructors {
        let Some(interface) = readable.declaring(&name) else {
            continue;
        };
        let unqualified = name.unqualified_name();
        if let Some((union, declaration)) = interface.declared_unions().find(|(_, union)| {
            union
                .variants
                .iter()
                .any(|variant| variant.name == unqualified)
        }) {
            imports
                .unions
                .insert(name.sibling(union), declaration.clone());
        }
    }
    for name in references.unions {
        let Some(interface) = readable.declaring(&name) else {
            continue;
        };
        let unqualified = name.unqualified_name();
        if let Some((_, union)) = interface
            .declared_unions()
            .find(|(union, _)| **union == unqualified)
        {
            imports.unions.insert(name, union.clone());
        }
    }

    imports
}

/// What a walk over canonical values has met.
#[derive(Default)]
struct References {
    /// The values and class members named of other modules.
    values: HashSet<QualName>,
    /// The values and class members named of the module itself.
    own: HashSet<QualName>,
    /// The constructors named in expressions.
    constructors: HashSet<QualName>,
    /// The unions of the constructors matched in patterns.
    unions: HashSet<QualName>,
}

impl References {
    fn value(&mut self, value: &Value) {
        let (patterns, body) = value_parts(value);
        for pattern in patterns {
            self.pattern(pattern);
        }
        self.expression(body);
    }

    fn expression(&mut self, expression: &Expression) {
        match &expression.kind {
            ExpressionKind::VarForeign(name, _, _) => {
                self.values.insert(name.clone());
            }
            ExpressionKind::VarTopLevel(name) => {
                self.own.insert(name.clone());
            }
            ExpressionKind::VarConstructor(name, _) => {
                self.constructors.insert(name.clone());
            }
            ExpressionKind::VarLocal(_)
            | ExpressionKind::VarKernel(_)
            | ExpressionKind::Char(_)
            | ExpressionKind::String(_)
            | ExpressionKind::Int(_)
            | ExpressionKind::Float(_)
            | ExpressionKind::Unit
            | ExpressionKind::Accessor(_, _)
            | ExpressionKind::Hole => {}
            ExpressionKind::Access(record, _, _) => self.expression(record),
            ExpressionKind::Apply(function, argument, _) => {
                self.expression(function);
                self.expression(argument);
            }
            ExpressionKind::If(condition, then, otherwise) => {
                self.expression(condition);
                self.expression(then);
                self.expression(otherwise);
            }
            ExpressionKind::Case(scrutinee, branches) => {
                self.expression(scrutinee);
                for branch in branches {
                    self.pattern(&branch.pattern);
                    self.expression(&branch.expression);
                }
            }
            ExpressionKind::Let(bindings, body) => {
                for binding in bindings {
                    match binding {
                        LetBinding::Value(value) => self.value(value),
                        LetBinding::Destructure { pattern, body, .. } => {
                            self.pattern(pattern);
                            self.expression(body);
                        }
                    }
                }
                self.expression(body);
            }
            ExpressionKind::Lambda(pattern, body) => {
                self.pattern(pattern);
                self.expression(body);
            }
            ExpressionKind::Tuple(tuple) => {
                for element in tuple.iter() {
                    self.expression(element);
                }
            }
            ExpressionKind::Record(fields) => {
                for field in fields {
                    self.expression(&field.value);
                }
            }
            ExpressionKind::Update(record, fields) => {
                self.expression(record);
                for field in fields {
                    self.expression(&field.value);
                }
            }
        }
    }

    fn pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Constructor { ctor, args } => {
                self.unions.insert(ctor.tpe.clone());
                for argument in args {
                    self.pattern(argument);
                }
            }
            PatternKind::Tuple(tuple) => {
                for element in tuple.iter() {
                    self.pattern(element);
                }
            }
            PatternKind::Record(fields) => {
                for field in fields {
                    self.pattern(&field.pattern);
                }
            }
            PatternKind::Hole(args) => {
                for argument in args {
                    self.pattern(argument);
                }
            }
            PatternKind::Anything
            | PatternKind::Variable(_)
            | PatternKind::Int(_)
            | PatternKind::Float(_)
            | PatternKind::Char(_)
            | PatternKind::String(_)
            | PatternKind::Unit => {}
        }
    }
}

// ── The class side ───────────────────────────────────────────────────────────

/// What is wrong with the signature of a member a derivation was written for — see
/// [`Error::DerivationSignature`].
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DerivationSignatureProblem {
    /// No parameter of the member holds the class variable: `bottom : a` and
    /// `allValues : List a`. A derivation walks values of the type, and there is none to
    /// walk, so it would have to build one from a description of the type's constructors.
    NoClassValue,
    /// The class variable is in the answer: `add : a -> a -> a`. The walk would be asked
    /// for another value of the type it is walking.
    ResultMentionsClassVariable,
    /// Some other shape: a derivation is for `a -> a -> R` and `a -> R`.
    Shape,
}

/// Which walk a member's signature gives its derivation, and the type it answers with.
enum Walk {
    /// `a -> a -> R`.
    Pair(Type),
    /// `a -> R`.
    Single(Type),
}

/// The walk the signature `tpe` of a member of a class over `variable` admits, or why it
/// admits none.
fn walk_of(tpe: &Type, variable: &Name) -> Result<Walk, DerivationSignatureProblem> {
    let is_class_variable = |tpe: &Type| matches!(tpe, Type::Variable(name) if name == variable);

    if let Type::Arrow(first, rest) = tpe
        && is_class_variable(first)
    {
        if let Type::Arrow(second, result) = rest.as_ref()
            && is_class_variable(second)
            && !mentions(result, variable)
        {
            return Ok(Walk::Pair(result.as_ref().clone()));
        }
        if !mentions(rest, variable) {
            return Ok(Walk::Single(rest.as_ref().clone()));
        }
    }

    let mut parameters = Vec::new();
    let mut result = tpe;
    while let Type::Arrow(parameter, rest) = result {
        parameters.push(parameter.as_ref());
        result = rest;
    }

    Err(
        if !parameters
            .iter()
            .any(|parameter| mentions(parameter, variable))
        {
            DerivationSignatureProblem::NoClassValue
        } else if mentions(result, variable) {
            DerivationSignatureProblem::ResultMentionsClassVariable
        } else {
            DerivationSignatureProblem::Shape
        },
    )
}

/// The type `walk`'s member answers with: `R`.
fn walk_result(walk: &Walk) -> &Type {
    match walk {
        Walk::Pair(result) | Walk::Single(result) => result,
    }
}

/// How many parameters an answer of type `result` takes before it is not a function: the
/// arrows along the right of the type. A member whose `R` is `Int -> Int` takes one more
/// parameter than the walk gives it, and so does every binding that stands for an `R`.
fn answer_arity(result: &Type) -> usize {
    let mut arity = 0;
    let mut rest = result;
    while let Type::Arrow(_, next) = rest {
        arity += 1;
        rest = next;
    }
    arity
}

/// The names a derivation's bindings are written under for `walk`, in the order the
/// chapter lists them.
fn required(walk: &Walk) -> &'static [DerivationRole] {
    match walk {
        Walk::Pair(_) => &[
            DerivationRole::Matched,
            DerivationRole::Differed,
            DerivationRole::Combine,
        ],
        Walk::Single(_) => &[DerivationRole::AtConstructor, DerivationRole::Combine],
    }
}

/// The derivations of `class`, each held to the rules a derivation follows, and every error
/// of the ones that do not pass.
///
/// `signature` is `class` as `class_signature` built it, so the members are known. Every
/// binding of every derivation is canonicalized, a derivation that fails its checks
/// included, so that a name one cannot resolve is reported whatever else is wrong with it;
/// every such name is pushed onto `unresolved`.
///
/// A derivation that fails is left out of what comes back, and its member is one the class
/// does not derive. A class that derives some of its members and not all is its own
/// error, naming the ones left out ([`Error::DerivationIncomplete`]); a member whose
/// derivation is there and failed is not named in it, since that derivation has its own.
pub(super) fn class_derivations(
    env: &RootEnvironment,
    class: &parser::ClassDecl,
    class_name: &Name,
    signature: &ClassSignature,
    unresolved: &mut Vec<Error>,
) -> (Vec<Derivation>, Vec<Error>) {
    let mut errors = Vec::new();
    let mut derivations: Vec<Derivation> = Vec::new();
    // The span of the first derivation written for each member, valid or not.
    let mut first: HashMap<&Name, NodeSpan> = HashMap::new();

    for derivation in class.members.iter().filter_map(|member| match member {
        parser::ClassMember::Derivation(derivation) => Some(derivation),
        parser::ClassMember::Signature(_) => None,
    }) {
        // Every binding is read, so that what it names is resolved and reported. A binding
        // that did not canonicalize is a binding that was written: its name is kept, so
        // the derivation is not also reported as missing it.
        let mut bindings: Vec<(&parser::FunBinding, Option<Value>)> = Vec::new();
        for binding in &derivation.bindings {
            match binding_value(env, binding, unresolved) {
                Ok(value) => bindings.push((binding, Some(value))),
                Err(error) => {
                    errors.push(error);
                    bindings.push((binding, None));
                }
            }
        }

        let Some(member) = signature
            .members
            .iter()
            .find(|member| member.name == derivation.member)
        else {
            errors.push(Error::DerivationForNonMember(
                derivation.member.clone(),
                class_name.clone(),
                derivation.span,
            ));
            continue;
        };

        if let Some(earlier) = first.get(&derivation.member) {
            errors.push(Error::DerivationRepeated(
                derivation.member.clone(),
                derivation.span,
                *earlier,
            ));
            continue;
        }
        first.insert(&derivation.member, derivation.span);

        let walk = match walk_of(&member.tpe, &signature.variable) {
            Ok(walk) => walk,
            Err(problem) => {
                errors.push(Error::DerivationSignature(
                    derivation.member.clone(),
                    problem,
                    derivation.span,
                    member.span,
                ));
                continue;
            }
        };

        let before = errors.len();
        let mut found: HashMap<DerivationRole, Value> = HashMap::new();
        let mut written: HashMap<DerivationRole, NodeSpan> = HashMap::new();
        let mut failed: Vec<DerivationRole> = Vec::new();

        for (binding, value) in bindings {
            let Some(role) = required(&walk)
                .iter()
                .find(|role| role.name() == binding.name.as_str())
            else {
                errors.push(Error::DerivationBindingUnexpected(
                    binding.name.clone(),
                    derivation.member.clone(),
                    required(&walk)
                        .iter()
                        .map(|role| Name::new(role.name()))
                        .collect(),
                    binding.span,
                ));
                continue;
            };

            if let Some(earlier) = written.get(role) {
                errors.push(Error::DerivationBindingRepeated(
                    binding.name.clone(),
                    derivation.member.clone(),
                    binding.span,
                    *earlier,
                ));
                continue;
            }
            written.insert(*role, binding.span);

            match value {
                Some(value) => {
                    let most = role.parameters() + answer_arity(walk_result(&walk));
                    if value.arity() > most {
                        errors.push(Error::DerivationBindingTakesTooMany(
                            binding.name.clone(),
                            derivation.member.clone(),
                            most,
                            binding.span,
                        ));
                    } else {
                        found.insert(*role, value);
                    }
                }
                None => failed.push(*role),
            }
        }

        for role in required(&walk) {
            if !written.contains_key(role) {
                errors.push(Error::DerivationBindingMissing(
                    Name::new(role.name()),
                    derivation.member.clone(),
                    derivation.span,
                ));
            }
        }

        if errors.len() > before || !failed.is_empty() {
            continue;
        }

        let bindings = match walk {
            Walk::Pair(_) => match (
                found.remove(&DerivationRole::Matched),
                found.remove(&DerivationRole::Differed),
                found.remove(&DerivationRole::Combine),
            ) {
                (Some(matched), Some(differed), Some(combine)) => DerivationBindings::Pair {
                    matched: Box::new(matched),
                    differed: Box::new(differed),
                    combine: Box::new(combine),
                },
                _ => continue,
            },
            Walk::Single(_) => match (
                found.remove(&DerivationRole::AtConstructor),
                found.remove(&DerivationRole::Combine),
            ) {
                (Some(at_constructor), Some(combine)) => DerivationBindings::Single {
                    at_constructor: Box::new(at_constructor),
                    combine: Box::new(combine),
                },
                _ => continue,
            },
        };
        let result = match walk {
            Walk::Pair(result) | Walk::Single(result) => result,
        };

        derivations.push(Derivation {
            member: derivation.member.clone(),
            result,
            bindings,
            span: derivation.span,
        });
    }

    // A class that derives some of its members and not the rest could only be half derived
    // and half written.
    let covered = signature
        .members
        .iter()
        .filter(|member| first.contains_key(&member.name))
        .count();
    if covered > 0 && covered < signature.members.len() {
        let left_out: Vec<Name> = signature
            .members
            .iter()
            .filter(|member| !first.contains_key(&member.name))
            .map(|member| member.name.clone())
            .collect();
        errors.push(Error::DerivationIncomplete(
            class_name.clone(),
            left_out,
            class.span,
        ));
    }

    (derivations, errors)
}

// ── The instance side ────────────────────────────────────────────────────────

/// What is wrong with the type a `derived` instance is for, that it has no shape to walk —
/// see [`Error::DerivedInstanceNoShape`].
#[derive(Debug, Clone, PartialEq)]
pub enum DerivedShapeProblem {
    /// A [scalar type](https://francois.monniot.eu/zelkova-lang/spec/types.html#scalar-types) has no shape for a walk to
    /// read, so its instances are written: the type.
    Scalar(Name),
    /// A type whose constructors are not in scope — one imported without them: the type.
    NoConstructors(Name),
    /// `()` for a class with a member whose derivation walks one value, which has no
    /// element to begin at: the class.
    UnitHasNoElement(Name),
}

/// The part of a type a walk found an argument in: where a requirement of a derived
/// instance came from.
#[derive(Debug, Clone, PartialEq)]
pub enum DerivedPart {
    /// An argument of a variant of a union.
    Variant(Name),
    /// An element of a tuple, counting from one.
    Element(usize),
}

/// An argument of a derived instance's type with no instance of the derived class — see
/// [`Error::DerivedInstanceRequires`].
#[derive(Debug, Clone, PartialEq)]
pub struct DerivedRequirement {
    /// The class being derived.
    pub class: Name,
    /// What the argument was found in.
    pub part: DerivedPart,
    /// The type of the argument, as written in the type's declaration.
    pub argument: String,
    /// The type that has no instance: the argument itself, or what an instance an
    /// application of it needs asks for.
    pub missing: String,
    /// Whether `missing` is a function type, which no instance can be declared for.
    pub function: bool,
    /// Where the type being derived for was declared, when that is in this module.
    pub declared: DeclarationSite,
}

/// A constraint a `derived` instance needs and the context written on it does not provide —
/// see [`Error::DerivedInstanceContextTooNarrow`].
#[derive(Debug, Clone, PartialEq)]
pub struct DerivedContextGap {
    /// The class being derived.
    pub class: Name,
    /// The constraint the context does not provide, as a context writes it: `Eq a`.
    pub missing: String,
    /// The first argument that needs it was found in this.
    pub part: DerivedPart,
    /// The type of that argument, as written in the type's declaration.
    pub argument: String,
}

/// A `derived` instance of the module under check, as [`derive_all`] reads it.
pub(super) struct Candidate<'a> {
    /// The class being derived.
    pub class: &'a QualName,
    pub head: &'a InstanceHead,
    /// The context written on the instance and where, when one is written and resolved.
    pub context: Option<(&'a [Constraint], NodeSpan)>,
    /// Where the word `derived` was written.
    pub span: NodeSpan,
}

/// What a derived instance comes to: its context and its members.
pub(super) struct Derived {
    /// The context the instance wrote, when it wrote one. Otherwise the constraints the
    /// instance needs of its head's variables, in the order the type's arguments are
    /// written in, each once.
    pub context: Vec<Constraint>,
    /// One binding per member of the class, in the order the class declares them.
    pub bindings: Vec<Value>,
}

/// What the walk of one derived instance reads: the alternatives a value may be and, for
/// each, the types of its arguments.
enum Shape<'a> {
    /// A declared union and where it was declared, when that is the module under check.
    Union(&'a UnionType, DeclarationSite),
    /// A tuple of two or three elements.
    Tuple(usize),
    /// `()`.
    Unit,
}

/// One way a value of a type may be built: a constructor of a union, or the one way a
/// tuple or `()` is.
struct Alternative<'a> {
    /// The constructor, for a union.
    constructor: Option<&'a TypeConstructor>,
    /// How many arguments it has.
    arity: usize,
}

impl Shape<'_> {
    fn alternatives(&self) -> Vec<Alternative<'_>> {
        match self {
            Shape::Union(union, _) => union
                .variants
                .iter()
                .map(|constructor| Alternative {
                    constructor: Some(constructor),
                    arity: constructor.type_parameters.len(),
                })
                .collect(),
            Shape::Tuple(arity) => vec![Alternative {
                constructor: None,
                arity: *arity,
            }],
            Shape::Unit => vec![Alternative {
                constructor: None,
                arity: 0,
            }],
        }
    }
}

/// An argument a derived instance's type holds, and what it asks.
struct Requirement {
    part: DerivedPart,
    /// The argument's type, over the head's variables.
    tpe: Type,
}

/// One derived instance, read for its shape and what that shape asks.
struct Plan<'a> {
    candidate: &'a Candidate<'a>,
    shape: Shape<'a>,
    requirements: Vec<Requirement>,
}

/// What an instance in scope needs of its head's variables.
struct Known {
    /// The head's variables, in the order the head writes them.
    variables: Vec<Name>,
    /// The constraints on them, each a class and a variable of the head.
    context: Vec<(QualName, Name)>,
}

type Table = HashMap<(QualName, HeadName), Known>;

/// An instance of the module under check as it is written: its class and head, and the
/// context it writes of its own. A derived instance that writes none has an empty one here,
/// which is where its inferred context starts.
pub(super) struct WrittenInstance {
    pub class: QualName,
    pub head: InstanceHead,
    pub context: Vec<(QualName, Name)>,
}

/// Derive every instance of `candidates`: the context each needs, and the members each is
/// made of, or why it cannot be.
///
/// The answer is one entry per candidate, in order. `written` is every instance of the module
/// with the context it writes, which an argument's type may need; the instances imported are
/// read from `env`. An instance that has an error in its own right — `signature` has no derivation
/// for it, the type has no shape — is one entry's errors, and is still counted as in scope
/// for the others, so that one failure is not restated by every type that holds it.
///
/// `signature` is the class each candidate derives, as the module that declares it
/// published it, or `None` when that declaration did not canonicalize and the error behind
/// it has been reported.
pub(super) fn derive_all<'a>(
    env: &'a RootEnvironment,
    candidates: &'a [Candidate<'a>],
    signatures: &[Option<&ClassSignature>],
    written: &[WrittenInstance],
) -> Vec<Result<Derived, Vec<Error>>> {
    let mut table: Table = HashMap::new();
    for published in env.imported_instances() {
        let signature = &published.signature;
        table.insert(
            (signature.class.clone(), signature.head.name()),
            Known {
                variables: signature.head.variables().into_iter().cloned().collect(),
                context: signature
                    .context
                    .iter()
                    .map(|constraint| (constraint.class.clone(), constraint.variable.clone()))
                    .collect(),
            },
        );
    }
    for instance in written {
        table.insert(
            (instance.class.clone(), instance.head.name()),
            Known {
                variables: instance.head.variables().into_iter().cloned().collect(),
                context: instance.context.clone(),
            },
        );
    }
    // Every candidate is in scope for the others, needing what it writes of its own and
    // nothing more yet.
    for candidate in candidates {
        table
            .entry((candidate.class.clone(), candidate.head.name()))
            .or_insert_with(|| Known {
                variables: candidate.head.variables().into_iter().cloned().collect(),
                context: Vec::new(),
            });
    }

    let plans: Vec<Result<Plan, Vec<Error>>> = candidates
        .iter()
        .zip(signatures)
        .map(|(candidate, signature)| plan(env, candidate, *signature))
        .collect();

    // The fixed point. A context only grows, from nothing, by what an instance asks given
    // every context as it stands. A written context is the whole of its instance's and does
    // not grow.
    loop {
        let mut grown = false;

        for plan in plans.iter().filter_map(|plan| plan.as_ref().ok()) {
            if plan.candidate.context.is_some() {
                continue;
            }
            let mut needed = Vec::new();
            for requirement in &plan.requirements {
                // A failure is the final pass's to report; here it asks nothing more.
                let _ = reduce(
                    env,
                    &table,
                    plan.candidate.class,
                    &requirement.tpe,
                    &mut needed,
                );
            }

            let key = (plan.candidate.class.clone(), plan.candidate.head.name());
            if let Some(known) = table.get_mut(&key) {
                for constraint in needed {
                    if !known.context.contains(&constraint) {
                        known.context.push(constraint);
                        grown = true;
                    }
                }
            }
        }

        if !grown {
            break;
        }
    }

    plans
        .into_iter()
        .zip(signatures)
        .map(|(plan, signature)| {
            let plan = plan?;
            let candidate = plan.candidate;

            // What is read now is the context the fixed point reached, read from scratch.
            let mut context: Vec<(QualName, Name)> = Vec::new();
            let mut errors = Vec::new();
            for requirement in &plan.requirements {
                let read = context.len();
                let reduced = reduce(env, &table, candidate.class, &requirement.tpe, &mut context);

                // `context` holds each constraint once, so what this argument added is what
                // no earlier argument asked, and a gap is reported at the first that needs it.
                if let Some((written, written_span)) = candidate.context {
                    for (class, variable) in &context[read..] {
                        if !provides(env, written, class, variable) {
                            errors.push(Error::DerivedInstanceContextTooNarrow(
                                Box::new(DerivedContextGap {
                                    class: candidate.class.unqualified_name(),
                                    missing: format!("{} {}", class.unqualified_name(), variable),
                                    part: requirement.part.clone(),
                                    argument: type_text(&requirement.tpe),
                                }),
                                written_span,
                                candidate.span,
                            ));
                        }
                    }
                }

                if let Err(missing) = reduced {
                    errors.push(Error::DerivedInstanceRequires(
                        Box::new(DerivedRequirement {
                            class: candidate.class.unqualified_name(),
                            part: requirement.part.clone(),
                            argument: type_text(&requirement.tpe),
                            function: matches!(missing, Type::Arrow(..)),
                            missing: type_text(&missing),
                            declared: match &plan.shape {
                                Shape::Union(_, declared) => *declared,
                                Shape::Tuple(_) | Shape::Unit => DeclarationSite::Unknown,
                            },
                        }),
                        candidate.span,
                    ));
                }
            }
            if !errors.is_empty() {
                return Err(errors);
            }

            // A class that is not derivable stopped the plan, so there is a signature.
            let Some(signature) = signature else {
                return Err(Vec::new());
            };
            let bindings = Generated::new(env, candidate, &plan.shape, signature).members();

            Ok(Derived {
                context: match candidate.context {
                    Some((written, _)) => written.to_vec(),
                    None => context
                        .into_iter()
                        .map(|(class, variable)| Constraint {
                            class,
                            variable,
                            span: candidate.span,
                        })
                        .collect(),
                },
                bindings,
            })
        })
        .collect()
}

/// Whether `context` provides `class` of `variable`: it writes that constraint, or one on
/// the same variable for a class `class` is a superclass of, however many classes away.
///
/// A class `env` holds no signature for
/// ([`class_signature`](RootEnvironment::class_signature)) has no superclasses to follow
/// here.
fn provides(
    env: &RootEnvironment,
    context: &[Constraint],
    class: &QualName,
    variable: &Name,
) -> bool {
    let mut pending: Vec<&QualName> = context
        .iter()
        .filter(|constraint| &constraint.variable == variable)
        .map(|constraint| &constraint.class)
        .collect();
    let mut seen: Vec<&QualName> = Vec::new();

    while let Some(candidate) = pending.pop() {
        if candidate == class {
            return true;
        }
        if seen.contains(&candidate) {
            continue;
        }
        seen.push(candidate);
        if let Some(signature) = env.class_signature(candidate) {
            pending.extend(
                signature
                    .superclasses
                    .iter()
                    .map(|superclass| &superclass.class),
            );
        }
    }

    false
}

/// Read one derived instance for its shape and what that shape asks, or say why it cannot
/// be derived.
///
/// An empty list of errors is a failure already reported: the class's own declaration did
/// not canonicalize, or the head's type, declared in this module, did not.
fn plan<'a>(
    env: &'a RootEnvironment,
    candidate: &'a Candidate<'a>,
    signature: Option<&ClassSignature>,
) -> Result<Plan<'a>, Vec<Error>> {
    let Some(signature) = signature else {
        return Err(Vec::new());
    };

    let class = candidate.class.unqualified_name();
    if !signature.derivable() {
        // A class whose derivations were rejected has said so where it is declared, and an
        // instance asking to be derived does not say it again.
        return Err(if signature.derivations_rejected {
            Vec::new()
        } else {
            vec![Error::DerivedInstanceNotDerivable(class, candidate.span)]
        });
    }

    let (shape, requirements) = match candidate.head {
        InstanceHead::Type(name, variables) => {
            if scalars::scalar_of(name).is_some() {
                return Err(vec![Error::DerivedInstanceNoShape(
                    DerivedShapeProblem::Scalar(name.unqualified_name()),
                    candidate.span,
                )]);
            }

            let no_constructors = || {
                vec![Error::DerivedInstanceNoShape(
                    DerivedShapeProblem::NoConstructors(name.unqualified_name()),
                    candidate.span,
                )]
            };
            let Some(union) = env.find_union(name) else {
                // Another module's type can be named through an alias although nothing
                // imports the module that declares it.
                let ours = super::classes::declaring_module(name) == *env.module_name();
                return Err(if ours { Vec::new() } else { no_constructors() });
            };
            if union.variants.is_empty() {
                return Err(no_constructors());
            }

            // The union's own variables stand for the head's, whatever it names them.
            let renamed: HashMap<&Name, &Name> = union.variables.iter().zip(variables).collect();
            let requirements = union
                .variants
                .iter()
                .flat_map(|constructor| {
                    let renamed = &renamed;
                    constructor
                        .type_parameters
                        .iter()
                        .map(move |tpe| Requirement {
                            part: DerivedPart::Variant(constructor.name.clone()),
                            tpe: rename(tpe, renamed),
                        })
                })
                .collect();

            let declared = if super::classes::declaring_module(name) == *env.module_name() {
                DeclarationSite::InThisModule(union.span)
            } else {
                DeclarationSite::Unknown
            };
            (Shape::Union(union, declared), requirements)
        }
        InstanceHead::Tuple(tuple) => {
            let requirements = tuple
                .iter()
                .enumerate()
                .map(|(index, variable)| Requirement {
                    part: DerivedPart::Element(index + 1),
                    tpe: Type::Variable(variable.clone()),
                })
                .collect();
            (Shape::Tuple(tuple.iter().count()), requirements)
        }
        InstanceHead::Unit => {
            if signature.walks_one_value() {
                return Err(vec![Error::DerivedInstanceNoShape(
                    DerivedShapeProblem::UnitHasNoElement(class),
                    candidate.span,
                )]);
            }
            (Shape::Unit, Vec::new())
        }
    };

    Ok(Plan {
        candidate,
        shape,
        requirements,
    })
}

/// `tpe` with each variable of `renamed` written as the variable it maps to.
fn rename(tpe: &Type, renamed: &HashMap<&Name, &Name>) -> Type {
    match tpe {
        Type::Variable(name) => Type::Variable(
            renamed
                .get(name)
                .map(|name| (*name).clone())
                .unwrap_or_else(|| name.clone()),
        ),
        Type::Type(name, args) => Type::Type(
            name.clone(),
            args.iter().map(|arg| rename(arg, renamed)).collect(),
        ),
        Type::Record(fields) => Type::Record(
            fields
                .iter()
                .map(|(label, tpe)| (label.clone(), rename(tpe, renamed)))
                .collect(),
        ),
        Type::Arrow(parameter, result) => Type::Arrow(
            Box::new(rename(parameter, renamed)),
            Box::new(rename(result, renamed)),
        ),
        Type::Tuple(tuple) => Type::Tuple(tuple.map(|element| rename(element, renamed))),
        Type::Unit => Type::Unit,
    }
}

/// Reduce `class` required of `tpe` to what it asks of the variables of the instance being
/// derived, added to `needed` as a class and a variable, each once. `Err` is the type that
/// has no instance.
///
/// A variable is a constraint. A declared type, a tuple and `()` need the instance of
/// their head, and what that instance's context asks of its variables is asked of the type's
/// arguments in turn, which are smaller than the type. A function type has no instance.
/// A record has no instance either, and
/// [a class that says how it is derived](https://francois.monniot.eu/zelkova-lang/spec/records.html#records-and-derivation)
/// asks the same of each of its fields: the record needs what its fields need. A class that
/// is not derivable, or whose declaration `env` does not hold, has no way to answer for one,
/// and the record is the type with no instance.
fn reduce(
    env: &RootEnvironment,
    table: &Table,
    class: &QualName,
    tpe: &Type,
    needed: &mut Vec<(QualName, Name)>,
) -> Result<(), Type> {
    let (head, arguments): (HeadName, Vec<&Type>) = match tpe {
        Type::Variable(variable) => {
            let constraint = (class.clone(), variable.clone());
            if !needed.contains(&constraint) {
                needed.push(constraint);
            }
            return Ok(());
        }
        Type::Arrow(..) => return Err(tpe.clone()),
        Type::Record(fields) => {
            if !env
                .class_signature(class)
                .is_some_and(|signature| signature.derivable())
            {
                return Err(tpe.clone());
            }
            for field in fields.values() {
                reduce(env, table, class, field, needed)?;
            }
            return Ok(());
        }
        Type::Type(name, arguments) => (HeadName::Type(name.clone()), arguments.iter().collect()),
        Type::Tuple(Tuple::Two(first, second)) => (HeadName::TwoTuple, vec![first, second]),
        Type::Tuple(Tuple::Three(first, second, third)) => {
            (HeadName::ThreeTuple, vec![first, second, third])
        }
        Type::Unit => (HeadName::Unit, Vec::new()),
    };

    let Some(known) = table.get(&(class.clone(), head)) else {
        return Err(tpe.clone());
    };
    if known.variables.len() != arguments.len() {
        return Err(tpe.clone());
    }

    for (class, variable) in &known.context {
        let Some(position) = known.variables.iter().position(|bound| bound == variable) else {
            continue;
        };
        reduce(env, table, class, arguments[position], needed)?;
    }

    Ok(())
}

/// `tpe` as the source writes it, for a message.
fn type_text(tpe: &Type) -> String {
    fn go(tpe: &Type, nested: bool) -> String {
        match tpe {
            Type::Variable(name) => name.to_string(),
            Type::Type(name, args) if args.is_empty() => name.unqualified_name().to_string(),
            Type::Type(name, args) => {
                let text = std::iter::once(name.unqualified_name().to_string())
                    .chain(args.iter().map(|arg| go(arg, true)))
                    .collect::<Vec<_>>()
                    .join(" ");
                if nested { format!("({})", text) } else { text }
            }
            Type::Arrow(parameter, result) => {
                let text = format!("{} -> {}", go(parameter, true), go(result, false));
                if nested { format!("({})", text) } else { text }
            }
            Type::Tuple(tuple) => format!(
                "({})",
                tuple
                    .iter()
                    .map(|element| go(element, false))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Type::Unit => "()".to_owned(),
            Type::Record(fields) => format!(
                "{{ {} }}",
                fields
                    .iter()
                    .map(|(label, tpe)| format!("{} : {}", label, go(tpe, false)))
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
        }
    }

    go(tpe, false)
}

// ── Generating the members ───────────────────────────────────────────────────

/// The names a generated definition gives its parameters and the arguments it takes apart.
/// Each starts with a `$`, which no source file can write and no class author's binding can
/// therefore bind.
const LEFT: &str = "$left";
const RIGHT: &str = "$right";
const VALUE: &str = "$value";

fn left_argument(index: usize) -> Name {
    Name::new(format!("$a{}", index + 1))
}

fn right_argument(index: usize) -> Name {
    Name::new(format!("$b{}", index + 1))
}

/// The name of a member's `index`th parameter beyond the values it walks, which a member
/// whose `R` is a function type takes: `$p1`, `$p2`, and so on.
fn extra_parameter(index: usize) -> Name {
    Name::new(format!("$p{}", index + 1))
}

/// One answer of a walk, before it is folded: an expression already written, or a binding
/// of the derivation and the arguments the walk hands it.
enum Part<'v> {
    Plain(Expression),
    Placed(&'v Value, Vec<Expression>),
}

/// What `combine`'s second parameter stands for at one step of the fold.
enum Rest {
    /// The last part, which ends the walk and holds no other `combine`.
    Last(Expression),
    /// The `combine` of every later part.
    Folded(Expression),
}

impl Rest {
    fn into_expression(self) -> Expression {
        match self {
            Rest::Last(expression) | Rest::Folded(expression) => expression,
        }
    }
}

/// The members of one derived instance, written out as canonical code.
struct Generated<'a> {
    /// Where the word `derived` was written: the span of every node generated.
    span: NodeSpan,
    shape: &'a Shape<'a>,
    class: &'a QualName,
    signature: &'a ClassSignature,
    /// Whether the class is declared in the module the instance is in, which decides how a
    /// member is named.
    class_here: bool,
    /// How many fresh names the instance's members have used: see [`Generated::fresh`].
    serial: Cell<usize>,
    /// How many mentions of the local a [`Scope`] replaces [`Generated::rewrite`] has met,
    /// which [`Generated::mentions`] reads.
    replaced: Cell<usize>,
}

/// What a placed body's names stand for: the fresh name each local the body bound has, and
/// the one local that is replaced by an expression.
#[derive(Clone, Default)]
struct Scope<'a> {
    renames: HashMap<Name, Name>,
    /// The second parameter of `combine`, and what is written for it: the rest of the walk,
    /// or a call of the function that holds it.
    replaced: Option<(&'a Name, &'a Expression)>,
}

impl<'a> Scope<'a> {
    /// `name`, bound again from here on, to `fresh`.
    fn rename(&mut self, name: &Name, fresh: Name) {
        self.renames.insert(name.clone(), fresh);
        // What a pattern binds is what the name means now, and not what it replaced.
        if matches!(self.replaced, Some((replaced, _)) if replaced == name) {
            self.replaced = None;
        }
    }

    /// The fresh name `name` is bound to, or `name` where nothing here bound it.
    fn renamed(&self, name: &Name) -> Name {
        self.renames
            .get(name)
            .cloned()
            .unwrap_or_else(|| name.clone())
    }
}

impl<'a> Generated<'a> {
    fn new(
        env: &RootEnvironment,
        candidate: &'a Candidate<'a>,
        shape: &'a Shape<'a>,
        signature: &'a ClassSignature,
    ) -> Generated<'a> {
        Generated {
            span: candidate.span,
            shape,
            class: candidate.class,
            signature,
            class_here: super::classes::declaring_module(candidate.class) == *env.module_name(),
            serial: Cell::new(0),
            replaced: Cell::new(0),
        }
    }

    /// One definition per member of the class, in the order it declares them.
    fn members(&self) -> Vec<Value> {
        self.signature
            .members
            .iter()
            .filter_map(|member| {
                let derivation = self.signature.derivation(&member.name)?;
                Some(self.member(member, derivation))
            })
            .collect()
    }

    fn member(&self, member: &Member, derivation: &Derivation) -> Value {
        // `R` may be a function type, and the member then takes a parameter for each of its
        // arrows, which the walk hands on to the answer it ends at.
        let extra: Vec<Name> = (0..answer_arity(&derivation.result))
            .map(extra_parameter)
            .collect();
        let extras: Vec<Expression> = extra.iter().map(|name| self.local(name)).collect();

        let (parameters, body) = match &derivation.bindings {
            DerivationBindings::Pair {
                matched,
                differed,
                combine,
            } => (
                vec![Name::new(LEFT), Name::new(RIGHT)],
                self.walk_pair(member, matched, differed, combine, &extras),
            ),
            DerivationBindings::Single {
                at_constructor,
                combine,
            } => (
                vec![Name::new(VALUE)],
                self.walk_single(member, at_constructor, combine, &extras),
            ),
        };

        Value::Value {
            name: member.name.clone(),
            patterns: parameters
                .into_iter()
                .chain(extra)
                .map(|name| self.pattern(PatternKind::Variable(name)))
                .collect(),
            body,
            spans: self.span.into(),
        }
    }

    /// The walk over two values: take the first apart, take the second apart, and fold the
    /// arguments of the pair when the two are of one constructor. Where the walk ends in an
    /// answer, `extras` are the parameters the member takes beyond the two values.
    fn walk_pair(
        &self,
        member: &Member,
        matched: &Value,
        differed: &Value,
        combine: &Value,
        extras: &[Expression],
    ) -> Expression {
        let alternatives = self.shape.alternatives();

        let branches = alternatives
            .iter()
            .enumerate()
            .map(|(index, alternative)| {
                let left_names: Vec<Name> = (0..alternative.arity).map(left_argument).collect();
                let right_names: Vec<Name> = (0..alternative.arity).map(right_argument).collect();

                // The answer for each pair of arguments, folded right-nested onto what the
                // walk ends at when nothing told the two values apart.
                let mut parts: Vec<Part> = left_names
                    .iter()
                    .zip(&right_names)
                    .map(|(left, right)| {
                        Part::Plain(self.apply(
                            self.apply(self.member_reference(member), self.local(left)),
                            self.local(right),
                        ))
                    })
                    .collect();
                parts.push(Part::Placed(matched, Vec::new()));
                let rest = self.fold(combine, parts, extras);

                // The second value is the same constructor, or it is not and `differed`
                // answers for the pair, handed where each was declared.
                let mut same_or_not = vec![(
                    self.alternative_pattern(alternative, Some(&right_names)),
                    rest,
                )];
                for (other_index, other) in alternatives.iter().enumerate() {
                    if other_index != index {
                        same_or_not.push((
                            self.alternative_pattern(other, None),
                            self.place(
                                differed,
                                [
                                    vec![self.position(index), self.position(other_index)],
                                    extras.to_vec(),
                                ]
                                .concat(),
                            ),
                        ));
                    }
                }

                (
                    self.alternative_pattern(alternative, Some(&left_names)),
                    self.case(self.local_str(RIGHT), same_or_not),
                )
            })
            .collect();

        self.case(self.local_str(LEFT), branches)
    }

    /// The walk over one value: take it apart, and fold the answer for its constructor with
    /// the answer for each argument. Where the walk ends in an answer, `extras` are the
    /// parameters the member takes beyond the value.
    fn walk_single(
        &self,
        member: &Member,
        at_constructor: &Value,
        combine: &Value,
        extras: &[Expression],
    ) -> Expression {
        let alternatives = self.shape.alternatives();

        let branches = alternatives
            .iter()
            .enumerate()
            .map(|(index, alternative)| {
                let names: Vec<Name> = (0..alternative.arity).map(left_argument).collect();

                // `combine p (combine a1 (… an))`: the constructor's answer when it has
                // one, and each argument's, the last of them standing for the rest of the
                // walk where the one before it asks for it.
                let mut parts: Vec<Part> = Vec::new();
                if alternative.constructor.is_some() {
                    parts.push(Part::Placed(at_constructor, vec![self.position(index)]));
                }
                for name in &names {
                    parts.push(Part::Plain(
                        self.apply(self.member_reference(member), self.local(name)),
                    ));
                }

                let body = if parts.is_empty() {
                    // A tuple or `()` with no element to begin at has no answer; a class
                    // that walks one value is not derived for `()`, and a tuple has
                    // elements, so this is not reached.
                    self.expression(ExpressionKind::Unit)
                } else {
                    self.fold(combine, parts, extras)
                };

                (self.alternative_pattern(alternative, Some(&names)), body)
            })
            .collect();

        self.case(self.local_str(VALUE), branches)
    }

    /// `combine` folded over `parts`, right-nested: `combine p0 (combine p1 (… pn))`, with
    /// the last part standing for the rest of the walk where the one before it asks for it.
    ///
    /// The walk ends in the outermost `combine`, so that one is saturated with `extras`, the
    /// parameters the member takes beyond its values. Every other part is an `R` that
    /// something else consumes, and is placed as the value it is ([`Generated::lambda`]).
    ///
    /// The rests that are functions ([`Generated::place_combine`]) are each bound by a `let` of
    /// its own around the whole of it, the last of the walk outermost, since each calls the one
    /// after it. A rest names the arguments the walk took apart and nothing a `combine` binds,
    /// so it means the same there.
    fn fold(&self, combine: &Value, mut parts: Vec<Part>, extras: &[Expression]) -> Expression {
        let Some(last) = parts.pop() else {
            return self.expression(ExpressionKind::Unit);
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
                self.place_combine(combine, answer, rest, extras.to_vec(), &mut functions)
            }
            None => rest.into_expression(),
        };

        functions
            .into_iter()
            .rev()
            .fold(walk, |walk, (name, rest)| {
                self.let_function(name, vec![self.pattern(PatternKind::Anything)], rest, walk)
            })
    }

    /// `part` as an `R`: a function when `R` is one, however many parameters its binding
    /// was written with.
    fn value_of(&self, part: Part) -> Expression {
        match part {
            Part::Plain(expression) => expression,
            Part::Placed(binding, arguments) => {
                let missing = binding.arity().saturating_sub(arguments.len());
                self.lambda(missing, |parameters| {
                    self.place(binding, [arguments, parameters].concat())
                })
            }
        }
    }

    /// `part` applied to `extras`, the answer the walk ends at.
    fn saturated(&self, part: Part, extras: &[Expression]) -> Expression {
        match part {
            Part::Plain(expression) => extras.iter().fold(expression, |function, extra| {
                self.apply(function, extra.clone())
            }),
            Part::Placed(binding, arguments) => {
                self.place(binding, [arguments, extras.to_vec()].concat())
            }
        }
    }

    /// `combine` placed as an `R`, for the answer and rest it is given.
    fn combine_value(
        &self,
        combine: &Value,
        answer: Expression,
        rest: Rest,
        functions: &mut Vec<(Name, Expression)>,
    ) -> Expression {
        let missing = combine.arity().saturating_sub(2);
        self.lambda(missing, |parameters| {
            self.place_combine(combine, answer, rest, parameters, functions)
        })
    }

    /// A function of `parameters` parameters, which `build` is given the references to and
    /// writes the body of. It is a `let` of one function,
    /// named by a fresh name, and that name: `let $3$lambda $4$p = … in $3$lambda`. With no
    /// parameters it is what `build` writes.
    fn lambda(
        &self,
        parameters: usize,
        build: impl FnOnce(Vec<Expression>) -> Expression,
    ) -> Expression {
        if parameters == 0 {
            return build(Vec::new());
        }

        let names: Vec<Name> = (0..parameters)
            .map(|_| self.fresh(&Name::new("extra")))
            .collect();
        let function = self.fresh(&Name::new("lambda"));
        let body = build(names.iter().map(|name| self.local(name)).collect());

        let named = self.local(&function);
        let patterns = names
            .into_iter()
            .map(|name| self.pattern(PatternKind::Variable(name)))
            .collect();
        self.let_function(function, patterns, body, named)
    }

    /// `result` under a `let` of the one function `name`, of `patterns` and `body`.
    fn let_function(
        &self,
        name: Name,
        patterns: Vec<Pattern>,
        body: Expression,
        result: Expression,
    ) -> Expression {
        let binding = Value::Value {
            name,
            patterns,
            body,
            spans: self.span.into(),
        };

        self.expression(ExpressionKind::Let(
            vec![LetBinding::Value(binding)],
            Box::new(result),
        ))
    }

    /// The binding of the derivation placed for `arguments`: each parameter bound, by a
    /// `case` of one branch, to the argument it receives, and any argument beyond the
    /// parameters the binding was written with applied to the body.
    ///
    /// Every parameter the binding was written with is given an argument: one that is not
    /// is an `R` the caller builds with [`Generated::lambda`].
    fn place(&self, binding: &Value, arguments: Vec<Expression>) -> Expression {
        let (patterns, body) = value_parts(binding);

        let mut scope = Scope::default();
        let mut arguments = arguments.into_iter();
        let mut bound: Vec<(Pattern, Expression)> = Vec::new();
        for pattern in patterns {
            let Some(argument) = arguments.next() else {
                break;
            };
            bound.push((self.bind_pattern(pattern, &mut scope), argument));
        }

        let applied = arguments.fold(self.rewrite(body, &scope), |function, argument| {
            self.apply(function, argument)
        });

        self.bind(bound, applied)
    }

    /// `combine` placed for the answer to one part, the rest of the walk, and the `extras`
    /// the member takes beyond its values.
    ///
    /// The first parameter is bound once, to the answer. The second is replaced by the
    /// rest, wherever the body names it and nowhere else, so that the rest is evaluated
    /// where the body reaches it. A parameter after those is bound to the next of `extras`,
    /// and an extra beyond the parameters is applied to the body. A binding written with
    /// fewer parameters than the answer and the rest is applied to what it did not bind,
    /// which makes the rest an argument as a call would.
    ///
    /// Where the body names its second parameter more than once and the rest is itself a
    /// `combine`, the rest is written once, as the body of a function of no arguments that is
    /// added to `functions` for [`Generated::fold`] to bind, and each mention is a call of it,
    /// `$3$rest ()`. This module's *What the code costs* is why.
    fn place_combine(
        &self,
        combine: &Value,
        answer: Expression,
        rest: Rest,
        extras: Vec<Expression>,
        functions: &mut Vec<(Name, Expression)>,
    ) -> Expression {
        let (patterns, body) = value_parts(combine);
        let mut scope = Scope::default();
        let apply_all = |function: Expression, arguments: Vec<Expression>| {
            arguments.into_iter().fold(function, |function, argument| {
                self.apply(function, argument)
            })
        };

        match patterns.as_slice() {
            [] => {
                let placed = self.rewrite(body, &scope);
                apply_all(
                    placed,
                    [vec![answer, rest.into_expression()], extras].concat(),
                )
            }
            [first] => {
                let first = self.bind_pattern(first, &mut scope);
                let placed = self.rewrite(body, &scope);
                let applied = apply_all(placed, [vec![rest.into_expression()], extras].concat());
                self.bind(vec![(first, answer)], applied)
            }
            [first, second, after @ ..] => {
                let first = self.bind_pattern(first, &mut scope);
                let mut bound = vec![(first, answer)];

                let written;
                match &second.kind {
                    PatternKind::Variable(name) => {
                        written = match rest {
                            Rest::Folded(rest) if self.mentions(body, name) > 1 => {
                                let function = self.fresh(&Name::new("rest"));
                                let call = self.apply(
                                    self.local(&function),
                                    self.expression(ExpressionKind::Unit),
                                );
                                functions.push((function, rest));
                                call
                            }
                            rest => rest.into_expression(),
                        };
                        scope.replaced = Some((name, &written));
                    }
                    // The rest is never named, so it is never evaluated.
                    PatternKind::Anything => {}
                    // A pattern that takes the rest apart has to have it to do so.
                    _ => {
                        let second = self.bind_pattern(second, &mut scope);
                        bound.push((second, rest.into_expression()));
                    }
                }

                let mut extras = extras.into_iter();
                for pattern in after {
                    let Some(extra) = extras.next() else {
                        break;
                    };
                    bound.push((self.bind_pattern(pattern, &mut scope), extra));
                }

                let placed = self.rewrite(body, &scope);
                let applied = apply_all(placed, extras.collect());
                self.bind(bound, applied)
            }
        }
    }

    /// `body` under one `case` of one branch for each of `bound`, the first outermost.
    fn bind(&self, bound: Vec<(Pattern, Expression)>, body: Expression) -> Expression {
        bound
            .into_iter()
            .rev()
            .fold(body, |body, (pattern, scrutinee)| {
                self.case(scrutinee, vec![(pattern, body)])
            })
    }

    // ── Rewriting a placed body ──────────────────────────────────────────────

    /// How many times `body` names the local `name`, a mention of another local that shadows
    /// it left out. [`Generated::rewrite`] is what knows which those are, so `body` is
    /// rewritten to count them, and the names that took are given back.
    fn mentions(&self, body: &Expression, name: &Name) -> usize {
        let (serial, before) = (self.serial.get(), self.replaced.get());
        let unit = self.expression(ExpressionKind::Unit);
        let scope = Scope {
            replaced: Some((name, &unit)),
            ..Scope::default()
        };
        self.rewrite(body, &scope);
        self.serial.set(serial);

        self.replaced.get() - before
    }

    /// A name for one variable a placed body binds, which no other binder of the instance
    /// shares: `$` and a serial, then the name the class wrote — `$3$x`.
    ///
    /// A body is placed once for every part the walk meets, and a part's body is placed
    /// inside the one before it, so copies of one body would each bind the same spelling
    /// inside the others' scope. A name of its own for every binder means no generated binder
    /// is ever in the scope of another binding of the same name. The same name is bound in more
    /// than one place all the same, since the last part of the walk is copied at each mention of
    /// `combine`'s second parameter; those are sibling scopes.
    fn fresh(&self, original: &Name) -> Name {
        let serial = self.serial.get();
        self.serial.set(serial + 1);

        Name::new(format!("${}${}", serial, original))
    }

    /// `pattern` as a placed body binds it: every node carries the span of `derived`, and
    /// every variable is a fresh one, which `scope` now maps the written name to.
    fn bind_pattern(&self, pattern: &Pattern, scope: &mut Scope) -> Pattern {
        let kind = match &pattern.kind {
            PatternKind::Variable(name) => {
                let fresh = self.fresh(name);
                scope.rename(name, fresh.clone());
                PatternKind::Variable(fresh)
            }
            PatternKind::Constructor { ctor, args } => PatternKind::Constructor {
                ctor: ctor.clone(),
                args: args
                    .iter()
                    .map(|arg| self.bind_pattern(arg, scope))
                    .collect(),
            },
            PatternKind::Tuple(tuple) => {
                PatternKind::Tuple(tuple.map(|element| self.bind_pattern(element, scope)))
            }
            PatternKind::Hole(args) => PatternKind::Hole(
                args.iter()
                    .map(|arg| self.bind_pattern(arg, scope))
                    .collect(),
            ),
            PatternKind::Record(fields) => PatternKind::Record(
                fields
                    .iter()
                    .map(|field| PatternField {
                        label: field.label.clone(),
                        label_span: self.span,
                        pattern: self.bind_pattern(&field.pattern, scope),
                    })
                    .collect(),
            ),
            kind @ (PatternKind::Anything
            | PatternKind::Int(_)
            | PatternKind::Float(_)
            | PatternKind::Char(_)
            | PatternKind::String(_)
            | PatternKind::Unit) => kind.clone(),
        };

        self.pattern(kind)
    }

    /// `expression` as it is placed here: every node carries the span of `derived`, a
    /// local is the fresh name `scope` gives it, and a reference to the local `scope`
    /// replaces is the expression it replaces it with.
    fn rewrite(&self, expression: &Expression, scope: &Scope) -> Expression {
        let again = |expression: &Expression| self.rewrite(expression, scope);

        let kind = match &expression.kind {
            ExpressionKind::VarLocal(name) => match scope.replaced {
                Some((replaced, with)) if replaced == name => {
                    self.replaced.set(self.replaced.get() + 1);
                    return with.clone();
                }
                _ => ExpressionKind::VarLocal(scope.renamed(name)),
            },
            ExpressionKind::Apply(function, argument, form) => {
                ExpressionKind::Apply(Box::new(again(function)), Box::new(again(argument)), *form)
            }
            ExpressionKind::If(condition, then, otherwise) => ExpressionKind::If(
                Box::new(again(condition)),
                Box::new(again(then)),
                Box::new(again(otherwise)),
            ),
            ExpressionKind::Case(scrutinee, branches) => ExpressionKind::Case(
                Box::new(again(scrutinee)),
                branches
                    .iter()
                    .map(|branch| {
                        // A branch binds its own names, which shadow what the scope
                        // renames or replaces.
                        let mut inner = scope.clone();
                        let pattern = self.bind_pattern(&branch.pattern, &mut inner);
                        CaseBranch {
                            pattern,
                            expression: self.rewrite(&branch.expression, &inner),
                            span: self.span,
                            of_clause: branch.of_clause,
                        }
                    })
                    .collect(),
            ),
            // A `let` binds its names in all of its bindings and in its body at once,
            // so every name is renamed before any of them is rewritten.
            ExpressionKind::Let(bindings, body) => {
                let mut inner = scope.clone();
                let patterns: Vec<Option<Pattern>> = bindings
                    .iter()
                    .map(|binding| match binding {
                        LetBinding::Value(value) => {
                            let name = match value {
                                Value::Value { name, .. } | Value::TypedValue { name, .. } => name,
                            };
                            let fresh = self.fresh(name);
                            inner.rename(name, fresh);
                            None
                        }
                        LetBinding::Destructure { pattern, .. } => {
                            Some(self.bind_pattern(pattern, &mut inner))
                        }
                    })
                    .collect();

                let bindings = bindings
                    .iter()
                    .zip(patterns)
                    .map(|(binding, pattern)| match (binding, pattern) {
                        (LetBinding::Destructure { body, .. }, Some(pattern)) => {
                            LetBinding::Destructure {
                                pattern,
                                body: self.rewrite(body, &inner),
                                span: self.span,
                            }
                        }
                        (binding, _) => self.rewrite_let_value(binding, &inner),
                    })
                    .collect();

                ExpressionKind::Let(bindings, Box::new(self.rewrite(body, &inner)))
            }
            ExpressionKind::Lambda(parameter, body) => {
                let mut inner = scope.clone();
                let parameter = self.bind_pattern(parameter, &mut inner);
                ExpressionKind::Lambda(Box::new(parameter), Box::new(self.rewrite(body, &inner)))
            }
            ExpressionKind::Accessor(label, _) => {
                ExpressionKind::Accessor(label.clone(), self.span)
            }
            ExpressionKind::Access(record, label, _) => {
                ExpressionKind::Access(Box::new(again(record)), label.clone(), self.span)
            }
            ExpressionKind::Record(fields) => ExpressionKind::Record(
                fields
                    .iter()
                    .map(|field| self.rewrite_field(field, scope))
                    .collect(),
            ),
            ExpressionKind::Update(record, fields) => ExpressionKind::Update(
                Box::new(again(record)),
                fields
                    .iter()
                    .map(|field| self.rewrite_field(field, scope))
                    .collect(),
            ),
            ExpressionKind::Tuple(tuple) => ExpressionKind::Tuple(tuple.map(again)),
            kind @ (ExpressionKind::VarTopLevel(_)
            | ExpressionKind::VarKernel(_)
            | ExpressionKind::VarForeign(..)
            | ExpressionKind::VarConstructor(..)
            | ExpressionKind::Char(_)
            | ExpressionKind::String(_)
            | ExpressionKind::Int(_)
            | ExpressionKind::Float(_)
            | ExpressionKind::Unit
            | ExpressionKind::Hole) => kind.clone(),
        };

        self.expression(kind)
    }

    /// A value binding of a `let` as it is placed here, in `scope`, which already renames
    /// the binding's own name: its parameters are bound around its body as a branch's
    /// pattern is.
    fn rewrite_let_value(&self, binding: &LetBinding, scope: &Scope) -> LetBinding {
        let LetBinding::Value(value) = binding else {
            return binding.clone();
        };

        let mut inner = scope.clone();
        let value = match value {
            Value::Value {
                name,
                patterns,
                body,
                ..
            } => Value::Value {
                name: scope.renamed(name),
                patterns: patterns
                    .iter()
                    .map(|p| self.bind_pattern(p, &mut inner))
                    .collect(),
                body: self.rewrite(body, &inner),
                spans: self.span.into(),
            },
            Value::TypedValue {
                name,
                patterns,
                body,
                tpe,
                context,
                marked_unsafe,
                ..
            } => Value::TypedValue {
                name: scope.renamed(name),
                patterns: patterns
                    .iter()
                    .map(|(p, t)| (self.bind_pattern(p, &mut inner), t.clone()))
                    .collect(),
                body: self.rewrite(body, &inner),
                tpe: tpe.clone(),
                context: context.clone(),
                marked_unsafe: *marked_unsafe,
                spans: self.span.into(),
                annotation_span: self.span,
            },
        };

        LetBinding::Value(value)
    }

    fn rewrite_field(&self, field: &Field, scope: &Scope) -> Field {
        Field {
            label: field.label.clone(),
            label_span: self.span,
            value: self.rewrite(&field.value, scope),
        }
    }

    // ── Building code ────────────────────────────────────────────────────────

    fn expression(&self, kind: ExpressionKind) -> Expression {
        Expression::new(self.span, kind)
    }

    fn pattern(&self, kind: PatternKind) -> Pattern {
        Pattern::new(self.span, kind)
    }

    fn local(&self, name: &Name) -> Expression {
        self.expression(ExpressionKind::VarLocal(name.clone()))
    }

    fn local_str(&self, name: &str) -> Expression {
        self.local(&Name::new(name))
    }

    fn apply(&self, function: Expression, argument: Expression) -> Expression {
        self.expression(ExpressionKind::Apply(
            Box::new(function),
            Box::new(argument),
            ApplyForm::Call,
        ))
    }

    fn case(&self, scrutinee: Expression, branches: Vec<(Pattern, Expression)>) -> Expression {
        self.expression(ExpressionKind::Case(
            Box::new(scrutinee),
            branches
                .into_iter()
                .map(|(pattern, expression)| CaseBranch {
                    pattern,
                    expression,
                    span: self.span,
                    of_clause: false,
                })
                .collect(),
        ))
    }

    /// A reference to `member`, which the module declaring the class names the way it names
    /// any value of its own, and every other module the way it names an imported one.
    fn member_reference(&self, member: &Member) -> Expression {
        let name = self.class.sibling(&member.name);

        self.expression(if self.class_here {
            ExpressionKind::VarTopLevel(name)
        } else {
            ExpressionKind::VarForeign(name, self.class.package().clone(), member.tpe.clone())
        })
    }

    /// The `Position` of the `index`th alternative of the type: the constructor of
    /// `Basics.Position`, which is exposed to no module and so is named by its
    /// declaration, applied to the place as an `Int`.
    fn position(&self, index: usize) -> Expression {
        let position = scalars::POSITION.qual_name();
        let int = scalars::INT.qual_name();

        let constructor = self.expression(ExpressionKind::VarConstructor(
            position.sibling(&Name::new(scalars::POSITION.name)),
            Type::Arrow(
                Box::new(Type::Type(int, Vec::new())),
                Box::new(Type::Type(position, Vec::new())),
            ),
        ));
        // A place that does not fit an `Int` is a type with more constructors than a
        // module can declare.
        let place = i64::try_from(index).unwrap_or(i64::MAX);

        self.apply(constructor, self.expression(ExpressionKind::Int(place)))
    }

    /// The pattern for `alternative`, with each argument bound to the name of `names` or,
    /// with none, matching anything.
    fn alternative_pattern(&self, alternative: &Alternative, names: Option<&[Name]>) -> Pattern {
        let arguments: Vec<Pattern> = (0..alternative.arity)
            .map(|index| {
                self.pattern(match names.and_then(|names| names.get(index)) {
                    Some(name) => PatternKind::Variable(name.clone()),
                    None => PatternKind::Anything,
                })
            })
            .collect();

        match alternative.constructor {
            Some(constructor) => self.pattern(PatternKind::Constructor {
                ctor: constructor.clone(),
                args: arguments,
            }),
            None => match tuple_of(arguments) {
                Ok(tuple) => self.pattern(PatternKind::Tuple(tuple)),
                Err(_) => self.pattern(PatternKind::Unit),
            },
        }
    }
}

/// The patterns of `value` and its body, whichever form it was canonicalized as.
fn value_parts(value: &Value) -> (Vec<&Pattern>, &Expression) {
    match value {
        Value::Value { patterns, body, .. } => (patterns.iter().collect(), body),
        Value::TypedValue { patterns, body, .. } => {
            (patterns.iter().map(|(pattern, _)| pattern).collect(), body)
        }
    }
}

/// `items` as a tuple of two or three, or handed back when it is neither.
fn tuple_of<T>(mut items: Vec<T>) -> Result<Tuple<T>, Vec<T>> {
    match items.len() {
        2 | 3 => {
            let third = if items.len() == 3 { items.pop() } else { None };
            match (items.pop(), items.pop(), third) {
                (Some(second), Some(first), Some(third)) => Ok(Tuple::three(first, second, third)),
                (Some(second), Some(first), None) => Ok(Tuple::two(first, second)),
                _ => Err(Vec::new()),
            }
        }
        _ => Err(items),
    }
}
