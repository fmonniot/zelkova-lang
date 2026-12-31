//! Specialisation: which instance a use of a class member is, and which copy of a constrained
//! function a use needs, worked out once for the whole build.
//!
//! Every phase before this one reads a module. This one reads all of them, because a
//! constrained function is written in one module, used in another and answered by an
//! instance in a third, and none of the three can see what the others hold.
//! [`specialise`] is handed every checked module of a build and changes each [`Module`]
//! in place; nothing else about the build moves. A backend then reads the result. One IR
//! serves both targets ([`DEC-18` decision
//! 2](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#2--one-ir-serves-both-targets-and-javascript-is-written-first)),
//! so the pass is here and not in `zelkova_js`.
//!
//! # What it makes
//!
//! No dictionary is built or passed at run time
//! ([`DEC-2` decision 7](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-2.md#7--dictionaries-are-erased-by-specialisation-not-passed)).
//! A reference that carried obligations is rewritten to name the function that answers them:
//!
//! - **A class member** at a type whose instance has no context becomes
//!   [`ReferenceKind::InstanceMember`], a direct reference to that instance's binding, an
//!   ordinary declaration of the module that declares the instance.
//! - **A constrained function**, or a class member at a type whose instance has a context,
//!   becomes [`ReferenceKind::Specialised`]: a [`Specialisation`] of the module the reference
//!   is in, which is a copy of the declaration with its constrained variables at the ground
//!   types the reference gave them. Its body is read the same way, so the obligation on the
//!   declaration's own variable that the type checker discharged as given is, in the copy,
//!   one at a ground type, and its instance a lookup.
//!
//! Where an obligation's instance is found is [the lookup the type checker
//! did](crate::typer): the class and the name at the front of the type, with at most one
//! answer by [the head
//! rule](https://francois.monniot.eu/zelkova-lang/spec/type-classes.html#what-an-instance-is-declared-for). A superclass
//! needs nothing of its own. A use of `eq` inside a function constrained by `Comparable a`
//! asks for `Eq a`, which at a ground type is an instance like any other, and
//! `instance Comparable Colour` could not have been declared without it.
//!
//! # Where a copy goes, and why
//!
//! A specialisation is placed in **the module that uses it**. Its body calls the members of
//! an instance, and the instance may be declared by a module that *imports* the declaring
//! one: `Basics.min` at `App.Colour` calls a `compare` that `App` declares. Placed beside
//! `min`, the copy would make `Basics` import `App`, and the build's modules could no
//! longer be initialised in dependency order. The using module is downstream of everything
//! the copy mentions.
//!
//! The cost is a copy in each module that uses a key. Nothing a program can observe: a copy
//! of a function is code written twice, and for a binding with no parameters it is one
//! evaluation for each using module where [the chapter
//! says](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-with-no-parameters-is-evaluated-once)
//! "once", which changes work done and never an answer, a Zelkova value having no identity.
//! A reading of that promise that covers it is a `SPEC-` ticket to file, and not a design to
//! change here.
//!
//! A copy keeps the spans of the module that wrote it, which is not the module it is in:
//! [`Specialisation::origin`] names the one that did, so that a backend can say whose source
//! an error about the copy is a place in.
//!
//! A copy of a body written in another module names that module's values, so its
//! references are carried across: a [`TopLevel`](ReferenceKind::TopLevel) name of the
//! declaring module becomes a [`Foreign`](ReferenceKind::Foreign) one of the using module,
//! with the arity its declaration was written with, and a `Foreign` one that names the using
//! module itself becomes a `TopLevel`. A backend therefore needs the declaring module to make
//! such a value reachable even where its `exposing` list does not, which is
//! [`mentioned_by_copies`].
//!
//! # A member at a record
//!
//! A record is the head of no instance, so a class member at one has no instance's member to
//! resolve to. It resolves to a specialisation all the same, [`Subject::RecordMember`]: the
//! walk of the record, made by [`walk::build`] from the class's
//! [derivation](Module::derivations) and placed in the module that uses it, as a copy of a
//! constrained function is. Its key is the one record type, whose fields are in label order
//! whichever way the type was written, so two spellings of a record are one walk. The walk's
//! own references to the member are at the fields' types, and are resolved as any are,
//! including to the walk of a field that is itself a record.
//!
//! The derivation is looked up by the class and the member in the module that declares the
//! class. A class with none that checked, or whose derivation has no `combine`, or none of
//! `matched` where the member walks two values, is [`Error::NoDerivation`]. The type checker
//! has already refused an obligation at a record of a class that says nothing of how it is
//! derived, so reaching it means a derivation that did not check.
//!
//! # What a key is
//!
//! A specialisation is one declaration at one assignment of ground types to its **constrained**
//! variables ([`Specialisation::key`]). A variable with no constraint needs no copy, since
//! nothing a JavaScript module emits depends on it; two uses at one key in one module are one
//! specialisation. The assignment is found by matching the types the declaration's
//! [`context`](Declaration::context) is over against the ground ones the reference gave them.
//!
//! A member of an instance with a context is specialised at the ground types of the variables
//! its own context constrains. They are found by reading the member's declared type against
//! the type of the use, and not by reading the instance's head: the declared type is the one
//! the member's context is over, whatever the member's patterns do (`same = sameWrap` is no
//! exception).
//!
//! Only what the key is made of has to be a type. The instance a use asks for is found from
//! the name at the front of its type, so a use at `Phantom b`, which no one can make ground,
//! is the instance of `Phantom` all the same; and a variable with no constraint is not in the
//! key. A constrained variable that is still a variable is [`Error::NotGround`].
//!
//! Every constrained variable has a place in the key. A [`context`](Declaration::context) is
//! what an annotation, or an instance's head, wrote: each predicate is a class on one type
//! variable, and canonicalization has refused one on a variable the annotated type or the head
//! does not mention. A declaration's variables are rigid, so its type is the annotation's and
//! holds each of them, and the use of a constrained name carries one predicate for each of the
//! declaration's, in the same order. Reading one against the other therefore gives every
//! constrained variable a type. A variable it gives none is not a case with a meaning of its
//! own, and a body that fixed a constrained variable to a type is not one, since a rigid
//! variable does not allow it: it is the type checker and this pass disagreeing about a
//! declaration, and it is [`Error::Unmatched`].
//!
//! # The limit
//!
//! A constrained function that asks for itself at an ever larger type has no finite set of
//! specialisations. `f x = f (Box x)` under `Eq a` needs `f` at `Colour`, at `Box Colour`, at
//! `Box (Box Colour)`, without end
//! ([`DEC-24` decision 9](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-24.md#9--a-constrained-function-whose-specialisations-never-end-is-an-error)).
//! The pass reads one chain of specialisations to its end before the next, and a chain
//! that holds one declaration [`SPECIALISATION_LIMIT`] times is stopped and reported as
//! [`Error::Unbounded`], naming the declaration and the type it had reached, its unions
//! qualified as a mismatch qualifies them. The count is of
//! one declaration within one chain: a chain through a hundred different functions is a finite
//! set, and the same loop written through two functions is caught the same way.
//!
//! The first such chain stops the module's work: what was waiting to be read is dropped and
//! nothing new is found, because a loop that grows at two types has a leaf for each way down,
//! about 2^32 of them, and a build that has failed has no use for any. A declaration is
//! reported once, however many modules reach its limit.
//!
//! # A binding that depends on itself
//!
//! [A parameterless binding that depends on itself is an
//! error](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-may-not-depend-on-itself).
//! Canonicalization reports the cycles among declarations. One through an instance's binding
//! is [`Error::SelfDependency`], found here once every reference names its target, over what
//! each module's items mention ([`initialisation_items`] reads the same edges). The driver
//! hands this pass no module with an error, so a cycle canonicalization has reported is not
//! reported again. The cycles are looked for only in a build whose specialisations were all
//! found.
//!
//! Each module is read alone, which is enough: a reference in a module's item names an item
//! of that module or of one it imports, directly or through others, and imports make no
//! cycle. A copy of another module's code is an item of the module that uses it.
//!
//! # Order
//!
//! Specialisations are numbered in the order they were found, which is fixed by the order of
//! the modules and of what each holds: every module's declarations in name order, then its
//! instances in the order written. Nothing here iterates a hash table to produce an order,
//! so two runs over one unchanged build produce the same text.
//!
//! [`initialisation_items`] is the order a module's parameterless items are initialised in
//! once the new ones are among them. It reads what the items mention, through functions as
//! well as directly, because an instance's bindings are not in the dependency graph
//! canonicalization read: which of them a name reaches is a fact about types.

use std::collections::{BTreeSet, HashMap, HashSet};

use petgraph::algo::tarjan_scc;
use petgraph::graph::{DiGraph, NodeIndex};

use super::{
    Body, ClassDerivation, Declaration, Field, Instance, InstanceMember, Module, Predicate,
    Reference, ReferenceKind, Saturation, SubPattern, Subject, TermPattern, TermPatternKind,
    TypeBinder, TypedLetTerm, TypedTerm, TypedTermKind, walk,
};
use crate::canonical::HeadName;
use crate::name::{Name, QualName};
use crate::typer::{Type, TypeVariable, head_of, spelled_list};
use crate::{CheckedModule, ModuleName, PhaseError, SpanLabel};
use zelkova_syntax::position::NodeSpan;
use zelkova_syntax::tuple::Tuple;

/// How many times one declaration may appear in one chain of specialisations before the chain
/// is reported as having no end.
///
/// Generous on purpose: a type is nested this deep in no program anyone writes, and a legal
/// chain holds a declaration once for each level of the type it walks, so `show` at
/// `List (List (List Int))` holds it three times. The count is of one declaration, which is
/// why a program with more than this many constrained functions is not affected.
pub const SPECIALISATION_LIMIT: usize = 32;

// ── Errors ────────────────────────────────────────────────────────────────────

/// One binding of a cycle [`Error::SelfDependency`] reports.
#[derive(Debug, Clone, PartialEq)]
pub struct CycleMember {
    /// The declaration, or the member an instance binds, as the source names it.
    pub name: Name,
    /// What a message calls it: the name quoted, followed for an instance's member by the
    /// instance.
    pub described: String,
    /// Whether it takes a parameter. A cycle holds at least one member that does not.
    pub function: bool,
    /// The module it was written in.
    pub module: ModuleName,
    /// Where it was written, when that is in the file the error's labels point into.
    pub span: Option<NodeSpan>,
}

/// Why the specialisations of a build could not be found.
///
/// [`Unbounded`](Self::Unbounded) and [`SelfDependency`](Self::SelfDependency) are mistakes
/// in a program the type checker cannot see.
/// [`NotGround`](Self::NotGround) is a program it accepted whose use asks for a constrained
/// function at a type that is still a variable, one that has no copy to make. The others
/// are what is left if a module reaches this pass that the type checker did not accept, or
/// that it accepted and this pass reads differently, which nothing does today: a build with
/// an error never gets here. They are errors and not panics so that a caller holding one is
/// told which declaration it was reading.
#[derive(Debug, Clone, PartialEq)]
pub enum Error {
    /// A constrained declaration whose specialisations never end: it needs itself, directly
    /// or through other declarations, at a type larger each time.
    Unbounded {
        /// The declaration, as the source names it: a function, or the member an instance
        /// binds.
        declaration: Name,
        /// The ground types it had been reached at when the limit was: its
        /// [key](super::Specialisation::key).
        types: Vec<Type>,
        /// `types` as the note writes them: each union by its own name, unless two of
        /// those named share one, and then each by its module, as the package of the
        /// module the declaration was written in spells it.
        written: String,
        /// Where the declaration was written.
        span: NodeSpan,
        /// The module whose use began the chain.
        used_in: Name,
    },
    /// A parameterless binding that depends on itself through an instance's binding.
    SelfDependency {
        /// Every binding of the cycle, the parameterless ones first, then those written in
        /// the module the cycle was found in, then by name. The first is what the message
        /// is about, and is always parameterless.
        members: Vec<CycleMember>,
        /// The module whose bindings make the cycle.
        used_in: Name,
    },
    /// A use that asks for an instance of `class` at `tpe` and no instance of it is part of
    /// the build.
    NoInstance {
        class: Name,
        tpe: Type,
        /// The declaration the use was written in.
        within: Name,
        used_in: Name,
        span: NodeSpan,
    },
    /// A use of a constrained name whose constrained variable was still a type variable once
    /// the declaration it is in was specialised, so there is no key to copy at; or a use of a
    /// class member at a bare variable, which has no name to look an instance up by. A use at
    /// `Phantom b` is neither, whatever `b` is.
    NotGround {
        class: Name,
        tpe: Type,
        within: Name,
        used_in: Name,
        span: NodeSpan,
    },
    /// A use of a constrained name, or of a class member whose instance has a context, where
    /// a type variable the declaration constrains has nothing at the use to stand for it: the
    /// declaration's type, or the use's context, was not read the way the type checker built
    /// it, and there is no key to copy at.
    Unmatched {
        /// The class that constrains the variable.
        class: Name,
        /// The type the class is required of, as the declaration wrote it: the variable.
        tpe: Type,
        within: Name,
        used_in: Name,
        span: NodeSpan,
    },
    /// A use of a constrained name whose declaration, or whose instance's member, has no IR to
    /// copy: the type checker could not check it.
    NoDeclaration {
        name: Name,
        within: Name,
        used_in: Name,
        span: NodeSpan,
    },
    /// A use of a class member at a record type, where the class's derivation of the member
    /// has no checked bindings to walk the record with: the type checker accepted the use
    /// because the class says how it is derived, so the derivation is one it could not check.
    NoDerivation {
        class: Name,
        member: Name,
        tpe: Type,
        within: Name,
        used_in: Name,
        span: NodeSpan,
    },
}

impl PhaseError for Error {
    fn message(&self) -> String {
        match self {
            Error::Unbounded { declaration, .. } => format!(
                "`{}` needs itself at ever larger types, so it has no finite set of specialisations to compile",
                declaration.as_str()
            ),
            Error::SelfDependency { members, .. } => {
                // Two copies of one function are one name to a reader.
                let mut named: Vec<String> = Vec::new();
                for member in members {
                    let described = if member.function {
                        format!("the function {}", member.described)
                    } else {
                        member.described.clone()
                    };
                    if !named.contains(&described) {
                        named.push(described);
                    }
                }
                let last = named.pop().unwrap_or_default();
                match members.first() {
                    Some(first) if !named.is_empty() => format!(
                        "{} needs its own value before it has one: {} and {} depend on each other",
                        first.described,
                        named.join(", "),
                        last
                    ),
                    _ => format!("{last} is a parameterless binding whose value depends on itself"),
                }
            }
            Error::NoInstance {
                class, tpe, within, ..
            } => format!(
                "no instance of `{}` at `{}` was found for the use in `{}`",
                class.as_str(),
                tpe.written_with_letters(),
                within.as_str()
            ),
            Error::NotGround {
                class, tpe, within, ..
            } => format!(
                "the use of an instance of `{}` in `{}` is at `{}`, which is not a type yet",
                class.as_str(),
                within.as_str(),
                tpe.written_with_letters()
            ),
            Error::Unmatched {
                class, tpe, within, ..
            } => format!(
                "the use of an instance of `{}` in `{}` has no type for `{}`, which the declaration it uses constrains",
                class.as_str(),
                within.as_str(),
                tpe.written_with_letters()
            ),
            Error::NoDeclaration { name, within, .. } => format!(
                "`{}` has nothing to specialise, but `{}` uses it as a name that asks for an instance",
                name.as_str(),
                within.as_str()
            ),
            Error::NoDerivation {
                class,
                member,
                tpe,
                within,
                ..
            } => format!(
                "the derivation of `{}` in `{}` has no checked bindings to walk `{}` with, which the use in `{}` needs",
                member.as_str(),
                class.as_str(),
                tpe.written_with_letters(),
                within.as_str()
            ),
        }
    }

    fn notes(&self) -> Vec<String> {
        match self {
            Error::Unbounded {
                declaration,
                written,
                used_in,
                ..
            } => vec![
                format!(
                    "{} nested specialisations of `{}`, the limit, were reached at `{}`, while compiling `{}`",
                    SPECIALISATION_LIMIT,
                    declaration.as_str(),
                    written,
                    used_in.as_str()
                ),
                "a constrained function is compiled once for each type it is used at, so the types it is used at have to be finite".to_string(),
            ],
            Error::SelfDependency { members, used_in } => {
                let mut notes = Vec::new();
                for member in members.iter().filter(|member| member.span.is_none()) {
                    let note = format!(
                        "{} is written in `{}`",
                        member.described,
                        member.module.name().as_str()
                    );
                    if !notes.contains(&note) {
                        notes.push(note);
                    }
                }
                notes.push(format!("while compiling `{}`", used_in.as_str()));
                notes
            }
            Error::NoInstance { tpe, used_in, .. } => {
                let mut notes = vec![format!("while compiling `{}`", used_in.as_str())];
                if matches!(tpe, Type::Record(_)) {
                    notes.push(
                        "a record is walked by the derivation of its class, and this class has none to walk it with"
                            .to_string(),
                    );
                }
                notes
            }
            Error::NotGround { used_in, .. }
            | Error::NoDeclaration { used_in, .. }
            | Error::NoDerivation { used_in, .. } => {
                vec![format!("while compiling `{}`", used_in.as_str())]
            }
            Error::Unmatched { used_in, .. } => vec![
                format!("while compiling `{}`", used_in.as_str()),
                "the type checker accepted this use, so the mistake is the compiler's and not the program's".to_string(),
            ],
        }
    }

    fn labels(&self) -> Vec<SpanLabel> {
        let (span, message) = match self {
            Error::SelfDependency { members, .. } => return cycle_labels(members),
            Error::Unbounded { span, .. } => (span, "this declaration"),
            Error::NoInstance { span, .. }
            | Error::NotGround { span, .. }
            | Error::Unmatched { span, .. }
            | Error::NoDeclaration { span, .. }
            | Error::NoDerivation { span, .. } => (span, "this use"),
        };

        match span.span() {
            Some(span) => vec![SpanLabel {
                span,
                message: message.to_owned(),
                primary: true,
                file: None,
            }],
            None => Vec::new(),
        }
    }
}

/// A label on each binding of a cycle that was written in the file the error is about, the
/// first of them primary. Two copies of one binding are one label.
fn cycle_labels(members: &[CycleMember]) -> Vec<SpanLabel> {
    let mut labels: Vec<SpanLabel> = Vec::new();
    for member in members {
        let Some(span) = member.span.and_then(|span| span.span()) else {
            continue;
        };
        if labels.iter().any(|label| label.span == span) {
            continue;
        }

        let primary = labels.is_empty();
        let message = if members.len() == 1 {
            format!("{} refers to its own value here", member.described)
        } else if member.function {
            format!("the function {} is part of the cycle", member.described)
        } else if primary {
            format!(
                "{} depends on itself through what it mentions",
                member.described
            )
        } else {
            format!("{} is part of the cycle", member.described)
        };
        labels.push(SpanLabel {
            span,
            message,
            primary,
            file: None,
        });
    }
    labels
}

/// The errors one module of the build has, by the module the code that raised them was
/// written in: the module whose file the labels point into.
#[derive(Debug)]
pub struct ModuleErrors {
    pub module: ModuleName,
    pub errors: Vec<Error>,
}

// ── The pass ──────────────────────────────────────────────────────────────────

/// Find every specialisation `modules` need and resolve every reference that carried
/// obligations, in place.
///
/// `modules` is the whole of a build, or at least of one tree of it: a module is read
/// against the others by name, and what one of them refers to that is not here is
/// [`Error::NoDeclaration`] or [`Error::NoInstance`]. A build that emits a second tree holding
/// more modules passes all of them, once: what a module of the first tree holds does not
/// depend on the others, since a copy is made for the module that uses it and for none
/// other.
///
/// The roots are every declaration with no context and every member of an instance with no
/// context, in every module. The body of each is read, and each reference in it that
/// carries obligations is resolved at the types it is now at: to a member of an instance
/// directly, or to a specialisation of the module the body is in, which is read in its turn
/// if its key is new. See the module's documentation for what a key is and for the limit.
///
/// Once every reference is resolved, a parameterless binding that depends on itself through
/// an instance's binding is [`Error::SelfDependency`].
///
/// On `Err` nothing has been changed, and each error is in the bucket of the module its
/// labels point into, in the order the modules were handed in.
pub fn specialise(modules: &mut [&mut CheckedModule]) -> Result<(), Vec<ModuleErrors>> {
    let outcome = {
        let world = World::of(modules.iter().map(|module| &**module).collect());
        let mut outcome = world.read();
        // A reference that was not resolved says nothing of what it reaches, and a chain
        // that was stopped has left specialisations out.
        if outcome.errors.iter().all(Vec::is_empty) {
            world.cycles(&outcome.found, &mut outcome.errors);
        }
        outcome
    };

    if outcome.errors.iter().any(|errors| !errors.is_empty()) {
        return Err(outcome
            .errors
            .into_iter()
            .enumerate()
            .filter(|(_, errors)| !errors.is_empty())
            .map(|(index, errors)| ModuleErrors {
                module: modules[index].ir.name.clone(),
                errors,
            })
            .collect());
    }

    for (module, found) in modules.iter_mut().zip(outcome.found) {
        for (place, body) in found.roots {
            let declaration = match place {
                Place::Declaration(index) => module.ir.declarations.get_mut(index),
                Place::Member { instance, member } => module
                    .ir
                    .instances
                    .get_mut(instance)
                    .and_then(|instance| instance.members.get_mut(member)),
            };
            if let Some(declaration) = declaration {
                declaration.body = Some(body);
            }
        }
        module.ir.specialisations = found.specialisations;
    }

    Ok(())
}

/// What the pass reads: every module, and the three indexes it looks things up by.
struct World<'a> {
    modules: Vec<&'a CheckedModule>,
    /// A module's place in `modules`, by name.
    index: HashMap<ModuleName, usize>,
    /// Each module's declarations, by name, as a place in `ir.declarations`.
    declarations: Vec<HashMap<&'a Name, usize>>,
    /// The class each class member belongs to, by the member's qualified name. A member is a
    /// value of the module that declares its class.
    members: HashMap<QualName, QualName>,
    /// Every instance of the build, by class and the name at the front of its head: the
    /// module, and the place in that module's `ir.instances`.
    instances: HashMap<(QualName, HeadName), (usize, usize)>,
    /// Every checked derivation of the build, by class and member: the module, and the place
    /// in that module's `ir.derivations`.
    derivations: HashMap<(QualName, Name), (usize, usize)>,
}

/// What reading the build found: for each module, what to put back, and the errors.
struct Outcome {
    found: Vec<Found>,
    errors: Vec<Vec<Error>>,
}

/// What one module is given back.
#[derive(Default)]
struct Found {
    /// The body of each root, resolved.
    roots: Vec<(Place, Body)>,
    specialisations: Vec<super::Specialisation>,
}

/// Where a declaration is in a module.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Place {
    Declaration(usize),
    Member { instance: usize, member: usize },
}

/// Where a declaration to be copied is: the module, and the place in it.
#[derive(Debug, Clone, Copy)]
struct Location {
    module: usize,
    place: Place,
}

/// Where what a specialisation is a copy of comes from.
#[derive(Debug, Clone, Copy)]
enum Source {
    /// A declaration, or the member of an instance, to be copied.
    Declaration(Location),
    /// A class's derivation of a member, to make the walk of a record from: the module that
    /// declares the class, and the place in its `ir.derivations`.
    Walk { module: usize, derivation: usize },
}

impl Source {
    /// The module the code was written in, whose file an error about it points into.
    fn module(&self) -> usize {
        match self {
            Source::Declaration(location) => location.module,
            Source::Walk { module, .. } => *module,
        }
    }
}

/// A map from a type variable to the ground type it is at.
type Assignment = HashMap<TypeVariable, Type>;

impl<'a> World<'a> {
    fn of(modules: Vec<&'a CheckedModule>) -> World<'a> {
        let mut index = HashMap::new();
        let mut declarations = Vec::new();
        let mut members = HashMap::new();
        let mut instances = HashMap::new();
        let mut derivations = HashMap::new();

        for (position, module) in modules.iter().enumerate() {
            index.insert(module.ir.name.clone(), position);
            declarations.push(
                module
                    .ir
                    .declarations
                    .iter()
                    .enumerate()
                    .map(|(at, declaration)| (&declaration.name, at))
                    .collect(),
            );

            let name = &module.canonical.name;
            for (class_name, class) in &module.canonical.classes {
                let class_qualified = name.qualify_name(class_name);
                for member in &class.signature.members {
                    members.insert(name.qualify_name(&member.name), class_qualified.clone());
                }
            }

            for (at, instance) in module.ir.instances.iter().enumerate() {
                instances.insert(
                    (instance.class.clone(), instance.head_name.clone()),
                    (position, at),
                );
            }

            for (at, derivation) in module.ir.derivations.iter().enumerate() {
                derivations.insert(
                    (
                        module.ir.name.qualify_name(&derivation.class),
                        derivation.member.clone(),
                    ),
                    (position, at),
                );
            }
        }

        World {
            modules,
            index,
            declarations,
            members,
            instances,
            derivations,
        }
    }

    /// The module a name is declared in, as a place in `modules`.
    fn module_of(&self, name: &QualName) -> Option<usize> {
        self.index
            .get(&ModuleName::new(name.package().clone(), name.module_name()))
            .copied()
    }

    /// `types` as a message drawn in module `at` lists them: by the spellings that module
    /// was checked with, and those of the rest of its package.
    fn spelled(&self, at: usize, types: &[Type]) -> String {
        let module = self.modules[at];
        let spellings = module.spellings.clone().with_modules_of(
            module.ir.name.package(),
            self.modules.iter().map(|other| &other.ir.name),
        );
        spelled_list(types, &spellings)
    }

    /// The declaration at `location`.
    fn declaration(&self, location: Location) -> Option<&'a Declaration> {
        let module = self.modules.get(location.module)?;
        match location.place {
            Place::Declaration(index) => module.ir.declarations.get(index),
            Place::Member { instance, member } => {
                module.ir.instances.get(instance)?.members.get(member)
            }
        }
    }

    fn read(&self) -> Outcome {
        let mut found = Vec::new();
        let mut errors: Vec<Vec<Error>> = self.modules.iter().map(|_| Vec::new()).collect();

        for using in 0..self.modules.len() {
            found.push(self.read_module(using, &mut errors));
        }

        Outcome { found, errors }
    }

    /// [`Error::SelfDependency`] for each cycle of each module's items that holds a
    /// parameterless one, in the bucket of the module being read when it wrote a binding of
    /// the cycle, since the cycle would not exist without that one, and of the module that
    /// wrote the binding the message is about when every item is a copy. `found` is what
    /// [`read`](Self::read) found with no error.
    fn cycles(&self, found: &[Found], errors: &mut [Vec<Error>]) {
        for (using, found) in found.iter().enumerate() {
            let ir = &self.modules[using].ir;

            let mut items: Vec<(Item, &Declaration, &Body)> = Vec::new();
            for (place, body) in &found.roots {
                let item = match *place {
                    Place::Declaration(index) => Item::Declaration(index),
                    Place::Member { instance, member } => Item::InstanceMember { instance, member },
                };
                let location = Location {
                    module: using,
                    place: *place,
                };
                if let Some(declaration) = self.declaration(location) {
                    items.push((item, declaration, body));
                }
            }
            for (index, specialisation) in found.specialisations.iter().enumerate() {
                let declaration = &specialisation.declaration;
                if let Some(body) = &declaration.body {
                    items.push((Item::Specialisation(index), declaration, body));
                }
            }

            let mentions = mentions(&ir.name, &ir.instances, &items);

            let places: HashMap<Item, usize> = items
                .iter()
                .enumerate()
                .map(|(at, (item, _, _))| (*item, at))
                .collect();
            let mut graph: DiGraph<(), ()> = DiGraph::new();
            for _ in &items {
                graph.add_node(());
            }
            for (from, (item, _, _)) in items.iter().enumerate() {
                for to in mentions.get(item).into_iter().flatten() {
                    if let Some(&to) = places.get(to) {
                        graph.update_edge(NodeIndex::new(from), NodeIndex::new(to), ());
                    }
                }
            }

            for component in tarjan_scc(&graph) {
                let cyclic = match component.as_slice() {
                    [only] => graph.contains_edge(*only, *only),
                    _ => true,
                };
                let holds_binding = component
                    .iter()
                    .any(|at| items[at.index()].2.parameters.is_empty());
                if !(cyclic && holds_binding) {
                    continue;
                }

                let mut members: Vec<(usize, CycleMember)> = component
                    .into_iter()
                    .map(|at| {
                        let (item, declaration, body) = items[at.index()];
                        let (origin, described) = self.describe(using, item, declaration, found);
                        let member = CycleMember {
                            name: declaration.name.clone(),
                            described,
                            function: !body.parameters.is_empty(),
                            module: self.modules[origin].ir.name.clone(),
                            span: Some(declaration.spans.first()),
                        };
                        (origin, member)
                    })
                    .collect();
                members.sort_by(|(l_origin, l), (r_origin, r)| {
                    (
                        l.function,
                        *l_origin != using,
                        l.name.as_str(),
                        &l.described,
                    )
                        .cmp(&(
                            r.function,
                            *r_origin != using,
                            r.name.as_str(),
                            &r.described,
                        ))
                });

                let Some(&(first, _)) = members.first() else {
                    continue;
                };
                let file = if members.iter().any(|(origin, _)| *origin == using) {
                    using
                } else {
                    first
                };
                let error = Error::SelfDependency {
                    members: members
                        .into_iter()
                        .map(|(origin, mut member)| {
                            if origin != file {
                                member.span = None;
                            }
                            member
                        })
                        .collect(),
                    used_in: ir.name.name().clone(),
                };
                // A cycle of copies alone is made again in each module that uses them.
                let repeated = errors[file].iter().any(|seen| {
                    matches!(
                        (seen, &error),
                        (
                            Error::SelfDependency { members: a, .. },
                            Error::SelfDependency { members: b, .. },
                        ) if a.len() == b.len()
                            && a.iter().zip(b).all(|(a, b)| {
                                a.described == b.described && a.module == b.module
                            })
                    )
                });
                if !repeated {
                    errors[file].push(error);
                }
            }
        }
    }

    /// The module `item` of module `using` was written in, and what a message calls it.
    fn describe(
        &self,
        using: usize,
        item: Item,
        declaration: &Declaration,
        found: &Found,
    ) -> (usize, String) {
        let name = declaration.name.as_str();
        let of_instance = |module: usize, instance: usize| match self.modules[module]
            .ir
            .instances
            .get(instance)
        {
            Some(instance) => {
                let head = instance.head.written_with_letters();
                let head = match &instance.head {
                    Type::Adt(_, arguments) if !arguments.is_empty() => format!("({head})"),
                    _ => head,
                };
                format!(
                    "`{name}` of the instance `{} {head}`",
                    instance.class.unqualified_name().as_str()
                )
            }
            None => format!("`{name}`"),
        };

        match item {
            Item::Declaration(_) => (using, format!("`{name}`")),
            Item::InstanceMember { instance, .. } => (using, of_instance(using, instance)),
            Item::Specialisation(index) => {
                let specialisation = &found.specialisations[index];
                let origin = self
                    .index
                    .get(&specialisation.origin)
                    .copied()
                    .unwrap_or(using);
                let described = match &specialisation.of {
                    Subject::Declaration(_) => format!("`{name}`"),
                    Subject::InstanceMember { class, head, .. } => {
                        match self.instances.get(&(class.clone(), head.clone())) {
                            Some(&(module, instance)) => of_instance(module, instance),
                            None => format!("`{name}`"),
                        }
                    }
                    Subject::RecordMember { class, .. } => format!(
                        "`{name}` of `{}` at a record",
                        class.unqualified_name().as_str()
                    ),
                };
                (origin, described)
            }
        }
    }

    /// The roots of module `using`, and every specialisation they lead to.
    fn read_module(&self, using: usize, errors: &mut [Vec<Error>]) -> Found {
        let ir = &self.modules[using].ir;
        let mut used = Used::default();
        let mut found = Found::default();

        for (index, declaration) in ir.declarations.iter().enumerate() {
            if !declaration.context.is_empty() || declaration.body.is_none() {
                continue;
            }
            let location = Location {
                module: using,
                place: Place::Declaration(index),
            };
            if let Some(body) =
                self.read_body(using, location, declaration, None, &mut used, errors)
            {
                // Its marks are `build`'s, and stay: a declaration's self reference is the
                // same `TopLevel` name after as before.
                found.roots.push((location.place, body));
            }
        }

        for (instance_index, instance) in ir.instances.iter().enumerate() {
            if instance.rejected || !instance.context.is_empty() {
                continue;
            }
            for (member_index, member) in instance.members.iter().enumerate() {
                if !member.context.is_empty() || member.body.is_none() {
                    continue;
                }
                let location = Location {
                    module: using,
                    place: Place::Member {
                        instance: instance_index,
                        member: member_index,
                    },
                };
                if let Some(mut body) =
                    self.read_body(using, location, member, None, &mut used, errors)
                {
                    // `build` walks no member: which function a call in one reaches is
                    // known only now.
                    let own = ReferenceKind::InstanceMember(Box::new(InstanceMember {
                        module: ir.name.clone(),
                        class: instance.class.clone(),
                        head: instance.head_name.clone(),
                        member: member.name.clone(),
                        arity: member.arity,
                    }));
                    mark_self_calls(&mut body, &own);
                    found.roots.push((location.place, body));
                }
            }
        }

        // One chain at a time: the last found is read first, so a chain that never ends
        // reaches the limit along its own length and not after every sibling of every step.
        while let Some(index) = used.pending.pop() {
            let (source, assignment, key) = {
                let spec = &used.specs[index];
                (spec.source, spec.assignment.clone(), spec.key.clone())
            };
            let mut declaration = match source {
                Source::Declaration(location) => {
                    let Some(source) = self.declaration(location) else {
                        continue;
                    };
                    self.read_copy(
                        using,
                        location.module,
                        source,
                        &assignment,
                        Some(index),
                        &mut used,
                        errors,
                    )
                }
                // The walk is written as if in the module that declares the class, and read as
                // a copy of it is.
                Source::Walk { module, derivation } => {
                    let derivation = &self.modules[module].ir.derivations[derivation];
                    let class = self.modules[module].ir.name.qualify_name(&derivation.class);
                    let built = key
                        .first()
                        .and_then(|record| walk::build(&class, derivation, record));
                    match built {
                        Some(built) => self.read_copy(
                            using,
                            module,
                            &built,
                            &assignment,
                            Some(index),
                            &mut used,
                            errors,
                        ),
                        None => continue,
                    }
                }
            };
            // A copy's self tail calls are its calls to itself, which is this place in the
            // module's specialisations. What the code it copies marked, if anything, named
            // what it was copied from.
            if let Some(body) = declaration.as_mut().and_then(|copy| copy.body.as_mut()) {
                mark_self_calls(body, &ReferenceKind::Specialised(index));
            }
            used.specs[index].declaration = declaration;
        }

        found.specialisations = used
            .specs
            .into_iter()
            .filter_map(|spec| {
                Some(super::Specialisation {
                    origin: self.modules[spec.source.module()].ir.name.clone(),
                    of: spec.subject,
                    key: spec.key,
                    declaration: spec.declaration?,
                })
            })
            .collect();
        found
    }

    /// The body of `declaration`, with every reference that carried obligations resolved,
    /// for a root: nothing is assigned, and nothing is copied.
    fn read_body(
        &self,
        using: usize,
        location: Location,
        declaration: &Declaration,
        parent: Option<usize>,
        used: &mut Used,
        errors: &mut [Vec<Error>],
    ) -> Option<Body> {
        let body = declaration.body.as_ref()?;
        let assignment = Assignment::new();
        let mut reader = Reader {
            world: self,
            using,
            source: location.module,
            assignment: &assignment,
            within: &declaration.name,
            parent,
            used,
            errors,
        };
        Some(reader.body(body))
    }

    /// `source` copied for module `using` with `assignment` applied.
    #[allow(clippy::too_many_arguments)]
    fn read_copy(
        &self,
        using: usize,
        module: usize,
        source: &Declaration,
        assignment: &Assignment,
        parent: Option<usize>,
        used: &mut Used,
        errors: &mut [Vec<Error>],
    ) -> Option<Declaration> {
        let body = source.body.as_ref()?;
        let mut reader = Reader {
            world: self,
            using,
            source: module,
            assignment,
            within: &source.name,
            parent,
            used,
            errors,
        };
        let body = reader.body(body);

        Some(Declaration {
            name: source.name.clone(),
            arity: source.arity,
            tpe: apply(&source.tpe, assignment),
            context: Vec::new(),
            body: Some(body),
            spans: source.spans.clone(),
        })
    }
}

/// Mark the self tail calls of `body`, the body of the function a resolved reference of kind
/// `own` names: see the `tail` module.
fn mark_self_calls(body: &mut Body, own: &ReferenceKind) {
    super::tail::mark(body, |reference, _| reference.kind == *own);
}

/// The specialisations of the module being read.
#[derive(Default)]
struct Used {
    specs: Vec<Spec>,
    /// The specialisation at a key, by what it is a copy of.
    table: HashMap<(Subject, Vec<Type>), usize>,
    /// The specialisations found and not yet read, the last found on top.
    pending: Vec<usize>,
    /// Whether a chain of this module has reached the limit. The build has failed by then, so
    /// nothing more is found: see [`Reader::specialise`].
    stopped: bool,
}

/// A specialisation, from the moment it is found until its body has been read.
struct Spec {
    subject: Subject,
    /// Where what it is a copy of is.
    source: Source,
    key: Vec<Type>,
    assignment: Assignment,
    /// The specialisation whose body mentioned this one first, which is how the limit
    /// follows a chain back.
    parent: Option<usize>,
    /// How many arguments a direct call supplies, which a use that is a class member needs
    /// before the copy has been read.
    arity: usize,
    declaration: Option<Declaration>,
}

/// What an error about a specialisation names of what it is a copy of.
struct Written<'a> {
    name: &'a Name,
    span: NodeSpan,
    arity: usize,
}

// ── Reading a body ────────────────────────────────────────────────────────────

/// One declaration being copied: its body is rebuilt node by node, each type with the
/// assignment applied and each reference resolved.
struct Reader<'r, 'a> {
    world: &'r World<'a>,
    /// The module the copy is for.
    using: usize,
    /// The module the declaration was written in.
    source: usize,
    assignment: &'r Assignment,
    /// The declaration being read, which an error names.
    within: &'r Name,
    /// The specialisation being read, if it is one.
    parent: Option<usize>,
    used: &'r mut Used,
    errors: &'r mut [Vec<Error>],
}

impl Reader<'_, '_> {
    fn ty(&self, tpe: &Type) -> Type {
        apply(tpe, self.assignment)
    }

    fn binder(&self, binder: &TypeBinder) -> TypeBinder {
        TypeBinder {
            name: binder.name.clone(),
            tpe: self.ty(&binder.tpe),
        }
    }

    fn body(&mut self, body: &Body) -> Body {
        Body {
            parameters: body
                .parameters
                .iter()
                .map(|parameter| self.binder(parameter))
                .collect(),
            expression: self.term(&body.expression),
        }
    }

    fn term(&mut self, term: &TypedTerm) -> TypedTerm {
        let kind = match &term.kind {
            TypedTermKind::Int(value) => TypedTermKind::Int(*value),
            TypedTermKind::Char(value) => TypedTermKind::Char(*value),
            TypedTermKind::String(value) => TypedTermKind::String(value.clone()),
            TypedTermKind::Float(value) => TypedTermKind::Float(*value),
            TypedTermKind::Unit => TypedTermKind::Unit,
            TypedTermKind::Hole => TypedTermKind::Hole,
            TypedTermKind::Identifier { reference, context } => {
                return self.identifier(term, reference, context);
            }
            TypedTermKind::Apply { .. } => return self.application(term),
            TypedTermKind::Fun { param, body } => TypedTermKind::Fun {
                param: self.binder(param),
                body: Box::new(self.term(body)),
            },
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => TypedTermKind::If {
                cond: Box::new(self.term(cond)),
                true_branch: Box::new(self.term(true_branch)),
                false_branch: Box::new(self.term(false_branch)),
            },
            TypedTermKind::Let { groups, body } => TypedTermKind::Let {
                groups: groups
                    .iter()
                    .map(|group| {
                        group
                            .iter()
                            .map(|binding| TypedLetTerm {
                                binder: self.binder(&binding.binder),
                                annotation: binding.annotation,
                                value: self.term(&binding.value),
                            })
                            .collect()
                    })
                    .collect(),
                body: Box::new(self.term(body)),
            },
            TypedTermKind::Tuple(tuple) => TypedTermKind::Tuple(match tuple {
                Tuple::Two(a, b) => Tuple::two(self.term(a), self.term(b)),
                Tuple::Three(a, b, c) => Tuple::three(self.term(a), self.term(b), self.term(c)),
            }),
            TypedTermKind::Case {
                scrutinee,
                branches,
                form,
            } => TypedTermKind::Case {
                scrutinee: Box::new(self.term(scrutinee)),
                branches: branches
                    .iter()
                    .map(|(pattern, body)| (self.pattern(pattern), Box::new(self.term(body))))
                    .collect(),
                form: *form,
            },
            TypedTermKind::Record(fields) => TypedTermKind::Record(self.fields(fields)),
            TypedTermKind::Update { record, fields } => TypedTermKind::Update {
                record: Box::new(self.term(record)),
                fields: self.fields(fields),
            },
            TypedTermKind::Access {
                record,
                label,
                label_span,
            } => TypedTermKind::Access {
                record: Box::new(self.term(record)),
                label: label.clone(),
                label_span: *label_span,
            },
            TypedTermKind::Accessor { label, label_span } => TypedTermKind::Accessor {
                label: label.clone(),
                label_span: *label_span,
            },
        };

        TypedTerm {
            span: term.span,
            tpe: self.ty(&term.tpe),
            kind,
        }
    }

    fn fields(&mut self, fields: &[Field<TypedTerm>]) -> Vec<Field<TypedTerm>> {
        fields
            .iter()
            .map(|field| Field {
                label: field.label.clone(),
                label_span: field.label_span,
                value: self.term(&field.value),
            })
            .collect()
    }

    fn pattern(&self, pattern: &TermPattern) -> TermPattern {
        let kind = match &pattern.kind {
            TermPatternKind::Anything => TermPatternKind::Anything,
            TermPatternKind::Bind(name) => TermPatternKind::Bind(name.clone()),
            TermPatternKind::Unit => TermPatternKind::Unit,
            TermPatternKind::Literal { tpe, value } => TermPatternKind::Literal {
                tpe: self.ty(tpe),
                value: value.clone(),
            },
            TermPatternKind::Constructor {
                ctor,
                adt_args,
                args,
            } => TermPatternKind::Constructor {
                ctor: ctor.clone(),
                adt_args: adt_args.iter().map(|tpe| self.ty(tpe)).collect(),
                args: args.iter().map(|arg| self.sub_pattern(arg)).collect(),
            },
            TermPatternKind::Tuple { elements } => TermPatternKind::Tuple {
                elements: elements.map(|element| self.sub_pattern(element)),
            },
            TermPatternKind::Hole { args } => TermPatternKind::Hole {
                args: args.iter().map(|arg| self.sub_pattern(arg)).collect(),
            },
            TermPatternKind::Record { fields } => TermPatternKind::Record {
                fields: fields
                    .iter()
                    .map(|field| Field {
                        label: field.label.clone(),
                        label_span: field.label_span,
                        value: self.sub_pattern(&field.value),
                    })
                    .collect(),
            },
        };

        TermPattern {
            span: pattern.span,
            kind,
        }
    }

    fn sub_pattern(&self, sub: &SubPattern) -> SubPattern {
        SubPattern {
            tpe: self.ty(&sub.tpe),
            pattern: self.pattern(&sub.pattern),
        }
    }

    /// An application spine, rebuilt: the head, then each argument in the order written.
    ///
    /// A class member's reference was left unsaturated by the type checker, which knew no
    /// arity for it — a member is not a declaration of any module — so a head that resolves to
    /// one is where the spine's saturation is worked out: the node that supplies the member's
    /// last parameter is the direct call, as for any other declaration. Every other spine
    /// keeps the saturation it was given, and every node its self-tail-call mark.
    fn application(&mut self, term: &TypedTerm) -> TypedTerm {
        let mut spine = Vec::new();
        let mut head = term;
        while let TypedTermKind::Apply {
            fun,
            arg,
            saturation,
            self_tail_call,
            form,
        } = &head.kind
        {
            spine.push((head, arg.as_ref(), *saturation, *self_tail_call, *form));
            head = fun;
        }
        spine.reverse();

        let mut built = self.term(head);
        let member_arity = self.member_arity(&built);

        for (position, (node, argument, saturation, self_tail_call, form)) in
            spine.into_iter().enumerate()
        {
            let argument = self.term(argument);
            let saturation = match member_arity {
                Some(arity) if arity == position + 1 => Saturation::Saturated,
                Some(_) => Saturation::Partial,
                None => saturation,
            };
            built = TypedTerm {
                span: node.span,
                tpe: self.ty(&node.tpe),
                kind: TypedTermKind::Apply {
                    fun: Box::new(built),
                    arg: Box::new(argument),
                    saturation,
                    // Kept as it was: right for a declaration that is a root, whose self
                    // call is the same `TopLevel` name after as before. `read_module` works
                    // the marks out for an instance's member and for a copy, once every
                    // reference in it names the function it reaches.
                    self_tail_call,
                    // Kept as it was: a copy of a function holding a list literal is
                    // still a list literal, whatever reads its terms.
                    form,
                },
            };
        }

        built
    }

    /// The arity of the function `head` is, when it is a class member resolved.
    fn member_arity(&self, head: &TypedTerm) -> Option<usize> {
        let TypedTermKind::Identifier { reference, .. } = &head.kind else {
            return None;
        };
        match &reference.kind {
            ReferenceKind::InstanceMember(member) => Some(member.arity),
            ReferenceKind::Specialised(index) => {
                let spec = self.used.specs.get(*index)?;
                matches!(
                    spec.subject,
                    Subject::InstanceMember { .. } | Subject::RecordMember { .. }
                )
                .then_some(spec.arity)
            }
            _ => None,
        }
    }

    /// An error about a use, which is written in the module the code being read was written
    /// in: that module's file is the one the label points into.
    fn error(&mut self, error: Error) {
        self.errors[self.source].push(error);
    }

    fn used_in(&self) -> Name {
        self.world.modules[self.using].ir.name.name().clone()
    }

    /// A reference, and what it asks. One that asks nothing is carried across modules; one
    /// that does is resolved at the types it is now at.
    fn identifier(
        &mut self,
        term: &TypedTerm,
        reference: &Reference,
        context: &[Predicate],
    ) -> TypedTerm {
        let tpe = self.ty(&term.tpe);
        let span = term.span;

        if context.is_empty() {
            return TypedTerm {
                span,
                tpe,
                kind: TypedTermKind::Identifier {
                    reference: self.rebase(reference),
                    context: Vec::new(),
                },
            };
        }

        let ground: Vec<Predicate> = context
            .iter()
            .map(|predicate| Predicate {
                class: predicate.class.clone(),
                tpe: self.ty(&predicate.tpe),
            })
            .collect();

        let resolved = self.resolve(reference, &ground, &tpe, span);

        // A reference no obligation could be resolved for keeps its obligations, and an
        // error stands behind it, so the build that holds it writes nothing.
        let (reference, context) = match resolved {
            Some(kind) => (
                Reference {
                    name: reference.name.clone(),
                    kind,
                },
                Vec::new(),
            ),
            None => (self.rebase(reference), ground),
        };

        TypedTerm {
            span,
            tpe,
            kind: TypedTermKind::Identifier { reference, context },
        }
    }

    /// What a reference that asks for instances at `ground` is, once they are found.
    fn resolve(
        &mut self,
        reference: &Reference,
        ground: &[Predicate],
        use_tpe: &Type,
        span: NodeSpan,
    ) -> Option<ReferenceKind> {
        let name = match &reference.kind {
            ReferenceKind::TopLevel(name) | ReferenceKind::Foreign(name, _, _) => name,
            _ => {
                self.no_declaration(Name::new(reference.name.clone()), span);
                return None;
            }
        };

        match self.world.members.get(name) {
            Some(class) => self.resolve_member(name, class, ground, use_tpe, span),
            None => self.resolve_declaration(reference, name, ground, span),
        }
    }

    /// The types `assignment` gives the variables `context` is over, in the order they occur:
    /// a declaration's key. Only these variables matter, so a type that holds others, or none
    /// of them, is as good as any: what has to be a type is what the key is made of.
    ///
    /// A variable that is still a variable here, or still holds one, is [`Error::NotGround`]
    /// and `None`. A variable `assignment` has nothing for is [`Error::Unmatched`] and `None`:
    /// reading the declaration against the use binds every variable of the context (see
    /// *What a key is*), so one left over is a disagreement to report and not a variable to
    /// leave out of the key.
    fn bind(
        &mut self,
        context: &[Predicate],
        assignment: &Assignment,
        span: NodeSpan,
    ) -> Option<Vec<(TypeVariable, Type)>> {
        // The predicates in order and each one's variables in order: the order `constrained`
        // gives, with the predicate that names a variable at hand for an error about it.
        let mut bound: Vec<(TypeVariable, Type)> = Vec::new();
        // The predicate of the first variable that is not ground, for the error about it.
        let mut open: Option<&Predicate> = None;
        for predicate in context {
            for variable in constrained(std::slice::from_ref(predicate)) {
                if bound.iter().any(|(seen, _)| seen == &variable) {
                    continue;
                }
                let Some(tpe) = assignment.get(&variable) else {
                    self.unmatched(&predicate.class, &Type::Variable(variable), span);
                    return None;
                };
                if open.is_none() && !is_ground(tpe) {
                    open = Some(predicate);
                }
                bound.push((variable, tpe.clone()));
            }
        }

        if let Some(predicate) = open {
            let tpe = apply(&predicate.tpe, assignment);
            self.not_ground(&predicate.class, &tpe, span);
            return None;
        }
        Some(bound)
    }

    fn not_ground(&mut self, class: &QualName, tpe: &Type, span: NodeSpan) {
        let error = Error::NotGround {
            class: class.unqualified_name(),
            tpe: tpe.clone(),
            within: self.within.clone(),
            used_in: self.used_in(),
            span,
        };
        self.error(error);
    }

    fn unmatched(&mut self, class: &QualName, tpe: &Type, span: NodeSpan) {
        let error = Error::Unmatched {
            class: class.unqualified_name(),
            tpe: tpe.clone(),
            within: self.within.clone(),
            used_in: self.used_in(),
            span,
        };
        self.error(error);
    }

    fn no_declaration(&mut self, name: Name, span: NodeSpan) {
        let error = Error::NoDeclaration {
            name,
            within: self.within.clone(),
            used_in: self.used_in(),
            span,
        };
        self.error(error);
    }

    fn no_instance(&mut self, class: &QualName, tpe: &Type, span: NodeSpan) {
        let error = Error::NoInstance {
            class: class.unqualified_name(),
            tpe: tpe.clone(),
            within: self.within.clone(),
            used_in: self.used_in(),
            span,
        };
        self.error(error);
    }

    /// A class member at a type: the binding of the instance for the type's head, or a
    /// specialisation of it when the instance has a context.
    fn resolve_member(
        &mut self,
        member: &QualName,
        class: &QualName,
        ground: &[Predicate],
        use_tpe: &Type,
        span: NodeSpan,
    ) -> Option<ReferenceKind> {
        let predicate = ground
            .iter()
            .find(|predicate| &predicate.class == class)
            .or_else(|| ground.first())?;

        // A record is the head of no instance: a class that says how it is derived is walked
        // over its fields.
        if matches!(predicate.tpe, Type::Record(_)) {
            return self.resolve_record_member(member, class, &predicate.tpe, span);
        }

        // An instance is found by the name at the front of the type and nothing else, so the
        // rest of the type may still hold variables. A bare variable has no name to look up.
        let Some((head, _)) = head_of(&predicate.tpe) else {
            if matches!(predicate.tpe, Type::Variable(_)) {
                self.not_ground(class, &predicate.tpe, span);
            } else {
                self.no_instance(class, &predicate.tpe, span);
            }
            return None;
        };
        let Some(&(module, instance_index)) =
            self.world.instances.get(&(class.clone(), head.clone()))
        else {
            self.no_instance(class, &predicate.tpe, span);
            return None;
        };

        let ir = &self.world.modules[module].ir;
        let instance = &ir.instances[instance_index];
        let member_name = member.unqualified_name();
        let Some(member_index) = instance
            .members
            .iter()
            .position(|declaration| declaration.name == member_name)
        else {
            self.no_declaration(member_name, span);
            return None;
        };
        if instance.rejected {
            self.no_instance(class, &predicate.tpe, span);
            return None;
        }
        let declaration = &instance.members[member_index];

        if declaration.context.is_empty() {
            return Some(ReferenceKind::InstanceMember(Box::new(InstanceMember {
                module: ir.name.clone(),
                class: class.clone(),
                head,
                member: member_name,
                arity: declaration.arity,
            })));
        }

        // What each constrained variable of the member is at comes from the member's own
        // type read against the type of the use, and not from the instance's head: the
        // member's type is the type its context is over, whatever its patterns do
        // (`same = sameWrap` is no exception).
        let mut assignment = Assignment::new();
        // The answer is not read, for the reason it is not in `resolve_declaration`.
        match_type(&declaration.tpe, use_tpe, &mut assignment);
        let bound = self.bind(&declaration.context, &assignment, span)?;

        let subject = Subject::InstanceMember {
            class: class.clone(),
            head,
            member: member_name,
        };
        let location = Location {
            module,
            place: Place::Member {
                instance: instance_index,
                member: member_index,
            },
        };
        self.specialise(subject, location, declaration, bound)
            .map(ReferenceKind::Specialised)
    }

    /// A class member at a record type: the walk of the record, a specialisation made from
    /// the class's derivation of the member and keyed by the record type.
    ///
    /// The record type is a map in label order, so two spellings of one record are one key.
    fn resolve_record_member(
        &mut self,
        member: &QualName,
        class: &QualName,
        record: &Type,
        span: NodeSpan,
    ) -> Option<ReferenceKind> {
        let member_name = member.unqualified_name();
        let Some(&(module, index)) = self
            .world
            .derivations
            .get(&(class.clone(), member_name.clone()))
        else {
            self.no_instance(class, record, span);
            return None;
        };

        let derivation: &ClassDerivation = &self.world.modules[module].ir.derivations[index];
        let Some(arity) = walk::arity(derivation, record) else {
            let error = Error::NoDerivation {
                class: class.unqualified_name(),
                member: member_name,
                tpe: record.clone(),
                within: self.within.clone(),
                used_in: self.used_in(),
                span,
            };
            self.error(error);
            return None;
        };

        let subject = Subject::RecordMember {
            class: class.clone(),
            member: member_name.clone(),
        };
        self.specialise_source(
            subject,
            Source::Walk {
                module,
                derivation: index,
            },
            Written {
                name: &member_name,
                span: derivation.span,
                arity,
            },
            vec![record.clone()],
            Assignment::new(),
        )
        .map(ReferenceKind::Specialised)
    }

    /// A constrained function at the types its context was given: a specialisation of it.
    fn resolve_declaration(
        &mut self,
        reference: &Reference,
        name: &QualName,
        ground: &[Predicate],
        span: NodeSpan,
    ) -> Option<ReferenceKind> {
        let found = self.world.module_of(name).and_then(|module| {
            let at = *self.world.declarations[module].get(&name.unqualified_name())?;
            Some((module, at, &self.world.modules[module].ir.declarations[at]))
        });
        let Some((module, at, declaration)) = found else {
            self.no_declaration(name.unqualified_name(), span);
            return None;
        };

        // A name whose declaration asks nothing has nothing to copy, whatever its use carried.
        if declaration.context.is_empty() {
            return Some(self.rebase(reference).kind);
        }

        let mut assignment = Assignment::new();
        for (pattern, predicate) in declaration.context.iter().zip(ground) {
            // The answer is not read: a variable the match leaves without a type is what
            // `bind` reports, and a shape that does not match and still binds each variable
            // is a key all the same.
            match_type(&pattern.tpe, &predicate.tpe, &mut assignment);
        }
        let bound = self.bind(&declaration.context, &assignment, span)?;

        let location = Location {
            module,
            place: Place::Declaration(at),
        };
        self.specialise(
            Subject::Declaration(name.clone()),
            location,
            declaration,
            bound,
        )
        .map(ReferenceKind::Specialised)
    }

    /// The specialisation of `subject` at `bound`, found if it is new, or `None` when the
    /// chain it ends has reached the limit.
    fn specialise(
        &mut self,
        subject: Subject,
        location: Location,
        declaration: &Declaration,
        bound: Vec<(TypeVariable, Type)>,
    ) -> Option<usize> {
        let key: Vec<Type> = bound.iter().map(|(_, tpe)| tpe.clone()).collect();
        self.specialise_source(
            subject,
            Source::Declaration(location),
            Written {
                name: &declaration.name,
                span: declaration.spans.first(),
                arity: declaration.arity,
            },
            key,
            bound.into_iter().collect(),
        )
    }

    /// The specialisation of `subject` at `key`, found if it is new, or `None` when the chain
    /// it ends has reached the limit. `written` is what an error about it names.
    fn specialise_source(
        &mut self,
        subject: Subject,
        source: Source,
        written: Written,
        key: Vec<Type>,
        assignment: Assignment,
    ) -> Option<usize> {
        if let Some(&index) = self.used.table.get(&(subject.clone(), key.clone())) {
            return Some(index);
        }

        let mut occurrences = 0;
        let mut ancestor = self.parent;
        while let Some(index) = ancestor {
            let spec = &self.used.specs[index];
            if spec.subject == subject {
                occurrences += 1;
            }
            ancestor = spec.parent;
        }
        if occurrences >= SPECIALISATION_LIMIT {
            // The build has failed, and everything still waiting to be read could only add
            // more of the same: a loop that grows at two types is a tree of keys with a
            // leaf for each way down, 2^32 of them. So the module's work stops here.
            self.used.stopped = true;
            self.used.pending.clear();

            // The declaration is in its own module's file, and its span is that file's. One
            // declaration is one error, however many modules use it.
            let reported = self.errors[source.module()].iter().any(|error| {
                matches!(error, Error::Unbounded { declaration: reported, span, .. }
                    if reported == written.name && span.to_range() == written.span.to_range())
            });
            if !reported {
                let used_in = self.used_in();
                let spelled = self.world.spelled(source.module(), &key);
                self.errors[source.module()].push(Error::Unbounded {
                    declaration: written.name.clone(),
                    types: key,
                    written: spelled,
                    span: written.span,
                    used_in,
                });
            }
            return None;
        }
        if self.used.stopped {
            return None;
        }

        let index = self.used.specs.len();
        self.used
            .table
            .insert((subject.clone(), key.clone()), index);
        self.used.specs.push(Spec {
            subject,
            source,
            key,
            assignment,
            parent: self.parent,
            arity: written.arity,
            declaration: None,
        });
        self.used.pending.push(index);
        Some(index)
    }

    /// `reference` as it reads in the module the copy is for, when it was written in
    /// another.
    ///
    /// A name of the declaring module is the using module's import, with the arity its
    /// declaration was written with; a name of the using module that the declaring module
    /// imported is the using module's own.
    fn rebase(&self, reference: &Reference) -> Reference {
        let kind = match &reference.kind {
            ReferenceKind::TopLevel(name) if self.source != self.using => {
                let arity = self.world.declarations[self.source]
                    .get(&name.unqualified_name())
                    .map(|at| self.world.modules[self.source].ir.declarations[*at].arity)
                    .unwrap_or(0);
                ReferenceKind::Foreign(name.clone(), name.package().clone(), arity)
            }
            ReferenceKind::Foreign(name, _, _)
                if self.world.module_of(name) == Some(self.using) =>
            {
                ReferenceKind::TopLevel(name.clone())
            }
            other => other.clone(),
        };

        Reference {
            name: reference.name.clone(),
            kind,
        }
    }
}

// ── Types ─────────────────────────────────────────────────────────────────────

/// `tpe` with each variable `assignment` has a type for replaced by it.
fn apply(tpe: &Type, assignment: &Assignment) -> Type {
    if assignment.is_empty() {
        return tpe.clone();
    }

    match tpe {
        Type::Variable(variable) => assignment
            .get(variable)
            .cloned()
            .unwrap_or_else(|| tpe.clone()),
        Type::Literal(_) | Type::Unit => tpe.clone(),
        Type::Fun {
            param_tpe,
            return_tpe,
        } => Type::Fun {
            param_tpe: Box::new(apply(param_tpe, assignment)),
            return_tpe: Box::new(apply(return_tpe, assignment)),
        },
        Type::Tuple(tuple) => Type::Tuple(tuple.map(|element| apply(element, assignment))),
        Type::Adt(name, arguments) => Type::Adt(
            name.clone(),
            arguments
                .iter()
                .map(|argument| apply(argument, assignment))
                .collect(),
        ),
        Type::Record(fields) => Type::Record(
            fields
                .iter()
                .map(|(label, tpe)| (label.clone(), apply(tpe, assignment)))
                .collect(),
        ),
    }
}

/// Whether `tpe` holds no variable.
fn is_ground(tpe: &Type) -> bool {
    match tpe {
        Type::Variable(_) => false,
        Type::Literal(_) | Type::Unit => true,
        Type::Fun {
            param_tpe,
            return_tpe,
        } => is_ground(param_tpe) && is_ground(return_tpe),
        Type::Tuple(tuple) => tuple.iter().all(is_ground),
        Type::Adt(_, arguments) => arguments.iter().all(is_ground),
        Type::Record(fields) => fields.values().all(is_ground),
    }
}

/// Read `ground` against `pattern`, binding each variable of `pattern` to the type it meets
/// in `assignment`. Whether the two have the same shape.
///
/// A variable met twice must meet one type both times. What is bound before a mismatch stays
/// bound, which is why a caller that cares about the answer reads the whole of `pattern`.
fn match_type(pattern: &Type, ground: &Type, assignment: &mut Assignment) -> bool {
    match (pattern, ground) {
        (Type::Variable(variable), ground) => match assignment.get(variable) {
            Some(bound) => bound == ground,
            None => {
                assignment.insert(variable.clone(), ground.clone());
                true
            }
        },
        (Type::Literal(a), Type::Literal(b)) => a == b,
        (Type::Unit, Type::Unit) => true,
        (
            Type::Fun {
                param_tpe: a_param,
                return_tpe: a_return,
            },
            Type::Fun {
                param_tpe: b_param,
                return_tpe: b_return,
            },
        ) => {
            // Both halves are read even when the first mismatches, so the assignment holds
            // all that can be bound.
            let param = match_type(a_param, b_param, assignment);
            let result = match_type(a_return, b_return, assignment);
            param && result
        }
        (Type::Tuple(a), Type::Tuple(b)) => match (a, b) {
            (Tuple::Two(a1, a2), Tuple::Two(b1, b2)) => {
                let first = match_type(a1, b1, assignment);
                let second = match_type(a2, b2, assignment);
                first && second
            }
            (Tuple::Three(a1, a2, a3), Tuple::Three(b1, b2, b3)) => {
                let first = match_type(a1, b1, assignment);
                let second = match_type(a2, b2, assignment);
                let third = match_type(a3, b3, assignment);
                first && second && third
            }
            _ => false,
        },
        (Type::Adt(a_name, a_args), Type::Adt(b_name, b_args)) => {
            if a_name != b_name || a_args.len() != b_args.len() {
                return false;
            }
            let mut matched = true;
            for (a, b) in a_args.iter().zip(b_args) {
                matched &= match_type(a, b, assignment);
            }
            matched
        }
        (Type::Record(a), Type::Record(b)) => {
            if a.len() != b.len() || !a.keys().eq(b.keys()) {
                return false;
            }
            let mut matched = true;
            for (a, b) in a.values().zip(b.values()) {
                matched &= match_type(a, b, assignment);
            }
            matched
        }
        _ => false,
    }
}

/// The variables a context is over, each once, in the order they first occur.
fn constrained(context: &[Predicate]) -> Vec<TypeVariable> {
    fn collect(tpe: &Type, into: &mut Vec<TypeVariable>) {
        match tpe {
            Type::Variable(variable) => {
                if !into.contains(variable) {
                    into.push(variable.clone());
                }
            }
            Type::Literal(_) | Type::Unit => {}
            Type::Fun {
                param_tpe,
                return_tpe,
            } => {
                collect(param_tpe, into);
                collect(return_tpe, into);
            }
            Type::Tuple(tuple) => tuple.iter().for_each(|element| collect(element, into)),
            Type::Adt(_, arguments) => arguments
                .iter()
                .for_each(|argument| collect(argument, into)),
            Type::Record(fields) => fields.values().for_each(|field| collect(field, into)),
        }
    }

    let mut variables = Vec::new();
    for predicate in context {
        collect(&predicate.tpe, &mut variables);
    }
    variables
}

// ── What a module mentions ────────────────────────────────────────────────────

/// Every reference in `term`, in the order a reader meets them.
fn references<'a>(term: &'a TypedTerm, into: &mut Vec<&'a Reference>) {
    match &term.kind {
        TypedTermKind::Identifier { reference, .. } => into.push(reference),
        TypedTermKind::Apply { fun, arg, .. } => {
            references(fun, into);
            references(arg, into);
        }
        TypedTermKind::Fun { body, .. } => references(body, into),
        TypedTermKind::If {
            cond,
            true_branch,
            false_branch,
        } => {
            references(cond, into);
            references(true_branch, into);
            references(false_branch, into);
        }
        TypedTermKind::Let { groups, body } => {
            groups
                .iter()
                .flatten()
                .for_each(|binding| references(&binding.value, into));
            references(body, into);
        }
        TypedTermKind::Tuple(tuple) => tuple.iter().for_each(|element| references(element, into)),
        TypedTermKind::Case {
            scrutinee,
            branches,
            ..
        } => {
            references(scrutinee, into);
            for (_, body) in branches {
                references(body, into);
            }
        }
        TypedTermKind::Record(fields) => fields
            .iter()
            .for_each(|field| references(&field.value, into)),
        TypedTermKind::Update { record, fields } => {
            references(record, into);
            fields
                .iter()
                .for_each(|field| references(&field.value, into));
        }
        TypedTermKind::Access { record, .. } => references(record, into),
        TypedTermKind::Int(_)
        | TypedTermKind::Char(_)
        | TypedTermKind::String(_)
        | TypedTermKind::Float(_)
        | TypedTermKind::Unit
        | TypedTermKind::Hole
        | TypedTermKind::Accessor { .. } => {}
    }
}

/// The values of `module` that a copy of its code, placed in another module, names: the
/// declarations its constrained declarations and the bindings of its instances mention.
///
/// A copy is made from what was written in `module`, and it can name a value `module` does
/// not expose — `exposing` is a rule about what another module's source may write, and
/// canonicalization enforces it whatever this returns. So a backend that makes each copy
/// reachable exports these as well as what the header lists. A constrained declaration
/// has no function under its own name, so it is never in the answer; the instance bindings
/// of a module are every one of its instances', whether or not the instance has a context,
/// since a binding that is not copied is not harmed by being named. A derivation's bindings
/// are placed in the instances that derive them, so they are among those.
///
/// Sorted by name.
pub fn mentioned_by_copies(module: &Module) -> Vec<Name> {
    let emitted: HashSet<&Name> = module
        .declarations
        .iter()
        .filter(|declaration| declaration.context.is_empty() && declaration.body.is_some())
        .map(|declaration| &declaration.name)
        .collect();

    let constrained = module
        .declarations
        .iter()
        .filter(|declaration| !declaration.context.is_empty());
    let bindings = module
        .instances
        .iter()
        .flat_map(|instance| instance.members.iter());

    let mut bodies: Vec<&Body> = constrained
        .chain(bindings)
        .filter_map(|declaration| declaration.body.as_ref())
        .collect();
    // The walk of a record places the bindings of a class's derivation in the module that
    // uses it.
    bodies.extend(
        module
            .derivations
            .iter()
            .flat_map(|derivation| &derivation.bindings)
            .map(|binding| &binding.body),
    );

    let mut found = BTreeSet::new();
    for body in bodies {
        let mut mentioned = Vec::new();
        references(&body.expression, &mut mentioned);

        for reference in mentioned {
            if let ReferenceKind::TopLevel(name) = &reference.kind {
                let name = name.unqualified_name();
                if emitted.contains(&name) {
                    found.insert(name);
                }
            }
        }
    }

    found.into_iter().collect()
}

// ── Initialisation order ──────────────────────────────────────────────────────

/// One thing a module emits under a name of its own: where it is, in the module.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Item {
    /// A declaration: a place in [`Module::declarations`].
    Declaration(usize),
    /// A member of an instance that has no context.
    InstanceMember { instance: usize, member: usize },
    /// A specialisation: a place in [`Module::specialisations`].
    Specialisation(usize),
}

/// What each of `items`, the items of the module `name`, mentions that is another of them,
/// in the order a reader meets it. `items` holds each item beside its declaration and the
/// body it is emitted with, whose references have been resolved.
fn mentions(
    name: &ModuleName,
    instances: &[Instance],
    items: &[(Item, &Declaration, &Body)],
) -> HashMap<Item, Vec<Item>> {
    let mut declarations: HashMap<&Name, Item> = HashMap::new();
    let mut members: HashMap<(&QualName, &HeadName, &Name), Item> = HashMap::new();
    let mut specialisations: HashSet<usize> = HashSet::new();
    for (item, declaration, _) in items {
        match *item {
            Item::Declaration(_) => {
                declarations.insert(&declaration.name, *item);
            }
            Item::InstanceMember { instance, .. } => {
                if let Some(instance) = instances.get(instance) {
                    members.insert(
                        (&instance.class, &instance.head_name, &declaration.name),
                        *item,
                    );
                }
            }
            Item::Specialisation(index) => {
                specialisations.insert(index);
            }
        }
    }

    items
        .iter()
        .map(|(item, _, body)| {
            let mut found = Vec::new();
            references(&body.expression, &mut found);
            let reached = found
                .into_iter()
                .filter_map(|reference| match &reference.kind {
                    ReferenceKind::TopLevel(name) => {
                        declarations.get(&name.unqualified_name()).copied()
                    }
                    ReferenceKind::Specialised(index) => specialisations
                        .contains(index)
                        .then_some(Item::Specialisation(*index)),
                    ReferenceKind::InstanceMember(member) if &member.module == name => members
                        .get(&(&member.class, &member.head, &member.member))
                        .copied(),
                    _ => None,
                })
                .collect();
            (*item, reached)
        })
        .collect()
}

/// The items of `module` that take no parameter, in the order they must be initialised: each
/// only after every parameterless item it depends on, directly or through a function it
/// mentions.
///
/// [`Module::initialisation_order`] is that order for the declarations alone, and is where
/// this starts: every declaration in it keeps its place, and the others follow in the order
/// they were found, each placed after what it depends on. An instance's bindings are not in
/// the graph that order was computed from, since which instance a name reaches is a fact
/// about types; and a specialisation was not there to be found. So this reads what each item
/// mentions in the IR, now that every mention names its target, and puts what a parameterless
/// item reaches ahead of it. An item in a cycle is placed once and the cycle is left as it
/// is, in name order: canonicalization rejects a cycle of declarations and [`specialise`] one
/// through an instance's binding, so a module that has one is not emitted.
///
/// A module that holds no instance member and no specialisation gets exactly
/// [`Module::initialisation_order`], as [`Item::Declaration`]s.
pub fn initialisation_items(module: &Module) -> Vec<Item> {
    let mut items: Vec<(Item, &Declaration, &Body)> = Vec::new();
    let mut declarations: HashMap<Name, Item> = HashMap::new();

    for (index, declaration) in module.declarations.iter().enumerate() {
        if let (true, Some(body)) = (declaration.context.is_empty(), &declaration.body) {
            let item = Item::Declaration(index);
            declarations.insert(declaration.name.clone(), item);
            items.push((item, declaration, body));
        }
    }

    for (instance_index, instance) in module.instances.iter().enumerate() {
        if instance.rejected || !instance.context.is_empty() {
            continue;
        }
        for (member_index, member) in instance.members.iter().enumerate() {
            if let (true, Some(body)) = (member.context.is_empty(), &member.body) {
                let item = Item::InstanceMember {
                    instance: instance_index,
                    member: member_index,
                };
                items.push((item, member, body));
            }
        }
    }

    for (index, specialisation) in module.specialisations.iter().enumerate() {
        let declaration = &specialisation.declaration;
        if let Some(body) = &declaration.body {
            items.push((Item::Specialisation(index), declaration, body));
        }
    }

    let mentions = mentions(&module.name, &module.instances, &items);
    let constants: HashSet<Item> = items
        .iter()
        .filter(|(_, _, body)| body.parameters.is_empty())
        .map(|(item, _, _)| *item)
        .collect();

    // The parameterless items an item reaches, through functions and not through another
    // parameterless item, whose own dependencies are placed when it is.
    let dependencies = |item: Item| -> Vec<Item> {
        let mut seen = HashSet::from([item]);
        let mut reached = Vec::new();
        let mut pending: Vec<Item> = mentions
            .get(&item)
            .map(|mentioned| mentioned.iter().rev().copied().collect())
            .unwrap_or_default();

        while let Some(next) = pending.pop() {
            if !seen.insert(next) {
                continue;
            }
            if constants.contains(&next) {
                reached.push(next);
            } else if let Some(mentioned) = mentions.get(&next) {
                pending.extend(mentioned.iter().rev().copied());
            }
        }
        reached
    };

    let mut sequence: Vec<Item> = module
        .initialisation_order
        .iter()
        .filter_map(|name| declarations.get(name).copied())
        .filter(|item| constants.contains(item))
        .collect();
    let placed: HashSet<Item> = sequence.iter().copied().collect();
    sequence.extend(
        items
            .iter()
            .map(|(item, _, _)| *item)
            .filter(|item| constants.contains(item) && !placed.contains(item)),
    );

    let mut order = Vec::new();
    let mut started: HashSet<Item> = HashSet::new();
    for root in sequence {
        if !started.insert(root) {
            continue;
        }
        let mut stack = vec![(root, dependencies(root).into_iter())];

        while let Some((current, remaining)) = stack.last_mut() {
            let current = *current;

            match remaining.next() {
                Some(dependency) => {
                    if started.insert(dependency) {
                        stack.push((dependency, dependencies(dependency).into_iter()));
                    }
                }
                None => {
                    order.push(current);
                    stack.pop();
                }
            }
        }
    }

    order
}
