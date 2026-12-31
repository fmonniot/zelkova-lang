//! The exhaustiveness checker: does every `case`, and every declaration's clauses, cover
//! the type it matches?
//!
//! [Patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#a-pattern-that-can-fail-and-one-that-cannot)
//! is the rule. A pattern need not be irrefutable; the patterns in a position have to
//! **cover** the type between them. [`check`] holds two positions to it: a `case` the
//! source wrote, by its branches, and a binding with parameters, by its clauses.
//!
//! A binding of one clause has its patterns on the [`Value`] itself. One of several is
//! canonicalized into a `case` over its parameters (`clauses_body` in `canonical/mod.rs`),
//! whose branches are marked as clauses (`CaseBranch::of_clause`). That `case` is read for
//! the clauses' patterns, one per parameter ([`CaseBranch::clause_patterns`]), and is not
//! checked as a `case`: the source has none there, so the error speaks of the clauses
//! ([`Position::Clauses`]) and writes a missing value as a clause's parameters would be.
//!
//! # The algorithm
//!
//! Maranget's usefulness check, in the form that answers with a value nothing matches
//! (*Warnings for pattern matching*, 2007). A `case`'s branches are the rows of a
//! matrix, one column wide, and a binding's clauses are the rows of one with a column per
//! parameter. `Checker::uncovered` asks which vectors of values no row matches. It looks at the first column, and what it finds there decides which of
//! four moves it makes:
//!
//! - **a union constructor.** When the column names every constructor of the union
//!   between its rows, each constructor is tried in turn: the rows that name it, and the
//!   rows with a wildcard in front, are *specialised* — the constructor's arguments
//!   replace the column, a wildcard row gaining one wildcard per argument — and the
//!   question is asked again of the wider, shorter matrix. When some constructor is
//!   named by no row, only the rows with a wildcard in front can match a value built by
//!   it, so the question is asked of those alone, and an answer to it is an answer here,
//!   with each missing constructor in front.
//! - **a tuple, the unit pattern or a record.** Each has one shape, so there is nothing
//!   to be missing at this column and it is always specialised. A tuple's arity is the
//!   tuple's. A record is the set of labels the column's patterns name between them; a
//!   field a row does not name counts as covered, as the
//!   [record chapter](https://francois.monniot.eu/zelkova-lang/spec/records.html#record-patterns) says, so that row
//!   has a wildcard in that position.
//! - **a literal.** No finite set of literals covers a type, so a literal is a
//!   constructor of a signature that is never complete: only the rows with a wildcard
//!   in front count, and the value that nothing matches is `_`.
//! - **nothing but wildcards and variables.** The column is dropped.
//!
//! A pattern that is a variable is a wildcard here; a record pattern is refutable
//! exactly when one of its entries is, because specialising it asks about each entry.
//! A `case` that has no branch at all, which the grammar does not produce, is asked about
//! with an empty matrix and is uncovered.
//!
//! The vectors it answers with are witnesses, which is what makes the error name
//! `Off` rather than say a branch is missing. Where a signature is incomplete there is
//! one per missing constructor, each beside the first witness the rest of the row has;
//! where it is complete, the witnesses are those of the first constructor that has any.
//!
//! # What the checker reads a union from
//!
//! A constructor pattern carries its [`TypeConstructor`] and so the qualified name of its
//! union, but not the union's other constructors. Those come from the module's own
//! [`Module::types`](crate::canonical::Module::types) and from the
//! [`Interface`]s it was checked against, keyed by the declaration they belong to, as the
//! typer's `Translation` keys them. An interface's union is its whole declaration
//! ([`Interface::declared_unions`]), so `List`, which an importer cannot name a constructor
//! of, has the two a list pattern is read as: `[]` and `first :: rest` are the constructor
//! patterns `Nil` and `Cons`, and cover the type between them as any two do.
//!
//! A missing constructor is written as the module can write it, which
//! [`Module::constructor_spellings`](crate::canonical::Module::constructor_spellings)
//! says: `Node` where that name resolves to it, `L.Node` where only an import's
//! qualifier reaches it. One that nothing reaches is written by its own name.
//!
//! # What it declines to say
//!
//! A `case`, or a binding's clauses, is skipped and reports nothing when its patterns
//! cannot be read as the rule needs them: a constructor that did not resolve ([`PatternKind::Hole`], whose
//! own error has been reported), a union that is not in reach, a column whose patterns
//! are of different kinds, and a constructor pattern whose argument count is not the
//! count its constructor was declared with. Canonicalization rejects the last
//! (`Error::ConstructorArityMismatch`) and hands over a hole, so only a hand-built tree
//! holds one; the checker must not guess which constructor's arguments a short or long
//! pattern stands for, and neither index past a list nor invent a wildcard. [`check`]
//! does not know what the typer said: the caller drops a finding in a declaration the
//! typer rejected, so that an ill-typed `case` or clause is left to that error
//! (`check_module_recovering`).
use std::collections::{HashMap, HashSet};
use std::fmt;

use zelkova_syntax::position::NodeSpan;

use super::canonical::{
    CaseBranch, Expression, ExpressionKind, LetBinding, Module, Pattern, PatternField, PatternKind,
    TypeConstructor, UnionType, Value,
};
use super::name::{Name, QualName};
use super::{Interface, PhaseError, SpanLabel, scalars};

/// A `case` expression, or a binding with parameters, whose patterns do not cover every
/// value that can arrive there.
#[derive(Debug, PartialEq)]
pub enum Error {
    NonExhaustiveMatch {
        /// The declaration the patterns were written in: a value of the module, a member
        /// an instance binds, or a binding of a derivation. For a function a `let` binds
        /// it is the declaration around the `let`.
        value: Name,
        /// Which patterns they are.
        position: Position,
        /// Where they were written. For a `case`, from its keyword to the end of its last
        /// branch. For a binding of one clause, its parameters. For one of several
        /// clauses, from the first clause's first parameter to the end of the last clause.
        span: NodeSpan,
        /// Patterns, written as the source would write them, that nothing matches:
        /// `Off`, `Circle _`, `(On, _)` for a `case`, and `next Off`, `pick On (Circle _)`
        /// for a binding's clauses. A constructor is named as the module can name it
        /// (`L.Node _ _`); one it cannot name, an opaque type's, by its own name. A
        /// position nothing constrains is `_`, which is also all that can be said of the
        /// values a literal pattern leaves out. Never empty.
        missing: Vec<String>,
    },
}

/// What the patterns of an [`Error::NonExhaustiveMatch`] belong to.
#[derive(Debug, Clone, PartialEq)]
pub enum Position {
    /// The branches of a `case … of`.
    Case,
    /// The clauses of the binding `name`, which has `parameters` parameters and
    /// `clauses` clauses.
    Clauses {
        name: Name,
        parameters: usize,
        clauses: usize,
        owner: Owner,
    },
}

/// Where a binding with parameters stands.
#[derive(Debug, Clone, PartialEq)]
pub enum Owner {
    /// At the top level of the module.
    Module,
    /// In a `let`.
    Let,
    /// In the body of this instance, written as its head line is.
    Instance(String),
    /// In the derivation of this member.
    Derivation(Name),
}

impl PhaseError for Error {
    fn message(&self) -> String {
        match self {
            Error::NonExhaustiveMatch {
                value, position, ..
            } => match position {
                Position::Case => format!(
                    "the `case` expression in `{}` does not cover every value of the type it matches",
                    value
                ),
                Position::Clauses {
                    name,
                    clauses,
                    owner,
                    ..
                } => {
                    let binding = match owner {
                        Owner::Let => format!("`{}`, bound in `{}`,", name, value),
                        _ => format!("`{}`", name),
                    };
                    if *clauses == 1 {
                        format!(
                            "the only clause of {} does not cover every value it can be called with",
                            binding
                        )
                    } else {
                        format!(
                            "the clauses of {} do not cover every value it can be called with",
                            binding
                        )
                    }
                }
            },
        }
    }

    fn notes(&self) -> Vec<String> {
        match self {
            Error::NonExhaustiveMatch {
                position: Position::Case,
                missing,
                ..
            } => vec![
                format!("no branch matches: {}", missing.join(", ")),
                "add a branch for what is missing, or a branch that matches anything, like `_ -> …`"
                    .to_owned(),
            ],
            Error::NonExhaustiveMatch {
                position:
                    Position::Clauses {
                        name,
                        parameters,
                        owner,
                        ..
                    },
                missing,
                ..
            } => {
                let mut notes = Vec::new();
                match owner {
                    Owner::Module | Owner::Let => {}
                    Owner::Instance(instance) => notes.push(format!(
                        "in the binding of `{}` in the instance `{}`",
                        name, instance
                    )),
                    Owner::Derivation(member) => notes.push(format!(
                        "in the binding `{}` of the derivation of `{}`",
                        name, member
                    )),
                }
                notes.push(format!("no clause matches: {}", missing.join(", ")));
                notes.push(match owner {
                    Owner::Module | Owner::Let => format!(
                        "add a clause for what is missing, or a clause that matches anything, like `{}{} = …`",
                        name,
                        " _".repeat(*parameters)
                    ),
                    // A second clause there is an error of its own.
                    Owner::Instance(_) | Owner::Derivation(_) => format!(
                        "`{}` has one clause here, so name what it is given and match on it with a `case` in the body",
                        name
                    ),
                });
                notes
            }
        }
    }

    fn labels(&self) -> Vec<SpanLabel> {
        match self {
            Error::NonExhaustiveMatch { position, span, .. } => span
                .span()
                .map(|span| SpanLabel {
                    span,
                    message: match position {
                        Position::Case => "some values reach no branch",
                        Position::Clauses { .. } => "some values match no clause",
                    }
                    .to_owned(),
                    primary: true,
                    file: None,
                })
                .into_iter()
                .collect(),
        }
    }
}

/// Verify that every `case` expression in `module` covers the type it matches, and that
/// the clauses of every binding with parameters cover their types between them.
///
/// `interfaces` is what `module` was canonicalized against: a constructor pattern names
/// a union that an import may have declared, and that union's other constructors are
/// what the pattern is measured against. An opaque union's are read from the declaration
/// its interface carries beside it ([`Interface::declared_unions`]), because a pattern
/// can reach constructors no program can name: the `Nil` and `Cons` a list pattern is
/// read as ([`DEC-30`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-30.md)). Every declaration with a body is read — the
/// module's values, the bindings of a written instance and the bindings of a class's
/// derivations. A derived instance's bindings are generated out of those derivations, so
/// they are not read a second time. One error does not hide the next: every
/// one is reported, in the order its declaration was written, a binding's clauses before
/// what their bodies hold, and then in the order the `case`s were.
pub fn check(module: &Module, interfaces: &HashMap<Name, Interface>) -> Result<(), Vec<Error>> {
    let mut unions: HashMap<QualName, &UnionType> = HashMap::new();
    for interface in interfaces.values() {
        // The whole declaration, so that an opaque union such as `List` has the
        // constructors its patterns are measured against ([`DEC-30`]).
        for (name, union) in interface.declared_unions() {
            unions.insert(interface.module_name.qualify_name(name), union);
        }
    }
    // This module's own unions go in last, so that they win over an interface of the
    // module under check, should the map hold one.
    for (name, union) in &module.types {
        unions.insert(module.name.qualify_name(name), union);
    }

    let mut checker = Checker {
        unions,
        spellings: &module.constructor_spellings,
        errors: Vec::new(),
    };

    let mut values: Vec<(&Value, Owner)> = module
        .values
        .values()
        .map(|value| (value, Owner::Module))
        .collect();
    for instance in module.instances.iter().filter(|instance| !instance.derived) {
        let written = instance.signature.to_string();
        values.extend(
            instance
                .bindings
                .iter()
                .map(|value| (value, Owner::Instance(written.clone()))),
        );
    }
    for class in module.classes.values() {
        for derivation in &class.signature.derivations {
            values.extend(
                derivation
                    .bindings
                    .roles()
                    .into_iter()
                    .map(|(_, value)| (value, Owner::Derivation(derivation.member.clone()))),
            );
        }
    }
    // A map's order is not the source's. Declarations come in the order written, one with
    // no position after those that have one, and a name settles a tie.
    values.sort_by_key(|(value, _)| {
        let start = value.span().span().map(|span| span.start.0);
        (
            start.is_none(),
            start,
            value_name(value).as_str().to_owned(),
        )
    });

    for (value, owner) in values {
        checker.check_binding(value_name(value), value, owner);
    }

    if checker.errors.is_empty() {
        Ok(())
    } else {
        Err(checker.errors)
    }
}

fn value_name(value: &Value) -> &Name {
    match value {
        Value::Value { name, .. } | Value::TypedValue { name, .. } => name,
    }
}

fn value_body(value: &Value) -> &Expression {
    match value {
        Value::Value { body, .. } | Value::TypedValue { body, .. } => body,
    }
}

fn value_patterns(value: &Value) -> Vec<&Pattern> {
    match value {
        Value::Value { patterns, .. } => patterns.iter().collect(),
        Value::TypedValue { patterns, .. } => patterns.iter().map(|(pattern, _)| pattern).collect(),
    }
}

/// The state of one [`check`]: the unions in reach and the errors found so far.
struct Checker<'a> {
    unions: HashMap<QualName, &'a UnionType>,
    /// The module's [`Module::constructor_spellings`].
    spellings: &'a HashMap<(QualName, Name), Name>,
    errors: Vec<Error>,
}

/// A pattern the matrix cannot be read from: it is left uninterpreted, and the `case`
/// or the clauses holding it report nothing. See *What it declines to say* in the module comment.
struct Uninterpretable;

impl<'a> Checker<'a> {
    /// Check the clauses of `binding`, then every `case` and every function a `let` binds
    /// in its body. `value` is the declaration it stands in, which is its own name unless
    /// a `let` binds it.
    fn check_binding(&mut self, value: &Name, binding: &Value, owner: Owner) {
        self.check_clauses(value, binding, owner);
        self.walk(value, value_body(binding));
    }

    /// Check every `case` in `expr`, the outer one before the ones inside it, and the
    /// clauses of every function a `let` in it binds.
    fn walk(&mut self, value: &Name, expr: &Expression) {
        match &expr.kind {
            ExpressionKind::Case(scrutinee, branches) => {
                self.check_case(value, expr.span, branches);
                self.walk(value, scrutinee);
                for branch in branches {
                    self.walk(value, &branch.expression);
                }
            }
            ExpressionKind::Apply(function, argument, _) => {
                self.walk(value, function);
                self.walk(value, argument);
            }
            ExpressionKind::If(condition, then, otherwise) => {
                self.walk(value, condition);
                self.walk(value, then);
                self.walk(value, otherwise);
            }
            ExpressionKind::Let(bindings, body) => {
                for binding in bindings {
                    match binding {
                        LetBinding::Value(bound) => self.check_binding(value, bound, Owner::Let),
                        LetBinding::Destructure { body, .. } => self.walk(value, body),
                    }
                }
                self.walk(value, body);
            }
            ExpressionKind::Access(record, _, _) => self.walk(value, record),
            ExpressionKind::Lambda(_, body) => self.walk(value, body),
            ExpressionKind::Tuple(tuple) => {
                for element in tuple.iter() {
                    self.walk(value, element);
                }
            }
            ExpressionKind::Record(fields) => {
                for field in fields {
                    self.walk(value, &field.value);
                }
            }
            ExpressionKind::Update(record, fields) => {
                self.walk(value, record);
                for field in fields {
                    self.walk(value, &field.value);
                }
            }
            ExpressionKind::VarLocal(_)
            | ExpressionKind::VarTopLevel(_)
            | ExpressionKind::VarKernel(_)
            | ExpressionKind::VarForeign(_, _, _)
            | ExpressionKind::VarConstructor(_, _)
            | ExpressionKind::Char(_)
            | ExpressionKind::String(_)
            | ExpressionKind::Int(_)
            | ExpressionKind::Float(_)
            | ExpressionKind::Accessor(_, _)
            | ExpressionKind::Unit
            | ExpressionKind::Hole => {}
        }
    }

    /// Report `branches` if some value reaches none of them.
    fn check_case(&mut self, value: &Name, span: NodeSpan, branches: &[CaseBranch]) {
        // The clauses of a declaration are no `case` the source wrote, and have been read
        // by `check_clauses`.
        if branches.iter().any(|branch| branch.of_clause) {
            return;
        }

        if branches
            .iter()
            .any(|branch| !pattern_is_readable(&branch.pattern))
        {
            return;
        }

        let rows: Vec<Vec<Cell>> = branches
            .iter()
            .map(|branch| vec![Cell::Pattern(&branch.pattern)])
            .collect();

        let Ok(Some(uncovered)) = self.uncovered(&rows, 1) else {
            return;
        };

        // The witnesses of one matrix are pairwise distinct, so there is nothing to
        // deduplicate: one per absent constructor at the first incomplete column, and
        // every step that wraps or prefixes them keeps two apart.
        let missing: Vec<String> = uncovered
            .into_iter()
            .map(|witness| {
                witness
                    .first()
                    .map_or_else(|| "_".to_owned(), ToString::to_string)
            })
            .collect();

        self.errors.push(Error::NonExhaustiveMatch {
            value: value.clone(),
            position: Position::Case,
            span,
            missing,
        });
    }

    /// Report the clauses of `binding` if some values of its parameters match none of
    /// them. A binding of no parameters has no pattern to fail.
    fn check_clauses(&mut self, value: &Name, binding: &Value, owner: Owner) {
        let parameters = value_patterns(binding);
        let arity = parameters.len();
        if arity == 0 {
            return;
        }

        // Several clauses are the branches of the binding's own `case`, and one is the
        // parameters the binding was written with.
        let (clauses, span) = match &value_body(binding).kind {
            ExpressionKind::Case(_, branches) if branches.iter().any(|branch| branch.of_clause) => {
                let clauses: Option<Vec<Vec<&Pattern>>> = branches
                    .iter()
                    .map(|branch| branch.clause_patterns(arity))
                    .collect();
                let Some(clauses) = clauses else {
                    return;
                };
                let spans = branches.iter().map(|branch| branch.span);
                (clauses, spans.fold(NodeSpan::none(), NodeSpan::merge))
            }
            _ => {
                let spans = parameters.iter().map(|pattern| pattern.span);
                let span = spans.fold(NodeSpan::none(), NodeSpan::merge);
                (vec![parameters], span)
            }
        };

        if !clauses
            .iter()
            .flatten()
            .all(|pattern| pattern_is_readable(pattern))
        {
            return;
        }

        let rows: Vec<Vec<Cell>> = clauses
            .iter()
            .map(|clause| clause.iter().copied().map(Cell::Pattern).collect())
            .collect();

        let Ok(Some(uncovered)) = self.uncovered(&rows, arity) else {
            return;
        };

        // A clause's head is written as a constructor pattern is: a name, and each
        // argument parenthesised when it is more than one word.
        let name = value_name(binding);
        let missing = uncovered
            .into_iter()
            .map(|arguments| Witness::Constructor(name.clone(), arguments).to_string())
            .collect();

        self.errors.push(Error::NonExhaustiveMatch {
            value: value.clone(),
            position: Position::Clauses {
                name: name.clone(),
                parameters: arity,
                clauses: clauses.len(),
                owner,
            },
            span,
            missing,
        });
    }

    /// The vectors of `width` values that no row of `rows` matches, or `None` when every
    /// vector is matched by some row.
    ///
    /// Each vector comes back as a [`Witness`] per column. At least one is returned when
    /// anything is uncovered, and the list is not exhaustive: see the module comment for
    /// which ones are kept.
    fn uncovered(
        &self,
        rows: &[Vec<Cell<'a>>],
        width: usize,
    ) -> Result<Option<Vec<Vec<Witness>>>, Uninterpretable> {
        if width == 0 {
            // A row with no columns left matched every column it had.
            return Ok(rows.is_empty().then(|| vec![Vec::new()]));
        }
        if rows.is_empty() {
            return Ok(Some(vec![vec![Witness::Any; width]]));
        }

        let mut shapes = Vec::with_capacity(rows.len());
        for row in rows {
            shapes.push(row[0].shape()?);
        }
        let Some(lead) = shapes.iter().find(|shape| !matches!(shape, Shape::Wild)) else {
            return self.without_first_column(rows, width);
        };

        match lead {
            Shape::Wild => self.without_first_column(rows, width),
            Shape::Literal => {
                if shapes
                    .iter()
                    .any(|shape| !matches!(shape, Shape::Wild | Shape::Literal))
                {
                    return Err(Uninterpretable);
                }
                self.without_first_column(rows, width)
            }
            Shape::Unit => {
                let mut specialised = Vec::new();
                for (row, shape) in rows.iter().zip(&shapes) {
                    match shape {
                        Shape::Wild | Shape::Unit => specialised.push(row[1..].to_vec()),
                        _ => return Err(Uninterpretable),
                    }
                }
                Ok(self
                    .uncovered(&specialised, width - 1)?
                    .map(|witnesses| rebuild(witnesses, 0, |_| Witness::Unit)))
            }
            Shape::Tuple(elements) => {
                let arity = elements.len();
                let mut specialised = Vec::new();
                for (row, shape) in rows.iter().zip(&shapes) {
                    match shape {
                        Shape::Wild => specialised.push(wild_then(arity, &row[1..])),
                        Shape::Tuple(elements) if elements.len() == arity => {
                            specialised.push(cells_then(elements, &row[1..]))
                        }
                        _ => return Err(Uninterpretable),
                    }
                }
                Ok(self
                    .uncovered(&specialised, width - 1 + arity)?
                    .map(|witnesses| rebuild(witnesses, arity, Witness::Tuple)))
            }
            Shape::Record(_) => {
                let mut labels: Vec<&Name> = Vec::new();
                for shape in &shapes {
                    match shape {
                        Shape::Wild => {}
                        Shape::Record(fields) => {
                            for field in *fields {
                                if !labels.contains(&&field.label) {
                                    labels.push(&field.label);
                                }
                            }
                        }
                        _ => return Err(Uninterpretable),
                    }
                }

                let arity = labels.len();
                let mut specialised = Vec::new();
                for (row, shape) in rows.iter().zip(&shapes) {
                    let mut specialised_row: Vec<Cell> = Vec::new();
                    match shape {
                        Shape::Record(fields) => {
                            // A field the row does not name is covered by it.
                            for label in &labels {
                                specialised_row.push(
                                    fields
                                        .iter()
                                        .find(|field| &&field.label == label)
                                        .map_or(Cell::Wild, |field| Cell::Pattern(&field.pattern)),
                                );
                            }
                        }
                        _ => specialised_row.resize(arity, Cell::Wild),
                    }
                    specialised_row.extend_from_slice(&row[1..]);
                    specialised.push(specialised_row);
                }

                let names: Vec<Name> = labels.into_iter().cloned().collect();
                Ok(self
                    .uncovered(&specialised, width - 1 + arity)?
                    .map(|witnesses| {
                        rebuild(witnesses, arity, |fields| {
                            Witness::Record(names.iter().cloned().zip(fields).collect())
                        })
                    }))
            }
            Shape::Constructor(lead, _) => {
                let union = self.unions.get(&lead.tpe).ok_or(Uninterpretable)?;

                // What each row's constructor is, once it is known to be a variant of
                // this union with the arguments it was declared with.
                let mut named: HashSet<&Name> = HashSet::new();
                for shape in &shapes {
                    match shape {
                        Shape::Wild => {}
                        Shape::Constructor(ctor, args) => {
                            let variant = union
                                .variants
                                .iter()
                                .find(|variant| variant.name == ctor.name)
                                .ok_or(Uninterpretable)?;
                            if ctor.tpe != lead.tpe || args.len() != variant.type_parameters.len() {
                                return Err(Uninterpretable);
                            }
                            named.insert(&variant.name);
                        }
                        _ => return Err(Uninterpretable),
                    }
                }

                let absent: Vec<&TypeConstructor> = union
                    .variants
                    .iter()
                    .filter(|variant| !named.contains(&variant.name))
                    .collect();

                if absent.is_empty() {
                    for variant in &union.variants {
                        let arity = variant.type_parameters.len();
                        let mut specialised = Vec::new();
                        for (row, shape) in rows.iter().zip(&shapes) {
                            match shape {
                                Shape::Wild => specialised.push(wild_then(arity, &row[1..])),
                                Shape::Constructor(ctor, args) if ctor.name == variant.name => {
                                    specialised.push(cells_then(args, &row[1..]))
                                }
                                _ => {}
                            }
                        }
                        if let Some(witnesses) = self.uncovered(&specialised, width - 1 + arity)? {
                            return Ok(Some(rebuild(witnesses, arity, |args| {
                                self.witness(&lead.tpe, &variant.name, args)
                            })));
                        }
                    }
                    Ok(None)
                } else {
                    let Some(witnesses) = self.without_first_column(rows, width)? else {
                        return Ok(None);
                    };
                    // One example of the rest of the row is enough; what the error is
                    // asked to name is the constructors.
                    let rest: Vec<Witness> = witnesses
                        .into_iter()
                        .next()
                        .map(|witness| witness[1..].to_vec())
                        .unwrap_or_default();
                    Ok(Some(
                        absent
                            .into_iter()
                            .map(|variant| {
                                let mut witness = vec![self.witness(
                                    &lead.tpe,
                                    &variant.name,
                                    vec![Witness::Any; variant.type_parameters.len()],
                                )];
                                witness.extend(rest.clone());
                                witness
                            })
                            .collect(),
                    ))
                }
            }
        }
    }

    /// The witness for the constructor `name` of `union`, applied to `args`, under the
    /// spelling the module has for it, or its own name when it has none.
    fn witness(&self, union: &QualName, name: &Name, args: Vec<Witness>) -> Witness {
        let spelled = self
            .spellings
            .get(&(union.clone(), name.clone()))
            .unwrap_or(name);
        Witness::of_constructor(union, name, spelled, args)
    }

    /// The rows that match whatever stands in their first column, with that column
    /// dropped, asked about; the answer has `_` in front of each witness.
    fn without_first_column(
        &self,
        rows: &[Vec<Cell<'a>>],
        width: usize,
    ) -> Result<Option<Vec<Vec<Witness>>>, Uninterpretable> {
        let mut default = Vec::new();
        for row in rows {
            if matches!(row[0].shape()?, Shape::Wild) {
                default.push(row[1..].to_vec());
            }
        }
        Ok(self.uncovered(&default, width - 1)?.map(|witnesses| {
            witnesses
                .into_iter()
                .map(|mut witness| {
                    witness.insert(0, Witness::Any);
                    witness
                })
                .collect()
        }))
    }
}

/// Whether every pattern in `pattern` is one the algorithm can interpret: no constructor
/// that did not resolve, and no constructor given a number of arguments other than the
/// one it was declared with. Checked up front so that a matrix is read whole or not at
/// all, whichever rows the algorithm would have got to.
fn pattern_is_readable(pattern: &Pattern) -> bool {
    match &pattern.kind {
        PatternKind::Hole(_) => false,
        PatternKind::Constructor { ctor, args } => {
            args.len() == ctor.type_parameters.len() && args.iter().all(pattern_is_readable)
        }
        PatternKind::Tuple(tuple) => tuple.iter().all(pattern_is_readable),
        PatternKind::Record(fields) => fields
            .iter()
            .all(|field| pattern_is_readable(&field.pattern)),
        PatternKind::Anything
        | PatternKind::Variable(_)
        | PatternKind::Int(_)
        | PatternKind::Float(_)
        | PatternKind::Char(_)
        | PatternKind::String(_)
        | PatternKind::Unit => true,
    }
}

/// One cell of the matrix: a pattern as written, or the wildcard that specialising a row
/// puts where the constructor it did not name would have had an argument.
#[derive(Clone, Copy)]
enum Cell<'a> {
    Wild,
    Pattern(&'a Pattern),
}

/// What a cell asks of the value in its position.
enum Shape<'a> {
    /// Anything: a wildcard, or a variable.
    Wild,
    Literal,
    Unit,
    Tuple(Vec<Cell<'a>>),
    Record(&'a [PatternField]),
    Constructor(&'a TypeConstructor, Vec<Cell<'a>>),
}

impl<'a> Cell<'a> {
    fn shape(self) -> Result<Shape<'a>, Uninterpretable> {
        let Cell::Pattern(pattern) = self else {
            return Ok(Shape::Wild);
        };
        Ok(match &pattern.kind {
            PatternKind::Anything | PatternKind::Variable(_) => Shape::Wild,
            PatternKind::Int(_)
            | PatternKind::Float(_)
            | PatternKind::Char(_)
            | PatternKind::String(_) => Shape::Literal,
            PatternKind::Unit => Shape::Unit,
            PatternKind::Tuple(tuple) => Shape::Tuple(tuple.iter().map(Cell::Pattern).collect()),
            PatternKind::Record(fields) => Shape::Record(fields),
            PatternKind::Constructor { ctor, args } => {
                Shape::Constructor(ctor, args.iter().map(Cell::Pattern).collect())
            }
            PatternKind::Hole(_) => return Err(Uninterpretable),
        })
    }
}

/// `count` wildcards followed by `rest`.
fn wild_then<'a>(count: usize, rest: &[Cell<'a>]) -> Vec<Cell<'a>> {
    let mut row = vec![Cell::Wild; count];
    row.extend_from_slice(rest);
    row
}

/// `front` followed by `rest`.
fn cells_then<'a>(front: &[Cell<'a>], rest: &[Cell<'a>]) -> Vec<Cell<'a>> {
    let mut row = front.to_vec();
    row.extend_from_slice(rest);
    row
}

/// Turn witnesses of a specialised matrix back into witnesses of the one it came from:
/// the first `arity` values of each become the one value `build` makes of them.
fn rebuild(
    witnesses: Vec<Vec<Witness>>,
    arity: usize,
    build: impl Fn(Vec<Witness>) -> Witness,
) -> Vec<Vec<Witness>> {
    witnesses
        .into_iter()
        .map(|mut witness| {
            let rest = witness.split_off(arity.min(witness.len()));
            let mut rebuilt = vec![build(witness)];
            rebuilt.extend(rest);
            rebuilt
        })
        .collect()
}

/// A pattern for values nothing matches, as the user's source would spell it.
#[derive(Debug, Clone, PartialEq)]
enum Witness {
    Any,
    Unit,
    Constructor(Name, Vec<Witness>),
    /// The empty list, which a program writes `[]`.
    Nil,
    /// A list with a first element, which a program writes `first :: rest` or, when the
    /// list ends, `[a, b]`.
    Cons(Box<Witness>, Box<Witness>),
    Tuple(Vec<Witness>),
    Record(Vec<(Name, Witness)>),
}

impl Witness {
    /// The witness for `name`, a constructor of the union `union`, applied to `args`
    /// and written `spelled`.
    ///
    /// The two constructors of `List` are not ones a program can name, so a witness for
    /// them is written the way a pattern for them is: this is the one place the checker
    /// is told what `List` is, and only to say a missing value in the user's own words.
    fn of_constructor(
        union: &QualName,
        name: &Name,
        spelled: &Name,
        args: Vec<Witness>,
    ) -> Witness {
        if scalars::LIST.declares(union) {
            match (name.as_str(), args.as_slice()) {
                (scalars::NIL, []) => return Witness::Nil,
                (scalars::CONS, [first, rest]) => {
                    return Witness::Cons(Box::new(first.clone()), Box::new(rest.clone()));
                }
                _ => {}
            }
        }
        Witness::Constructor(spelled.clone(), args)
    }

    /// Whether the witness has to be parenthesised as the argument of a constructor: it
    /// is spelt with more than one word.
    fn is_compound(&self) -> bool {
        match self {
            Witness::Constructor(_, args) => !args.is_empty(),
            Witness::Cons(..) => true,
            _ => false,
        }
    }
}

impl fmt::Display for Witness {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Witness::Any => write!(f, "_"),
            Witness::Unit => write!(f, "()"),
            Witness::Nil => write!(f, "[]"),
            // A list that ends is a bracket pattern, and one that does not is a cons. A
            // head that is itself a cons is parenthesised, because `::` groups to the
            // right.
            Witness::Cons(first, rest) => {
                let mut elements = vec![&**first];
                let mut tail = &**rest;
                while let Witness::Cons(first, rest) = tail {
                    elements.push(first);
                    tail = rest;
                }
                if matches!(tail, Witness::Nil) {
                    write!(f, "[")?;
                    for (index, element) in elements.iter().enumerate() {
                        if index > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{}", element)?;
                    }
                    write!(f, "]")
                } else {
                    for element in elements {
                        match element {
                            Witness::Cons(..) => write!(f, "({}) :: ", element)?,
                            _ => write!(f, "{} :: ", element)?,
                        }
                    }
                    write!(f, "{}", tail)
                }
            }
            Witness::Constructor(name, args) => {
                write!(f, "{}", name)?;
                for arg in args {
                    if arg.is_compound() {
                        write!(f, " ({})", arg)?
                    } else {
                        write!(f, " {}", arg)?
                    }
                }
                Ok(())
            }
            Witness::Tuple(elements) => {
                write!(f, "(")?;
                for (index, element) in elements.iter().enumerate() {
                    if index > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}", element)?;
                }
                write!(f, ")")
            }
            Witness::Record(fields) => {
                write!(f, "{{")?;
                for (index, (label, field)) in fields.iter().enumerate() {
                    write!(
                        f,
                        "{}{} = {}",
                        if index > 0 { ", " } else { " " },
                        label,
                        field
                    )?;
                }
                write!(f, " }}")
            }
        }
    }
}
