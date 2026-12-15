# LANG-98 · A type error in a multi-clause declaration speaks of a `case` and a tuple the source never wrote

**Sizing:** small-to-medium. The marker the typer needs already exists; what has to be decided is
the wording, and how a clause of a packed tuple is blamed.

**Location:** `crates/zelkova-compiler/src/typer/mod.rs` — `Reason::CaseBranch`,
`Reason::CasePattern` and `Reason::TupleElements`, whose labels and notes ("this branch of the
`case`", "every branch of a `case` must have the same type", "every pattern of a `case` must
match the type of the expression it matches on", "this tuple") are the whole of what a type
error says about them; the arm of `type_check` for `canonical::ExpressionKind::Case`, which
builds those reasons. `crates/zelkova-compiler/src/canonical/mod.rs` — `clauses_body`, which
builds the `case` and `pack`s its scrutinee, and `CaseBranch::of_clause`, which marks it.

**Found while:** implementing [LANG-20](README.md) (closed). A declaration written as several
clauses is canonicalized into one `case` over the fresh parameters `$clause$0`, `$clause$1`, …,
so what the typer sees is a `case` the user did not write. [LANG-93](lang-93.md) owns what the
exhaustiveness check says about it, and `exhaustiveness::check` skips the `case`; the type
checker has no such skip and was left alone there, because wording it is its own change.

**Problem:** given `type Flag = On | Off`, a declaration

```zel
bad2 : Int -> Flag -> Int
bad2 On Off = 1
bad2 Off On = 2
```

is rejected with "cannot match `Flag` with `Int`", whose caret is labelled **this tuple** and
spans the whole declaration, beside "expected because of this pattern" on the first clause. No
tuple was written; it is the one `pack` makes of the parameters. A clause whose body has the
wrong type is blamed as "this branch of the `case`", with the note "every branch of a `case`
must have the same type", and a pattern that does not fit as "every pattern of a `case` must
match the type of the expression it matches on". A one-clause declaration says none of this
(its head is read against the annotation), so the wording appears only when a second clause is
written, and the standing invariant that an error is in the vocabulary of the user's source
does not hold for it.

**Approach:** undecided in two places, and this ticket does not pick.

1. *Where the typer learns it.* Either the `case` arm reads `CaseBranch::of_clause` and chooses
   other reasons (`Reason::ClauseBody`, `Reason::ClausePattern`) with their own labels and note
   ("this clause", "every clause of a declaration must have the same type"), or the canonical
   form stops producing a `case` for it, which `LANG-93`'s matrix rows may want anyway.
2. *The tuple.* For two or more parameters the scrutinee is a tuple of the parameters, and an
   error against it is blamed on `Reason::TupleElements`. Either that reason is not used for a
   clause `case`'s scrutinee and the error names the clause's parameter that disagrees (which
   needs the mismatch located to a column), or the label says "these parameters". The second is
   cheaper and says less.

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` beside
`clauses_with_bodies_of_different_types_are_a_type_error`: for each of the three messages above
a multi-clause declaration produces an error whose labels and notes (`error.labels()`,
`notes()`) contain no "`case`" and no "tuple", asserted on the label ranges as well as the text,
and the same declarations written as one-clause `case` expressions keep their present wording.
`cargo test --workspace` stays green.
