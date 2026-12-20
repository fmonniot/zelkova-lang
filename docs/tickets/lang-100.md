# LANG-100 · A record pattern in a multi-clause head is read after the body, so a body's misuse of its binding is blamed on the pattern

**Sizing:** small-to-medium. The place an entry is read is one number (`read_at`); what is open is
which of two ways makes the record type known there, and the second moves an equation that every
multi-clause error's blame depends on.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `clauses_body`, which turns a
declaration of several clauses into one `case` over a tuple of fresh parameters;
`crates/zelkova-compiler/src/typer/constraint.rs` — `pattern_constraints`, which sets
`FieldConstraint::read_at`, and the arm of `walk` for `Case`;
`crates/zelkova-compiler/src/typer/unifier.rs` — `unify_reading`, which reads an entry whose
record type is a record at its place and leaves one whose record type is a variable for
`read_fields`.

**Found while:** fixing review comments on the PR that closed [ERR-20](README.md), which made a
record pattern's entries be read at their place among the equations. Left unfixed there because
the review asked for the multi-clause case to be pinned and ticketed, not changed.

**Problem:** in a one-clause declaration the annotation gives the record type before the
pattern's entries are reached, so a body's misuse of a bound name is reported at the body:

```zel
f : { a : Char } -> Int
f { a } =
  a
```

is `Reason::DeclarationBody` under the body's `a`. The same pattern in a declaration of several
clauses is not:

```zel
f : { a : Char } -> Int -> Int
f { a } 0 =
  0
f { a } n =
  a
```

is `Reason::RecordPatternBinding` under the `a` in the second clause's `{ a } n`, with the note
that a use may be what failed. The clauses are one `case` whose scrutinee is the tuple of the
parameters, and that tuple's equation (`Reason::CasePattern`'s own) comes after the branches'
patterns, so the entry's record type is still a variable where the entry sits and it waits for
the late read. A tuple pattern in the same position is not blamed on the body either, so this is
consistent, and not a regression: it is what a record pattern did everywhere before ERR-20.
`a_record_pattern_in_a_multi_clause_head_is_still_read_late` in
`crates/zelkova-compiler/tests/typer.rs` pins today's behaviour.

**Approach:** undecided; this ticket does not pick.

1. *Order the scrutinee's equation first.* Have `walk` emit the `case`'s scrutinee equation
   before the branches' patterns when the `case` is a clause one (`CaseBranch::of_clause` marks
   it). The record type is then a record at the entry's place, as it is for one clause. It moves
   every equation of a multi-clause declaration, so which of several errors is reported moves
   with it, and [LANG-98](lang-98.md)'s wording of those errors is read against the old order.
2. *Read the entry against the annotation.* Leave the order and have a clause `case`'s entries
   take their record type from the corresponding parameter of the annotation. Narrower, but it is
   a second way for a record type to be known and only works where there is an annotation.

**Acceptance:** `a_record_pattern_in_a_multi_clause_head_is_still_read_late` is changed to expect
`Reason::DeclarationBody` with the primary label under the body's `a`, and the annotation as the
secondary label, asserted on the label ranges. A mutation that restores the late read turns it
red. `cargo test --workspace` stays green and `cargo run -- test std/core` still reports 167
passed.
