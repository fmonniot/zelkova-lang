# BUG-52 · A class derivation binding the typer answers `UnboundName` for is accepted unchecked, with nothing recorded

**Severity:** low (an edge case: `BUG-49` removed the one source of the answer a source file could
reach, so it needs a name the typer's environment does not hold, which no program is known to
produce today; the cost is that a derivation which should have been type checked is accepted and
nothing says it was not).

**Location:** `crates/zelkova-compiler/src/typer/mod.rs` — `DerivationCheck::binding`, whose
`if let Err(kind) = solve(..)` drops every `Ok(Solved)` it gets back, and `Solved::UnboundName`,
which `solve` answers for an `ErrorKind::UnboundVariable` instead of an error; the same function's
early `return`s when `value_to_term_and_annotation` or `canonical_type_to_typer_type` answers
`None`.

**Problem:** `solve` answers a name the typer's environment does not hold with
`Ok(Solved::UnboundName { .. })` and no `Error`, because that answer is meant for a declaration
whose own check cannot happen, which the module's declarations account for in
`ir::Module::unchecked` (`reported: false`) so a backend refuses them. `DerivationCheck::binding`
checks a class's own derivation bindings and reads only the `Err` side of `solve`, so an
`UnboundName` answer is thrown away: the class is accepted, no error is reported, and no record
says one of its bindings was never checked. `BUG-49` showed how that hid an ill-typed derivation
(a pattern variable that shadowed another took the outer binder with it), and fixed the cause, not
this path: shadowing can no longer produce the answer, since `env` is restored and `by_name` is the
only source, but the sentence is narrower than it reads. `Solved::UnboundName` is also what a
name answers when its declared type does not translate (the doc comment of
`canonical_type_to_typer_type` says so), which that function answers for no type today, and any
other way a derivation binding can name something the environment does not hold would be
dropped the same way. The same silence covers the early `return`s above.

Unlike a value or an instance, nothing holds an unchecked derivation binding:
`ir::Module::unchecked` and `ir::Instance::unchecked` account for values and for an instance's
members, and a class's derivation bindings are neither. A derived instance gets copies of them as
its members, which are checked and accounted for, but a class nothing derives has none.

**Fix:** undecided; where the record lives is the work. Options to weigh, none picked here:

- report an `UnboundName` answer from `DerivationCheck::binding` as an `Error` at the class,
  as a derivation that cannot be checked, which needs a new `ErrorKind` that describes itself in
  the user's vocabulary (`PhaseError`) and has a test that can reach it;
- add a place on the checked class, or on `ir::Module`, for an unchecked derivation binding, so a
  backend and `check_package`'s caller can see one the way they see an unchecked value, which
  widens the IR's shape;
- decide `UnboundName` on a derivation binding is unreachable, and say so with a debug-only check
  or a comment at the site, which is the smallest change if no source of it can be named.

Whichever is chosen, first find a program that produces the answer; if none exists, the ticket
may close on the third option.

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` for a derivation binding whose
check answers `UnboundName`, which is red against `DerivationCheck::binding` today (the class
checks with no error and nothing recorded) and green once the answer is reported or recorded; or,
if no program can produce it, the third option, with the reason at the site. `cargo test
--workspace` is green.

**Found:** while reviewing the PR that closed `BUG-49`, whose ticket had a Fix clause for this
("report a `Solved::UnboundName` answer as unchecked rather than dropping it"). Left out of that
PR because its Acceptance was the shadowing fix and its two tests, and the clause needs a design
choice (above) that PR should not absorb.
