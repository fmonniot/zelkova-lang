# LANG-93 · A declaration's head patterns are never checked for coverage

**Sizing:** small-to-medium. The matrix is the one `exhaustiveness::check` already builds, with
a column per parameter in place of one; what has to be decided is the error's shape.

**Location:** `crates/zelkova-compiler/src/exhaustiveness.rs` — `check`, which reads
`value_body` of each value and never `canonical::Value`'s `patterns` (both `Value::Value` and
`Value::TypedValue` carry them), and `Error::NonExhaustiveMatch`, whose message and note name "the
`case` expression in `f`" and so have nothing to say about a head. `crates/zelkova-compiler/src/ir/decision.rs`
and `crates/zelkova-js/src/lib.rs` — the decision tree built for a refutable parameter pattern
ends in `Decision::Fail`, which the emitter turns into a call to the runtime's `$abort`.

**Decided ([`docs/spec/patterns.md`](../spec/patterns.md), *A pattern that can fail, and one
that cannot*):** the patterns in a position cover the type between them — "a `case` with its
branches, a function declaration with its clauses". `LANG-19` held a
`case` to it; a declaration's clauses are the other position.

**Problem:** a declaration is a single clause today, so its parameter patterns have to cover
the type on their own, and nothing checks that they do. Given `type Flag = On | Off`:

```zel
ignoreHead : Flag -> Flag
ignoreHead On = Off
```

compiles with `cargo run -- compile` (exit 0, the module is listed as checked), and the emitted
`ignoreHead` ends in `return $abort("`ignoreHead`'s parameter pattern matched no branch")` — so
`ignoreHead Off` has no value and aborts at run time, which is the outcome the rule exists to
rule out.

Found while closing `LANG-19`, which scoped itself to `case` and left this unfixed
deliberately: a head error needs its own shape, and the spec chapter's block for it did not yet
exist.

**Approach:** undecided in two places, and this ticket does not pick.

1. *The error.* Either `Error::NonExhaustiveMatch` gains a second position (the `case`, or
   the head of a declaration), with a message and a caret that name the one it is, or a second
   variant sits beside it. The span is the declaration's head in the second case.
2. *Multi-clause declarations.* A declaration of several clauses is canonicalized into a `case`
   over its parameters, so `exhaustiveness::check` already holds its clauses to coverage, and
   reports a miss as a `case` in the declaration, which the source never wrote. This ticket
   owns what that error says when the position is a declaration's clauses, along with the head
   of a one-clause declaration, which is no `case` and is not read at all. Whichever lands
   second extends the rows, and the matrix `Checker::uncovered` takes is already width-generic.

**Acceptance:** `ignoreHead` above is rejected with an exhaustiveness error that names `Off`
and points at the declaration's head, with a test in `crates/zelkova-compiler/tests/typer.rs`
beside the `case` ones; one for a head that covers the type through a wildcard or a variable;
and one for a head of two parameters whose patterns each cover their own column but leave a
combination out. `cargo run -- compile std/core` still lists all ten modules as checked. In
[`docs/spec/patterns.md`](../spec/patterns.md) the `**Known gap:**` that cites this ticket is
deleted and the `ignoreHead` block is retagged `expect=exhaustiveness-error`: it is tagged
`expect=ok` today and goes red on the day the head is read, because `tests/spec.rs` runs the
phase.
