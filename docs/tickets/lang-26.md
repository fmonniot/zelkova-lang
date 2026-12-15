# LANG-26 · A declaration's clauses need not stand together

**Sizing:** small.

**Location:** `crates/zelkova-syntax/src/parser/mod.rs`, `Module::from_declarations` — the
`HashMap<Name, Vec<Declaration>>` that gathers `Declaration::Function` and
`Declaration::FunctionType` by name, throwing their positions away.

**Decided by:** [`docs/spec/declarations.md`](../spec/declarations.md)'s *The clauses stand
together*.

**Problem:** the clauses of one declaration are consecutive, with nothing between them but
blank lines and comments. Today they are gathered by name from anywhere in the module, so
this is one declaration with two clauses and an unrelated one sitting in the middle:

```
invert On =
  Off

other =
  On

invert Off =
  On
```

Order among clauses decides which is tried first, so a clause a reader has to search for is
not a detail of layout — it changes what every clause above it matches.

This is the same lost-position defect as [`LANG-11`](lang-11.md), which is about an
annotation sitting anywhere among the declarations rather than directly above its body. Both
are `from_declarations` discarding the order it was handed, and whichever lands first should
keep the position that the other one then reads.

**After `LANG-20`:** a declaration may have several clauses, and the chapter's block is
accepted, so [`docs/spec/declarations.md`](../spec/declarations.md) tags it `expect=ok` under a
**Known gap:** paragraph that cites this ticket. `LANG-20` keeps each clause's `Match` in the
order `from_declarations` was handed them, and a `Match` carries its span.

**Approach:** keep each declaration's index as `from_declarations` walks the list, and when a
name's declarations are assembled into a `Function`, check that its bindings' indices are
consecutive. A new `canonical::Error` variant — or a parser-level one, depending on where
the grouping ends up — naming the clause that stands apart, with the
declaration's other clauses as secondary labels.

**Acceptance:** the `expect=ok` block under *The clauses stand together* in
[`docs/spec/declarations.md`](../spec/declarations.md) is retagged `expect=canonical-error:` with
the new error's variant, and the **Known gap:** paragraph beside it is deleted. The multi-clause
block under *Clauses*, whose clauses are adjacent, stays `expect=ok`. A test for each, seen to
fail before the fix.
