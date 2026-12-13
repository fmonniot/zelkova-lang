# LANG-21 · A `case … of` cannot be parenthesised, so it is not an expression

**Sizing:** medium. A grammar change tangled with the layout pass — the parenthesised form
fails because the branch block is still open when the `)` arrives, not because a production is
missing.

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `AtomicExpr`, which has a
`"(" <e: Expr> ")"` alternative, and the `case` alternative of `Expr`, which ends by consuming
a `"close block"`. `crates/zelkova-syntax/src/parser/layout.rs` — the `CaseBlock` context and what closes
it.

**Decided ([`docs/spec/expressions.md`](../spec/expressions.md), *`case … of`*):** a `case` is
an expression like any other. It may be parenthesised, and so may appear as a function
argument, a tuple element, an operator operand, or another `case`'s scrutinee.

**Problem:** `AtomicExpr`'s grouping alternative admits any `Expr`, and `Expr` includes the
`case` form, so the grammar looks as though `(case v of …)` should parse. It does not, in any
position:

```zel
f g v =
  g (case v of
    On ->
      Off)
```

reports *UnexpectedToken `)`, expected `close block`*. The `case` production ends with a
`"close block"` that the layout pass emits at the point the branch block ends — which is on a
following line, at a shallower column. A `)` on the last branch's own line arrives while that
block is still open, so the grouping alternative can never close.

The one-line spelling `g (case v of\n  On -> Off)` fails identically, as does `(case v of …)`
standing alone as a declaration body, as does a `case` as a tuple element.

So a `case` cannot be an argument, a tuple element, an operator's left or middle operand, or
another `case`'s scrutinee, and a parenthesised one fails in every position. A `case` does
stand, unparenthesised, as a whole declaration body, a whole `if` arm, a whole branch body, a
`let` binding's body, the body after `in`, and the last right operand of an operator (`1 +` and
then the `case` on the next line, its branches indented past it; [LANG-22](README.md) widened
that operand and pinned the grouping). What is left of "an operator operand" for this ticket is
the parenthesised spelling, `1 + (case v of …)` or `(case v of …) + 1`, and a `case` that is a
left or middle operand.

Found while writing [`docs/spec/expressions.md`](../spec/expressions.md) (`SPEC-6`).

**Approach:** the fix is in the layout pass rather than the grammar: a `)` (and a `,`) at a
column deeper than the enclosing `CaseBlock`'s must close that block before the token is
emitted, the way a shallower line already does. That is the same class of question as
[BUG-23](README.md) — which token closes an open block — and the two were worth reading
together, though neither was a prerequisite for the other. BUG-23 closed by making `else`
close a `CaseBlock`/`CaseBranch` unconditionally, rather than by column; this ticket's `)`
and `,` still need their own answer to the same question.

Check the span arithmetic while there. The `case` production takes its end from the branches
rather than from an `@R`, with a long comment explaining that an `@R` past `CaseBranch+` would
be the end of the *layout* token; whatever closes the block early must keep that reasoning
true.

**Acceptance:** the three spellings above parse, with tests in the parser's own test module.
`cargo run -- compile std/core` still prints `parsed 8 modules` and lists all eight as checked.
The
`expect=parse-error:UnexpectedToken` block in
[`docs/spec/expressions.md`](../spec/expressions.md)'s *`case … of`* section goes red — that
pin's whole job — and is retagged `expect=ok` with its `**Known gap:**` paragraph deleted.
