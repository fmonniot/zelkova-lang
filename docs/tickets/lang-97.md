# LANG-97 · Whether a `let … in` may be an operator's right operand is unsettled

**Sizing:** small once the question below is answered: either the grammar gains one
alternative or the chapter gains a sentence and a block. Needs the language owner first.

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `TailExpr`, which lists
`IfExpr` and `CaseExpr` and is the last alternative of `InfixExpr`; `Expr`, which holds the
`let` production beside `IfExpr`. [`docs/spec/expressions.md`](../spec/expressions.md) —
the paragraph under *`if … then … else`* that says an `if` extends rightward as far as it
can and is an operator's right operand, and *`let … in`*, which says where its bindings
and `in` sit and nothing about where a `let` may stand.

**Found while:** implementing [LANG-22](README.md) (closed), which let an operator's right
operand be a negation, an `if` or a `case`. The ticket named those three, so `let` was left
out; the decision was recorded only in that PR's description.

**Problem:** `1 + let y = 2 in y` is rejected, with *unexpected token: `let`*. A `let` is
accepted as the body of a declaration, as an `if` arm (`if c then 1 else let y = 2 in y`),
as a binding's body and as the body after `in`, so the spelling is not rejected for being a
`let`; it is rejected because `TailExpr` does not name it. Neither chapter says which way it
should go. The only sentences that put an expression form at an operator's right are the
`if` one and the `case` one, and nothing states that those are the only two.

Two readings, and the ticket does not pick between them:

1. **A `let` may be the last right operand, as an `if` and a `case` may.** A `let`'s body
   extends as far to the right as it can, as an `if`'s `else` does, so it can only end a run
   and `TailExpr` gains `LetExpr` as a third alternative. The change is one line in the
   grammar plus a block in the chapter; `1 + let y = 2 in y + 3` would be `1 + (let y = 2 in
   (y + 3))`. The layout pass's blocks for the bindings have to be checked against a `let` that
   starts mid-line.
2. **A `let` must be parenthesised there.** `1 + (let y = 2 in y)` is the spelling, as it is
   for an argument. The chapter says so in a sentence beside the `if` one, with a block
   tagged `expect=parse-error:UnexpectedToken` for the bare form. Nothing in the compiler
   changes.

Neither reading changes what already parses. Both leave `-let …` rejected, as `-if …` is,
since a negation takes one application.

**Settled (2026-12-26, by the language owner):** reading 1: a `let` may be the last right operand. The chapter states the rule with an `expect=unimplemented` block.
[`DEC-32` decision 10](../decisions/dec-32.md#10--a-let-may-be-an-operators-right-operand) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:**

1. Decide between the two readings with the language owner, and record the reason in
   `docs/decisions/` if it is not obvious from the chapter.
2. Reading 1: add `LetExpr` to `TailExpr`, split `Expr`'s `let` alternative out into a
   `LetExpr` production the way `IfExpr` is, and add a parser test that pins the grouping
   and one that reads the run's `.span`. Reading 2: state the rule in `expressions.md`.

**Acceptance:** the chapter states where a `let` may stand as an operator's operand, with a
block for each claim it makes: `expect=ok` for an accepted spelling, or
`expect=parse-error:UnexpectedToken` for a rejected one. Under reading 1 the block
`1 + let y = 2 in y` passes `cargo test --test spec`; under reading 2 it is the rejected
block. `cargo test --workspace` is green.
