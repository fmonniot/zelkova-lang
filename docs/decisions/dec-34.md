# DEC-34 · What a column counts, and which functions loop: two decisions

- **Settled:** 2026-12-31, by the language owner.
- **Status:** live.
- **Where the rules live:** [*A column is one
  character*](../spec/layout.md#a-column-is-one-character) and [*Recursion and tail
  calls*](../spec/evaluation-semantics.md#recursion-and-tail-calls).

[`BUG-70`](../tickets/README.md) and [`GEN-31`](../tickets/README.md) each waited on a rule no
chapter gave.

## 1 — A column is one Unicode scalar value

Two other units were considered.

- **A grapheme cluster** counts a combining sequence once, as a reader does. It needs the
  segmentation tables, which change with each version of Unicode, so whether a program is laid out
  correctly would depend on the version a compiler was built with. An identifier holds no combining
  mark, so the two units differ only after a literal or a comment.
- **A display width** counts a wide character as two and is closest to what a monospace editor
  draws. Editors and fonts disagree on which characters are wide.

A scalar value needs no table, and is what the header of a diagnostic already counts, so the column
a message states and the one its header states agree. The cost is that a combining mark or a wide
character earlier on a line shifts what follows it against the screen.

## 2 — A function a `let` binds has the constant-stack guarantee

The alternative was to keep the guarantee to declarations and say so in the chapter, which asks
nothing more of a backend. A loop with an accumulator is most often written as a local function, and
recursion is the only way to iterate, so the rule would make the usual spelling of a loop the one
that overflows. The cost is that every backend has to emit a local loop, with the values an
iteration captured kept apart from the next one's.

Mutual recursion stays outside the guarantee, for local functions as for declarations.
