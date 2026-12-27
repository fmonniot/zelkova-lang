# ERR-42 · A list literal that disagrees with its context as a whole is blamed under its first element, as "this element"

**Sizing:** small-to-medium. Naming the case in a label is small once the typer can tell a
literal that disagrees as a whole from an element that disagrees with the others; telling them
apart is the task, and could grow if it needs a change to how `list_literal` spans or marks its
two applications.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `list_literal`, which builds a
literal out of two `Apply`s per element, each marked `ApplyForm::ListElement` and the inner one
given the element's span; `crates/zelkova-compiler/src/typer/constraint.rs` — the `Apply` arm of
`walk`, which turns `ApplyForm::ListElement` into `Reason::ListElement`;
`crates/zelkova-compiler/src/typer/mod.rs` — `Reason::ListElement`'s labels in `Reason::describes` and
`Reason::explains`.

**Found while:** reviewing `ERR-34` (PR #475), which gave a literal's elements their own wording
in place of "the expression being applied". Left out of that PR on purpose: the base said the same
wrong thing under the same span, so it is not a regression, and no reading of the ticket asked
for more.

**Problem:** when a *whole* literal disagrees with its context, the constraint that fails is the
inner `Cons`-applied-to-first-element application, whose span is the first element. The caret
and the primary label therefore describe an element ("this element") when the literal is what
disagrees:

| source | primary label's caret | its message |
|---|---|---|
| `f : Int -> Int` then `bad = f [1]` | the `1` | `this element` |
| `bad : Int` then `bad = [1]` | the `1` | `this element` |
| `bad = [1, 2] 3` | the `1` | `this element` |

Pinned for the notes only (not the labels) by
`a_literal_that_disagrees_with_its_context_gets_no_list_element_note` in
`crates/zelkova-compiler/tests/typer.rs`. The wording that is right for an element that disagrees
with the others (`[1, 'a']`, `[1, flag, 3]`) is what is wrong here, and the two cases arrive as the
same constraint.

**Approach:** the ticket does not pick. What is known: marking only one of the two applications
does not separate the cases. Unmarking the outer application loses "expected because of the other
elements of this list" on `[1, 'a']`; unmarking the inner one loses "this element" on
`[1, flag, 3]`. Directions to weigh:
1. Give the typer enough to tell the cases apart, for instance a mark on the outermost application
   of a literal that the typer reads when its result type is what fails, and blame the literal's
   span ("this list") there. `Reason::ListLiteral` already words a `[]` body that way.
2. Check a literal against its expected type before its elements, so a context mismatch is found at
   the literal's own node.
3. Leave it, and say in `Reason::ListElement`'s doc comment that the wording is of an element
   even where the literal is what disagrees.

**Acceptance:** for each source in the table, the primary label's caret covers the literal (or
the wording says it is the list that disagrees), asserted on `.labels()` in
`crates/zelkova-compiler/tests/typer.rs`; `[1, 'a']`, `[1, flag, 3]` and `[[1], [flag]]` keep the
wording `ERR-34` gave them (the existing tests there stay green); each new assertion is
mutation-checked by reverting the change. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings`,
`cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
