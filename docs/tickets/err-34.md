# ERR-34 · A list literal's type error names an application the user never wrote

**Sizing:** small-to-medium. Adding a reason to `Reason` and its three text tables is small; the
open part is how the typer is told that an `Apply` came from a literal, which touches the
canonical AST or the typer's term.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `list_literal`, which builds a
literal as `Apply (Apply Cons first) rest`; `crates/zelkova-compiler/src/typer/mod.rs` —
`Reason::Application`'s `describes` ("the expression being applied") and `explains`
("expected because of this application"); `crates/zelkova-compiler/src/typer/constraint.rs` —
the `TypedTermKind::Apply` arm of `walk`.

**Found while:** reviewing `LANG-44` (PR #428). That change made the caret land on the element
that disagrees, by giving the synthesised `Cons` and its application the element's span, and
stopped there: the wording is the typer's reason vocabulary, and changing which reason a node
carries is a typer-blame change beyond that ticket.

**Problem:** a type error inside a list literal is labelled in the vocabulary of an application
the user did not write. For `[1, flag, 3]` with `flag : Bool`, the caret is under `flag` and
says "the expression being applied", and the secondary label, under `1`, says "expected because
of this application". Neither phrase means anything to someone who wrote brackets. The test
`a_non_literal_element_that_disagrees_is_blamed_not_the_whole_list` in
`crates/zelkova-compiler/tests/typer.rs` pins the caret and not the text.

**Approach:** give the synthesised applications a reason of their own, so a list literal's
elements are labelled "this element" and "expected because of the other elements of this list".
How the typer learns it is the choice: a marker on the canonical `Apply` that `ir`/typer carry
through, or a dedicated canonical node for a literal that the typer unfolds itself (which would
be a decision against [`DEC-30`](../decisions/dec-30.md)'s "nothing after canonicalization learns
about lists"). The ticket does not pick.

**Acceptance:** the labels of the type errors in `[1, flag, 3]` and `[1, 'a']` no longer contain
"application"; the assertions go in `crates/zelkova-compiler/tests/typer.rs` beside
`a_non_literal_element_that_disagrees_is_blamed_not_the_whole_list`, and each is
mutation-checked.
