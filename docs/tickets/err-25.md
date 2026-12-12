# ERR-25 · The `IntegerOverflow` diagnostic note still promises only `-2^31 .. 2^31 - 1`

**Sizing:** small. One string in one match arm; no test reads it.

**Location:** `crates/zelkova-syntax/src/parser/error.rs` — the `TokenizerErrorType::IntegerOverflow`
arm of `Error::Tokenizer`'s diagnostic, the single entry in its `with_notes`.

**Problem:** the note reads *"an integer literal must fit in a 64-bit signed integer; Zelkova
guarantees every integer in -2^31 .. 2^31 - 1 is representable on every target"*. Its first
clause is right. Its second is the wording from before [`DEC-16`](../decisions/dec-16.md): the
language now fixes `Int` as a 64-bit signed two's-complement integer on every target
([`evaluation-semantics.md`](../spec/evaluation-semantics.md), *Numbers*), so a guarantee
of only the 32-bit range understates it, and sits beside a label in the same diagnostic ("does
not fit in a 64-bit signed integer") that already says 64-bit. A reader is told two widths by
one error.

The doc comment on `TokenizerErrorType::IntegerOverflow` and the comment in `consume_number`
were corrected by `TIDY-8`, which was comments only and left this user-visible string alone.

**Approach:** drop the second clause, or replace it with a pointer to the rule rather than a
restated range — a note that names the range is a second record of it. Which of the two is
the author's choice; neither changes what the compiler accepts.

**Acceptance:** `grep -rn "2^31" crates` finds nothing. If a test is added that pins the note's
text, it fails when the old clause is put back. `cargo test --workspace` passes, including
`cargo test --test spec`.

**Related:** `LANG-36` rewrites the same stale claim in `std/core/src/Basics.zel`'s `Int`
doc comment; this ticket is the diagnostic's copy of it. Found in review of the `TIDY-8` PR (#362).
