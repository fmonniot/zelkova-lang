# ERR-29 · A field access on a number is rejected by the typer for `1.name` and by the tokenizer for `1.5.name`

**Sizing:** small. One condition in the tokenizer if the second approach is taken, a sentence
and a block in one chapter if the first is; larger if the third is, which reopens a grammar
decision.

**Location:** `crates/zelkova-syntax/src/parser/tokenizer.rs` — `consume_number`, whose guard
on the first `.` (a digit must follow) was added by `LANG-3` and whose `is_float` branch ends
the literal in `MultipleDecimalPoints` at any second `.`; `crates/zelkova-syntax/src/parser/grammar.lalrpop` —
`Accessible`, which takes a `Lit` and says "whether the field exists is the typer's question";
`docs/spec/lexical-structure.md` — *Numeric literals that are rejected*.

**Found while:** reviewing the `LANG-3` PR (the tokenizer rejects `1.`). The reviewer ran the
neighbouring spellings, and the author pinned them in
`point_after_an_integer_is_decided_by_the_next_character`, which records them as a consequence
of the ticket's approach and not as a decision. Left unfixed there because choosing between
them is a language question.

**Problem:** a number followed by `.label` is rejected, but not by the same phase.
Reproduced on the current tree, with `zelkova-core` as a dependency so `Int` is in scope:

```zel
f : Int
f = 1.name
```

parses, and the typer reports ``error: [Main] `Int` is not a record type, so it has no field
`name` ``, with a caret under the literal. The grammar means this: a literal is `Accessible`,
and `"s".y` is rejected the same way. But

```zel
f = 1.5.name
```

never reaches the grammar. `consume_number` has read `1.5` as a float and meets a second `.`,
so the tokenizer reports `a number has one decimal point` over `1.5.`. The same operand with
one point fewer or one more is a type error in one case and a lexical error in the other, and
`1.5.` alone is a lexical error where `1.` is a grammar error (`SpacedDot`).

Two other spellings, for the record: `1..2` is `1`, `DotDot`, `2` and is rejected by the
grammar as an unexpected `DotDot`, and `1.2.3` is `MultipleDecimalPoints`, which
[*Numeric literals that are rejected*](../spec/lexical-structure.md#numeric-literals-that-are-rejected)
pins with a tagged block.

No chapter says whether a numeric literal may be the operand of an access, or what ends a
float at a second `.`; the chapter says only that a literal "may contain at most one `.`" and
that a second ends it in an error. That is why this is an `ERR-` ticket and not a `LANG-` one:
no rule has been decided that the compiler fails to follow.

**Settled (2026-12-26, by the language owner):** approach 2: after a fraction, a `.` continues the literal only when a digit follows. The chapter states the rule and carries a **Known gap:** block for `1.5.name`.
[`DEC-32` decision 3](../decisions/dec-32.md#3--a--after-a-numbers-fraction-continues-the-literal-only-when-a-digit-follows) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the ticket does not pick between these.

1. Leave the tokenizer alone and say so in the chapter: a sentence in *Numeric literals that
   are rejected* that a literal followed by a second `.` is an error whatever follows it, with
   a tagged `expect=parse-error:MultipleDecimalPoints` block for `1.5.name`. Keeps `1.2.3` and
   `1.5.` as they are; leaves `1.name` and `1.5.name` rejected by different phases on purpose.
2. Guard the second `.` the way `LANG-3` guarded the first: after a point, a `.` continues the
   literal only when a digit follows it. By reading the code, `1.2.3` stays
   `MultipleDecimalPoints`, so the existing block does not move, while `1.5.name` becomes
   `1.5`, `Dot`, `name` and is rejected by the typer exactly like `1.name`, and `1.5.` becomes
   `SpacedDot` exactly like `1.`. It turns the `1.5.name` assertion in
   `point_after_an_integer_is_decided_by_the_next_character` around, and needs its own tests
   for `1.5.name` and `1.5.`.
3. Remove numeric literals from `Accessible`, so `1.name` is a parse error and the question
   stops at the grammar. That reverses the grammar comment's decision that every literal takes
   an access and leaves the typer to say it only for strings, characters and the rest, so it
   belongs with the owner of [*Records*](../spec/records.md) and is not a tokenizer change.

**Acceptance:** whichever is chosen, `1.name` and `1.5.name` are rejected in the same phase
with a message that names a field read off a number, pinned by tokenizer tests in
`crates/zelkova-syntax/src/parser/tokenizer.rs` (or, for the first approach, by the chapter
block and the existing tokenizer assertion left as is, with the chapter saying why they
differ). Each new test is mutation-checked by reverting the change that constitutes it.
`cargo test --test spec` passes, and `cargo run -- compile std/core` is unchanged.
