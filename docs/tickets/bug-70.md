# BUG-70 · A non-ASCII character earlier on a line moves the column the layout pass compares

**Severity:** low (needs a non-ASCII character before a token whose column the layout pass
compares, on the same line)
**Location:** `crates/zelkova-syntax/src/position.rs` — `Position::increment_by`;
`crates/zelkova-syntax/src/parser/tokenizer.rs` — `Tokenizer::next_char`;
`crates/zelkova-syntax/src/parser/chunk.rs` — `end_of`
**Problem:** A column is counted in bytes of UTF-8. The layout pass compares these numbers, so
a character of more than one byte shifts every column after it on its line. In the module
below `é` is two bytes, and the second branch is lined up under `On`:

```
module P exposing ()

type Flag
  = On
  | Off

f é = case é of On -> 1
                Off -> 0
```

`zelkova compile` rejects it:

```
error: this line is not indented far enough
  ┌─ p:src/P.zel:8:17
  │
8 │                 Off -> 0
  │                 ^^^ this token starts at column 17, but its block requires column 19 or more
  │
  = the block it belongs to (the branches of a `case … of`) starts on line 7
```

With 18 spaces, two columns right of `On`, the module compiles. With `e` in place of `é` the
16-space form compiles.

The bindings of a `let` go the same way. `b` here is lined up under `a` and is rejected with
"this token starts at column 11, but its block requires column 12 or more":

```
module P exposing ()

f é = let a = 1
          b = 2
      in a
```

The number a message states also disagrees with the one the diagnostic's header states, which
counts characters. For `{- é -} module P exposing ()` the header says `src/P.zel:1:9` and the
label says "this token starts at column 10".

**Where columns are computed and read:**

- `Tokenizer::next_char` advances a `Position` by `c.len_utf8()`, and `Position::increment_by`
  adds that one number to both the byte offset and the column.
- `chunk::end_of` computes the position past the last character the same way, and its doc
  comment says a column advances by a character's byte length.
- `crates/zelkova-syntax/src/parser/layout.rs` compares `Position::column` against the column
  of each open context. `Chunks::cuts` (`chunk.rs`) tests for column 1, and `branch_arrow`
  (`parser/mod.rs`) compares the columns of a branch's lines.
- `crates/zelkova-syntax/src/parser/error.rs` prints `Position::column` in layout messages.
- The diagnostic header is computed by `codespan_reporting` from byte offsets, and the
  language server converts byte offsets itself (`crates/zelkova-lsp/src/position.rs`, in
  UTF-8 bytes or UTF-16 units as the client negotiates). Neither reads `Position::column`.
  The byte offsets must stay bytes.

**The spec:** [Layout](../spec/layout.md) states its rules in columns and does not say what
one column is. [*Source text*](../spec/lexical-structure.md#source-text) says a file is UTF-8
and says nothing about columns.

**Fix:** Count `Position::column` in something other than bytes, keep `Position::absolute` in
bytes, and state the unit in `docs/spec/layout.md`.

The ticket does not pick the unit. The candidates:

- A Unicode scalar value. It needs no table, and is what the diagnostic header counts. A
  combining mark or a wide character still shifts the columns after it against the screen.
- A grapheme cluster. A combining sequence counts once. It needs the segmentation tables of a
  crate or of our own.
- A display width, two for East Asian wide characters and emoji. It is closest to what a
  monospace editor shows, and editors and fonts disagree on it.

An identifier holds no combining mark
([*Identifiers*](../spec/lexical-structure.md#identifiers)), so the first two differ only for
text in a literal or a comment.

Found in the review of the pull request that closed `ERR-48`. The counting predates it and is
outside what that ticket asked for.

**Acceptance:** `docs/spec/layout.md` says what one column counts, with a tagged example
holding `é` before a first branch and a second branch lined up under it. Tests in
`crates/zelkova-syntax/tests/parser/layout.rs` show that the layout pass accepts both programs
above, rejects the first with 18 spaces before `Off`, and states column 9 for the `module` in
`{- é -} module P exposing ()`. `cargo test --workspace` passes.
