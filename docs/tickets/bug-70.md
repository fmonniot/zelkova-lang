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

**Decided ([*A column is one character*](../spec/layout.md#a-column-is-one-character),
[`DEC-34` decision 1](../decisions/dec-34.md#1--a-column-is-one-unicode-scalar-value)):** a column
is one Unicode scalar value.

**Fix:** Advance `Position::column` by one for each `char`, and keep `Position::absolute` in
bytes. The chapter already states the rule: its example is tagged for what the compiler does today,
and becomes `expect=ok` when this lands, with the **Known gap:** paragraph removed.

Found in the review of the pull request that closed `ERR-48`. The counting predates it and is
outside what that ticket asked for.

**Acceptance:** the example in [*A column is one
character*](../spec/layout.md#a-column-is-one-character) is `expect=ok` and has no **Known gap:**
paragraph. Tests in
`crates/zelkova-syntax/tests/parser/layout.rs` show that the layout pass accepts both programs
above, rejects the first with 18 spaces before `Off`, and states column 9 for the `module` in
`{- é -} module P exposing ()`. `cargo test --workspace` passes.
