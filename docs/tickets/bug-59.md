# BUG-59 · A `case` branch one column right of its siblings is accepted

**Severity:** low (it takes a first branch on an even column, which the two-space rule leaves
only to a branch on the line of its `of` or after a comment; the program means what it looks
like).

**Location:** `crates/zelkova-syntax/src/parser/layout.rs` — the `(Token::Arrow,
Context::CaseBlock(Some(min_indent)))` arm of `Layout::layout_token`, which gives a
`Context::CaseBranch` an `indent` of `min_indent + 1`, and step 2, which closes a `CaseBranch` at
a token whose column is at or left of that `indent`.

**Problem:** [*The first branch fixes the column for all of
them*](../spec/layout.md#the-first-branch-fixes-the-column-for-all-of-them) makes a branch right
of its siblings an error. This compiles, with `On` in column 24 and `Off` in column 25:

```zel
module Odd exposing (..)

type Flag
  = On
  | Off

describe : Flag -> Int
describe f = case f of On -> 1
                        Off -> 0
```

`Off` is at the branch's `indent`, so step 2 closes the branch above, and the `CaseBlock` left on
top only refuses a token left of its column. A branch two or more columns right is refused, as
`LayoutError::MisalignedBranch`. Found while working ERR-11, which changed diagnostics only.

**Fix:** a token that would begin a branch, with a `CaseBlock(Some(min))` innermost, has to be on
`min`. Raise `LayoutError::MisalignedBranch` when it is right of it. The check must not fire on a
token inside a pattern that spans lines, whose context is the `CaseBlock` too.

**Acceptance:** the program above is refused with `LayoutError::MisalignedBranch` on `Off`, pinned
by a test in `crates/zelkova-syntax/tests/parser/layout.rs`; a pattern written over several lines
still parses; `cargo run -- compile std/core` still exits 0.
