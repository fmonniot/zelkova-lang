# BUG-59 · A `case` branch one column right of its siblings is accepted

**Severity:** low (the accepted program means what it looks like, and the rejected one has a
spelling that parses, one column further right).

**Location:** `crates/zelkova-syntax/src/parser/layout.rs` — the `(Token::Arrow,
Context::CaseBlock(Some(min_indent)))` arm of `Layout::layout_token`, which gives a
`Context::CaseBranch` an `indent` of `min_indent + 1`, and step 2, which closes a `CaseBranch` at
a token whose column is at or left of that `indent`.

**Problem:** a `CaseBranch`'s `indent` is one past the column of its pattern, and step 2 closes
at `column <= indent`, so the column right of the pattern is treated as the pattern's own. Two
rules of [*`case … of`*](../spec/layout.md#case--of) come out wrong.

[*The first branch fixes the column for all of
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

[*A branch body is deeper than its
pattern*](../spec/layout.md#a-branch-body-is-deeper-than-its-pattern) lets a body start on any
column past the branch's. This is rejected with ``unexpected token: the end of the block``, with
`On` in column 24 and `1` in column 25, and parses with `1` further right:

```zel
describe f = case f of On ->
                        1
```

Found while working ERR-11, which changed diagnostics only.

**Fix:** make a `CaseBranch`'s `indent` the column of its pattern, `*min_indent`, and drop the
two `saturating_sub(1)` that compensate for the extra one, in `enclosing_block_column` and where
`branch_continuation` is recorded. A branch one column right is then a continuation that fails as
`LayoutError::MisalignedBranch`, and the body above parses.

The `CaseBlock` of a `case` in a branch body takes its `indent` from that branch's, plus one, so
it moves too: left alone, a line level with a nested `case` no longer closes its block, and
`a_branch_that_ends_a_nested_case_names_both_columns` goes red. Adding one more where the
enclosing context is a `CaseBranch` keeps `zelkova-syntax`'s tests passing.

**Acceptance:** the first program is refused with `LayoutError::MisalignedBranch` on `Off` and
the second parses, each pinned by a test in `crates/zelkova-syntax/tests/parser/layout.rs`;
`cargo run -- compile std/core` still exits 0; the **Known gap:** for this ticket in
`docs/spec/layout.md` is removed, and its block is tagged `expect=parse-error:LayoutError`.
