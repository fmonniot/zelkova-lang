# ERR-48 · A misaligned `case` branch is told of a column no line can be indented to

**Sizing:** small (a note or a label on one existing diagnostic)
**Location:** `crates/zelkova-syntax/src/parser/error.rs` — the `LayoutError::MisalignedBranch`
arm; `crates/zelkova-syntax/src/parser/layout.rs` — `LayoutError::MisalignedBranch`,
`Layout::misaligned_branch`
**Problem:** A first branch on the line of its `of` fixes the column of every later branch, and
that column can have an odd number of spaces before it, which indentation cannot produce
([*Indentation is measured in two-space levels*](../spec/layout.md#indentation-is-measured-in-two-space-levels)).
The diagnostic names that column all the same. Here `Off` is written under 24 spaces:

```
describe f = case f of On -> 1
                        Off -> 0
```

The error is "this branch starts at column 25, but the branches of its `case` start at column
24", with the note "every branch of a `case … of` starts on the column of the first one".
Following it means writing 23 spaces, which is rejected as an odd number of spaces. The fix the
user needs is to move the first branch to a line of its own, and, a branch having to start
right of its `case`, usually the `case` too. Neither the label nor the note says so.

Found in the review of the pull request that closed `BUG-59`, and left out of it because that
ticket is about which column is accepted, not about what the diagnostic says.

**Approach:**
1. When `branch_column` leaves an odd number of spaces before it (`branch_column` is even),
   say in a note that no line can be indented to that column, and to start the first branch on
   a line of its own. The `nested_column` form of the error names two columns, and either or
   both may be out of reach; word it for those cases too.
2. Keep the current wording where the column can be reached.

**Acceptance:** A test in `crates/zelkova-syntax/tests/parser/layout.rs` renders the diagnostic
for the program above and finds the advice to move the first branch to its own line; a
misaligned branch whose siblings start after an even number of spaces does not get it.
`cargo test --workspace` passes.
