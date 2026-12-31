# ERR-50 · "Not indented far enough" states a minimum for a block that has one column

**Sizing:** small-to-medium (one diagnostic and its note; more if the case of a line between
two nested `case`s is to name both columns, which the layout error does not carry today)
**Location:** `crates/zelkova-syntax/src/parser/error.rs` — `Error::diagnostic`'s
`LayoutError::LayoutError` arm, `unreachable_column_note`;
`crates/zelkova-syntax/src/parser/layout.rs` — `LayoutError::LayoutError`,
`Offside::min_indent`
**Problem:** The branches of a `case … of` each start on one column, and so do the bindings of
a `let`. A line left of that column is reported as needing that column "or more". No column
past it is accepted, and when it is even no line can be indented to it at all, as columns
count from 1 and indentation goes in steps of two spaces.

```
module P exposing ()

type Flag
  = On
  | Off

describe f = case f of On -> 1
                      Off -> 0
```

`zelkova compile` prints, for the 22 spaces before `Off`:

```
error: this line is not indented far enough
  ┌─ p:src/P.zel:8:23
  │
8 │                       Off -> 0
  │                       ^^^ this token starts at column 23, but its block requires column 24 or more
  │
  = the block it belongs to (the branches of a `case … of`) starts on line 7
```

No line can start on column 24. With 24 spaces the line is rejected as "indented further than
the ones above it", and only that message says that column 24 cannot be indented to and what
to write instead.

A line between the columns of two nested `case`s reads the same way. In the module below the
outer branches are on column 20 and the inner ones on column 36, and `Off` has 26 spaces:

```
gg a b = case a of On -> case b of On -> 1
                          Off -> 3
```

```
this token starts at column 27, but its block requires column 36 or more
```

The bindings of a `let` are reported in the same words. With 10 spaces before `b`,

```
f e = let a = 1
          b = 2
      in a
```

compiles, and in the form `fg e = let a = 1`, which puts `a` a column later, it says "this token
starts at column 11, but its block requires column 12 or more". With 12 spaces before `b` in the
first form, the line continues `a = 1` and is an unexpected `=`.

The same words are right for a block that has a minimum, such as the body of a branch.

**Approach:**

1. In the `LayoutError::LayoutError` arm, tell the contexts whose column is exact from those
   with a minimum, and for the first say which column the line has to start on, with no
   "or more".
2. When that column is even, add the advice that applies: for a `case`, a first branch on a
   line of its own, as `unreachable_column_note` words it; for a `let`, a first binding on a
   line of its own ([*Where `in` goes*](../spec/layout.md#where-in-goes)).

**Decided by the language owner:** a line between the columns of two nested `case`s names both,
the nested one's and that of the `case` around it, as the error for a branch too far right does
(`branch_column` and `nested_column`). For the second program above those are columns 36 and 20.
The layout error carries the outer column too. A label says "has to start on column N"; the rest of
the wording is the implementer's, in the words the too-far-right error already uses.

[*The first branch fixes the column for all of
them*](../spec/layout.md#the-first-branch-fixes-the-column-for-all-of-them) already says that
no line can be indented to such a column, so the chapter needs no change.

Found in the review of the pull request that closed `ERR-48`, which added the advice to the
error for a branch that is too far right and left this one, a different error, as it was.

**Acceptance:** Tests in `crates/zelkova-syntax/tests/parser/layout.rs` check the diagnostic of
each of the three programs above, the `let` one with `fg`: no label says "or more", the second
names columns 36 and 20, and the first says that no line can be indented to column 24 and to start
the first branch on a line of its own. A body that is not indented far enough still says "or more".
`cargo test --workspace` passes.
