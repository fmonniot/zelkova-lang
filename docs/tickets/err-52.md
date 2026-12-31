# ERR-52 · A compound type's label can name a text that did not supply the failing part

**Sizing:** medium (a solution has one cause, and this needs one for each part of its type)
**Location:** `crates/zelkova-compiler/src/typer/mod.rs` — `Solution`, `Solution::rewrite`,
`Constraint::component`
**Problem:** The secondary label of a mismatch inside a compound type can name a tuple or a list
that holds only a variable where the type disagrees, while the type was supplied somewhere else.
With `idc : Color -> Color`:

```
f c x =
  if c then (x, 1) else if x == 2 then (1, 1) else (idc Red, 1)
```

The primary label is under `idc`, and the secondary one is under `(x, 1)`, "expected because of
this tuple". That tuple says nothing about `Int` for its first element: the `2` in `x == 2` does.
`if c then [x] else if x == 2 then [1] else [idc Red]` labels `[x]` in the same way.

**Cause:** `(x, 1)` gives the type of the `if` its shape, so the solution's cause is that tuple.
The type of `x` arrives later, and rewrites the solution's type and not its cause.
`Constraint::component` hands that one cause to every part.

**Approach:** Not decided. The cause would have to be kept for each part of a type that is
solved apart from the whole.

**Acceptance:** A test in `crates/zelkova-compiler/tests/typer.rs` checks the two programs above
and finds no secondary label on `(x, 1)` or on `[x]`: it is on the `2` of `x == 2`, or there is
none.

Found in the review of the pull request that closed `ERR-49`.
