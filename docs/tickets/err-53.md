# ERR-53 · A branch mismatch explained by an operator does not say the branches must agree

**Sizing:** small.
**Location:** `crates/zelkova-compiler/src/typer/unifier.rs` — `unify_variable`, where it replaces
a cause that is still `untyped`; `crates/zelkova-compiler/src/typer/mod.rs` — `Cause::rule`
**Problem:** With

```
module P exposing ()

n : Int
n = 1

f c x y =
  if c then (n + x) else if c then x else (x == 2)
```

`zelkova compile` prints, after the error for the missing annotation:

```
error: [P] cannot match `Bool` with `Int`
  ┌─ p:src/P.zel:7:46
  │
7 │   if c then (n + x) else if c then x else (x == 2)
  │                -                             ^^ the expression being applied
  │                │
  │                expected because of this application
  │
  = in the declaration of `f`
```

Both labels are right. Nothing says why the result of `==` has to agree with that of `+`: the note
"every branch of an `if` must have the same type" is missing. It is printed when a branch supplies
the type itself, as in `if c then 2 else idc Red`.

**Cause:** `Cause::link` holds the reason the note is read from. Where a constraint reads a type off
a side that only a link had rewritten, `unify_variable` replaces the cause with the constraint's
`own_cause()`, which has no link.

**Approach:** keep the link when replacing the cause:

```rust
cause = super::Cause {
    link: cause.link.or(Some((cause.reason, cause.span))),
    ..constraint.origin.own_cause()
};
```

The review that found this ran the change over 1500 generated programs: the 45 that had lost the
note printed it again, their output did not change otherwise, and the tests of
`crates/zelkova-compiler/tests/typer.rs` passed.

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` checks that the error for the
program above has the note and keeps both labels. It is mutation-checked.

Found in the second review of the pull request that closed `ERR-49`, and left out of it because a
pull request takes only blocking findings after its first round of fixes.
