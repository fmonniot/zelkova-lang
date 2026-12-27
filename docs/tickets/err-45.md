# ERR-45 · A mistyped `let` body is blamed across the whole `let`

**Sizing:** small.

**Location:** `crates/zelkova-compiler/src/typer/constraint.rs` — `walk`'s `TypedTermKind::Let` arm,
the `Reason::LetBody` equation.

**Found while:** closing `ERR-17`.

**Problem:** with `type Color = Red` in scope,

```zel
f : Int
f =
  let
    y = 1
  in
    Red
```

reports the mismatch with the label ``the body of this `let` `` under everything from `let` to
`Red`. The equation carries the `let`'s span, while the text its reason describes is the body
alone. It shows only when the body has no equation of its own, as a name has none: a literal body
is blamed at the literal.

**Approach:** give the equation `body.span`. Check which existing caret tests read the wider span,
and which side is then the text under the caret (`Constraint`'s *What the two sides mean*).

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` asserts that the source above
has its primary label under `Red` and the secondary under `f : Int`. It is seen red before the
change. `cargo test --workspace` stays green.
