# BUG-61 · A `let` pattern that binds no variable is never compared with its value's type

**Severity:** low (a program that should be rejected is accepted; the value is computed and nothing
reads a part of it, so no wrong answer follows).

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `translate_let`, which lowers a
destructuring binding to a hidden binding of the value and one binding per variable of the pattern,
each a `case` marked `CaseForm::Destructure`.

**Problem:** the pattern reaches the type checker only inside those per-variable bindings, so a
pattern with no variable leaves nothing behind:

```zel
f : Int -> Int
f n =
  let
    (_, _) = n
  in
  n
```

checks, and so does `() = 4`. With a variable, `(x, _) = n` is a type error. For the same reason
`zelkova_js::emit` does not see a constructor that did not resolve in such a pattern. The driver
never emits such a module, since canonicalization has reported the name.

**Fix:** keep the pattern where it binds nothing, for example as one `Destructure` match whose
branch answers the value itself. What the IR and the emitter then hold for it must still evaluate
the value once and test nothing.

**Acceptance:** both programs above are type errors with a caret, pinned in
`crates/zelkova-compiler/tests/typer.rs` and mutation-checked; `let _ = n` and `(_, _)` of a real
pair are still accepted, and the pair's value is still evaluated once.

**Found while:** reviewing `GEN-27`. It predates it.
