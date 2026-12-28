# BUG-60 · An operator emits a call to a local name when one hides the function it stands for

**Severity:** high (a program that checks is miscompiled: it throws, or computes with the wrong
function when the local is one of a type that fits).

**Location:** `crates/zelkova-js/src/lib.rs` — `Emitter::value`'s and `Emitter::application`'s
`ReferenceKind::TopLevel` arms, which write the bare name of a declaration of this module, and
`mangle`, which gives a local of the same spelling the same JavaScript name.

**Problem:** an `infix` declaration's operator is resolved to the function it names, whatever is
in scope where the operator is used, so the IR holds a `TopLevel` reference under a binder of the
same spelling. The emitter writes both as one identifier, and JavaScript reads the inner one. A
name the source writes cannot do this, since the source's own scoping makes it the local.

```zel
module Cap exposing (..)

import Basics exposing (..)

infix left 6 (<+>) = plus

plus : Int -> Int -> Int
plus a b =
  a + b


f : Int -> Int
f plus =
  plus <+> 1
```

emits

```js
function f(plus) {
  return plus(plus, 1n);
}
```

and `f(1n)` throws `plus is not a function`. A lambda's parameter, a pattern's variable and a
`let` binding capture it the same way. With the declarations above, both ends of the severity
show in a `let`:

```zel
q n =
  let
    plus = n <+> 1
  in
  plus

r n =
  let
    plus a b = a - b + 0 * n
  in
  1 <+> n
```

`q 5` throws a `ReferenceError`, since the `const` reads itself, and `r 5` answers `-4` where the
operator's answer is `6`. An operator another module declares is imported under a
name holding a `$`, which no local has, so only the module that declares the operator is affected.

Found while working [`GEN-27`](README.md) (closed), which added `let` to the binders that can do
it. The parameter's case was there before, so it was left out of that change.

**Fix:** give one of the two another name where they meet: either every binder that repeats the
name of a declaration of the module, or only a declaration that some local repeats and a
`TopLevel` reference reaches. The ticket does not pick. The first renames in modules that are
right today, the second needs a pass over the module before it is emitted. `mangle`'s doc comment
lists the names the new one has to stay apart from.

**Acceptance:** a test in `crates/zelkova-js/tests/javascript.rs` for the program above, with a
parameter, a lambda's parameter, a pattern's variable and a `let` binding each named `plus`, and
a fixture run by `node --test 'tests/js/**/*.mjs'` in which each computes the operator's answer.
