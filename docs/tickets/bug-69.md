# BUG-69 · A record is accepted for a class whose superclass has no answer for it

**Severity:** low (it takes a class with a derivation whose superclass has none; the program is
still rejected when the superclass is used, at the constrained function and not at the use that
asked too much of it).

**Location:** `crates/zelkova-compiler/src/typer/classes.rs` — `entail`'s `Type::Record` arm.

**Problem:** a constraint on a class
[provides its superclasses](../spec/type-classes.md#superclasses), and a declared or `derived`
instance is held to having them. A record has no instance to be held to that. `entail` asks that
the class be derivable and that each field answer for it, and nothing asks whether the record
answers for the class's superclasses. With

```zel
module App exposing (h)

class Base a where
  base : a -> Bool

class Base a => Top a where
  top : a -> a -> Bool

  derived top
    matched = True
    differed _ _ = False
    combine x y =
      y

instance Base Bool where
  base _ =
    True

instance Top Bool where
  top x _ =
    x

useTop : Top a => a -> Bool
useTop x =
  top x x

h : Bool
h =
  useTop { x = True }
```

`cargo run -- compile` checks the module and exits 0, though no record answers for `Base`. When
the body of `useTop` is `base x`, the build fails after the check, in `ir::specialise`, with the
caret on `base` in `useTop`, which is correct as written:

```
error: [App] no instance of `Base` at `{ x : Bool }` was found for the use in `useTop`
  = a record is walked by the derivation of its class, and this class has none to walk it with
```

**Found while:** reviewing `BUG-67`, and left there. It predates it, and needs one package only.

**Fix:** in the record arm, ask each superclass of the class of the record too, before or after
the fields. `ClassTable::class` gives the class's signature where the module can read it. A class
the module knows only by name, from `Interface::derivable_classes`, has no signature there, so its
superclasses are out of reach: carrying them as well, or leaving that case to `ir::specialise`, is
not decided here.

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` rejects the source above with
`NoRecordInstance` for `Base` and a caret on the use in `h`, and accepts it once `Base` carries a
derivation; both are mutation-checked. `cargo run -- compile std/core` and
`cargo run -- test std/core` are unchanged.
