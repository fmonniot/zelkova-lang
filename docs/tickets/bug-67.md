# BUG-67 · A record is refused where the class required of it is declared in a package not depended on

**Severity:** low (a correct program is rejected, with an error that says something false; it takes
three packages, a class no exposed class has as a superclass, and a value of record type).

**Location:** `crates/zelkova-compiler/src/typer/classes.rs` — `ClassTable::of`, which fills the
derivable set; `crates/zelkova-compiler/src/lib.rs` — `Interface::derivable_classes`,
`Interface::superclasses`; `crates/zelkova-compiler/src/canonical/mod.rs` — `Module::to_interface`.

**Problem:** [*Records and derivation*](../spec/records.md#records-and-derivation) has a class reach
a record through its derivation. The type checker knows a class is derivable from the interfaces the
module under check can read, and a module of another package cannot read those of a package its own
does not depend on. With `app` depending on `middle` only and `middle` on `lower`, `lower` declares

```zel
module Lower exposing (Top)

class Top a where
  top : a -> a -> Bool

  derived top
    matched = True
    differed _ _ = False
    combine x y =
      y

instance Top Bool where
  top x _ =
    x
```

`middle` exposes a function constrained by `Top`

```zel
module Middle exposing (useTop)

import Lower.Lower exposing (Top)

useTop : Top a => a -> Bool
useTop x =
  top x x
```

and `app` uses it at a record:

```zel
module App exposing (h)

import Middle.Middle exposing (useTop)

h : Bool
h =
  useTop { x = True }
```

`cargo run -- compile app` checks `lower` and `middle`, and fails in `App`:

```
error: [App] there is no instance of `Top` for the record type `{ x : Bool }`
  = in the declaration of `h`
  = a record type is the head of no instance, so a class reaches one only by saying how it is derived, and a derivation walks a record's fields
  = `Top` carries no derivation
```

The context of an instance is refused the same way: with `middle` declaring a type `Box a`, a class
`Has` and `instance Top a => Has (Box a)`, `has (Box { x = True })` in `app` reports that `Top`
carries no derivation.

The program compiles when `app` also depends on `lower`, when the three modules are one package, and
when `middle` also exposes a class that has `Top` as a superclass
(`class Top a => Sh a`), which puts `Top`'s signature in `Interface::superclasses`.

**Found:** while closing `BUG-66`, which carries the signatures of the superclasses of exposed
classes, and left there: `Top` here is above no exposed class, and is named only by a constraint.

**Fix:** what says that a class is derivable has to reach a module that meets the class only in a
constraint of something it imports. Which declarations of an interface make their module carry it,
or whether it travels through imports as instances do, is not decided here.

**Acceptance:** tests in `crates/zelkova/tests/pipeline.rs` compile the three packages above, and
the instance-context form, with no error, `app` depending on `middle` only, and each is
mutation-checked. `app` naming `Top` or `top` is still refused.
