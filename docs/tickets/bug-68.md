# BUG-68 · A derivation that uses an instance cannot be derived where the class its context requires is out of reach

**Severity:** low (a correct program is rejected, with an error that says something false; it takes
a derivation using an instance whose context requires a class of the instance's type argument, a
package deriving the class that does not depend on that class's package, and a type argument the
class reaches only by being derivable, as a record is).

**Location:** `crates/zelkova-compiler/src/canonical/derivation.rs` — `imported_declarations`,
which gathers the classes a class's interface carries; `crates/zelkova-compiler/src/typer/classes.rs`
— `ClassTable::of`.

**Problem:** [*What a derivation may name*](../spec/type-classes.md#what-a-derivation-may-name) lets
a derivation name a declaration of a module the deriving package cannot import, and the class
module's interface carries what checking it needs: each class whose member is named, each class in
the context of a named value, and their superclasses. The classes an instance's context names are
not among them. With `a` depending on `b` only, `b` on `c` and `d`, and `c` on `d`, `d` declares a
derivable class `Top`, `c` declares

```zel
module Third exposing (Has, Box(..))

import Lower exposing (Top)

type Box a
  = Box a

class Has a where
  has : a -> Bool

instance Top a => Has (Box a) where
  has _ =
    True
```

and `b`'s derivation uses that instance at a record:

```zel
module Shape exposing (Same)

import Third

class Same a where
  same : a -> a -> Bool

  derived same
    matched = Third.has (Third.Box { x = True })
    differed _ _ = False
    combine x y =
      y
```

`b` checks, and a `derived` instance of `Same` in `a` is refused:

```
error: [Main] there is no instance of `Top` for the record type `{ x : Bool }`
  = in the binding of `same` in the instance `Same Switch`
  = `Top` carries no derivation
```

`a` has the instance, which every importer of a module is given, and no signature for `Top`.

**Found:** while addressing the review of the pull request that closed `BUG-65`, and left there.
[BUG-67](bug-67.md) is the same refusal where the class is met through something the module itself
imports; a fix that travels with a module's imports may not reach this one.

**Fix:** the interface carries the classes the contexts of the instances a derivation can use name,
or whatever settles `BUG-67` is made to cover them. Which is not decided here.

**Acceptance:** a test in `crates/zelkova/tests/pipeline.rs` compiles the packages above with no
error, and is mutation-checked.
