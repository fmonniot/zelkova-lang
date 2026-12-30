# BUG-66 · A superclass is not given through a class no import exposes

**Severity:** low (a correct program is rejected; it takes an exposed class whose superclass the module keeps to itself)
**Location:** `crates/zelkova-compiler/src/typer/classes.rs` — `ClassTable::of`, `ClassTable::provide`; `crates/zelkova-compiler/src/canonical/mod.rs` — `Module::to_interface`
**Problem:** [*Superclasses*](../spec/type-classes.md#superclasses) says a superclass is implied by the subclass. `ClassTable::provide` walks from a given class to its superclasses through each class's signature, and an interface carries the signature only of a class its module exposes, or of an unexposed one whose member a derivation of an exposed class names (`Interface::derivation_classes`). The walk stops at any other class, so what lies above it is not given.

`g` here is rejected with a missing `Top` constraint:

```
module Main exposing (Top, Sh)

class Top a where
  top : a -> Bool

class Top a => Middle a where
  middle : a -> Bool

class Middle a => Sh a where
  sh : a -> a -> Bool
```

```
module Other exposing (g)

import Main exposing (Top, Sh)

g : Sh a => a -> Bool
g x =
  top x
```

Giving `Sh` a derivation that names `middle` makes `g` check, so whether it does depends on what an unrelated derivation mentions.

`ClassTable::of`'s doc comment also describes a superclass declared in a module that is not imported; that case has not been reproduced.

Found while working on `BUG-58`, and left there: it is about which class signatures an interface carries for the givens, whatever any derivation names.

**Fix:** have an interface carry the signature of every superclass, transitively, of each class it exposes, for the type checker alone, as `derivation_classes` is carried. Whether an exposed class may have an unexposed superclass at all is a language question this ticket does not reopen.

**Acceptance:** a test in `crates/zelkova/tests/pipeline.rs` checks the two modules above with no error, and `Other` still cannot name `Middle` or `middle`.
