# BUG-58 · A derived instance in another module cannot reach a declaration its class's derivation names and the class's module does not expose

**Severity:** medium (an ordinary program is refused, with a message that blames the use of the
member and names neither the derivation nor the declaration it cannot reach; nothing is
miscompiled when the name is not exposed, and [`BUG-63`](README.md) was what happened when it is).

**Location:** `crates/zelkova-compiler/src/canonical/derivation.rs`, which places a class's
derivation bindings in a derived instance as that instance's members, whatever module declares
the class; `crates/zelkova-compiler/src/typer/mod.rs` — `type_check_recovering`, whose
environment holds what each imported interface *exposes*, and `solve`, which turns the missing
name into `Solved::UnboundName` and reports nothing; `InstanceCheck::binding`, where that answer
becomes an unchecked member with no error behind it.

**Problem:** a derivation's binding may name any declaration of its class's module. Placed in an
instance another module derives, it names a declaration that module's interface does not
publish, so the generated member is walked past. With a package of two modules depending on
`std/core`:

```zel
module Main exposing (Sh)

class Sh a where
  sh : a -> a -> Bool

  derived sh
    matched = helper
    differed _ _ = False
    combine x y = helper

helper : Bool
helper = True
```

```zel
module Other exposing (D, g)

import Main exposing (Sh)

type D = D | E D

instance Sh D where
  derived

g : D -> Bool
g a = sh a a
```

`zelkova compile` lists both modules as checked and then fails with "`sh` has nothing to
specialise, but `g` uses it as a name that asks for an instance", under `sh` in `Other`. Adding
`helper` to `Main`'s `exposing` list makes the same package compile. An instance derived inside
`Main` works either way.

**Found:** while working BUG-55, which left this the one way a declaration of a module that has
no error can be `Solved::UnboundName`. It predates that ticket.

**Fix:** undecided, because [*A class says how it is
derived*](../spec/type-classes.md#a-class-says-how-it-is-derived) does not say whether a
derivation may name a declaration its module keeps to itself.

1. **It may.** The interface publishes the signature of every declaration a derivation of an
   exposed class names, apart from `values`, the way `Interface::infix_functions` carries the
   function behind an exposed operator, and the emitter exports it. An unannotated one needs its
   type published too, or an annotation required of it.
2. **It may not.** Canonicalization reports the name at the derivation, in the module that
   declares the class, when the class is exposed and the name is not.

**Acceptance:** under the first, the package above compiles and `g (E D)` evaluates to `True`;
under the second, it fails with an error whose label is on `helper` in the derivation of `sh`.
Either way a test in `crates/zelkova/tests/pipeline.rs` pins it, the chapter states the rule, and
`Solved::UnboundName`'s doc comment in `crates/zelkova-compiler/src/ir/mod.rs` loses its second
bullet.
