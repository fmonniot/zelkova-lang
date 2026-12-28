# BUG-63 · An instance derived in another module calls the class module's functions by their bare names

**Severity:** high (a program that checks throws as it loads, or computes with the wrong function
when the deriving module has one of the same name).

**Location:** `crates/zelkova-compiler/src/canonical/derivation.rs`, which places a class's
derivation in the instance as it was canonicalized in the class's module, `VarTopLevel` names
included; `crates/zelkova-compiler/src/typer/mod.rs` — the arm that turns `VarTopLevel` into
`ReferenceKind::TopLevel`; and `crates/zelkova-js/src/lib.rs` — `Emitter::top_level`, which reads
the unqualified part of the name.

**Problem:** a reference to a declaration of the class's module is a `TopLevel` one, "a declaration
of this module", in the IR of every module that derives the class. With

```zel
module Cls exposing (Rank, plus)

import Basics exposing (..)

plus : Int -> Int -> Int
plus a b =
  a * 2 + b

class Rank a where
  rank : a -> Int

  derived rank
    atConstructor p = plus 5 1
    combine a b = a
```

```zel
module Use exposing (..)

import Basics exposing (..)
import Cls exposing (Rank)

type Two = T | U

instance Rank Two where
  derived

a3 : Int
a3 = rank U
```

`zelkova compile` succeeds, and loading `Use.mjs` throws `ReferenceError: plus is not defined`. Give
`Use` a `plus a b = a * 1000 + b` of its own and `a3` is `5001`, where the answer is `11`. An operator
of `Cls` in the derivation does the same as the function it stands for. An instance derived in
`Cls` is right.

`ir::specialise` turns such a name into an import when it copies code into another module (its
`TopLevel(name) if self.source != self.using` arm). An instance with no context is not a copy.

[`BUG-58`](bug-58.md) is the neighbouring case, a declaration the class's module does not expose,
which is refused before it is emitted and needs a decision. This one does not: the name is exposed.

**Fix:** make the reference what an imported name is, with the arity its call needs, where the
derivation is placed in a module that is not the class's or where the reference is translated. What
else reads `TopLevel` as "of this module" (`initialisation_items`, the cycle check, `ir/tail.rs`)
is then right as it stands.

**Acceptance:** both programs above evaluate `a3` to `11`, in a fixture run by `node --test
'tests/js/**/*.mjs'`, with the derivation written with `plus` and with an operator; a test in
`crates/zelkova-compiler/tests/ir.rs` pins the kind of the reference. Each is mutation-checked.

**Found while:** reviewing `BUG-60`. It predates it.
