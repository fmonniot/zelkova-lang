# ERR-47 · The specialisation-limit note writes two types of one name alike

**Sizing:** small-to-medium. The naming rule exists; `ir::specialise` has no access to it.

**Location:** `crates/zelkova-compiler/src/ir/specialise.rs` — `join`, which writes a type with its
`Display`, a union by its unqualified name; `crates/zelkova-compiler/src/typer/mod.rs` —
`Spellings`, which holds how the checked package writes each module, and is private to the typer.

**Problem:** with `src/Other.zel` declaring `type Box a = Box a` and a derived `Eq` instance for it,

```zel
module App exposing (f)

import Other

type Box a = Box a

instance Eq (Box a) where
  derived

grow : Eq a => a -> Int -> Int
grow x n =
  if x == x then
    grow (Other.Box (Box x)) n
  else
    n

f : Int
f = grow 1 2
```

is rejected, as it should be, with a note saying that the copies "were reached at
`Box (Box (Box (… Int)))`". The two unions alternate and both are written `Box`.

**Approach:** qualify a union in the note when two of one name are in it, as a mismatch does
(`AdtNames`), and spell its module as the package under check does. The pass reads every module of
the build at once, so the spellings have to be those of the package whose module the error is drawn
in.

**Decided:** the spellings travel with the module. `CheckedModule` carries the `Spellings` its
check built from the interfaces it was checked against, and `ir::specialise` reads those of the
module the error is drawn in. Passing the pass a table of every package's spellings was the
alternative, and needs the driver to build one it has no other use for. Only the note of
`Error::Unbounded` changes.

**Acceptance:** a test pins that the note for the source above writes the two unions differently,
and that a note with one `Box` still writes `Box`. It is mutation-checked.

**Found while:** reviewing `BUG-41`. It predates it.
