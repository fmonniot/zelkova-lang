# LANG-95 · Two imports exposing one class are not reported as ambiguous; the last import wins

**Sizing:** small-to-medium. `LANG-30` did the same for the type, constructor and operator
tables, which is the model; a class adds an error variant and the places that read a class by
its written name. What could make it bigger: the class's *members* are values and already ambiguous
through `AmbiguousVariables`, so the order the two errors arrive in may need settling.

**Location:** `crates/zelkova-compiler/src/canonical/environment.rs` — `RootEnvironment::classes`
(a `HashMap<Name, QualName>`), `insert_foreign_class` (`env.classes.insert(qualify(class_name), …)`
overwrites an earlier import's entry), `find_class`; the readers in
`crates/zelkova-compiler/src/canonical/classes.rs` — the instance head's `ClassNotFound` lookup
in the function above `instance_head_type`, and the constraint resolution in an annotation's
context; `crates/zelkova-compiler/src/canonical/mod.rs` — `Error::AmbiguousTypes`, the shape to
copy.

**Decided ([`docs/spec/name-resolution.md`](../spec/name-resolution.md), *Ambiguous rather than
unresolved*):** two imports exposing one unqualified spelling make it ambiguous wherever it is
written, "in every namespace". A class shares the types namespace (the table at the top of the
chapter), so it is covered.

**Problem:** `LANG-30` moved the type, constructor and operator tables to `Provided`, so two
imports exposing one spelling report an ambiguity. The class table, `classes`, was outside its
three tables and is still a plain map that the last import overwrites. With `Widget` and
`Gadget` each declaring `class Cls`:

```zel
module Main exposing (f)

import Widget exposing (Cls)
import Gadget exposing (Cls)

f : Cls a => a -> a
f x =
  x
```

compiles with `cargo run -- compile` (exit 0). `Cls` resolves to `Gadget.Cls`, silently, and
`instance Cls Foo where …` in the same module binds to `Gadget`'s class likewise. Reproduced
against the tree at the head of the `LANG-30` branch.

Found while reviewing `LANG-30` (PR 400); left unfixed there because that ticket named three
tables, and the chapter carries a **Known gap:** paragraph citing this ticket.

**Approach:**

1. Hold `classes` as `Provided<QualName>` and insert through `insert_imported`, as `types`
   does; a class a module declares is `Provided::Own`.
2. Add an `AmbiguousClasses` error (message in the user's vocabulary, a label on the written
   class and a note naming the candidates, as `AmbiguousTypes` does) and raise it from
   the two readers above where `find_class` answers `Many`.
3. Delete the **Known gap:** paragraph under *Ambiguous rather than unresolved* in
   `docs/spec/name-resolution.md`, and add an `expect=canonical-error:AmbiguousClasses` block
   beside the other three.

**Acceptance:** `cargo test --test spec` is green with the new block retagged as above and the
paragraph gone; `crates/zelkova-compiler/tests/canonical.rs` gains a case for each reader (a
constraint in an annotation, an instance head), each mutation-checked by making the reader take
the first candidate. `cargo run -- compile std/core` and `cargo run -- test std/core` are
unchanged.
