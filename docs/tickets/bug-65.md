# BUG-65 · A derivation that names an import of its class's module cannot be derived in a package that cannot import the declaring module

**Severity:** medium (an ordinary program is refused, with an error that calls itself a defect in
the compiler).

**Location:** `crates/zelkova-compiler/src/canonical/derivation.rs`, which places a class's
derivation bindings in a derived instance, whatever package declares the class;
`crates/zelkova-compiler/src/typer/mod.rs` — `type_check_recovering`, which reads the interfaces
the module being checked can import, and `Missing::Value` and `Missing::Constructor`, the errors
for a name none of them holds; `crates/zelkova-compiler/src/resolve.rs`, which builds each
package's map of importable modules from its direct dependencies.

**Problem:** [*What a derivation may
name*](../spec/type-classes.md#what-a-derivation-may-name) includes what the class's module
imports. With a package `a` depending on `b`, and `b` on `c`, `b` declares

```zel
module Shape exposing (Same)

import Third

class Same a where
  same : a -> a -> Bool

  derived same
    matched = Third.whenEqual
    differed _ _ = False
    combine x y =
      case x of
        True ->
          y

        False ->
          False
```

`c`'s `Third` exposes `whenEqual : Bool`, and `a` declares

```zel
module Main exposing (Switch, unchanged)

import Shape exposing (Same)

type Switch
  = On
  | Off

instance Same Switch where
  derived

unchanged : Switch -> Bool
unchanged switch =
  same switch switch
```

`cargo run -- compile a`, with both dependencies `wrapped = false`, checks `c` and `b` and then
fails at the word `derived` in `Main`:

```
error: [Main] cannot check the use of `Third.whenEqual`: no module in reach publishes it
  = in the binding of `same` in the instance `Same Switch`
  = the name resolved, so this is a defect in the compiler and not in the source: it was checked against fewer declarations than it was resolved against
```

It fails the same way when `Third` is a module of `b` listed in `b`'s `private-modules`. A
constructor fails too: with `matched` naming `Third.Yes`, the error is "cannot check the
constructor `Yes`: no type in reach declares it". The package compiles when `a` also depends on
`c`, and when `Third` is a public module of `b`.

**Found:** in the review of the change that settled what a derivation may name. It is apart from
[`BUG-58`](bug-58.md), which is about what the class's module declares and does not expose: the
declaration here belongs to another module, whose interface the deriving package cannot read.

**Fix:** what the derived member names has to reach the module that derives the class, without
the name becoming one that module can write. Whether the class module's interface carries it, or
the typer and the IR are given the interfaces of the whole build for placed references, is not
decided here.

**Acceptance:** the package above compiles and `unchanged On` evaluates to `True`, with `Third`
once a module of a third package and once a private module of `b`, and with `matched` naming a
value and a constructor of it. `Main` writing `Third.whenEqual` itself is still refused. Tests in
`crates/zelkova/tests/pipeline.rs` pin these, each mutation-checked, and the **Known gap:**
paragraph citing this ticket goes from *What a derivation may name*.
