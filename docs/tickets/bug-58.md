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

A value is one of the kinds of declaration this happens to. In the same two-module shape, a
derivation that names a constructor of a type `Main` does not expose, in an expression or in a
pattern, or a member of a class `Main` does not expose, fails in `Other` and not inside `Main`.
So does one that names a helper with a context (`via : Eq a => a -> Bool`), which also reaches
`ir::specialise`.

**Found:** while working BUG-55, which left this the one way a declaration of a module that has
no error can be `Solved::UnboundName`. It predates that ticket.

**Fix:** settled by [`DEC-33`](../decisions/dec-33.md), and the rule is [*What a derivation may
name*](../spec/type-classes.md#what-a-derivation-may-name).

1. What a derivation of an exposed class names, and its module declares and does not expose,
   reaches a module that derives the class, apart from what that module may write: the signature
   of a value, with its context, the way `Interface::infix_functions` carries the function behind
   an exposed operator; the declaration of a type whose constructor it names; and the signature of
   a class whose member it names. The emitter exports what the derived member's code refers to,
   and `ir::specialise` resolves a helper that has a context. The importer still cannot write any
   of these names.
2. An unannotated value is an error in the module that declares the class. It is a variant of its
   own, as `InfixFunctionNotAnnotated` is, whose primary label is on the name in the derivation
   and whose secondary label is on the declaration. A value the module exposes keeps the error it
   gets today, once. The function behind an operator, exposed or not, keeps
   `InfixFunctionNotAnnotated` as its only error. A class member needs no annotation of its own,
   because its signature belongs to its class. A class the module does not expose is not held to
   this.

**Acceptance:** the package above compiles and `g (E D)` evaluates to `True`, with `helper` written
as a value and reached through an operator the module does not expose. The same holds when the
derivation names a constructor of an unexposed type in an expression, one in a pattern, a member
of an unexposed class, and a helper with a context. Each of these cases is tested with the class
derived in another module of its package and in a module of another package. `Other` naming
`helper` itself is still `VariableNotFound`; an unannotated `helper` is refused with the labels
above; and an unexposed operator over an unannotated function reports
`InfixFunctionNotAnnotated` alone. Tests in `crates/zelkova/tests/pipeline.rs` pin these, each
mutation-checked, and a fixture run by `node --test 'tests/js/**/*.mjs'` pins the values. The
section's two **Known gap:** paragraphs that cite this ticket go, the block with the unannotated
value carries its rejection tag, `Solved::UnboundName`'s doc comment in
`crates/zelkova-compiler/src/ir/mod.rs` loses its second bullet, and the paragraph of
`crates/zelkova-compiler/src/canonical/derivation.rs`'s module doc comment beginning "What a
placed body may name" says what a placed body may name now.
