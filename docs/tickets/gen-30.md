# GEN-30 · A record walked by a function-answering derivation is an anonymous function the backend refuses

**Sizing:** small-to-medium. The IR already carries the node; what could make it bigger is the
decision in step 1 and what it does to the tail-call loop.

**Location:** `crates/zelkova-compiler/src/ir/walk.rs` — the module doc comment's last paragraph
under *Placing a binding*, and the `TypedTermKind::Fun` this builds for an answer another part
consumes when the binding that stands for it is written with fewer parameters than the walk
supplies. `crates/zelkova-js/src/lib.rs` — `Emitter::expression`'s `TypedTermKind::Fun { .. }`
arm, which calls `self.unsupported(Construct::Lambda, ..)`, and the doc comment of
`Construct::Lambda`. [`docs/spec/type-classes.md`](../spec/type-classes.md) — the **Not
implemented:** paragraph after the `HashWith` block.

**Found while:** reviewing `LANG-85` (a record walked field by field by a class that carries a
derivation). It was disclosed there and left out: the walk is correct, the backend is what
refuses it.

**Problem:** a class whose member answers with a function type, and whose derivation writes a
binding with fewer parameters than the walk supplies (`combine x y n = x (y n)` for
`hashWith : a -> Int -> Int` is the spec's own example), is walked at a record into an
`ir::TypedTermKind::Fun`. `zelkova_js::emit` refuses it. With this package,

```zel
module Lib exposing (HashWith, run)

class HashWith a where
  hashWith : a -> Int -> Int

  derived hashWith
    atConstructor p n =
      n

    combine x y n =
      x (y n)

instance HashWith Int where
  hashWith a n =
    n

run : { a : Int, b : Int, c : Int } -> Int
run r =
  hashWith r 1
```

`cargo run -- compile` checks both modules and then fails with ``[Lib] `hashWith` cannot be
compiled to JavaScript yet: it uses an anonymous function``, the caret under `derived hashWith`.

This is not [`GEN-27`](gen-27.md): that is a `let`, which canonicalization writes for a *derived
instance's* member of such a shape. A walk builds no `let`, it builds a `Fun`, so emitting a
`let` does not fix it. [`LANG-34`](lang-34.md) is the lambda *syntax*; the node exists in the IR
without it.

**Approach:** the ticket does not choose.

1. **How a `Fun` is emitted.** An arrow function is the direct reading. A function the loop of
   `Emitter::binding` reassigns parameters under must not capture them (the doc comment of
   `Emitter::binding` says an anonymous function "has to account for the parameters being
   reassigned"), so either the emitter copies what a `Fun` captures, or the walk is not written as
   a `Fun` where it would be captured.
2. **Whether the walk can avoid the node.** The walk could bind the parameters it supplies and
   apply `combine`'s body fully, so no `Fun` is needed when the member's arity is known; that
   moves work into `ir/walk.rs` and may not cover a binding written with fewer parameters than
   supplied.

**Acceptance:** the program above compiles and `hashWith` at a three-field record runs under
node with the value `combine` computes; a test in `crates/zelkova-js/tests/javascript.rs` pins
the emitted text, and one in `crates/zelkova-compiler/tests/ir.rs` the IR shape if it changes;
`cargo run -- test` of a fixture under `tests/fixtures/` runs it; the sentence about a record in
the **Not implemented:** paragraph after the `HashWith` block in
[`docs/spec/type-classes.md`](../spec/type-classes.md) is deleted, with the rest of it when
[`GEN-27`](gen-27.md) closes.
