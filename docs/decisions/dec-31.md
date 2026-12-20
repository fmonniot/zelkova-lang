# DEC-31 · Prefix negation names `Basics.negate` by its declaration

**Settled:** 2026-12-20, in `LANG-4`.
**Status:** live.
**Where the rule lives:** [Expressions](../spec/expressions.md#prefix-negation) and [Lexical
structure](../spec/lexical-structure.md#prefix-negation) say where a `-` negates and that `-e`
is the negation of `e`; neither says which `negate` that is, which [SPEC-46](../tickets/spec-46.md)
adds. The code carries it until then: `negation` in
[`canonical/mod.rs`](../../crates/zelkova-compiler/src/canonical/mod.rs) and `scalars::NEGATE`
([`scalars.rs`](../../crates/zelkova-compiler/src/scalars.rs)).

`SPEC-2` settled that a `-` with no left operand is negation, typed like its operand. The grammar had read it as `0 - e`, subtraction from an `Int`
literal, which made `-3.14` a type error and blamed a literal the source does not hold. Reading
it as negation needs a function to apply, and `Basics`' `Number` class already has one,
`negate : a -> a`, with an instance for `Int` and one for `Float`. What was left open was how
the compiler reaches it.

## The decision

The parser keeps a negation as a node of its own, the operand beside the span of the `-`.
Canonicalization reads that node as `negate` applied to the operand, and names `negate` by its
declaration, `Basics.negate` of `zelkova-core`, through an accessor that answers a value by its
declaration's name and is never used to resolve a name a program wrote
(`Environment::declared_value`). It is the route [DEC-30](dec-30.md) decision 1 gave a list
literal's `Nil` and `Cons`: the compiler holds the name, and what canonicalization asks of the
scope is only that the declaration be in reach, through an import of `Basics`, written or
default, or by being `Basics` itself. A module where `Basics` is not in reach — in practice a
module of `zelkova-core` that imports no `Basics` — gets `NegateUnavailable` at the `-`. One
where it is in reach and declares no `negate`, as a `zelkova-core` fork's can, gets
`NegateMissing` there; the first error says the module is not imported, which would be false
of the second.

So nothing in scope changes what `-e` means. A module may declare its own `negate`, and a
parameter or a `let` may bind one. `import Basics as B` leaves no `Basics.negate` in scope and
`import Basics exposing (Int)` leaves no bare `negate`; in each, `-e` is still `Basics.negate
e`. The tests in `crates/zelkova-compiler/tests/canonical.rs` pin each of these.

## What it was chosen over

**`Variable("negate")` from the grammar**, resolved like any written name. The smallest change,
and it makes the meaning of `-e` depend on scope: a module declaring a `negate` of its own would
capture every negation in it, and one that wrote `import Basics as B` would have none at all.

**`Variable("Basics.negate")`**, the qualified spelling. No local binding captures it, but it
still resolves through the qualifiers the imports registered, so a module that imports `Basics`
under an alias has no negation.

**Keeping `0 - e` with a literal whose type follows `e`.** That fixes `-3.14`, and it leaves the
shape the spec rules out: `-e` would still be a subtraction, it would still need the `-`
operator in scope, and an error would still be explained by a `0` nobody wrote.
