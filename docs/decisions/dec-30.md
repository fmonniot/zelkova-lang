# DEC-30 · How a list literal reaches constructors no program can name: two decisions

**Settled:** 2026-12-14, in `LANG-44`.
**Status:** live.
**Where the rule lives:** [Lists](../spec/lists.md#list-literals), for what a literal means; the
code, for how the compiler carries it: [`Interface`'s
`opaque_declarations`](../../crates/zelkova-compiler/src/lib.rs) and `scalars::LIST`
([`scalars.rs`](../../crates/zelkova-compiler/src/scalars.rs)).

A list literal is sugar for the `Cons` chain its elements spell out, and `List` is an ordinary
union exposed without its constructors ([`DEC-7`](dec-7.md) decision 2). Canonicalization
rewrites `[a, b]` into `Cons a (Cons b Nil)`, so nothing after it learns about lists. That left
two questions no chapter answers, because neither is about the language: how a phase after
canonicalization learns the place and type of two constructors that the interface it reads
deliberately withholds, and how the spec harness gives a chapter's block a `List` to read a
literal against. `LANG-45` ([the index](../tickets/README.md)) met the first again for
patterns and started from this answer; what a pattern needs of it beyond what a literal does is
under decision 1.

## 1 — An opaque union's whole declaration travels beside its opaque entry

An interface keeps `unions` as it was: an opaque union is there with no constructors, and that
map is still all an importer can name and all a derived instance reads its constructors off
([`DEC-27`](dec-27.md) decision 2). Beside it, `opaque_declarations` holds the whole declaration
of each opaque union, and `Interface::declared_unions` gives a later phase every union with its
constructors. The typer reads it. Name resolution never does: no name an importer *writes*
resolves through it.

Canonicalization reads it through one accessor and no other,
`Environment::declared_union`, which answers a union *named by its declaration* with its whole
declaration, and which nothing may use to resolve a name a program wrote. A literal needs it
to check that `List` declares `Nil` with no argument and `Cons` with two, so that a
`zelkova-core` whose `List` declares anything else is a `ListConstructorMissing` at the literal
and not a declaration the typer cannot translate. A constructor *pattern* needs it for more: a
canonical `PatternKind::Constructor` carries the variant's whole `TypeConstructor`, and the
typer and exhaustiveness read its `type_parameters`, so canonicalization has to be able to
produce `Cons`'s declaration for `first :: rest`. The accessor is what it reads, and `LANG-45`
built the pattern path on it: a bracket pattern and a cons pattern take the same check as a
literal, with the same two errors, and become `Nil` and `Cons first rest` constructor patterns
carrying the variants out of that declaration. `exhaustiveness::check` reads
`Interface::declared_unions` for the union map, so `[]` and a cons pattern are `List`'s two
constructors to it. The check for a destructuring `let` also counts a union's constructors, and
counts those `declared_union` answers for as well as the ones in scope, since no scope holds
`List`'s: a list pattern is refutable like any constructor pattern of a two-constructor union.

The literal names `Nil` and `Cons` by their declaration, `List.List` of `zelkova-core`, the way a
derived instance names `Basics.Position`'s constructor and the typer names `Int`. DEC-7 decision
2 already counts `List`, `Nil` and `Cons` among the names the compiler holds. What canonicalization
asks of the scope is only that the union be in reach, through an import of `List`, written or
default; a module where it is not gets `ListUnavailable` at the literal.

Three alternatives lost.

**Keep the constructors in `unions` and let `opaque_unions` alone hide them.** One map fewer, and
it changes what every reader of `unions` is told. `process_import` would keep rejecting
`List(..)`, but a derived instance reads constructors off the same map, so a `derived` instance
for an imported opaque type would start compiling, contrary to DEC-27 decision 2; and every other
reader, present or future, would have to remember that a variant in `unions` may be one nobody
can name. The separate map makes the hiding structural, so a reader that never looks at it
cannot leak a constructor.

**A built-in table for `List`**, with `Nil : List a` and `Cons : a -> List a -> List a` written
into the typer as `Position`'s constructor is. The structure would then be the compiler's rather
than `std/core`'s, against [Lists](../spec/lists.md#what-a-list-is), which says the type is an
ordinary union, and DEC-7 decision 2, which chose a union over a primitive so that exhaustiveness
needs to know nothing about lists. Under this decision the compiler knows three names and nothing
about what they declare: the typer reads `Cons`'s type off the declaration like any other
constructor's.

**Desugar through functions `List` exposes** — `cons`, and a `nil` it would add. That needs no
interface change and nothing after canonicalization sees a constructor. It does not survive
patterns: a pattern cannot call a function, so the constructors have to reach the typer and
exhaustiveness all the same, and the literal would build its values through a route the pattern
that takes them apart does not share.

## 2 — The spec harness compiles every block against `std/core`'s `List` as well as `Basics`

A literal in a chapter's block has to be read against something, and a block sees only the
standard-library interfaces the harness hands it. `tests/spec.rs` adds the interface of the real
`List.zel` beside `Basics`', rather than a hand-built double, so a block's literal is checked
against the declaration a program's is.

Nothing else a block can observe changes. `List`'s default import brings only the type `List`
into scope unqualified, so `x :: xs` in a block is still an operator no `infix` declaration binds,
which [Lists](../spec/lists.md#the-cons-operator) shows; a block that declares a module named
`List` compiles against its own and not this one, as one declaring `Basics` does.

A harness with no `List`, and the literal blocks left `expect=unimplemented`, was the
alternative. It would have kept every block of [Lists](../spec/lists.md#list-literals) unchecked
after the feature it describes exists, which is the drift the harness is there to stop
([`DEC-3`](dec-3.md)).
