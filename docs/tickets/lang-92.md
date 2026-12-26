# LANG-92 · A `let` binding's annotation may not name a type variable or a context

**Sizing:** medium once the question below is answered: a canonicalization check comes out,
and the typer learns to bind an annotated `let` binding at a quantified type. Small if the
answer is that a `let` annotation's variables are the enclosing declaration's, since those are
already rigid while its body is checked. Needs the language owner first.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `let_value`, the arm that
returns `Error::LetAnnotationVariable` when an annotation has a context or
`classes::written_variables` finds a variable in it. `crates/zelkova-compiler/src/typer/annotate.rs`
— the `Let` arm and `generalise`, which bind an annotated binding at its annotation's type
and generalise only unannotated ones. [`docs/spec/expressions.md`](../spec/expressions.md) —
*`let … in`*, its **Known gap:** paragraph, the `expect=canonical-error:LetAnnotationVariable`
block it describes, and the chapter's **Open questions** entry for the same question.

**Found while:** implementing [`LANG-33`](README.md) (closed). An annotation's type variable
is universally quantified over "the declaration it appears in"
([*Type variables*](../spec/types.md#type-variables)), and inside a `let` that phrase has two
readings. Picking one is a language decision, so `LANG-33` rejected the case rather than
choose.

**Decided ([`docs/spec/expressions.md`](../spec/expressions.md), *`let … in`*):** a `let`
binding takes any form a module's declarations take, a type annotation included. Nothing yet
decides what a variable written in one means.

**Problem:** this is rejected with `LetAnnotationVariable`:

```zel
f n =
  let
    same : a -> a
    same x =
      x
  in
  same n
```

The open question is whether `a` there is

1. **its own variable**, quantified over the `let` binding alone, so `same` is polymorphic and
   an `a` in the enclosing declaration's annotation is a different variable that happens to
   share a spelling; or
2. **the enclosing declaration's `a`** when that declaration's annotation names one, and its
   own otherwise — Elm's behaviour, which lets a local helper's annotation mention the outer
   function's type parameters, at the cost of an annotation whose meaning depends on text
   outside it.

A context on a `let` annotation (`same : Eq a => a -> a`) raises the same question and a
second one: a constrained local binding is a constrained function that `ir::specialise` would
have to copy per instantiation inside a declaration, which it does only for top-level names
today.

**Settled (2026-12-26, by the language owner):** reading 2, Elm's: the enclosing annotation's variable when one names it, the binding's own otherwise. A context on a `let` annotation stays an error, so `LetAnnotationVariable` is narrowed to that case and renamed to say so. The chapter states the rule.
[`DEC-32` decision 9](../decisions/dec-32.md#9--a-type-variable-in-a-let-annotation-is-the-enclosing-annotations-when-that-names-one) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the language owner answers the question in
[`docs/spec/types.md`](../spec/types.md)'s *Type variables* and the reasoning goes in a
`docs/decisions/` entry. Then `let_value` stops rejecting the annotation, the typer binds the
binding at the annotation's type quantified over the variables the answer makes its own
(rigid while its body is checked, as a top-level annotation's are), and, if a context is
allowed, `ir::specialise` learns to resolve a local constrained binding.

**Acceptance:** the `expect=canonical-error:LetAnnotationVariable` block in
[`docs/spec/expressions.md`](../spec/expressions.md)'s *`let … in`* goes red and is retagged
`expect=ok`, with its **Known gap:** paragraph deleted; `Error::LetAnnotationVariable` is
removed or narrowed to whatever the answer still rejects; a
`crates/zelkova-compiler/tests/typer.rs` test pins an annotated polymorphic `let` binding used
at two types, and one pins what the answer says about an outer variable's spelling.
