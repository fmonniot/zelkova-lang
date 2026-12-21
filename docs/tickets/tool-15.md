# TOOL-15 · A declaration's span is its annotation and bindings merged, and covers whatever stands between them

**Sizing:** small if the choice is to document and leave the lookup to prefer the smallest
span; medium if the choice is to carry a span per piece, since `parser::Function`,
`canonical::Broken` and `ir::Unchecked` change shape and so does every reader of their `span`.

**Location:** `crates/zelkova-syntax/src/parser/mod.rs` — `Function::span`, `Module::from_declarations`
(which merges each annotation and binding into it), `Positions`; `crates/zelkova-compiler/src/canonical/mod.rs`
— `Broken::span`, `Broken::of`, `clauses_apart`; `crates/zelkova-compiler/src/ir/mod.rs` —
`Unchecked::span`, which `ir::build` copies from `Broken::span`.

**Part of:** the editor-support work [`TOOL-6`](tool-6.md) reads; read before it starts hover or
go-to-definition.

**Found while:** reviewing the `TOOL-14` PR (#470). `TOOL-14` kept a *failed chunk's* span apart
(`Broken::failed_chunks`) so that `Broken::span` no longer reaches over the declarations between a
chunk and its annotation. It could not remove the same shape inside what parsed, which is a
separate representation question about `parser::Function`, so it was left here.

**Problem:** `parser::Function::span` is the smallest span covering the annotation and every
binding that parsed, the minimum start and the maximum end. The annotation and the bindings can
stand apart (`Positions` records where each stood, and `clauses_apart` reports a clause that
does not directly follow the one before it), so the span covers whatever lies between them.
`canonical::Broken::span` copies it, and so does `ir::Unchecked::span`. Checked with `module Test
exposing (f, g)` above:

```
f : Int -> Int

g : Int
g = 1

f x = x

f x = = x
```

`canonicalize_recovering` records `f` as `Broken` with `span` 29..67 and no error, while `g`
starts at byte 45: `g` lies inside `f`'s span. The same happens with no failed chunk at all
whenever a function's annotation or clauses stand apart and the function is rejected for it
(`Error::ClauseStandsApart`). Nothing reads these spans by position today, so nothing is wrong
yet; `TOOL-6`'s hover and go-to-definition look up the innermost node at an offset, and a span
that contains other declarations can answer for them.

**Approach:** the ticket does not pick between these.

1. Carry a span per piece: the annotation's (`annotation_span` already exists) and each
   binding's, on `parser::Function` and on `Broken` and `Unchecked`, with `span` either dropped
   or kept as the merge for the one reader that wants "everything that declares `f`". A
   positional lookup then finds each piece where it was written. It costs a field per type and
   a join for that reader.
2. Keep the merged span, state in its doc comments that it may enclose other declarations, and
   have `TOOL-6`'s lookup prefer the smallest span containing an offset. It costs nothing now
   and puts the burden on every reader, which is the burden `TOOL-6`'s own lookup already
   carries for nested expressions.

**Acceptance:** whichever is chosen, a test in `crates/zelkova-compiler/tests/canonical.rs`
canonicalizes the source above and asserts, against byte offsets, either that `g` lies inside
none of `f`'s spans (option 1) or that the lookup `TOOL-6` builds answers with `g` for an offset
inside `g` (option 2, in the test that lookup ships with); it turns red when the merge is
reintroduced (option 1). The doc comments on `Broken::span` and `Unchecked::span` say which.
`cargo test --workspace` is green and `cargo run -- compile std/core` still prints `parsed 11
modules`.
