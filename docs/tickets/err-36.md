# ERR-36 · A facade signature that has a body is reported as an argument-count mismatch

**Sizing:** small. One new error variant with its message, labels and notes, one retargeted
`Error` in one branch, a tagged block in the chapter, and the `TODO` beside it removed. It grows
only if the fixer wants to reword the error for a non-facade declaration as well.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize_recovering`, the
`source.binding_foreign` branch, at the block under "Make sure there is no binding" and its
`// TODO More specific error`; `Error::BindingPatternsInvalidLen`, whose message is "the arguments
of this declaration do not line up with its type annotation" and whose label is "declared here";
[`docs/spec/interop.md`](../spec/interop.md), the opening paragraph's "In a facade only signatures
are accepted — no bodies, no infix declarations, no type declarations".

**Found while:** reviewing `LANG-11`, which touched that branch to report a repeated facade
signature and left this error as it found it.

**Problem:** the chapter says a facade has no bodies, and the compiler does reject one, but with
the error written for a different mistake. A package whose `src/Probe.zel` is

```zel
module foreign Probe exposing (f)

f : Int -> Int
f x = x
```

(with a `Probe.mjs` beside it) fails with

```
error: [Probe] the arguments of this declaration do not line up with its type annotation
  ┌─ probe2:src/Probe.zel:3:1
  │
3 │ ╭ f : Int -> Int
4 │ │ f x = x
  │ ╰───────^ declared here
```

The arguments here do line up with the annotation; the declaration's fault is that it has a body
at all. The branch already says so in its own comment ("Make sure there is no binding") and marks
the gap with a `TODO`. The chapter's rule has no tagged block pinning it, so nothing in the spec
catches the wrong message.

**Approach:**

1. Add a variant that says what is wrong in the vocabulary of the source, for instance that a
   facade declares signatures only and the binding of `f` has no place in it, with the binding as
   the primary label and the signature as the secondary one when there is one. It implements
   `PhaseError` and is listed in `variant_names` in `crates/zelkova-compiler/tests/spec.rs`.
2. Raise it in place of `Error::BindingPatternsInvalidLen(function.span)` in that branch, keeping
   the order the surrounding comment gives (the signature's own error first, then this one), and
   delete the `TODO`.
3. Add an `expect=canonical-error:<Variant>` block to `interop.md` next to the opening rule, so
   the rule has a block that goes red if it stops holding.

**Acceptance:** a test in `crates/zelkova-compiler/tests/canonical.rs` that a `module foreign`
declaration with a body returns the new variant and not `BindingPatternsInvalidLen`, with a label on
the binding, mutation-checked by restoring the old error; the new tagged block in `interop.md`;
`cargo test --test spec` green; `cargo run -- compile std/core` unchanged.
