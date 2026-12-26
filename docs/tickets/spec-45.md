# SPEC-45 · Whether a `let` binding's annotation must stand directly above it, as a declaration's must

**Sizing:** small if the answer is "no, a `let` annotation may stand apart" (one sentence in
[`docs/spec/expressions.md`](../spec/expressions.md) loses its "as at the top level" and a tagged
block pins the freedom); small-to-medium if the answer is "yes", because a `LANG-` ticket then
brings the compiler into line, and it has to say what the three separations (another binding, a
blank line, a comment) do inside a `let`'s indented block. It grows if the answer differs between
a `let` function and a destructuring pattern's variable, which has no annotation of its own
anyway.

**Location:** [`docs/spec/expressions.md`](../spec/expressions.md), *`let … in`*: "An annotation
describes the binding of its name, and stands on the same column; as at the top level, it need not
be the line before the binding"; [`docs/spec/types.md`](../spec/types.md), *Where an annotation
goes*; `crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize_let`, which collects
`parser::LetBinding::Annotation` into `LetName::annotation`, reports a second annotation of a name
as `Error::LetNameRepeated`, and has no placement check.

**Found while:** reviewing `LANG-11`, which fixed the top-level rule (`AnnotationRepeated`,
`AnnotationApart`) and left a `let` as it was.

**Problem:** the two chapters now disagree about the same word. *Where an annotation goes* says an
annotation is written on the line directly above the declaration it annotates, with nothing
between the two. *`let … in`* says an annotation in a `let` "need not be the line before the
binding", and gives the top level as its comparison, which has stopped being true. The compiler
follows the `let` chapter. A package whose function body is

```zel
f n =
  let
    x : Int

    -- a comment
    y = 2

    x = n
  in
  x + y
```

canonicalizes and type-checks (the JavaScript backend refuses a `let` for the unrelated reason
that it cannot emit one yet), with the annotation of `x` three lines above its binding and a blank
line and a comment between them.

**Settled (2026-12-26, by the language owner):** a `let` annotation follows the declaration rule, directly above its binding. The compiler change is a follow-up `LANG-` ticket, as the approach says.
[`DEC-32` decision 13](../decisions/dec-32.md#13--a-let-bindings-annotation-stands-directly-above-it) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the ticket does not choose; the answer is the language owner's.

- *A `let` annotation follows the declaration rule.* The sentence in `expressions.md` is replaced
  by a reference to *Where an annotation goes*, the compiler gets a placement check beside
  `LetNameRepeated` (a follow-up `LANG-` ticket, once this one has settled it), and the
  `let` chapter's tagged blocks are re-checked for an annotation written apart. This is the more
  uniform rule: a reader finds an annotation in the same place in a `let` and out of it.
- *A `let` annotation may stand apart.* The sentence loses its comparison to the top level and
  states the freedom on its own, and an `expect=ok` block pins it. A `let` block is short and
  indented, and its bindings are often a few lines, which is the case for leaving the freedom.

Either answer settles the sentence that is false today. If a `let` annotation follows the
declaration rule, how a repeated one is reported is already decided: `LetNameRepeated`.

**Acceptance:** `docs/spec/expressions.md` states one rule for where a `let` annotation goes, and
no sentence in either chapter compares the two inconsistently; the rule has an `expect=` block
that fails if the compiler disagrees; `cargo test --test spec` is green. If the answer is "directly
above", the follow-up `LANG-` ticket is filed in the same change.
