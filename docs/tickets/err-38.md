# ERR-38 · A facade signature written twice, with a body, hides the body's error

**Sizing:** small. The same change as [ERR-37](README.md) in the neighbouring branch of the same
function; the only open point is where the body's error sits among the others.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — the facade branch of
`canonicalize_recovering`, in the `if !repeated.is_empty()` block that returns before the
`if !function.bindings.is_empty()` block builds `Error::FacadeBindingDeclared`.

**Found while:** reviewing `ERR-37` (PR #458). That ticket's Acceptance was the order of a
signature's error and a body's, and the block above was left as it was in this respect.

**Problem:** a facade declaration whose signature is written twice is rejected by the
`!repeated.is_empty()` block, which reports the signature's own error, when it has one, and
`AnnotationRepeated`, and returns. The body check sits below it and is never reached, so a
body is reported only after the repeat is removed. With a scratch package whose `src/Prim.zel`
is

```zel
module foreign Prim exposing (k)

unsafe k : Int -> Int
unsafe k : Int -> Int
k x = 1
```

`cargo run -- compile` reports only

```
error: [Prim] `k` has more than one type annotation
```

and with the second signature deleted it reports only

```
error: [Prim] `k` has a body, and a facade declares signatures only
```

so a facade author fixes the repeat, recompiles, and is then told about the body: the round trip
the accumulate-errors invariant in `CLAUDE.md` exists to avoid. The block below it for a
declaration a failed chunk names skips the body check on purpose, since the chunk that failed may
be the body, and is not this ticket's.

**Approach:** in the `!repeated.is_empty()` block, when `function.bindings` is not empty and no
failed chunk names the declaration, add the `FacadeBindingDeclared` that the block below builds
to the errors the block returns, so that a declaration with a repeat and a body gets both. The
two blocks then build that error twice, so share the construction rather than copy it. The
ticket does not pick where the body's error falls among the signature's own error, if any, and
`AnnotationRepeated`. `ERR-37` puts a signature's error ahead of the body's, and the block
returns the signature's error ahead of the repeat, so the two readings are the body last (all
signature errors, then the body) or the body between the signature's error and the repeat; the
first keeps `ERR-37`'s rule as it is written. A non-facade declaration is no precedent:
`annotation_misplaced` reports a repeated annotation alone, and says why in its doc comment.

**Acceptance:** the source above gives `[AnnotationRepeated(..), FacadeBindingDeclared(..)]`, in
the order its implementer settles under the Approach, rather than the first alone, asserted by variant in
`crates/zelkova-compiler/tests/canonical.rs` beside
`a_repeated_facade_signature_does_not_hide_the_first_one_s_error` and mutation-checked by
removing the added error. A declaration that is repeated, has a body and has a signature the
facade rules reject reports all three. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings` and
`cargo run -- compile std/core` stay green.
