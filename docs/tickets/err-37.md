# ERR-37 · A facade declaration with a body hides the error in its own signature

**Sizing:** small. The other branches of the same function already do what this one should; the
only question is the order of the two errors in the result.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — the facade branch of
`canonicalize_recovering`, in the `if !function.bindings.is_empty()` block that builds
`Error::FacadeBindingDeclared`; `check_facade_signature`.

**Found while:** reviewing `ERR-36` (PR #455). That ticket's Acceptance was the error a body
raises, and the branch was left as it was in this respect.

**Problem:** the branch for a declaration whose signature parsed (`Some(Ok(tpe))`) reports
`FacadeBindingDeclared` and nothing else, so a signature `check_facade_signature` rejects is
reported only after the body is removed. The two branches above it, a declaration a failed chunk
names and a signature written twice, call `check_facade_signature` before reporting, so that a
repeat or a failed chunk does not hide what is wrong with the signature. With a scratch package
whose `src/Prim.zel` is

```zel
module foreign Prim exposing (j, k)

unsafe j : a -> Int
unsafe k : a -> Int
k x = 1
```

`cargo run -- compile` reports `j`'s type variable and, for `k`, only the body (`k` has a body,
and a facade declares signatures only). With `k x = 1` deleted it reports the type variable for
both `j` and `k`. A facade author fixes the body, recompiles, and is then told about the
signature: the round trip the accumulate-errors invariant in `CLAUDE.md` exists to avoid.

**Fix:** in that branch, when the signature parsed, run `check_facade_signature` on it and
report its error in the same result, ahead of `FacadeBindingDeclared` as `do_values` and the
failed-annotation arm already order a signature's error before the binding's. Which of the two a
`Rejected` keeps as the declaration's type (`Some((tpe, Vec::new()))` today) is the one detail to
settle against how the other two branches build theirs.

**Acceptance:** `unsafe k : a -> Int` with `k x = 1` below it gives
`[FacadeTypeNotAdmitted(..), FacadeBindingDeclared(..)]` rather than the second alone, asserted in
`crates/zelkova-compiler/tests/canonical.rs` beside
`a_facade_declaration_with_a_body_is_not_an_argument_count_mismatch` and mutation-checked by
removing the `check_facade_signature` call. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings` and
`cargo run -- compile std/core` stay green.
