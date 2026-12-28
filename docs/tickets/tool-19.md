# TOOL-19 · The language server does not show the errors a build finds after the check

**Sizing:** small-to-medium. It turns on where the code goes, not on how much there is.

**Location:** `crates/zelkova/src/lib.rs` — `compile`, which calls `ir::specialise` and
`zelkova_js::emit` once `check_package` has found nothing; `crates/zelkova-lsp/src/diagnostics.rs` —
`check`.

**Problem:** the server runs `check_package_with_tests` and stops there. A package can pass that and
still be refused by `zelkova compile`: a constrained function whose copies never end
(`ir::SpecialiseError`), a facade result no predicate decides, a facade with no companion
(`zelkova_js::Error`). In an editor such a file shows no error at all.

**Approach:** the errors of `ir::specialise` are about the program, and the pass needs only the
compiler crate. It works on the modules in place, and `PackageCheck::failing` never goes through it,
so running it when `errors` is empty is what the driver does already. The errors of
`zelkova_js::emit` are about one backend, and showing them makes the server depend on
`zelkova-js` and look for companions on disk. This ticket does not decide whether the second half
belongs in an editor.

`CompilationError::reports` gives the check's errors one diagnostic each, and `BuildError` has no
such method.

**Acceptance:** in `crates/zelkova-lsp/tests/server.rs`, opening a module whose specialisation
never ends publishes one diagnostic at the use the driver points at, and changing it to one that
ends clears it.

**Found while:** writing the diagnostics server (`TOOL-6`).
