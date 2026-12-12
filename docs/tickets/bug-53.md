# BUG-53 · A repeated `type` declaration marks the module incomplete and hides an unrelated not-found error

**Severity:** low (an edge case: a module has to declare one type twice and also hold an
unrelated unresolved name; the cost is a second round of errors after the user fixes the
duplicate, not a wrong accept).

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize`, the
`if !type_errors.is_empty() { env.set_incomplete(); }` after `do_types`, and `without_restated`,
which drops every not-found error once the flag is set; `Error::TypeDeclaredTwice` is the error
that should not set it.

**Problem:** `do_types` keeps a name's first declaration and returns `Error::TypeDeclaredTwice`
for each repeat, and the pre-pass in `canonicalize` registers only that first declaration. So a
repeat leaves the type in scope, with its constructors, and nothing is missing. The flag's own
comment ("The constructors the declaration would have named are missing from the scope, and so is
the type from the interface") is true of an invalid declaration, not of a repeat. But the flag is
set for any non-empty `type_errors`, so a repeat suppresses the unrelated not-found errors the
rest of the module would report. On a `canonicalize_recovering_with_interfaces` run of

```zel
module Test exposing ()

type T = A

type T = B

foo =
  missing
```

the errors are `[TypeDeclaredTwice]` alone; the `VariableNotFound` for `missing` is dropped by
`without_restated`, and the user meets it only after fixing the duplicate. `LANG-27` hit the same
thing for `InfixDeclaredTwice` after `do_infixes` and narrowed that flag in its own PR.

**Fix:** set the flag after `do_types` only when some error in `type_errors` is not
`Error::TypeDeclaredTwice` (the same `.iter().any(|error| !matches!(error, ..))` the infix side
uses), and correct the comment to say what it does for a repeat.

**Found while:** addressing the review of the `LANG-27` PR (#383), which is stacked on `LANG-32`
(#382). Left unfixed there because the code is `LANG-32`'s. It depends on that PR landing.

**Acceptance:** a test in `crates/zelkova-compiler/tests/canonical.rs` with the module above
asserts the errors are `TypeDeclaredTwice` then `VariableNotFound` of `missing`, pairing a repeat
with an unrelated not-found. It is mutation-checked by restoring the unconditional
`env.set_incomplete()` after `do_types`: the test goes red. `cargo test --workspace` and
`cargo run -- compile std/core` stay green.
