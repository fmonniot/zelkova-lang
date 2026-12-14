# ERR-33 · An applied constructor pattern that is ambiguous, or whose module prefix is not imported, is underlined with its arguments

**Sizing:** small. Two arguments in one match arm, plus tests; no new helper, since
`ERR-23` already derived the name's span there.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — the `parser::PatternKind::Constructor` arm of `Pattern::from_parser`, where `Error::AmbiguousVariants` and `Error::ModuleNotImported` are built with `p.span`, beside the `name_span` that arm already computes for `Error::VariantNotFound`; the `TypeConstructor` arm of `Expression::from_parser`, which gives the same two errors `e.span` of a node that is the name alone.

**Problem:** [`ERR-23`](README.md) moved the caret of `Error::VariantNotFound` in a pattern from the whole pattern (`Circl n`) to the name (`Circl`). The two sibling errors raised in the same arm were left on `p.span`, which for an applied pattern covers the constructor and its arguments:

- `Error::AmbiguousVariants` — a constructor two unqualified imports both expose, written `Circle n -> …`, is underlined as `Circle n` under "this type constructor is ambiguous".
- `Error::ModuleNotImported` — all three of its `PrefixMiss` forms (`NotImported`, `OwnModule`, `ImportedAs`) — `Widgt.Circle n -> …` is underlined as `Widgt.Circle n` under "the module `Widgt` is not imported".

For an expression the same two errors underline the name alone, because `ExpressionKind::TypeConstructor` is a node of its own, so a pattern and an expression now disagree for these errors and agree for `VariantNotFound`. A nullary pattern (`Circle ->`) is unaffected: its span is already the name. `Error::ConstructorArityMismatch`, raised later in the same arm, is not part of this: the arguments are what it is about, and `p.span` is right there.

**Approach:**

1. Pass the arm's `name_span` (the first `name.as_str().len()` bytes of `p.span`, as the comment above it explains) instead of `p.span` to `Error::AmbiguousVariants` and to `Error::ModuleNotImported` in that arm. `name_span` is computed before the `find_type_constructor` match, so it is in scope at both sites.
2. Leave `ConstructorArityMismatch` on `p.span`.

**Acceptance:** in `crates/zelkova-compiler/tests/canonical.rs`, next to the `ERR-23` tests (`an_unknown_constructor_pattern_is_underlined_alone_in_every_position` and its neighbours), a case for each of an applied ambiguous constructor (`Circle n`, with two imports exposing `Circle`) and an applied constructor under an unimported prefix (`Widgt.Circle n`) that asserts the caret covers the name alone, through the `assert_carets` helper if it reads these errors' labels and through `PhaseError::labels()` otherwise. A nullary case is not needed. Mutation-check each by putting `p.span` back at its one site and confirming that case goes red. `cargo test --workspace` and `cargo run -- compile std/core` stay green.

**Found by:** the review of the PR for [`ERR-23`](README.md), which confirmed the carets on a scratch package and agreed that leaving them out was right: that ticket and the spec sentence in *Qualified constructors* (`docs/spec/patterns.md`) are about `VariantNotFound` only.
