# ERR-31 · A declaration-versus-import note advises a qualified spelling the module's own name cannot give when the import is aliased

**Sizing:** small.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — the `Error::DeclarationClashesWithImport` arm of `PhaseError::notes` (its `ImportedVia::Entry`, `Line`, `Class` and `Constructors` branches); `ImportedName` and `ImportedVia`; `crates/zelkova-compiler/src/canonical/clashes.rs` — `import_clashes` and `via`, which build an `ImportedName` from the `import` line they find.

**Problem:** each note says to write `{module}.{name}` where the imported one is meant, with `{module}` taken from `ImportedName::module.name()`, the module's real name. [*Name resolution*](../spec/name-resolution.md) makes an alias the qualifier *instead of* the module's own name, so for `import Widget as W exposing (Size(..))` and a local `type Mine = Small` the note reads ``write `Widget.Small` where the imported one is meant``, and a user who follows it gets `ModuleNotImported` (whose own note, `PrefixMiss::ImportedAs`, then says to write `W.`). `ImportedName` does not carry the alias, though `via` has the `parser::Import` line (and its `alias`) in hand.

**Approach:**

1. Give `ImportedName` the qualifier the import line registers: the line's alias when it wrote one, the module's name otherwise. `via` is where the line is found, so that is where it can be read.
2. Use it, in place of `import.module.name()`, in the qualified spelling the four non-operator branches of the `DeclarationClashesWithImport` note advise. The `import {module}` part of the same sentences names the line as written and keeps the module's own name.
3. Check the other notes that render a module name as a qualifier for the same shape; this ticket does not list them.

**Acceptance:** a test in `crates/zelkova-compiler/tests/canonical.rs` that declares a name an `import Widget as W exposing (...)` brings in and asserts the note contains `W.` and does not contain `Widget.<name>`, for a value (`Entry`) and for a constructor (`Constructors`); a test with no alias asserts the note is unchanged. Mutation-check by reading `module.name()` again and confirming the aliased test goes red.

**Found:** while reviewing PR #404 (`LANG-96`), which added the `Constructors` branch on the same pattern. The advice is inherited from `LANG-29`'s notes, so it was left unfixed there.
