# TOOL-17 · An editor cannot go from a name to its definition

**Sizing:** medium once [`TOOL-16`](tool-16.md) has the position-to-node lookup.

**Depends on:** [`TOOL-16`](tool-16.md), for the lookup and for the server keeping the last check.

**Location:** `crates/zelkova-lsp/src/server.rs` — `Server::answer`, `initialize_result`;
`crates/zelkova-compiler/src/ir/mod.rs` — `ReferenceKind`; `crates/zelkova-compiler/src/lib.rs` —
`PackageCheck`, `Interface::source_span`.

**Problem:** finding where a name is declared takes a text search over every package of the build.

**Approach:** for a value or a constructor, the node under the cursor is a `Reference`, and its
`ReferenceKind` says what it names: `TopLevel` and `Foreign` hold the `QualName` of a declaration,
whose module is in the build's `PackageCheck` with the file it was read from
(`CheckedSource::file`, `SourceFiles::path`). A value's place is the first run of its
`DeclarationSpans` that holds a binding (`first_with_binding`), so that a declaration written apart
from its annotation is reached at its code. `Local` names something its own declaration binds, a
parameter or a pattern's variable, and the reference does not say which: the innermost binding of
that name around it is the one.

Three things have no position to go to today, and each needs one added or a coarser answer:

- A parameter. The IR keeps its name and type (`TypeBinder`) and no span.
- A constructor's own place in its `type` declaration. `canonical::TypeConstructor` has no span;
  `canonical::UnionType::span` covers the whole declaration.
- A type named in an annotation. `canonical::Type` has no span, so the name under the cursor is
  only in `parser::Type`, which has one, and has to be resolved from there. `canonical::Type`'s doc
  comment has the reasons and says what adding a span would take.

An operator goes to the function its `infix` declaration names or to that declaration: this ticket
does not pick.

**Acceptance:** in `crates/zelkova-lsp/tests/server.rs`, a `textDocument/definition` answers the
file and range of the declaration for a use of a value of the same module, a value of another
module, a value of another package, a local that hides a top-level name, a constructor, and a type
in an annotation. A name that did not resolve answers `null`. The tests are mutation-checked by
answering the first declaration of the right name in any module.

**Found while:** splitting `TOOL-6`, whose first cut was the diagnostics server.
