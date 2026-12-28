# TOOL-16 · Hovering over a name does not show its type

**Sizing:** medium. The position-to-node lookup is the larger half, and
[`TOOL-17`](tool-17.md) uses it too. A name inside a type annotation would make it bigger: see
*Out of scope*.

**Location:** `crates/zelkova-lsp/src/server.rs` — `Server::answer`, which refuses every request
but `initialize` and `shutdown`, and `initialize_result`; `crates/zelkova-lsp/src/diagnostics.rs` —
`check`, which drops the `PackageCheck` once it has read the errors off it;
`crates/zelkova-lsp/src/position.rs`, which turns an offset into a position and not the reverse;
`crates/zelkova-compiler/src/ir/mod.rs` — `Declaration`, `TypedTerm`, `TermPattern`.

**Problem:** the only way to learn the type inference gave a name is to annotate it and see
whether the compiler agrees. The check knows it: every node of an `ir::Module` carries its solved
type.

**Approach:**

1. Keep the last `PackageCheck` of each package in the server, with the text it read. A module is
   in one of its four lists: `modules`, `test_modules`, `test_dependency_modules`, or `failing`
   for a package that did not check, which is most of them while one is being edited.
2. Find the node at an offset. A declaration's position is a `DeclarationSpans`
   (`crates/zelkova-syntax/src/position.rs`), none of whose runs covers another declaration, so
   the declaration at an offset is the one with a run that holds it. Within its body, the node is
   the innermost `TypedTerm` or pattern whose span holds the offset. `NodeSpan`'s `PartialEq` is
   always `true` (its doc comment), so the lookup compares the spans' fields and never whole spans.
3. Show the type with the names spelled as a diagnostic spells them, and the declaration's context
   in front of it.

**Choices this ticket does not make:**

- Whether the lookup is a walk of the `ir::Module` on each request, or an index built once per
  check. The walk is less code; `std/core`'s modules are small enough for either.
- What to answer while the buffer is newer than the last check. The last check's answer may be
  about text that has moved.

**Out of scope:** a name in a type annotation. `canonical::Type` has no span (its doc comment says
why), so nothing in the checked module says where such a name is.

**Acceptance:** in `crates/zelkova-lsp/tests/server.rs`, a `textDocument/hover` on each of these
answers its type and the range of the name, and one on a blank line answers `null`: a declaration's
own name, a use of a local, a use of an imported value, a constructor, and a variable a pattern
binds. One of them is in a module with an error in another declaration, and one has a character
outside the basic plane before it on its line. The tests are mutation-checked by answering the
outermost node.

**Found while:** splitting `TOOL-6`, whose first cut was the diagnostics server.
