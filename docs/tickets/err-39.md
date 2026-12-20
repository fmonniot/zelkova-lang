# ERR-39 · An emitter error inside a copy from another module is drawn on the using module's file

**Sizing:** small. The fix is in what an error carries and what the driver does with it; what could
make it bigger is how many `zelkova_js::Error` variants hold a span.

**Location:** `crates/zelkova-js/src/lib.rs` — `Error::Unsupported` (and every `Error` variant
holding a `NodeSpan`), `Error::labels`, and `Emitter::unsupported`, which takes the span from the
term being emitted. `crates/zelkova/src/lib.rs` — `BuildError::Emit(Vec<zelkova_js::Error>, Name)`,
which pairs the errors with the module being emitted, and its `as_diagnostic`.
`crates/zelkova-compiler/src/ir/specialise.rs` — a specialisation placed in the using module, and
the copy of a derivation's bindings `ir/walk.rs` places there.

**Found while:** reviewing `LANG-85`, whose record walks place a class's derivation bindings in the
module that uses the class. The defect is not new to it: a copy of a constrained function does the
same today. It was left alone there because the cause is how emit errors are blamed, not walks.

**Problem:** `ir::specialise` places a copy of a constrained function, an instance's member or a
derivation's binding in the module that uses it, and the copy's terms keep the spans of the module
that wrote them. `zelkova_js::emit` reports an error found in the copy against the module it is
emitting, and `BuildError::Emit` renders it with that module's file, so the caret points at
unrelated text of the wrong file. With a `Lib` whose `same : Same a => a -> a -> Bool` is written
with a `let` (`GEN-27`) and a `Main` that calls `Lib.same 1 2`, `cargo run -- compile` says

```
error: [Main] `same` cannot be compiled to JavaScript yet: it uses a `let` expression
   ┌─ xmod:src/Main.zel:12:1
   │
12 │
   │   not supported by the JavaScript backend
```

where line 12 of `Main.zel` is the empty last line, and the `let` is in `Lib.zel`.

**Approach:** the ticket does not choose.

1. **Carry the file.** A specialisation records the module its code was written in, and an emit
   error found in one is rendered against that module's file, the way an `Interface` pairs a span
   with its file (`Interface::source_span`).
2. **Drop the label.** An error found in a copy carries no label and names the module the code
   came from in its message, which is honest but gives the reader nothing to point at.

**Acceptance:** a test in `crates/zelkova/tests/pipeline.rs` builds the two modules above and
asserts the diagnostic's label is in `Lib.zel`'s file at the `let`, or has no label at all, and not
a range of `Main.zel`; it goes red with the label's file taken from the module being emitted.
