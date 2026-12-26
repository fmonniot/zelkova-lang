# GEN-28 · A companion module that throws as it loads does not abort naming its export

**Sizing:** small-to-medium. The failure is a link error and no longer a call the forwarding
code can wrap, so the fix is a change to how the companion is imported, not one more `try`;
what could make it bigger is that a dynamic import is asynchronous and every importer of a
facade is a synchronous ES module.

**Location:** `crates/zelkova-js/src/lib.rs` — the emitted `import { .. as $companion$.. }
from "./<Name>.companion.mjs"` that `Emitter` writes for a facade (`companion_alias`,
`companion_file`), and `guarded_call`, which wraps only the call.
[`docs/spec/evaluation-semantics.md`](../spec/evaluation-semantics.md) — *When a program
aborts*, its last sentence: "one caused by a facade names the export whose companion broke".

**Found while:** reviewing the close of `GEN-23`, which made an `unsafe` facade's forwarding
code catch what the companion's *function* throws and abort naming the export. A review of that
PR noticed that the catch cannot reach the case below. It was left out of `GEN-23` because it
needs a different mechanism, not a wider `try`.

**Problem:** a facade's companion is a static `import`, hoisted and evaluated when the facade's
module is linked, before any of the facade's own code runs. A companion whose module body
throws as it evaluates — a top-level statement that throws, or an export computed eagerly — makes
the importing module fail to link. What the program sees is the engine's own module-evaluation
error, which names the companion file and says nothing of which Zelkova export was meant. That
holds for a facade function and for a facade constant alike (a constant has no call at all:
its forwarding code is `(($returned) => check)($companion$pi)` over the same static import),
so the `try`/`catch` `GEN-23` added is never reached.

The spec's earlier sentence, that a companion *declared as a function that throws* aborts, holds,
and a constant's exported *value* that does not fit its type does abort naming the export. Only
the last sentence of *When a program aborts* overstates: a throw while the companion module
loads is a cause "caused by a facade", and it names no export.

**Settled (2026-12-26, by the language owner):** approach 2: narrow the spec. No compiler change.
[`DEC-32` decision 4](../decisions/dec-32.md#4--a-companion-that-throws-while-it-loads-is-the-hosts-failure) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the ticket does not choose; it is a decision for whoever takes it.

1. **A guarded or dynamic import.** Importing the companion as a namespace inside a `try` is
   only possible with a dynamic `import()`, which returns a promise, so every module that
   imports a facade would need top-level `await`, or the facade's exports would have to become
   asynchronous. The first changes the shape of every emitted module that imports a facade; the
   second cannot be made to fit `unsafe`, whose whole point is a plain synchronous value.
2. **Narrow the spec instead.** The sentence could say that a companion module that throws as
   it loads is the host's failure, not the facade's, and so falls under **The host.** That
   would make the chapter true without a compiler change, and it is a language decision, not
   a call this ticket makes.
3. **What the abort could name.** Even with a guarded import, a throw at module load happens
   before any export is chosen, so at most the abort can name the companion's *file* or the
   facade's module, not one export. The sentence would need to say so.

**Acceptance:** either the chosen fix is made, with a fixture under `tests/fixtures/` whose
companion throws at module level and a `node --test 'tests/js/**/*.mjs'` check that loading it
aborts with a message naming what the chapter promises, mutation-checked against the
unguarded import; or the chapter's last sentence is rewritten to say what a module-load throw
does and a paragraph in [`docs/spec/interop.md`](../spec/interop.md#an-unsafe-facade)
says the same. `cargo test --test spec` passes either way.
