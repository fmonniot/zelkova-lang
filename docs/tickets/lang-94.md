# LANG-94 · An alias that collides with a default import's module name is not rejected

**Sizing:** small. A second comparison in the pass `LANG-7` added, plus one error variant or a
reuse of `AliasCollidesWithModule`; the open question below could make it nothing.

**Location:** `crates/zelkova-compiler/src/canonical/environment.rs` — `check_import_list`,
which compares the lines the module wrote against one another and never sees the imports
`new_environment` builds from `default_imports::implicit_imports`;
`crates/zelkova-compiler/src/default_imports.rs` — `implicit_imports`, whose entries carry
`NodeSpan::none()` (`DefaultImport::to_import`).

**Decided ([`docs/spec/modules.md`](../spec/modules.md), *One module, one import* and *The
default imports*):** "an alias may not collide with the name of another imported module", and
"a default entry participates in ambiguity exactly as a written import does".

**Open question for the language owner:** whether the second sentence carries the first rule
to a default entry. The chapter's text reads that way, which is what this ticket assumes, but
the *One module, one import* section names no default import and the decision (`SPEC-3`) was
taken for written ones. Confirm that `import Widget as Basics` is meant to be an error before
implementing; if it is not, the chapter's **Not implemented:** paragraph under that section
becomes a stated exception instead and this ticket closes without code.

**Problem:** `check_import_list` reads `imports` — the written lines — only. A default import
is dropped from the scope only when the file writes an `import` of the same module
(`implicit_imports`), so an alias spelled like a default module name leaves that default in
force. `import Widget as Basics` registers `Widget`'s names under `Basics.` while the implicit
`import Basics exposing (..)` keeps registering `Basics`' under the same prefix: both resolve
and nothing is reported, which is the silent merge `LANG-7` closed for two written lines.

```zel
module Merged exposing ()

import Widget as Basics

x = Basics.label   -- Widget's
y = Basics.not     -- Basics'
```

This canonicalizes with no error (it is the block under *One module, one import* tagged
`expect=ok`, beside the **Not implemented:** paragraph that cites this ticket). The same holds
for `import Char as Maybe` followed by `Maybe.withDefault`.

**Approach:**

1. Once the open question is settled, have `new_environment` pass `check_import_list` the
   modules `implicit_imports` returned, so it can compare each written line's alias against
   their names. Only the defaults the file does not replace count — a default is already
   absent from that list when the file writes `import Basics`, which is what keeps
   `import Basics as B` legal.
2. Report the written line as the primary label, since it has a span, and name the default
   import in a note rather than a secondary label: the default carries `NodeSpan::none()`,
   so there is no line to underline. `AmbiguousVariables` does the same for the contributor
   the module never wrote (`SPEC-32`, `ImportOrigin`).
3. Mark the scope incomplete on the same terms as the other list errors in
   `check_import_list`, so the rejected line's names do not cascade into not-found errors.

**Acceptance:** `cargo test --test spec` is red on the `expect=ok` block under *One module,
one import* that carries `import Widget as Basics`; retag it
`expect=canonical-error:EnvironmentErrors`, delete the **Not implemented:** paragraph before
it, and the suite is green. `crates/zelkova-compiler/tests/canonical.rs` gains a test through
`canonicalize_with_interfaces` that asserts the error, that its primary label is the
`import` line's range, and that its note names the default import, plus one that
`import Basics as B` is still accepted. Mutation-check each by disabling the new comparison.

**Found:** in the review of the `LANG-7` PR, which left the case out because the compiler's
own imports have no source line to point a second label at. That is a reason to put the
default in a note, not to leave the case unchecked; whether to reject it at all is the
question above, so `LANG-7` did not widen what the compiler rejects.
