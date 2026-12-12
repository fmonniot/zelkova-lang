# SPEC-41 · No chapter says whether an exposed operator's backing function must be annotated

**Sizing:** small — one sentence in `docs/spec/modules.md` and, if it settles the question for
private functions too, a paragraph in `docs/spec/declarations.md`. It becomes medium if the
answer for a private function is "yes", because that is a compiler change as well.

**Location:** `docs/spec/modules.md` — *The `exposing` list*, whose `(+)` row says only that an
operator "must have an `infix` declaration in this module", and the `expect=ok` block under it;
`docs/spec/types.md` — *An exposed declaration must be annotated*, whose rule is about "a
declaration named in its module's `exposing` list"; `docs/spec/declarations.md` — *The function
is declared in the same module*.

**Problem:** the compiler refuses `module Lib exposing ((+++))` over an unannotated
`add` (`Error::ExportedValueNotAnnotated`, raised by the `Operator` arm of `do_exports` in
`crates/zelkova-compiler/src/canonical/mod.rs`, `BUG-32`), because the interface publishes the
function's type beside the operator (`Interface::infix_functions`) and an unannotated
declaration has no type to publish. No chapter states that rule. `types.md`'s rule is about a
declaration *named* in the exposing list, and `add` is not named; the operator is. The one place
that implied an answer was the `expect=ok` block in `modules.md` that exposed `(+)` over an
unannotated `add`, and it implied the opposite. `BUG-32` annotated `add` in that block, so the
rule now lives only in that example and in the compiler.

`docs/tickets/lang-28.md` asks a neighbouring question and leaves it open: whether an `infix`
may name an unannotated function when the operator is *not* exposed ("a spec question the
chapter has not answered"). Today a private operator over an unannotated private function
compiles.

**Approach:**

1. Decide the exposed case: the compiler's behaviour is that the backing function must carry an
   annotation when its operator is exposed, directly or through `exposing (..)`. Write that as a
   sentence in *The `exposing` list* of `modules.md`, with an `expect=canonical-error:ExportedValueNotAnnotated`
   block beside the existing `expect=ok` one, and say whether it also belongs in `types.md`'s
   *An exposed declaration must be annotated*.
2. Decide whether any `infix` function must be annotated, exposed or not. That answers the open
   question in [LANG-28](lang-28.md) and, if "yes", is a `LANG-` ticket for the compiler. This
   ticket does not pick.
3. State the class-member case, which the compiler accepts without an annotation rule because a
   member's signature belongs to its class and an importer finds it through the class: an
   exposed operator over a member of a class the module declares.

**Found during:** `BUG-32`, deliberately not folded in there under *A spec change and a
semantics change do not share a diff* in [`docs/spec/conventions.md`](../spec/conventions.md).

**Acceptance:** `cargo test --test spec` is green with a tagged block in `modules.md` showing an
exposed operator over an unannotated function as `expect=canonical-error:ExportedValueNotAnnotated`,
which goes red if the `Operator` arm of `do_exports` is made unconditionally `Ok`; and
`docs/tickets/lang-28.md` no longer calls the exposed case an open question.
