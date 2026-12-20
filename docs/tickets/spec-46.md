# SPEC-46 · The spec does not say which `negate` a prefix negation applies

**Sizing:** small. One short subsection in [`docs/spec/expressions.md`](../spec/expressions.md)'s
*Prefix negation* with tagged blocks, and a matching sentence in [`docs/spec/lexical-structure.md`](../spec/lexical-structure.md)'s.
It grows if the answer for a `zelkova-core` module (below) is not the one the compiler has.

**Location:** [`docs/spec/lexical-structure.md`](../spec/lexical-structure.md), *Prefix negation*
("`-e` means the negation of `e`, and has the type of `e`");
[`docs/spec/expressions.md`](../spec/expressions.md), *Prefix negation*;
[DEC-31](../decisions/dec-31.md); `crates/zelkova-compiler/src/canonical/mod.rs` — `negation`,
`Error::NegateUnavailable` and `Error::NegateMissing`; `crates/zelkova-compiler/src/scalars.rs` —
`NEGATE`.

**Problem:** `LANG-4` made `-e` the application of `Basics.negate` to `e`, named by its
declaration and never looked up in scope, and recorded why in `DEC-31`. The chapters say only
that `-e` is "the negation of `e`". What a reader cannot learn from them, and a program can
observe:

- A `negate` the module declares, a parameter named `negate` and a `let` binding named `negate`
  do not capture `-e`; it is still `Basics.negate`.
- An `import Basics as B`, or an import of `Basics` that exposes no `negate`, does not stop `-e`
  from working.
- A module of `zelkova-core` receives no default imports, so a `-e` in one needs an
  `import Basics`; without it the error is `NegateUnavailable`, and a `Basics` in reach that
  declares no `negate` is `NegateMissing`. Inside `Basics` itself, `-e` is the module's own
  `negate`.

`DEC-31` once argued the first of these from the chapter's sentence that the prefix rule "has no
exceptions", which is about *where* a `-` negates rather than subtracting, and does not say
this. A decision entry states why a rule is what it is, and the rule has no chapter yet.

**Approach:**

1. Write the rule in *Prefix negation* in the chapter's voice: `-e` is `negate e` with the
   `negate` that `Basics` declares as a member of `Number`, whatever the module has in scope.
2. Pin the first two bullets with `expect=ok` blocks (a module with its own `negate`, and one
   importing `Basics as B`). The third concerns `zelkova-core` modules only and may be stated in
   [*Modules*](../spec/modules.md) or left to `DEC-31`; the ticket does not pick.
3. Change `DEC-31`'s *Where the rule lives* to point at the new text and drop its reference to
   this ticket.

**Found while:** reviewing `LANG-4`, whose PR body admitted the chapters did not say this and
filed nothing for it. The change is a spec diff and does not share a diff with the compiler's
(*A spec change and a semantics change do not share a diff*).

**Acceptance:** `cargo test --test spec` passes with the new blocks, and mutating the compiler
to resolve `-e` through scope (`env.find_value` on the bare name `negate` in `negation`) turns
at least one new block red; a block that stays green under that mutation does not pin the rule.
