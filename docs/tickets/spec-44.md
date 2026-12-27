# SPEC-44 · Whether an alias spelled like an auto-imported module should shadow it, rather than collide with it

**Sizing:** small if the answer stays "an error" (a sentence in *One module, one import* naming the
defaults, so the rule no longer rests on a reading of *The default imports*); small-to-medium if
a written alias shadows the default (a stated exception in two chapter sections, the
`check_import_list` comparison replaced by a scope rule, and the tagged blocks retagged). It
grows if the answer differs per default, or between the qualified prefix and the unqualified
names the default exposes.

**Location:** [`docs/spec/modules.md`](../spec/modules.md) — *One module, one import* (the rule
"an alias may not collide with the name of another imported module", which names only written
imports) and *The default imports* (every module "behaves as though it began with these eight
imports", and "a default entry participates in ambiguity exactly as a written import does");
`crates/zelkova-compiler/src/canonical/environment.rs` — `check_import_list` and
`EnvError::AliasCollidesWithDefaultImport`; `crates/zelkova-compiler/src/default_imports.rs` —
`DEFAULT_IMPORTS` and `implicit_imports`.

**Found while:** working `LANG-94`. Its ticket asked the language owner whether `import Widget
as Basics` is meant to be an error, and was implemented on the reading the chapter's text
supports: a default import is an imported module, so the collision rule applies to it. The
language owner agreed to keep that behaviour for now and to decide separately whether it is the
right one, which is this ticket.

**Problem:** the rule as it stands is an error at the written line:

```zel
module Merged exposing ()

import Widget as Basics

x = Basics.label   -- Widget's
y = Basics.not     -- Basics', through the implicit `import Basics exposing (..)`
```

`Basics.` would otherwise mean two modules at once, and that is what the collision rule exists
to prevent. The cost sits on the other side, and the chapter does not weigh it:

- The program is rejected for a name the file never wrote. A module that wants `Basics` or
  `List` or `Tuple` as an alias for something of its own has to be told about a list of eight
  names it did not import.
- Adding a ninth default import later turns every file already using that name as an alias
  into an error, so the list of defaults is part of every package's compatibility surface.
- A default the package cannot yet provide still reserves its name: `import Widget as Char` is
  an error against the `std/core` that ships `Char` only as `Char.ignored`, so the set of
  reserved names is the list of eight and not what the package can provide.
- The chapter already lets a written `import` *replace* an implicit one (`import Maybe as M`
  means `M.map` and no unqualified `Maybe`), so "a written line takes precedence over the
  implicit one" is a rule the language has. Whether it extends to an alias spelled like a
  *different* default's module name is the question.

**Settled (2026-12-26, by the language owner):** option 1: keep the error, and make the rule explicit.
[`DEC-32` decision 12](../decisions/dec-32.md#12--an-alias-spelled-like-a-default-imports-module-stays-an-error) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the ticket does not pick. Options, with what each costs:

1. **Keep the error**, and make the rule explicit. *One module, one import* names the default
   imports as modules it counts, and the `Unprovided` block's behaviour (a default the package
   cannot yet provide still counts) is stated rather than implied. No compiler change.
2. **A written alias shadows the default**: the implicit entry for that module is dropped, as it
   is when the file writes `import Basics`, so `import Widget as Basics` means `Basics.label`
   and no `Basics.not`. Then say what happens to the unqualified names the default exposed
   (`Int`, `True`, `+` come from `import Basics exposing (..)`): they stay in scope, which
   leaves `Basics.` and `Int` coming from different modules, or they go too, which makes an
   alias able to remove `Int` from the module.
3. **Shadow only the qualified prefix**: the alias takes `Basics.`, the implicit import keeps
   its unqualified names. Smallest surprise for a reader of the file, and the only option that
   needs a second scope rule beside the replace rule.

**Acceptance:** the chapter states one answer, and the blocks under *One module, one import*
that carry `import Widget as Basics` and `import Widget as Char` (the `Unprovided` block) are
tagged to match it: `expect=canonical-error:EnvironmentErrors` if the answer is option 1,
`expect=ok` plus a block showing which names each prefix resolves if it is option 2 or 3.
`cargo test --test spec` is green. If the answer is not option 1, a `LANG-` ticket is filed for
the compiler change, naming this chapter and the block that goes red.
