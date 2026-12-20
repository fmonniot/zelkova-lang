# BUG-55 · A declaration that refers to an unannotated declaration of its own module is never type checked

**Severity:** medium (a type error in ordinary code is accepted by `check_package`, and
`compile` only fails later, in the JavaScript emitter, with a message about the type checker
rather than about the mistake; a checker that does not run on a declaration cannot be trusted
for the spec's `expect=ok` blocks that reach one).

**Location:** `crates/zelkova-compiler/src/typer/mod.rs` — `type_check_recovering`, whose
environment holds the imported interfaces' values and this module's *annotated* values
(`canonical::Value::TypedValue`) and its broken declarations' annotations, and no
`canonical::Value::Value`; `solve`, which turns the resulting `ErrorKind::UnboundVariable` into
`Solved::UnboundName` instead of an `Error`; `Solved::UnboundName` in the same file and
`crates/zelkova-compiler/src/ir/mod.rs`, where the declaration is refused;
[`docs/spec/conventions.md`](../spec/conventions.md)'s `expect=ok` row, which records the gap
as "about one in nine of the declarations with a body ... skipped".

**Problem:** [*Types*](../spec/types.md) allows a declaration without an annotation, so a
module may write a helper and use it. The typer does not infer the helper: it is absent from
the environment, so a declaration that names it hits `UnboundVariable`, which `solve` records
as `Solved::UnboundName` and reports nothing for. The user's declaration is walked past
whole, annotation or not. With a scratch package depending on `std/core`:

```zel
module Main exposing (f)

import Maybe exposing (Maybe(..))

k a b =
  a

f : Int -> Int
f a =
  k (a + Just 2) a
```

`zelkova compile` prints `checked modules: ["gap:Main"]` and only then fails, in code
generation: "`f` cannot be compiled to JavaScript, because the type checker could not check
it". `a + Just 2` is the type error, and it is never reported. The same gap hides every
mistake in the spec chapters' `expect=ok` blocks that reach an unannotated helper, for example
`f a b = a - -b` and `f a b = -a + b` in [`expressions.md`](../spec/expressions.md); they pass
only because the typer never reaches them.

This is a gap in the compiler and not a rule of the language. It is not a lost class
obligation: nothing is dropped from an obligation, the declaration is not checked at all. No
open ticket covers it: `ERR-8` is warnings, `TIDY-17` is `Solved::Untranslatable`, and `BUG-52`
(closed) was the same silence for a class derivation's bindings.

**Found:** in review of the `LANG-4` PR, where `sub 0 b` (the old reading of `-b`) went through
the same unannotated `sub`. Left unfixed there because it predates that PR and changes what the
typer accepts across the whole tree.

**Approach:** undecided between two routes, which this ticket does not pick.

1. Infer the module's unannotated declarations first, in dependency order (the order
   `dependencies.rs` already yields), generalise each, and put its scheme in the environment
   before the declarations that use it are checked. A cycle of unannotated declarations needs
   a rule (infer the group together, or require an annotation to break it).
2. Put an unannotated declaration in the environment as a fresh monomorphic variable and
   unify it with its own body's type when that body is reached. Smaller, but a helper used at
   two types is then a type error unless it is generalised, which is the behaviour the spec
   should settle first.

Either route has to settle what *a constraint is never inferred* ([*Type
classes*](../spec/type-classes.md#a-constraint-is-never-inferred)) means for an unannotated
helper that uses `+`: it is already `ConstraintNeedsAnnotation` for a declaration the typer
reaches, and a helper that is now reached must not change that.

**Acceptance:** `cargo run -- compile` on the package above exits non-zero with a type error
blamed on `a + Just 2`, and `crates/zelkova-compiler/tests/typer.rs` pins that error, with its
label range, for a declaration that uses an unannotated helper of its own module. Then
`docs/spec/conventions.md`'s `expect=ok` row loses the "reference to a declaration of the same
module written without an annotation" caveat and the one-in-nine figure, and
`cargo test --test spec` still passes with any spec block that was passing only for being
skipped annotated or corrected. `cargo run -- compile std/core` and `cargo run -- test
std/core` keep their pinned results.
