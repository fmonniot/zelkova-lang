# LANG-96 · A declared constructor, operator or class silently replaces an import's

**Sizing:** small. The check is the one `LANG-29` wrote for values and types, extended to
three more tables; what could make it bigger is a derivable clash (a type that collides only
through its constructors) needing its own error message.

**Location:** `crates/zelkova-compiler/src/canonical/clashes.rs` — `import_clashes`, which
walks functions, class members and `type` declarations and reads `value_providers` and
`type_providers` only (its module doc says "Constructors, operators and classes are
tables of their own and are not read here"); `ClashKind` and `Error::DeclarationClashesWithImport`
in `crates/zelkova-compiler/src/canonical/mod.rs`;
`crates/zelkova-compiler/src/canonical/environment.rs` — `insert_union_type` (puts each
constructor into `constructors` as `Provided::Own`), `insert_local_infix` (`infixes`),
`insert_declared_class` (`classes`), each of which replaces whatever an import put under the
name.

**Decided ([`docs/spec/name-resolution.md`](../spec/name-resolution.md), *A top-level name
comes from exactly one place*):** a declaration whose name an unqualified import also brings in
is rejected, and neither shadows the other.

**Problem:** `LANG-29` enforced that rule for values and types only. A constructor, an operator
and a class a module declares still replace the same spelling an import exposed, with no error.
With `Widget` exposing `Size(..)` (constructor `Small`), `(+)` and a class `Cls`:

```zel
module Main exposing (Mine(..))

import Widget exposing (Size(..), (+), Cls)

type Mine
  = Small

plus2 : Mine -> Mine -> Mine
plus2 a b =
  a

infix left 6 (+) = plus2
```

compiles with `cargo run -- compile` (exit 0): `Small` and `(+)` mean the local ones, and the
import's are unreachable. A local `class Cls` over an imported `Cls` behaves the same through
`insert_declared_class`. Reproduced against the tree at the head of the `LANG-30` branch.

Found while reviewing `LANG-30` (PR 400), whose `Provided` doc comment had assumed
`import_clashes` covered these tables; the comment was corrected there and the gap left for
this ticket.

**Approach:**

1. Extend `import_clashes` to read the `constructors`, `infixes` and `classes` tables. The
   constructor and operator tables hold `Provided`, so `Provider`s come from
   `Provided::candidates`; the `classes` table is a plain map until [`LANG-95`](lang-95.md)
   moves it, so this either follows that ticket or reads the plain entry's module.
2. Add the three kinds to `ClashKind`, and settle how `via` finds the `exposing` entry for a
   constructor (inside `Size(..)` or `Size(Small)`) and an operator (`(+)`). The ticket does not
   pick the wording of the note.
3. Update the module doc of `clashes.rs` and the `Provided` doc in `environment.rs`, which
   currently says only that the guarantee holds for a type.

**Acceptance:** `crates/zelkova-compiler/tests/canonical.rs` has one test per table (a local
constructor, a local `infix`, a local `class` against an import), each expecting
`DeclarationClashesWithImport` with the import named, and each goes red when the table's read
is removed from `import_clashes`. `cargo test --workspace` and `cargo run -- compile std/core`
stay green.
