# BUG-62 · A declaration with many type constraints overflows the compiler's stack

**Severity:** medium (the compiler aborts with no diagnostic on a valid program, and is slow well
before that).

**Location:** `crates/zelkova-compiler/src/typer/unifier.rs` — `unify`.

**Problem:** `unify` solves the first constraint of a declaration, applies the answer to every
constraint after it, and calls itself on those. So its recursion is as deep as the declaration has
constraints, each frame holding a list of its own, and its work is the square of their number even
before the size of the types is counted. `infer_annotated` hands it one declaration's constraints
at a time, so the size of one declaration is what reaches it.

A derived `compare` is a large declaration nobody wrote. Measured on a package whose one module
declares `type Msg` with *n* constructors of one `Int` each, derives `Eq` and `Comparable` for it
and compares two (`zelkova compile`, release build):

| constructors | time | |
|---|---|---|
| 8 | 0.2 s | |
| 16 | 1.7 s | |
| 24 | 11 s | |
| 32 | 39 s | |
| 40 | 66 s | `thread 'main' has overflowed its stack`, and the process aborts |

A debugger stopped in the run at 24 constructors shows `unify` over 4,000 frames deep, below
`infer_annotated`. The emitted module is not the cost: 1 MB at 32 constructors.

**Fix:** a loop over the constraints with one substitution that grows, applied to a constraint
when its turn comes, keeps the order they are solved in, which `unify`'s doc comment says decides
the error reported and the explanation given for a type. The recursion is the crash. The time also
depends on what `Substitution::apply` and `Substitution::merge` cost.

**Acceptance:** the program above with 40 constructors compiles; every error text pinned in
`crates/zelkova-compiler/tests/typer.rs` stays as it is; and a test type-checks a declaration of
more constraints than today's recursion survives, mutation-checked. The PR gives the table's times
again.

**Found while:** measuring derived members for `GEN-26`. It predates it.
