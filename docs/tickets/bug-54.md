# BUG-54 · A module's functions are canonicalized in `HashMap` order, so independent diagnostics come out in a different order on each run

**Severity:** low (every error is still reported, and none is lost or changed; only the order of
errors that do not depend on each other moves between runs, which a test or a diff of build output
cannot rely on).

**Location:** `crates/zelkova-syntax/src/parser/mod.rs` — `Module::from_declarations`, which
buckets the function declarations into a `HashMap<Name, FunctionParts>` and builds
`Module::functions` by consuming that map, and the field `Module::functions`, whose doc comment
(unlike its neighbours `classes` and `instances`, which say "in source order") says nothing about
order; `crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize_recovering`, whose two
branches (`source.binding_foreign` and the other) walk `source.functions` and push each
declaration's errors as they go, and `do_values`.

**Found while:** closing `LANG-11`. The `TODO` that sat beside this map is gone with that ticket,
and the review of it noticed the map's iteration order is still what the module's errors follow.
Left alone there: the order of `Module::functions` is not what `LANG-11` is about.

**Problem:** a `HashMap`'s iteration order differs from one map to the next, because each carries
its own random seed. Six independent declarations, each naming a value that does not exist:

```zel
module Main exposing (a, b, c, d, e, f)

a : Int
a = missing1

b : Int
b = missing2

c : Int
c = missing3
-- … d, e, f likewise, naming missing4, missing5, missing6
```

`cargo run -- compile` on a package holding it reports the six "cannot find a value named
`Main.missingN`" errors in a different order each time; four consecutive runs on the `LANG-11`
branch printed them as `142365`, `152634`, `245613` and `456123`. A reader gets the errors in an
order that has nothing to do with the file, and two runs over one source differ.

Nothing else in the compiler is known to read `Module::functions`' order: `canonical/mod.rs`
already sorts where an order is observable (for instance the broken values by name, and the
dependency graph's nodes by name), and a `let`'s bindings are put back in the order written. That
is what makes this a diagnostics-order defect and no worse.

**Fix:** keep the order the declarations were written in. `from_declarations` already walks them
in order, so replace the map with a `Vec<FunctionParts>` and a `HashMap<Name, usize>` that finds a
name's entry, or an equivalent that remembers insertion order, and document `Module::functions` as
"in the order each name first appears". Whether "first appears" counts an annotation or only a
binding is for the fixer to settle: they differ only when a name's annotation is written apart
from it, which `LANG-11` makes an error. If the probe above still varies after the change, another
`HashMap` iteration feeds `errors`; file that separately and do not widen this ticket.

**Acceptance:** a test in `crates/zelkova-compiler/tests/canonical.rs` that canonicalizes a module
of six or more independent declarations, each naming a distinct value that does not exist, and
asserts the errors' names come back in source order. Run it in a loop of twenty or so, because a
single run of six passes by chance one time in 720. Mutation-check it by restoring the
`HashMap`'s iteration order and seeing it go red. `cargo run -- compile std/core` is unchanged.
