# BUG-64 · A deeply nested recursive union overflows the JavaScript stack at a facade

**Severity:** low (the program aborts, but only for a value some thousands of links deep, and with
the host's `RangeError` rather than a description naming the export).

**Location:** `crates/zelkova-js/src/lib.rs` — `Predicates::union_function`, whose `$is$…` function
calls itself for each link, and `Conversions::union`, whose `$send$…` and `$receive$…` functions do
the same for a union holding a list.

**Problem:** a union that is recursive through its own constructor is walked by a function that
recurses once per link. With

```zel
type Chain
  = End
  | Link Int Chain
```

an `unsafe same : Chain -> Chain` whose companion returns its argument answers for a chain of 5,000
links and throws `RangeError: Maximum call stack size exceeded` at 20,000. A union holding a list,
`Link (List Int) Chain`, does the same on the way in, since its lists are converted there. A `List`
of any length is not affected: `$isArrayOf`, `$listToArray` and `$arrayToList` are loops.

**Found while:** testing long values for `GEN-29`.

**Approach:** a constructor whose last argument is the union itself, at the same arguments, can be
a loop in the predicate: test the others, then continue with that one. The conversion of such a
constructor builds the new value with the last field left to fill in and continues likewise. That
covers a chain. A union that branches still recurses, once per level of its depth.

**Acceptance:** a check under `tests/js/` in which a chain of a million links crosses to a companion
and back, for a union holding no list and for one that holds one.
