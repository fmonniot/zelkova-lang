# ERR-51 · A branch mismatch in an argument or a list element is not explained by the other branch

**Sizing:** small-to-medium (a small change if the two list-literal tests allow one; deciding
what each link explains is the larger part)
**Location:** `crates/zelkova-compiler/src/typer/mod.rs` — `Reason::passes_through`,
`Solution::rewrite`; `crates/zelkova-compiler/src/typer/unifier.rs` — `unify_variable`
**Problem:** Where an `if` or a `case` is an argument or a list element, a mismatch between two
of its branches is explained by what surrounds it, and not by the branch that supplied the type.
With `id : a -> a`, `pair : a -> a -> a`, `idc : Color -> Color` and a parameter `c`:

| program | secondary label |
|---|---|
| `id (if c then 2 else idc Red)` | `id`, "expected because of this application" |
| `pair (if c then 2 else idc Red) 3` | `pair (if c then 2 else idc Red)`, the same words |
| `[if c then 2 else idc Red]` | the whole `if`, "expected because of the other elements of this list" |

The `Int` comes from the `2` of the other branch. `id` takes any type, so it supplies none, and
the list has no other element.

**Cause:** An application and a list element link two type variables, as a branch equation does,
and are not among the constraints that only pass a type on (`Reason::passes_through`). The link
keeps its own cause when the type arrives. They are left out because `1 + [1]` and
`push [[1]] [flag]` are explained by the function, which `a_list_literal_that_disagrees_with_its_context_is_blamed_whole`
and `a_list_literal_explains_its_elements_by_an_element_and_the_rest_whole` in
`crates/zelkova-compiler/tests/typer.rs` pin.

**Approach:** Not decided. The application that requires two arguments to agree is a useful
answer, and one that only hands its argument on is not: telling them apart needs more than the
reason of the constraint.

**Acceptance:** A test in `crates/zelkova-compiler/tests/typer.rs` finds the secondary label of
each of the three programs above on the `2`, and the two list-literal tests pass unmodified.

Found in the review of the pull request that closed `ERR-49`, which gives a branch this label
only where nothing around the `if` or the `case` comes first.
