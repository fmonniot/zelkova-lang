# GEN-29 · A list crosses the JavaScript facade boundary as a `Cons` chain, not as an array

**Sizing:** medium. The check is one predicate, but the conversion has to run in both
directions (an argument the companion receives, a result it returns), and which direction
converts, and whether a nested list does, is the part this ticket does not decide. It grows
if the representation chosen touches the IR or the runtime's own list helpers.

**Location:** `crates/zelkova-js/src/lib.rs` — `Predicates::test` and `predicate`, which treat
`List.List` as any other union; the forwarding code an `unsafe` facade and an effectful facade's
`$effect` call site get. [`docs/spec/interop.md`](../spec/interop.md) — *Which types may cross
the boundary*, the `A list` row of the table and the **Known gap:** paragraph beneath it.

**Found while:** reviewing `LANG-44` (PR #428), which made a list writable and so made the row
reachable. Left unfixed there: `LANG-44` is a front-end change, and the representation across
the boundary is a code-generation decision.

**Problem:** the table says a list's JavaScript predicate decides that "the value is an array,
every element of which satisfies the element type's predicate". `zelkova-js` has no case for
`List`: it is `std/core`'s ordinary union `type List a = Nil | Cons a (List a)`, so it is decided
by the generic union predicate, which reads `$`. Both halves of the row therefore fail:

- a companion receives a list as `{$: "Cons", a: 1n, b: {$: "Nil"}}` and not as `[1n]`;
- an `unsafe` facade whose companion returns `[3n]` for `unsafe back : Int -> List Int` aborts
  as malformed, because the predicate rejects an array: ``the companion returned a value its
  declared type, `List Int`, does not admit``.

Reproduced by hand with `unsafe show : List Int -> Int` and `unsafe back : Int -> List Int`
against a companion that logs its argument and returns `[3n]`.

**Approach:** the ticket does not pick.

What the spec decides: a list crosses JavaScript as an array whose elements each satisfy the
element type's predicate, and WebAssembly as a `list`. What it leaves open is how the compiler's
own representation of a list (the `Cons` chain, as emitted for any union) is converted to and
from that array. The options are a conversion in the facade's forwarding code at the boundary, in
each direction, or a different runtime representation of `List` in every program, which would
change what `Cons` and `Nil` emit as and is [`DEC-18`](../decisions/dec-18.md)'s territory. The
first costs a walk per crossing that the predicate already costs; the second moves the cost into
every list operation. Either needs the question of a list nested in a union or a tuple answered,
since the predicate walks into those.

**Acceptance:** a test in `crates/zelkova-js/tests/javascript.rs` (and a fixture run by
`node --test 'tests/js/**/*.mjs'`) in which an `unsafe` facade takes a `List Int` and returns
one, the companion seeing an array and returning one, and the program running to the expected
value; a companion returning a non-array, or an array with an element that fails the element
predicate, aborts naming the export. The **Known gap:** paragraph under the table in
`docs/spec/interop.md` is deleted in the same change.
