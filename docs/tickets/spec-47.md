# SPEC-47 · No chapter says how general an unannotated declaration is, or what a cycle of them gets

**Sizing:** small for the chapter text and its tagged blocks; small-to-medium if a cycle's
members may take a record type from one another, which changes `infer_group`.

**Location:** [`docs/spec/types.md`](../spec/types.md#an-exposed-declaration-must-be-annotated)
— "it gets whatever type the checker infers for it";
[`docs/spec/records.md`](../spec/records.md#a-use-does-not-decide-a-records-type);
`crates/zelkova-compiler/src/typer/mod.rs` — `infer_group`, `type_check_recovering`,
`Supplier::Cycle`; `crates/zelkova-compiler/src/canonical/mod.rs` — `inference_groups`.

**Problem:** [*Expressions*](../spec/expressions.md) says how general a `let` binding written
without an annotation is. For a top-level declaration the spec says only that a private one
gets the type the checker infers. The compiler does the following, and a program can observe
each:

- A declaration is as general as its body allows: two others may use it at two types.
- Unannotated declarations that mention each other are inferred together, and use one another
  at one type each. `p x n = q (x, x) (n - 1)` with `q x n = p x n` is a circular type.
- An annotated declaration is not part of such a cycle, so an annotation breaks one.
- A field read in a cycle does not take its record type from another member's body. This is
  rejected (`RecordTypeUnknown` on `(mk n).x`), and adding `rd : Int -> Int` makes it
  compile:

  ```
  mk n = if n == 0 then { x = 3 } else { x = rd (n - 1) }

  rd n = (mk n).x
  ```

  The same two bindings in a `let` type check, because a `let`'s field constraints wait for
  the whole enclosing declaration. *Records* names "the result of a function whose type is
  known" as a supplier and does not say whether `mk`'s type is known to `rd`. Its sentence
  about a use from another declaration is about a caller supplying a parameter's record type,
  which is a different case.

**Approach:** the ticket does not pick the last question; the language owner does.

1. State in *Types* how general an unannotated declaration is, what a cycle of them gets, and
   that an annotation breaks a cycle, with a tagged block for each.
2. Decide the field read, and state it in *Records*:
   - **Reject, as today.** One rule for every top-level declaration: its field reads are
     answered by itself and by declarations outside its cycle. Which declarations type check
     does not depend on the order a cycle is solved in. Cost: it differs from `let`, and
     adding a mutual reference to a working helper can make it need an annotation.
   - **Accept, as `let` does.** A cycle's field reads wait for the whole group. Cost:
     `infer_group` then reads the fields of all members at once, and has to keep a member's
     *use* of another (an argument it passes) from supplying a record type, which the
     *Records* sentence forbids; only a callee's own body may.

   **Recommendation:** reject. It is what the compiler does, the fix is one annotation and the
   error's note says so, and option 2 needs a line drawn between a callee's body and a
   caller's argument inside one joint solve.

**Acceptance:** `types.md` and `records.md` state the rules above, with a tagged block for the
cycle's field read, and `cargo test --test spec` is green. If the program is to be accepted,
a `LANG-` ticket is filed for `infer_group` and the block is under a **Not implemented:**
paragraph.

**Found while:** reviewing `BUG-55` (PR #488), which began inferring unannotated declarations.
Left out of that PR because a language rule does not change in the diff that fixes the checker.
