# SPEC-43 · Whether the constant-stack guarantee covers an instance binding that recurses through its class member

**Sizing:** small if the chapter excludes instance bindings (one sentence and a tagged
block); small-to-medium if the mark is widened (a second identity in `ir::specialise`, plus
tests). Becomes larger if the answer differs between a context-free instance and one with a
context.

**Location:** [`docs/spec/evaluation-semantics.md`](../spec/evaluation-semantics.md#recursion-and-tail-calls)
— the sentence "The guarantee covers a call to the declaration the call is written in", which
says nothing of an instance binding; `crates/zelkova-compiler/src/ir/tail.rs` — the module doc
comment's *What "the function whose body is being walked" is*, which reads the narrower
answer; and `crates/zelkova-compiler/src/ir/specialise.rs` — `read_module`, which keeps a
copy's own mark only for a `Subject::Declaration`.

**Problem:** the chapter promises that "a call to the enclosing declaration, in tail position,
is compiled as a jump back to the top of that declaration". It never says whether an
`instance` binding is a declaration in that sense. `ir::tail::mark` walks only
[`Module::declarations`](../../crates/zelkova-compiler/src/ir/mod.rs) and a constrained
declaration's copies, and **never the member of an instance**, in either pass. So

```
instance Eq Nat where
  eq a b =
    case (a, b) of
      (Succ x, Succ y) ->
        eq x y

      _ ->
        ...
```

is recursion through the class member `eq` at the same instance, and none of its calls is
marked. Because [GEN-11](README.md) emits a loop only for a call the IR marks, that member uses stack
proportional to the input, where a declaration written the same way would not. The chapter makes no carve-out, so
a reader would expect constant stack.

The narrow reading is not an oversight. In the module that declares the class, a binding is
named for the class member it defines, so a call to that member inside it is a `TopLevel`
reference to the binding's *own* qualified name and is, in general, a call to whichever
instance answers at the argument's type — `eq left right` in `instance Eq a => Eq (Box a)`
calls the instance at `a`. Walking members with their own name as identity would mark that
call and be unsound. The sound identity exists only after `ir::specialise`: an
`InstanceMember` reference to the very instance (a context-free instance) or a
`Specialised(k)` reference to the member copy's own index (an instance with a context).

**Settled (2026-12-26, by the language owner):** option 1: widen the guarantee. The chapter states the rule with a **Not implemented:** paragraph, so what is left here is the mark in `ir::specialise`, its tests, and deleting that paragraph. "Itself" is the same member at the same types: a call
from the `Pair a b` copy to the `Pair b a` one is not marked unless the two are one copy.
[`DEC-32` decision 11](../decisions/dec-32.md#11--the-constant-stack-guarantee-covers-an-instances-binding) has the reasons. Where the text below says the
choice is open, this paragraph answers it.

**Approach:** the ticket does not pick. Decide the language question first, then do the one
matching step.

1. **Widen the guarantee.** State in the chapter that an instance binding's call to its own
   member at the same instance is a self tail call. Mark it in `ir::specialise`, where the
   identity is available — never in `ir::build` — for both the `InstanceMember` and the
   `Specialised(own)` shape, and the backend emits it with the loop `Emitter::binding` writes
   for any declaration, which an instance's member already goes through. Cost: a second place
   that sets the mark.
2. **Exclude instance bindings.** Say in the chapter that the guarantee covers a declaration
   and not an instance binding, with a tagged block showing a recursion through a class member
   that is not promised constant stack. Cost: a recursion a user writes as an instance member
   is bounded by the host's stack, and the only workaround is to move the loop into a
   declaration the member calls.

Whichever is chosen, update the *What "the function whose body is being walked" is* paragraph
of `tail.rs`, which points here.

**Acceptance:** `docs/spec/evaluation-semantics.md` states which of the two holds, with a
tagged block, and `cargo test --test spec` is green. If (1), a test in
`crates/zelkova-compiler/tests/ir.rs` asserts the mark on `eq x y` above in a context-free
instance and in a member copy, and is mutation-checked by deleting the new branch; a call to a
class member at *another* instance (`eq left right` in `Eq (Box a)`) stays unmarked. If (2),
a test pins that the member's call is unmarked. In both cases `tail.rs`'s doc
comment and `Emitter::binding`'s no longer say the question is unsettled.

**Found while:** `GEN-6` (PR #411, closed), whose review asked that the open question not
live only in a doc comment. Left unsettled there because it is a language decision, not a
mark-placement detail.
