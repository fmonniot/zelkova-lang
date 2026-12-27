# GEN-27 · A `let` expression is not emitted

**Sizing:** medium. The IR already carries everything a backend needs; the work is in the
emitter, and in choosing the shape a `let` takes in JavaScript.

**Location:** `crates/zelkova-js/src/lib.rs` — `Emitter::expression`'s
`TypedTermKind::Let { .. }` arm, which calls `self.unsupported(Construct::Let, ..)`, and the
doc comment of `Construct::Let`. `crates/zelkova-compiler/src/ir/mod.rs` —
`TypedTermKind::Let`, `TypedLetTerm`, `CaseForm::Destructure` and `destructured_value`.
`crates/zelkova-js/tests/javascript.rs` — `a_let_is_refused_by_name`.
[`docs/spec/evaluation-semantics.md`](../spec/evaluation-semantics.md) — *`let` follows the
same rule*, its **Not implemented:** paragraph.

**Found while:** implementing [`LANG-33`](README.md) (closed), which made `let … in` parse,
canonicalize and type check. Emitting it was left out of that change so the front end could
land on its own, and the backend was made to refuse it by name rather than emit a declaration
without it.

**Decided ([`docs/spec/evaluation-semantics.md`](../spec/evaluation-semantics.md), *`let`
follows the same rule*; [`docs/spec/expressions.md`](../spec/expressions.md), *`let … in`*):**
a `let`'s bindings are evaluated when the `let` is reached, in dependency order, once each, and
the value of the whole is the value of the expression after `in`. The bindings of one `let`
are mutually recursive; a cycle among them is rejected before the backend sees it when it holds
a binding without parameters.

**Problem:** a module that holds a `let` checks, and `zelkova_js::emit` refuses it with
`Error::Unsupported { construct: Construct::Let, .. }`, so no program with a local binding
runs. The IR shape is `TypedTermKind::Let { groups, body }`: `groups` is in the order the typer
infers them, which is dependency order except where a cycle holds an annotated binding. Such a
cycle is several groups, its unannotated bindings first and then each annotated one alone, so a
group may name a binding of a later one. And a destructuring binding is already
lowered to a hidden binding named by `destructured_value` followed by one binding per variable,
each a `case` of the hidden one marked `CaseForm::Destructure`. `abort_description` already
has the message for a `Destructure` case that matched nothing, which canonicalization's
irrefutability check makes unreachable from source.

A `let` is also what canonicalization writes for a derived member whose answer type is a
function and whose derivation binds a parameter of it
(`crates/zelkova-compiler/src/canonical/derivation.rs`, `Generated::lambda`): until a `let`
is emitted, such a member is refused by name as any other `let` is, and the refusal says the
member "uses a `let` expression" and points at `derived`, a construct the program never wrote.

**Approach:** the ticket does not choose; it is a decision for whoever takes it.

1. **Where a `let` goes.** A `let` is an expression, and JavaScript's `const` is a statement.
   An immediately invoked arrow function keeps every `let` an expression at the price of a
   call; hoisting the bindings into the enclosing function body is cheaper but needs a `let`
   in a branch or an operand to be lifted with care, since evaluation is strict and the order
   is observable only through non-termination.
2. **Mutual recursion.** A cycle is only possible when every member has parameters, so
   function declarations or `const`s of arrow functions written before any call is made are
   enough. A cycle may span several groups (above), so all of a `let`'s functions have to be in
   scope before any call, and not one group at a time.
3. **A `let`-bound function's arity.** `ir::Declaration::arity` gives a top-level function a
   plain n-ary JavaScript function ([`DEC-18`](../decisions/dec-18.md)); a `let` binding has
   no such field yet, so a call to one either goes through the runtime's curried application
   or the IR grows the same fact for local bindings.
4. **Interaction with `GEN-6`, closed.** The expression after `in` of a `let` in tail
   position is in tail position, and the tail-call mark already looks through a `let`
   (`crates/zelkova-compiler/src/ir/tail.rs`): a self call there carries it, and so the
   loop [`GEN-11`](README.md) emits has to reach into a `let` emitted here: `Emitter::tail` and
   `has_tail_call` (`crates/zelkova-js/src/lib.rs`) take only an `if` and a `case` apart into
   statements, down to a marked call, and a `let` on that path has to be emitted as statements
   too, since a `continue` cannot sit in a function the `let` was emitted as.

**Acceptance:** `a_let_is_refused_by_name` is replaced by tests of the emitted text, including a
destructuring binding and two mutually recursive functions; a fixture under `tests/fixtures/`
with a `let` runs under `node --test 'tests/js/**/*.mjs'`; the **Not implemented:** paragraph in
[`docs/spec/evaluation-semantics.md`](../spec/evaluation-semantics.md)'s *`let` follows the
same rule* is deleted; `Construct::Let` is gone or its doc comment says why it remains; a derived
member whose derivation writes a parameter of a function-typed `R` (the *Not implemented:*
paragraph after the `HashWith` block in
[`docs/spec/type-classes.md`](../spec/type-classes.md)) is emitted and runs, and that paragraph is
deleted.
