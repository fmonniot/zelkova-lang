# GEN-31 · A `let`-bound function's self tail call uses stack

**Sizing:** small-to-medium. The loop exists; what could make it bigger is telling the marks of
two functions apart in one body.

**Location:** `crates/zelkova-compiler/src/ir/tail.rs` — `mark`, whose module doc comment ends "a
call to one is never marked"; `crates/zelkova-js/src/lib.rs` — `Emitter::binding`, which writes the
loop for a declaration, and `Emitter::let_statements`, which writes a `let`-bound function.

**Problem:** a loop written as a local function is not one:

```zel
sumTo : Int -> Int
sumTo n =
  let
    go acc m =
      if m == 0 then acc else go (acc + m) (m - 1)
  in
  go 0 n
```

`go` is emitted as a plain recursive function, so `sumTo 1000000` ends in node's `RangeError:
Maximum call stack size exceeded`, where the same function written as a declaration runs in
constant stack.

**Decided ([*Recursion and tail
calls*](../spec/evaluation-semantics.md#recursion-and-tail-calls), [`DEC-34` decision
2](../decisions/dec-34.md#2--a-function-a-let-binds-has-the-constant-stack-guarantee)):** the
guarantee covers a function a `let` binds, for a call it makes to itself in tail position in its own
body. A call to an enclosing function from inside a local one is not covered, and neither is mutual
recursion.

Found while working [`GEN-27`](README.md) (closed), which emits a `let`-bound function for the
first time.

**Approach:**

1. Mark such a call. A mark names the function whose body is walked, and a body can then hold
   marks of two functions, the declaration's and the local's, so the IR has to say which one a mark
   is for or the walk has to restart at each local function. Either is fine: it is the
   implementer's choice.
2. Emit the loop for a local function as `Emitter::binding` does for a declaration, `$next0` and
   `$loop0` included; the names may repeat, since the inner function is a scope of its own.

**Acceptance:** the chapter's **Known gap:** paragraph is gone, `sumTo 1000000` above is
`500000500000` in `tests/fixtures/package_lets`, run by `node --test 'tests/js/**/*.mjs'`, and a
local function that captures a value of a loop's iteration still keeps it.
