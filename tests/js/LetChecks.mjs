// The JavaScript check over a `let` (docs/spec/evaluation-semantics.md#let-follows-the-same-rule).
// `cargo test` pins the text one is emitted as (crates/zelkova-js/tests/javascript.rs) and does not
// run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_lets; its manifest says what each module is for.
// `tests/LetTests.zel` holds the Zelkova tests, each judged by the value it computes, and every one
// of them has to pass. What a value cannot show — what is evaluated, how often and when — is read
// here off `src/Order.zel`, whose bindings call a companion that records each call.
//
// Mutation-checked in crates/zelkova-js/src/lib.rs, each turning this file red:
//   - `Emitter::let_statements` writing the values in the order of their names: "in dependency
//     order", and `zelkova test`, with a `ReferenceError`;
//   - the same function leaving out a value nothing names, by its `$let`: "once each";
//   - `Emitter::let_block` writing no block: the module does not load;
//   - `holds_lambda` answering `false`: `aLocalFunctionKeepsItsIteration`;
//   - `has_tail_call` without its `Let` arm: `aLoopRunsThroughALet` and
//     `aCopysLoopRunsThroughALet`, out of stack;
//   - `Emitter::let_statements` passing no `Looping` to `Emitter::function`: the loops of
//     `src/Locals.zel`, `aLocalFunctionIsALoop` among them, out of stack.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_lets");
const output = join(fixture, "build", "test", "js", "package-lets");

let tests;
let Order;
let marksOf;
let markedAsItLoaded;

before(async () => {
  tests = spawnSync("cargo", ["run", "--quiet", "--", "test", fixture], {
    cwd: repository,
    encoding: "utf8",
  });
  const trace = await import(pathToFileURL(join(output, "Trace.companion.mjs")));
  marksOf = trace.marksOf;
  Order = await import(pathToFileURL(join(output, "Order.mjs")));
  markedAsItLoaded = [...trace.marked];
});

describe("zelkova test over the fixture", () => {
  test("passes every test, and runs at least one", () => {
    assert.match(tests.stdout, /^([1-9]\d*) tests: \1 passed, 0 failed, 0 errored$/m);
    assert.equal(tests.status, 0, tests.stderr);
  });

  test("runs the tests a loop and a derivation's `let` are read by", () => {
    for (const name of [
      "aLoopRunsThroughALet",
      "aLocalFunctionKeepsItsIteration",
      "aDerivedAnswerIsALocalFunction",
      "aCopysLoopRunsThroughALet",
      "aLocalFunctionIsALoop",
      "aLocalLoopsLambdasKeepTheirIteration",
      "instancesAndDerivationsLoopLocally",
    ]) {
      assert.match(tests.stdout, new RegExp(`^pass {2}LetTests\\.${name}$`, "m"));
    }
  });
});

describe("a `let`'s bindings are evaluated", () => {
  test("in dependency order, through a function", () => {
    assert.deepEqual(marksOf(() => Order.dependencies(1n)), [1n, 2n, 3n]);
  });

  test("once each, used or not, and a function's body not at all", () => {
    assert.deepEqual(marksOf(() => Order.onceEach(0n)).sort(), [1n, 2n, 3n, 4n, 5n]);
  });

  test("when the `let` is reached", () => {
    assert.deepEqual(marksOf(() => Order.whenReached(0n)), [1n, 2n, 3n, 4n]);
  });

  test("only in the arm that is taken", () => {
    assert.deepEqual(marksOf(() => Order.taken(true)), [1n]);
    assert.deepEqual(marksOf(() => Order.taken(false)), [2n]);
  });

  test("ahead of a loop's next arguments, in every iteration", () => {
    assert.deepEqual(marksOf(() => Order.looped(0n, 2n)), [20n, 21n, 10n, 11n]);
  });

  test("as the module loads, after a binding they reach", () => {
    assert.deepEqual(markedAsItLoaded, [90n, 91n]);
  });
});

test("a `let`-bound function's body runs at each call, and not where it is partly applied", () => {
  assert.deepEqual(marksOf(() => Order.called(0n)), [3n, 13n, 14n]);
});
