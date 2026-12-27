// The JavaScript checks over `Task.andThen` (docs/spec/evaluation-semantics.md#sequencing and
// #running-a-task). `cargo test` pins the text `std/core`'s `Task` is emitted as
// (crates/zelkova-js/tests/javascript.rs) and does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file compiles its fixture itself, with the compiler built from this checkout, and
// runs the emitted `Task`s under the runtime's `$runTask`:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_and_then. `Effects` is a facade whose companion records
// each call, and `App` chains those effects, and plain `Task`s, with `andThen`.
//
// Mutation-checked in std/core/src/Task.zel: `andThenRun` calling `run` directly instead of
// returning a `Bounce` of the call turns the left-nested test red with a stack overflow, and
// `succeedRun` and `andThenContinue` doing the same as well turns the right-nested one red. In
// runtime/js/zelkova.mjs, `$effect` going on without waiting for a companion's promise turns the
// two tests of the order red, and its `catch` throwing again turns the two tests of a failed
// effect red. Those two pin the runtime: `andThen` cannot tell a failed `Result` from any value.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, beforeEach, describe, test } from "node:test";
import { setImmediate as hostTurn } from "node:timers/promises";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_and_then");
const output = join(fixture, "build", "out", "js");

let App;
let Effects;
let Companion;
let Task;
let $runTask;

before(async () => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
  const load = (...path) => import(pathToFileURL(join(output, ...path)));
  ({ $runTask } = await load("zelkova.mjs"));
  Task = await load("zelkova-core", "Task.mjs");
  const dir = "package-and-then";
  App = await load(dir, "App.mjs");
  Effects = await load(dir, "Effects.mjs");
  Companion = await load(dir, "Effects.companion.mjs");
});

beforeEach(() => {
  Companion.calls.length = 0;
  Companion.held.length = 0;
});

describe("the order andThen runs its two Tasks in", () => {
  test("runs the second effect only once the first has finished", async () => {
    const result = $runTask(App.inOrder);
    await hostTurn();
    assert.deepEqual(Companion.calls, [1n]);

    Companion.held[0]();
    assert.deepEqual(await result, { $: "Ok", a: 2n });
    assert.deepEqual(Companion.calls, [1n, 2n]);
  });

  test("does not call its function before the first Task has produced a value", async () => {
    const handed = [];
    const task = Task.andThen((value) => {
      handed.push(value);
      return Task.succeed(2n);
    }, Effects.wait(1n));
    assert.deepEqual(handed, []);

    const result = $runTask(task);
    await hostTurn();
    assert.deepEqual(handed, []);

    Companion.held[0]();
    assert.equal(await result, 2n);
    assert.deepEqual(handed, [{ $: "Ok", a: 1n }]);
  });
});

describe("a first Task whose effect fails", () => {
  const failure = { $: "Err", a: { $: "Threw", a: "Error: refused 1" } };

  test("hands the function the failure as a Result", async () => {
    assert.deepEqual(await $runTask(App.handedOn), failure);
  });

  test("still runs the Task the function returns", async () => {
    assert.deepEqual(await $runTask(App.afterFailure), { $: "Ok", a: 2n });
    assert.deepEqual(Companion.calls, [1n, 2n]);
  });
});

describe("a long chain of andThens", () => {
  const length = 100_000n;

  test("runs right-nested in constant stack", async () => {
    assert.equal(await $runTask(App.rightNested(length, 0n)), length);
  });

  test("runs left-nested in constant stack", async () => {
    assert.equal(await $runTask(App.leftNested(length, Task.succeed(0n))), length);
  });
});
