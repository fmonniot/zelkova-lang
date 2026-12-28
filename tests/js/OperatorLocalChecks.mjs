// The JavaScript check over an operator used where a local has the name of the function it stands
// for. `cargo test` pins the text one is emitted as (crates/zelkova-js/tests/javascript.rs) and
// does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_operator_locals; its manifest says what each module is
// for. `tests/OperatorTests.zel` holds the Zelkova tests, each judged by the value it computes,
// and every one of them has to pass.
//
// Mutation-checked in crates/zelkova-js/src/lib.rs, each turning this file red:
//   - `Emitter::top_level` answering `mangle(name)` whatever is in scope;
//   - `Emitter::binding` putting no parameter in scope: the module does not load;
//   - `emit` writing the second name of a parameterless binding ahead of the binding: the module
//     does not load.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_operator_locals");
const output = join(fixture, "build", "test", "js", "package-operator-locals");

let tests;

before(() => {
  tests = spawnSync("cargo", ["run", "--quiet", "--", "test", fixture], {
    cwd: repository,
    encoding: "utf8",
  });
});

describe("zelkova test over the fixture", () => {
  test("passes every test, and runs at least one", () => {
    assert.match(tests.stdout, /^([1-9]\d*) tests: \1 passed, 0 failed, 0 errored$/m);
    assert.equal(tests.status, 0, tests.stderr);
  });

  test("runs one for each kind of local", () => {
    for (const name of ["aParameter", "aLambdasParameter", "aPatternsVariable", "aLetValue", "aLetFunction"]) {
      assert.match(tests.stdout, new RegExp(`^pass {2}OperatorTests\\.${name}$`, "m"));
    }
  });
});

test("a declaration a local hides is exported under its own name alone", async () => {
  const Operators = await import(pathToFileURL(join(output, "Operators.mjs")));
  assert.equal(Operators.plus(1n, 2n), 3n);
  assert.equal(Operators.new(3n, 1n), 2n);
  assert.deepEqual(Object.keys(Operators).filter((name) => name.includes("$")), []);
});
