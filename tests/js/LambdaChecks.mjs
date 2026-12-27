// The JavaScript check over a lambda (docs/spec/expressions.md#lambdas). `cargo test` pins the
// text one is emitted as (crates/zelkova-js/tests/javascript.rs) and does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_lambdas. `src/Lambdas.zel` writes a lambda in every
// place one may stand, and in self tail-recursive declarations, which the backend turns into
// loops. `src/Walks.zel` is a class whose member answers with a function, derived at a record
// and at a type. `tests/LambdaTests.zel` holds the Zelkova tests, each judged by the value it
// computes, and every one of them has to pass.
//
// Mutation-checked in crates/zelkova-js/src/lib.rs, each turning this file red:
//   - `holds_lambda` answering `false`: the lambda `aContinuationKeepsTheOneItWraps` makes in one
//     iteration calls itself in place of the one before it, and never returns;
//   - the `Fun` arm of `Emitter::expression` without the parentheses round an object literal: the
//     module does not load.
// and in crates/zelkova-compiler/src/canonical/derivation.rs:
//   - the `Lambda` arm of `rewrite` placing the body as the class wrote it:
//     `aDerivationsLambdaIsPlacedWithNamesOfItsOwn` has nothing to run.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_lambdas");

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

  test("runs the tests that read what a loop's lambda kept and a walked record", () => {
    assert.match(tests.stdout, /^pass {2}LambdaTests\.eachIterationsLambdaKeepsItsParameter$/m);
    assert.match(tests.stdout, /^pass {2}LambdaTests\.aWalkedRecordBuildsAFunctionForEachField$/m);
  });
});
