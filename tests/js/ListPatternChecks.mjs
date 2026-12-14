// The JavaScript check over the bracket pattern and the cons pattern
// (docs/spec/patterns.md#list-patterns). `cargo test` pins the text a `case` over a list is
// emitted as (crates/zelkova-js/tests/javascript.rs) and does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_list_patterns. `src/Lists.zel` recurses over lists with
// `[]`, `[_, _]` and `first :: rest`; `tests/ListTests.zel` holds the Zelkova tests, each judged
// by the value it computes, and every one of them has to pass. A list does not cross into
// JavaScript as an array (`GEN-29`), so the values are built and read in Zelkova.
//
// Mutation-checked in `list_pattern` and `cons_pattern` (crates/zelkova-compiler/src/canonical/mod.rs),
// each turning this file red: building a bracket pattern's chain without reversing its elements
// (`pairReadsItsElementsInOrder` is the one to fail), and
// building a cons pattern's arguments as `rest` then `first` (the fixture no longer type checks, so
// the `before` hook's output has no passing test).

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_list_patterns");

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

  test("runs the tests that read a bracket pattern and a cons pattern", () => {
    assert.match(tests.stdout, /^pass {2}ListTests\.shapeOfTwoElements$/m);
    assert.match(tests.stdout, /^pass {2}ListTests\.sumAddsTheFirstElementToTheSumOfTheRest$/m);
  });
});
