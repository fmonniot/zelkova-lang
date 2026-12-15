// The JavaScript check over a declaration written as several clauses
// (docs/spec/declarations.md#clauses). `cargo test` pins what canonicalization makes of the
// clauses (crates/zelkova-compiler/tests/canonical.rs) and does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_clause_declarations. `src/Clauses.zel` declares
// functions of one to five parameters as several clauses, and `tests/ClauseTests.zel` holds the
// Zelkova tests, each judged by the value it computes; every one of them has to pass. Five
// parameters is more than a tuple holds, which is what the last test is for.
//
// Mutation-checked in `clauses_body` (crates/zelkova-compiler/src/canonical/mod.rs), each turning
// this file red: building the branches in reverse order (`invertTurnsOnOff` and every other test
// whose first matching clause is not also its last fail), and making `pack` drop its recursion
// (the compiler refuses the five-parameter `fifth`, so the `before` hook's output has no
// passing test).

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_clause_declarations");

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

  test("runs the tests that read the clauses in the order written and five parameters", () => {
    assert.match(tests.stdout, /^pass {2}ClauseTests\.aWildcardClauseShadowsTheOnesAfterIt$/m);
    assert.match(tests.stdout, /^pass {2}ClauseTests\.fifthFallsThroughToTheLastClause$/m);
  });
});
