// The JavaScript check over a `case` whose branches make several tests each, which all fall back
// to one tree (crates/zelkova-compiler/src/ir/decision.rs, *A fallback is written once*).
// `cargo test` pins the text one is emitted as (crates/zelkova-js/tests/javascript.rs) and does not
// run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file runs `zelkova test` on its fixture itself, with the compiler built from this
// checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_shared_fallbacks, whose tests are each judged by the value
// they compute.
//
// Mutation-checked in crates/zelkova-js/src/lib.rs, each turning this file red:
//   - `Emitter::decision` writing a `Shared`'s fallback ahead of its branch: a parameter pattern
//     aborts, and nothing runs;
//   - the same function leaving the fallback out: `first` answers `undefined`, which no `Int`
//     comparison takes.

import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { dirname, join } from "node:path";
import { test } from "node:test";
import { fileURLToPath } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_shared_fallbacks");

test("zelkova test over the fixture passes every test, and runs at least one", () => {
  const tests = spawnSync("cargo", ["run", "--quiet", "--", "test", fixture], {
    cwd: repository,
    encoding: "utf8",
  });
  assert.match(tests.stdout, /^([1-9]\d*) tests: \1 passed, 0 failed, 0 errored$/m);
  assert.equal(tests.status, 0, tests.stderr);
});
