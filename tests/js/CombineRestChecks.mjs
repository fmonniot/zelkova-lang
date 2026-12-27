// The JavaScript check over a derivation whose `combine` names its second parameter more than once
// (docs/spec/type-classes.md#the-bindings-are-inlined-not-called): the rest of the walk is written
// once, and is evaluated where the body reaches it and as often. `cargo test` pins how much code
// that makes (crates/zelkova-compiler/tests/ir.rs, crates/zelkova-js/tests/javascript.rs) and does
// not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file compiles its fixture itself, with the compiler built from this checkout:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_combine_rest; its manifest says what each module is for.
//
// Mutation-checked, each turning the test named red:
//   - `Generated::fold` (crates/zelkova-compiler/src/canonical/derivation.rs) binding each rest's
//     value ahead of the walk, with a `case`, where it binds a function: "only the parts up to the
//     one that decides, for a constructor of ten arguments", "as often as a path reaches it", and
//     the three under "in constant stack";
//   - `Walker::fold` (crates/zelkova-compiler/src/ir/walk.rs) doing the same: "only the parts up to
//     the one that decides, for a record", and "as often as a path reaches it";
//   - `Walk::term` (crates/zelkova-compiler/src/ir/tail.rs) never taking a function a `let` binds as
//     a target: the three under "in constant stack", out of stack;
//   - `Emitter::jumping_let` (crates/zelkova-js/src/lib.rs) never declaring the function: "where one
//     mention ends the walk and one is an operand", with a `ReferenceError`.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_combine_rest");
const output = join(fixture, "build", "out", "js", "package-combine-rest");

let Walks;
let marksOf;

before(async () => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
  ({ marksOf } = await import(pathToFileURL(join(output, "Trace.companion.mjs"))));
  Walks = await import(pathToFileURL(join(output, "Walks.mjs")));
});

describe("the rest of the walk is evaluated", () => {
  test("only the parts up to the one that decides, for a constructor of ten arguments", () => {
    let answer;
    // The third is greater, and `combine` answers it without the rest.
    assert.deepEqual(marksOf(() => (answer = Walks.rankTens(4n, 5n))), [1n, 2n, 4n]);
    assert.equal(answer.$, "GT");
    // The third is less, which goes on, and the sixth is greater.
    assert.deepEqual(marksOf(() => (answer = Walks.rankTens(2n, 5n))), [1n, 2n, 2n, 4n, 5n, 6n]);
    assert.equal(answer.$, "GT");
    // Nothing decides.
    assert.equal(marksOf(() => (answer = Walks.rankTens(3n, 6n))).length, 10);
    assert.equal(answer.$, "EQ");
  });

  test("only the parts up to the one that decides, for a record", () => {
    let answer;
    assert.deepEqual(marksOf(() => (answer = Walks.rankRecords(4n, 4n))), [1n, 2n, 4n]);
    assert.equal(answer.$, "GT");
    assert.deepEqual(marksOf(() => (answer = Walks.rankRecords(2n, 4n))), [1n, 2n, 2n, 4n, 5n]);
    assert.equal(answer.$, "GT");
  });

  test("as often as a path reaches it", () => {
    let answer;
    const often = (marks) => [1n, 2n, 3n].map((mark) => marks.filter((m) => m === mark).length);
    // `x + y + y`, over the constructor's own answer, 1, 2 and 3.
    assert.deepEqual(often(marksOf(() => (answer = Walks.weighThree(1n)))), [2, 4, 8]);
    assert.equal(answer, 34n);
    // Over 1, 2 and 3.
    assert.deepEqual(often(marksOf(() => (answer = Walks.weighRecord(1n)))), [1, 2, 4]);
    assert.equal(answer, 17n);
  });
});

describe("a type that recurses through its last argument is walked in constant stack", () => {
  test("where each mention ends the walk", () => {
    assert.equal(Walks.checkedLinks(1_000_000n), true);
  });

  test("in the copy of an instance with a context", () => {
    assert.equal(Walks.checkedChain(1_000_000n), true);
  });

  test("where one mention ends the walk and one is an operand", () => {
    assert.equal(Walks.countedLinks(0n, 1_000_000n), 0n);
    assert.equal(Walks.countedLinks(1n, 10n), 10n);
  });
});

test("an answer that is a function is handed what each mention applies the rest to", () => {
  const answers = [
    [0n, 0n, 0n],
    [0n, 0n, 1n],
    [1n, 0n, 0n],
    [1n, 1n, 0n],
  ].map(([a, b, c]) => Walks.settledThree(a, b, c));
  assert.deepEqual(answers, [true, false, true, false]);
});
