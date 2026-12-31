// The JavaScript checks over an instance of a class whose derivation names what the class's
// module imports and the deriving package cannot: a value, a constructor in an expression
// and in a pattern, an operator, a member of a class and a value with a context from a
// package it does not depend on, and a value and a constructor of a private module.
// `cargo test` checks that the fixture builds (crates/zelkova/tests/pipeline.rs) and does
// not run `node`, so this file loads what the compiler emits:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_derived_import, whose own `Third` and `Hidden`
// hold a `whenEqual` of `False`: a reference emitted against them makes a value unequal to
// itself. A derived member answers `True` for a value against itself and `False` across two
// constructors.
//
// Mutation-checked by publishing an empty `derivation_imports` in
// `canonical::Module::to_interface`: the build fails, and every test here with it.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_derived_import");
const output = join(fixture, "build", "out", "js");

before(() => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
});

const load = (module) =>
  import(pathToFileURL(join(output, "package-derived-import", `${module}.mjs`)).href);

const classes = [
  ["valued", "a value of another package"],
  ["built", "constructors of another package"],
  ["operated", "an operator of another package"],
  ["answered", "a class member of another package"],
  ["checked", "a constrained value of another package"],
  ["kept", "a value of a private module"],
  ["agreed", "constructors of a private module"],
];

for (const [member, names] of classes) {
  describe(`a derivation that names ${names}`, () => {
    test("computes in a derived instance", async () => {
      const module = await load("Main");
      assert.equal(module[`${member}Same`], true);
      assert.equal(module[`${member}Differ`], false);
    });

    test("computes walked over a record", async () => {
      const module = await load("Records");
      assert.equal(module[`${member}Record`], true);
    });
  });
}
