// The JavaScript checks over an instance derived in a module other than its class's, whose
// class's derivation names what the class's module does not expose: a value, an operator, a
// constructor in an expression and in a pattern, a member of a class, and a value with a
// context. `cargo test` checks that each builds (crates/zelkova/tests/pipeline.rs) and does
// not run `node`, so this file loads what the compiler emits:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_derived_private, which derives in another package
// than the classes', and its dependency tests/fixtures/dep_derived_private, which derives
// in another module of the same one. A derived member answers `True` for a value against
// itself and `False` across two constructors.
//
// Mutation-checked by emptying `derivation_values`, `derivation_classes` or the unions
// added to `opaque_declarations` in `canonical::Module::to_interface`: the build fails, and
// every test here with it. Also by clearing the context of each signature in
// `derivation_values`: the build succeeds, and the output does not load.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_derived_private");
const output = join(fixture, "build", "out", "js");

before(() => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
});

const load = (path) => import(pathToFileURL(join(output, `${path}.mjs`)).href);

const classes = [
  ["named", "a value and an operator"],
  ["built", "constructors"],
  ["answered", "a member of a class"],
  ["checked", "a value with a context"],
];

for (const [path, where] of [
  ["dep-derived-private/Near", "another module of the package"],
  ["package-derived-private/Far", "another package"],
]) {
  describe(`a derived instance in ${where}`, () => {
    for (const [member, names] of classes) {
      test(`computes with ${names} the class's module keeps to itself`, async () => {
        const module = await load(path);
        assert.equal(module[`${member}Same`], true);
        assert.equal(module[`${member}Differ`], false);
      });
    }
  });
}

describe("a derivation walked over a record", () => {
  for (const [member, names] of classes) {
    test(`computes with ${names} the class's module keeps to itself`, async () => {
      const module = await load("package-derived-private/Records");
      assert.equal(module[`${member}Record`], true);
    });
  }
});
