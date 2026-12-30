// The JavaScript checks over an instance derived in a module other than its class's, whose
// class's derivation names a declaration of the class's module. `cargo test` pins the kind
// of that reference (crates/zelkova-compiler/tests/ir.rs) and does not run `node`, so this
// file loads what the compiler emits:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_derived_elsewhere. Every derivation in it comes to 11.
//
// Mutation-checked by making the typer's `VarTopLevel` arm
// (crates/zelkova-compiler/src/typer/mod.rs, `canonical_expr_to_term`) answer a `TopLevel`
// reference whatever the name: `Use` and `UseOps` throw a `ReferenceError` as they load, and
// `Shadow` and `ShadowOps` compute 5001.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_derived_elsewhere");
const output = join(fixture, "build", "out", "js", "package-derived-elsewhere");

before(() => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
});

// Imported by each test, so that a module that throws as it loads fails its own test alone.
const load = (name) => import(pathToFileURL(join(output, `${name}.mjs`)).href);

describe("a derivation written with a function of the class's module", () => {
  test("calls it from a module that declares nothing of that name", async () => {
    assert.equal((await load("Use")).a3, 11n);
  });

  test("calls it from a module that declares one of that name", async () => {
    assert.equal((await load("Shadow")).a3, 11n);
  });
});

describe("a derivation written with an operator of the class's module", () => {
  test("calls it from a module that declares nothing of its function's name", async () => {
    assert.equal((await load("UseOps")).a3, 11n);
  });

  test("calls it from a module that declares a function of its function's name", async () => {
    assert.equal((await load("ShadowOps")).a3, 11n);
  });
});
