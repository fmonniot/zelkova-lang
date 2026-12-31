// The JavaScript checks over a list crossing to a companion and back
// (crates/zelkova-js/src/lib.rs, "A list"; docs/spec/interop.md#which-types-may-cross-the-boundary):
// a list is a chain of `Cons` in the program and an array on the companion's side, wherever it
// sits in the type a signature names; and over a union with a constructor ending in itself, which
// is walked by a loop. `cargo test` pins the text the conversion emits as
// (crates/zelkova-js/tests/javascript.rs) and does not run `node`
// (docs/decisions/dec-18.md#6--the-generated-code-is-checked-in-two-halves-and-cargo-test-does-not-run-node),
// so this file compiles its fixture itself, with the compiler built from this checkout, and
// loads the output:
//
//   node --test 'tests/js/**/*.mjs'
//
// The fixture is tests/fixtures/package_list_boundary. `Lists` is the facade; its companion
// records what each call was handed in `state.seen` and returns what `state.answer` makes of it.
//
// Mutation-checked. In `Conversions::convert`, answering `None` first (nothing is converted)
// turns every check red, since `App.sumFixed` then aborts as the module loads. In
// `Emitter::facade_declaration`, emitting `a: ($k) => …` with the converted argument made ahead
// of the `Task` turns "each run is handed an array of its own" red. In `Unions::is_list`,
// comparing the union's own name alone turns "a List that is not std/core's" red. In
// `Conversions::holds_list`, answering `true` for every union turns "a type no list is in" red.
// In runtime/js/zelkova.mjs, dropping `$isArrayOf`'s `Object.hasOwn` turns the hole in a
// `List ()` red, and a recursive `$listToArray` or `$arrayToList` the million elements.
// In `Predicates::union_function` and `Conversions::union`, treating no constructor as one that
// `ends_in_itself` turns both checks of a million links red, and in the latter alone, the one
// that holds a list. Dropping the tests of the other arguments of such a constructor turns "a
// bad value at the far end of a long chain" red, and storing each link's `$built` in `$v0`
// rather than a new object turns "neither side's chain is written to" red. Dropping
// `$v0 === $saved` from the looping predicate, or never moving `$saved` past the first link,
// turns "a chain that comes back to itself" red, by the time limit it runs under; comparing
// the links' `$` in place of the links turns "equal links and shared parts" red. In
// `ends_in_itself`, accepting any variables in any order turns "a last argument with the
// variables exchanged" red.

import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { dirname, join } from "node:path";
import { before, beforeEach, describe, test } from "node:test";
import { fileURLToPath, pathToFileURL } from "node:url";
import { runInNewContext } from "node:vm";

const repository = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const fixture = join(repository, "tests", "fixtures", "package_list_boundary");
const output = join(fixture, "build", "out", "js");

let Lists;
let App;
let state;
let $runTask;

before(async () => {
  execFileSync("cargo", ["run", "--quiet", "--", "compile", fixture], {
    cwd: repository,
    stdio: ["ignore", "ignore", "inherit"],
  });
  const load = (...path) => import(pathToFileURL(join(output, ...path)));
  ({ $runTask } = await load("zelkova.mjs"));
  Lists = await load("package-list-boundary", "Lists.mjs");
  ({ state } = await load("package-list-boundary", "Lists.companion.mjs"));
  App = await load("package-list-boundary", "App.mjs");
});

beforeEach(() => {
  state.seen = undefined;
  state.answer = (value) => value;
});

// A list as the program holds it.
const list = (...elements) =>
  elements.reduceRight((rest, first) => ({ $: "Cons", a: first, b: rest }), { $: "Nil" });

const union = (name, ...values) =>
  Object.fromEntries([["$", name], ...values.map((value, index) => ["abc"[index], value])]);

describe("a list crosses as an array, and comes back a list", () => {
  // Each export hands its argument back, so what the program is given equals what it passed.
  const cases = {
    ints: [list(1n, 2n, 3n), [1n, 2n, 3n]],
    units: [list(undefined, undefined), [undefined, undefined]],
    nested: [list(list(1n), list(), list(2n, 3n)), [[1n], [], [2n, 3n]]],
    pairs: [list([1n, 2n], [3n, 4n]), [[1n, 2n], [3n, 4n]]],
    inTuple: [[7n, list(1n, 2n)], [7n, [1n, 2n]]],
    inRecord: [{ name: 7n, items: list(1n) }, { name: 7n, items: [1n] }],
    inMaybe: [union("Just", list(1n)), union("Just", [1n])],
    inResult: [union("Ok", list(1n)), union("Ok", [1n])],
    bag: [union("Bag", 7n, list(1n)), union("Bag", 7n, [1n])],
    spine: [
      union("Spine", list(1n), union("Spine", list(), union("End"))),
      union("Spine", [1n], union("Spine", [], union("End"))),
    ],
    tree: [
      union("Tree", 1n, list(union("Tree", 2n, list()), union("Tree", 3n, list(union("Tree", 4n, list()))))),
      union("Tree", 1n, [union("Tree", 2n, []), union("Tree", 3n, [union("Tree", 4n, [])])]),
    ],
    inPair: [union("Pair", 7n, { items: list(1n) }), union("Pair", 7n, { items: [1n] })],
    mixed: [
      union("Mixed", union("Pair", 1n, 2n), list(3n)),
      union("Mixed", union("Pair", 1n, 2n), [3n]),
    ],
    nest: [
      union("Deeper", union("Deeper", union("Flat", list(list(1n), list())))),
      union("Deeper", union("Deeper", union("Flat", [[1n], []]))),
    ],
  };

  for (const [name, [value, crossed]] of Object.entries(cases)) {
    test(name, () => {
      const result = Lists[name](value);
      assert.deepEqual(state.seen, crossed);
      assert.deepEqual(result, value);
    });
  }

  test("the empty list", () => {
    assert.deepEqual(Lists.ints(list()), list());
    assert.deepEqual(state.seen, []);
    assert.deepEqual(Lists.nested(list()), list());
  });

  test("a constructor holding no list", () => {
    for (const [name, value] of [
      ["inMaybe", union("Nothing")],
      ["bag", union("Empty")],
      ["inResult", union("Err", [1n, 2n])],
    ]) {
      assert.equal(Lists[name](value), value, name);
      assert.equal(state.seen, value, name);
    }
  });

  test("a second parameter, a () result and a constant", () => {
    assert.equal(Lists.count(10n, list(1n, 2n)), 12n);
    assert.equal(Lists.consume(list(1n)), undefined);
    assert.deepEqual(state.seen, [1n]);
    assert.deepEqual(Lists.fixed, list(1n, 2n, 3n));
  });

  test("through a Zelkova caller, which reads what comes back", () => {
    assert.equal(App.sumDoubled(1n), 12n);
    assert.equal(App.sumFixed, 6n);
  });
});

describe("an effectful facade", () => {
  test("yields Ok of a list, now or after an await", async () => {
    for (const name of ["soon", "later"]) {
      assert.deepEqual(await $runTask(Lists[name](list(1n, 2n))), union("Ok", list(1n, 2n)));
      assert.deepEqual(state.seen, [1n, 2n]);
      assert.deepEqual(await $runTask(Lists[name](list())), union("Ok", list()));
    }
    assert.deepEqual(await $runTask(Lists.waiting), union("Ok", { items: list(4n, 5n) }));
  });

  test("yields Err (Malformed _) for a value that is no list of the type", async () => {
    assert.deepEqual(
      await $runTask(Lists.badly(1n)),
      union(
        "Err",
        union(
          "Malformed",
          "`Lists.badly`'s companion returned a value its declared type does not admit",
        ),
      ),
    );
  });

  test("each run is handed an array of its own", async () => {
    state.answer = (items) => {
      const answer = [...items];
      items.push(9n);
      return answer;
    };
    assert.deepEqual(await $runTask(App.run), union("Ok", list(1n, 2n)));
    assert.deepEqual(await $runTask(App.run), union("Ok", list(1n, 2n)));
  });
});

describe("a malformed result aborts naming the export", () => {
  const types = {
    ints: "List Int",
    units: "List ()",
    nested: "List (List Int)",
    inTuple: "( Int, List Int )",
    inRecord: "{ items : List Int, name : Int }",
    inMaybe: "Maybe (List Int)",
    bag: "Bag",
    tree: "Tree",
  };
  const cases = [
    ["ints", "a bigint", 1n],
    ["ints", "undefined", undefined],
    ["ints", "a chain of Cons", list(1n)],
    ["ints", "an object like an array", { 0: 1n, length: 1 }],
    ["ints", "a typed array", new BigInt64Array(1)],
    ["ints", "a bad element after good ones", [1n, 2n, 3]],
    ["ints", "a nested array", [[1n]]],
    ["ints", "a sparse array", [1n, , 3n]],
    ["units", "a sparse array", new Array(2)],
    ["nested", "a flat array", [1n]],
    ["nested", "a bad element of an inner list", [[1n], ["two"]]],
    ["nested", "an array nested too deep", [[[1n]]]],
    ["inTuple", "a tuple whose list is not one", [1n, 2n]],
    ["inTuple", "the list without the tuple", [1n]],
    ["inRecord", "a record whose list is not one", { name: 1n, items: list() }],
    ["inMaybe", "a constructor whose list is not one", union("Just", 1n)],
    ["bag", "a constructor whose list holds a bad element", union("Bag", 1n, [1])],
    ["tree", "a bad subtree", union("Tree", 1n, [union("Tree", 2n, [union("Leaf")])])],
  ];

  for (const [name, what, answer] of cases) {
    test(`${name}: ${what}`, () => {
      state.answer = () => answer;
      const argument = { inTuple: [1n, list()], inRecord: { name: 1n, items: list() } }[name];
      const shape = { inMaybe: union("Nothing"), bag: union("Empty"), tree: union("Tree", 1n, list()) };
      assert.throws(() => Lists[name](argument ?? shape[name] ?? list()), {
        message: `\`Lists.${name}\`'s companion returned a value its declared type, \`${types[name]}\`, does not admit`,
      });
    });
  }
});

describe("neither side can change the other's list", () => {
  test("a companion writes to the array it is handed", () => {
    const passed = list(list(1n, 2n), list(3n));
    state.answer = (items) => {
      items[0].length = 0;
      items.reverse();
      items.push([]);
      return [];
    };
    Lists.nested(passed);
    assert.deepEqual(passed, list(list(1n, 2n), list(3n)));
  });

  test("a companion writes to the array it returned, and to what held it", () => {
    const inner = [1n, 2n];
    const answer = [[3n], inner];
    state.answer = () => answer;
    const returned = Lists.nested(list());
    inner.push(9n);
    answer.length = 0;
    assert.deepEqual(returned, list(list(3n), list(1n, 2n)));

    const bag = union("Bag", 7n, [1n]);
    state.answer = () => bag;
    const kept = Lists.bag(union("Empty"));
    assert.deepEqual(bag, union("Bag", 7n, [1n]), "the companion's value is not converted in place");
    bag.b.push(2n);
    assert.deepEqual(kept, union("Bag", 7n, list(1n)));
  });
});

describe("a type no list is in", () => {
  test("crosses as the same value, both ways", () => {
    for (const [name, value] of [
      ["plainPair", union("Pair", 1n, 2n)],
      ["tag", union("Tag", 1n)],
    ]) {
      assert.equal(Lists[name](value), value, name);
      assert.equal(state.seen, value, name);
    }
  });

  test("and so does a part of a value no list is in", () => {
    const pair = union("Pair", 1n, 2n);
    const returned = Lists.mixed(union("Mixed", pair, list()));
    assert.equal(state.seen.a, pair);
    assert.equal(returned.a, pair);

    const tuple = [1n, 2n];
    assert.equal(Lists.pairs(list(tuple)).a, tuple);
    assert.equal(state.seen[0], tuple);
  });
});

describe("a List that is not std/core's", () => {
  test("crosses as the union it is", () => {
    const own = list(1n, 2n);
    assert.equal(Lists.own(own), own);
    assert.equal(state.seen, own);
    state.answer = () => [1n, 2n];
    assert.throws(() => Lists.own(own), /`Lists\.own`'s companion returned a value/);
  });
});

describe("a union that ends in itself", () => {
  const strands = [
    union("Stop"),
    union("Bead", list(1n), union("Stop")),
    union("Knot", 2n, union("Bead", list(), union("Loop", union("Stop")))),
    union("Loop", union("Loop", union("Knot", 3n, union("Stop")))),
    union("Twist", union("Bead", list(1n), union("Stop")), list(2n)),
    union("Bead", list(1n), union("Twist", union("Knot", 4n, union("Stop")), list(3n, 4n))),
  ];
  const crossed = [
    union("Stop"),
    union("Bead", [1n], union("Stop")),
    union("Knot", 2n, union("Bead", [], union("Loop", union("Stop")))),
    union("Loop", union("Loop", union("Knot", 3n, union("Stop")))),
    union("Twist", union("Bead", [1n], union("Stop")), [2n]),
    union("Bead", [1n], union("Twist", union("Knot", 4n, union("Stop")), [3n, 4n])),
  ];

  test("each of its constructors crosses both ways", () => {
    strands.forEach((value, index) => {
      const result = Lists.strand(value);
      assert.deepEqual(state.seen, crossed[index]);
      assert.deepEqual(result, value);
    });
  });

  test("a bad value at the far end of a long chain", () => {
    let answer = union("Link", 1n, union("Link", 2, union("Nought")));
    for (let index = 0; index < 100_000; index += 1) answer = union("Link", 1n, answer);
    state.answer = () => answer;
    assert.throws(() => Lists.chain(union("Nought")), {
      message: "`Lists.chain`'s companion returned a value its declared type, `Chain`, does not admit",
    });

    for (const bad of [union("Snip"), union("Knot", 2, union("Stop")), union("Loop", 1n), null]) {
      state.answer = () => union("Bead", [1n], union("Knot", 1n, bad));
      assert.throws(() => Lists.strand(union("Stop")), /`Lists\.strand`'s companion returned a value/);
    }
  });

  // A loop that never ends is synchronous, so no test timeout would stop it: `vm` does.
  const bounded = (call) => runInNewContext("call()", { call }, { timeout: 10_000 });

  test("a chain that comes back to itself is refused", () => {
    const cycles = [
      // Links before the cycle, and links in it.
      [0, 1],
      [0, 2],
      [5, 3],
      [1000, 1],
      [3, 1000],
    ];
    for (const [before, around] of cycles) {
      const links = Array.from({ length: before + around }, () => ({ $: "Link", a: 1n }));
      links.forEach((link, index) => {
        link.b = links[index + 1] ?? links[before];
      });
      state.answer = () => links[0];
      assert.throws(
        () => bounded(() => Lists.chain(union("Nought"))),
        {
          message: "`Lists.chain`'s companion returned a value its declared type, `Chain`, does not admit",
        },
        `${before} links, then ${around} in a cycle`,
      );
    }

    const loop = { $: "Loop" };
    loop.a = union("Knot", 1n, union("Bead", [1n], loop));
    state.answer = () => loop;
    assert.throws(
      () => bounded(() => Lists.strand(union("Stop"))),
      /`Lists\.strand`'s companion returned a value/,
    );
  });

  test("equal links and shared parts are not a cycle", () => {
    // Every link is equal to the next but for its length, and all hold one head.
    const head = [1n];
    let answer = union("Stop");
    for (let index = 0; index < 100; index += 1) answer = union("Bead", head, answer);
    state.answer = () => answer;
    const returned = bounded(() => Lists.strand(union("Stop")));
    let links = 0;
    for (let link = returned; link.$ === "Bead"; link = link.b) links += 1;
    assert.equal(links, 100);

    // One tail, reached from a chain and from the argument `Twist` walks apart from it.
    const tail = union("Loop", union("Loop", union("Stop")));
    state.answer = () => union("Loop", union("Twist", tail, [1n]));
    assert.deepEqual(
      bounded(() => Lists.strand(union("Stop"))),
      union("Loop", union("Twist", tail, list(1n))),
    );
  });

  test("a last argument with the variables exchanged", () => {
    // `Perm Int (List Int)`: each `PSwap` exchanges what the links after it hold.
    const passed = union(
      "PSwap",
      list(1n),
      union("PSame", list(2n), union("PSwap", 3n, union("PSame", 4n, union("PEnd")))),
    );
    const crossed = union(
      "PSwap",
      [1n],
      union("PSame", [2n], union("PSwap", 3n, union("PSame", 4n, union("PEnd")))),
    );
    assert.deepEqual(Lists.perm(passed), passed);
    assert.deepEqual(state.seen, crossed);

    state.answer = () => union("PSwap", [1n], union("PSame", 2n, union("PEnd")));
    assert.throws(() => Lists.perm(union("PEnd")), /`Lists\.perm`'s companion returned a value/);
  });

  test("neither side's chain is written to", () => {
    const passed = union("Bead", list(1n), union("Bead", list(2n), union("Stop")));
    const answer = union("Bead", [3n], union("Bead", [4n], union("Stop")));
    state.answer = () => answer;
    const returned = Lists.strand(passed);
    assert.deepEqual(passed, union("Bead", list(1n), union("Bead", list(2n), union("Stop"))));
    assert.deepEqual(answer, union("Bead", [3n], union("Bead", [4n], union("Stop"))));
    assert.deepEqual(returned, union("Bead", list(3n), union("Bead", list(4n), union("Stop"))));
  });
});

describe("a chain of a million links", () => {
  const length = 1_000_000;
  const chain = (name, end, first) => {
    let value = union(end);
    for (let index = length - 1; index >= 0; index -= 1) {
      value = { $: name, a: first(index), b: value };
    }
    return value;
  };
  // Walked by hand: `assert.deepEqual` recurses once per link.
  const check = (value, name, end, holds) => {
    let index = 0;
    for (; value.$ === name; value = value.b) {
      if (!holds(value.a, index)) assert.fail(`link ${index} holds ${value.a}`);
      index += 1;
    }
    assert.equal(value.$, end);
    assert.equal(index, length);
  };

  test("holding no list crosses to the companion and back", () => {
    const passed = chain("Link", "Nought", BigInt);
    const returned = Lists.chain(passed);
    assert.equal(state.seen, passed);
    assert.equal(returned, passed);
    check(returned, "Link", "Nought", (a, index) => a === BigInt(index));
  });

  test("holding a list crosses to the companion and back", () => {
    const passed = chain("Spine", "End", (index) => list(BigInt(index)));
    const returned = Lists.spine(passed);
    check(state.seen, "Spine", "End", (a, index) => a.length === 1 && a[0] === BigInt(index));
    check(returned, "Spine", "End", (a, index) => a.$ === "Cons" && a.a === BigInt(index));
    check(passed, "Spine", "End", (a, index) => a.$ === "Cons" && a.a === BigInt(index));
  });
});

describe("a list of a million elements", () => {
  const length = 1_000_000;

  test("crosses both ways", () => {
    let passed = { $: "Nil" };
    for (let index = length - 1; index >= 0; index -= 1) {
      passed = { $: "Cons", a: BigInt(index), b: passed };
    }

    let rest = Lists.ints(passed);
    assert.equal(state.seen.length, length);
    assert.equal(state.seen[length - 1], BigInt(length - 1));

    let index = 0;
    for (; rest.$ === "Cons"; rest = rest.b) {
      if (rest.a !== BigInt(index)) assert.fail(`element ${index} is ${rest.a}`);
      index += 1;
    }
    assert.equal(index, length);
  });

  test("of lists crosses both ways", () => {
    state.answer = () => Array.from({ length }, () => [1n]);
    let rest = Lists.nested(list());
    let index = 0;
    for (; rest.$ === "Cons"; rest = rest.b) index += 1;
    assert.equal(index, length);
  });
});
