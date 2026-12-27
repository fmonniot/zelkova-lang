# SPEC-48 · The chapter does not say that a build without tests accepts a collision with a test-dependency's module

**Sizing:** small, once the question is answered.

**Location:** `docs/spec/packages.md` —
[*Two modules under one name is an error*](../spec/packages.md#two-modules-under-one-name-is-an-error)
and [*`test-dependencies`*](../spec/packages.md#test-dependencies).

**Problem:** the chapter makes a collision an error "when the build is resolved" and applies the
resolution rules to the union of `dependencies` and `test-dependencies`. `zelkova compile` resolves
a test-dependency's manifest and reads none of its sources, so it accepts a package whose module
has the name of one an unwrapped test-dependency exposes. `zelkova test` rejects that package. A
test in `crates/zelkova/tests/pipeline.rs` pins the first.

**Question, for the language owner:** is that the rule? If it is, the chapter says that such a
collision is reported by a build that compiles the tests, as it says of a name `src/` and `tests/`
share. If it is not, `zelkova compile` has to read the sources of every direct test-dependency,
and a package can fail to compile over a test-dependency its program never uses.

**Acceptance:** the chapter answers the question, and the compiler agrees with it.

**Found while:** reviewing `BUG-42`. The behaviour predates it.
