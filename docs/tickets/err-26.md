# ERR-26 · A qualified type whose module is not imported is reported as a missing type

**Sizing:** small. It reuses `unimported_prefix` and `Error::ModuleNotImported` as `ERR-14` did
for values and constructors; larger if the type-name miss needs a `PrefixMiss`-aware suggestion
of its own (see Approach).

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — the `None` arm of
`Type::from_parser_type`'s `TypeKind::Unqualified` match, which raises `Error::TypeNotFound`;
`crates/zelkova-compiler/src/canonical/classes.rs` — `instance_head_type`, which raises the same
variant for an instance head; `crates/zelkova-compiler/src/canonical/environment.rs` —
`unimported_prefix`, `PrefixMiss`, `Environment::has_import_prefix`; `suggest_name`.

**Problem:** `ERR-14` split the miss on a qualified *value* or *constructor* name into two: a
prefix that no import qualifies is `Error::ModuleNotImported` ("the module `Widget` is not
imported"), a prefix that is live and lacks the member is `VariableNotFound` or
`VariantNotFound`. A qualified *type* name never goes through `unimported_prefix`. The type
environment is one flat map keyed by the spelling as written, so `Widget.Size` with `Widget`
not imported is the same lookup miss as `Widget.Sizee` with `Widget` imported, and both raise
`Error::TypeNotFound`:

```zel
module App exposing (f)

f : Widget.Size -> Int
f x =
  1
```

with `Widget` a module of the package that `App` does not import:

```
error: [App] cannot find a type named `Widget.Size`
3 │ f : Widget.Size -> Int
  │     ^^^^^^^^^^^ no type of this name is in scope
```

The caret is right, but the message says nothing of the actual problem (the missing `import
Widget`), which the same module writing `Widget.size` as a value would be told.
`ERR-15`'s suggestion does not help here: `suggest_name` keeps a qualified target to
candidates written with the same prefix, and with no import for `Widget` there are none, so the
suggestion is `None`. Whether `docs/spec/modules.md` says anything of a qualified type is for the fix to check.

**Approach:** at both raise sites (`Type::from_parser_type` and `instance_head_type`), ask
`unimported_prefix(name, env)` first, as `Pattern::from_parser`'s `Constructor` arm does, and
raise `ModuleNotImported(prefix, span, miss)` when it answers `Some`, `TypeNotFound` otherwise.
Things the ticket does not settle:

1. `from_parser_type` returns one `Error`, not the `unresolved` accumulator the pattern path
   uses; the swap is a type-level change, not a new variable.
2. `Error::ModuleNotImported`'s `message()` and `labels()` arms name the module and not a kind of
   name ("no module named `Widget` is imported"), so they read for a type as they do for a value;
   its `notes()` arms should be read to confirm the same before reuse.
3. `OwnModule` (`Test.Widget` written inside `Test`) and `ImportedAs` (`Widget.Size` under
   `import Widget as W`) apply to types equally and need the same tests.

**Acceptance:** `crates/zelkova-compiler/tests/canonical.rs` has a test per `PrefixMiss`
variant on a type annotation, asserting `Error::ModuleNotImported` and its label, and one for an
instance head; each goes red with the `unimported_prefix` call removed from its raise site. The
live-prefix case (`W.Sizee` under `import Widget as W`) still raises `TypeNotFound` with the
`ERR-15` suggestion. `cargo test --workspace` is green and `cargo run -- compile std/core`
prints `parsed 10 modules` and exits 0.

**Related:** found while working `ERR-15` (the `TypeNotFound` suggestion), whose scope was the
suggestion and not the variant raised; `ERR-14` is the value and constructor counterpart.
