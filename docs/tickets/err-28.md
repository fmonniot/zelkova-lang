# ERR-28 · A module-name mismatch's "declare `module X`" note suggests a name no module can have

**Sizing:** small. One condition on one note; larger only if the ticket picks the second
approach, which adds an error.

**Location:** `crates/zelkova-compiler/src/resolve.rs` — `Error::ModuleNameMismatch`, whose
`notes` offers "to keep the file where it is, declare `module {expected}`" for every mismatch,
and whose `message` says "its path names the module `{expected}`"; `expected` comes from
`LocalModule::path_name`, which is `SourceFile::module_name` in
`crates/zelkova-compiler/src/source/files.rs` — the relative path with `.zel` dropped and each
directory separator replaced by a `.`, with no check that the result is a module name.

**Found while:** reviewing and fixing the `LANG-6` PR (a module's declared name must match its
file's path). Deliberately left unfixed there: the PR's Acceptance is that the mismatch is
reported and names both names, and a path that is not a legal file at all is a different
question from a legal one that disagrees with its header.

**Problem:** [*Packages and source layout*](../spec/packages.md) says that every directory
under a root is a segment of a module name and must be spelled like one, so `src/js/Basics.zel`
"is not a legal file, because `js.Basics` is not a legal module name". The mismatch error does
not know that. Reproduced with a package whose `src/js/Basics.zel` declares `module Basics2`:

```
error: `src/js/Basics.zel` of package `package-module-name-path-mismatch` declares `module Basics2`, but its path names the module `js.Basics`
  = to keep the file where it is, declare `module js.Basics`
  = to keep the name, move the file to `src/Basics2.zel`
```

The first note tells the author to write a header that does not parse: `module js.Basics`
begins with a lowercase segment. Only the second note leads anywhere, and the headline says the
path "names" a module it cannot. Any path that is not a legal module path — a lowercase
directory, as here, or a file name that is not an uppercase-initial identifier — gets the same
note.

**Approach:** the ticket does not pick between these.

1. Leave the "declare `module X`" note off when `expected` is not a legal module name, the way
   the "move the file" note is already left off when it is taken (`move_is_taken`). The
   headline can stay. Needs a predicate for "is a legal module name"; find the one the grammar
   or tokenizer already applies to a module header before writing a second, and say so if none
   is reusable.
2. Report a path that is not a legal module path as its own error — the file is "not a legal
   file" in the chapter's words — instead of as a mismatch whose first fix cannot work. That is
   a new `Error` variant with its own message and label, and a decision about whether a file
   whose header *does* agree with its illegal path (`module js.Basics`, which does not parse
   anyway) is reached at all.

**Acceptance:** a `crates/zelkova/tests/pipeline.rs` test over a fixture whose
`src/js/Basics.zel` declares `module Basics`, beside
`a_declared_name_that_is_not_the_files_path_is_rejected`, asserting by the error's `notes()` that no note offers
``declare `module js.Basics` ``. The test is mutation-checked by
restoring the unconditional note. A legal mismatch such as `src/Sub/Thing.zel` declaring
`module Elsewhere` still gets both notes.
