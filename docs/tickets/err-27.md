# ERR-27 · A name collision's labels blame the file that matches its path when the other one does not

**Sizing:** small. One comparator in one function; larger only if "the legitimate claimant"
needs a rule for a collision where neither file matches its path.

**Location:** `crates/zelkova-compiler/src/resolve.rs` — `visible_modules`, whose `local.sort_by`
orders the package's own modules by declared name alone, so two modules answering to one name
keep the order the walk gave them (stable sort); and `Error::labels` on `ModuleNameCollision`,
which labels `first` "is first declared here" and `second` (the primary) "is declared again
here".

**Found while:** reviewing and fixing the `LANG-6` PR (a module's declared name must match its
file's path). Deliberately left unfixed there: the sort is older than that PR and the PR's
Acceptance does not touch the collision's labels.

**Problem:** take a package with `src/Other.zel` and `src/Same.zel`, both declaring
`module Same`. `Same.zel` is the file whose path agrees with its header, so it is the one
legitimate holder of the name; `Other.zel` is the one that has to change. The walk gives
`Other.zel` first, so the `ModuleNameCollision` labels `Other.zel` "`Same` is first declared
here" and `Same.zel`, the correct file, as the primary "`Same` is declared again here". The
caret that reads as the error lands on the file that is right, and `Other.zel` is a mismatch
that the build reports beside it.

**Approach:** the ticket does not pick between these.

1. In `visible_modules`, sort the local modules so a module whose declared name equals its
   path's name (`LocalModule::name == path_name`) is claimed before one that does not, then by
   declared name as now. The matching file becomes `first`, and the mismatched one is the
   primary label. Cheap; leaves a collision where neither matches in walk order.
2. Leave the order and reword the labels so neither reads as a verdict ("also declared here").
   Loses the one place the collision says which file is the rejected one.

**Acceptance:** with `src/Other.zel` and `src/Same.zel` both declaring `module Same`, the
`ModuleNameCollision`'s primary label is on `src/Other.zel`, and a test in
`crates/zelkova/tests/pipeline.rs` beside `two_files_declaring_one_module_name_are_rejected`
asserts it by `labels()`' `primary` flag and file. The test is mutation-checked by restoring
the sort to declared name alone.
