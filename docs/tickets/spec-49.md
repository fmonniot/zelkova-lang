# SPEC-49 · The declarations that need an annotation are listed case by case, and no chapter gives one rule for them

**Sizing:** small if today's cases are kept and stated as one rule; medium or more if a type may
cross a module boundary without being written, which changes what an interface is built from.

**Location:** [`docs/spec/types.md`](../spec/types.md#an-exposed-declaration-must-be-annotated),
[`docs/spec/modules.md`](../spec/modules.md#an-exposed-operators-function-must-be-annotated),
[`docs/spec/declarations.md`](../spec/declarations.md#the-function-is-declared-in-the-same-module)
and [`docs/spec/type-classes.md`](../spec/type-classes.md#what-a-derivation-may-name);
[`DEC-33` decision 2](../decisions/dec-33.md#2--a-value-it-names-is-annotated-when-the-class-is-exposed);
`crates/zelkova-compiler/src/canonical/mod.rs` — `do_exports`, `do_infixes`,
`Module::to_interface`, `Error::ExportedValueNotAnnotated`, `Error::InfixFunctionNotAnnotated`.

**Problem:** three cases ask a declaration for an annotation, and each was settled on its own:

| The declaration | Must be annotated | Stated in |
|---|---|---|
| is exposed | always | *Types* |
| is the function behind an operator | always, the operator exposed or not | *Declarations*, *Modules* |
| is named by a class's derivation | when the class is exposed | *Type classes* |

A class member is an exception to the second and third: it needs no annotation of its own,
because its signature belongs to its class.

*Types* explains the first by the module boundary: an exposed type is a promise to another
module. The third follows from the same reason, since an importer that derives the class needs
the type. The second does not when the operator is kept to the module; *Declarations* gives it
another reason, that the operator's two arguments are read from the annotation.

So a reader has no one rule to predict the next case from, and each new way for a declaration to
be used outside its module needs its own sentence and its own error. A helper no other module can
name has to be annotated because of what a class elsewhere in the file does with it, which is the
case that raised the question.

**Approach:** the ticket does not pick; the language owner does.

1. List every case, these three and any a chapter has gained since, with the reason each needs a
   written type.
2. Decide the rule:
   - **Keep the cases, under one rule**: a declaration whose type another module needs must be
     annotated. Then decide whether the function behind an unexposed operator stays an exception
     or stops needing an annotation. Cost: a private helper can need one for a use that is not
     beside it.
   - **Ask only of what the `exposing` list names**, and publish the inferred type of anything
     else another module needs. Cost: a type crosses the boundary that nobody wrote, so editing a
     private body can change what an importer is checked against. An interface is built from
     canonicalization alone today, before any type is inferred, and
     [`DEC-23`](../decisions/dec-23.md) relies on that for a module that fails type checking.
   - **Ask of every top-level declaration.** One sentence and one error. Cost: every private
     helper is annotated, which *Types* says today it need not be.
3. State the rule in *Types*, and have the other three chapters link to it.

[`SPEC-47`](spec-47.md) is the neighbouring question, what type an unannotated declaration gets.
The third option would leave it nothing to answer for a top-level declaration, so settle this one
first or both together.

**Acceptance:** *Types* states one rule that decides every case in the table, the other chapters
link to it without restating it, a decision entry records what it was chosen over and supersedes
`DEC-33` decision 2 if the answer moved, and `cargo test --test spec` is green. A case the
compiler does not follow yet has a `LANG-` ticket and a **Known gap:** paragraph.

**Found while:** settling `BUG-58`, which added the third case. The language owner kept that rule
and asked for the cases to be looked at together later.
