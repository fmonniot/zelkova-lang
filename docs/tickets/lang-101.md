# LANG-101 · A `let` binding's annotation may stand apart from its binding

**Sizing:** small-to-medium (the check is `annotation_misplaced`'s, but a `let` has no record of
where its annotation stands, so the parser has to make one).

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — the `let` alternative of
`Expr`; `crates/zelkova-syntax/src/parser/mod.rs` — `LetBinding::Annotation`, `Placement`,
`TokenizedText::directly_above`, `Module::from_declarations`;
`crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize_let`, `LetName`,
`Error::AnnotationApart`.

**Found while:** [`SPEC-45`](README.md) (closed), which wrote the rule into the chapter.

**Problem:** [*`let … in`*](../spec/expressions.md#let--in) puts a `let` binding's annotation
[where a declaration's goes](../spec/types.md#where-an-annotation-goes). At the top level,
`annotation_misplaced` reports `Error::AnnotationApart` from
`Positions::placement.annotation_directly_above`, which `Module::from_declarations` reads off
the source text. `canonicalize_let` gathers an annotation into `LetName::annotation` wherever it
stands, and has neither the text nor a placement to check, so another binding, a blank line or a
comment between the two is accepted.

**Approach:**

1. Give the grammar a parameter holding the tokenized text (`grammar<'t>(text: &'t
   TokenizedText);`) and pass it at each `grammar::…Parser::new().parse(..)` call in
   `parser/mod.rs`. The action sees every `let`, those of an instance's bindings and nested ones
   included.
2. Make the variant `LetBinding::Annotation(FunType, Placement)`. In the `let` action, fill each
   annotation's `Placement` against the first `LetBinding::Function` of its name:
   `first_binding` is that binding's span and `annotation_directly_above` is
   `text.directly_above(annotation.span, first_binding)`. With no such binding, leave
   `Placement::default()`. `crates/zelkova-syntax/tests/parser/let_in.rs` matches the variant
   and changes with it.
3. In `canonicalize_let`, keep the placement of the annotation `LetName` keeps. After the
   `LetAnnotationOfPatternVariable` and `stray_clauses` checks, and before `let_value`, push
   `Error::AnnotationApart(name, annotation span, first_binding)` when
   `annotation_directly_above` is `Some(false)`, and `continue`, as for stray clauses. Skip a
   name the `let` annotates twice: `LetName` has to record that, as `repeated_annotations`
   does at the top level. The existing variant is used, and its note, which reads "no other
   declaration, no comment and no blank line", gains "or binding".
4. One error per mistake, as at the top level: a name annotated twice in the `let` reports
   `LetNameRepeated` and no `AnnotationApart`; clauses that stand apart report
   `ClauseStandsApart` alone. An annotation of an unbound name stays `NoBindings`, and of a
   pattern's variable `LetAnnotationOfPatternVariable`, wherever it stands.
5. Update the doc comments of `canonicalize_let` and `Error::AnnotationApart`, and of
   `Placement`, to cover a `let`.

**Acceptance:**

- The `expect=ok` block under *`let … in`*'s **Known gap:** about an annotation standing apart
  goes red under `cargo test --test spec`; retag it `expect=canonical-error:AnnotationApart` and
  delete the paragraph.
- Tests in `crates/zelkova-compiler/tests/canonical.rs` reject with `AnnotationApart` alone an
  annotation separated by another binding, a blank line, a comment line, a comment after the
  annotation, and one written below its binding; accept one directly above, one on the `let`'s
  own line, and one in a source with `\r\n` line endings; and pin each case of step 4.
- The last source of `a_let_annotation_of_a_pattern_variable_is_rejected_as_such`, which expects
  "an annotation need not be beside its binding", expects `AnnotationApart`.
- `cargo run -- compile std/core` and `cargo test --workspace` pass.
