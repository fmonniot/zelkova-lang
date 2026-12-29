# DEC-33 · A derivation may name what its module keeps to itself: two decisions

- **Settled:** 2026-12-29. The language owner took decision 1. The session recording it
  proposed decision 2, from the rule an exposed operator already follows, and the owner kept it,
  with [`SPEC-49`](../tickets/README.md) to revisit together the cases that need an
  annotation.
- **Status:** live.
- **Where the rule lives:** [*What a derivation may
  name*](../spec/type-classes.md#what-a-derivation-may-name).

A derivation is written in one module and computes in every module that derives its class, so it
can name a declaration those modules cannot. [`BUG-58`](../tickets/README.md) found that no chapter
said whether it may.

## 1 — It may

The alternative was an error at the derivation, in the module that declares the class, when the
class is exposed and the name is not. That needs nothing new in an interface, and it makes the
author of a class expose every helper a derivation uses: a name every importer can then call, and
that the author can no longer change freely, published for the sake of code no importer wrote.

A derivation is the class's code wherever it is placed, as a function's body is its module's code
wherever the function is called. What an importer may *write* is not changed by it.

## 2 — A value it names is annotated, when the class is exposed

The importing module checks the derived members, so it needs the type of every value they name.
Publishing the inferred type of an unannotated one was the alternative. It would be the first
type to cross a module boundary without having been written, which [the rule for exposed
declarations](../spec/types.md#an-exposed-declaration-must-be-annotated) is there to prevent, and
[the function behind an exposed
operator](../spec/modules.md#an-exposed-operators-function-must-be-annotated) is the same case
already decided the same way: a declaration outside the `exposing` list whose type an importer
needs.

The session recording this entry proposed the rule and the language owner kept it.
[`SPEC-49`](../tickets/README.md) holds the question of one rule for this case and the others that
ask for an annotation.
