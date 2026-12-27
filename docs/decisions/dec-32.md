# DEC-32 · Fourteen questions open tickets were waiting on

**Settled:** 2026-12-26, by the language owner, in one pass over the open tickets.
**Status:** live.
**Where the rule lives:** each decision names its own. Where the rule is about the language and
the compiler does not follow it yet, the chapter states it and cites the ticket; where the ticket
is itself the spec change, the ticket carries it until it lands.

Each of these tickets laid out its options and declined to pick. None of the questions is large,
and most were blocking work that was otherwise ready, so they were taken together.

## 1 — A type reachable only through another package is written with its declaring package's namespace

A message names `acme-widgets`' `Size.Size` as `AcmeWidgets.Size.Size` when the package being
compiled cannot import that module. [`BUG-41`](../tickets/README.md) has the case.

It relaxes `BUG-37`'s rule that a message uses only spellings the package's own source could
contain. The spelling is the one the package would use if it added the dependency, which makes it
the most useful name available to a reader who has none. Writing the path the type was reached
through (`AcmeMid.Lib…`) was the alternative; it is longer, it depends on which path the compiler
walked, and it would need a notation nobody has designed.

## 2 — A cycle through a parameterless instance binding is an error, found after specialisation

The rule is [*A binding may not depend on
itself*](../spec/evaluation-semantics.md#a-binding-may-not-depend-on-itself). Which instance a
name reaches is a fact about types, so the check sits where that is known and the graph already
exists, in `ir::specialise`. A check in the type checker would report earlier and need a second
dependency graph. Leaving the cycle legal would leave a well-typed program that fails to load.

## 3 — A `.` after a number's fraction continues the literal only when a digit follows

The rule is [*Numeric literals that are
rejected*](../spec/lexical-structure.md#numeric-literals-that-are-rejected). It is the test the
first `.` already gets, so `1.name` and `1.5.name` fail in the same phase for the same reason.
Rejecting every access on a numeric literal in the grammar was the other uniform answer; it would
single numbers out from the string and character literals the grammar accepts there.

## 4 — A companion that throws while it loads is the host's failure

The rule is [*When a program aborts*](../spec/evaluation-semantics.md#when-a-program-aborts). The
promise that an abort names the export whose companion broke covers a companion's functions and
values, and not the evaluation of its module. No export has been asked for at that point, so there
is none to name. Keeping the wider promise needs a dynamic import, which makes every module that
imports a facade asynchronous.

## 5 — The function an `infix` declaration names must be annotated

The rule is [*The function is declared in the same
module*](../spec/declarations.md#the-function-is-declared-in-the-same-module). An exposed
operator's function already had to be. Extending that to every operator lets the two-argument
rule be read off the annotation, at the declaration that made the promise. Checking the inferred
type instead needs the type checker to know about `infix` declarations, for the sake of private
operators whose author left out one line.

## 6 — `\` is not an operator character

The rule is [*Operators*](../spec/lexical-structure.md#operators). A lambda opens with `\`, so an
operator cannot begin with one. Allowing it later in a name would keep spellings like `/\` and
make `f <\x -> x` read as an operator `<\`. One character with one job is the simpler rule, and
no operator in `std/core` uses it.

## 7 — An `Int` raised to a negative exponent is `0`

The rule is [*An operation with no
answer*](../spec/evaluation-semantics.md#an-operation-with-no-answer). `2 ^ -1` is one half, which
no `Int` is, and `0` is what the language already answers when an `Int` operation has nowhere to
put its result. It holds for every negative exponent, the bases `1` and `-1` included, whose
reciprocals are integers: a rule with no exceptions was preferred to one that is exact for two
bases. `1` as the stand-in has no precedent in the language. An unsigned exponent type would rule
the question out, and the language has no such type.

## 8 — An unknown escape is an error, and `\u{…}` takes one to six digits

Both hold in a character literal and in a string. Six digits are enough for every scalar value,
and it is the limit Rust has. Accepting any number of leading zeroes would add spellings
and no characters. The rule is in [*Characters*](../spec/lexical-structure.md#characters).

## 9 — A type variable in a `let` annotation is the enclosing annotation's when that names one

The rule is [*`let … in`*](../spec/expressions.md#let--in). It is what Elm does. A local helper
often works on the enclosing function's own type, and without this its annotation cannot be
written at all. The cost is that an annotation's meaning can depend on text outside it. The other
reading, where every `let` annotation quantifies its own variables, gives two different types one
spelling in one declaration.

A **context** on a `let` annotation is not decided here. It asks for a constrained local function,
which specialisation does not handle, and it stays an error and an open question.

## 10 — A `let` may be an operator's right operand

The rule is [*`let … in`*](../spec/expressions.md#let--in). A `let` extends rightward as far as
it can, as an `if` and a `case` do, and those two are already allowed there. Requiring
parentheses for the third would be an exception with no reason behind it.

## 11 — The constant-stack guarantee covers an instance's binding

The rule is [*Recursion and tail
calls*](../spec/evaluation-semantics.md#recursion-and-tail-calls). A recursion written as an
instance's binding looks like any other, and a reader has no way to see that it would be
compiled differently. The alternative, excluding instance bindings, costs nothing to build and
leaves moving the loop into a separate declaration as the only way to get a guarantee the
chapter appears to give.

## 12 — An alias spelled like a default import's module stays an error

A default import is an import, so the rule that an alias may not collide with an imported module
applies to it. Letting a written alias shadow the default would need an answer for the unqualified
names that default exposed, and either answer surprises: `Int` disappears from the module, or
`Basics.` and `Int` come from different places. The price is that the default imports' names are
reserved as aliases. The rule is stated in
[*One module, one import*](../spec/modules.md#one-module-one-import).

## 13 — A `let` binding's annotation stands directly above it

The rule is [*`let … in`*](../spec/expressions.md#let--in). It is the top-level rule, so a
reader finds an annotation in the same place in a `let` and out of it.

## 14 — A doc comment links to the published spec by absolute URL

An absolute URL is the only form that is right on a module's own page, in its parent's summary of
it, and in a local `cargo doc`. It ties the source to the site's address. Rewriting links when the
site is published would avoid that and leave a local build broken; copying `docs/` under the
rustdoc would serve raw Markdown. [`SITE-3`](../tickets/README.md) makes the change.
