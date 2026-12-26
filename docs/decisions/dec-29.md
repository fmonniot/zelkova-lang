# DEC-29 · `let … in`: five decisions

**Settled:** 2026-12-09, on [`LANG-33`](../tickets/README.md), which left these questions to
whoever implemented it; recorded for the language owner's review of that change.
**Status:** live. Decision 2 was revised on 2026-12-09, in review and before the change merged;
the rule it first stated is kept in that decision, with what overturned it.
**Where the rule lives:** [Layout — `let … in`](../spec/layout.md#let--in) for decisions 1 and
2, [Expressions — `let … in`](../spec/expressions.md#let--in) for decisions 3 to 5, with the
left-hand side's row in
[Patterns — Where a pattern is parenthesised](../spec/patterns.md#where-a-pattern-is-parenthesised).

[`LANG-33`](../tickets/README.md) brought `let … in` into the compiler. The chapters already
said what a `let` means: a binding takes any form a declaration takes, the bindings are
mutually recursive, and a destructuring pattern must be irrefutable. They left two layout
questions open, and three questions of shape that a grammar, a canonicalizer and a type checker
cannot avoid answering. These are the five answers.

## 1 — The bindings form a block with the column discipline of `case` branches

The first token after `let` fixes the column. A line starting on it begins the next binding, a
line deeper continues the binding above, and a line left of it is a layout error. The first
binding may sit on the `let`'s own line; on a later line it must be strictly deeper than the
`let`.

The alternative was to read the bindings as one indented region and let the grammar find where
each ends, the way a declaration's body is read. It loses because a binding has no terminator:
`y = f` followed by a line `z = g` is, to a grammar with no block structure, `y = f z` and then
a stray `= g`. Something has to say where a binding ends, and the column is the only thing on
the page that can. `case` branches have the same problem and already solve it this way, so a
reader carries one rule for both, and the layout pass reuses the shape it has
(`Context::LetBindings` and `Context::LetBinding` sit where `Context::CaseBlock` and
`Context::CaseBranch` do).

Letting the first binding sit beside `let` keeps `let x = 1 in x` writable on one line, which
`case` has no equivalent need for but costs nothing: the column is wherever the first binding
is, so `let y = x` followed by `    z = y` under the `y` is the same block.

## 2 — `in` sits on its `let`'s line, or first on a line right of the enclosing block and no further right than its `let`

The enclosing block is the one the `let` is part of: the declaration, the `case` branch whose
body holds it, or the binding of another `let`. Anywhere else — deeper than the `let`, level
with or left of the enclosing block, or at the end of the last binding's line when that line
is not the `let`'s — is `LayoutError::MisplacedIn`.

Elm accepts `in` anywhere that closes the block, and formats it at the `let`'s column. Taking
a range around the formatted shape as the rule costs nothing a program needs, and what it buys
is that `in` cannot hide. A trailing `in` at the end of a long binding reads as part of the
binding, and an `in` indented under the bindings reads as one; both are the shape a misplaced
line takes after an edit, and making them errors means the column of a `let`'s body is always
visible from the `let`. A rule this strict can be relaxed later without breaking a program; a
loose one cannot be tightened.

**Revised 2026-12-09.** The rule first said *at its `let`'s column*, and nothing wider. Review
showed that cannot be met when the keyword stands on an odd number of spaces, as it does after
`ab n = `: the two-space rule rejects an odd number of leading spaces, so the only column the
rule allowed was one no line can start on, and no multi-line `let` there could be closed. The
entry's claim that every `let` could be written in an accepted place was false as stated. The
`in` is now allowed anywhere from the enclosing block's column, exclusive, up to the `let`'s,
inclusive. A line on the enclosing block's own column would end that block, so it cannot be
inclusive; `in` deeper than the `let` stays an error for the reason above. Every `let` can now
be closed, and `in` still cannot be mistaken for part of a binding.

The first binding beside the keyword has a related consequence this revision does not change.
The binding column is the one the first binding is on, four past the keyword, so it has the
keyword's parity, and a second binding on a line of its own is then an odd number of spaces.
That `let` is written with its first binding on a line of its own instead, whose column can be
chosen. Decision 1 stands: loosening the two-space rule for one construct was the other way
out, and nothing in this entry argues for it.

## 3 — A binding is a declaration in everything but position, plus a pattern

A binding is an annotation, a value binding or a function binding — the declaration
productions, unchanged — or a pattern followed by `=`. The left-hand side is a pattern when it
is anything but a name, alone or followed by parameters. An applied constructor is written bare
there (`Pair a b = pair`), because the `=` ends the pattern the way `->` ends a `case` branch's.
This answers the question [DEC-26](dec-26.md#what-this-does-not-settle) left for whoever
specified `let`, in the direction DEC-26's own decision 1 points: parentheses only where
juxtaposition is the separator.

The narrower alternative — value and function bindings only, annotations and patterns later —
was smaller and diverged from the chapter, which already said a binding takes any form a
declaration takes. Reusing the productions also means one binding with two clauses is read the
way two clauses at the top level are, and is rejected for the same reason today.

## 4 — Every name is in scope before any body is read

Canonicalization collects every name a `let` binds, opens one scope holding them all, and only
then reads the bodies, so the bindings are mutually recursive in the order-independent sense the
chapter states. A name two bindings bind is `LetNameRepeated`. A cycle among the bindings that
holds a binding without parameters is `SelfDependency`, as at the top level: a parameterless
binding is evaluated once, when the `let` is reached, and one in a cycle has nothing to start
from. The bindings are then grouped by dependency into strongly connected components, in an
order that puts a group before every group that mentions it; the typer and the IR both read
that order.

Resolving in written order, with each binding seeing only those above it, was the alternative.
It is what a strict language without `letrec` does, and it contradicts the chapter.

## 5 — An unannotated binding is generalised per dependency group, over what no use can still decide

Each group is solved on its own before the expression that uses it, and each unannotated binder
is generalised over the variables left free in its type, except:

- a variable another binder in scope still shares — a parameter of the enclosing function, or
  an earlier binding not generalised over it — since a use of that binder can still decide it;
- a variable a field constraint, a class obligation or a typed hole of the group mentions,
  since those are only answered once the whole declaration is solved, and a use at a fresh copy
  would escape them;
- a rigid variable, which belongs to the enclosing annotation. A parameter binder already
  shares every one that can reach a group, so this states an intent and decides nothing the
  first exception does not.

The second exception is what keeps [*A constraint is never
inferred*](../spec/type-classes.md#a-constraint-is-never-inferred) true inside a `let`: a
binding whose body needs `Eq a` is not given the type `Eq a => a -> …`; `a` stays a variable
the uses decide, and if they decide it the obligation is answered there. Inferring the
constraint, as Haskell does without the monomorphism restriction, would have made a local
binding the one place the language infers a context.

Generalising per group rather than over the whole `let` at once is what lets an identity
function be used at two types by a later binding of the same `let`, and is the standard
Hindley–Milner treatment of `letrec`. Not generalising at all — monomorphic local bindings, as
some ML-family teaching languages do — was rejected because the chapter's example of a
`let`-bound function used at two types would then be an error with no annotation that could fix
it.

An annotated binding is bound at its annotation's type before any body of the `let` is read,
quantified over the variables that are the annotation's own
([DEC-32 decision 9](dec-32.md#9--a-type-variable-in-a-let-annotation-is-the-enclosing-annotations-when-that-names-one)),
so a cycle through it is no cycle to inference, as for a module's annotated declarations.
An annotation with a context is rejected (`LetAnnotationContext`).
