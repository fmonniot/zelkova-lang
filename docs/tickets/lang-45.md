# LANG-45 · There is no list pattern, so neither `[]` nor `first :: rest` can be matched

**Sizing:** medium. A grammar change, so `CLAUDE.md`'s *A grammar change is never a one-file
change* applies — `grammar.lalrpop`, the `parser` AST and the `canonical` conversion land
together.

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `Pattern`, `PatternAtom` and
`AppliedConstructorPattern`, none of which has a bracket or a `::` alternative;
`crates/zelkova-syntax/src/parser/mod.rs`'s `PatternKind`; and `canonical`'s pattern conversion.

**Depends on:** [`LANG-46`](README.md), closed, hard, for the same reason as
[`LANG-44`](README.md) — a list pattern is a constructor pattern over constructors that have to
exist.

**Decided (`SPEC-22`, by the language owner; [`DEC-7`](../decisions/dec-7.md) decision 5):** the
bracket pattern and the cons pattern are both **pattern-grammar productions**. `::` in a pattern
is not the operator [`LANG-46`](README.md) declares and is never looked up, which is
[`DEC-5`](../decisions/dec-5.md)'s answer for a negative literal's sign applied to the same
question. [Lists](../spec/lists.md#lists-in-patterns) is the rule.

**Not implemented:** no pattern production consumes a bracket, so `[]`, `[a]` and `[a, b]` are
all `UnexpectedToken` at the `[` in a pattern. `::` fares slightly
differently and no better: it tokenizes as `Operator("::")`, and a `case` branch reading
`first :: rest ->` reports `UnexpectedToken` expecting `->`, because the pattern is complete at
`first` and the grammar wants the arrow. A cons pattern in a declaration head — `f (x :: xs)` —
reports `UnexpectedToken` expecting `)` or `,`.

**Approach:** add both productions. The bracket form is a comma-separated sequence of whole
patterns, zero or more, with no trailing comma — the same shape
[`LANG-44`](README.md) adds one level over. The cons form groups rightward and binds more
loosely than a constructor's arguments, so `a :: b :: rest` and `Circle n :: rest` both parse,
the second as `(Circle n) :: rest`.

Where each form sits is [*Where a pattern is
parenthesised*](../spec/patterns.md#where-a-pattern-is-parenthesised)
([`DEC-26`](../decisions/dec-26.md)). A bracket pattern is delimited, so it belongs at the same
level a tuple pattern does and needs no parentheses in a declaration head; its elements are
whole patterns, so `[Circle n, _]` is written bare. A cons pattern is *not* delimited: it is a
tier of its own between an applied constructor and the whole pattern, bare at the head of a
`case` branch and as a tuple's element, a record pattern's entry or a bracket pattern's element,
and parenthesised in an argument position. [`LANG-89`](README.md) split `Pattern` into the
atom and whole-pattern tiers this one slots into: `grammar.lalrpop`'s `Pattern` is the whole
pattern, and an applied constructor is the production its cons tier sits above.

**Desugar in canonicalization**, as [`LANG-44`](README.md) does for the expression half: `[]`
becomes the `Nil` pattern, `first :: rest` becomes `Cons first rest`, `[a, b]` becomes
`Cons a (Cons b Nil)`. Name the two constructors as the literal does, by `scalars::LIST` and
never through scope, since `List` exposes neither; [`DEC-30`](../decisions/dec-30.md) is how
the phases after canonicalization find them. A canonical constructor pattern carries the
variant's whole `TypeConstructor` (`PatternKind::Constructor`), and the typer reads its
`type_parameters`, so canonicalization has to produce `Cons`'s declaration for a cons pattern;
`Environment::declared_union` is the accessor that gives it the declaration of a union named
by what it declares, and what `list_literal` already reads. The typer already reads the
constructors on its side (`Interface::declared_unions`); `exhaustiveness::check` builds its
union map from `Interface::unions`, where `List` has no constructors, and has to read
`declared_unions` too, and `pattern_is_readable` compares a pattern's argument count with
`ctor.type_parameters`. Exhaustiveness then gets list coverage for free — `[]` and a cons
pattern are the type's two constructors — which is what
[Lists](../spec/lists.md#lists-in-patterns) claims and what a list-shaped `PatternKind`
surviving canonicalization would take away.

Note that `Cons first rest` is a constructor pattern *nested inside* another one for any
literal past length one. A nested constructor pattern parses and type checks (`LANG-16`,
closed), so `[a, b]` desugars to a pattern every later phase already handles.

**Acceptance:** `[]`, `[a]`, `[_, b]`, `first :: rest`, `a :: b :: rest` and `Circle n :: rest`
all parse in a `case` branch, the last to a cons whose first element is a constructor pattern
with one argument, and the parenthesised forms parse in a declaration head. Tests in the parser's
own test module assert the resulting `PatternKind` nesting, and a canonicalization test asserts
the `Cons`/`Nil` pattern chain. The `expect=unimplemented` block in
[Lists](../spec/lists.md#lists-in-patterns) goes red and is retagged `expect=ok`, as do the
two in [Patterns](../spec/patterns.md#list-patterns).

**Found:** while writing [`docs/spec/lists.md`](../spec/lists.md) (`SPEC-22`).
