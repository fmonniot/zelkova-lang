# LANG-99 · The clauses of a `let` binding may stand apart, where the chapter makes them an error

**Sizing:** small. The `let`'s bindings already arrive in source order, so the position each clause
stood at is the index it is enumerated with; what has to be decided is the error.

**Location:** `crates/zelkova-compiler/src/canonical/mod.rs` — `canonicalize_let`, whose
`parser::LetBinding::Function` arm pushes a second binding of a name onto the existing `LetName`
entry (`entry.bindings.push(function)`) whether or not it directly follows the entry's previous
clause; `LetName`; `Error::ClauseStandsApart`, which a module's declarations use
(`clauses_apart`, from `parser::Function::positions`) and which has no `let` equivalent.

**Found while:** reviewing [LANG-26](README.md) (closed). That ticket made a *module's* clauses
stand together and left `let` alone, on the ground that apart they would be `LetNameRepeated`.
They are not: the review probed

```zel
type Flag = On | Off

f : Int -> Int
f n =
  let
    g On = Off
    z = 2
    g Off = On
  in
  z
```

and `canonicalize_let` accepts it, the bindings of `g` read as one declaration of two clauses.
`LetNameRepeated` is only raised for a *second `first_bound` entry*, which a repeated function
binding of an already-named entry does not make.

**Problem:** [*`let … in`*](../spec/expressions.md#let--in) says that two bindings of one name
that stand together are clauses of one binding, "read as a declaration's clauses are", and that
"apart from that, no name is bound twice by one `let`". The compiler enforces the first sentence
and not the second for a binding with parameters: the clauses of `g` above stand apart and are
accepted, tried in the order written as though nothing stood between them, which is the reading
[*The clauses stand together*](../spec/declarations.md#the-clauses-stand-together) rules out for
a module. `expressions.md` carries a **Known gap:** paragraph for it, citing this ticket, and no
block pins the rejection yet.

**Approach:** in `canonicalize_let`, remember the `order` (the index in `bindings`) of each
entry's last clause, and when the next clause of the name is not the one directly after it, push
an error for it. A clause is "directly after" only when nothing stands between, an annotation
or another binding included, as in a module. Undecided, and this ticket does not pick:

1. *Which error.* `Error::ClauseStandsApart` (the stray clause, and the entry's other clauses
   as secondary labels; its note speaks of "a declaration", which would want a `let` wording or
   to be left as general) against `Error::LetNameRepeated` (already the `let`'s error for a
   name bound twice, with the stray clause and the first). The first keeps one rule with one
   error across the two places; the second keeps `let`'s own vocabulary.
2. *The annotation between.* `Annotation` entries are found by name, so an annotation between
   two clauses of its own name (`g On = Off`, `g : Flag -> Flag`, `g Off = On`) sits at an
   `order` of its own and would make the second clause stand apart, as the module's rule does.

**Acceptance:** a block tagged `expect=canonical-error:<the chosen variant>` in
`docs/spec/expressions.md` under *`let … in`*, holding the source above, and the **Known gap:**
paragraph removed in the same change; a test in `crates/zelkova-compiler/tests/canonical.rs`
beside `a_clause_apart_from_its_siblings_is_an_error` for the `let` form, mutation-checked, and
one for blank lines and comments between a `let`'s clauses leaving them together.
`cargo test --workspace` stays green.
