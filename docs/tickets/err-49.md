# ERR-49 · "expected because of this branch" is drawn on the branch that is wrong

**Sizing:** small-to-medium (the change is in one or two functions of the unifier, but it moves
which constraint other diagnostics name as their explanation)
**Location:** `crates/zelkova-compiler/src/typer/unifier.rs` — `Solving::add`,
`unify_variable`; `crates/zelkova-compiler/src/typer/mod.rs` — `Origin::cause_of`,
`Reason::explains`, `Substitution::apply_ranked`
**Problem:** With no annotation on a declaration, a mismatch between two branches can label the
wrong branch as the source of the type that was expected. Here the `Int` comes from `2`:

```
module P exposing (f)


type Color
  = Red


f =
  if True then
    2
  else
    let
      y = 1
    in
      Red
```

`zelkova compile` prints, after the error for the missing annotation:

```
error: [P] cannot match `Int` with `Color`
   ┌─ p:src/P.zel:15:7
   │
12 │ ╭     let
13 │ │       y = 1
14 │ │     in
15 │ │       Red
   │ │       ^^^ the body of this `let`
   │ ╰─────────' expected because of this branch
   │
   = in the declaration of `f`
   = every branch of an `if` must have the same type
```

The secondary label is under the `let`, which is the branch that does not fit. The same label
is drawn on the wrong branch when the `else` branch is:

- a `let` whose body is a literal (`"s"`) or a record (`{ z = 1 }`)
- `if True then Red else Red`, where it is under that whole `if`
- `case Red of Red -> Red`
- the call `idc Red`, with `idc : Color -> Color`

With the branch `Red` alone, as in `if True then Red else 2`, the label is under `Red`, which is
right.

**Cause:** Each branch of an `if` adds an equation between two type variables, the branch's and
the `if`'s. Solving the second one records "the `else` branch's variable is the `if`'s", with
that equation as its cause. The first branch's literal then solves the `if`'s variable to `Int`.
`Solving::add` rewrites the type in the older solution to `Int` and leaves its cause, so a later
constraint on the `else` branch is told its `Int` came from the `else` branch's own equation.

This was checked by having `Solving::add` take the newer solution's cause when the older
solution's type was a bare variable and the newer one is not. The program above then labels `2`,
"expected because of this literal", and the call case does too. `Origin::rewritten` keeping the
first rewrite is not the cause: making it keep the last one leaves the output above unchanged.

**Fix:** Keep, for a type that reaches a variable through a link between two variables, the
cause of the constraint that supplied the type. The experiment above is not enough as it stands:

- `a_list_literal_explains_its_elements_by_an_element_and_the_rest_whole` and
  `a_list_literal_that_disagrees_with_its_context_is_blamed_whole` in
  `crates/zelkova-compiler/tests/typer.rs` fail with it.
- `if True then 2 else Red` gains a secondary label under `Red`, which it has no label for now.
- It covers only an older solution that is a bare variable, not a variable inside a compound
  type.

**Decided by the language owner:** the secondary label names what supplied the type. For the
program above that is the literal `2`, "expected because of this literal". Where the only candidate
is inside the branch that fails, there is no secondary label. So `if True then 2 else Red` either
labels `2` or has no secondary label, and never labels `Red`. The two list-literal tests keep
passing as they are written. A label that moves in another diagnostic has to name something that
supplied the expected type; one that gets worse is a defect of this change.

Dropping the label for one `Reason` is not the fix, since it leaves the reader without the source
of the type.

Found in the review of the pull request that closed `ERR-45`, and left out of it because the
label is drawn the same way without that change for a `let` whose body is a literal.

**Acceptance:** A test in `crates/zelkova-compiler/tests/typer.rs` checks the program above and
finds its secondary label on the `2`, and none inside the `else` branch. Another does the same for
`if True then 2 else idc Red`, and a third finds no label on `Red` for `if True then 2 else Red`
beyond the primary one. `if True then Red else 2` still labels `Red`.
`cargo test --workspace` passes.
