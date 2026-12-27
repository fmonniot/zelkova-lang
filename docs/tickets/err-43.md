# ERR-43 · An exhaustiveness error suggests a constructor by a name the module cannot use

**Sizing:** small.

**Location:** `crates/zelkova-compiler/src/exhaustiveness.rs` — `Witness::of_constructor`, which
keeps a constructor's bare name and drops the `QualName` of its union, and
`Error::NonExhaustiveMatch::missing`, whose doc comment says the patterns are "written as the
source would write them". `check` is given the module and its interfaces, and not the names the
module's imports bring into scope.

**Problem:** with `import Lib as L`, where `Lib` declares `type Tree a = Leaf | Node a (Tree a)`,

```zel
leaf : L.Tree Flag -> Flag
leaf L.Leaf = On
```

is rejected with the note "no clause matches: leaf (Node _ _)". Written as suggested, the clause
is an error, "cannot find a type constructor named `Node`": it has to be `L.Node _ _`. A `case`
over such a type gets the same bare name.

**Fix:** spell each constructor the way the module can write it: bare when the bare name resolves to
it, and with the qualifier of an import that reaches it otherwise. Two unions may have constructors
of one name, so a bare name that resolves to another union's is not usable. `Spellings` in the
typer solves the same problem for the types an error names, and is worth reading first. A
constructor no import reaches, an opaque type's, keeps its bare name.

**Acceptance:** tests in `crates/zelkova-compiler/tests/typer.rs`, for a `case` and for a
declaration's clauses, pin `L.Node _ _` above, the bare name when it is exposed, and the qualified
one when a union of the module has a constructor of that name. Each suggestion, added to its
program, makes it check.

**Found while:** reviewing `LANG-93`. The naming predates it.
