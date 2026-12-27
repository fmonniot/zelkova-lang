# ERR-44 · A mistyped bare accessor body gets no caret of its own

**Sizing:** small.

**Location:** `crates/zelkova-compiler/src/typer/constraint.rs` — `annotation_equations`;
`crates/zelkova-compiler/src/typer/annotate.rs` — `annotate`'s `TermKind::Accessor` arm;
`crates/zelkova-compiler/src/typer/mod.rs` — `Reason`.

**Found while:** closing `ERR-17`, which gave a body that is a bare name a caret of its own.

**Problem:** in a module that exposes nothing else,

```zel
f : Int
f = .x
```

reports ``cannot match `Int` with `t -> t` `` with one label, `this type annotation`, under
`f : Int`. Nothing is under `.x`. `annotate` gives an accessor an arrow type at once, where every
other term but a name gets a fresh variable, so the equation between the annotation and the body
fails before any constraint about the accessor is read. `annotation_equations` answers this for a
bare name only.

**Approach:** have `annotation_equations` treat a body that is a `TypedTermKind::Accessor` as it
treats an `Identifier`. The label needs settling: `Reason::Name` says `this name`, which an accessor
is not, and `Reason::Accessor` says `this accessor` but its note (`an accessor returns the type of
the field it reads`) is not the rule that was broken here and would displace the annotation's.

**Acceptance:** a test in `crates/zelkova-compiler/tests/typer.rs` asserts that the source above
has two labels, the primary under `.x` and the secondary under `f : Int`, and the annotation's
note. It is seen red before the change. `cargo test --workspace` stays green.
