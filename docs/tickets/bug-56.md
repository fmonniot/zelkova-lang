# BUG-56 · A trailing space after an annotation is reported as an annotation standing apart

**Severity:** low (a valid program is rejected, with a message that names nothing the user can
see; deleting the space fixes it).

**Location:** `crates/zelkova-syntax/src/parser/mod.rs` — `TokenizedText::directly_above`.

**Problem:** [*Where an annotation goes*](../spec/types.md#where-an-annotation-goes) puts an
annotation on the line directly above its declaration, with no declaration, comment or blank line
between the two. `directly_above` takes the text from the end of the annotation to the start of
the binding and requires it to be one newline followed by spaces, so a space before that newline
fails it. In a package depending on `std/core`, with a space after `Int`:

```
one : Int 
one =
  1
```

is rejected by `cargo run -- compile` with `Error::AnnotationApart`, whose note tells the user to
remove a declaration, a comment or a blank line that is not there.

**Fix:** drop the spaces at the start of the gap before `strip_prefix('\n')`. A comment after the
annotation still fails, since what follows the spaces is then a `-` or a `{`. The method's doc
comment changes with it.

**Acceptance:** a test in `crates/zelkova-compiler/tests/canonical.rs` accepts the source above and
is seen red without the change; the existing tests that reject a trailing comment, a comment line
and a blank line stay green, with one added for a comment after two spaces.

**Found while:** reviewing `SPEC-45`. [`LANG-101`](lang-101.md) reads a `let`'s annotations through
the same method, so fixing this covers both.
