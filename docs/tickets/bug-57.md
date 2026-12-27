# BUG-57 · A diagnostic in a file with `\r\n` line endings underlines the wrong text

**Severity:** medium (every diagnostic after the first line of such a file is misplaced, by one
byte per line above it, which soon puts the caret on another line; the message is right).

**Location:** `crates/zelkova-compiler/src/source/files.rs` — `SourceFiles`, whose
`codespan_reporting` `Files` implementation hands out the text a span is drawn on;
`crates/zelkova-syntax/src/parser/tokenizer.rs` — `collapse_newlines`.

**Problem:** the tokenizer reads each `\r\n` as one `\n`, so the byte offsets a span carries index
the collapsed text. Diagnostics are drawn on the source as it was read from disk, where every
`\r\n` above the span is one byte longer. `TokenizedText`'s doc comment (`parser/mod.rs`) states
the hazard and avoids it for the parser's own use; the renderer does not. In a package depending
on `std/core`, this source

```
module Main exposing (one)

-- a
-- b
-- c
one : Int
one =
  True
```

is reported at `6:1` under `one : Int` when saved with `\n`, and at `5:2`, starting inside the
comment `-- c`, when saved with `\r\n`.

**Fix:** draw on the text the spans index: have `SourceFiles` keep the collapsed text for a
file's diagnostics, through `collapse_newlines`, which `zelkova-syntax` then has to export. Lines
and columns are unchanged by collapsing. Check every reader of `SourceFiles`' text for one that
wants the bytes on disk. The language server finds its ranges in that text too, and
`crates/zelkova-lsp/src/diagnostics.rs`'s module doc comment says it is off by the same amount.

**Acceptance:** a test in `crates/zelkova/tests/pipeline.rs` renders the diagnostic of the source
above saved both ways and asserts the same line, column and underlined text for each; it is seen
red without the change.

**Found while:** reviewing `LANG-80`.
