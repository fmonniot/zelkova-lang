# ERR-32 · An unexpected-token error's "expected" note lists the grammar's terminal names, `Debug`-quoted

**Sizing:** small-to-medium. Mapping a terminal name to wording is a table; what makes it bigger is the number of tests and ticket texts that quote the old list (see *Approach*), and the choice of wording for terminals with no spelling.

**Location:** `crates/zelkova-syntax/src/parser/error.rs` — `Error::UnexpectedToken`'s arm in `diagnostic` (the note formats `expected` with `{:?}`), `Error::UnexpectedEOF`'s arm (joins the same list with `", "`), `unquote_tokens`;
`crates/zelkova-syntax/src/parser/grammar.lalrpop` — the `extern` block that names each terminal.

**Found:** while reviewing the PR for `ERR-18` (a tombstone; `git log --diff-filter=D -- docs/tickets/err-18.md`), which gave the *first* half of the `unexpected token` message the user's spelling. Left unfixed there because ERR-18's acceptance names only the message.

**Problem:** the note under an unexpected-token error is built from LALRPOP's `expected: Vec<String>`, which holds the grammar's terminal names, not source spellings. With a scratch package whose `src/Main.zel` is `f = 1 }`:

```
error: unexpected token: `}`
  = we were expecting one of the following tokens: ["close block"]
```

and for a `f =` with nothing after it:

```
error: unexpected token: the end of the block
  = we were expecting one of the following tokens: ["lo_ident", "up_ident", "integer", "float", "char", "string", "(", "{", "accessor dot", "-", "case", "if", "let", "left", "right", "non", "foreign", "unsafe", "where", "derived"]
```

`lo_ident`, `up_ident`, `accessor dot` and `close block` are names from `grammar.lalrpop`'s `extern` block, not anything a user writes or can look up; punctuation and keywords are right by accident, since the grammar spells those terminals as the source does. The list is also `Debug`-formatted, so it carries Rust string quoting, where `UnexpectedEOF` joins the same names bare. `CLAUDE.md` asks that an error be written in the vocabulary of the user's source.

**Approach:** the ticket does not pick the wording.
1. Map each terminal name to what the user would write: the token's spelling for a symbol or keyword, a description for a class (`lo_ident` as "a lowercase name", `integer` as "an integer"), and the layout tokens as `ERR-18` described them ("the end of the block"). The mapping wants to live beside `Token`'s `Display` so that a new terminal cannot be added without it, which `Token`'s exhaustive `match` already does for the other half.
2. Drop the `Debug` quoting in both arms, and decide whether a long list (the second example above is 20 entries) is worth truncating or grouping, which is a wording decision this ticket does not make.
3. Update every place that quotes the old note: [ERR-21](err-21.md)'s *Problem* quotes `["=>"]`; grep the tests and `docs/` for `we were expecting` before finishing.

**Acceptance:** `crates/zelkova-syntax/tests/parser/` has a test per kind of terminal (a symbol, a keyword, a name class, a layout token) that asserts the full note text from `Error::diagnostic`, and none of `lo_ident`, `up_ident`, `accessor dot` or `close block` appears in a diagnostic. Each test is mutation-checked by changing its mapping entry. `grep -rn 'we were expecting' docs crates` finds no quoted list in the old form. `cargo test --workspace`, `cargo clippy --workspace --all-features --all-targets -- -D warnings`, `cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
