# ERR-40 · An unexpected-token note lists seven soft keywords bare beside "a lowercase name"

**Sizing:** small. A fold in `describe_expected` is small; the open part is when a soft keyword
is a name and when it is a keyword, which a flat list of terminals does not say.

**Location:** `crates/zelkova-syntax/src/parser/error.rs` — `describe_expected`;
`crates/zelkova-syntax/src/parser/tokenizer.rs` — `Token::describe_terminal`,
`Token::names_a_value`; `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `NameIdent`,
`PlainVarIdent`, `VarIdent`.

**Found while:** reviewing `ERR-32` (PR #469). That ticket delegated grouping to its author,
who recorded "not grouped" as a judgment call, so this is not a defect against its Acceptance.

**Problem:** `left`, `right`, `non`, `foreign`, `unsafe`, `where` and `derived` are keywords
in one position each and ordinary lowercase names everywhere else (the comment above
`NameIdent`). LALRPOP lists each as its own terminal wherever a name may begin, so the note
puts seven backticked words after "a lowercase name":

```
f =
  we were expecting one of the following tokens: a lowercase name, an uppercase name, an
  integer, a decimal number, a character literal, a string literal, `(`, `{`, `[`, a `.name`
  accessor, `-`, `case`, `if`, `let`, `left`, `right`, `non`, `foreign`, `unsafe`, `where`,
  `derived`
```

Read as written, `foreign` and `derived` look like things an expression may begin with in
their own right, and the seven pad nearly every list (`type T =`, `f : Int ->`, `case x of`,
`f = 1 in`). A user cannot tell that they are already covered by "a lowercase name".

**Approach:** the ticket does not pick.
1. Fold in `describe_expected`: when `lo_ident` is in the list, drop each of the seven. Cheap,
   but it is right only where the grammar reads the word as a name. A list that holds `derived`
   as the keyword of a class or instance body, or `left` as an `infix` associativity, would lose
   an entry it needs unless `lo_ident` is absent there, which has to be checked against every
   state the seven reach.
2. Fold only the words `Token::names_a_value` accepts, and only when `lo_ident` is present, and
   leave the rest. Same shape as 1 with the check made explicit in one place.
3. Leave the list as it is: it is what the grammar accepts, and the cost is the length.

**Acceptance:** for `f =\n` the unexpected-token note is the list of
`the_start_of_an_expression_is_listed_in_the_users_words`
(`crates/zelkova-syntax/tests/parser/diagnostics.rs`) without the seven soft keywords, and a
test pins a source whose list holds one of them as a keyword with that word still listed, each
mutation-checked. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings`,
`cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
