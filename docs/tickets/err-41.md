# ERR-41 · The soft-keyword fold hides the keyword role of `derived` and `unsafe`

**Sizing:** small-to-medium. Choosing which words to restore, and where, is the whole task; the
code change is small once that is chosen, and could grow if the answer is a per-state rule,
because LALRPOP's expected list says nothing about which state produced it.

**Location:** `crates/zelkova-syntax/src/parser/error.rs` — `describe_expected`, whose filter
drops every soft keyword ([`Token::is_soft_keyword_terminal`]) from a list that holds `lo_ident`;
`crates/zelkova-syntax/src/parser/grammar.lalrpop` — `ClassMember` and `InstanceBody` (where
`derived` opens a derivation) and the three `unsafe` productions of `FunType` and `FunBinding`
(where `unsafe` marks a facade).

**Found while:** reviewing `ERR-40` (PR #473). That ticket folded the seven soft keywords out of
the unexpected-token note wherever the list also holds `lo_ident`, on the reading that "a
lowercase name" already says each of them. The reading holds for `left`, `right`, `non`,
`foreign` and `where`, which are ordinary names in every state that lists `lo_ident`. It does not
hold for the two that are also a keyword in such a state. `ERR-40` chose the fold, and it stayed
as written, because `f =` (an expression start, where `unsafe` is only a name) cannot both meet
its acceptance and keep these two.

**Problem:** the fold removes the one entry that tells the user a keyword exists. In each of these
the list is now only `a lowercase name`, where before it ended in the seven words:

| source (after the module header) | the keyword the list no longer names |
|---|---|
| `class Eq a where` then `1` on the next line | `derived`, which opens a member derivation (`ClassMember`) |
| `instance Eq (Box a) where` then `1` on the next line | `derived`, which makes the whole body a derivation (`InstanceBody::Derived`) |
| `1` at the top level | `unsafe`, the facade modifier of `unsafe f : T` and `unsafe f = e` |

A user who does not know the word has no other way to find it from the error, and the spec chapter
is the only other place it is written down.

**Approach:** the ticket does not pick.
1. Keep the fold, and add the keyword role where it is known. `describe_expected` sees only the
   terminal names, so it cannot tell a class body from an expression start; the unexpected-token
   arm of `Error::diagnostic` would have to read the parse context (the chunk's first token is
   `class` or `instance`, or the position is a declaration start) and append a note of its own.
   Exact, at the price of a second place that has to agree with the grammar.
2. Fold only the five words with no keyword role, and always list `derived` and `unsafe`. One
   rule, no context, and it cannot lose a keyword; it puts `derived` and `unsafe` back into the
   expression-start lists `ERR-40` shortened, which is the padding that ticket removed, two words
   instead of seven.
3. Leave it: record in the spec chapters that name the two words (`docs/spec/type-classes.md`,
   `docs/spec/interop.md`) that the error does not say them. Costs nothing, helps only a reader
   who goes there.

**Acceptance:** for each source in the table above, the unexpected-token note names the keyword
role of the word (as the chosen approach words it), asserted in
`crates/zelkova-syntax/tests/parser/diagnostics.rs`, and mutation-checked by reverting the
change; `soft_keywords_are_not_listed_beside_a_lowercase_name` in that file, whose class-body
case and `1` case pin today's list as a known gap, is updated with it. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings`,
`cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
