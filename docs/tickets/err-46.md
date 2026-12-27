# ERR-46 · An operator in a pattern with no pattern after it is not what the error points at

**Sizing:** small. One more case in the function that already corrects these errors.

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `ConsSeparator`;
`crates/zelkova-syntax/src/parser/mod.rs` — `expecting_a_cons` and its caller, `parse_chunk`.

**Found while:** implementing `ERR-35`.

**Problem:** `ConsSeparator` is an action, so it rejects an operator that is not `::` only once
the parser has read the token after it, and only when a pattern can begin with that token.
Otherwise LALRPOP rejects the later token first. The branch head `a ++ ->` is reported at the
`->`, with a note listing what a pattern begins with, as if `++` belonged there and lacked its
right side. The mistake is the `++`: `a ++ b ->` is reported at it, with `::` and `->` expected.
`a ++` at the end of a line is the same, reported at the end of the block.

**Approach:** in `parse_chunk`, when the token before the rejected one is an operator other than
`::`, ask with a parse of the tokens up to that operator and a `_` after it whether
`ConsSeparator` is what rejects it, and if so report the operator. Its expected list then takes a
second parse, as `expecting_a_cons` does today, so the doc comments of both functions, which say
at most one more parse, change with it.

**Acceptance:** the branch heads `a ++ ->` and `a ++` are rejected at the `++`, with `::` and `->`
expected, and `a :: ->` is still rejected at the `->`; tests in
`crates/zelkova-syntax/tests/parser/patterns.rs`, mutation-checked. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings`,
`cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
