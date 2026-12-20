# ERR-35 · An operator after a pattern that is not `::` is reported with no expected tokens

**Sizing:** small-to-medium. Giving the error a list is small once the approach is chosen; the
choice is a decision about the token level, and a new token touches the tokenizer, the layout
pass and the grammar together.

**Location:** `crates/zelkova-syntax/src/parser/grammar.lalrpop` — `ConsSeparator`, `ConsPattern`
and the `extern` block's `"op"` terminal; `crates/zelkova-syntax/src/parser/error.rs` —
`Error::UnexpectedToken`'s arm in `diagnostic`; `crates/zelkova-syntax/src/parser/tokenizer.rs` —
the match that turns an operator's spelling into a `Token`.

**Found while:** reviewing `LANG-45` (PR #429). The cons pattern reads `::` by its spelling,
because the tokenizer emits every operator as `Token::Operator`
([`DEC-5`](../decisions/dec-5.md), [`DEC-7`](../decisions/dec-7.md) section 3 settle that `::` is
an ordinary operator at the token level), so `ConsSeparator` is a fallible action that rejects any
other operator. That action runs after the parser has shifted the operator, so LALRPOP's own list
of expected tokens is no longer available to it.

**Problem:** before `LANG-45` the grammar did not accept an operator after a pattern's head, so
LALRPOP reported the state's real expected tokens. With a scratch package whose `src/Main.zel`
has a `case` branch:

| branch head | before `LANG-45` | with the action returning `["::"]` | now |
|---|---|---|---|
| `1 + 2 ->` | `["->"]` | `["::"]` | no note |
| `Foo ++ y ->` | the list of what begins an expression, `->` included | `["::"]` | no note |
| `Just y => y` | the same list | the same list plus `"op"` | the same list plus `"op"` and `"["` |

The `"::"` list was false (it sent the user to `1 :: 2` and dropped the `->` they needed), so
the action returns an empty list and `Error::diagnostic` leaves the note out. That removes a
note that was correct before. The last row is raised by LALRPOP itself, not by the action: the
state accepts `"op"` for `::`, so the note lists the terminal, which it words "an operator":
true, but it does not say that only `::` is meant. `"["` there is new and true.

**Approach:** the ticket does not pick.
1. A dedicated token for `::`. The state then accepts `"::"` and no `"op"`, LALRPOP's expected
   list is exact again with `::` added to it, and the action goes away. The cost is the
   decision above: `::` stops being an ordinary `Token::Operator`, so `Op` (an expression's
   operator, `(::)` and `infix`) has to accept the new token too, and the places that match on
   `Token` without a wildcard (`is_written`, `ends_an_operand`, `Display`, `spelling`) and the
   layout pass's operator continuation have to place it.
2. Keep the token, and recover the list: when the action rejects an operator, parse the chunk
   again with that token replaced by one the grammar never accepts, and take the expected list
   of the error that gives, naming `::` where it names `"op"`. No token changes, at the price of
   a second parse on the error path and a rule in the driver that the state is known to be a
   cons state. It does not help the third row.

**Acceptance:** for `1 + 2 ->` the unexpected-token note lists `->` and `::`, and for
`Foo ++ y ->` it lists what begins an expression with `::` and no `"op"` (the terminal, which
the note words "an operator"); `only_a_double_colon_is_a_cons` in
`crates/zelkova-syntax/tests/parser/patterns.rs`, which pins the empty list as a known gap
today, asserts those lists instead on the raw `expected`, and is mutation-checked. `cargo test --workspace`,
`cargo clippy --workspace --all-features --all-targets -- -D warnings`,
`cargo run -- compile std/core` and `cargo run -- test std/core` stay green.
