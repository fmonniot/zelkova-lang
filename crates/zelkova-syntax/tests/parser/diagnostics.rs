//! The text of the diagnostics a tokenizer error renders as, where the wording is a claim
//! about the language that a later change to the language could leave stale.
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser::{self, Error};

/// `ERR-25`: the note on an integer that is too large says that a literal must fit in a
/// 64-bit signed integer, and states no other range — `Int` is 64-bit on every target, so
/// a second width in the same diagnostic is a contradiction.
#[test]
fn integer_overflow_note_states_only_the_64_bit_rule() {
    let file = SimpleFile::new(
        "test".to_owned(),
        "module Example exposing (f)\n\nf = 99999999999999999999\n".to_owned(),
    );

    let err = match parser::parse(&file) {
        Ok(module) => panic!(
            "expected an overflow error, but parsing succeeded: {:?}",
            module
        ),
        Err(err) => err,
    };
    assert!(
        matches!(err, Error::Tokenizer(_)),
        "expected a tokenizer error, got {:?}",
        err
    );

    assert_eq!(
        err.diagnostic(()).notes,
        vec!["an integer literal must fit in a 64-bit signed integer".to_owned()]
    );
}

/// The notes of the diagnostic `body` is rejected with, once it has a module header.
fn rejection_notes(body: &str) -> Vec<String> {
    rejection_notes_under("module", body)
}

/// [`rejection_notes`], in a module whose header starts with `header`: `module`, or
/// `module foreign` for a facade.
fn rejection_notes_under(header: &str, body: &str) -> Vec<String> {
    let file = SimpleFile::new(
        "test".to_owned(),
        format!("{header} Main exposing (..)\n\n{body}"),
    );

    match parser::parse(&file) {
        Ok(module) => panic!("expected a syntax error, got {:?}", module),
        Err(error @ Error::UnexpectedToken { .. }) => error.diagnostic(()).notes,
        Err(other) => panic!("expected an unexpected token, got {:?}", other),
    }
}

/// `ERR-32`: a symbol the parser expected is quoted as written, as the grammar spells it.
/// Mutation-checked by giving `Token::describe_terminal` a `"=>"` arm that words it
/// differently: the note no longer reads `=>`.
#[test]
fn an_expected_symbol_is_quoted_as_written() {
    assert_eq!(
        rejection_notes("f : Int |\n"),
        vec![
            "we were expecting one of the following tokens: the end of the block, `=>`".to_owned()
        ]
    );
    assert_eq!(
        rejection_notes("f = (1 2\n"),
        vec!["we were expecting one of the following tokens: `)`, `,`".to_owned()]
    );
}

/// `ERR-32`: a keyword the parser expected is quoted as written.
/// Mutation-checked by giving `Token::describe_terminal` a `"then"` arm that words it
/// differently.
#[test]
fn an_expected_keyword_is_quoted_as_written() {
    assert_eq!(
        rejection_notes("f = if x 1 else 2\n"),
        vec!["we were expecting one of the following tokens: `then`".to_owned()]
    );
}

/// `ERR-32`: a class of token is described, not named by the grammar's terminal: a type
/// name wanted where `alias` stands is "an uppercase name", not `up_ident`.
/// Mutation-checked by changing the `"up_ident"` arm of `Token::describe_terminal`.
#[test]
fn an_expected_class_of_token_is_described() {
    assert_eq!(
        rejection_notes("import alias\n"),
        vec!["we were expecting one of the following tokens: an uppercase name".to_owned()]
    );
}

/// `ERR-32`: the start of an expression lists every class and the keywords that can begin
/// one, each in the user's words, with no Rust quoting around the list. The list is not
/// shortened, but for the soft keywords, which "a lowercase name" already covers
/// (`ERR-40`).
/// Mutation-checked by changing the `"lo_ident"`, `"integer"` or `"accessor dot"` arm.
#[test]
fn the_start_of_an_expression_is_listed_in_the_users_words() {
    assert_eq!(
        rejection_notes("f =\n"),
        vec![
            "we were expecting one of the following tokens: a lowercase name, an uppercase \
             name, an integer, a decimal number, a character literal, a string literal, `(`, \
             `{`, `[`, a `.name` accessor, `\\`, `-`, `case`, `if`, `let`"
                .to_owned()
        ]
    );
}

/// `ERR-32`: a layout token the parser expected reads as `Token`'s `Display` words it,
/// not as `close block`.
/// Mutation-checked by changing the `"close block"` arm of `Token::describe_terminal`.
#[test]
fn an_expected_layout_token_is_described_not_named() {
    assert_eq!(
        rejection_notes("f = 1 }\n"),
        vec!["we were expecting one of the following tokens: the end of the block".to_owned()]
    );
}

/// `ERR-32`: an operator the parser would take, and the closing `)` of the parenthesis a
/// `(` opens, are worded in the user's terms, as is the start of an expression.
/// Mutation-checked by changing the `"op"` arm of `Token::describe_terminal`.
#[test]
fn an_expected_operator_is_described_not_named() {
    assert_eq!(
        rejection_notes("f = (\n"),
        vec![
            "we were expecting one of the following tokens: a lowercase name, an uppercase \
             name, an integer, a decimal number, a character literal, a string literal, an \
             operator, `(`, `)`, `{`, `[`, a `.name` accessor, `\\`, `-`, `case`, `if`, `let`"
                .to_owned()
        ]
    );
}

/// `ERR-32`: a `let` with nothing under it is told it wanted an indented block, not
/// `open block`.
/// Mutation-checked by changing the `"open block"` arm of `Token::describe_terminal`.
#[test]
fn an_expected_block_start_is_described_not_named() {
    assert_eq!(
        rejection_notes("f = let\n"),
        vec![
            "we were expecting one of the following tokens: the start of an indented block"
                .to_owned()
        ]
    );
}

/// `ERR-32`: the `.` that opens a field access or a qualified name and the `.` that opens an
/// accessor are two entries a user can tell apart by what follows each. An operand's `in` is
/// where both are accepted.
/// Mutation-checked by changing the `"."` or the `"accessor dot"` arm of
/// `Token::describe_terminal`.
#[test]
fn the_two_dots_an_expression_accepts_are_worded_apart() {
    let notes = rejection_notes("f = 1 in\n");
    assert_eq!(notes.len(), 1);
    assert!(
        notes[0].contains("`(`, `{`, `[`, `.` followed by a name, a `.name` accessor, `-`"),
        "{}",
        notes[0]
    );
}

/// `ERR-32`: no diagnostic names a terminal of the grammar's `extern` block, whichever of
/// the several errors a source gets. No source here reaches `Error::UnexpectedEOF`: an
/// unfinished `if` or `(` comes back from `parse` as an unexpected `close block`. That
/// variant's wording is covered only by the unit test in `error.rs`.
#[test]
fn no_diagnostic_names_a_grammar_terminal() {
    for body in [
        "f = 1 }\n",
        "f =\n",
        "f = case x of\n",
        "f : (Int, Int, Int, Int)\nf = 1\n",
        "type pair = Int\n",
        "f = (1 2\n",
        "f = if x then",
        "f = (",
        "f = let\n",
        "f = 1 in\n",
    ] {
        let file = SimpleFile::new(
            "test".to_owned(),
            format!("module Main exposing (..)\n\n{body}"),
        );
        let error = parser::parse(&file).expect_err("the source is rejected");
        let diagnostic = error.diagnostic(());
        let text = format!("{} {}", diagnostic.message, diagnostic.notes.join(" "));
        for terminal in [
            "lo_ident",
            "up_ident",
            "accessor dot",
            "close block",
            "open block",
        ] {
            assert!(
                !text.contains(terminal),
                "{body:?} names `{terminal}`: {text}"
            );
        }
        assert!(!text.contains('"'), "{body:?} is Debug-quoted: {text}");
    }
}

/// `ERR-40`: a soft keyword is an ordinary lowercase name wherever a name may begin, so a
/// list that holds "a lowercase name" does not repeat the seven words bare beside it, at
/// the start of a type or a pattern.
/// Mutation-checked by making `describe_expected` keep every terminal: each of these lists
/// then ends in the seven words.
#[test]
fn soft_keywords_are_not_listed_beside_a_lowercase_name() {
    let after_a_name = "we were expecting one of the following tokens: a lowercase name, ";
    assert_eq!(
        rejection_notes("type T =\n"),
        vec![format!("{after_a_name}an uppercase name, `(`, `{{`")]
    );
    assert_eq!(
        rejection_notes("f : Int ->\n"),
        vec![format!("{after_a_name}an uppercase name, `(`, `{{`")]
    );
}

/// `ERR-41`: where a soft keyword is a keyword beside being a name, the list names it next
/// to "a lowercase name": `derived` at a class member and at the first line of an instance
/// body, and `where` after a class or instance head whose last type may take one more
/// argument. A token that is rejected anywhere else in those bodies lists no keyword, since
/// `derived` is only a name there.
/// Mutation-checked by having `naming_the_keywords` return its argument (every row that
/// lists a word goes red), by dropping `derived` or `where` from the words it asks about
/// (its rows go red), and by keeping each asked word without comparing it (the rows
/// that list no keyword go red).
#[test]
fn a_keyword_is_listed_beside_a_lowercase_name_where_it_is_one() {
    for (body, listed) in [
        // Where a member begins, first or not.
        ("class Eq a where\n  1\n", "a lowercase name, `derived`"),
        (
            "class Eq a where\n  eq : a\n  1\n",
            "a lowercase name, `derived`",
        ),
        // `derived` is written already: what follows is the member's name, or the `:` of a
        // member called `derived`.
        ("class Eq a where\n  derived 1\n", "a lowercase name, `:`"),
        // A binding of a derivation.
        (
            "class Eq a where\n  derived eq\n    1\n",
            "a lowercase name",
        ),
        (
            "instance Eq (Box a) where\n  1\n",
            "a lowercase name, `derived`",
        ),
        // A body that has a binding is no longer one that can be `derived`.
        (
            "instance Eq (Box a) where\n  eq = 1\n  1\n",
            "a lowercase name",
        ),
        (
            "class Eq a 1\n",
            "a lowercase name, an uppercase name, `(`, `{`, `->`, `=>`, `where`",
        ),
        (
            "instance Eq (Box a) 1\n",
            "a lowercase name, an uppercase name, `(`, `{`, `->`, `=>`, `where`",
        ),
        // Inside the head's parentheses, and in a union's parameters, `where` is no keyword.
        (
            "instance Eq (1\n",
            "a lowercase name, an uppercase name, `(`, `)`, `{`",
        ),
        ("type T a )\n", "a lowercase name, `=`"),
    ] {
        for header in ["module", "module foreign"] {
            assert_eq!(
                rejection_notes_under(header, body),
                vec![format!(
                    "we were expecting one of the following tokens: {listed}"
                )],
                "{header}: {body:?}"
            );
        }
    }
}

/// `ERR-41`: `unsafe` is listed where a declaration of a facade begins, and nowhere else: an
/// ordinary module, a class or instance body, a `let` and an expression all take the word,
/// but only as a name or to reject it. The facade's header chunk is one row, since the
/// tokens before a module's first declaration are parsed with the header, and a declaration
/// after another is the next.
/// Mutation-checked by dropping `in_facade` from `naming_the_keywords`'s condition (the
/// ordinary module goes red), by dropping the `infix` half of it (the `let` and the
/// expression go red), and by dropping the `unsafe` branch (the facade goes red).
#[test]
fn unsafe_is_listed_only_where_a_facade_declares() {
    let declaration = "a lowercase name, `type`, `infix`, `class`, `instance`";
    let pattern = "a lowercase name, an uppercase name, an integer, a decimal number, a \
                   character literal, a string literal, `(`, `{`, `[`, `_`";
    let expression = "a lowercase name, an uppercase name, an integer, a decimal number, a \
                      character literal, a string literal, `(`, `{`, `[`, a `.name` accessor, \
                      `\\`, `-`, `case`, `if`, `let`";
    let in_a_facade = format!("{declaration}, `unsafe`");

    for (header, body, listed) in [
        ("module", "1\n", declaration),
        ("module", "type T = A\n1\n", declaration),
        ("module foreign", "1\n", in_a_facade.as_str()),
        ("module foreign", "type T = A\n1\n", in_a_facade.as_str()),
        ("module foreign", "f = let )\n", pattern),
        ("module foreign", "f =\n", expression),
        ("module", "f = let )\n", pattern),
        ("module", "f =\n", expression),
    ] {
        assert_eq!(
            rejection_notes_under(header, body),
            vec![format!(
                "we were expecting one of the following tokens: {listed}"
            )],
            "{header}: {body:?}"
        );
    }
}

/// `ERR-40`: where the grammar reads a soft keyword only as a keyword, the list has no
/// "a lowercase name" for it to hide behind and it stays listed: an `infix` declaration's
/// associativity, the `foreign` of a module header, and the `where` that ends a class's
/// head.
/// Mutation-checked by making `describe_expected` drop the soft keywords whether or not
/// `lo_ident` is listed: all three lists then lose their words.
#[test]
fn a_soft_keyword_the_grammar_reads_only_as_a_keyword_stays_listed() {
    assert_eq!(
        rejection_notes("infix 5\n"),
        vec!["we were expecting one of the following tokens: `left`, `right`, `non`".to_owned()]
    );
    assert_eq!(
        rejection_notes("class Eq a\n"),
        vec!["we were expecting one of the following tokens: `where`".to_owned()]
    );

    let file = SimpleFile::new("test".to_owned(), "module \n".to_owned());
    let notes = match parser::parse(&file) {
        Err(error @ Error::UnexpectedToken { .. }) => error.diagnostic(()).notes,
        other => panic!("expected an unexpected token, got {other:?}"),
    };
    assert_eq!(
        notes,
        vec![
            "we were expecting one of the following tokens: an uppercase name, `foreign`"
                .to_owned()
        ]
    );
}
