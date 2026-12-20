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
    let file = SimpleFile::new(
        "test".to_owned(),
        format!("module Main exposing (..)\n\n{body}"),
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
        rejection_notes("f : (Int, Int, Int, Int)\nf = 1\n"),
        vec!["we were expecting one of the following tokens: `=>`".to_owned()]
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
        rejection_notes("type alias Pair = Int\n"),
        vec!["we were expecting one of the following tokens: an uppercase name".to_owned()]
    );
}

/// `ERR-32`: the start of an expression lists every class and the keywords that can begin
/// one, each in the user's words, with no Rust quoting around the list. The list is not
/// shortened.
/// Mutation-checked by changing the `"lo_ident"`, `"integer"` or `"accessor dot"` arm.
#[test]
fn the_start_of_an_expression_is_listed_in_the_users_words() {
    assert_eq!(
        rejection_notes("f =\n"),
        vec![
            "we were expecting one of the following tokens: a lowercase name, an uppercase \
             name, an integer, a decimal number, a character literal, a string literal, `(`, \
             `{`, `[`, the `.` of an accessor, `-`, `case`, `if`, `let`, `left`, `right`, \
             `non`, `foreign`, `unsafe`, `where`, `derived`"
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

/// `ERR-32`: no diagnostic names a terminal of the grammar's `extern` block, whichever of
/// the several errors a source gets, the end of the file included where the layout pass leaves one.
#[test]
fn no_diagnostic_names_a_grammar_terminal() {
    for body in [
        "f = 1 }\n",
        "f =\n",
        "f = case x of\n",
        "f : (Int, Int, Int, Int)\nf = 1\n",
        "type alias Pair = Int\n",
        "f = (1 2\n",
        "f = if x then",
        "f = (",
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
