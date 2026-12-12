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
