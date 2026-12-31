//! Layout rules checked through `parser::parse`.
//!
//! `BUG-10`: a `case` branch level with, or left of, the `case` keyword must be
//! rejected. `docs/spec/layout.md`'s *The first branch fixes the column for
//! all of them* section states the rule; these tests pin the two examples it
//! gives of violations, plus the shape the rule must *not* claim, running each
//! source through `parser::parse` (tokenizer + layout + grammar) the way the
//! compiler actually does.
//!
//! `NodeSpan`'s `PartialEq` is blind (see its doc comment and
//! `CLAUDE.md`'s *Standing invariants*), so a whole-value comparison on the
//! error would prove nothing about *where* it points. The violation tests
//! assert on the offending token and on the rendered diagnostic's primary
//! label range, which is built from real byte offsets.
//!
//! The tests at the end pin *Top-level declarations* from the same chapter: a
//! declaration whose first token is not in column 1 continues the one above,
//! and when that one was already complete the error names the indentation. A
//! file whose first token is not in column 1 is refused for that.
use super::support::*;
use codespan_reporting::files::SimpleFile;
use zelkova_syntax::parser;
use zelkova_syntax::parser::Error;
use zelkova_syntax::parser::layout::LayoutError;
use zelkova_syntax::parser::tokenizer::Token;

/// Assert that `source` is rejected by the layout pass, and that the caret
/// lands on the *last* `On ->` in it — the offending branch pattern. (The
/// fixtures below also contain an `On` in a type declaration, which is why
/// this looks for the last occurrence rather than the first.)
fn assert_branch_rejected(source: &str, description: &str) {
    let (error, range) = layout_error(source);

    let LayoutError::LayoutError { token, .. } = error else {
        panic!(
            "{}: expected an offside violation, got {:?}",
            description, error
        );
    };
    assert_eq!(
        token.value,
        Token::UpperIdentifier("On".to_string()),
        "{}: the error must blame the branch pattern",
        description
    );

    let expected_start = source.rfind("On ->").expect("fixture must contain `On ->`");
    assert_eq!(
        range,
        expected_start..expected_start + "On".len(),
        "{}: the caret must sit on the offending branch pattern",
        description
    );
}

/// The two rejected shapes: a branch level with `case` reads as belonging to
/// the enclosing declaration rather than to the `case … of`, and a branch
/// *left* of `case` is the worse variant of the same mistake.
///
/// Verified to fail by reverting the fix — restoring the unchecked-first-token
/// behaviour in `crates/zelkova-syntax/src/parser/layout.rs` — which turns both sources
/// into `Ok(_)` and panics inside `layout_error`.
#[test]
fn a_branch_not_strictly_right_of_case_is_rejected() {
    assert_branch_rejected(
        indoc::indoc! {"
            module Example exposing (describe)

            type Flag
              = On
              | Off

            describe f =
              case f of
              On -> 1
              Off -> 0
        "},
        "branch level with `case`",
    );

    assert_branch_rejected(
        indoc::indoc! {"
            module Example exposing (describe)

            type Flag
              = On
              | Off

            describe f =
                case f of
              On -> 1
              Off -> 0
        "},
        "branch left of `case`",
    );
}

/// A `case … of` with no branches at all is a *grammar* error, not a layout
/// one: the token that follows is a new top level declaration, so blaming it
/// for a misindented branch would point the caret and the advice at the wrong
/// thing. The BUG-10 check therefore only fires on a token which was not
/// already going to close the branch block.
///
/// Verified to fail by dropping the `column > offside.indent` guard from that
/// check in `crates/zelkova-syntax/src/parser/layout.rs`: this then reports
/// `Error::Layout` against `other` instead.
#[test]
fn an_empty_case_block_is_left_to_the_grammar() {
    let source = indoc::indoc! {"
        module Example exposing (describe)

        describe f =
          case f of
        other = 1
    "};

    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    match parser::parse(&file) {
        Err(Error::UnexpectedToken { token, .. }) => {
            assert_eq!(token.value, Token::CloseBlock)
        }
        other => panic!(
            "expected the grammar to reject the branchless `case`, got {:?}",
            other.map(|_| "Ok(_)")
        ),
    }
}

/// Assert that `source` is rejected as an indented top-level declaration,
/// blaming `blamed` — the first token of the indented line, found as the last
/// occurrence of `blamed_text` in `source` — read as a continuation of the
/// declaration that began on `declaration_line`.
fn assert_indented_declaration(
    source: &str,
    blamed: Token,
    blamed_text: &str,
    declaration_line: usize,
    description: &str,
) {
    let (error, range) = layout_error(source);

    let LayoutError::IndentedDeclaration {
        token,
        declaration_line: line,
    } = error
    else {
        panic!(
            "{}: expected an indented declaration, got {:?}",
            description, error
        );
    };
    assert_eq!(
        token.value, blamed,
        "{}: the error must blame the indented line's first token",
        description
    );
    assert_eq!(line, declaration_line, "{}", description);

    let expected_start = source
        .rfind(blamed_text)
        .expect("fixture must contain the blamed text");
    let name_length = blamed_text.split(' ').next().map_or(0, |name| name.len());
    assert_eq!(
        range,
        expected_start..expected_start + name_length,
        "{}: the caret must sit on the indented line's first token",
        description
    );
}

/// Assert that `source` is rejected by the grammar itself, with its
/// `UnexpectedToken` on `rejected`, and hand back the tokens it expected.
fn assert_left_to_the_grammar(source: &str, rejected: Token, description: &str) -> Vec<String> {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    match parser::parse(&file) {
        Err(Error::UnexpectedToken {
            token, expected, ..
        }) => {
            assert_eq!(token.value, rejected, "{}", description);
            expected
        }
        other => panic!(
            "{}: expected the grammar's error on {:?}, got {:?}",
            description,
            rejected,
            other.map(|_| "Ok(_)")
        ),
    }
}

fn f() -> Token {
    Token::LowerIdentifier("f".to_string())
}

fn g() -> Token {
    Token::LowerIdentifier("g".to_string())
}

/// A top-level declaration whose first token is not in column 1 continues
/// the declaration above it. After a complete module header nothing can
/// continue it, and the error says the line is indented instead of reporting
/// the grammar's `UnexpectedToken` against `f`. The three sources put `f` off
/// column 1 by leading spaces, by a comment before it, and by a comment
/// before it with the body on the next line.
///
/// Verified to fail by making `Layout::explain` return its argument
/// unchanged: all three then come back as `Error::UnexpectedToken` on `f`,
/// expecting `close block`, and `layout_error` panics.
#[test]
fn a_declaration_not_in_column_1_after_a_complete_one_is_an_indentation_error() {
    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (f)

              f = 1
        "},
        f(),
        "f =",
        1,
        "declaration indented by two spaces",
    );

    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (f)

            {- a note -} f = 1
        "},
        f(),
        "f =",
        1,
        "declaration after a block comment",
    );

    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (f)

            {- a note -} f =
              1
        "},
        f(),
        "f =",
        1,
        "declaration after a block comment, body on the next line",
    );
}

/// After a declaration whose last expression or type takes arguments, the
/// grammar reads an indented line's first name as one more argument, and
/// stops only at the line's `=` or `:`. That is still an indented
/// declaration, and is reported as one, blaming the line's first token.
///
/// Verified to fail by dropping the `rejects_sign_on_the_same_line` arm from
/// `Layout::explain`: all four then come back as `Error::UnexpectedToken` on
/// `=` or `:`, and `layout_error` panics.
#[test]
fn a_declaration_indented_after_one_that_takes_arguments_is_an_indentation_error() {
    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (..)

            f = 1

              g = 2
        "},
        g(),
        "g =",
        3,
        "definition after a definition",
    );

    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (..)

            f : Int

              f = 1
        "},
        f(),
        "f =",
        3,
        "definition after an annotation",
    );

    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (..)

            type T = A

              g = 1
        "},
        g(),
        "g =",
        3,
        "definition after a type declaration",
    );

    assert_indented_declaration(
        indoc::indoc! {"
            module Example exposing (..)

            f = 1

              g : Int
        "},
        g(),
        "g :",
        3,
        "annotation after a definition",
    );
}

/// A line whose `=` is rejected is not an indented declaration when the
/// declaration above was still waiting for its body: `f =` followed by
/// `  g x = 1` is a definition missing its body or a stray `=`, and the
/// grammar's error on `=` is the accurate one.
///
/// Verified to fail by making the `complete_before` closure `parse_chunk`
/// passes to `Layout::explain` return `true`: `g` is then reported as an
/// `IndentedDeclaration`.
#[test]
fn an_indented_line_after_an_incomplete_declaration_keeps_the_grammar_error() {
    assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            f =
              g x = 1
        "},
        Token::Equal,
        "a definition with no body before an indented one",
    );
}

/// An indented line that no declaration could start with is a typo inside
/// the declaration above, and keeps the grammar's error with its list of
/// expected tokens. For `import Foo` followed by `  (bar)` that list names
/// the missing `exposing`.
///
/// Verified to fail by dropping the `can_start_declaration` condition from
/// `Layout::explain`: each source is then reported as an
/// `IndentedDeclaration`.
#[test]
fn an_indented_line_no_declaration_starts_with_keeps_the_grammar_error() {
    let expected = assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            import Foo
              (bar)
        "},
        Token::LPar,
        "an import missing `exposing`",
    );
    assert!(
        expected.iter().any(|e| e == "exposing") && expected.iter().any(|e| e == "as"),
        "the grammar's hint must survive, got {:?}",
        expected
    );

    assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            f =
              1
              )
        "},
        Token::RPar,
        "a stray parenthesis on its own line",
    );

    assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            f x =
              if x then 1 else 2
              then 3
        "},
        Token::Then,
        "a stray `then` on its own line",
    );
}

/// Only the first token on a line is recorded as the start of a continuation
/// line. A name the grammar rejects in the middle of an indented line is an
/// ordinary syntax error.
///
/// Verified to fail by replacing the `self.line_start … == Some(start.absolute)`
/// condition in `Layout::handle_next_token` with `true`: `f` is then recorded
/// as a line's first token and reported as an `IndentedDeclaration`.
#[test]
fn a_name_rejected_in_the_middle_of_an_indented_line_keeps_the_grammar_error() {
    assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            import Foo
              exposing (bar) f
        "},
        f(),
        "a name after an import's exposing list",
    );

    assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (..)

            f =
              1 )
        "},
        Token::RPar,
        "a stray parenthesis at the end of a line",
    );
}

/// The rendered diagnostic names the indentation and the column rule. Its
/// wording is pinned verbatim, because it is the whole of what the fix
/// changes for the reader.
///
/// Verified to fail by making `Layout::explain` return its argument
/// unchanged (the message is then the grammar's "unexpected token").
#[test]
fn an_indented_declaration_diagnostic_names_the_indentation() {
    let source = indoc::indoc! {"
        module Example exposing (f)

          f = 1
    "};
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    let error = match parser::parse(&file) {
        Err(error) => error,
        Ok(_) => panic!("expected the indented declaration to be rejected"),
    };
    let diagnostic = error.diagnostic(());

    assert_eq!(
        diagnostic.message,
        "this line is indented, so it continues the declaration above it"
    );
    assert_eq!(
        diagnostic.labels[0].message,
        "this token starts at column 3, so it is read as part of the declaration on line 1, \
         which was already complete"
    );
    assert_eq!(
        diagnostic.notes,
        vec![
            "a top-level declaration begins in column 1; move this line there if it starts a \
             new declaration"
                .to_string()
        ]
    );
}

/// An indented line that continues a declaration the grammar can still
/// extend is ordinary source and parses. The layout pass records every such
/// line, so this guards against that record turning into a rejection.
///
/// A guard, not a regression test: it passes against the code before the
/// fix too. Verified to go red by making `Layout::handle_next_token` return
/// an error wherever it records `top_level_continuation`.
#[test]
fn an_indented_continuation_line_still_parses() {
    let source = indoc::indoc! {"
        module Example
          exposing
            (f)

        f x =
          x
    "};
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    if let Err(error) = parser::parse(&file) {
        panic!("expected the continuation lines to parse, got {:?}", error);
    }
}

/// A file whose first token is not in column 1 is refused as
/// [`LayoutError::LeadingIndentation`], and the caret sits on that token on the
/// first line, not on the second declaration, which is where the grammar tripped
/// before the rule was checked (`docs/spec/layout.md`, *A file starts at column 1*).
/// The message names the column, not whitespace, since a comment can be what precedes
/// the token (see the test after next).
///
/// Verified to fail by deleting the `start.column != 1` guard in
/// `Layout::open_top_level_declaration`: the source is then rejected as an
/// `UnexpectedToken` on `f`, on line 3, and `layout_error` panics on it.
#[test]
fn a_file_indented_as_a_whole_is_refused_at_its_first_token() {
    // Not `indoc!`: it would strip the leading indentation this is about.
    let source = "  module Example exposing (f)\n\n  f x =\n    1\n";
    let (error, range) = layout_error(source);

    let LayoutError::LeadingIndentation { token } = error else {
        panic!("expected leading indentation, got {:?}", error);
    };
    assert_eq!(token.value, Token::Module);
    assert_eq!((token.span.start.line, token.span.start.column), (1, 3));
    assert_eq!(range, 2..8, "the caret must sit on `module`, on line 1");

    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let diagnostic = parser::parse(&file).unwrap_err().diagnostic(());
    assert!(
        diagnostic.message.contains("column 1"),
        "the message must name column 1, got {:?}",
        diagnostic.message
    );
}

/// The rule is about the file's first *token*: blank lines and comments before an
/// indented `module` change the line it is on, not the verdict, and the caret
/// follows the token.
///
/// Verified to fail with the test above: the same guard.
#[test]
fn an_indented_first_token_after_a_comment_is_refused_where_it_stands() {
    let source = "-- header\n\n    module Example exposing (..)\n";
    let (error, range) = layout_error(source);

    let LayoutError::LeadingIndentation { token } = error else {
        panic!("expected leading indentation, got {:?}", error);
    };
    assert_eq!((token.span.start.line, token.span.start.column), (3, 5));
    assert_eq!(range, 15..21, "the caret must sit on `module`, on line 3");
}

/// The rule is about the first token's column, so a block comment on the line of
/// `module` is refused too, and the message must not call that comment whitespace.
///
/// Verified to fail by putting "leading whitespace" back into the diagnostic's
/// message: the second assertion then fails.
#[test]
fn a_first_token_after_a_comment_on_its_line_is_refused_without_calling_it_whitespace() {
    let source = "{- c -} module Example exposing (f)\n";
    let (error, range) = layout_error(source);

    let LayoutError::LeadingIndentation { token } = error else {
        panic!("expected leading indentation, got {:?}", error);
    };
    assert_eq!((token.span.start.line, token.span.start.column), (1, 9));
    assert_eq!(range, 8..14, "the caret must sit on `module`");

    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let diagnostic = parser::parse(&file).unwrap_err().diagnostic(());
    assert!(
        !diagnostic.message.contains("whitespace"),
        "a comment is not whitespace, got {:?}",
        diagnostic.message
    );
}

/// A first token in column 1 is not refused, so the rule fires on indentation and
/// not on every file; `module` after a comment is the case the shared bootstrap is
/// most likely to get wrong.
///
/// Verified to fail by making the guard in `Layout::open_top_level_declaration`
/// `start.column != 0`: the source is then refused as leading indentation.
#[test]
fn a_first_token_in_column_one_is_not_refused() {
    let source = "-- header\nmodule Example exposing (f)\n\nf x =\n  1\n";
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    if let Err(error) = parser::parse(&file) {
        panic!("expected the file to parse, got {:?}", error);
    }
}

/// An indented line the grammar rejects while the declaration above is still
/// incomplete is an ordinary syntax error, and stays the grammar's: after
/// `x +` the declaration cannot end, so the line is not a finished
/// declaration's continuation, even though `type` could start one.
///
/// Verified to fail by dropping the `expected.iter().any(|e| e == "close
/// block")` guard from `Layout::explain`: `type` is then reported as an
/// `IndentedDeclaration`.
#[test]
fn an_indented_line_inside_an_incomplete_declaration_is_left_to_the_grammar() {
    let expected = assert_left_to_the_grammar(
        indoc::indoc! {"
            module Example exposing (f)

            f x =
              x +
              type T = A
        "},
        Token::Type,
        "a declaration keyword after a dangling operator",
    );
    assert!(!expected.iter().any(|e| e == "close block"));
}

// `LANG-38`: the members of a class or an instance each get a block.

/// The layout pass's output for `source`, with each block token written `{` and `}` and
/// every other token as the grammar names it, so a test reads the stream as one string.
///
/// The chunk is the whole source, which is right for the single declaration these tests
/// run.
fn layout_stream(source: &str) -> String {
    use zelkova_syntax::position::Position;

    let line = source.matches('\n').count() + 1;
    let column = source.len() - source.rfind('\n').unwrap_or(0);
    let end = Position::new(source.len(), column, line);
    let tokens = parser::tokenizer::make_tokenizer(source).map(|token| token.map_err(Error::from));

    parser::layout::layout(tokens, end)
        .map(|item| match item.expect("the source lays out").1 {
            Token::OpenBlock => "{".to_string(),
            Token::CloseBlock => "}".to_string(),
            Token::LowerIdentifier(name) | Token::UpperIdentifier(name) => name,
            Token::Colon => ":".to_string(),
            Token::Arrow => "->".to_string(),
            Token::Equal => "=".to_string(),
            Token::FatArrow => "=>".to_string(),
            Token::Class => "class".to_string(),
            Token::Instance => "instance".to_string(),
            Token::Where => "where".to_string(),
            Token::Derived => "derived".to_string(),
            other => format!("{:?}", other),
        })
        .collect::<Vec<_>>()
        .join(" ")
}

/// Each member of a class body is its own block, inside the declaration's own: `Order lt`
/// is a valid type application, so without the block the first member's type would take the
/// second member's name.
///
/// Verified to fail by removing the `(Token::Where, Context::TopLevelDeclaration)` arm of
/// `Layout::handle_next_token`: the members then share the declaration's one block.
#[test]
fn a_class_body_has_a_block_per_member() {
    let stream = layout_stream(indoc::indoc! {"
        class Comparable a where
          compare : a -> a -> Order
          lt : a -> a -> Bool
    "});

    assert_eq!(
        stream,
        "{ class Comparable a where \
         { compare : a -> a -> Order } \
         { lt : a -> a -> Bool } }"
    );
}

/// A derivation is a member whose own body is a block per binding, inside the member's.
///
/// Verified to fail by removing the `derived_follows` branch in `Layout::handle_next_token`:
/// the bindings then share the derivation's block.
#[test]
fn a_derivation_has_a_block_per_binding_inside_its_members() {
    let stream = layout_stream(indoc::indoc! {"
        class Comparable a where
          compare : a -> a -> Order
          derived compare
            matched = EQ
            differed i j =
              compare i j
          lt : a -> a -> Bool
    "});

    assert_eq!(
        stream,
        "{ class Comparable a where \
         { compare : a -> a -> Order } \
         { derived compare \
         { matched = EQ } \
         { differed i j = compare i j } } \
         { lt : a -> a -> Bool } }"
    );
}

#[test]
fn an_instance_body_has_a_block_per_binding() {
    let stream = layout_stream(indoc::indoc! {"
        instance Comparable Colour where
          compare a b =
            EQ
          lt a b =
            False
    "});

    assert_eq!(
        stream,
        "{ instance Comparable Colour where \
         { compare a b = EQ } \
         { lt a b = False } }"
    );
}

/// `derived` on its own line of an instance is a block of its own.
#[test]
fn the_request_to_derive_is_a_block_of_its_own() {
    let stream = layout_stream(indoc::indoc! {"
        instance Eq a => Eq (Box a) where
          derived
    "});

    assert_eq!(
        stream,
        "{ instance Eq a => Eq LPar Box a RPar where { derived } }"
    );
}

/// A `where` that no class or instance head is waiting for is an ordinary name, and opens
/// nothing.
///
/// Verified to fail by dropping the `if self.awaiting_where` guard: the `where` of `f`'s
/// parameter list is then followed by a block of members.
#[test]
fn a_where_outside_a_head_opens_no_block() {
    assert_eq!(layout_stream("f where = where\n"), "{ f where = where }");
}

/// A member left of the first member's column, and still indented, is reported as a member
/// off its column. It is not a top-level declaration that was indented by mistake.
///
/// Verified to fail by dropping the `MisalignedMember` check in `Layout::members_step`: the
/// line is then reported as `IndentedDeclaration`, once the list is popped and the
/// declaration is the innermost context.
#[test]
fn a_member_left_of_its_siblings_is_a_misaligned_member() {
    for (source, line_of_member) in [
        (
            "module Example exposing ()\n\nclass C a where\n    m : a -> Int\n  n : a -> Int\n",
            "n",
        ),
        (
            "module Example exposing ()\n\ninstance C A where\n    m a =\n      1\n  n a =\n      2\n",
            "n",
        ),
    ] {
        let (error, range) = layout_error(source);

        let LayoutError::MisalignedMember {
            token,
            member_column,
        } = error
        else {
            panic!("{}: expected a misaligned member, got {:?}", source, error);
        };
        assert_eq!(member_column, 5, "{}", source);
        assert_eq!(token.start().column, 3, "{}", source);
        let start = source.rfind(&format!("\n  {}", line_of_member)).unwrap() + 3;
        assert_eq!(range, start..start + 1, "{}", source);
    }
}

/// The first member starts a line of its own, indented past the declaration.
///
/// Verified to fail by dropping the `MemberOnOpeningLine` check in `Layout::members_step`.
#[test]
fn the_first_member_is_not_on_the_where_line() {
    for source in [
        "module Example exposing ()\n\nclass C a where m : a -> Int\n",
        "module Example exposing ()\n\ninstance C A where m a = 1\n",
    ] {
        let (error, _) = layout_error(source);

        assert!(
            matches!(error, LayoutError::MemberOnOpeningLine { .. }),
            "{}: {:?}",
            source,
            error
        );
    }
}

/// A `where` that begins its line is refused, whatever the members under it do.
///
/// Verified to fail by dropping the `WhereOnItsOwnLine` check in `Layout::handle_next_token`.
#[test]
fn where_does_not_begin_a_line() {
    for source in [
        "module Example exposing ()\n\nclass C a\n  where\n  m : a -> Int\n",
        "module Example exposing ()\n\nclass C a\n  where\n    m : a -> Int\n",
        "module Example exposing ()\n\ninstance C A\n  where\n    m a = 1\n",
    ] {
        let (error, _) = layout_error(source);

        assert!(
            matches!(error, LayoutError::WhereOnItsOwnLine { .. }),
            "{}: {:?}",
            source,
            error
        );
    }
}

/// A body whose members are on their own lines, and a declaration after it, is untouched.
#[test]
fn a_body_ends_at_column_one() {
    assert_eq!(
        layout_stream("class C a where\n  m : a -> Int\nf = g\n"),
        "{ class C a where { m : a -> Int } } { f = g }"
    );
}

/// The error of `f m =` followed by `body`, which has to be a `MisalignedBranch`: the line it
/// blames, as written from the blamed token on, and the column it says the branches start on.
fn misaligned_branch(body: &str) -> (String, usize) {
    let source = format!("module Example exposing (f)\n\nf m =\n{body}");
    let (error, range) = layout_error(&source);

    let LayoutError::MisalignedBranch {
        token,
        branch_column,
        ..
    } = error
    else {
        panic!("expected a misaligned branch, got {error:?}\n{source}");
    };
    assert_eq!(
        range,
        token.span.start.absolute.0 as usize..token.span.end.absolute.0 as usize
    );

    let line = source[range.start..].lines().next().unwrap();
    (line.to_owned(), branch_column)
}

/// A branch deeper than its siblings is blamed at its first token, whatever its pattern is:
/// one the grammar reads as more of the body above and stops after, at the `->`, or one it
/// stops inside, at a `_` or the `}` of a field pattern.
///
/// Mutation-checked by having `Layout::misaligned_branch` return `None`: every source comes
/// back as the grammar's `UnexpectedToken`. Requiring the rejected token to be the `->`
/// turns the patterns the grammar stops inside red.
#[test]
fn a_branch_right_of_its_siblings_is_blamed_at_its_first_token() {
    for pattern in [
        "B",
        "x",
        "2",
        "_",
        "Just x",
        "Just _",
        "(a, b)",
        "(a, _)",
        "{ name }",
        "{ name = n, age }",
        "[]",
        "[a, b]",
        "[_, b]",
        "first :: rest",
        "Maybe.Just (Just x)",
    ] {
        let line = format!("{pattern} -> 2");

        assert_eq!(
            misaligned_branch(&format!("  case m of\n    A -> 1\n      {line}\n")),
            (line, 5)
        );
    }
}

/// The branch is found wherever its `case` is, and `branch_column` is that `case`'s: the
/// inner of two, one in brackets, one in a `let` binding, one with a lambda as the branch
/// above. The body above it may itself be several lines, unfinished, or missing.
///
/// Mutation-checked by having `Layout::misaligned_branch` return `None` for each of the two
/// errors it reads: the source with the lambda needs the one arm and the rest the other. The
/// two sources in brackets go red when no line is recorded while any bracket is open.
#[test]
fn a_misaligned_branch_is_found_in_any_case() {
    for (body, line, column) in [
        (
            "  case m of\n    A ->\n      case m of\n        X -> 1\n          Y -> 2\n    B -> 3\n",
            "Y -> 2",
            9,
        ),
        (
            "  case m of\n    A ->\n      case m of\n        X -> 1\n    B -> 2\n      C -> 3\n",
            "C -> 3",
            5,
        ),
        ("  (case m of\n    A -> 1\n      B -> 2)\n", "B -> 2)", 5),
        (
            "  g [ 1, case m of\n          A -> 1\n            B -> 2 ]\n",
            "B -> 2 ]",
            11,
        ),
        (
            "  let\n    x =\n      case m of\n        A -> 1\n          B -> 2\n  in\n  x\n",
            "B -> 2",
            9,
        ),
        (
            "  case m of\n    A -> \\x -> x\n      B -> \\x -> 1\n",
            "B -> \\x -> 1",
            5,
        ),
        (
            "  case m of\n    A ->\n      g\n        1\n      B -> 2\n",
            "B -> 2",
            5,
        ),
        ("  case m of\n    A -> 1 +\n      B -> 2\n", "B -> 2", 5),
        ("  case m of\n    A ->\n      B -> 2\n", "B -> 2", 5),
        // A pattern over several lines, inside a bracket it opened.
        (
            "  case m of\n    A -> 1\n      (a,\n      b) -> 2\n",
            "(a,",
            5,
        ),
    ] {
        assert_eq!(misaligned_branch(body), (line.to_owned(), column), "{body}");
    }
}

/// An `->` that no misindented branch explains keeps the grammar's error: a second one on a
/// branch's line, one on a line that does not open with a pattern, one inside a bracket the
/// body opened, one whose pattern is a later line's or may have begun on an earlier one, and
/// one that comes after a mistake elsewhere.
///
/// Mutation-checked in `Layout`: having `branch_arrow` answer with the next `->` whatever
/// comes before it turns the second and third sources red, not looking at `brackets` when the
/// line is recorded the fourth, dropping the bound on `rejected` the fifth, and dropping the
/// `is_written` check the last. In `branch_arrow`, not stopping at a later line turns the
/// sources with a later `->` red, comparing that line with the recorded one alone and not
/// with the branches' column the one with a bracket left open, and not looking above the recorded line those with a
/// pattern begun above.
#[test]
fn an_arrow_that_starts_no_branch_keeps_the_grammar_error() {
    for body in [
        "  case m of\n    A -> 1 -> 2\n",
        "  case m of\n    A -> 1\n      + 2 -> 3\n",
        "  case m of\n    A -> 1\n      -> 3\n",
        "  case m of\n    A -> g (\n      B -> 2)\n",
        "  case m of\n    A -> g\n      B\n    C -> 1 -> 2\n",
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");
        assert_left_to_the_grammar(&source, Token::Arrow, body);
    }

    // The first mistake on the line is the `)`, before any `->`.
    let source = "module Example exposing (f)\n\nf m =\n  case m of\n    A -> 1\n      B ) -> 2\n";
    assert_left_to_the_grammar(source, Token::RPar, source);

    // The next `->` belongs to a later branch, or to a later line that does not continue
    // the deeper one, so the deeper line starts no branch.
    for (body, rejected) in [
        (
            "  case m of\n    A ->\n      Just _\n    C -> 2\n",
            Token::Underscore,
        ),
        (
            "  case m of\n    A ->\n      Person { name }\n    C -> 2\n",
            Token::RBrace,
        ),
        (
            "  case m of\n    A ->\n      Just _\n      C -> 2\n",
            Token::Underscore,
        ),
        // A bracket the deeper line left open does not reach back to the branches' column.
        (
            "  case m of\n    A -> 1\n      (_,\n    C) -> 2\n",
            Token::Underscore,
        ),
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");
        assert_left_to_the_grammar(&source, rejected, body);
    }

    // The pattern may have started on the line above, so the last line is not blamed.
    for body in [
        "  case m of\n    A -> 1\n      Just\n        x -> 2\n",
        "  case m of\n    A -> 1\n      first ::\n        rest -> 2\n",
        "  case m of\n    A -> 1\n      Just\n        a\n          b -> 2\n",
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");
        assert_left_to_the_grammar(&source, Token::Arrow, body);
    }
    let body = "  case m of\n    A -> 1\n      Just\n        _ -> 2\n";
    let source = format!("module Example exposing (f)\n\nf m =\n{body}");
    assert_left_to_the_grammar(&source, Token::Underscore, body);

    // The `->` is on the branches' column, so it ends the branch above and its `if`.
    let source =
        "module Example exposing (f)\n\nf m =\n  case m of\n    A -> if m\n      B\n    -> 2\n";
    assert_left_to_the_grammar(source, Token::CloseBlock, source);
}

/// Deeper lines that continue a branch's body are ordinary source, an `->` in them included.
///
/// A guard: `Layout::explain` is only asked once a source is rejected.
#[test]
fn a_branch_body_on_deeper_lines_parses() {
    for body in [
        "  case m of\n    A ->\n      g\n        B\n          (Just 1)\n    B -> 2\n",
        "  case m of\n    A -> g\n      (\\x -> x)\n      B\n    B -> 2\n",
        "  case m of\n    A ->\n      case m of\n        X -> 1\n        Y -> 2\n    B -> 2\n",
        "  case m of\n    A -> g\n      { a = 1 }\n    B -> 2\n",
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");
        let file = SimpleFile::new("test".to_owned(), source);

        assert!(parser::parse(&file).is_ok(), "{body}");
    }
}

/// One column right of its siblings is right of them too. Only a first branch on the line of
/// its `of` can sit on an even column, so only there is the next column one a line can
/// start on.
///
/// Mutation-checked by giving a `CaseBranch` the `indent` `min_indent + 1` in
/// `Layout::layout_token`: the source then parses.
#[test]
fn a_branch_one_column_right_of_its_siblings_is_misaligned() {
    assert_eq!(
        misaligned_branch("  case mm of A -> 1\n              B -> 2\n"),
        ("B -> 2".to_owned(), 14)
    );
}

/// A branch body may start in the column right of its pattern.
///
/// Mutation-checked by giving a `CaseBranch` the `indent` `min_indent + 1` in
/// `Layout::layout_token`: the branch then closes on the body.
#[test]
fn a_branch_body_one_column_right_of_its_pattern_parses() {
    // `On` is in column 24 and `1`, after 24 spaces, in column 25.
    let source =
        "module Example exposing (f)\n\ndescribe f = case f of On ->\n                        1\n";
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    parser::parse(&file).expect("the body is deeper than its pattern");
}

/// A deeper line that also ends a `case` of the body above may be meant for either one,
/// and the diagnostic names the column of each. Of several it ends, it names the outermost.
///
/// Mutation-checked by recording `nested_column` as `None`, and by keeping the first block
/// a token closes in `closed_case` instead of the last.
#[test]
fn a_branch_that_ends_a_nested_case_names_both_columns() {
    for (body, column, nested) in [
        (
            "  case m of\n    A ->\n      case m of\n        X -> 1\n      Y -> 2\n    B -> 3\n",
            7,
            9,
        ),
        (
            "  case m of\n    A -> case m of\n          X -> 1\n      Y -> 2\n",
            7,
            11,
        ),
        (
            "  case m of\n    A ->\n      case m of\n        X ->\n          case m of\n            Z -> 1\n      Y -> 2\n",
            7,
            9,
        ),
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");
        let file = SimpleFile::new("test".to_owned(), source.clone());
        let error = parser::parse(&file).expect_err(body);
        let diagnostic = error.diagnostic(());

        assert_eq!(
            (
                diagnostic.message.as_str(),
                diagnostic.labels[0].message.as_str(),
                diagnostic.labels[0].range.start,
            ),
            (
                "this `case` branch is not on the column of either `case` it could belong to",
                format!(
                    "this branch starts at column {column}: the branches of the `case` nested \
                     above start at column {nested}, and those of the `case` around it at \
                     column 5"
                )
                .as_str(),
                source.find("Y -> 2").unwrap(),
            ),
            "{body}"
        );
    }
}

/// The notes of the error `source` is rejected with.
fn notes(source: &str) -> Vec<String> {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    parser::parse(&file).expect_err(source).diagnostic(()).notes
}

/// A first branch on the line of its `of` can leave the branches on a column no line can be
/// indented to, and the note says to move that branch. Moving it, past the `case`, gives a
/// program that parses.
///
/// Mutation-checked by having `unreachable_column_note` return `None`.
#[test]
fn a_column_no_line_can_reach_says_to_move_the_first_branch() {
    let header = "module Example exposing ()\n\n";
    let source =
        format!("{header}describe f = case f of On -> 1\n                        Off -> 0\n");

    assert_eq!(
        notes(&source),
        [
            "every branch of a `case … of` starts on the column of the first one",
            "no line can be indented to column 24, as indentation goes in steps of two \
             spaces: start the first branch on a line of its own, indented past its `case`",
        ]
    );

    let followed =
        format!("{header}describe f = case f of\n              On -> 1\n              Off -> 0\n");
    let file = SimpleFile::new("test".to_owned(), followed);
    parser::parse(&file).expect("the advice leads to a program that parses");
}

/// A column that an even number of spaces leads to gets no advice about it.
///
/// Mutation-checked by counting every column out of reach in `unreachable_column_note`.
#[test]
fn a_column_a_line_can_reach_gets_no_advice() {
    for body in [
        "  case m of\n    A -> 1\n      B -> 2\n",
        // Both `case`s of the nested form.
        "  case m of\n    A ->\n      case m of\n        X -> 1\n      Y -> 2\n",
    ] {
        let source = format!("module Example exposing (f)\n\nf m =\n{body}");

        assert_eq!(
            notes(&source),
            ["every branch of a `case … of` starts on the column of the first one"],
            "{body}"
        );
    }
}

/// Of the two columns of a line that ends a nested `case`, the note names those no line can
/// be indented to, and says whose first branch to move.
///
/// Mutation-checked by ignoring `nested_column` in `unreachable_column_note`, which turns all
/// three cases red.
#[test]
fn a_nested_form_names_the_columns_no_line_can_reach() {
    for (body, note) in [
        // The `case` around.
        (
            "gg a b = case a of On -> case b of\n\
             \x20                           On -> 1\n\
             \x20                   Off -> 3\n",
            "column 20, as indentation goes in steps of two spaces: if this branch belongs to \
             the `case` around, start the first branch of that `case` on a line of its own, \
             indented past the `case`",
        ),
        // The `case` nested above.
        (
            "f a b =\n  case a of\n    Off -> case b of On -> 1\n      Off -> 2\n",
            "column 22, as indentation goes in steps of two spaces: if this branch belongs to \
             the `case` nested above, start the first branch of that `case` on a line of its \
             own, indented past the `case`",
        ),
        // Both.
        (
            "gg a b = case a of On -> case b of On -> 1\n                    Off -> 2\n",
            "column 36 or column 20, as indentation goes in steps of two spaces: start the \
             first branch of the `case` this branch belongs to on a line of its own, indented \
             past that `case`",
        ),
    ] {
        let source = format!("module Example exposing ()\n\n{body}");

        assert_eq!(
            notes(&source)[1..],
            [format!("no line can be indented to {note}")],
            "{body}"
        );
    }
}

/// A branch left of its siblings is still the block's own indentation error.
///
/// Mutation-checked by dropping the `min_indent_required` check in `Layout::layout_token`.
#[test]
fn a_branch_left_of_its_siblings_is_not_indented_far_enough() {
    let source = indoc::indoc! {"
        module Example exposing (f)

        f m =
          case m of
              A -> 1
            B -> 2
    "};
    let (error, range) = layout_error(source);

    let LayoutError::LayoutError { offside, token, .. } = error else {
        panic!("expected an offside violation, got {error:?}");
    };
    assert_eq!(token.value, Token::UpperIdentifier("B".to_string()));
    assert_eq!(offside.min_indent(), 7);
    let start = source.rfind("B ->").unwrap();
    assert_eq!(range, start..start + 1);
}

/// The wording of the diagnostic, and that the declarations after the broken one are still
/// read: a second misaligned branch is a second error.
///
/// Mutation-checked by having `Layout::misaligned_branch` return `None`.
#[test]
fn every_misaligned_branch_of_a_file_is_reported() {
    let source = indoc::indoc! {"
        module Example exposing (..)

        f m =
          case m of
            A -> 1
              B -> 2

        g m =
          case m of
              A -> 1
                _ -> 2

        h = 1
    "};
    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let failures = parser::parse_recovering(&file).failures;

    let reports: Vec<_> = failures
        .iter()
        .map(|failure| {
            let diagnostic = failure.error.diagnostic(());
            let label = &diagnostic.labels[0];
            (
                diagnostic.message.clone(),
                label.range.start,
                label.message.clone(),
                diagnostic.notes.clone(),
            )
        })
        .collect();
    let report = |at: &str, column: usize, branches: usize| {
        (
            "this `case` branch is indented further than the ones above it".to_owned(),
            source.find(at).unwrap(),
            format!(
                "this branch starts at column {column}, but the branches of its `case` start at \
                 column {branches}"
            ),
            vec!["every branch of a `case … of` starts on the column of the first one".to_owned()],
        )
    };
    assert_eq!(reports, [report("B ->", 7, 5), report("_ ->", 9, 7)]);
}

/// Assert that `source` parses.
fn assert_parses(source: &str) {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());

    if let Err(error) = parser::parse(&file) {
        panic!("expected the source to parse, got {error:?}\n{source}");
    }
}

/// A column is one Unicode scalar value (`docs/spec/layout.md`, *A column is one
/// character*), so a character of several bytes earlier on a line, in an identifier, a
/// literal or a comment, leaves the column of what follows it at the count of characters.
/// Each source lines its second branch or binding up under the first that way.
///
/// Verified to fail by making `Position::advance` add `c.len_utf8()` to the column: every
/// source is then rejected.
#[test]
fn a_character_of_several_bytes_is_one_column() {
    let header = "module P exposing ()\n\n";

    for (first_line, spaces, second_line) in [
        ("f é = case é of On -> 1", 16, "Off -> 0"),
        ("f é = let a = 1", 10, "b = 2\n      in a"),
        ("f naïve = case naïve of On -> 1", 24, "Off -> 0"),
        ("f x = case \"é𝑥é\" of On -> 1", 20, "Off -> 0"),
        ("f x = case 'é' of On -> 1", 18, "Off -> 0"),
        ("f x = case x {- é -} of On -> 1", 24, "Off -> 0"),
    ] {
        assert_parses(&format!(
            "{header}{first_line}\n{}{second_line}\n",
            " ".repeat(spaces)
        ));
    }
}

/// The column that takes one more level of indentation than the branches' own is right of
/// them, whatever is earlier on the first branch's line.
///
/// Verified to fail by making `Position::advance` add `c.len_utf8()` to the column: the
/// source then parses.
#[test]
fn a_branch_is_not_lined_up_by_bytes() {
    let source = "module P exposing ()\n\nf é = case é of On -> 1\n                  Off -> 0\n";
    let (error, range) = layout_error(source);

    let LayoutError::MisalignedBranch {
        token,
        branch_column,
        ..
    } = error
    else {
        panic!("expected a misaligned branch, got {error:?}");
    };
    assert_eq!(branch_column, 17);
    assert_eq!(token.span.start.column, 19);
    assert_eq!(&source[range], "Off");
}

/// The column a layout message states counts characters, and the range its label covers
/// stays in bytes.
///
/// Verified to fail by making `Position::advance` add `c.len_utf8()` to the column: the
/// column is then 10.
#[test]
fn a_message_states_a_column_in_characters() {
    let source = "{- é -} module P exposing ()\n";
    let (error, range) = layout_error(source);

    let LayoutError::LeadingIndentation { token } = error else {
        panic!("expected leading indentation, got {error:?}");
    };
    assert_eq!(token.span.start.column, 9);
    assert_eq!(&source[range], "module");

    assert_eq!(
        label_message(source),
        "this token starts at column 9, but the first token of a file starts in column 1"
    );
}

/// The primary label's message of the error `source` is rejected with.
fn label_message(source: &str) -> String {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let diagnostic = parser::parse(&file).expect_err(source).diagnostic(());

    diagnostic.labels[0].message.clone()
}

/// The message, primary label and notes of the diagnostic `source` is rejected with.
fn rendered(source: &str) -> (String, String, Vec<String>) {
    let file = SimpleFile::new("test".to_owned(), source.to_owned());
    let diagnostic = parser::parse(&file).expect_err(source).diagnostic(());

    (
        diagnostic.message.clone(),
        diagnostic.labels[0].message.clone(),
        diagnostic.notes.clone(),
    )
}

/// `source` with `{}` standing for `spaces` spaces.
fn indented_by(source: &str, spaces: usize) -> String {
    format!(
        "module P exposing ()\n\n{}",
        source.replace("{}", &" ".repeat(spaces))
    )
}

const NOT_FAR_ENOUGH: &str = "this line is not indented far enough";
const ON_NEITHER_COLUMN: &str =
    "this line is not on the column of either `case` it could belong to";

/// The branches of a `case` start on one column, so a line left of it is told that column,
/// and, the column being even, that no line can be indented to it.
///
/// Verified to fail by making `Layout::required_column` answer `AtLeast` for a
/// `CaseBlock`.
#[test]
fn a_line_left_of_the_branches_is_told_their_column() {
    let source = indented_by("describe f = case f of On -> 1\n{}Off -> 0\n", 22);

    assert_eq!(
        rendered(&source),
        (
            NOT_FAR_ENOUGH.to_owned(),
            "this token starts at column 23, but a branch of this `case` has to start on \
             column 24"
                .to_owned(),
            vec![
                "the block it belongs to (the branches of a `case … of`) starts on line 3"
                    .to_owned(),
                "no line can be indented to column 24, as indentation goes in steps of two \
                 spaces: start the first branch on a line of its own, indented past its `case`"
                    .to_owned(),
                "a line that continues the branch body above has to be indented past column 24"
                    .to_owned(),
            ]
        )
    );
}

/// A line between the branch columns of a `case` and of one written in a branch of it is
/// told both.
///
/// Verified to fail by making `Layout::around_branch_column` return `None`.
#[test]
fn a_line_between_two_nested_cases_is_told_both_columns() {
    let source = indented_by(
        "gg a b = case a of On -> case b of On -> 1\n{}Off -> 3\n",
        26,
    );

    assert_eq!(
        rendered(&source),
        (
            ON_NEITHER_COLUMN.to_owned(),
            "this token starts at column 27: a branch of the `case` nested above has to start \
             on column 36, and one of the `case` around it on column 20"
                .to_owned(),
            vec![
                "every branch of a `case … of` starts on the column of the first one".to_owned(),
                "the block of the `case` nested above starts on line 3".to_owned(),
                "no line can be indented to column 36 or column 20, as indentation goes in \
                 steps of two spaces: start the first branch of the `case` this branch belongs \
                 to on a line of its own, indented past that `case`"
                    .to_owned(),
                "a line that continues the branch body above has to be indented past column 36"
                    .to_owned(),
            ]
        )
    );
}

/// Of three nested `case`s, the two a line falls between are named; a line left of all
/// three is told the outermost column alone.
///
/// Verified to fail by making `Layout::around_branch_column` return the outermost block's
/// column, and by making it return `None`.
#[test]
fn a_line_among_three_nested_cases_is_told_the_columns_it_falls_between() {
    let source = "g a = case a of On -> case a of On -> case a of On -> 1\n{}Off -> 3\n";

    for (spaces, nested, around) in [(36, 49, 33), (20, 33, 17)] {
        let (message, label, _) = rendered(&indented_by(source, spaces));

        assert_eq!(message, ON_NEITHER_COLUMN);
        assert_eq!(
            label,
            format!(
                "this token starts at column {}: a branch of the `case` nested above has to \
                 start on column {nested}, and one of the `case` around it on column {around}",
                spaces + 1
            )
        );
    }

    let (message, label, _) = rendered(&indented_by(source, 8));
    assert_eq!(message, NOT_FAR_ENOUGH);
    assert_eq!(
        label,
        "this token starts at column 9, but a branch of this `case` has to start on column 17"
    );
}

/// A line meant to go on with a branch body reads the same to the layout pass as a branch,
/// so it is also told how far right such a line has to be: past the column of the branches,
/// and past that of the nested ones between two `case`s. Written there, it parses.
///
/// Verified to fail by making `Layout::required_column` answer `after_body: false` for a
/// `CaseBlock`.
#[test]
fn a_line_left_of_a_branch_body_is_told_how_far_right_it_goes_on() {
    let source = "f g m =\n  case m of\n      On -> g\n{}m\n      Off -> m\n";
    let note = |column| {
        format!(
            "a line that continues the branch body above has to be indented past column {column}"
        )
    };

    let (_, _, notes) = rendered(&indented_by(source, 4));
    assert_eq!(notes.last(), Some(&note(7)));
    assert_parses(&indented_by(source, 8));

    let source = "gg a b = case a of On -> case b of On -> a\n{}b\n";
    let (message, _, notes) = rendered(&indented_by(source, 26));
    assert_eq!(message, ON_NEITHER_COLUMN);
    assert_eq!(notes.last(), Some(&note(36)));
    assert_parses(&indented_by(source, 36));
}

/// A line inside a branch's pattern has no body above it to go on with.
///
/// Verified to fail by making `Layout::required_column` answer `after_body: true` for a
/// `CaseBlock`.
#[test]
fn a_line_inside_a_pattern_is_not_told_of_a_body() {
    let source = indented_by("f m =\n  case m of\n      Just\n{}x -> x\n", 4);

    assert_eq!(rendered(&source).2.len(), 1);
}

/// A bracket opened in the branch body and still open leaves the `case` around no branch to
/// start, so its column is not named.
///
/// Verified to fail by dropping the bracket guard in `Layout::around_branch_column`.
#[test]
fn a_line_inside_a_bracket_is_told_the_nested_column_alone() {
    let source = indented_by(
        "g a = case a of On -> g (case a of On -> 1\n{}Off -> 3)\n",
        28,
    );
    let (message, label, _) = rendered(&source);

    assert_eq!(message, NOT_FAR_ENOUGH);
    assert_eq!(
        label,
        "this token starts at column 29, but a branch of this `case` has to start on column 36"
    );
}

/// The bindings of a `let` start on one column too.
///
/// Verified to fail by making `Layout::required_column` answer `AtLeast` for a
/// `LetBinding`.
#[test]
fn a_line_left_of_the_bindings_is_told_their_column() {
    let source = indented_by("fg e = let a = 1\n{}b = 2\n      in a\n", 10);

    assert_eq!(
        rendered(&source),
        (
            NOT_FAR_ENOUGH.to_owned(),
            "this token starts at column 11, but a binding of this `let` has to start on \
             column 12"
                .to_owned(),
            vec![
                "the block it belongs to (a binding of a `let`) starts on line 3".to_owned(),
                "no line can be indented to column 12, as indentation goes in steps of two \
                 spaces: start the first binding on a line of its own, indented past its `let`"
                    .to_owned(),
                "a line that continues the binding above has to be indented past column 12"
                    .to_owned(),
            ]
        )
    );
}

/// A `let` in a branch body and a `case` in a `let` binding: the line is told the column of
/// the block it breaks, the innermost one open.
///
/// Verified to fail by making `Layout::required_column` answer `AtLeast` for a
/// `LetBinding`, and for a `CaseBlock`.
#[test]
fn a_let_and_a_case_in_one_another_are_told_the_inner_column() {
    let let_in_case = indented_by(
        "f m =\n  case m of\n    On ->\n      let\n        a = 1\n{}b = 2\n      in a\n",
        6,
    );
    let case_in_let = indented_by(
        "f m =\n  let a = case m of On -> 1\n{}Off -> 2\n  in a\n",
        18,
    );

    assert_eq!(
        rendered(&let_in_case).1,
        "this token starts at column 7, but a binding of this `let` has to start on column 9"
    );
    assert_eq!(
        rendered(&case_in_let).1,
        "this token starts at column 19, but a branch of this `case` has to start on column 21"
    );
}

/// A binding that looks whole may still go on over the next line, so a line left of the
/// bindings is also told how far right one that continues the binding has to be.
///
/// Verified to fail by making `Layout::required_column` answer `after_body: false` for a
/// `LetBinding`.
#[test]
fn a_line_left_of_a_binding_is_told_how_far_right_it_goes_on() {
    for source in [
        "f g m =\n  let\n    a = g m\n{}m\n  in\n  a\n",
        "f m =\n  let\n    a = if True then m\n{}else m\n  in\n  a\n",
    ] {
        let (_, _, notes) = rendered(&indented_by(source, 2));

        assert_eq!(
            notes.last().map(String::as_str),
            Some("a line that continues the binding above has to be indented past column 5")
        );
        assert_parses(&indented_by(source, 6));
    }
}

/// A binding left unfinished, by its last token or by an open bracket, takes the next line
/// only right of the bindings' column, since on the column it would start another binding.
/// It is told the first column there that a line can start on.
///
/// Verified to fail by dropping the `LetBinding` arm with the guard from
/// `Layout::required_column`; by dropping the guard's bracket test; by dropping
/// `Token::Colon`, and `Token::FatArrow`, from the tokens `lambda_step` calls unfinished;
/// and by answering `column + 1` in that arm.
#[test]
fn a_binding_left_unfinished_is_told_a_minimum() {
    for source in [
        "f m =\n  let\n    a =\n{}m\n  in\n  a\n",
        "f m =\n  let\n    a :\n{}Flag\n    a = m\n  in\n  a\n",
        "f m =\n  let\n    a : Eq a =>\n{}a\n    a = m\n  in\n  a\n",
        "f g m =\n  let\n    a = g (m\n{}m)\n  in\n  a\n",
    ] {
        let (message, label, notes) = rendered(&indented_by(source, 2));

        assert_eq!(message, NOT_FAR_ENOUGH, "{source}");
        assert_eq!(
            label, "this token starts at column 3, but its block requires column 7 or more",
            "{source}"
        );
        assert_eq!(notes.len(), 1, "{source}");
        assert_parses(&indented_by(source, 6));
    }
}

/// A bracket opened around the `let` is not one the binding leaves open.
///
/// Verified to fail by making the guard's bracket test hold for any open bracket.
#[test]
fn a_bracket_around_the_let_leaves_the_binding_its_column() {
    let source = indented_by(
        "f g m =\n  g (let\n        a = m\n{}b = m\n      in a)\n",
        6,
    );

    assert_eq!(
        rendered(&source).1,
        "this token starts at column 7, but a binding of this `let` has to start on column 9"
    );
}
