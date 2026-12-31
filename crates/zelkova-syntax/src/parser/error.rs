use super::layout::{self, LayoutError, RequiredColumn};
use super::tokenizer::{Token, TokenizerError, TokenizerErrorType};
use super::{Context, MAX_INFIX_PRECEDENCE, Type, TypeKind};
use crate::position::{BytePos, Position, Span, Spanned};
use codespan_reporting::diagnostic::{Diagnostic, Label};
use lalrpop_util::ParseError;
use std::ops::Range;

// TODO Make integration tests for errors. Can be inspired from insta with generate-tests crate

#[derive(Debug, PartialEq, Clone)]
pub enum Error {
    Tokenizer(TokenizerError),
    Layout(LayoutError),
    // Errors coming from the parser
    InvalidToken(BytePos),
    UnexpectedEOF {
        position: BytePos,
        expected: Vec<String>, // The kind of token the parser was expecting
    },
    UnexpectedToken {
        token: Spanned<BytePos, Token>,
        expected: Vec<String>, // The kind of token the parser was expecting
        /// The soft keywords of `expected` that are a keyword here although a lowercase
        /// name may stand here too, as `parser::naming_the_keywords` finds them. The note
        /// lists these beside "a lowercase name" and folds the others into it. Empty until
        /// that function has run.
        keywords: Vec<&'static str>,
    },
    ExtraToken {
        token: Spanned<BytePos, Token>,
    },
    /// An `infix` declaration's precedence is not between `0` and
    /// `MAX_INFIX_PRECEDENCE` — `infix left 10
    /// (op) = f`, or `infix left 300 (op) = f`. The grammar's `Infix` production
    /// parses the precedence as the tokenizer's `"integer"` (an `i64`) and checks its
    /// range, so this is a distinct variant from every `TokenizerErrorType`: the
    /// literal itself tokenized fine, and the grammar is what rejects it (`BUG-12`,
    /// `LANG-24`). `precedence` is the literal as written.
    InfixPrecedenceOutOfRange {
        precedence: Spanned<BytePos, i64>,
    },
    /// A `.` the tokenizer did not read as `Token::Dot`, where the grammar did not take
    /// it: one with whitespace after it — `Widget . size`, `Widget. size`, `. name`,
    /// `import Ui . Widget` — or before an uppercase name, `Widget .Size`, which are
    /// `Token::SpacedDot`; or an accessor's `.` where no expression may stand, as in
    /// `import Ui .widget`, which is `Token::AccessorDot`. No production consumes the
    /// first, and the second only where an expression begins, so the parser reports
    /// either as an unexpected token and `From<ParseError>` turns that into this. `dot`
    /// is the `.`.
    ///
    /// `continues_a_name` is whether an uppercase name stands right before the `.` and the
    /// parser, at the point it met the `.`, would have accepted a `Token::Dot` there: a
    /// `.` would have extended that name into a qualified one, and the whitespace is what
    /// stopped it. Only then does the message speak of a qualified name; `main = . name`,
    /// `main = 1 .` and `main = a . b` have no qualified name in them, and advice about
    /// one would be about something the user did not write. `From<ParseError>` sees only
    /// the second half, which a field access also satisfies, and `parser::parse_chunk`,
    /// which has the tokens, adds the first.
    SpacedDot {
        dot: Span<BytePos>,
        continues_a_name: bool,
    },
    /// Four or more types in parentheses at the front of an annotation, or of a `class` or
    /// `instance` head, with no `=>` after them. Only a list of constraints may be that
    /// long, and the grammar cannot tell one from a tuple type before it has read what
    /// follows the `)`, so the grammar's `UnfollowedList` builds this. A tuple type of four
    /// anywhere else is an unexpected `,`.
    LongTypeList {
        /// The `,` in front of the fourth entry.
        comma: Span<BytePos>,
        /// How many entries were written.
        size: usize,
        /// Whether every entry is a name applied to one type variable, as `Eq a` and
        /// `Maybe a` both are. The list is then as likely a context with its `=>`
        /// forgotten as a tuple type, so the message names both.
        maybe_constraints: bool,
    },
}

impl Error {
    /// The [`Error::LongTypeList`] for `list`, whose fourth entry follows `comma`.
    pub(super) fn long_type_list(list: &Context, comma: Span<BytePos>) -> Error {
        Error::LongTypeList {
            comma,
            size: list.constraints.len(),
            maybe_constraints: list.constraints.iter().all(|entry| {
                matches!(
                    &entry.kind,
                    TypeKind::Unqualified(_, arguments)
                        if matches!(arguments.as_slice(), [Type { kind: TypeKind::Variable(_), .. }])
                )
            }),
        }
    }

    pub fn diagnostic<Id: Copy>(&self, name: Id) -> Diagnostic<Id> {
        match self {
            // The grammar reads an `import` only between the module header and the first
            // other declaration (`parser::parse_chunks`), so one anywhere else is rejected
            // as an unexpected token. The expected list would name everything a
            // declaration can start with, which is true and says nothing about what is
            // wrong, so it gives way to the rule.
            //
            // The arm keys on the token alone, so it also meets an `import` that is
            // between the header and the first declaration but does not begin a line:
            // the second of `import A import B`, or one on the header's own line. The
            // label and the note are worded to hold for those as well.
            Error::UnexpectedToken {
                token:
                    Spanned {
                        value: Token::Import,
                        span,
                    },
                ..
            } => Diagnostic::error()
                .with_message("an `import` is not allowed here")
                .with_labels(vec![Label::primary(name, non_empty(span.to_range()))
                    .with_message("an `import` can only begin a line, between the module header and the first declaration")])
                .with_notes(vec![
                    "every `import` goes on a line of its own right after the module header, before any other declaration".to_owned()
                ]),
            // `parser::expecting_a_cons` fills in the list `ConsSeparator` leaves empty. An
            // error whose list is empty all the same has nothing to put in a note.
            Error::UnexpectedToken {
                token,
                expected,
                keywords,
            } => {
                let diagnostic = Diagnostic::error()
                    .with_message(format!(
                        "unexpected token: {}",
                        describe_token(&token.value)
                    ))
                    .with_labels(vec![Label::primary(name, token.span.to_range())
                        .with_message("unexpected token")]);

                if expected.is_empty() {
                    diagnostic
                } else {
                    diagnostic.with_notes(vec![format!(
                        "we were expecting one of the following tokens: {}",
                        describe_expected(expected, keywords)
                    )])
                }
            }
            Error::Tokenizer(err) => {
                let diag = Diagnostic::error();
                match err.error.value {
                    TokenizerErrorType::CharNotClosedError(None) => {
                        diag.with_message("char sequence opened but never closed")
                            .with_labels(vec![
                                Label::primary(name, err.error.span.to_range())
                                    .with_message("the char is declared here but not closed")
                            ])
                    }
                    TokenizerErrorType::CharNotClosedError(Some(_)) => {
                        // `span.start` is the opening quote and `span.end` falls
                        // inside the character sitting where the closing quote
                        // should have been (tokenizer.rs, the
                        // `CharNotClosedError(Some(_))` arm). Both are single
                        // `BytePos`es, so `one_byte_at` widens each into a
                        // visible one-byte range the same way `InvalidToken` and
                        // `UnexpectedEOF` do (`BUG-7`).
                        let open = err.error.span.start;
                        let close = err.error.span.end;
                        diag.with_message("char sequence opened but never closed")
                            .with_labels(vec![
                                Label::primary(name, one_byte_at(close))
                                    .with_message("we were expecting a single quote here"),
                                Label::secondary(name, one_byte_at(open))
                                    .with_message("for the opening quote here")
                            ])
                    }
                    TokenizerErrorType::StringNotClosedError => diag
                        .with_message("string opened but never closed")
                        .with_labels(vec![
                            Label::primary(name, err.error.span.to_range())
                                .with_message("this string reaches the end of its line without a closing `\"`")
                        ])
                        .with_notes(vec![
                            "a string may not contain a line ending; write `\\n` for one".to_owned()
                        ]),
                    TokenizerErrorType::InvalidEscape => diag
                        .with_message("this is not an escape sequence")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message("unknown escape sequence")])
                        .with_notes(vec![
                            "the escape sequences are `\\n`, `\\r`, `\\t`, `\\\\`, `\\'`, `\\\"` and `\\u{…}`".to_owned()
                        ]),
                    TokenizerErrorType::UnicodeError => diag
                        .with_message("this unicode escape sequence could not be read")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message("this escape sequence")])
                        .with_notes(vec![
                            "a unicode escape is `\\u{`, one to six hexadecimal digits naming a Unicode scalar value, and `}`".to_owned()
                        ]),
                    TokenizerErrorType::IndentationError => {
                        diag.with_message("invalid indentation level")
                            .with_labels(vec![
                                Label::primary(name, err.error.span.to_range())
                            ])
                            .with_notes(vec![
                                "Zelkova use exclusively two spaces to denote indentation but an odd number of spaces was found".to_owned()
                            ])
                    }
                    TokenizerErrorType::TabError => {
                        diag.with_message("tab found")
                        .with_labels(vec![
                            Label::primary(name, err.error.span.to_range())
                        ])
                        .with_notes(vec!["Zelkova use exclusively two spaces to denote indentation and forbid the usage of tabs".to_owned()])
                    }
                    TokenizerErrorType::UnrecognizedToken { tok } => {
                        Diagnostic::error()
                        .with_message("unexpected token found")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message(format!("unrecognized token {} found", tok))])
                    }
                    TokenizerErrorType::IntegerOverflow => diag
                        .with_message("this integer is too large")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message("this literal does not fit in a 64-bit signed integer")])
                        .with_notes(vec![
                            "an integer literal must fit in a 64-bit signed integer".to_owned()
                        ]),
                    TokenizerErrorType::MultipleDecimalPoints => diag
                        .with_message("a number has one decimal point")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message("this literal has more than one `.`")]),
                    TokenizerErrorType::NonAsciiDigit { digit } => diag
                        .with_message("a numeric literal is written with the digits 0-9")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message(format!("`{}` is not one of the digits 0-9", digit))]),
                    TokenizerErrorType::MalformedNumber => diag
                        .with_message("this is not a number")
                        .with_labels(vec![Label::primary(name, err.error.span.to_range())
                            .with_message("this literal cannot be read as an integer or a float")]),
                    TokenizerErrorType::UnclosedBlockComment => diag
                        .with_message("this block comment is never closed")
                        .with_labels(vec![Label::primary(name, non_empty(err.error.span.to_range()))
                            .with_message("this comment opens here, but no matching `-}` was found before the end of the file")])
                        .with_notes(vec![
                            "block comments nest, so every `{-` needs its own `-}`".to_owned()
                        ]),
                }
            }

            Error::Layout(LayoutError::LayoutError {
                offside,
                token,
                column,
            }) => {
                // A layout token carries `Position`s rather than `BytePos`, so the
                // range is built from their byte offsets. The layout pass injects
                // `OpenBlock`/`CloseBlock` tokens whose start and end are equal and
                // an indentation error can land on one of those, hence `non_empty`.
                let start = token.span.start.absolute.0 as usize;
                let end = token.span.end.absolute.0 as usize;

                let found = token.span.start.column;
                let block = format!(
                    "the block it belongs to ({}) starts on line {}",
                    offside.context().description(),
                    offside.line()
                );
                // Only a `case`'s branches and a `let`'s bindings are on one column.
                let of_a_let = matches!(
                    offside.context(),
                    layout::Context::LetBinding | layout::Context::LetBindings
                );

                let (message, label, notes) = match *column {
                    RequiredColumn::AtLeast(column) => (
                        "this line is not indented far enough",
                        format!(
                            "this token starts at column {found}, but its block requires column \
                             {column} or more"
                        ),
                        vec![block],
                    ),
                    RequiredColumn::On {
                        column,
                        around: None,
                        after_body,
                    } => {
                        let (item, advice, body) = if of_a_let {
                            (
                                "a binding of this `let`",
                                unreachable_binding_note(column),
                                "binding",
                            )
                        } else {
                            (
                                "a branch of this `case`",
                                unreachable_column_note(column, None),
                                "branch body",
                            )
                        };
                        let mut notes = vec![block];
                        notes.extend(advice);
                        notes.extend(after_body.then(|| continuation_note(body, column)));

                        (
                            "this line is not indented far enough",
                            format!(
                                "this token starts at column {found}, but {item} has to start on \
                                 column {column}"
                            ),
                            notes,
                        )
                    }
                    RequiredColumn::On {
                        column,
                        around: Some(around),
                        after_body,
                    } => {
                        let mut notes = vec![
                            "every branch of a `case … of` starts on the column of the first one"
                                .to_owned(),
                            format!(
                                "the block of the `case` nested above starts on line {}",
                                offside.line()
                            ),
                        ];
                        notes.extend(unreachable_column_note(around, Some(column)));
                        notes.extend(after_body.then(|| continuation_note("branch body", column)));

                        (
                            "this line is not on the column of either `case` it could belong to",
                            format!(
                                "this token starts at column {found}: a branch of the `case` \
                                 nested above has to start on column {column}, and one of the \
                                 `case` around it on column {around}"
                            ),
                            notes,
                        )
                    }
                };

                Diagnostic::error()
                    .with_message(message)
                    .with_labels(vec![
                        Label::primary(name, non_empty(start..end)).with_message(label),
                    ])
                    .with_notes(notes)
            }

            Error::Layout(LayoutError::IndentedDeclaration {
                token,
                declaration_line,
            }) => {
                let start = token.span.start.absolute.0 as usize;
                let end = token.span.end.absolute.0 as usize;

                Diagnostic::error()
                    .with_message("this line is indented, so it continues the declaration above it")
                    .with_labels(vec![Label::primary(name, non_empty(start..end))
                        .with_message(format!(
                            "this token starts at column {}, so it is read as part of the declaration on line {}, which was already complete",
                            token.span.start.column, declaration_line
                        ))])
                    .with_notes(vec![
                        "a top-level declaration begins in column 1; move this line there if it starts a new declaration".to_owned()
                    ])
            }

            Error::Layout(LayoutError::MemberOnOpeningLine { token }) => Diagnostic::error()
                .with_message("the first member of this body is on the line that opens it")
                .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                    .with_message("this member starts on the same line as `where`")])
                .with_notes(vec![
                    "the members of a `class` or `instance` start on the next line, indented past the declaration".to_owned()
                ]),

            Error::Layout(LayoutError::WhereOnItsOwnLine { token }) => Diagnostic::error()
                .with_message("`where` is alone at the start of its line")
                .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                    .with_message("this `where` begins a line")])
                .with_notes(vec![
                    "put `where` at the end of the line holding the head of the `class` or `instance`".to_owned()
                ]),

            Error::Layout(LayoutError::MisalignedMember {
                token,
                member_column,
            }) => Diagnostic::error()
                .with_message("this line is not on the column of the members above it")
                .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                    .with_message(format!(
                        "this token starts at column {}, but the members start at column {}",
                        token.span.start.column, member_column
                    ))])
                .with_notes(vec![
                    "every member of a `class` or `instance` starts on the column of the first one".to_owned()
                ]),

            Error::Layout(LayoutError::MisalignedBranch {
                token,
                branch_column,
                nested_column,
            }) => {
                let column = token.span.start.column;
                let (message, label) = match nested_column {
                    None => (
                        "this `case` branch is indented further than the ones above it",
                        format!(
                            "this branch starts at column {column}, but the branches of its \
                             `case` start at column {branch_column}"
                        ),
                    ),
                    Some(nested) => (
                        "this `case` branch is not on the column of either `case` it could \
                         belong to",
                        format!(
                            "this branch starts at column {column}: the branches of the `case` \
                             nested above start at column {nested}, and those of the `case` \
                             around it at column {branch_column}"
                        ),
                    ),
                };

                let mut notes = vec![
                    "every branch of a `case … of` starts on the column of the first one".to_owned(),
                ];
                notes.extend(unreachable_column_note(*branch_column, *nested_column));

                Diagnostic::error()
                    .with_message(message)
                    .with_labels(vec![
                        Label::primary(name, non_empty(token_range(token))).with_message(label),
                    ])
                    .with_notes(notes)
            }

            Error::Layout(LayoutError::LambdaSpansLines {
                token,
                lambda_line,
                operator_follows,
            }) => {
                let note = if *operator_follows {
                    format!(
                        "a lambda's body runs as far right as it can, over later lines too: if \
                         the lambda ends on line {lambda_line}, put parentheses round it; if its \
                         body goes on, write all of it on one line or move the body into a \
                         function with a name"
                    )
                } else {
                    "a lambda's body runs as far right as it can, over later lines too: write \
                     all of the lambda on one line, or move its body into a function with a name. \
                     A line meant to start a `let` binding or a declaration is indented too far"
                        .to_owned()
                };

                Diagnostic::error()
                    .with_message("a lambda is written on one line")
                    .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                        .with_message(format!(
                            "this continues the lambda that starts on line {}",
                            lambda_line
                        ))])
                    .with_notes(vec![note])
            }

            Error::Layout(LayoutError::LeadingIndentation { token }) => Diagnostic::error()
                .with_message("the first token of the file does not start in column 1")
                .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                    .with_message(format!(
                        "this token starts at column {}, but the first token of a file starts in column 1",
                        token.span.start.column
                    ))])
                .with_notes(vec![
                    "remove whatever comes before it on its line, whitespace or a comment".to_owned()
                ]),

            Error::Layout(LayoutError::MisplacedIn {
                token,
                let_column,
                let_line,
                enclosing_column,
            }) => Diagnostic::error()
                .with_message("this `in` is not placed where its `let` allows")
                .with_labels(vec![Label::primary(name, non_empty(token_range(token)))
                    .with_message(format!(
                        "this `in` closes the `let` on line {}, which starts at column {}",
                        let_line, let_column
                    ))])
                .with_notes(vec![format!(
                    "`in` goes on the line of its `let`, or at the start of a line right of column {} and no further right than the `let`'s column, {}",
                    enclosing_column, let_column
                )]),

            Error::InvalidToken(position) => Diagnostic::error()
                .with_message("the parser could not read this token")
                .with_labels(vec![Label::primary(name, one_byte_at(*position))
                    .with_message("the parser stopped here")]),

            Error::UnexpectedEOF { position, expected } => Diagnostic::error()
                .with_message("the file ended before the declaration did")
                .with_labels(vec![
                    Label::primary(name, one_byte_at(*position)).with_message("the file ends here")
                ])
                .with_notes(vec![format!(
                    "we were expecting one of the following tokens here: {}",
                    describe_expected(expected, &[])
                )]),

            Error::ExtraToken { token } => Diagnostic::error()
                .with_message("the module continues past its end")
                .with_labels(vec![Label::primary(name, non_empty(token.span.to_range()))
                    .with_message("this token comes after the module was complete")]),

            Error::InfixPrecedenceOutOfRange { precedence } => Diagnostic::error()
                .with_message("this infix declaration's precedence is out of range")
                .with_labels(vec![Label::primary(name, non_empty(precedence.span.to_range()))
                    .with_message(format!(
                        "{} is not between 0 and {}",
                        precedence.value, MAX_INFIX_PRECEDENCE
                    ))])
                .with_notes(vec![format!(
                    "a precedence is a number from 0 to {max}: 0 binds loosest and {max} tightest",
                    max = MAX_INFIX_PRECEDENCE
                )]),

            Error::LongTypeList {
                comma,
                size,
                maybe_constraints: false,
            } => Diagnostic::error()
                .with_message(format!(
                    "a tuple has two or three elements, this one has {size}"
                ))
                .with_labels(vec![
                    Label::primary(name, comma.to_range())
                        .with_message("a fourth element starts here"),
                ]),
            Error::LongTypeList {
                comma,
                size,
                maybe_constraints: true,
            } => Diagnostic::error()
                .with_message(format!(
                    "a list of {size} is too long for a tuple, and no `=>` follows it"
                ))
                .with_labels(vec![
                    Label::primary(name, comma.to_range())
                        .with_message("a fourth entry starts here"),
                ])
                .with_notes(vec![
                    "a tuple has two or three elements; a list of constraints may be longer, and `=>` goes after it".to_owned(),
                ]),
            Error::SpacedDot {
                dot,
                continues_a_name: true,
            } => Diagnostic::error()
                .with_message("a qualified name is written with no spaces around its `.`")
                .with_labels(vec![Label::primary(name, non_empty(dot.to_range()))
                    .with_message("this `.` has whitespace next to it")])
                .with_notes(vec![
                    "write the name in one piece, as in `Dict.get` or `Ui.Widget`".to_owned()
                ]),

            Error::SpacedDot {
                dot,
                continues_a_name: false,
            } => Diagnostic::error()
                .with_message("unexpected `.`")
                .with_labels(vec![Label::primary(name, non_empty(dot.to_range()))
                    .with_message("a `.` cannot be used here")]),
        }
    }
}

/// The note for a line that was meant to go on with the `body` above it, in a block whose
/// branches or bindings start on `column`, rather than to start another one.
fn continuation_note(body: &str, column: usize) -> String {
    format!("a line that continues the {body} above has to be indented past column {column}")
}

/// Whether a line can be indented to `column`.
///
/// Columns count from 1 and indentation is in steps of two spaces
/// (`docs/spec/layout.md`, *Indentation is measured in two-space levels*), so a line can
/// start on an odd column and on no even one. A `case`'s branches, and a `let`'s bindings,
/// are on an even column only when the first of them does not start its line.
fn reachable(column: usize) -> bool {
    column % 2 == 1
}

/// The note a `let` binding's column takes when no line can be indented to it, or `None`
/// when one can.
fn unreachable_binding_note(column: usize) -> Option<String> {
    (!reachable(column)).then(|| {
        format!(
            "no line can be indented to column {column}, as indentation goes in steps of two \
             spaces: start the first binding on a line of its own, indented past its `let`"
        )
    })
}

/// The note about a `case`'s branches when no line can be indented to `branch_column` or to
/// `nested_column`, or `None` when both can be reached. `nested_column` is that of a `case`
/// written in a branch body of the one on `branch_column`.
fn unreachable_column_note(branch_column: usize, nested_column: Option<usize>) -> Option<String> {
    let around = !reachable(branch_column);
    let nested = nested_column.filter(|&column| !reachable(column));

    let (columns, advice) = match (nested_column, nested, around) {
        (None, _, true) => (
            format!("column {branch_column}"),
            "start the first branch on a line of its own, indented past its `case`",
        ),
        (Some(_), None, true) => (
            format!("column {branch_column}"),
            "if this branch belongs to the `case` around, start the first branch of that \
             `case` on a line of its own, indented past the `case`",
        ),
        (Some(_), Some(nested), false) => (
            format!("column {nested}"),
            "if this branch belongs to the `case` nested above, start the first branch of \
             that `case` on a line of its own, indented past the `case`",
        ),
        (Some(_), Some(nested), true) => (
            format!("column {nested} or column {branch_column}"),
            "start the first branch of the `case` this branch belongs to on a line of its \
             own, indented past that `case`",
        ),
        _ => return None,
    };

    Some(format!(
        "no line can be indented to {columns}, as indentation goes in steps of two spaces: \
         {advice}"
    ))
}

/// Widen a single position into a one byte range.
///
/// `BytePos::to_range` is zero width by construction (`u..u`), which
/// codespan-reporting renders as a caret with no character above it. The errors
/// which only know one position (`InvalidToken`, `UnexpectedEOF`) therefore
/// underline the single byte starting there: that is the character the parser
/// stopped on, and the range stays valid even at the end of the file.
fn one_byte_at(position: BytePos) -> Range<usize> {
    let start = position.0 as usize;

    start..start + 1
}

/// Keep a span-derived range visible, for the same reason as `one_byte_at`: a
/// range whose start equals its end underlines nothing.
fn non_empty(range: Range<usize>) -> Range<usize> {
    if range.start < range.end {
        range
    } else {
        range.start..range.start + 1
    }
}

/// A token as the `unexpected token` message names it: the text the user wrote, in
/// backticks, or, for a token with no spelling (`Token::is_written`), its description bare.
fn describe_token(token: &Token) -> String {
    if token.is_written() {
        format!("`{token}`")
    } else {
        token.to_string()
    }
}

/// The tokens a parser state would have accepted, as a note lists them: each terminal as
/// [`Token::describe_terminal`] words it, joined by commas, in the order LALRPOP reports
/// them.
///
/// The list is not shortened, with one exception. Where the state accepts `lo_ident`, the
/// soft keywords ([`Token::is_soft_keyword_terminal`]) are left out, so a list reads "a
/// lowercase name" and not that followed by seven bare words, each looking as if it began
/// something of its own. One that is in `keywords` stays: it is a keyword in that state
/// beside being a name, as `derived` is where an instance's body begins, and "a lowercase
/// name" would not say so. A state that does not accept `lo_ident` is one where such a word
/// is only a keyword (an `infix` declaration's associativity, say), and it is listed.
fn describe_expected(expected: &[String], keywords: &[&str]) -> String {
    let names_a_value = expected.iter().any(|terminal| terminal == "lo_ident");

    expected
        .iter()
        .filter(|terminal| {
            !names_a_value
                || keywords.contains(&terminal.as_str())
                || !Token::is_soft_keyword_terminal(terminal)
        })
        .map(|terminal| Token::describe_terminal(terminal))
        .collect::<Vec<_>>()
        .join(", ")
}

/// lalrpop expected tokens in error are wrapped in double quote, which we don't really want
fn unquote_tokens(mut tokens: Vec<String>) -> Vec<String> {
    for token in &mut tokens {
        if token.starts_with('"') {
            token.remove(0);
        }

        if token.ends_with('"') {
            token.pop();
        }
    }

    tokens.to_vec()
}

impl From<ParseError<BytePos, Token, Error>> for Error {
    fn from(e: ParseError<BytePos, Token, Error>) -> Self {
        match e {
            ParseError::InvalidToken { location } => Error::InvalidToken(location),
            ParseError::UnrecognizedEof { location, expected } => Error::UnexpectedEOF {
                position: location,
                expected: unquote_tokens(expected),
            },
            ParseError::UnrecognizedToken {
                token: (start, Token::SpacedDot | Token::AccessorDot, end),
                expected,
            } => Error::SpacedDot {
                dot: Span { start, end },
                // The terminal is spelled `"."` in the grammar, and lalrpop quotes it. A
                // `Dot` is accepted after every operand a field access may be written on
                // as well as after a name it would qualify, so this is only half of what
                // the field says; `parser::parse_chunk` narrows it.
                continues_a_name: expected.iter().any(|terminal| terminal == "\".\""),
            },
            ParseError::UnrecognizedToken { token, expected } => Error::UnexpectedToken {
                token: token.into(),
                expected: unquote_tokens(expected),
                keywords: Vec::new(),
            },
            ParseError::ExtraToken { token } => Error::ExtraToken {
                token: token.into(),
            },
            ParseError::User { error } => error,
        }
    }
}

impl From<TokenizerError> for Error {
    fn from(e: TokenizerError) -> Self {
        Error::Tokenizer(e)
    }
}
/// The byte range of a layout-processed token, whose span carries `Position`s.
fn token_range(token: &Spanned<Position, Token>) -> std::ops::Range<usize> {
    token.span.start.absolute.0 as usize..token.span.end.absolute.0 as usize
}

impl From<LayoutError> for Error {
    fn from(e: LayoutError) -> Self {
        Error::Layout(e)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::position::spanned;
    use indoc::indoc;

    /// A rendered diagnostic has to point somewhere visible: a zero-width range
    /// renders as a caret with no character under it.
    fn assert_points_at_source(diagnostic: &Diagnostic<()>) {
        assert!(
            !diagnostic.labels.is_empty(),
            "diagnostic has no label: {:?}",
            diagnostic
        );

        let range = &diagnostic.labels[0].range;
        assert!(
            range.start < range.end,
            "the primary label is zero-width ({:?}) and would render as an invisible caret",
            range
        );
    }

    /// The headline is what the user reads first, so it has to be a sentence
    /// about their source rather than the name of a Rust type.
    fn assert_prose_message(diagnostic: &Diagnostic<()>, expected: &str) {
        assert_eq!(diagnostic.message, expected);
        assert!(
            diagnostic.message.split(' ').count() >= 3,
            "the message is not prose: {:?}",
            diagnostic.message
        );
    }

    /// Run a real source through the tokenizer and the layout pass — the two
    /// phases which raise these errors — and return the error it produced.
    ///
    /// This stops short of the grammar on purpose: the parser reads the token
    /// stream lazily and reports its own `UnexpectedToken` before the offending
    /// indentation is ever reached.
    fn layout_error(source: &str) -> Error {
        let tokens =
            crate::parser::tokenizer::make_tokenizer(source).map(|r| r.map_err(|e| e.into()));

        let end = crate::parser::chunk::end_of(source);
        let mut errors: Vec<Error> = crate::parser::layout::layout(tokens, end)
            .filter_map(|item| item.err())
            .collect();

        match errors.pop() {
            Some(e) => e,
            None => panic!("expected the source to fail the layout pass"),
        }
    }

    /// A file whose first token is indented reaches the user through `diagnostic`, so
    /// it must not panic on the way, and it must say what is wrong: the column the
    /// token starts in, on the line the token is on. Verified to fail by removing the
    /// `LeadingIndentation` arm of `diagnostic` (the match then does not compile) and
    /// by changing its message, which the first assertion pins.
    #[test]
    fn layout_error_of_a_file_whose_first_token_is_indented() {
        let source = "  type Maybe\n";
        let error = layout_error(source);

        assert!(
            matches!(error, Error::Layout(LayoutError::LeadingIndentation { .. })),
            "expected leading indentation, got {:?}",
            error
        );

        let diagnostic = error.diagnostic(());

        assert_prose_message(
            &diagnostic,
            "the first token of the file does not start in column 1",
        );
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 2..6);
        assert_eq!(
            diagnostic.labels[0].message,
            "this token starts at column 3, but the first token of a file starts in column 1"
        );
        assert_eq!(
            diagnostic.notes,
            vec![
                "remove whatever comes before it on its line, whitespace or a comment".to_string()
            ]
        );
    }

    /// The column a `case … of` block requires is the one of its first branch,
    /// not the block context's own indentation, so the message has to report
    /// `Offside::min_indent` rather than `Offside::indent` (2 here, which the
    /// offending token does satisfy). Verified to fail by making
    /// `Offside::min_indent` return `self.indent` unconditionally — the layout
    /// pass enforces the rule through that same method, so the source below then
    /// stops being an error at all and the helper panics.
    #[test]
    fn layout_error_reports_the_case_block_minimum_indentation() {
        let error = layout_error(indoc! {"
            module Main exposing (..)

            f x =
              case x of
                Just y ->
              y
        "});

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "this line is not indented far enough");
        assert_points_at_source(&diagnostic);
        assert_eq!(
            diagnostic.labels[0].message,
            "this token starts at column 3, but a branch of this `case` has to start on column 5"
        );
        assert_eq!(
            diagnostic.notes,
            vec![
                "the block it belongs to (the branches of a `case … of`) starts on line 4"
                    .to_string(),
                "a line that continues the branch body above has to be indented past column 5"
                    .to_string()
            ]
        );
    }

    /// A branch level with `case` is rejected against `case`'s own column plus
    /// one (`BUG-10`), not against the branch block's `Offside::indent`, which
    /// is the enclosing-derived threshold step 2's implicit close keys on (2
    /// here). Only the rendered message distinguishes the two, so it is pinned
    /// verbatim. Verified to fail by building the error's `Offside` with
    /// `indent: offside.indent` instead of `case_col + 1` in
    /// `layout.rs`'s `(_, Context::CaseBlock(c @ None))` arm: the label then
    /// reads "requires column 2 or more", which the token at column 3 already
    /// satisfies.
    #[test]
    fn layout_error_reports_the_case_keyword_column_as_the_branch_floor() {
        let error = layout_error(indoc! {"
            f x =
              case x of
              A -> 1
        "});

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "this line is not indented far enough");
        assert_points_at_source(&diagnostic);
        assert_eq!(
            diagnostic.labels[0].message,
            "this token starts at column 3, but its block requires column 4 or more"
        );
        assert_eq!(
            diagnostic.notes,
            vec![
                "the block it belongs to (the branches of a `case … of`) starts on line 2"
                    .to_string()
            ]
        );
    }

    /// An unexpected token with expected tokens to name carries them in a note, and one
    /// with none carries no note rather than an empty list.
    ///
    /// Mutation-checked by always attaching the note: the second assertion goes red with a
    /// note that reads empty. And by never attaching it: the first goes red.
    #[test]
    fn an_unexpected_token_names_the_tokens_it_expected_only_when_it_has_some() {
        let unexpected = |expected: Vec<String>| Error::UnexpectedToken {
            token: spanned(BytePos(4), BytePos(6), Token::Operator("++".to_owned())),
            expected,
            keywords: Vec::new(),
        };

        let named = unexpected(vec!["->".to_owned()]).diagnostic(());
        assert_eq!(
            named.notes,
            vec!["we were expecting one of the following tokens: `->`".to_owned()]
        );

        let unnamed = unexpected(Vec::new()).diagnostic(());
        assert_prose_message(&unnamed, "unexpected token: `++`");
        assert_points_at_source(&unnamed);
        assert!(unnamed.notes.is_empty(), "got notes {:?}", unnamed.notes);
    }

    /// `UnexpectedEOF` only knows a single byte position, and
    /// `BytePos::to_range` is zero-width. Verified to fail by restoring the
    /// `e => todo!()` catch-all (panic), and again — once handled — by having
    /// the arm use `position.to_range()`, which turns the label into an
    /// invisible caret and reddens `assert_points_at_source`. `ERR-32`'s half, that the list
    /// is worded and not the raw terminals, is verified by joining `expected` as it is: the
    /// note assertion goes red.
    #[test]
    fn unexpected_eof_points_at_the_end_of_the_file() {
        let error = Error::UnexpectedEOF {
            position: BytePos(12),
            expected: vec!["of".to_string(), "->".to_string(), "lo_ident".to_string()],
        };

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "the file ended before the declaration did");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 12..13);
        assert_eq!(
            diagnostic.notes,
            vec![
                "we were expecting one of the following tokens here: `of`, `->`, a lowercase name"
                    .to_string()
            ]
        );
    }

    /// Same zero-width problem as `UnexpectedEOF`. Verified to fail by
    /// restoring the `e => todo!()` catch-all, and by swapping the widened
    /// range back to `position.to_range()`.
    #[test]
    fn invalid_token_points_at_a_character() {
        let error = Error::InvalidToken(BytePos(4));

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "the parser could not read this token");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 4..5);
    }

    /// `ExtraToken` carries a real span, so the label uses it directly.
    /// Verified to fail by restoring the `e => todo!()` catch-all.
    #[test]
    fn extra_token_points_at_the_leftover_token() {
        let error = Error::ExtraToken {
            token: spanned(BytePos(7), BytePos(11), Token::Type),
        };

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "the module continues past its end");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 7..11);
    }

    /// The error comes from the tokenizer: `"ab` then a line ending spans the opening
    /// quote at byte 0 up to the line feed at byte 3, where the string was cut off.
    #[test]
    fn string_not_closed_points_at_the_unclosed_string() {
        let error: Error = crate::parser::tokenizer::make_tokenizer("\"ab\n")
            .collect::<Result<Vec<_>, _>>()
            .expect_err("expected the source to fail the tokenizer")
            .into();

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "string opened but never closed");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 0..3);
    }

    /// `"\q"`: the label covers the backslash and the `q`, bytes 1 to 3.
    #[test]
    fn invalid_escape_points_at_the_escape() {
        let error: Error = crate::parser::tokenizer::make_tokenizer("\"\\q\"")
            .collect::<Result<Vec<_>, _>>()
            .expect_err("expected the source to fail the tokenizer")
            .into();

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "this is not an escape sequence");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 1..3);
    }

    /// The error comes from the tokenizer rather than being built here, so the
    /// byte offsets below are the ones `tokenizer.rs` actually emits: for `'ab`
    /// its `(Some(v), Some(closing))` arm spans the opening quote at byte 0 to
    /// byte 2, where the `b` sits in the closing quote's place. Both labels
    /// must render as visible one-byte ranges, and the label at the opening
    /// position has to be the one that talks about the opening quote.
    ///
    /// Verified to fail two ways (`BUG-7`): reverting `one_byte_at` back to
    /// `.to_range()` turns both ranges zero-width and reddens
    /// `assert_points_at_source`; swapping the two `.with_message` calls back
    /// puts "we were expecting a single quote here" on the opening-quote
    /// label, which reddens the `opening_label` assertion below.
    #[test]
    fn char_not_closed_with_extra_char_labels_open_and_expected_close() {
        let error: Error = crate::parser::tokenizer::make_tokenizer("'ab")
            .collect::<Result<Vec<_>, _>>()
            .expect_err("expected the source to fail the tokenizer")
            .into();

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "char sequence opened but never closed");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels.len(), 2);

        let opening_label = diagnostic
            .labels
            .iter()
            .find(|label| label.range == (0..1))
            .expect("no label at the opening quote (byte 0)");
        assert_eq!(opening_label.message, "for the opening quote here");

        let expected_close_label = diagnostic
            .labels
            .iter()
            .find(|label| label.range == (2..3))
            .expect("no label at the expected closing quote (byte 2)");
        assert_eq!(
            expected_close_label.message,
            "we were expecting a single quote here"
        );
    }

    /// `"\u{zz}"`: reading stops at the first `z`, so the label spans `\u{`, bytes
    /// 1 to 4.
    #[test]
    fn tokenizer_unicode_error_renders() {
        let error: Error = crate::parser::tokenizer::make_tokenizer("\"\\u{zz}\"")
            .collect::<Result<Vec<_>, _>>()
            .expect_err("expected the source to fail the tokenizer")
            .into();

        let diagnostic = error.diagnostic(());

        assert_prose_message(
            &diagnostic,
            "this unicode escape sequence could not be read",
        );
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 1..4);
    }

    /// `MalformedNumber` is the one diagnostic in `consume_number`'s three that no source
    /// can reach — it is there for a buffer the accumulation loop should never have built
    /// — so this is the only thing keeping it renderable, and it builds the error by hand
    /// rather than tokenizing a source. Verified to fail by replacing its arm with
    /// `todo!()`.
    #[test]
    fn tokenizer_malformed_number_renders() {
        let error = Error::Tokenizer(TokenizerError {
            error: spanned(BytePos(4), BytePos(9), TokenizerErrorType::MalformedNumber),
        });

        let diagnostic = error.diagnostic(());

        assert_prose_message(&diagnostic, "this is not a number");
        assert_points_at_source(&diagnostic);
        assert_eq!(diagnostic.labels[0].range, 4..9);
    }
}
