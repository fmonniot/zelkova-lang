//! This module contains all the data types representing the source
//! of our language.
//!
//! This is the part the user interact with, and contains some syntax sugar
//! to make their life easier (for example, pattern matching in function
//! declaration)
//!
//! TODO Fill in the sections below
//!
//! ## Compiler phase
//! `parse`
//! ## AST
//! TODO
//! ## Modules
//! TODO hierarchy and modules.
use codespan_reporting::files::SimpleFile;

pub(crate) mod chunk;
pub mod error;
pub mod layout;
pub mod tokenizer;

use crate::name::Name;
use crate::position::{BytePos, DeclarationSpans, NodeSpan, Position, Span, Spanned};
use crate::tuple::Tuple;
pub use error::Error;
use lalrpop_util::ParseError;

use std::collections::HashMap;

lalrpop_mod!(
    #[allow(clippy::all, non_fmt_panics, unreachable_pub)]
    grammar,
    "/parser/grammar.rs"
);

/// Builds the flat run `InfixExpr` reads: `first`, then each `(operator, operator span,
/// operand)` of `rest`, then `last` if the run ends in an `if` or a `case`. `span` is the
/// whole run, which the two productions compute for themselves because only one of them
/// can take its end from an `@R` (see `CaseExpr` in the grammar).
///
/// Which operand may be which is the grammar's business: this joins what it was handed
/// and decides nothing about precedence, which canonicalization does.
pub(crate) fn infix_chain(
    span: NodeSpan,
    first: Expression,
    rest: Vec<((Name, NodeSpan), Expression)>,
    last: Option<((Name, NodeSpan), Expression)>,
) -> Expression {
    let rest = rest
        .into_iter()
        .chain(last)
        .map(|((op_name, op_span), operand)| (op_name, op_span, operand))
        .collect();

    Expression::new(span, ExpressionKind::InfixChain(Box::new(first), rest))
}

/// The lambda whose `\` starts at `start`, taking `parameters` in order: one
/// [`Lambda`](ExpressionKind::Lambda) for each, the first outermost, since `\x y -> e` means
/// `\x -> \y -> e` (`docs/spec/expressions.md`, *Lambdas*).
///
/// The outermost node spans the whole of what was written. The node of a later parameter,
/// which the source wrote no `\` for, spans that parameter through the body.
pub(crate) fn lambda(start: BytePos, parameters: Vec<Pattern>, body: Expression) -> Expression {
    let end = body.span;
    let mut lambda = parameters.into_iter().rev().fold(body, |body, parameter| {
        Expression::new(
            parameter.span.merge(end),
            ExpressionKind::Lambda(Box::new(parameter), Box::new(body)),
        )
    });

    lambda.span = NodeSpan::to_end_of(start, end);
    lambda
}

/// Parse `source_file` into a `Module`, or report the first syntax error in it.
///
/// This is [`parse_recovering`] reduced to its first failure: a source with none is
/// `Ok` of its module, and any other is `Err` of the first failure's error, in source
/// order. Every caller that only wants to know whether a file parses, and why not, keeps
/// that meaning.
pub fn parse(source_file: &SimpleFile<String, String>) -> Result<Module, Error> {
    let text = TokenizedText::of(source_file.source());
    let (header, imports, declarations, failures) = parse_chunks(source_file.source(), &text);

    match (header, failures.into_iter().next()) {
        (Err(failure), _) | (Ok(_), Some(failure)) => Err(failure.error),
        (Ok(header), None) => Ok(Module::from_declarations(
            header,
            imports,
            declarations,
            vec![],
            &text,
        )),
    }
}

/// What [`parse_recovering`] makes of a source: every declaration that parsed, and every
/// chunk that did not.
#[derive(Debug)]
pub struct Parsed {
    /// The module, holding every declaration that parsed and, in
    /// [`Module::failed`], a record of every declaration that did not. `None` exactly
    /// when the module header is among the `failures`.
    pub module: Option<Module>,
    /// Every chunk that failed to parse, in source order: the header first if it failed,
    /// then each declaration.
    pub failures: Vec<Failure>,
}

/// One top-level declaration, or the module header, that failed to parse.
#[derive(Debug, Clone, PartialEq)]
pub struct Failure {
    /// The source text of the chunk: from its first token to the first token of the
    /// next chunk, or to the end of the source. The header's chunk starts at byte 0.
    pub span: Span<BytePos>,
    /// The first error the chunk's tokenizer, layout pass or grammar raised. Nothing
    /// after it in the same chunk is reported.
    pub error: Error,
    /// The value the chunk declares, when its tokens say so: `Some(name)` for a
    /// declaration chunk whose first item is the token `LowerIdentifier(name)`, `None`
    /// for every other chunk and for the header.
    ///
    /// A chunk opening on a lowercase identifier is the annotation or a binding of the
    /// value of that name, because those are the only two declaration forms the grammar
    /// opens on one. Every other opening — `type`, `infix`, `import`, `unsafe` or another
    /// soft keyword — is read as naming nothing: past the first token what the chunk
    /// would have declared is a guess (`docs/decisions/dec-23.md`, decision 4).
    pub declares: Option<Name>,
}

/// A record, kept on [`Module::failed`], of one declaration chunk that failed to parse.
#[derive(Debug, Clone, PartialEq)]
pub struct Failed {
    /// The chunk's source text, as [`Failure::span`].
    pub span: Span<BytePos>,
    /// The value the chunk declares, as [`Failure::declares`].
    pub declares: Option<Name>,
}

/// Parse `source_file`, carrying on past a syntax error to the next top-level
/// declaration.
///
/// The token stream is cut into one chunk per top-level declaration before the layout
/// pass sees it (`chunk.rs` has where it cuts and why there), and each chunk gets its own
/// `Layout` and its own grammar entry point: `Header` for the first, `Decls` for every
/// other. A chunk reports the first error raised in it and nothing after, which is the
/// rule a whole module followed before the cut. The other chunks are parsed regardless,
/// for their declarations or their errors.
pub fn parse_recovering(source_file: &SimpleFile<String, String>) -> Parsed {
    let text = TokenizedText::of(source_file.source());
    let (header, imports, declarations, failures) = parse_chunks(source_file.source(), &text);

    match header {
        Ok(header) => Parsed {
            module: Some(Module::from_declarations(
                header,
                imports,
                declarations,
                failures
                    .iter()
                    .map(|failure| Failed {
                        span: failure.span,
                        declares: failure.declares.clone(),
                    })
                    .collect(),
                &text,
            )),
            failures,
        },
        Err(failure) => Parsed {
            module: None,
            failures: std::iter::once(failure).chain(failures).collect(),
        },
    }
}

/// The parts of a module header the `Header` entry point parses: its modifier, its name,
/// its `exposing` list and where that list was written. `Module::from_declarations` takes
/// them as its first argument.
type Header = (Option<tokenizer::Token>, Name, Exposing, NodeSpan);

/// What [`parse_chunks`] makes of a source.
type Chunked = (
    Result<Header, Failure>,
    Vec<Import>,
    Vec<Declaration>,
    Vec<Failure>,
);

/// Cut `source` into chunks and parse each: the header, the imports and the other
/// declarations that parsed, each in source order, and the failures among the chunks
/// after the header, in source order. `text` is [`TokenizedText::of`] `source`, which the
/// grammar reads where the annotations of a `let` stand from.
///
/// Every `import` sits between the header and the first other declaration
/// (`docs/spec/modules.md`, *Where imports go*). A chunk opening on `import` is read with
/// the `Imports` entry point until a chunk that does not open on one has been seen, and
/// with `Decls` after it, which has no `import` among its alternatives and rejects it
/// as an unexpected token. A chunk counts as "another declaration" whether or not it
/// parsed, so an `import` after a broken declaration is still misplaced.
fn parse_chunks(source: &str, text: &TokenizedText) -> Chunked {
    // Of the collapsed text, which is what the tokens' offsets index.
    let end = chunk::end_of(&text.0);
    let tokens = tokenizer::make_tokenizer(source).map(|r| r.map_err(Error::from));
    let mut chunks = chunk::Chunks::new(tokens, end);
    let mut imports = vec![];
    let mut declarations = vec![];
    let mut failures = vec![];
    let mut declared_something = false;

    // A source with no tokens at all still has a header to fail, at its end.
    let header_chunk = chunks.next().unwrap_or_else(|| chunk::Chunk::empty(end));
    let in_facade = header_chunk.opens_facade();
    let header = match parse_chunk(&header_chunk, in_facade, text, |tokens| {
        grammar::HeaderParser::new().parse(text, tokens)
    }) {
        Ok((header, header_declarations)) => {
            declared_something = !header_declarations.is_empty();
            declarations.extend(header_declarations);
            Ok(header)
        }
        Err(error) => Err(Failure {
            span: header_chunk.span(),
            error,
            declares: None,
        }),
    };

    for chunk in chunks {
        let result = if chunk.opens_import() && !declared_something {
            parse_chunk(&chunk, in_facade, text, |tokens| {
                grammar::ImportsParser::new().parse(text, tokens)
            })
            .map(|chunk_imports| {
                imports.extend(chunk_imports);
            })
        } else {
            declared_something |= !chunk.opens_import();
            parse_chunk(&chunk, in_facade, text, |tokens| {
                grammar::DeclsParser::new().parse(text, tokens)
            })
            .map(|chunk_declarations| {
                declarations.extend(chunk_declarations);
            })
        };

        if let Err(error) = result {
            failures.push(Failure {
                span: chunk.span(),
                error,
                declares: chunk.declares(),
            });
        }
    }

    (header, imports, declarations, failures)
}

/// The tokens a grammar entry point reads: the layout pass's output.
type LayoutItem = Result<(BytePos, tokenizer::Token, BytePos), Error>;

/// Run one chunk through its own `Layout` and the grammar entry point `entry`.
///
/// A grammar error can be a layout rule seen from the grammar's side, which only the
/// layout pass can recognise, so it gets to explain the error first. What it asks back —
/// whether the chunk's tokens before a line parse on their own — is answered with the
/// same entry point, on a `Layout` that ends where that line starts. [`branch_arrow`]
/// answers the other question it asks.
///
/// Before that, two functions correct the error where it is about the `::` of a cons:
/// [`blaming_the_operator`] moves it to the operator before the rejected token, and
/// [`expecting_a_cons`] corrects what it says it expected. Each takes at most one more
/// parse of the chunk, up to the token it asks about. If the error is still the
/// grammar's once the layout pass has had its say, [`naming_the_keywords`] says which of the
/// soft keywords it expected are keywords there, which takes at most three more. `in_facade`
/// is whether the module is a `module foreign`, which only that function reads.
fn parse_chunk<T>(
    chunk: &chunk::Chunk,
    in_facade: bool,
    text: &TokenizedText,
    entry: impl Fn(
        &mut dyn Iterator<Item = LayoutItem>,
    ) -> Result<T, ParseError<BytePos, tokenizer::Token, Error>>,
) -> Result<T, Error> {
    let mut indented = layout::Layout::new(chunk.tokens.iter().cloned(), chunk.end);

    entry(&mut indented).map_err(|e| {
        // The layout pass's tokens of the chunk, up to the first one with `stop`'s value and
        // start. Two `CloseBlock`s injected at one offset are alike in both, so for the
        // second of them these end before the first.
        let tokens_before = |stop: &Spanned<BytePos, tokenizer::Token>| {
            let start = stop.span.start;
            let value = stop.value.clone();

            layout::Layout::new(chunk.tokens.iter().cloned(), chunk.end).take_while(
                move |item| !matches!(item, Ok((at, token, _)) if *at == start && *token == value),
            )
        };
        let reparse = |rejected: &Spanned<BytePos, tokenizer::Token>,
                       instead: &[tokenizer::Token]| {
            let start = rejected.span.start;
            let end = rejected.span.end;
            let mut tokens = tokens_before(rejected)
                .chain(instead.iter().map(|token| Ok((start, token.clone(), end))));

            entry(&mut tokens).err().map(Error::from)
        };
        // The last token of `tokens_before(rejected)`, an injected one included.
        let token_before = |rejected: &Spanned<BytePos, tokenizer::Token>| {
            tokens_before(rejected)
                .filter_map(Result::ok)
                .last()
                .map(|(start, token, end)| crate::position::spanned(start, end, token))
        };

        let error = after_a_name(e.into(), &chunk.tokens);
        let error = blaming_the_operator(error, token_before, reparse);
        let error = expecting_a_cons(error, reparse);
        let error = indented.explain(
            error,
            &chunk.tokens,
            |line_start| {
                let before = chunk.tokens.iter().take_while(|item| {
                    matches!(item, Ok(token) if token.span.start.absolute.0 < line_start.absolute.0)
                });
                entry(&mut layout::Layout::new(before.cloned(), line_start)).is_ok()
            },
            |line_start, branch_column| {
                branch_arrow(&chunk.tokens, text, line_start, branch_column)
            },
        );

        naming_the_keywords(error, in_facade, reparse)
    })
}

/// What `ConsSeparator` returns: an operator, with nothing listed as expected.
fn rejected_by_the_cons(token: &tokenizer::Token, expected: &[String]) -> bool {
    matches!(token, tokenizer::Token::Operator(_)) && expected.is_empty()
}

/// `error`, moved to the operator before the rejected token where `ConsSeparator` rejects
/// that operator, as the error `ConsSeparator` returns.
///
/// `ConsSeparator` runs only when a pattern can begin with the token after the operator.
/// Otherwise the grammar rejects that token, as in `a ++ ->`, and the mistake is the
/// operator.
///
/// `token_before` gives the token before the rejected one. When that is an operator other
/// than `::`, `reparse`, which is [`expecting_a_cons`]'s, parses the chunk up to the
/// operator with the operator and a `_` after it. `ConsSeparator` rejects the operator there
/// only where a cons was meant; in an expression, a type, an `infix` declaration or an
/// `exposing` list the grammar rejects a token itself.
fn blaming_the_operator(
    error: Error,
    token_before: impl FnOnce(
        &Spanned<BytePos, tokenizer::Token>,
    ) -> Option<Spanned<BytePos, tokenizer::Token>>,
    reparse: impl FnOnce(&Spanned<BytePos, tokenizer::Token>, &[tokenizer::Token]) -> Option<Error>,
) -> Error {
    use tokenizer::Token;

    let Error::UnexpectedToken { token, .. } = &error else {
        return error;
    };
    let operator = match token_before(token) {
        Some(before) if matches!(&before.value, Token::Operator(name) if name != "::") => before,
        _ => return error,
    };

    match reparse(&operator, &[operator.value.clone(), Token::Underscore]) {
        Some(Error::UnexpectedToken {
            token: rejected,
            expected,
            keywords,
        }) if rejected_by_the_cons(&rejected.value, &expected) => Error::UnexpectedToken {
            token: rejected,
            expected,
            keywords,
        },
        _ => error,
    }
}

/// `error`, with `::` among its expected tokens where the rejected token stands after a
/// pattern a cons could continue, and an operator nowhere in them.
///
/// The grammar reads the `::` of a cons pattern as any operator and has `ConsSeparator`
/// look at the spelling, so by itself it reports the wrong list twice over: none at all for
/// another operator, which it has already read when that action rejects it, and one that
/// holds every operator for any other token.
///
/// `reparse` parses the chunk again with the given tokens in place of the rejected one and
/// everything after it, and returns the error that gives. It is called at most once:
///
/// - For an operator `ConsSeparator` rejected, here or in [`blaming_the_operator`]'s
///   parse, with a token no production reads. The grammar then stops in the state it met
///   the operator in, and its error lists what that state accepts.
/// - For any other token where an operator was expected, with an operator and a pattern
///   after it. `ConsSeparator` is what rejects that operator only where a cons was meant; in
///   an expression the pattern is rejected in its turn.
///
/// The token replaced is the first one like the rejected one at its position. Only tokens
/// the layout pass injects can repeat at a position, and nothing after an injected token
/// continues a pattern, so stopping at an earlier one never answers that a cons was meant.
fn expecting_a_cons(
    error: Error,
    reparse: impl FnOnce(&Spanned<BytePos, tokenizer::Token>, &[tokenizer::Token]) -> Option<Error>,
) -> Error {
    use tokenizer::Token;

    let Error::UnexpectedToken {
        token,
        expected,
        keywords,
    } = error
    else {
        return error;
    };

    let expected = if rejected_by_the_cons(&token.value, &expected) {
        match reparse(&token, &[Token::EndOfFile]) {
            Some(Error::UnexpectedToken { expected, .. }) => with_the_cons(expected),
            _ => expected,
        }
    } else if expected.iter().any(|terminal| terminal == "op") {
        let probe = [Token::Operator("++".to_owned()), Token::Underscore];
        match reparse(&token, &probe) {
            Some(Error::UnexpectedToken {
                token: rejected,
                expected: none,
                ..
            }) if rejected_by_the_cons(&rejected.value, &none) => with_the_cons(expected),
            _ => expected,
        }
    } else {
        expected
    };

    Error::UnexpectedToken {
        token,
        expected,
        keywords,
    }
}

/// `error`, with the soft keywords that are a keyword where the rejected token stands, and
/// not only a lowercase name, in its `keywords`.
///
/// The expected tokens do not tell the two apart: a soft keyword is among them for either
/// reason. Where they hold no `lo_ident` there is nothing to tell, and this asks nothing.
///
/// `derived` (in a class or instance body) and `where` (after a class or instance head) are
/// told apart by the grammar. `reparse`, which is [`expecting_a_cons`]'s, puts the word in
/// place of the rejected token with a token no production reads after it, and the error
/// lists what may follow the word. That is what may follow any lowercase name unless the
/// word is also a keyword there. It takes one parse for each of the two words that is
/// expected and one for the name they are compared with, so three at most.
///
/// `unsafe` is not asked about, because the grammar reads the modifier in front of any
/// signature and it is canonicalization that rejects it on all but a facade's own
/// declarations. So it is a keyword where a declaration may begin, which is where `infix`
/// may stand, and only `in_facade`. The other soft keywords are a keyword only where no
/// lowercase name may stand.
///
/// As in `expecting_a_cons`, a repeated layout token makes `reparse` stop at the first of
/// them. That one was accepted, and no layout token is accepted where `derived` or `where`
/// is a keyword, so the answer is then that neither is one.
fn naming_the_keywords(
    error: Error,
    in_facade: bool,
    reparse: impl Fn(&Spanned<BytePos, tokenizer::Token>, &[tokenizer::Token]) -> Option<Error>,
) -> Error {
    use tokenizer::Token;

    let Error::UnexpectedToken {
        token, expected, ..
    } = error
    else {
        return error;
    };

    let expects = |terminal: &str| expected.iter().any(|e| e == terminal);
    let may_follow = |word: Token| match reparse(&token, &[word, Token::EndOfFile]) {
        Some(Error::UnexpectedToken { expected, .. }) => Some(expected),
        _ => None,
    };

    let mut keywords = vec![];
    if expects("lo_ident") {
        let asked: Vec<_> = [("derived", Token::Derived), ("where", Token::Where)]
            .into_iter()
            .filter(|(terminal, _)| expects(terminal))
            .collect();
        if !asked.is_empty() {
            let after_a_name = may_follow(Token::LowerIdentifier("a".to_owned()));
            keywords.extend(
                asked
                    .into_iter()
                    .filter(|(_, word)| may_follow(word.clone()) != after_a_name)
                    .map(|(terminal, _)| terminal),
            );
        }
        if in_facade && expects("infix") {
            keywords.push("unsafe");
        }
    }

    Error::UnexpectedToken {
        token,
        expected,
        keywords,
    }
}

/// `expected`, with the operator terminal replaced by the one operator a pattern takes.
fn with_the_cons(expected: Vec<String>) -> Vec<String> {
    expected
        .into_iter()
        .map(|terminal| match terminal.as_str() {
            "op" => "::".to_owned(),
            _ => terminal,
        })
        .collect()
}

/// Where the `->` of the `case` branch that starts at `line_start` begins, or `None` when no
/// branch can be told to start there. `branch_column` is the column the branches of the
/// `case` start on.
///
/// The tokens from `line_start` to the next `->` have to be a whole pattern, which the
/// grammar's `Pattern` entry point answers. The search for that `->` gives up at a later line
/// that starts at or left of `branch_column`, or, outside a bracket the pattern opened, at or
/// left of the column of `line_start`: what is written there is not more of this pattern.
///
/// A pattern may also have started on an earlier line: `Just`, and a deeper `x -> 2` under
/// it. So the answer is `None` too when a line above, left of this one and right of
/// `branch_column`, makes a whole pattern with what runs up to the `->`.
fn branch_arrow(
    tokens: &[chunk::RawToken],
    text: &TokenizedText,
    line_start: Position,
    branch_column: usize,
) -> Option<BytePos> {
    let tokens: Vec<_> = tokens
        .iter()
        .filter_map(|item| item.as_ref().ok())
        .collect();
    let first = tokens.partition_point(|token| token.span.start.absolute.0 < line_start.absolute.0);

    let mut arrow = None;
    let mut line = line_start.line;
    let mut brackets = 0usize;
    for (index, token) in tokens.iter().enumerate().skip(first) {
        let start = token.span.start;
        if start.line != line {
            line = start.line;
            if start.column <= branch_column || (brackets == 0 && start.column <= line_start.column)
            {
                return None;
            }
        }

        match token.value {
            tokenizer::Token::LPar | tokenizer::Token::LBracket | tokenizer::Token::LBrace => {
                brackets += 1;
            }
            tokenizer::Token::RPar | tokenizer::Token::RBracket | tokenizer::Token::RBrace => {
                brackets = brackets.saturating_sub(1);
            }
            tokenizer::Token::Arrow => {
                arrow = Some(index);
                break;
            }
            _ => (),
        }
    }
    let arrow = arrow?;

    let is_pattern = |from: usize| {
        let pattern = tokens[from..arrow].iter().map(|token| {
            Ok::<_, Error>((
                token.span.start.absolute,
                token.value.clone(),
                token.span.end.absolute,
            ))
        });

        grammar::PatternParser::new().parse(text, pattern).is_ok()
    };

    if !is_pattern(first) {
        return None;
    }

    for above in (0..first).rev() {
        let start = tokens[above].span.start;
        let opens_its_line = above == 0 || tokens[above - 1].span.start.line != start.line;
        if !opens_its_line {
            continue;
        }
        if start.column <= branch_column {
            break;
        }
        if start.column < line_start.column && is_pattern(above) {
            return None;
        }
    }

    Some(tokens[arrow].span.start.absolute)
}

/// `error`, with an [`Error::SpacedDot`]'s `continues_a_name` kept only when the token
/// right before the `.` is an uppercase name.
///
/// `From<ParseError>` sets the flag when the grammar would have accepted a `Dot` where it
/// met the `.`, and that holds after every operand a field access may be written on —
/// `a . b`, `1 .`, `r. name` — as well as after a name a qualification continues. Only
/// the second has a qualified name for the message to speak of, and the grammar's
/// expected tokens cannot tell the two apart, so this reads the token itself.
fn after_a_name(error: Error, tokens: &[chunk::RawToken]) -> Error {
    match error {
        Error::SpacedDot {
            dot,
            continues_a_name: true,
        } => {
            let before = tokens
                .iter()
                .filter_map(|item| item.as_ref().ok())
                .take_while(|token| token.span.start.absolute.0 < dot.start.0)
                .last();

            Error::SpacedDot {
                dot,
                continues_a_name: matches!(
                    before,
                    Some(token) if matches!(token.value, tokenizer::Token::UpperIdentifier(_))
                ),
            }
        }
        error => error,
    }
}

/// A part of a declared type. This is also used in type annotations.
///
/// Types with no arguments will be composed of exactly one `Type`.
/// As their name indicates, a type with arguments will requires more
/// `Type` as arguments. For example the optional type will require
/// one no-arg type: `Maybe Int` (this is another name for higher-kinded types)
///
/// # Why the span is a field rather than a wrapper
///
/// The three recursive nodes of this AST — `Type`, [`Pattern`] and [`Expression`] —
/// are each a struct pairing a [`NodeSpan`] with a `…Kind` enum, rather than the
/// enum wrapped in a `Spanned<BytePos, _>`. The difference shows up in the children:
/// here they stay `Box<Type>` and `Vec<Type>`, each carrying its own span, so a
/// reader matches `&t.kind` once per function instead of unwrapping a `.value` at
/// every child. `canonical/mod.rs` is that reader.
#[derive(Debug, PartialEq, Clone)]
pub struct Type {
    pub span: NodeSpan,
    pub kind: TypeKind,
}

#[derive(Debug, PartialEq, Clone)]
pub enum TypeKind {
    /// Type constructor
    Unqualified(Name, Vec<Type>),
    // TODO Qualified type eg Maybe.Maybe (or is it already merged in Unqualified ?)
    /// Type constructor →
    ///
    /// Applications of the type constructor → are written infix and
    /// associate to the right, so T → T' → T" stands for T → (T' → T").
    Arrow(Box<Type>, Box<Type>),
    /// Type variable
    Variable(Name),
    /// A tuple type, of two or three elements — see [`Tuple`].
    Tuple(Tuple<Type>),
    /// The unit type, `()`. Not a tuple: [`Tuple`] has no arity of zero.
    Unit,
    /// A record type, `{ label : Type, … }`, its fields in the order they were
    /// written. The grammar never builds one with no field.
    ///
    /// The order means nothing — a record type is a set of fields
    /// (`docs/spec/records.md`) — and it is kept only because this is the source as
    /// written: canonicalization is where the list becomes a set and where a repeated
    /// label is reported.
    Record(Vec<Field<Type>>),
}

/// One field of a record type, a record or an update, or one entry of a record
/// pattern: a label and what it was given, `label : Type`, `label = expr` or `label =
/// pattern`.
#[derive(Debug, PartialEq, Clone)]
pub struct Field<T> {
    pub label: Name,
    /// Where the label alone was written. A diagnostic about the label — a repeated
    /// one — points here, and the value carries a span of its own.
    pub label_span: NodeSpan,
    pub value: T,
}

impl<T> Field<T> {
    /// A field the parser built, its label at `label_span`.
    pub fn new(label: Name, label_span: NodeSpan, value: T) -> Field<T> {
        Field {
            label,
            label_span,
            value,
        }
    }
}

impl Type {
    /// A type the parser built, at the position its production captured.
    pub fn new(span: NodeSpan, kind: TypeKind) -> Type {
        Type { span, kind }
    }

    /// A type with no position — hand-built by a test. See [`NodeSpan`].
    pub fn bare(kind: TypeKind) -> Type {
        Type {
            span: NodeSpan::none(),
            kind,
        }
    }

    pub fn unqualified(span: NodeSpan, name: Name) -> Type {
        Type::new(span, TypeKind::Unqualified(name, Vec::default()))
    }

    pub fn unqualified_with(span: NodeSpan, name: Name, types: Vec<Type>) -> Type {
        Type::new(span, TypeKind::Unqualified(name, types))
    }
}

/// A Module is the top-level structure for a source file.
///
/// It contains everything in a source file.
///
///
/// The elm compiler declare a module as follow:
/// ```haskell
/// data Module =
///   Module
///     { _name    :: ModuleName.Canonical
///     , _exports :: Exports
///     , _docs    :: Src.Docs
///     , _decls   :: Decls
///     , _unions  :: Map.Map Name Union
///     , _aliases :: Map.Map Name Alias
///     , _binops  :: Map.Map Name Binop
///     , _effects :: Effects
///     }
/// ```
#[derive(Debug, PartialEq)]
pub struct Module {
    pub name: Name,
    pub binding_foreign: bool,
    pub exposing: Exposing,
    /// Where the header's `exposing (...)` was written, the keyword and the list together.
    /// A diagnostic about what the module exposes as a whole, rather than about one name
    /// in the list, points here.
    pub exposing_span: NodeSpan,
    pub imports: Vec<Import>,
    pub infixes: Vec<Infix>,
    pub types: Vec<UnionType>,
    /// Every `type alias` declaration, in source order.
    pub aliases: Vec<TypeAlias>,
    /// Every `class` declaration, in source order.
    pub classes: Vec<ClassDecl>,
    /// Every `instance` declaration, in source order.
    pub instances: Vec<InstanceDecl>,
    /// Every function, in the order its name first appears in the module, whether that
    /// first appearance is an annotation or a binding. Canonicalization reports a
    /// function's errors in this order, so it is what makes independent errors come out
    /// in the order they were written.
    pub functions: Vec<Function>,
    /// The declaration chunks that failed to parse, in source order.
    ///
    /// Only [`parse_recovering`] fills it: [`parse`] has no module to return when any
    /// declaration failed. A failed chunk that names a value is how canonicalization
    /// knows the name exists while nothing of it parsed, and one that names nothing is
    /// how it knows a name could be missing from the module's scope.
    pub failed: Vec<Failed>,
}

/// What `Module::from_declarations` has read of one function name so far: its
/// annotation, if any, and its bindings in source order.
///
/// Holding the two apart, rather than as the `Declaration`s they arrived as, is
/// what lets the step that assembles a [`Function`] consume typed values with no
/// case for a declaration that is neither.
#[derive(Default)]
struct FunctionParts {
    /// The first annotation read for the name. A repeated one is not kept: only where
    /// it was written is, in `repeated_annotations` and among the `pieces` below.
    annotation: Option<FunType>,
    /// Where each annotation after the first was written, in source order.
    repeated_annotations: Vec<NodeSpan>,
    bindings: Vec<Match>,
    /// Where in the module's declarations the annotation and each binding were read.
    positions: Positions,
    /// Every annotation and binding read, in source order: the index of its declaration,
    /// as [`Positions`] counts it, and where it was written.
    pieces: Vec<(usize, NodeSpan)>,
}

/// The parts gathered so far for `name`, added after every name already read if this is
/// its first appearance. `index` finds a name's place in `functions`.
fn function_parts<'a>(
    index: &mut HashMap<Name, usize>,
    functions: &'a mut Vec<(Name, FunctionParts)>,
    name: &Name,
) -> &'a mut FunctionParts {
    let at = *index.entry(name.clone()).or_insert_with(|| {
        functions.push((name.clone(), FunctionParts::default()));
        functions.len() - 1
    });
    &mut functions[at].1
}

/// Where the declarations that make one [`Function`] stood among the module's own.
///
/// A position is the index of the declaration in the list the grammar handed to
/// `Module::from_declarations`, which holds every declaration of the module in source
/// order: types, infixes, classes, instances, other functions' annotations and bindings
/// all take an index. Two declarations with consecutive indices therefore have no other
/// declaration between them, only the blank lines and comments the grammar does not
/// keep. A chunk that failed to parse ([`Module::failed`]) is not in that list and takes
/// no index, so two clauses with only a failed chunk between them read as consecutive. That
/// never blames a clause that is not apart; it only leaves one that is apart unreported
/// until the chunk parses, and the build has failed on the chunk by then.
///
/// Gathering a function's declarations by name, as `from_declarations` does, loses where
/// each stood; this keeps it, for the rules that are about where a declaration is
/// written rather than what it says.
///
/// An index cannot see what the grammar does not keep, so whether anything lies between
/// the annotation and the first clause is kept beside it, in [`Positions::placement`].
#[derive(Debug, PartialEq, Default, Clone)]
pub struct Positions {
    /// The position of the annotation, or `None` for a function with no annotation. When
    /// the name was annotated more than once, the first one's, which is the one kept.
    pub annotation: Option<usize>,
    /// The position of each binding, one for each element of [`Function::bindings`], in
    /// the same order. Increasing, since both are in source order.
    pub bindings: Vec<usize>,
    /// Where the annotation was written in relation to the first binding.
    pub placement: Placement,
}

/// Where an annotation stands in relation to the first binding of its name, read off the
/// source text, which the [`Positions`] index and the grammar's spans cannot say: the
/// grammar keeps neither a comment nor a blank line. A module's [`Function`] carries one in
/// its [`Positions`], and a `let`'s annotation in [`LetBinding::Annotation`].
///
/// `PartialEq` always returns `true`, for the reason [`NodeSpan`]'s does: this is where
/// something was written, which a module literal built by hand in a parser test cannot
/// know. A test that cares asserts on the field. `Placement::default()` records nothing,
/// which is what a `Function` built by hand has.
#[derive(Debug, Default, Clone)]
pub struct Placement {
    /// Whether the first binding starts on the line after the one the annotation ends
    /// on, with nothing in the source text between the two but the spaces that trail the
    /// annotation, that newline and the binding's indentation: no other declaration, no
    /// comment, not even one on the annotation's own line, and no blank line. `None` when
    /// there is no annotation, or no binding, or either has no position.
    ///
    /// A binding written above its annotation is `Some(false)`.
    pub annotation_directly_above: Option<bool>,
    /// The first binding as written, name included, which the `Match` it holds does not
    /// cover ([`Match::span`]). `NodeSpan::none()` when there is no binding.
    pub first_binding: NodeSpan,
}

impl PartialEq for Placement {
    fn eq(&self, _other: &Placement) -> bool {
        true
    }
}

/// The text a module's byte offsets index, to say what lies between two of its spans.
///
/// The offsets a span carries are into the text the tokenizer read, in which each `\r\n` is
/// one `\n` ([`tokenizer::collapse_newlines`]), and not into the raw source: indexing the raw
/// source drifts one byte per `\r\n` above the span. A line ends at a `\n` and nowhere else,
/// as it does for the tokenizer, so a lone `\r` is an ordinary character of its line.
struct TokenizedText(String);

impl TokenizedText {
    fn of(source: &str) -> TokenizedText {
        TokenizedText(tokenizer::collapse_newlines(source))
    }

    /// Whether the text from the end of `above` to the start of `below` is one newline, with
    /// nothing but spaces before it (trailing `above`) and after it (indenting `below`), or
    /// `None` when either has no position. A `below` that starts before `above` ends is not.
    fn directly_above(&self, above: NodeSpan, below: NodeSpan) -> Option<bool> {
        let (above, below) = (above.span()?, below.span()?);
        let (from, to) = (above.end.0 as usize, below.start.0 as usize);

        let gap = self
            .0
            .get(from..to)
            .and_then(|gap| gap.trim_start_matches(' ').strip_prefix('\n'));
        Some(gap.is_some_and(|indent| indent.bytes().all(|b| b == b' ')))
    }

    /// Fill the [`Placement`] of each annotation among the bindings of one `let`, against
    /// the first binding of its name. An annotation of a name no
    /// [`Function`](LetBinding::Function) binds is left as it is.
    fn place_let_annotations(&self, bindings: &mut [LetBinding]) {
        let mut first_bindings = HashMap::<Name, NodeSpan>::new();
        for binding in bindings.iter() {
            if let LetBinding::Function(function) = binding {
                first_bindings
                    .entry(function.name.clone())
                    .or_insert(function.span);
            }
        }

        for binding in bindings.iter_mut() {
            let LetBinding::Annotation(annotation, placement) = binding else {
                continue;
            };
            if let Some(&first_binding) = first_bindings.get(&annotation.name) {
                placement.first_binding = first_binding;
                placement.annotation_directly_above =
                    self.directly_above(annotation.span, first_binding);
            }
        }
    }
}

impl Module {
    /// The module `header` heads, its declarations gathered by kind and a function's by
    /// name. `text` is what the spans' byte offsets index.
    fn from_declarations(
        header: Header,
        imports: Vec<Import>,
        declarations: Vec<Declaration>,
        failed: Vec<Failed>,
        text: &TokenizedText,
    ) -> Module {
        let (modifier, name, exposing, exposing_span) = header;
        let binding_foreign = matches!(modifier, Some(tokenizer::Token::Foreign));

        let mut types = vec![];
        let mut aliases = vec![];
        let mut infixes = vec![];
        let mut classes = vec![];
        let mut instances = vec![];
        // A name's entry in `functions`, which is kept in the order the names first
        // appear: a `HashMap`'s own iteration order differs from one map to the next.
        let mut function_index = HashMap::<Name, usize>::new();
        let mut functions = Vec::<(Name, FunctionParts)>::new();

        // The declarations that make one function were parsed independently, so
        // each is bucketed under its name as it is read: the annotation in one
        // slot, the bindings in another, and where each was written in a third.
        for (position, declaration) in declarations.into_iter().enumerate() {
            match declaration {
                Declaration::Function(binding) => {
                    let parts = function_parts(&mut function_index, &mut functions, &binding.name);
                    parts.pieces.push((position, binding.span));
                    if parts.positions.bindings.is_empty() {
                        parts.positions.placement.first_binding = binding.span;
                    }
                    parts.positions.bindings.push(position);
                    parts.bindings.push(binding.pattern);
                }
                Declaration::FunctionType(annotation) => {
                    let parts =
                        function_parts(&mut function_index, &mut functions, &annotation.name);
                    parts.pieces.push((position, annotation.span));
                    if parts.annotation.is_some() {
                        // Reported by canonicalization, which has an error to report it
                        // with; the first annotation is the one kept.
                        parts.repeated_annotations.push(annotation.span);
                    } else {
                        parts.positions.annotation = Some(position);
                        parts.annotation = Some(annotation);
                    }
                }
                Declaration::Infix(i) => infixes.push(i),
                Declaration::Union(t) => types.push(t),
                Declaration::Alias(a) => aliases.push(a),
                Declaration::Class(c) => classes.push(c),
                Declaration::Instance(i) => instances.push(i),
            }
        }

        let chunks: Vec<Span<BytePos>> = failed.iter().map(|failed| failed.span).collect();
        let functions = functions
            .into_iter()
            .map(|(name, parts)| {
                let FunctionParts {
                    annotation,
                    repeated_annotations,
                    bindings,
                    mut positions,
                    pieces,
                } = parts;
                let spans = DeclarationSpans::gather(&pieces, &chunks);

                if let Some(annotation) = &annotation {
                    positions.placement.annotation_directly_above =
                        text.directly_above(annotation.span, positions.placement.first_binding);
                }

                // `annotation_span` is the annotation on its own, kept beside `spans`
                // because a type error points at the annotation to say where the
                // expected type came from. It is `none` for a function with no
                // annotation, and `spans` then holds the bindings alone.
                match annotation {
                    Some(FunType {
                        tpe,
                        context,
                        marked_unsafe,
                        span: annotation_span,
                        ..
                    }) => Function {
                        name,
                        tpe: Some(tpe),
                        context,
                        marked_unsafe,
                        bindings,
                        positions,
                        spans,
                        annotation_span,
                        repeated_annotations,
                    },
                    None => Function {
                        name,
                        tpe: None,
                        context: None,
                        marked_unsafe: false,
                        bindings,
                        positions,
                        spans,
                        annotation_span: NodeSpan::none(),
                        repeated_annotations,
                    },
                }
            })
            .collect::<Vec<_>>();

        Module {
            name,
            binding_foreign,
            exposing,
            exposing_span,
            imports,
            infixes,
            types,
            aliases,
            classes,
            instances,
            functions,
            failed,
        }
    }
}

/// `Function` represent a function declaration in the source code.
///
/// In _zelkova_, like in _Haskell_ but as opposed to _Elm_, we can
/// use pattern matching and multiple line to declare a function:
///
/// ```zel
/// map : (a -> b) -> Maybe a -> Maybe b
/// map f (Just value) = f value
/// map _ Nothing => Nothing
/// ```
///
/// Because of this syntax, a function is defined as a list of `Match`
/// statement, which each entry specifying a line. The parser will happily let
/// us define a function which doesn't match all cases, a later phase will
/// need to check this.
#[derive(Debug, PartialEq)]
pub struct Function {
    pub name: Name,
    pub tpe: Option<Type>,
    /// What the annotation wrote in front of `=>`, if anything — see
    /// [`FunType::context`]. Always `None` when `tpe` is.
    pub context: Option<Context>,
    /// True when this function's annotation was written `unsafe name : Type`.
    ///
    /// Read off the [`FunType`] that contributed the annotation, so a function
    /// with no annotation is never marked. See [`FunType::marked_unsafe`].
    pub marked_unsafe: bool,
    pub bindings: Vec<Match>,
    /// Where the annotation and each binding stood among the module's declarations; see
    /// [`Positions`].
    pub positions: Positions,
    /// Where the annotations and the bindings were written.
    ///
    /// A `Function` is assembled in `Module::from_declarations` out of declarations the
    /// grammar saw separately and the source may have written apart, so this can hold
    /// several spans; none of them covers another declaration.
    pub spans: DeclarationSpans,
    /// Where the `name : Type` annotation alone was written, or
    /// [`NodeSpan::none`] when the function has no annotation.
    ///
    /// `spans` above cannot answer "where does the expected type come from",
    /// because it also covers the body that contradicts it. A type error
    /// draws its secondary label — *expected because of this type annotation* —
    /// here.
    pub annotation_span: NodeSpan,
    /// Where each annotation of the name after the first was written, in source order:
    /// empty unless the name was annotated more than once. `tpe`, `context`,
    /// `marked_unsafe` and `annotation_span` are the first annotation's; nothing else of
    /// a repeated one is kept.
    pub repeated_annotations: Vec<NodeSpan>,
}

/// Exposing represent whether an import (or export) expose terms.
///
/// `Exposing::Explicit` represents a selection of term exported
/// (or imported) for a given module.
///
/// `Exposing::Open` means every top-level terms are exported, or when
/// used in imports, all exported terms are imported.
#[derive(Debug, PartialEq)]
pub enum Exposing {
    Open,
    Explicit(Vec<Exposed>),
}

/// A single name in an `exposing` list — either a module's header
/// (`module Foo exposing (bar)`) or an import's (`import Foo exposing (bar)`).
///
/// Like [`Type`], [`Pattern`] and [`Expression`], this is a span plus a kind rather
/// than a spanned enum; see [`Type`] for why. `ERR-9` added the span: before it, an
/// error naming one of these — `EnvError::ValueNotFound`, `Error::ExportNotFound` —
/// had nowhere finer than the whole `import`/`module` line to point at.
#[derive(Debug, PartialEq)]
pub struct Exposed {
    pub span: NodeSpan,
    pub kind: ExposedKind,
}

#[derive(Debug, PartialEq)]
pub enum ExposedKind {
    Lower(Name),
    Upper(Name, Privacy),
    Operator(Name),
}

impl Exposed {
    /// An exposed name the parser built, at the position its production captured.
    pub fn new(span: NodeSpan, kind: ExposedKind) -> Exposed {
        Exposed { span, kind }
    }

    /// An exposed name with no position — hand-built by a test. See [`NodeSpan`].
    pub fn bare(kind: ExposedKind) -> Exposed {
        Exposed {
            span: NodeSpan::none(),
            kind,
        }
    }
}

/// Privacy control how a custom type is exposed.
///
/// For example, given the following type:
/// ```zel
/// type MyType = VariantA | VariantB
/// ```
///
/// When importing or exporting this type, we have
/// two privacy settings:
/// - public: `MyType(..)`. In this mode the variant
///   constructors are made public to other modules.
/// - private: `MyType`. In this mode the custom type
///   is behaving as an opaque type. Other module can't
///   know what's inside this type.
#[derive(Debug, PartialEq)]
pub enum Privacy {
    Public,
    Private,
}

/// A Declaration is a top-level block and is the basis for a `Module`.
#[derive(Debug, PartialEq)]
pub enum Declaration {
    Function(FunBinding),
    FunctionType(FunType),
    /// Union types are also called custom types in Elm
    Union(UnionType),
    Alias(TypeAlias),
    Infix(Infix),
    Class(ClassDecl),
    Instance(InstanceDecl),
    // ports will end up here
}

/// A `class` declaration: `class Eq a => Comparable a where`, and the members under it.
///
/// Nothing in it is checked. The head is what the grammar read as one constrained type,
/// split into its context and the rest, and a head that is not shaped like a class name
/// applied to a variable is still a `ClassDecl`.
#[derive(Debug, PartialEq)]
pub struct ClassDecl {
    /// What was written in front of the head's `=>`: the class's superclasses.
    pub context: Option<Context>,
    /// The head after `=>`, or the whole head when there is no context.
    pub head: Type,
    /// The body, in the order written.
    pub members: Vec<ClassMember>,
    /// Where the head line was written, `class` through `where`.
    pub span: NodeSpan,
}

/// One entry of a class body.
#[derive(Debug, PartialEq)]
pub enum ClassMember {
    /// `name : Type`. The signature's own `context` and `marked_unsafe` are kept as
    /// written; both are errors in a class body and neither is dropped here.
    Signature(FunType),
    /// `derived name`, with the bindings that define the derivation under it.
    Derivation(Derivation),
}

/// A derivation in a class body: `derived compare` and the bindings under it.
///
/// The bindings are a list of ordinary function bindings. Which names a derivation has to
/// hold is not the parser's to say.
#[derive(Debug, PartialEq)]
pub struct Derivation {
    /// The member the derivation is for.
    pub member: Name,
    /// The bindings, in the order written. The grammar never builds one with none.
    pub bindings: Vec<FunBinding>,
    /// Where `derived name` was written.
    pub span: NodeSpan,
}

/// An `instance` declaration: `instance Eq a => Eq (Box a) where`, and its body.
///
/// The head is kept as the grammar read it, as in [`ClassDecl`].
#[derive(Debug, PartialEq)]
pub struct InstanceDecl {
    /// What was written in front of the head's `=>`.
    pub context: Option<Context>,
    /// The head after `=>`, or the whole head when there is no context.
    pub head: Type,
    pub body: InstanceBody,
    /// Where the head line was written, `instance` through `where`.
    pub span: NodeSpan,
}

/// What stands under an instance's `where`: the one word `derived`, or a binding per
/// member. The grammar has no production for both.
#[derive(Debug, PartialEq)]
pub enum InstanceBody {
    /// The body is the word `derived`, and where that word was written.
    Derived(NodeSpan),
    /// The bindings in the order written; none when nothing is under the `where`.
    Bindings(Vec<FunBinding>),
}

/// A representation of the `import` declaration
#[derive(Debug, PartialEq)]
pub struct Import {
    /// The name of the module being imported
    pub name: Name,
    pub alias: Option<Name>,
    pub exposing: Exposing,
    /// Where the whole `import …` line was written.
    pub span: NodeSpan,
}

/// Represents the type signature of a particular function
#[derive(Debug, PartialEq, Clone)]
pub struct FunType {
    pub name: Name,
    /// The type after `=>`, or the whole annotation when there is no context.
    pub tpe: Type,
    /// What was written in front of `=>` — `Comparable a` in
    /// `min : Comparable a => a -> a -> a` — or `None` for an unconstrained
    /// annotation. See [`Context`] for why its elements are types.
    ///
    /// A context is a property of a *signature*, so it lives on the signature
    /// rather than as a [`TypeKind`] variant. `TypeKind` is the shape of every type
    /// the parser builds, variants and nested arguments included, and a
    /// `Constrained` case there would be one that every match over it had to handle
    /// while only ever being legal at the top of an annotation. Here the grammar
    /// cannot put one anywhere else, and a `class` or `instance` head — the other
    /// place `=>` is written — reuses the same production and the same pair.
    pub context: Option<Context>,
    /// True when the annotation was written `unsafe name : Type`.
    ///
    /// The word only means something on a [facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html)
    /// signature, where it declares a plain function instead of the effect a
    /// facade declares by default. The grammar accepts it on any annotation, and
    /// canonicalization is what rejects one outside a `module foreign` header.
    pub marked_unsafe: bool,
    /// Where the annotation — `unsafe name : Type`, modifier included — was
    /// written.
    pub span: NodeSpan,
}

/// The constraints written in front of an annotation's `=>`: one, or a
/// parenthesised, comma-separated list of any length.
///
/// Each element is a [`Type`] and not yet a constraint, because the grammar cannot
/// tell the two apart: `(Comparable k, Eq v)` is the same tokens as a two-tuple
/// type, so a context of up to three is parsed as a type and split here by
/// `Context::from_type`, and anything type-shaped can be an element, `Int -> Int`
/// included. Canonicalization is what checks that each one is shaped like a
/// constraint.
///
/// A list of any length rather than a [`Tuple`]: a context has no arity limit,
/// and a tuple type keeps its own.
#[derive(Debug, PartialEq, Clone)]
pub struct Context {
    /// What was written between the parentheses, in order, or the one constraint
    /// written without them.
    pub constraints: Vec<Type>,
    /// Where the context was written: a list's parentheses included, a single
    /// constraint's own span otherwise.
    pub span: NodeSpan,
}

impl Context {
    /// Read a context the grammar parsed as a type. A tuple type is the list, its
    /// elements the constraints; any other type is one constraint. Only the
    /// outermost tuple is the list — one nested inside it stays an element, for
    /// canonicalization to reject.
    fn from_type(context: Type) -> Context {
        let span = context.span;
        let constraints = match context.kind {
            TypeKind::Tuple(Tuple::Two(a, b)) => vec![*a, *b],
            TypeKind::Tuple(Tuple::Three(a, b, c)) => vec![*a, *b, *c],
            kind => vec![Type { kind, span }],
        };

        Context { constraints, span }
    }
}

#[derive(Debug, PartialEq)]
pub struct UnionType {
    pub name: Name,
    pub type_arguments: Vec<Name>,
    pub variants: Vec<Type>, // TODO Restrict to Type::Unqualified
    /// Where the whole `type … = …` declaration was written.
    pub span: NodeSpan,
}

/// `type alias Name a = Type`: a second name for a type. It declares no constructor.
#[derive(Debug, PartialEq)]
pub struct TypeAlias {
    pub name: Name,
    pub type_arguments: Vec<Name>,
    /// The type to the right of the `=`.
    pub tpe: Type,
    /// Where the whole `type alias … = …` declaration was written.
    pub span: NodeSpan,
}

/// The tightest precedence an `infix` declaration may give an operator; the loosest is
/// `0`. The range is [`docs/spec/declarations.md`](https://francois.monniot.eu/zelkova-lang/spec/declarations.html#precedence-is-0-through-9)'s
/// rule, and the `Infix` production in `grammar.lalrpop` is where it is enforced.
pub(crate) const MAX_INFIX_PRECEDENCE: u8 = 9;

#[derive(Debug, PartialEq)]
pub struct Infix {
    pub operator: Name,
    pub associativity: Associativity,
    /// The operator's declared precedence, exactly as written after `infix`; the
    /// grammar admits `0` through `MAX_INFIX_PRECEDENCE` and nothing else.
    ///
    /// The parser does nothing with this beyond carrying it forward — `InfixExpr`
    /// has no operator table to consult, since an operator's declaration may live
    /// in another module not yet canonicalized (see [`ExpressionKind::InfixChain`]).
    /// Canonicalization is where a higher precedence ends up binding tighter
    /// (grouped first), by re-associating a flat run of operators against this
    /// field once every operator in it has resolved through the infix
    /// environment.
    pub precedence: u8,
    pub function_name: Name,
    /// Where the whole `infix … = …` declaration was written.
    pub span: NodeSpan,
}

#[derive(Debug, PartialEq, Copy, Clone)]
pub enum Associativity {
    Left,
    None,
    Right,
}

/// A `FunBinding` is one of the (possibly multiple) function declaration.
///
/// ## Examples
///
///
/// `const = 42` in Zelkova will result in the following AST:
/// ```text
/// Declaration::Function(
///     FunBinding {
///         name: Name("const"),
///         patterns: Match {
///             pattern: [],
///             body: Expression::Lit(Literal::Int(42)),
///         }
///     }
/// )
/// ```
///
///
/// `identity x y = x` in Zelkova will result in the following AST:
/// ```text
/// Declaration::Function(
///     FunBinding {
///         name: Name("identity"),
///         pattern: Match {
///             patterns: [ Pattern::Var(Name("x")), Pattern::Var(Name("y")) ],
///             body: Expression::Var(Name("x")),
///         ]
///     }
/// )
/// ```
#[derive(Debug, PartialEq, Clone)]
pub struct FunBinding {
    pub name: Name,
    pub pattern: Match,
    /// Where this one binding — patterns and body — was written.
    pub span: NodeSpan,
}

impl FunType {
    /// Build a signature out of the pieces the grammar captured. The grammar has
    /// one production per way of spelling the name and the `unsafe` modifier, and
    /// this is the body they share; `constrained` is what `ConstrainedType`
    /// produced, the context first.
    fn assemble(
        name: Name,
        constrained: (Option<Context>, Type),
        marked_unsafe: bool,
        span: NodeSpan,
    ) -> FunType {
        let (context, tpe) = constrained;

        FunType {
            name,
            tpe,
            context,
            marked_unsafe,
            span,
        }
    }
}

impl FunBinding {
    /// Build a binding out of the pieces the grammar captured.
    ///
    /// The grammar has one production per way of spelling the name — an ordinary
    /// lowercase name, or the soft keyword `unsafe` used as one — and this is the
    /// body they share. `l` is the start of the name, `ml` the start of the
    /// patterns; both ends come from the expression rather than an `@R`, for the
    /// reason `FunBinding`'s productions in `grammar.lalrpop` set out.
    fn assemble(
        name: Name,
        l: crate::position::BytePos,
        ml: crate::position::BytePos,
        patterns: Vec<Pattern>,
        expr: Expression,
    ) -> FunBinding {
        let span = NodeSpan::to_end_of(l, expr.span);
        let match_span = NodeSpan::to_end_of(ml, expr.span);

        FunBinding {
            name,
            pattern: Match {
                patterns,
                body: expr,
                span: match_span,
            },
            span,
        }
    }
}

/// The match structure is composed of a serie of patterns and an associated expression
#[derive(Debug, PartialEq, Clone)]
pub struct Match {
    pub patterns: Vec<Pattern>,
    pub body: Expression,
    /// The patterns and the body, from the first pattern to the last byte of the
    /// expression. It excludes the function's name, which the enclosing
    /// [`FunBinding`] span covers.
    pub span: NodeSpan,
}

/// A pattern is the left handside of a pattern-match expression
///
/// A pattern-matching expression can be present in function declaration
/// or as part of the `case of` syntax.
///
/// ## Missing Patterns
/// - `Alias Pattern (Name)`
/// - `Ctor Name [Pattern]`
/// - `CtorQual Name Name [Pattern]`
/// - `List [Pattern]`
/// - `Cons Pattern Pattern`
#[derive(Debug, PartialEq, Clone)]
pub struct Pattern {
    pub span: NodeSpan,
    pub kind: PatternKind,
}

#[derive(Debug, PartialEq, Clone)]
pub enum PatternKind {
    Variable(Name),
    Literal(Literal),
    /// A tuple pattern, of two or three elements — see [`Tuple`].
    Tuple(Tuple<Pattern>),
    /// The unit pattern, `()`, which matches the one value of the unit type.
    Unit,
    Constructor(Name, Vec<Pattern>),
    Anything,
    /// A record pattern, `{ label = pattern, … }`, its entries in the order they were
    /// written. The grammar never builds one with no entry.
    ///
    /// The shorthand `{ label }` arrives here already desugared to `label = label`, a
    /// [`Variable`](PatternKind::Variable) of the label's own name spanned at the
    /// label, so this is the one shape a record pattern has. A pattern names a subset
    /// of a record's fields (`docs/spec/records.md`), so the entries are not a record
    /// type's whole set; canonicalization is where a repeated label is reported.
    Record(Vec<Field<Pattern>>),
    /// A bracket pattern, `[a, b]`: its elements in the order written, none for `[]`.
    ///
    /// Canonicalization reads it as the `Cons` chain its elements spell out around a
    /// `Nil` and keeps no node of its own for it (`docs/spec/lists.md`, *Lists in
    /// patterns*), so nothing after the parser meets a list pattern.
    List(Vec<Pattern>),
    /// A cons pattern, `first :: rest`: the pattern for the first element and the pattern
    /// for the rest of the list. `a :: b :: rest` is `a :: (b :: rest)`, so a chain nests
    /// in the second.
    ///
    /// Read by canonicalization as `Cons first rest`, as [`List`](PatternKind::List) is;
    /// the `::` is a form of the pattern grammar and is never looked up as an operator
    /// (`docs/decisions/dec-5.md`).
    Cons(Box<Pattern>, Box<Pattern>),
}

impl Pattern {
    /// A pattern the parser built, at the position its production captured.
    pub fn new(span: NodeSpan, kind: PatternKind) -> Pattern {
        Pattern { span, kind }
    }

    /// A pattern with no position — hand-built by a test. See [`NodeSpan`].
    pub fn bare(kind: PatternKind) -> Pattern {
        Pattern {
            span: NodeSpan::none(),
            kind,
        }
    }
}

/// An Expression
///
/// Like [`Type`] and [`Pattern`], this is a span plus a kind rather than a spanned
/// enum; see [`Type`] for why.
#[derive(Debug, PartialEq, Clone)]
pub struct Expression {
    pub span: NodeSpan,
    pub kind: ExpressionKind,
}

#[derive(Debug, PartialEq, Clone)]
pub enum ExpressionKind {
    Lit(Literal),                                  // Literal, as other are fully named
    Application(Box<Expression>, Box<Expression>), // TODO Rename Apply ?
    Variable(Name),                                // TODO Qualified variable
    TypeConstructor(Name),
    /// A tuple expression, of two or three elements — see [`Tuple`].
    Tuple(Tuple<Expression>),
    /// The unit value, `()`.
    Unit,
    Case(Box<Expression>, Vec<CaseBranch>),
    If(Box<Expression>, Box<Expression>, Box<Expression>),
    /// A run of infix operator applications, exactly as the grammar saw them —
    /// `a * b + c` is `InfixChain(a, [(*, _, b), (+, _, c)])`, not a tree.
    ///
    /// The grammar has no operator table: an operator's `infix` declaration may
    /// live in another module, resolved only once canonicalization has that
    /// module's `Interface` in hand, so `InfixExpr` cannot decide precedence or
    /// associativity while parsing. It hands this flat sequence to
    /// canonicalization instead — each tuple is one operator's name, the span it
    /// was written at (which an invented `Application` node takes, the same way
    /// the previous right-recursive rewrite did), and the operand to its right —
    /// and canonicalization re-associates it into nested `Application` nodes
    /// once it has resolved every operator through the infix environment. See
    /// `canonical::Expression::from_parser`'s `InfixChain` arm.
    InfixChain(Box<Expression>, Vec<(Name, NodeSpan, Expression)>),
    /// An operator named as a value, `(+)`: the operator's symbol, with the expression's
    /// own span covering the parentheses as well.
    ///
    /// The operator is not a value name, so canonicalization resolves it through the
    /// infix environment, as it does an operator of an [`InfixChain`](ExpressionKind::InfixChain),
    /// and what comes out is an ordinary reference to the function its `infix`
    /// declaration names.
    Operator(Name),
    /// A prefix negation, `-e`: where the `-` alone was written, and the operand it
    /// negates. The expression's own span covers both.
    ///
    /// It is not an operator application. Canonicalization reads it as `Basics.negate`
    /// applied to the operand, naming `negate` by its declaration rather than through
    /// scope (`docs/spec/expressions.md`, *Prefix negation*).
    Negate(NodeSpan, Box<Expression>),
    /// A record, `{ label = expr, … }`. The grammar never builds one with no field.
    ///
    /// The fields stay in the order they were written, here and in the canonical
    /// AST. Unlike a record type's, that order means something: each field is a
    /// subexpression, and subexpressions are evaluated left to right
    /// (`docs/spec/evaluation-semantics.md`).
    Record(Vec<Field<Expression>>),
    /// An update, `{ expr | label = expr, … }`: the record `expr` evaluates to, with
    /// the named fields replaced. The fields keep their written order, as a
    /// [`Record`](ExpressionKind::Record)'s do.
    Update(Box<Expression>, Vec<Field<Expression>>),
    /// A field access, `r.name`: the record, the label, and where the label alone was
    /// written. The expression's own span covers the whole `r.name`.
    ///
    /// The record is never a bare constructor name: `Widget.size` is a qualified name,
    /// and the grammar's `Accessible` says why that leaves the constructor out.
    Access(Box<Expression>, Name, NodeSpan),
    /// An accessor, `.name`, the function reading that field: the label, and where the
    /// label alone was written. The expression's own span covers the `.` as well.
    Accessor(Name, NodeSpan),
    /// A list literal, `[a, b, c]`: its elements in the order written, none for `[]`.
    ///
    /// Canonicalization reads it as the `Cons` chain its elements spell out and keeps
    /// no node of its own for it (`docs/spec/lists.md`, *List literals*), so nothing
    /// after the parser meets a list literal.
    List(Vec<Expression>),
    /// `let bindings in expression`: the bindings in the order written, never none, and
    /// the expression after `in`.
    ///
    /// The bindings are the declaration productions themselves, an annotation and a
    /// function binding exactly as a module writes them, plus the destructuring form a
    /// module's top level does not have. Nothing groups an annotation with its binding
    /// here, as nothing does for a module's declarations until
    /// `Module::from_declarations`: that is canonicalization's job for a `let`.
    Let(Vec<LetBinding>, Box<Expression>),
    /// A lambda, `\x -> e`: its one parameter and its body. A lambda written with several
    /// parameters is one node for each, nested, and nothing here says which spelling was
    /// used (see `lambda`).
    Lambda(Box<Pattern>, Box<Expression>),
}

/// One binding of a `let`, as written (`docs/spec/expressions.md`, *`let … in`*).
#[derive(Debug, PartialEq, Clone)]
pub enum LetBinding {
    /// `name : Type`, the production a module's annotation is read with, and where it
    /// stands in relation to the first [`Function`](LetBinding::Function) of the `let`
    /// that binds `name`. With no such binding the [`Placement`] records nothing.
    Annotation(FunType, Placement),
    /// `name patterns = expression`, the production a module's binding is read with.
    Function(FunBinding),
    /// `pattern = expression`, where the pattern is not a lone variable: a lone variable
    /// is a [`Function`](LetBinding::Function) with no parameters. `span` covers the
    /// pattern through the end of the expression.
    Destructure {
        pattern: Pattern,
        body: Expression,
        span: NodeSpan,
    },
}

impl Expression {
    /// An expression the parser built, at the position its production captured.
    pub fn new(span: NodeSpan, kind: ExpressionKind) -> Expression {
        Expression { span, kind }
    }

    /// An expression with no position — hand-built by a test. See [`NodeSpan`].
    pub fn bare(kind: ExpressionKind) -> Expression {
        Expression {
            span: NodeSpan::none(),
            kind,
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct CaseBranch {
    pub pattern: Pattern,
    pub expression: Expression,
    /// The whole branch, from the pattern to the last byte of its expression.
    pub span: NodeSpan,
}

/// A literal
#[derive(Debug, PartialEq, Clone)]
pub enum Literal {
    Int(i64),
    Float(f64),
    Char(char),
    /// A string literal, its escape sequences already replaced by the characters
    /// they name.
    String(String),
}
