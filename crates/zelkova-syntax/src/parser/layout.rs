//! Simplify the indentation manager for the parser
//! by doing it in before the token iterator is passed to the parser.

use super::chunk::{RawToken, can_start_declaration};
use super::error::Error;
use super::tokenizer::Token;
use crate::position::{BytePos, Position, Span, Spanned, spanned};
use log::trace;
use std::cmp::Ordering;
use std::iter::FusedIterator;

#[derive(Debug, PartialEq, Clone)]
pub enum LayoutError {
    /// A token left of the column the block it is in allows. `offside` is that block, and
    /// `column` what the block asks of the token's column.
    LayoutError {
        offside: Offside,
        /// Boxed to keep `parser::Error` under the size clippy's `result_large_err`
        /// allows.
        token: Box<Spanned<Position, Token>>,
        column: RequiredColumn,
    },
    /// A line indented past column 1 at the top level, which the grammar read
    /// as a continuation of the declaration above it although that declaration
    /// was already complete, and which starts the way a declaration does.
    ///
    /// A top-level declaration begins in column 1, and a line indented past it
    /// continues the declaration above (`docs/spec/layout.md`, *Top-level
    /// declarations*). The layout pass cannot tell such a line from an ordinary
    /// continuation on its own — `module M exposing` followed by an indented
    /// `(f)` is one — so it only records the first token of each top-level
    /// continuation line, and `Layout::explain` raises this error once the
    /// grammar has rejected that line, or in place of a `LambdaSpansLines` for it. `token`
    /// is the line's first token, and `declaration_line` is the line the declaration above
    /// began on.
    IndentedDeclaration {
        token: Spanned<Position, Token>,
        declaration_line: usize,
    },
    /// The first member of a class or instance body, or the first binding of a
    /// derivation, sits on the line that opened the body instead of on a line of its
    /// own (`class C a where m : a -> Int`). `docs/spec/type-classes.md` has the rule:
    /// the first member starts a line indented past the declaration.
    MemberOnOpeningLine { token: Spanned<Position, Token> },
    /// The `where` of a class or instance head is the first token of its line.
    WhereOnItsOwnLine { token: Spanned<Position, Token> },
    /// An `in` that is neither on the line of its `let` nor the first token of a line
    /// right of the block the `let` sits in and no further right than the `let` itself.
    /// `docs/spec/layout.md`, *`let … in`*, has the rule.
    MisplacedIn {
        token: Spanned<Position, Token>,
        let_column: usize,
        let_line: usize,
        /// The column of the block the `let` sits in, which an `in` of its own line has
        /// to be right of: the declaration's, the `case` branch's pattern's, or the
        /// enclosing `let` binding's.
        enclosing_column: usize,
    },
    /// A line indented past its declaration that sits left of the column the members of
    /// the body above it start on, so it is neither one of them nor the end of the body.
    /// `member_column` is the column the members start on.
    MisalignedMember {
        token: Spanned<Position, Token>,
        member_column: usize,
    },
    /// The first token of a `case` branch that starts right of `branch_column`, the column
    /// the first branch of its `case` fixed. `docs/spec/layout.md`, *The first branch fixes
    /// the column for all of them*, has the rule.
    ///
    /// The layout pass reads such a line as more of the branch above it, which any deeper
    /// line may be, so `Layout::explain` raises this once the line is known to be in error.
    MisalignedBranch {
        token: Spanned<Position, Token>,
        branch_column: usize,
        /// Set when the line also ended a `case` in the branch body above, whose branches
        /// start on this column: the line may have been meant for either `case`.
        nested_column: Option<usize>,
    },
    /// A token of a lambda that sits on a later line than the lambda's `\`, which is on
    /// `lambda_line`. `docs/spec/expressions.md`, *Lambdas*, has the rule: a lambda is
    /// written on one line. The layout pass's `lambda_step` says where a lambda ends.
    ///
    /// `token` is the first token of a later line. `operator_follows` is set when it is an
    /// operator and the text before it could have been the end of an expression: what the
    /// lambda sits in may then have been meant to go on, as in a pipeline, so the lambda
    /// wants parentheses. It is clear when the lambda's body goes on, or may.
    ///
    /// `Layout::explain` turns this error into [`LayoutError::IndentedDeclaration`] when
    /// `token` opens an indented declaration, and into [`LayoutError::MisalignedBranch`] when
    /// it opens a misindented `case` branch.
    LambdaSpansLines {
        token: Spanned<Position, Token>,
        lambda_line: usize,
        operator_follows: bool,
    },
    /// The first token of the file does not start in column 1: something, in practice
    /// spaces, comes before it on its line. `docs/spec/layout.md`, *A file starts at
    /// column 1*, has the rule. `token` is that first token, and its start column is how
    /// far in it sits.
    LeadingIndentation { token: Spanned<Position, Token> },
}

/// The column a [`LayoutError::LayoutError`] token had to start on.
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum RequiredColumn {
    /// This column or any to its right.
    AtLeast(usize),
    /// This column and no other: every branch of a `case` starts on the column of the
    /// first one, and every binding of a `let` likewise.
    On {
        column: usize,
        /// Set for a `case` written in the body of a branch of another: the column that
        /// one's branches start on, which the token is to the right of.
        around: Option<usize>,
        /// Set when the block has a branch body or a binding above the token, which the
        /// token's line may have been meant to go on with: it then has to be right of
        /// `column`.
        after_body: bool,
    },
}

/// What [`Layout::members_step`], [`Layout::let_step`] and [`Layout::bracket_step`] did
/// with a token.
enum MembersStep {
    /// The block token it emits for the token, which is set aside to be read again.
    Emit(Spanned<Position, Token>),
    /// The token, handed back for the rest of `handle_next_token` to read.
    Pass(Spanned<Position, Token>),
}

/// Whether the line `first` starts reads as a top-level declaration rather than as more of
/// an expression: it opens on a reserved word only a declaration has, or on a name, with an
/// `=` or a `:` later on the line that no bracket and no `let` of the line holds.
fn opens_a_declaration(first: &Spanned<Position, Token>, tokens: &[RawToken]) -> bool {
    if matches!(
        first.value,
        Token::Type | Token::Import | Token::Infix | Token::Class | Token::Instance
    ) {
        return true;
    }

    if !can_start_declaration(&first.value) {
        return false;
    }

    let line = tokens
        .iter()
        .filter_map(|item| item.as_ref().ok())
        .skip_while(|token| token.span.start.absolute.0 < first.span.start.absolute.0)
        .take_while(|token| token.span.start.line == first.span.start.line);
    let mut brackets = 0usize;

    for token in line {
        match token.value {
            Token::LPar | Token::LBracket | Token::LBrace => brackets += 1,
            Token::RPar | Token::RBracket | Token::RBrace => brackets = brackets.saturating_sub(1),
            Token::Let => return false,
            Token::Equal | Token::Colon if brackets == 0 => return true,
            _ => (),
        }
    }

    false
}

/// Whether the last lambda opened before `position` has a token of its body before it: the
/// closest `\` or `->` going back from there is an `->`, and not the very last token.
fn lambda_body_begun(tokens: &[RawToken], position: Position) -> bool {
    let before: Vec<&Token> = tokens
        .iter()
        .filter_map(|item| item.as_ref().ok())
        .take_while(|token| token.span.start.absolute.0 < position.absolute.0)
        .map(|token| &token.value)
        .collect();

    before
        .iter()
        .rposition(|token| matches!(token, Token::Backslash | Token::Arrow))
        .is_some_and(|last| *before[last] == Token::Arrow && last + 1 < before.len())
}

/// Apply the offside rule to a token stream, injecting `OpenBlock`/`CloseBlock`
/// so the parser does not have to track indentation itself.
///
/// **The returned iterator stops at the first `Err`.** A consumer which drains
/// it fully therefore observes at most one error, ever, and then terminates —
/// a layout error is not recoverable by the iterator, so replaying past it
/// would repeat that error without bound (`BUG-4`). It is a `FusedIterator`,
/// so `.fuse()` is a no-op. See `Layout` and its `Iterator::next` for the
/// reasoning.
///
/// `end` is where the input ends: the blocks still open when `iter` runs out are
/// closed there.
pub fn layout<I: Iterator<Item = Result<Spanned<Position, Token>, Error>>>(
    iter: I,
    end: Position,
) -> impl FusedIterator<Item = Result<(BytePos, Token, BytePos), Error>> {
    Layout::new(iter, end)
}

/// Context represent the kind of expression we are looking at.
///
/// It let us associate context-aware indentation rules
///
/// ## Elm Rules
///
/// Elm has surprisingly few indentation rules:
/// - `case <> of` must be followed by branches on indent + 1 level, and the content of each branch must be indent + 1 if on a next line
/// - `let <> in`: the first block must be indent + 1 compared to the let keyword, and the in expression must be on indent + 1 of the _parent_ block
///   Zelkova keeps the first rule and makes `in` sit on its `let`'s line, or on a line of its own right of the enclosing block and no further right than the `let` (`DEC-29`).
/// - top level declaration body must either be one liner or be in an opened block at indent + 1 (this apply to function, custom types or type alias)
/// - function application have no rules on where they should be. Meaning the let/in and case/of rules apply.
///
/// We will start with those rules, but will probably implement a "strict mode" along the road to enforce some convention on
/// indentation. Probably something loosely based on what elm-format recommend. Let's be draconian and enforce uniformity :pirate:.
///
/// ## Examples
/// Here is an example of context for a pattern matching expression
///
/// ```text
///    case maybe of
///         |---| is a CaseExpression
/// |-   Just value ->       -|
/// |      Just (f value)    -|- is a CaseBranch
/// |    Nothing ->        -|
/// |-     Nothing         -|- is a second CaseBranch
/// |
/// |-- is a `CaseBlock`
/// ```
///
/// `Context` and `Offside` are `Copy`: `handle_next_token` has to read the
/// current context and then mutate the context stack, so it takes a copy of
/// the top of the stack to release the borrow. Keep any future variant small
/// enough that this stays true.
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Context {
    /// Context for the expression a pattern matching will match on. Carries
    /// the column of the `case` keyword itself. When this context is popped
    /// on seeing `of`, that column is stashed in `Layout::case_of_column` so
    /// the branch block can later check its own column against it: the
    /// branch block's minimum column is required to sit strictly right of
    /// `case`'s own (`BUG-10`).
    CaseExpression(usize),

    /// Context for the block containing the different matches of a catch/of
    /// A case block minimum indentation is set by the first token after the block is opened.
    ///
    /// The `case` keyword's own column lives in `Layout::case_of_column`
    /// rather than on this variant: widening `CaseBlock` by a `usize` pushes
    /// `Context` from 16 to 24 bytes, and `CompilationError` — which embeds it
    /// several layers down — from 120 to 128, where clippy's `result_large_err`
    /// default starts complaining.
    CaseBlock(Option<usize>),

    /// Context for a branch in a case/of expression.
    CaseBranch,

    /// Context for a `let`, carrying the column of the `let` keyword itself, which is the
    /// furthest right an `in` that begins its own line may sit. The context's `indent` is
    /// one past that column: the first binding has to clear the keyword. It stays on the
    /// stack under [`Context::LetBindings`] until its `in` is read.
    Let(usize),

    /// Context for the bindings of a `let`, once the first of them has fixed the column
    /// they all start on: it is the context's `indent`. Like [`Context::Members`] it emits
    /// nothing itself, and each token on its column opens a [`Context::LetBinding`].
    LetBindings,

    /// Context for one binding of a `let`, from its first token to the first token of a
    /// later line on the bindings' column, or to the `in`. Its `OpenBlock` and `CloseBlock`
    /// are what tell one binding from the next.
    LetBinding,

    /// Context for a top level declaration.
    /// Those can be module, custom type, type alias or functions (type annotation/value).
    TopLevelDeclaration,

    /// Context for the members under the `where` of a class or an instance, and for the
    /// bindings under a `derived <member>` line of a class body, before the first token of
    /// the list has been read. That token fixes the column every member starts at, and
    /// turns this context into [`Context::Members`].
    ///
    /// The column is not carried here: a second variant holding an `Option<usize>` would
    /// leave `Context` no niche to share and widen it, which `CaseBlock`'s doc comment says
    /// not to do.
    FirstMember,

    /// Context for the members of a class or an instance, or the bindings of a derivation,
    /// once the column they start at is known: it is the context's `indent`.
    ///
    /// It emits nothing itself. Each token on that column opens a [`Context::Member`], whose
    /// `OpenBlock` and `CloseBlock` are the member's own: the block is what separates one
    /// member from the next, since `compare : a -> Order` followed by `lt : a -> Bool`
    /// would otherwise read `Order lt` as a type application. A token left of the column
    /// ends the list, and ends it silently, because the grammar's production for the
    /// declaration does not expect a closing token for it.
    Members,

    /// Context for one member of a [`Context::Members`] list, from its first token to the
    /// first token of the line that is on the list's column or left of it.
    Member,
}

impl Context {
    /// How to name this block when talking to the person who wrote the source.
    /// Used by `Error::diagnostic` to say which block an indentation error
    /// belongs to.
    pub fn description(&self) -> &'static str {
        match self {
            Context::CaseExpression(_) => "the expression of a `case … of`",
            Context::CaseBlock(_) => "the branches of a `case … of`",
            Context::CaseBranch => "the body of a `case … of` branch",
            Context::Let(_) | Context::LetBindings => "the bindings of a `let`",
            Context::LetBinding => "a binding of a `let`",
            // No `LayoutError::LayoutError` names this context today: that error is
            // raised for a token left of its context's `min_indent()`, a top-level
            // declaration's is column 1, and no token starts left of column 1. The arm
            // stays because the match is exhaustive.
            Context::TopLevelDeclaration => "a top level declaration",
            Context::FirstMember | Context::Members => "the members of a `class` or `instance`",
            Context::Member => "a member of a `class` or `instance`",
        }
    }
}

/// How many contexts are open when a member sits directly in the body of a class: the
/// top level declaration, the list of members, and the member.
const CLASS_MEMBER_DEPTH: usize = 3;

#[derive(Debug, PartialEq, Clone, Copy)]
pub struct Offside {
    context: Context,
    indent: usize, // TODO rename to min_indent
    line: usize,
}

impl Offside {
    /// The smallest column a token may start on without breaking this context's
    /// indentation rule.
    ///
    /// A `case … of` block takes its minimum from the first token which followed
    /// the block opening, recorded in `CaseBlock`; every other context uses its
    /// own indentation. `layout_token` enforces this, and
    /// [`Layout::required_column`] builds what the error reports from it.
    pub fn min_indent(&self) -> usize {
        match self.context {
            Context::CaseBlock(Some(min)) => min,
            _ => self.indent,
        }
    }

    /// The 1-indexed line the context was opened on.
    pub fn line(&self) -> usize {
        self.line
    }

    /// The kind of block this context describes.
    pub fn context(&self) -> Context {
        self.context
    }
}

struct Contexts {
    stack: Vec<Offside>,
}

impl Contexts {
    fn new() -> Contexts {
        Contexts { stack: vec![] }
    }

    fn last(&self) -> Option<&Offside> {
        self.stack.last()
    }

    fn push(&mut self, offside: Offside) {
        self.stack.push(offside)
    }

    fn pop(&mut self) -> Option<Offside> {
        self.stack.pop()
    }
}

/// A lambda whose end has not been read, and what was open around it when its `\` was:
/// what [`Layout::lambda_step`] tells its end by.
#[derive(Debug, Clone, Copy)]
struct OpenLambda {
    /// The line its `\` is on.
    line: usize,
    /// How many contexts were open.
    contexts: usize,
    /// How many brackets were open.
    brackets: usize,
    /// How many `if`s were still to reach their `else`.
    ifs: usize,
}

/// A line continuing the body of a `case` branch, as [`Layout::misaligned_branch`] reads it.
struct BranchContinuation {
    /// The line's first token.
    first: Spanned<Position, Token>,
    /// The column the branches of that `case` start on.
    branch_column: usize,
    /// The column of the branches of a `case` in the body above that this line ended.
    nested_column: Option<usize>,
}

/// The Layout struct is an iterator over a serie of Spanned tokens
/// which is managing some indentation rules.
///
/// It does so by having a context for the current token. A context
/// represent what kind of terms we are looking at and what indentation
/// rules we should apply.
///
/// The core loop does not clone tokens. A token which has to be emitted as
/// something else (a block token) *and* reprocessed afterwards is moved into
/// `reprocess_tokens`, and the token actually emitted is rebuilt from the
/// original's span, which is `Copy`.
///
/// The iterator is fused: once `next` has returned `None` — because it hit an
/// `Err`, or because the source ran out — every subsequent call returns `None`.
/// Both cases go through the same `finished` latch, so `Layout` implements
/// `FusedIterator`. See `Iterator::next` below for why an `Err` is terminal.
pub(crate) struct Layout<I> {
    /// The source iterator
    tokens: I,
    /// The current level of indentation
    contexts: Contexts,
    /// Buffer of tokens already read, but that couldn't have been emitted.
    ///
    /// For example, when opening a block we return the OpenBlock token and thus
    /// we have to reprocess the original token.
    reprocess_tokens: Vec<Spanned<Position, Token>>,
    /// Set once `next` has returned `None`, whether because of an `Err` or
    /// because the source is exhausted; from then on it keeps returning `None`.
    /// This is what makes the `FusedIterator` impl below sound.
    /// See `Iterator::next`.
    finished: bool,
    /// The column of the `case` keyword whose `CaseExpression` context was
    /// just popped by seeing `of`, set aside until the first token of the
    /// matching `CaseBlock` needs to check its own column against it
    /// (`BUG-10`; see the `(_, Context::CaseBlock(c @ None))` arm). It is not
    /// carried on `Context::CaseBlock` itself to avoid growing that type —
    /// see the variant's doc comment.
    ///
    /// A single slot, rather than a stack, is enough even for a `case`
    /// nested in another's scrutinee: the token stream between an `of` and
    /// its block's first real token can only be that block's own content
    /// (the synthetic `OpenBlock`), so a second `case … of` cannot have its
    /// `of` popped before the first one's floor has been read and cleared.
    case_of_column: Option<usize>,
    /// The position of the last token read from `tokens`, and of the first
    /// token read on that token's line. A real token is first on its line
    /// exactly when its start is `line_start` — comments are not tokens, so
    /// the `f` of `{- a note -} f = 1` is the first token on its line.
    ///
    /// A token taken back out of `reprocess_tokens` is always the one most
    /// recently read from `tokens`, or a synthetic block token, so comparing
    /// against the latest line is enough. For the same reason, a real token
    /// the grammar rejects is the one at `last_read`: the grammar stops at the
    /// first token it cannot shift, and this pass never reads past the token
    /// it is about to emit.
    last_read: Option<Position>,
    line_start: Option<Position>,
    /// The first token of the most recent top-level continuation line — see
    /// `LayoutError::IndentedDeclaration` — and the line the declaration it
    /// continues began on. Read only by `explain`.
    top_level_continuation: Option<(Spanned<Position, Token>, usize)>,
    /// The first token of the most recent line that continues the body of a `case` branch,
    /// and the column the branches of that `case` start on. A line inside a bracket the body
    /// opened, or inside a `let` it holds, continues that instead and is not recorded. Read
    /// only by `explain`.
    branch_continuation: Option<BranchContinuation>,
    /// The token that last closed a block of `case` branches by where it stands, and the
    /// column those branches start on. A token closing several leaves the outermost.
    closed_case: Option<(Position, usize)>,
    /// The token that last ended the body of a `case` branch by where it stands.
    ended_branch: Option<Position>,
    /// Set while the declaration this `Layout` is reading has opened on `class` or
    /// `instance` and has not yet reached its `where`. The `where` that clears it opens the
    /// declaration's [`Context::Members`]; a `where` met when it is not set is an ordinary
    /// name, which is what keeps the word soft.
    awaiting_where: bool,
    /// Whether the declaration opened on `class`. Only a class body has derivations.
    in_class: bool,
    /// Set when the first token of a class's member was `derived`, until the next token
    /// is read. A name after it makes the member a derivation, and its bindings a
    /// [`Context::Members`] of their own; `:` makes it a signature of that name.
    after_derived: bool,
    /// One entry for each bracket (`(`, `[`, `{`) read and not yet closed: how many
    /// contexts were open when it was. `bracket_step` reads it, to close the `case`
    /// blocks opened since a bracket when its closing token or a `,` arrives. A closing
    /// token of any kind removes the innermost entry, so a stray one costs nothing.
    brackets: Vec<usize>,
    /// Set when an `of` has closed its `case`'s scrutinee and is waiting to be read
    /// again, until step 3 opens the branches' block for it. The `of` is read twice,
    /// and the second time the context on top may be the scrutinee of an enclosing
    /// `case` — `case (case v of …) of` — which it must not close as well.
    of_closed_scrutinee: bool,
    /// The lambdas being read, innermost last. See [`lambda_step`](Self::lambda_step).
    lambdas: Vec<OpenLambda>,
    /// How many `if`s have been read whose `else` has not. Only `lambda_step` reads it, to
    /// tell a `then` or an `else` of an `if` inside a lambda from one the lambda is inside.
    open_ifs: usize,
    /// Whether the last written token leaves an expression unfinished, so that what
    /// follows it has to be part of that expression. `lambda_step` sets it, and it and
    /// [`required_column`](Self::required_column) read it.
    unfinished: bool,
    /// Where the input ends. The blocks still open when `tokens` runs out are
    /// closed here, so a declaration left unfinished is reported where its text
    /// stops rather than at the start of the file.
    end: Position,
}

impl<I> Layout<I>
where
    I: Iterator<Item = Result<Spanned<Position, Token>, Error>>,
{
    /// Create and initialize a new `Layout` iterator over `iter`, whose input
    /// ends at `end`.
    pub(crate) fn new(iter: I, end: Position) -> Layout<I> {
        Layout {
            tokens: iter,
            contexts: Contexts::new(),
            reprocess_tokens: vec![],
            finished: false,
            case_of_column: None,
            last_read: None,
            line_start: None,
            top_level_continuation: None,
            branch_continuation: None,
            closed_case: None,
            ended_branch: None,
            awaiting_where: false,
            in_class: false,
            after_derived: false,
            brackets: vec![],
            of_closed_scrutinee: false,
            lambdas: vec![],
            open_ifs: 0,
            unfinished: false,
            end,
        }
    }

    /// Turn the grammar's rejection of a top-level continuation line into
    /// `LayoutError::IndentedDeclaration`, and of a `case` branch right of its siblings into
    /// `LayoutError::MisalignedBranch` ([`misaligned_branch`](Self::misaligned_branch)), and
    /// hand every other error back as it came, but for the one below.
    /// `parser::parse_recovering` calls this on a chunk's `Layout` once the grammar has
    /// stopped pulling that chunk's tokens, with those tokens.
    ///
    /// A `LayoutError::LambdaSpansLines` is raised by this pass at the first token of the
    /// line, before the grammar could reject anything on it, so it is turned into an
    /// `IndentedDeclaration` when that token is the recorded continuation line's, the
    /// line reads as a declaration (`opens_a_declaration`) and `complete_before` holds.
    ///
    /// For the grammar's own rejection, three things have to hold, and each rules out a misreading the others
    /// leave open:
    ///
    /// - The line's first token is one a declaration can start with: a
    ///   lowercase name, soft keywords included, `type`, `import` or `infix`
    ///   (`can_start_declaration`). A line opening
    ///   on `(`, `=`, `then` or an operator is a typo inside the declaration
    ///   above, and the grammar's own list of expected tokens says more about
    ///   it than an indentation error would.
    /// - The grammar rejected either that first token, or a later `=` or `:`
    ///   on the same line — the sign of a definition or an annotation, which
    ///   no expression or type in the grammar contains. The second shape is what an indented
    ///   declaration looks like after a declaration whose last expression or
    ///   type takes arguments: `f = 1` then `  g = 2` reads as `f = 1 g`, and
    ///   the grammar only stops at `=`.
    /// - The declaration above was complete when the line began. When the
    ///   first token is the one rejected, the grammar says so itself: it
    ///   listed `close block` among the tokens it would have accepted there.
    ///   When the grammar stopped later, it had already read the first token
    ///   as part of the declaration, so `complete_before` is asked instead: it
    ///   is given where the line's first token starts and answers whether the
    ///   chunk's tokens before it parse on their own, with the chunk's grammar
    ///   entry point. `f =` then `  g x = 1` fails that
    ///   test and keeps the grammar's error. `close block` has to be expected
    ///   in this shape too, so that the part of the line before the `=` or `:`
    ///   reads as a whole declaration head.
    ///
    /// The check that the rejected `=` or `:` sits on the recorded line is
    /// belt-and-braces: every later top-level continuation line replaces the
    /// record, so a stale one would take a line inside a nested block, and no
    /// test reaches that.
    pub(crate) fn explain(
        &self,
        error: Error,
        tokens: &[RawToken],
        complete_before: impl FnOnce(Position) -> bool,
        branch_arrow: impl FnOnce(Position, usize) -> Option<BytePos>,
    ) -> Error {
        if let Some(misaligned) = self.misaligned_branch(&error, tokens, branch_arrow) {
            return misaligned.into();
        }

        if let Error::Layout(LayoutError::LambdaSpansLines { token, .. }) = &error {
            return match &self.top_level_continuation {
                Some((first, declaration_line))
                    if first == token
                        && opens_a_declaration(first, tokens)
                        && complete_before(first.span.start) =>
                {
                    LayoutError::IndentedDeclaration {
                        token: first.clone(),
                        declaration_line: *declaration_line,
                    }
                    .into()
                }
                _ => error,
            };
        }

        let Error::UnexpectedToken {
            token,
            expected,
            keywords,
        } = error
        else {
            return error;
        };
        let explained = match &self.top_level_continuation {
            Some((first, declaration_line))
                if can_start_declaration(&first.value)
                    && expected.iter().any(|e| e == "close block") =>
            {
                let rejects_first =
                    token.span.start == first.span.start.absolute && token.value == first.value;
                let rejects_sign_on_the_same_line =
                    matches!(token.value, Token::Equal | Token::Colon)
                        && self.last_read.is_some_and(|last| {
                            last.absolute == token.span.start && last.line == first.span.start.line
                        })
                        && complete_before(first.span.start);

                (rejects_first || rejects_sign_on_the_same_line).then(|| {
                    LayoutError::IndentedDeclaration {
                        token: first.clone(),
                        declaration_line: *declaration_line,
                    }
                })
            }
            _ => None,
        };

        match explained {
            Some(error) => error.into(),
            None => Error::UnexpectedToken {
                token,
                expected,
                keywords,
            },
        }
    }

    /// The `LayoutError::MisalignedBranch` that `error` is a consequence of, if any.
    ///
    /// The line in question is the recorded continuation of a branch body, and it has to
    /// open the way a branch does. `branch_arrow` says whether it does: given where the line
    /// starts and the column of the branches, it answers where the `->` after its pattern
    /// begins. No expression contains an `->` outside a lambda, so such a line is never a
    /// valid continuation, and `error` is about it in one of two ways:
    ///
    /// - The grammar rejected a token of the pattern (`_` is no expression) or its `->`. An
    ///   error anywhere else is some other mistake.
    /// - The branch above ends in a lambda, and this pass raised `LambdaSpansLines` at the
    ///   line's first token. The lambda then has to be inside that branch and to have begun
    ///   its own body, or the line is as likely to be the lambda's: the `x -> x` after a
    ///   `\` that ends its line is one.
    fn misaligned_branch(
        &self,
        error: &Error,
        tokens: &[RawToken],
        branch_arrow: impl FnOnce(Position, usize) -> Option<BytePos>,
    ) -> Option<LayoutError> {
        let BranchContinuation {
            first,
            branch_column,
            nested_column,
        } = self.branch_continuation.as_ref()?;
        let line_start = first.span.start;

        match error {
            Error::UnexpectedToken { token, .. } => {
                let rejected = token.span.start;

                if !token.value.is_written()
                    || rejected.0 > branch_arrow(line_start, *branch_column)?.0
                {
                    return None;
                }
            }
            Error::Layout(LayoutError::LambdaSpansLines { token, .. }) => {
                let inside_the_branch = self
                    .lambdas
                    .first()
                    .is_some_and(|lambda| lambda.contexts >= self.contexts.stack.len());

                if token != first || !inside_the_branch || !lambda_body_begun(tokens, line_start) {
                    return None;
                }
                branch_arrow(line_start, *branch_column)?;
            }
            _ => return None,
        }

        Some(LayoutError::MisalignedBranch {
            token: first.clone(),
            branch_column: *branch_column,
            nested_column: *nested_column,
        })
    }

    /// What the lists of members do with `token`, if anything: the block token they emit
    /// for it, with `token` itself set aside to be read again, or `token` handed back for
    /// the rest of `handle_next_token` to read.
    ///
    /// Only the innermost context is looked at, and a context that has to go is removed
    /// before the next one is looked at. A member that has been left is closed with a
    /// `CloseBlock`; a list that has been left is dropped without emitting anything.
    fn members_step(&mut self, token: Spanned<Position, Token>) -> Result<MembersStep, Error> {
        let start = token.span.start;

        loop {
            let Some(top) = self.contexts.last().copied() else {
                return Ok(MembersStep::Pass(token));
            };

            match top.context {
                Context::FirstMember | Context::Members => {
                    if start.column < top.indent {
                        self.contexts.pop();

                        // A body ends at the first line in column 1, or at the first
                        // line left of the declaration's own indentation. A line that
                        // is still indented past the declaration but left of the
                        // members is a member off its column, and has to be said so:
                        // with the declaration innermost again, the rest of the pass
                        // would take it for an indented top-level declaration.
                        if let Some(Offside {
                            context: Context::TopLevelDeclaration,
                            indent,
                            ..
                        }) = self.contexts.last()
                            && start.column > *indent
                        {
                            return Err(LayoutError::MisalignedMember {
                                token,
                                member_column: top.indent,
                            }
                            .into());
                        }
                        continue;
                    }

                    // The first token after the `where` sets the column the members
                    // start at, and every later one has to sit on it. It starts a line
                    // of its own.
                    if top.context == Context::FirstMember {
                        if start.line == top.line {
                            return Err(LayoutError::MemberOnOpeningLine { token }.into());
                        }

                        if let Some(open) = self.contexts.stack.last_mut() {
                            open.context = Context::Members;
                            open.indent = start.column;
                        }
                    } else if start.column != top.indent {
                        return Ok(MembersStep::Pass(token));
                    }

                    self.contexts.push(Offside {
                        context: Context::Member,
                        indent: start.column,
                        line: start.line,
                    });
                    self.after_derived = false;
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::OpenBlock)));
                }
                Context::Member => {
                    // A token on the member's column that is not the member's own first
                    // token starts the next member, and one left of it ends the list.
                    let left = start.column < top.indent
                        || (start.column == top.indent && start.line > top.line);

                    if !left {
                        return Ok(MembersStep::Pass(token));
                    }

                    self.contexts.pop();
                    self.after_derived = false;
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::CloseBlock)));
                }
                _ => return Ok(MembersStep::Pass(token)),
            }
        }
    }

    /// What the bindings of a `let` do with `token`, if anything: the block token they
    /// emit for it, with `token` set aside to be read again, or `token` handed back for the
    /// rest of `handle_next_token` to read. Only the innermost context is looked at, as in
    /// [`members_step`](Self::members_step), so a `case` still open inside a binding is
    /// closed by the ordinary rules before the binding is, with one exception: an `in`
    /// closes the `case` blocks open inside the binding it ends wherever it stands, since
    /// `let x = case n of _ -> 1 in x` has no later line for the ordinary rules to close
    /// them on.
    ///
    /// The rules are `docs/spec/layout.md`'s, *`let … in`*:
    ///
    /// - The first token after `let` starts the first binding and fixes the column every
    ///   binding starts on. It may share the line of the `let`; on a later line it has to
    ///   sit right of the `let` keyword.
    /// - A token on a later line on that column starts the next binding. One left of it is
    ///   an indentation error, which the generic check reports against the
    ///   [`Context::LetBinding`] it breaks; one right of it continues the binding.
    /// - `in` ends the bindings wherever they stand. It is then on the line of its `let`,
    ///   or it is the first token of its line and in a column right of the block the `let`
    ///   sits in and no further right than the `let` itself
    ///   ([`LayoutError::MisplacedIn`] otherwise). The two-space rule makes the `let`'s own
    ///   column unavailable to an `in` whenever the keyword stands on an odd number of
    ///   spaces, which is why the rule is a range.
    fn let_step(&mut self, token: Spanned<Position, Token>) -> Result<MembersStep, Error> {
        // The block tokens this pass set aside are its own, and are never a binding.
        if matches!(token.value, Token::OpenBlock | Token::CloseBlock) {
            return Ok(MembersStep::Pass(token));
        }

        let start = token.span.start;

        loop {
            let Some(top) = self.contexts.last().copied() else {
                return Ok(MembersStep::Pass(token));
            };

            match (top.context, &token.value) {
                (Context::LetBinding, Token::In) => {
                    self.contexts.pop();
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::CloseBlock)));
                }
                (Context::LetBindings, Token::In) => {
                    self.contexts.pop();
                    continue;
                }
                (Context::CaseBranch | Context::CaseBlock(_), Token::In)
                    if self.let_awaits_in_beyond_cases() =>
                {
                    self.contexts.pop();
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::CloseBlock)));
                }
                (Context::Let(let_column), Token::In) => {
                    let first_on_line =
                        self.line_start.map(|first| first.absolute) == Some(start.absolute);
                    let enclosing_column = self.enclosing_block_column();
                    let placed = start.line == top.line
                        || (first_on_line
                            && start.column > enclosing_column
                            && start.column <= let_column);

                    if !placed {
                        return Err(LayoutError::MisplacedIn {
                            token,
                            let_column,
                            let_line: top.line,
                            enclosing_column,
                        }
                        .into());
                    }

                    self.contexts.pop();
                    return Ok(MembersStep::Pass(token));
                }
                (Context::Let(_), _) => {
                    if start.line > top.line && start.column < top.indent {
                        return Err(LayoutError::LayoutError {
                            offside: top,
                            token: Box::new(token),
                            column: RequiredColumn::AtLeast(top.indent),
                        }
                        .into());
                    }

                    self.contexts.push(Offside {
                        context: Context::LetBindings,
                        indent: start.column,
                        line: start.line,
                    });
                    self.contexts.push(Offside {
                        context: Context::LetBinding,
                        indent: start.column,
                        line: start.line,
                    });
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::OpenBlock)));
                }
                (Context::LetBinding, _) => {
                    if start.line > top.line && start.column == top.indent {
                        self.contexts.pop();
                        self.reprocess_tokens.push(token);

                        return Ok(MembersStep::Emit(spanned(start, start, Token::CloseBlock)));
                    }

                    return Ok(MembersStep::Pass(token));
                }
                (Context::LetBindings, _) if start.column == top.indent => {
                    self.contexts.push(Offside {
                        context: Context::LetBinding,
                        indent: start.column,
                        line: start.line,
                    });
                    self.reprocess_tokens.push(token);

                    return Ok(MembersStep::Emit(spanned(start, start, Token::OpenBlock)));
                }
                _ => return Ok(MembersStep::Pass(token)),
            }
        }
    }

    /// What `offside`, the innermost context, asks of the column of the token at `start`,
    /// which is left of its [`Offside::min_indent`].
    ///
    /// A `case`'s branches and a `let`'s bindings each start on exactly that column. A
    /// `let` binding the token before left unfinished, or with a bracket still open, is
    /// the exception: the next token is more of that binding, and on the column itself it
    /// would start another one. It has to be right of it, and the column answered is the
    /// first such a line can start on: indentation goes in steps of two spaces, so that
    /// is an odd one.
    fn required_column(&self, offside: Offside, start: Position) -> RequiredColumn {
        let column = offside.min_indent();

        match offside.context {
            Context::CaseBlock(Some(_)) => RequiredColumn::On {
                column,
                around: self.around_branch_column(),
                after_body: self
                    .ended_branch
                    .is_some_and(|ended_by| ended_by.absolute == start.absolute),
            },
            Context::LetBinding
                if self.unfinished
                    || self
                        .brackets
                        .last()
                        .is_some_and(|opened| *opened >= self.contexts.stack.len()) =>
            {
                RequiredColumn::AtLeast((column + 1) | 1)
            }
            Context::LetBinding | Context::LetBindings => RequiredColumn::On {
                column,
                around: None,
                after_body: true,
            },
            // Each of these takes any column from `min_indent` rightwards. No error is
            // raised against the body of a branch or a top level declaration, which a
            // token left of them closes or cannot be, nor against the members' contexts:
            // `members_step` takes every token left of their column first.
            Context::CaseExpression(_)
            | Context::CaseBlock(None)
            | Context::CaseBranch
            | Context::Let(_)
            | Context::TopLevelDeclaration
            | Context::FirstMember
            | Context::Members
            | Context::Member => RequiredColumn::AtLeast(column),
        }
    }

    /// The column of the branches of the `case` around the innermost one, when the innermost
    /// context is the block of a `case` written in a branch body of that other `case`, and no
    /// bracket opened in that body is still open: a line cannot start a branch inside one.
    fn around_branch_column(&self) -> Option<usize> {
        let depth = self.contexts.stack.len();

        match self.contexts.stack.as_slice() {
            [
                ..,
                Offside {
                    context: Context::CaseBlock(Some(around)),
                    ..
                },
                Offside {
                    context: Context::CaseBranch,
                    ..
                },
                _,
            ] if self
                .brackets
                .last()
                .is_none_or(|opened| *opened < depth - 1) =>
            {
                Some(*around)
            }
            _ => None,
        }
    }

    /// Whether the contexts under the innermost one are `case` blocks all the way down to
    /// a `let`'s: an `in` read now ends that `let`, and the `case` blocks are what is
    /// still open inside its last binding.
    fn let_awaits_in_beyond_cases(&self) -> bool {
        self.contexts
            .stack
            .iter()
            .rev()
            .find(|offside| !matches!(offside.context, Context::CaseBranch | Context::CaseBlock(_)))
            .is_some_and(|offside| {
                matches!(
                    offside.context,
                    Context::LetBinding | Context::LetBindings | Context::Let(_)
                )
            })
    }

    /// The column of the block the innermost [`Context::Let`] sits in: the context
    /// beneath it. A line that starts on it, or left of it, ends or restarts that block,
    /// so an `in` of its own line has to be right of it.
    ///
    /// That is the context's `indent`, which for a `case` branch is the column of its
    /// pattern.
    fn enclosing_block_column(&self) -> usize {
        let stack = &self.contexts.stack;

        stack
            .len()
            .checked_sub(2)
            .and_then(|below| stack.get(below))
            .map_or(0, |offside| offside.indent)
    }

    /// Open the context of a top-level declaration on `token`, the first token of the
    /// declaration, and emit the `OpenBlock` that begins it.
    ///
    /// A top-level declaration begins in column 1 and a context is only opened on an
    /// empty stack, so `token` is the first token of its [`Chunk`](super::chunk::Chunk):
    /// the module header's `module`, or a token the chunker cut before in column 1.
    /// Only the header's can be anywhere else, and a file whose first token is not in
    /// column 1 is refused here as [`LayoutError::LeadingIndentation`]
    /// (`docs/spec/layout.md`, *A file starts at column 1*). The context's `indent` is
    /// that column, `1`, which is also what step 3 compares a token's column to when it
    /// decides that a new declaration has begun.
    fn open_top_level_declaration(
        &mut self,
        token: Spanned<Position, Token>,
    ) -> Result<Spanned<Position, Token>, Error> {
        let start = token.span.start;

        if start.column != 1 {
            return Err(LayoutError::LeadingIndentation { token }.into());
        }

        self.contexts.push(Offside {
            context: Context::TopLevelDeclaration,
            indent: 1,
            line: start.line,
        });
        self.awaiting_where = matches!(token.value, Token::Class | Token::Instance);
        self.in_class = token.value == Token::Class;

        self.reprocess_tokens.push(token);
        Ok(spanned(start, start, Token::OpenBlock))
    }

    /// A simple function which manage the internal lookahead structure
    /// in tandem with the source iterator.
    ///
    /// It also convert the end of the source iterator into `Token::EndOfFile`.
    fn next_token(&mut self) -> Result<Spanned<Position, Token>, Error> {
        if let Some(token) = self.reprocess_tokens.pop() {
            return Ok(token);
        }

        match self.tokens.next() {
            Some(Ok(token)) => {
                let start = token.span.start;
                if self.last_read.map(|last| last.line) != Some(start.line) {
                    self.line_start = Some(start);
                }
                self.last_read = Some(start);
                Ok(token)
            }
            Some(Err(error)) => Err(error),
            None => {
                // The blocks still open are closed where the input ends, which is
                // where `handle_next_token` puts the `CloseBlock` it emits for each.
                let position = self.end;

                Ok(spanned(position, position, Token::EndOfFile))
            }
        }
    }

    /// This is the entry point for our layout processor.
    ///
    /// It is called by the iterator's next on each token. It hands back what
    /// [`Layout::layout_token`] decided, and keeps `brackets` in step with the brackets
    /// that leave here: an opening one is recorded when it is emitted, not when it is
    /// first read, because a block token may be emitted before it is.
    fn handle_next_token(&mut self) -> Result<Spanned<Position, Token>, Error> {
        let emitted = self.layout_token()?;
        self.lambda_step(&emitted)?;

        match emitted.value {
            Token::LPar | Token::LBracket | Token::LBrace => {
                self.brackets.push(self.contexts.stack.len());
            }
            Token::RPar | Token::RBracket | Token::RBrace => {
                self.brackets.pop();
            }
            _ => (),
        }

        Ok(emitted)
    }

    /// Hold every lambda to one line (`docs/spec/expressions.md`, *Lambdas*): `emitted`, the
    /// token about to leave this pass, is an error when it belongs to a lambda whose `\` is
    /// on an earlier line.
    ///
    /// A lambda's body runs to the right as far as it can, so what ends one is something it
    /// sits in going on, and each of these is read off what was open when its `\` was:
    ///
    /// - the block it is in is closed, which this pass emits a `CloseBlock` for. That is how
    ///   the next declaration, `case` branch or `let` binding ends it, and an `of` or an `in`;
    /// - the bracket it is in is closed, or goes on with a `,` or an update's `|`;
    /// - the `if` it is in reaches its `then` or its `else`.
    ///
    /// Any other token continues the lambda, whether or not the grammar will accept it
    /// there.
    fn lambda_step(&mut self, emitted: &Spanned<Position, Token>) -> Result<(), Error> {
        let contexts = self.contexts.stack.len();
        let brackets = self.brackets.len();
        let open_ifs = self.open_ifs;

        while self
            .lambdas
            .last()
            .is_some_and(|lambda| match emitted.value {
                Token::CloseBlock => contexts < lambda.contexts,
                Token::RPar | Token::RBracket | Token::RBrace | Token::Comma | Token::Pipe => {
                    brackets <= lambda.brackets
                }
                Token::Then | Token::Else => open_ifs <= lambda.ifs,
                _ => false,
            })
        {
            self.lambdas.pop();
        }

        // The tokens this pass makes up are on whichever line the next real one is.
        if !emitted.value.is_written() {
            return Ok(());
        }

        let line = emitted.start().line;
        if let Some(lambda) = self.lambdas.last().filter(|lambda| lambda.line < line) {
            let operator = matches!(emitted.value, Token::Operator(_) | Token::Minus);

            return Err(LayoutError::LambdaSpansLines {
                token: emitted.clone(),
                lambda_line: lambda.line,
                operator_follows: operator && !self.unfinished,
            }
            .into());
        }

        match emitted.value {
            Token::Backslash => self.lambdas.push(OpenLambda {
                line,
                contexts,
                brackets,
                ifs: open_ifs,
            }),
            Token::If => self.open_ifs += 1,
            Token::Else => self.open_ifs = open_ifs.saturating_sub(1),
            _ => (),
        }

        self.unfinished = matches!(
            emitted.value,
            Token::Arrow
                | Token::Operator(_)
                | Token::Minus
                | Token::Backslash
                | Token::Equal
                | Token::LPar
                | Token::LBracket
                | Token::LBrace
                | Token::Comma
                | Token::Pipe
                | Token::Colon
                | Token::FatArrow
                | Token::If
                | Token::Then
                | Token::Else
                | Token::Case
                | Token::Of
                | Token::Let
                | Token::In
        );

        Ok(())
    }

    /// Whether `token` ends the `case` blocks that were opened inside the innermost
    /// bracket, and if it does, the `CloseBlock` that closes the innermost of them.
    ///
    /// A closing bracket or a `,` can only follow an expression of the bracket it is
    /// in, so a `case` opened since that bracket was is over, however far right the
    /// token sits: `g (case v of` and then `On -> Off)` ends the branch and the branch
    /// list on the `)`, by the same `CloseBlock`s a line dedent would give. Whatever is
    /// open below the bracket is not the token's to close, which is why a `,` inside a
    /// tuple, list or record in a branch body leaves the branch alone. Only `case` blocks
    /// are closed here: any other context left open when the token arrives is something
    /// the grammar reports.
    ///
    /// Each call closes one block and puts the token back, as the other `CloseBlock`s of
    /// this pass do, so the token is met again with one block fewer open. The
    /// `CloseBlock` takes the token's span. The `case` production's span comes from its
    /// branches (see `CaseExpr` in the grammar), so where the block closes does not show
    /// in the tree.
    fn bracket_step(&mut self, token: Spanned<Position, Token>) -> MembersStep {
        if !matches!(
            token.value,
            Token::RPar | Token::RBracket | Token::RBrace | Token::Comma
        ) {
            return MembersStep::Pass(token);
        }

        let Some(&depth) = self.brackets.last() else {
            return MembersStep::Pass(token);
        };

        let in_case = matches!(
            self.contexts.last(),
            Some(Offside {
                context: Context::CaseBranch | Context::CaseBlock(_),
                ..
            })
        );

        if self.contexts.stack.len() > depth && in_case {
            let Span { start, end } = token.span;

            self.contexts.pop();
            self.reprocess_tokens.push(token);

            return MembersStep::Emit(spanned(start, end, Token::CloseBlock));
        }

        MembersStep::Pass(token)
    }

    /// Read one token and decide what is emitted for it: the token itself, or a block
    /// token with the token set aside to be read again.
    fn layout_token(&mut self) -> Result<Spanned<Position, Token>, Error> {
        let token = self.next_token()?;

        // Short circuit handling of EOF, and verify we don't have any
        // remaining contexts to clean.
        if let Token::EndOfFile = token.value {
            let Span { start, end } = token.span;

            // A list of members has no closing token of its own: its last member's
            // block is the last thing in it.
            // The same holds of a `let`'s bindings, and the `let` itself is closed by
            // its `in`, which the grammar reports missing.
            while matches!(
                self.contexts.last(),
                Some(Offside {
                    context: Context::FirstMember
                        | Context::Members
                        | Context::Let(_)
                        | Context::LetBindings,
                    ..
                })
            ) {
                self.contexts.pop();
            }

            return match self.contexts.pop() {
                Some(_) => {
                    self.reprocess_tokens.push(token);
                    Ok(spanned(start, end, Token::CloseBlock))
                }
                None => Ok(token),
            };
        }

        // A closing bracket or a `,` ends the `case` blocks opened inside its bracket,
        // wherever it sits on its line.
        let token = match self.bracket_step(token) {
            MembersStep::Emit(emitted) => return Ok(emitted),
            MembersStep::Pass(token) => token,
        };

        // The members of a class or instance are handled before anything else, since
        // what they do with a token depends only on its column.
        let token = match self.members_step(token)? {
            MembersStep::Emit(emitted) => return Ok(emitted),
            MembersStep::Pass(token) => token,
        };

        // So are the bindings of a `let`, for the same reason.
        let token = match self.let_step(token)? {
            MembersStep::Emit(emitted) => return Ok(emitted),
            MembersStep::Pass(token) => token,
        };

        // Retrieve the current offside and, if none exists, create one,
        // put the current token on the back burner and emit the new block.
        // In theory this should only happens when we are looking at a top
        // level declaration (or it's a bug)
        let offside = match self.contexts.stack.last_mut() {
            Some(offside) => offside,
            None => return self.open_top_level_declaration(token),
        };

        trace!("step 1: {:?}, offside: {:?}", token.value, offside);

        // First, we check if we have a closing token with an associated context.
        // If we do, let's remove the context and return the token
        match (&token.value, &mut offside.context) {
            (Token::Of, Context::CaseExpression(case_col)) if !self.of_closed_scrutinee => {
                let Span { start, end } = token.span;

                self.of_closed_scrutinee = true;
                self.case_of_column = Some(*case_col);
                self.contexts.pop();
                self.reprocess_tokens.push(token);
                return Ok(spanned(start, end, Token::CloseBlock));
            }
            (Token::OpenBlock, Context::CaseBlock(None)) => (),
            (_, Context::CaseBlock(c @ None)) => {
                // Here we are seeing the first token after opening the block, and
                // this token sets the minimum indentation for the block — unless
                // it does not clear the `case` keyword's own column, in which case
                // the block is invalid (BUG-10): a branch level with, or left of,
                // `case` reads as belonging to something enclosing it.
                //
                // `case_of_column` was set when the matching `CaseExpression` was
                // popped by `of`, several tokens ago (the synthetic `OpenBlock`
                // sits in between); it is `take`n rather than peeked because
                // this is the one and only time this block needs it. It is only
                // ever absent for a malformed `of` with no preceding `case`, in
                // which case the check below degrades to "column 0 or more" —
                // i.e. it never fires — rather than rejecting every column.
                let case_col = self.case_of_column.take().unwrap_or(0);
                let column = token.start().column;

                // A token at or left of `offside.indent` closes this block in
                // step 2 below; letting it through here is what allows that
                // close to happen, so the grammar reports the missing branches
                // against the `CloseBlock` instead of this arm blaming the
                // closing token for a misindented branch it never wrote.
                //
                // The price is reach: `offside.indent` is the enclosing block's indent
                // plus one — plus two for a `case` in a branch body (see the
                // `Token::Of` push arm below) — so the check below only ever fires
                // for a `case` whose own column is strictly greater than that. For
                // anything shallower, a branch really written level with its `case`
                // is left to the grammar too, whether or not it was meant as a
                // branch. A `case` nested directly under an enclosing branch is the
                // common shape that falls out this way.
                if column > offside.indent && column <= case_col {
                    // `indent` reports `case_col + 1` — the floor this error is
                    // actually about — rather than `offside.indent`, which
                    // stays enclosing-derived (see the `Token::Of` push arm
                    // below) and would report the block's unrelated
                    // implicit-close threshold instead.
                    let error_offside = Offside {
                        context: Context::CaseBlock(None),
                        indent: case_col + 1,
                        line: offside.line,
                    };
                    return Err(LayoutError::LayoutError {
                        offside: error_offside,
                        token: Box::new(token),
                        column: RequiredColumn::AtLeast(case_col + 1),
                    }
                    .into());
                }

                c.replace(column);
            }
            (Token::Else, Context::CaseBlock(Some(min))) if token.start().column < *min => {
                // `else` closes a `CaseBlock` when it sits strictly left of the
                // column every branch pattern is required to start at (`min`) —
                // i.e. it cannot be read as the start of another branch, which
                // would land exactly on `min`, not left of it (`BUG-23`).
                //
                // This has to be a column check, not a bare-token one. An
                // earlier version of this fix popped on `Token::Else`
                // unconditionally, on the reasoning that `else` "cannot appear
                // inside an unclosed `case` branch for any other reason" — but
                // it can: a branch's body can itself be a multi-line `if …
                // then … else`, and `if`/`then`/`else` push no context of
                // their own (see this file's module doc comment), so the
                // *first* `Else` seen while a `CaseBranch`/`CaseBlock` is open
                // may belong to that nested `if` rather than to whatever
                // encloses the `case`. Such an `else` is indented to at least
                // the branch body's own column, i.e. at or right of `min`, so
                // the `< *min` guard leaves it alone and the ordinary
                // indentation rule (`min_indent_required` below) accepts it as
                // part of the branch body instead of popping anything.
                //
                // `Context::CaseBranch` is deliberately not matched by this
                // arm at all, unlike the version it replaces. Its `.indent`
                // already equals its `min_indent()` (`CaseBlock` is the one
                // context where the two differ — see its doc comment for why),
                // so step 2's ordinary implicit close just below already
                // closes a `CaseBranch` exactly when a token — `else` included
                // — dedents out of its body, with no shallow/deep gap for a
                // nested `if`'s `else` to be misread through. This arm exists
                // only for the gap that's specific to `CaseBlock`.
                //
                // `CaseBlock(None)` — a `case` with no branches yet — is left
                // out on purpose: that shape is already a grammar error
                // (`CaseBranch+` requires at least one), and leaving it alone
                // keeps this fix scoped to the block `else` can legally follow.
                let Span { start, end } = token.span;

                self.contexts.pop();
                self.reprocess_tokens.push(token);
                return Ok(spanned(start, end, Token::CloseBlock));
            }
            (Token::CloseBlock, Context::TopLevelDeclaration) => {
                self.contexts.pop();
                return Ok(token);
            }
            _ => (),
        }

        // Now that we have checked explicit context poping, let's check the implicit one.
        // These apply to contexts which are terminated by simply having a token on a column
        // less than the one required by the context.
        let offside: Offside = {
            // We repeat the contexts checking here, because we are going to remove contexts
            // and
            let offside = match self.contexts.last() {
                Some(offside) => offside,
                None => return self.open_top_level_declaration(token),
            };

            let token_column = token.span.start.column;
            let context_column = offside.indent;

            trace!(
                "step 2: {:?}, token:{:?}, context:{:?}",
                offside.context, token_column, context_column
            );

            match &offside.context {
                // case branch terminates when we have a token at a level
                Context::CaseBranch | Context::CaseBlock(_) if token_column <= context_column => {
                    //   value // token
                    // Nothing // context
                    // i i
                    // Here we have a token on an indentation level lower than the case
                    // context, so we close that context.
                    let Span { start, end } = token.span;

                    if let Context::CaseBlock(Some(column)) = offside.context {
                        self.closed_case = Some((start, column));
                    }
                    if offside.context == Context::CaseBranch {
                        self.ended_branch = Some(start);
                    }
                    self.contexts.pop();
                    self.reprocess_tokens.push(token);
                    return Ok(spanned(start, end, Token::CloseBlock));
                }

                // let and top level declaration aren't managed here
                // although tld could be.
                _ => (),
            };

            // we release the reference on self.contexts because we need to
            // mutate it down the line. `Offside` is `Copy`, so this is a few
            // words on the stack and not an allocation.
            *offside
        };

        // Second, we enforce the indentation rule we have on record
        let min_indent_required = offside.min_indent();

        if token.span.start.column.cmp(&min_indent_required) == Ordering::Less {
            // The token is moved into the error and is *not* pushed onto
            // `reprocess_tokens`. Nothing in this branch mutates `self.contexts`,
            // so replaying the token would re-run this exact comparison against
            // this exact context and produce the same error forever. `next`
            // fuses the iterator on `Err` anyway, so the token has no reader
            // left; keeping it buffered would only make the loop reachable
            // again for anyone who removes that fuse.
            let column = self.required_column(offside, token.span.start);

            return Err(LayoutError::LayoutError {
                offside,
                token: Box::new(token),
                column,
            }
            .into());
        };

        // A token opening a line indented past column 1, with a top-level
        // declaration open, continues that declaration. Record it, so that
        // `explain` can name the indentation if the grammar finds the
        // declaration was already complete. A `TopLevelDeclaration` is only
        // ever pushed onto an empty stack, but a list of members can be popped
        // away beneath it, so being the innermost context does not make it the
        // only one: `members_step` refuses a line that left such a list and is
        // still indented, before it gets here.
        let start = token.span.start;
        let first_of_its_line = self.line_start.map(|first| first.absolute) == Some(start.absolute)
            && !matches!(token.value, Token::OpenBlock | Token::CloseBlock);
        if offside.context == Context::TopLevelDeclaration
            && start.line > offside.line
            && start.column > 1
            && first_of_its_line
        {
            self.top_level_continuation = Some((token.clone(), offside.line));
        }

        // The same for a line that continues a branch body, unless a bracket the body
        // opened is what it continues. A branch's `indent` is its pattern's column.
        let depth = self.contexts.stack.len();
        if offside.context == Context::CaseBranch
            && first_of_its_line
            && self.brackets.last().is_none_or(|opened| *opened < depth)
        {
            self.branch_continuation = Some(BranchContinuation {
                first: token.clone(),
                branch_column: offside.indent,
                nested_column: self
                    .closed_case
                    .filter(|(closed_by, _)| closed_by.absolute == start.absolute)
                    .map(|(_, column)| column),
            });
        }

        // Third, we create new tokens, new contexts and emit block tokens as required

        trace!(
            "step 3: {:?} ({}:{}), context: {:?}",
            token.value,
            token.start().column,
            token.end().column,
            offside.context
        );
        let derived_follows = std::mem::take(&mut self.after_derived);
        let in_class_member =
            offside.context == Context::Member && self.contexts.stack.len() == CLASS_MEMBER_DEPTH;

        if derived_follows && in_class_member && token.value.names_a_value() {
            // `derived compare`: the member is a derivation, and the bindings under it
            // are a list of blocks like the members of the class are.
            self.contexts.push(Offside {
                context: Context::FirstMember,
                indent: offside.indent + 1,
                line: token.start().line,
            });
        } else if token.value == Token::Derived
            && self.in_class
            && in_class_member
            && token.start().column == offside.indent
            && token.start().line == offside.line
        {
            self.after_derived = true;
        }

        match (&token.value, &offside.context) {
            (Token::Where, Context::TopLevelDeclaration) if self.awaiting_where => {
                if self.line_start.map(|first| first.absolute) == Some(token.start().absolute) {
                    return Err(LayoutError::WhereOnItsOwnLine { token }.into());
                }
                self.awaiting_where = false;
                self.contexts.push(Offside {
                    context: Context::FirstMember,
                    indent: offside.indent + 1,
                    line: token.start().line,
                });
            }
            (Token::Case, _) => {
                self.contexts.push(Offside {
                    context: Context::CaseExpression(token.start().column),
                    indent: token.start().column + 1,
                    line: token.start().line,
                });
                self.reprocess_tokens
                    .push(spanned(*token.end(), *token.end(), Token::OpenBlock));
            }
            (Token::Of, _) => {
                self.of_closed_scrutinee = false;

                // `case_of_column`, set by the matching `Context::CaseExpression`
                // pop above, is left set here on purpose: the BUG-10 check in the
                // `(_, Context::CaseBlock(c @ None))` arm reads and clears it when
                // this block's first real token arrives.
                //
                // `indent` is derived from the enclosing block rather than from
                // `case`'s column, because it is the threshold step 2's implicit
                // close keys on: a dedent back to the enclosing block's level has
                // to *close* this block, not merely violate it. A branch's `indent` is
                // the column of its pattern, so for a `case` in a branch body the
                // threshold is one further: a line in the column right of that pattern
                // closes the nested block and goes on with the branch's body.
                let past_the_pattern = usize::from(offside.context == Context::CaseBranch);
                self.contexts.push(Offside {
                    context: Context::CaseBlock(None),
                    indent: offside.indent + 1 + past_the_pattern,
                    line: token.start().line,
                });
                self.reprocess_tokens
                    .push(spanned(*token.end(), *token.end(), Token::OpenBlock));
            }
            (Token::Let, _) => self.contexts.push(Offside {
                context: Context::Let(token.start().column),
                indent: token.start().column + 1,
                line: token.start().line,
            }),
            (Token::Arrow, Context::CaseBlock(Some(min_indent))) => {
                self.contexts.push(Offside {
                    context: Context::CaseBranch,
                    indent: *min_indent,
                    line: token.start().line,
                });
                self.reprocess_tokens
                    .push(spanned(*token.end(), *token.end(), Token::OpenBlock));
            }
            (Token::OpenBlock, _) => (),
            _ => {
                if token.span.start.column == 1 && token.span.start.line > offside.line {
                    // Here we have a token which isn't OpenBlock (special case above)
                    // but which is at the beginning of a new line. This most probably
                    // mean we have reached the end of the previous block and are
                    // starting a new one.

                    let start = token.span.start;
                    self.reprocess_tokens.push(token);

                    // Furthermore in case of implicitely terminated block,
                    // pop the context from the stack and let the parser complain
                    // about the invalid syntax. We do this to break an infinite
                    // loop where we would always be checking the current token
                    // against the current context.
                    if offside.context == Context::TopLevelDeclaration {
                        self.contexts.pop();
                    }

                    return Ok(spanned(start, start, Token::CloseBlock));
                }
            }
        }

        Ok(token)
    }
}

impl<I> Iterator for Layout<I>
where
    I: Iterator<Item = Result<Spanned<Position, Token>, Error>>,
{
    type Item = Result<(BytePos, Token, BytePos), Error>;

    /// Yields one layout-processed token per call, and stops — returns `None`
    /// forever — at the first of two events: `Token::EndOfFile`, or an `Err`.
    ///
    /// Both events set the same `finished` latch, which is what makes "forever"
    /// unconditional. It is worth being precise about this, because the two
    /// events do not arrive the same way. The `Err` is terminal by decision.
    /// `EndOfFile` is *re-derived* on each call — `next_token` finds
    /// `reprocess_tokens` empty, asks the source for another token, gets `None`
    /// and synthesises a fresh `EndOfFile` — and `Iterator`'s contract permits a
    /// source to yield `Some` again after a `None`. Every source used here is in
    /// fact fused, so latching changes nothing in practice; it just means the
    /// guarantee is a property of this type rather than of its callers, which is
    /// what the `FusedIterator` impl below asserts.
    ///
    /// The error fuse matters because layout errors are not, in general,
    /// recoverable *by this iterator*: an indentation violation is diagnosed
    /// without changing `self.contexts`, so there is no state transition that
    /// would let the same input be read differently on a second attempt. Errors
    /// from the tokenizer, propagated through `handle_next_token`, are fused
    /// the same way. A consumer which drains this iterator fully therefore sees
    /// at most one error and then terminates, rather than the same error
    /// repeated without bound.
    ///
    /// This deliberately forecloses accumulating layout diagnostics. The phases
    /// after parsing do accumulate — canonicalization, type checking and
    /// exhaustiveness all return `Result<_, Vec<Error>>` so one bad declaration
    /// cannot hide the next — and should layout ever want the same, this fuse is
    /// what has to change: the branch above would need a state transition that
    /// guarantees forward progress before the error could be resumed from.
    fn next(&mut self) -> Option<Self::Item> {
        if self.finished {
            return None;
        }

        let res = self.handle_next_token();
        trace!("step 4: {:?}", res);

        match res {
            Ok(Spanned {
                value: Token::EndOfFile,
                ..
            }) => {
                self.finished = true;
                None
            }
            Ok(Spanned { value, span }) => {
                Some(Ok((span.start.absolute, value, span.end.absolute)))
            }
            Err(err) => {
                self.finished = true;
                Some(Err(err))
            }
        }
    }
}

/// `next` latches `finished` on both of its terminating events, so once it has
/// returned `None` it cannot return `Some` again regardless of what the source
/// iterator does. That is exactly `FusedIterator`'s contract, and stating it
/// makes `.fuse()` a no-op for callers.
impl<I> FusedIterator for Layout<I> where I: Iterator<Item = Result<Spanned<Position, Token>, Error>>
{}

#[cfg(test)]
mod tests {
    use super::*;
    // The layout pass's own `Context`, not the parser's constraint `parser::Context`.
    use super::Context;
    use crate::parser::*;
    use crate::position::Position;
    use tokenizer::Token;

    // Create an approximation for the token position in the stream.
    // We don't count the spaces between tokens, but it gives us enough
    // to understand where a failure happened.
    fn tokens_to_spanned(tokens: &[Token]) -> Vec<Result<Spanned<Position, Token>, Error>> {
        let mut pos = Position::new(0, 1, 1);

        tokens
            .iter()
            .cloned()
            .filter_map(|token| {
                let start = pos;
                let inc = match &token {
                    Token::Module => 6,
                    Token::UpperIdentifier(name) => name.len(),
                    Token::Exposing => 8,
                    Token::LPar | Token::RPar => 1,
                    Token::Comma => 1,
                    Token::Pipe => 1,
                    Token::Equal => 1,
                    Token::Type | Token::Case => 4,
                    Token::Of | Token::Arrow => 2,
                    _ => 0,
                };

                // Hack to simulate new lines and indentation
                let emit = if let Token::LowerIdentifier(name) = &token {
                    match name.as_str() {
                        "\n" => {
                            pos.new_line();
                            false
                        }
                        "  " => {
                            pos.increment();
                            pos.increment();
                            false
                        }
                        _ => {
                            name.chars().for_each(|c| pos.advance(c));
                            true
                        }
                    }
                } else {
                    (0..inc).for_each(|_| pos.increment());
                    true
                };

                let end = pos;

                if emit {
                    Some(Ok(spanned(start, end, token)))
                } else {
                    None
                }
            })
            .collect()
    }

    fn test_layout_without_error(source: Vec<Token>, expectation: Vec<Token>) {
        let v: Vec<_> = layout(tokens_to_spanned(&source).into_iter(), Position::default())
            .map(|x| x.expect("no error in layout").1)
            .collect();

        assert_eq!(v, expectation);
    }

    fn ident_token(s: &str) -> Token {
        let first = s.chars().next().unwrap();
        if first.is_uppercase() {
            Token::UpperIdentifier(s.to_string())
        } else {
            Token::LowerIdentifier(s.to_string())
        }
    }

    // hack to control tokens_to_spanned behavior regarding source code position
    fn newline() -> Token {
        Token::LowerIdentifier("\n".to_string())
    }
    fn indent() -> Token {
        Token::LowerIdentifier("  ".to_string())
    }

    #[test]
    fn module_declaration_single_line() {
        test_layout_without_error(
            vec![
                Token::Module,
                ident_token("Main"),
                Token::Exposing,
                Token::LPar,
                ident_token("main"),
                Token::Comma,
                ident_token("const"),
                Token::RPar,
                newline(),
            ],
            vec![
                Token::OpenBlock,
                Token::Module,
                ident_token("Main"),
                Token::Exposing,
                Token::LPar,
                ident_token("main"),
                Token::Comma,
                ident_token("const"),
                Token::RPar,
                Token::CloseBlock,
            ],
        )
    }

    #[test]
    fn module_declaration_multi_line() {
        test_layout_without_error(
            vec![
                Token::Module,
                ident_token("Maybe"),
                Token::Exposing,
                newline(),
                indent(),
                Token::LPar,
                ident_token("Maybe"),
                Token::LPar,
                Token::DotDot,
                Token::RPar,
                newline(),
                indent(),
                Token::Comma,
                ident_token("andThen"),
                newline(),
                indent(),
                Token::Comma,
                ident_token("map"),
                newline(),
                indent(),
                Token::RPar,
                newline(),
            ],
            vec![
                Token::OpenBlock,
                Token::Module,
                ident_token("Maybe"),
                Token::Exposing,
                Token::LPar,
                ident_token("Maybe"),
                Token::LPar,
                Token::DotDot,
                Token::RPar,
                Token::Comma,
                ident_token("andThen"),
                Token::Comma,
                ident_token("map"),
                Token::RPar,
                Token::CloseBlock,
            ],
        )
    }

    #[test]
    fn type_declaration_multi_line() {
        test_layout_without_error(
            vec![
                Token::Type,
                ident_token("Maybe"),
                ident_token("a"),
                newline(),
                indent(),
                Token::Equal,
                ident_token("Just"),
                ident_token("a"),
                newline(),
                indent(),
                Token::Pipe,
                ident_token("Nothing"),
                newline(),
            ],
            vec![
                Token::OpenBlock,
                Token::Type,
                ident_token("Maybe"),
                ident_token("a"),
                Token::Equal,
                ident_token("Just"),
                ident_token("a"),
                Token::Pipe,
                ident_token("Nothing"),
                Token::CloseBlock,
            ],
        )
    }

    #[test]
    fn top_level_implicit_code_block() {
        test_layout_without_error(
            vec![
                Token::Type,
                ident_token("Maybe"),
                ident_token("a"),
                newline(),
                indent(),
                Token::Equal,
                ident_token("Just"),
                ident_token("a"),
                newline(), // Here we are missing an indent
                Token::Pipe,
                ident_token("Nothing"),
                newline(),
            ],
            vec![
                Token::OpenBlock,
                Token::Type,
                ident_token("Maybe"),
                ident_token("a"),
                Token::Equal,
                ident_token("Just"),
                ident_token("a"),
                Token::CloseBlock,
                // Because we missed the indent, we went back to the beginning
                // of the line and triggered a new block.
                Token::OpenBlock,
                Token::Pipe,
                ident_token("Nothing"),
                Token::CloseBlock,
            ],
        )
    }

    #[test]
    fn top_level_case_expression() {
        test_layout_without_error(
            vec![
                ident_token("map"),
                ident_token("f"),
                ident_token("maybe"),
                Token::Equal,
                newline(),
                indent(),
                Token::Case,
                ident_token("maybe"),
                Token::Of,
                newline(),
                indent(),
                indent(),
                ident_token("Just"),
                ident_token("value"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                ident_token("Just"),
                Token::LPar,
                ident_token("f"),
                ident_token("value"),
                Token::RPar,
                newline(),
                newline(),
                indent(),
                indent(),
                ident_token("Nothing"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                ident_token("Nothing"),
                newline(),
            ],
            vec![
                Token::OpenBlock,
                ident_token("map"),
                ident_token("f"),
                ident_token("maybe"),
                Token::Equal,
                Token::Case,
                Token::OpenBlock,
                ident_token("maybe"),
                Token::CloseBlock,
                Token::Of,
                Token::OpenBlock,
                ident_token("Just"),
                ident_token("value"),
                Token::Arrow,
                Token::OpenBlock,
                ident_token("Just"),
                Token::LPar,
                ident_token("f"),
                ident_token("value"),
                Token::RPar,
                Token::CloseBlock,
                ident_token("Nothing"),
                Token::Arrow,
                Token::OpenBlock,
                ident_token("Nothing"),
                Token::CloseBlock,
                Token::CloseBlock,
                Token::CloseBlock,
            ],
        )
    }

    /// `BUG-23`: a `case` in the `then` arm of an `if` is closed by its `else`,
    /// however shallow the `CaseBlock`'s own `.indent` field turns out to be —
    /// the mirror of the `top_level_case_expression` test above, but with the
    /// case's *last* branch followed by `else` rather than by an implicit
    /// dedent to end of input.
    ///
    /// This is a layout-only rendering of the ticket's example:
    ///
    /// ```zel
    /// f c v =
    ///   if c then
    ///     case v of
    ///       On ->
    ///         Off
    ///
    ///       Off ->
    ///         On
    ///   else
    ///     On
    /// ```
    ///
    /// Both `CloseBlock`s right before `Else` matter: one for the second
    /// branch's body (`CaseBranch`), one for the branch list itself
    /// (`CaseBlock`) — `else` has to unwind both, not just the innermost.
    ///
    /// Verified to fail by changing the `(Token::Else, Context::CaseBlock(Some(min)))`
    /// arm's guard from `token.start().column < *min` to `false`: layout then falls
    /// through to the ordinary indentation check, which reports a `LayoutError` on
    /// `Else` instead of yielding it.
    #[test]
    fn else_closes_case_block_opened_in_a_then_arm() {
        test_layout_without_error(
            vec![
                ident_token("f"),
                ident_token("c"),
                ident_token("v"),
                Token::Equal,
                newline(),
                indent(),
                Token::If,
                ident_token("c"),
                Token::Then,
                newline(),
                indent(),
                indent(),
                Token::Case,
                ident_token("v"),
                Token::Of,
                newline(),
                indent(),
                indent(),
                indent(),
                ident_token("On"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                indent(),
                ident_token("Off"),
                newline(),
                newline(),
                indent(),
                indent(),
                indent(),
                ident_token("Off"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                indent(),
                ident_token("On"),
                newline(),
                indent(),
                Token::Else,
                newline(),
                indent(),
                indent(),
                ident_token("On"),
                newline(),
            ],
            vec![
                Token::OpenBlock,
                ident_token("f"),
                ident_token("c"),
                ident_token("v"),
                Token::Equal,
                Token::If,
                ident_token("c"),
                Token::Then,
                Token::Case,
                Token::OpenBlock,
                ident_token("v"),
                Token::CloseBlock,
                Token::Of,
                Token::OpenBlock,
                ident_token("On"),
                Token::Arrow,
                Token::OpenBlock,
                ident_token("Off"),
                Token::CloseBlock,
                ident_token("Off"),
                Token::Arrow,
                Token::OpenBlock,
                ident_token("On"),
                Token::CloseBlock, // closes the second branch's body (CaseBranch)
                Token::CloseBlock, // closes the branch list (CaseBlock)
                Token::Else,
                ident_token("On"),
                Token::CloseBlock,
            ],
        )
    }

    /// Regression for the review finding on `BUG-23`'s first fix: a `case`
    /// branch whose body is itself a multi-line `if … then … else` must stay
    /// open across that nested `if`'s `else` — the inverse shape of
    /// `else_closes_case_block_opened_in_a_then_arm` above, where the `case`
    /// is inside the `then` arm rather than the `if` being inside a branch.
    ///
    /// ```zel
    /// f v w =
    ///   case v of
    ///     On ->
    ///       if w then
    ///         Off
    ///       else
    ///         On
    ///
    ///     Off ->
    ///       On
    /// ```
    ///
    /// The unconditional first fix popped `CaseBranch`/`CaseBlock` on seeing
    /// any `Else`, so this `else` — which belongs to the nested `if`, not to
    /// anything enclosing the `case` — closed the branch prematurely and the
    /// rest of the branch's body (`On`) came out as a dangling token instead
    /// of staying nested. The column-based version leaves this `else` alone:
    /// it sits at the same column as the branch's own body content, deeper
    /// than the column a real next branch pattern would need to dedent to.
    ///
    /// Verified to fail by reverting the `if token.start().column < *min`
    /// guard back to an unconditional match on `(Token::Else,
    /// Context::CaseBlock(Some(_)) | Context::CaseBranch)`: with that
    /// version, the `Else` here pops `CaseBranch` immediately and the
    /// expected `CloseBlock` before it never appears; `On` (the branch's
    /// second constructor pattern) and the nested `if`'s own `else`/`On`
    /// then diverge from what's asserted below.
    #[test]
    fn nested_if_else_inside_case_branch_does_not_close_case_block() {
        test_layout_without_error(
            vec![
                ident_token("f"),
                ident_token("v"),
                ident_token("w"),
                Token::Equal,
                newline(),
                indent(),
                Token::Case,
                ident_token("v"),
                Token::Of,
                newline(),
                indent(),
                indent(),
                ident_token("On"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                Token::If,
                ident_token("w"),
                Token::Then,
                newline(),
                indent(),
                indent(),
                indent(),
                indent(),
                ident_token("Off"),
                newline(),
                indent(),
                indent(),
                indent(),
                Token::Else,
                newline(),
                indent(),
                indent(),
                indent(),
                indent(),
                ident_token("On"),
                newline(),
                newline(),
                indent(),
                indent(),
                ident_token("Off"),
                Token::Arrow,
                newline(),
                indent(),
                indent(),
                indent(),
                ident_token("On"),
                newline(),
            ],
            vec![
                Token::OpenBlock,
                ident_token("f"),
                ident_token("v"),
                ident_token("w"),
                Token::Equal,
                Token::Case,
                Token::OpenBlock,
                ident_token("v"),
                Token::CloseBlock,
                Token::Of,
                Token::OpenBlock,
                ident_token("On"),
                Token::Arrow,
                Token::OpenBlock,
                Token::If,
                ident_token("w"),
                Token::Then,
                ident_token("Off"),
                Token::Else,
                ident_token("On"),
                Token::CloseBlock, // closes the first branch's body (CaseBranch) — triggered by the next pattern, not by `else`
                ident_token("Off"),
                Token::Arrow,
                Token::OpenBlock,
                ident_token("On"),
                Token::CloseBlock, // closes the second branch's body (CaseBranch)
                Token::CloseBlock, // closes the branch list (CaseBlock)
                Token::CloseBlock, // closes the top level declaration
            ],
        )
    }

    /// Poll `iter` up to `cap` times, stopping early if it terminates.
    ///
    /// The cap is what makes a non-terminating iterator show up as a failed
    /// assertion rather than as a hung test process.
    fn drain_bounded<I: Iterator>(iter: &mut I, cap: usize) -> Vec<I::Item> {
        let mut items = Vec::with_capacity(cap);

        for _ in 0..cap {
            match iter.next() {
                Some(item) => items.push(item),
                None => break,
            }
        }

        items
    }

    /// A consumer which keeps polling past a `LayoutError` must not see that
    /// same error again, and iteration has to terminate (`BUG-4`).
    ///
    /// The source's `y` is at column 3, left of the column 5 its `case` branch
    /// block requires, and so violates that block's minimum indentation. Note that
    /// column 3 is *also* what the implicit-block-closing rule would key on, but
    /// that rule runs after the indentation check, so what comes out here is the
    /// indentation error and not a `CloseBlock`.
    ///
    /// Verified to fail by neutralising both halves of the fix: restoring the
    /// `self.reprocess_tokens.push(token.clone())` on `handle_next_token`'s
    /// error branch *and* removing the `finished` guard from `Iterator::next`.
    /// Either one alone stops the loop, so both have to be reverted to observe
    /// the original bug — with both reverted this collects `CAP` items, the
    /// last three of which are the identical error at the identical position.
    #[test]
    fn layout_error_is_never_reported_twice() {
        const CAP: usize = 40;

        let source = "f x =\n  case x of\n    Just y ->\n  y\n";
        let tokens = tokenizer::make_tokenizer(source).map(|r| r.map_err(Error::from));

        let mut iter = layout(tokens, chunk::end_of(source));
        let items = drain_bounded(&mut iter, CAP);

        assert!(
            items.len() < CAP,
            "the iterator did not terminate within {} items: {:?}",
            CAP,
            items
        );
        assert!(iter.next().is_none(), "the iterator restarted after ending");

        let errors: Vec<_> = items.iter().filter(|item| item.is_err()).collect();
        assert_eq!(
            errors.len(),
            1,
            "expected exactly one error, got {:?}",
            items
        );

        match items.last() {
            Some(Err(Error::Layout(LayoutError::LayoutError { token, offside, .. }))) => {
                assert_eq!(token.value, ident_token("y"));
                assert_eq!(token.start().column, 3);
                assert_eq!(offside.context, Context::CaseBlock(Some(5)));
            }
            other => panic!("expected a trailing layout error, got {:?}", other),
        }
    }

    /// The same fuse has to cover errors which `Layout` did not raise itself.
    /// `handle_next_token` propagates an upstream (tokenizer) error with `?`
    /// without consuming any token from the source, so a caller polling past it
    /// would otherwise keep seeing whatever the source iterator hands out next.
    ///
    /// Verified to fail by removing the `finished` guard from `Iterator::next`:
    /// the source below then yields its second `Err` too, and the assertion on
    /// the item count goes red.
    #[test]
    fn upstream_error_also_stops_iteration() {
        // Any `Error` does here: `Layout` is generic over the source iterator
        // and only ever propagates what it is given.
        let upstream_error = || Err(Error::InvalidToken(BytePos(0)));

        let mut iter = layout(
            vec![upstream_error(), upstream_error()].into_iter(),
            Position::default(),
        );
        let items = drain_bounded(&mut iter, 4);

        assert_eq!(
            items.len(),
            1,
            "iteration continued past an upstream error: {:?}",
            items
        );
        assert!(matches!(items[0], Err(Error::InvalidToken(_))));
        assert!(iter.next().is_none(), "the iterator restarted after ending");
    }

    /// The `FusedIterator` impl claims `Layout` cannot yield `Some` after a
    /// `None`. The `Err` path is terminal by decision, but the `EndOfFile` path
    /// is re-derived from the source on every call, so on its own it inherits
    /// whatever the source does — and `Iterator`'s contract lets a source hand
    /// out `Some` again after `None`. The source below does exactly that.
    ///
    /// Verified to fail by removing `self.finished = true;` from `next`'s
    /// `EndOfFile` arm: `Layout` then asks the resumed source for more tokens
    /// and yields the second identifier, so the length assertion goes red.
    #[test]
    fn iteration_does_not_resume_after_a_non_fused_source_ends() {
        // Yields one token, then `None`, then another token — legal for a
        // plain `Iterator`, and precisely what `FusedIterator` forbids.
        let mut steps = vec![
            Some(ident_token("a")),
            None,
            Some(ident_token("b")),
            Some(ident_token("c")),
        ]
        .into_iter();
        let mut pos = Position::new(0, 1, 1);
        let source = std::iter::from_fn(move || {
            let token = steps.next()??;
            let start = pos;
            pos.increment();
            Some(Ok(spanned(start, pos, token)))
        });

        let mut iter = layout(source, Position::default());
        let items = drain_bounded(&mut iter, 8);

        // `OpenBlock`, the single identifier, and the `CloseBlock` emitted for
        // the top level context when the source first reports exhaustion.
        assert_eq!(
            items.len(),
            3,
            "iteration resumed after the source reported exhaustion: {:?}",
            items
        );
        assert!(iter.next().is_none(), "the iterator restarted after ending");
    }
}
