#[derive(Debug, PartialEq, Clone, Copy, Default)]
pub struct Position {
    /// The byte index in the original source code
    pub absolute: BytePos,
    /// Column is a 1-indexed value telling us where the character is on a line. Each
    /// Unicode scalar value moves it by one, however many bytes it takes, so it is not an
    /// offset: [`absolute`](Position::absolute) is the byte offset
    pub column: usize,
    /// Line is a 1-indexed value telling us on which line the character is
    pub line: usize,
}

impl Position {
    pub fn new(byte_index: usize, column: usize, line: usize) -> Position {
        Position {
            absolute: BytePos(byte_index as u32),
            column,
            line,
        }
    }

    /// Step past one character of one byte.
    pub fn increment(&mut self) {
        self.advance(' ');
    }

    /// Step past `c`, which is not a line ending: the byte offset moves by the bytes `c`
    /// takes in UTF-8, the column by one.
    pub fn advance(&mut self, c: char) {
        self.absolute += c.len_utf8() as u32;
        self.column += 1;
    }

    pub fn new_line(&mut self) {
        self.absolute += 1;
        self.column = 1;
        self.line += 1;
    }

    /// reset the position to the beginning of a document
    pub fn reset(&mut self) {
        self.absolute = BytePos(0);
        self.column = 1;
        self.line = 1;
    }
}

/// A value `T` enriched with its starting and ending position in the source code
#[derive(Clone, Debug, PartialEq)]
pub struct Spanned<I, T> {
    pub span: Span<I>,
    pub value: T,
}

impl<I, T> Spanned<I, T> {
    pub fn start(&self) -> &I {
        &self.span.start
    }

    pub fn end(&self) -> &I {
        &self.span.end
    }

    pub fn map<U, F>(self, mut f: F) -> Spanned<I, U>
    where
        F: FnMut(T) -> U,
    {
        Spanned {
            span: self.span,
            value: f(self.value),
        }
    }
}

impl<I, T> From<(I, T, I)> for Spanned<I, T> {
    fn from(tuple: (I, T, I)) -> Self {
        let (start, value, end) = tuple;

        Spanned {
            span: Span { start, end },
            value,
        }
    }
}

pub fn spanned<I, T>(start: I, end: I, value: T) -> Spanned<I, T> {
    Spanned {
        span: Span { start, end },
        value,
    }
}

/// A `Span` represents a section of the original source code
///
/// TODO `Span` is curently generic. Once we have something working
/// end to end, we should see if we are using `BytePos` everywhere
/// or not.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Span<I> {
    pub start: I,
    pub end: I,
}

/// The raw byte index.
///
/// We use a 32-bit integer here for space efficiency, assuming we won't
/// be working with sources larger than 4GB.
#[derive(Clone, Copy, Debug, PartialEq, Default)]
pub struct BytePos(pub u32);

impl BytePos {
    pub fn to_range(self) -> std::ops::Range<usize> {
        let u = self.0 as usize;

        u..u
    }
}

impl Span<BytePos> {
    /// This method will panic when used on 16 bits platform or less.
    /// We assume zelkova won't support such platform.
    pub fn to_range(self) -> std::ops::Range<usize> {
        let start = self.start.0 as usize;
        let end = self.end.0 as usize;

        start..end
    }
}

/// The position of an AST node in the source it was parsed from, if it had one.
///
/// # Why `PartialEq` is blind
///
/// `PartialEq` here always returns `true`, so two nodes that differ only in where
/// they were written compare equal. That is deliberate, not an oversight: the
/// parser tests compare a whole `Module` value against a literal built by hand,
/// and a hand-written literal cannot know the byte offsets the tokenizer computed.
/// The alternative — a hand-written traversal that strips spans before comparing —
/// silently stops covering whatever node the next person forgets to add to it.
///
/// The cost is real and worth naming: a whole-value `assert_eq!` can no longer pin
/// *where* something parsed, because every span in it compares equal to every other.
/// A test that cares about a position therefore has to assert on `.span` directly.
///
/// Keeping the blindness inside this one newtype is what leaves [`Span`] and
/// [`Spanned`] with their real, derived equality, so the tokenizer, layout and
/// parser-error tests are unaffected.
///
/// # What `None` means
///
/// `None` means "not built from source": a node a test constructed by hand, or one
/// a future desugaring pass synthesised with nothing in the user's text to point at.
/// Such a node contributes no label to a diagnostic — it is skipped, not rendered as
/// a zero-width caret at the top of the file.
#[derive(Clone, Copy, Debug, Default)]
pub struct NodeSpan(Option<Span<BytePos>>);

impl NodeSpan {
    /// The span of a node the parser built, from the `@L`/`@R` its production captured.
    pub fn new(start: BytePos, end: BytePos) -> NodeSpan {
        NodeSpan(Some(Span { start, end }))
    }

    /// A node with no position: built by a test, or synthesised by the compiler.
    pub const fn none() -> NodeSpan {
        NodeSpan(None)
    }

    pub fn span(self) -> Option<Span<BytePos>> {
        self.0
    }

    /// The smallest span covering both, tolerating a missing one on either side.
    ///
    /// The result covers whatever stands between the two as well, so this is for two
    /// spans known to stand together: a declaration's annotation and bindings may not,
    /// and [`DeclarationSpans`] is what keeps them.
    pub fn merge(self, other: NodeSpan) -> NodeSpan {
        match (self.0, other.0) {
            (Some(a), Some(b)) => NodeSpan(Some(Span {
                start: if a.start.0 <= b.start.0 {
                    a.start
                } else {
                    b.start
                },
                end: if a.end.0 >= b.end.0 { a.end } else { b.end },
            })),
            (Some(a), None) => NodeSpan(Some(a)),
            (None, Some(b)) => NodeSpan(Some(b)),
            (None, None) => NodeSpan(None),
        }
    }

    /// A span from `start` to wherever `inner` ends.
    ///
    /// The end of a production is not always the `@R` after its last symbol. In
    /// `grammar.lalrpop`, `Expr`'s `case` alternative finishes by consuming a layout
    /// `CloseBlock`, and the layout pass positions an implicitly-closed block at the
    /// token that closed it — the first token of the *next* declaration, or, at end
    /// of file, `EndOfFile`, whose `BytePos` is 0. An `@R` taken past such a
    /// nonterminal therefore runs into the following declaration or inverts the span
    /// outright. Reading the end off the node the production just built sidesteps
    /// that: a node's own span already stops at the user's last character.
    ///
    /// A span-less `inner` — a hand-built node, never one the grammar produced —
    /// degrades to the empty span at `start` rather than to a wrong one.
    pub fn to_end_of(start: BytePos, inner: NodeSpan) -> NodeSpan {
        match inner.0 {
            Some(s) => NodeSpan::new(start, s.end),
            None => NodeSpan::new(start, start),
        }
    }

    /// The first `len` bytes of this span, or the whole span when it is shorter than that.
    ///
    /// For a caller that knows a node's text starts where the node does and how long the
    /// text is, and wants the position of that text alone: a constructor pattern's name,
    /// at the start of the pattern that holds its arguments too. The clamp keeps the
    /// result inside the node whatever `len` is. A span-less node has no prefix.
    pub fn prefix(self, len: usize) -> NodeSpan {
        match self.0 {
            Some(s) => {
                let len = u32::try_from(len).unwrap_or(u32::MAX);
                let end = s.start.0.saturating_add(len).min(s.end.0);
                NodeSpan::new(s.start, BytePos(end))
            }
            None => NodeSpan::none(),
        }
    }

    /// The byte range a `codespan_reporting::Label` wants, when there is one.
    pub fn to_range(self) -> Option<std::ops::Range<usize>> {
        self.0.map(|s| s.to_range())
    }
}

impl PartialEq for NodeSpan {
    /// Always `true` — see the type's documentation for why.
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

/// Where one declaration of a name was written: its annotations and its bindings, each
/// where it stands.
///
/// The source may write them apart, with other declarations between. One span over them all
/// would then cover those too, and a lookup by position would answer with this declaration
/// for an offset in another. So this holds a **run** for each stretch of the source: the
/// annotations and bindings with no other declaration between them are one run, and one that
/// stands apart from those before it starts the next. No run covers another declaration,
/// read or failed to parse; one can cover the blank lines and comments between its own
/// pieces. There is no span over the runs together.
///
/// A declaration written in one place, which is what the language asks of a module's own,
/// has one run. None at all is a declaration with no position, as [`NodeSpan::none`] is for
/// a node.
///
/// `PartialEq` always returns `true`, for the reason [`NodeSpan`]'s does. A test that cares
/// asserts on [`runs`](Self::runs).
#[derive(Clone, Debug, Default)]
pub struct DeclarationSpans(Vec<Span<BytePos>>);

impl DeclarationSpans {
    /// The runs of `pieces`, a declaration's annotations and bindings in source order, each
    /// with its index in the sequence of declarations it was written in. A piece joins the
    /// one before it when their indices are consecutive and none of `failed`, the chunks
    /// that failed to parse and so took no index, starts between them. A piece with no
    /// position is in no run.
    pub fn gather(pieces: &[(usize, NodeSpan)], failed: &[Span<BytePos>]) -> DeclarationSpans {
        let mut runs: Vec<Span<BytePos>> = Vec::new();
        let mut last = None;

        for (index, piece) in pieces {
            let Some(piece) = piece.span() else {
                continue;
            };
            let follows = last.is_some_and(|last| last + 1 == *index);
            last = Some(*index);

            match runs.last_mut() {
                Some(run)
                    if follows
                        && !failed.iter().any(|chunk| {
                            run.end.0 <= chunk.start.0 && chunk.start.0 < piece.start.0
                        }) =>
                {
                    run.end = piece.end;
                }
                _ => runs.push(piece),
            }
        }

        DeclarationSpans(runs)
    }

    /// A declaration with no position: nothing of it parsed, or a test built it.
    pub const fn none() -> DeclarationSpans {
        DeclarationSpans(Vec::new())
    }

    /// Each run, in source order.
    pub fn runs(&self) -> &[Span<BytePos>] {
        &self.0
    }

    /// The first run, or [`NodeSpan::none`] when there is none: where a diagnostic about the
    /// declaration as a whole points.
    pub fn first(&self) -> NodeSpan {
        NodeSpan(self.0.first().copied())
    }

    /// The first run that holds a binding, `annotation` being where the declaration's one
    /// annotation was written: the first run unless that is the annotation alone. It is
    /// that when no run holds a binding.
    pub fn first_with_binding(&self, annotation: NodeSpan) -> NodeSpan {
        self.0
            .iter()
            .copied()
            .find(|run| Some(*run) != annotation.span())
            .map_or(self.first(), |run| NodeSpan(Some(run)))
    }

    /// Whether `span` lies inside one of the runs.
    pub fn enclose(&self, span: Span<BytePos>) -> bool {
        self.0
            .iter()
            .any(|run| run.start.0 <= span.start.0 && span.end.0 <= run.end.0)
    }
}

impl From<NodeSpan> for DeclarationSpans {
    /// A declaration written as the one piece at `span`.
    fn from(span: NodeSpan) -> DeclarationSpans {
        DeclarationSpans(span.span().into_iter().collect())
    }
}

impl PartialEq for DeclarationSpans {
    /// Always `true` — see the type's documentation for why.
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl std::ops::Add<u32> for BytePos {
    type Output = BytePos;

    fn add(self, rhs: u32) -> BytePos {
        BytePos(self.0 + rhs)
    }
}

impl std::ops::AddAssign<u32> for BytePos {
    fn add_assign(&mut self, rhs: u32) {
        self.0 += rhs;
    }
}

#[cfg(test)]
mod tests {
    use super::Position;

    #[test]
    fn prefix_of_a_span_is_clamped_to_it() {
        use super::{BytePos, NodeSpan};

        let span = NodeSpan::new(BytePos(10), BytePos(17));
        assert_eq!(span.prefix(5).to_range(), Some(10..15));
        assert_eq!(span.prefix(7).to_range(), Some(10..17));
        assert_eq!(span.prefix(40).to_range(), Some(10..17));
        assert_eq!(span.prefix(usize::MAX).to_range(), Some(10..17));
        assert_eq!(span.prefix(0).to_range(), Some(10..10));
        assert_eq!(NodeSpan::none().prefix(3).to_range(), None);
    }

    #[test]
    fn position_increment() {
        let mut position = Position::new(0, 1, 1);

        position.increment();
        assert_eq!(position, Position::new(1, 2, 1));

        position.advance('a');
        assert_eq!(position, Position::new(2, 3, 1));
    }

    /// A character of several bytes moves the offset by all of them and the column by one.
    ///
    /// Verified to fail by making `advance` add `c.len_utf8()` to the column.
    #[test]
    fn position_advances_one_column_per_character() {
        let mut position = Position::new(0, 1, 1);

        position.advance('é');
        assert_eq!(position, Position::new(2, 2, 1));

        position.advance('𝑥');
        assert_eq!(position, Position::new(6, 3, 1));
    }

    #[test]
    fn position_reset() {
        let mut position = Position::new(42, 2, 2);
        position.reset();

        assert_eq!(position, Position::new(0, 1, 1));
    }

    #[test]
    fn position_fmt_debug() {
        assert_eq!(
            format!("{:?}", Position::new(54, 1, 1)),
            "Position { absolute: BytePos(54), column: 1, line: 1 }"
        );
    }
}
