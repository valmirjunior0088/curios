use {
    crate::{Carried, ParserError, Run},
    curios_common::{Source, Span},
    std::sync::Arc,
};

/// Where a parse stands in its input: what a parser is a function of. Opaque to a grammar, which hands it on.
///
/// **It carries the furthest failure dropped on the way to it**, where that one's reader read further than it stands: an alternative that failed before a later one succeeded, or the item a repetition ended on. The text is right up to where that reader stopped, by the one reading that got there, so whatever fails short of it is told as that failure. A parse that stands there or past it has found another reading, and lets the failure go.
#[derive(Debug, Clone, Copy)]
pub struct ParserState<'a> {
    offset: usize,
    /// Where the last written text ended: past the last character a parser read outside [`trivia`](crate::trivia), which a place ends at.
    written: usize,
    string: &'a str,
    /// The run the parse is, which holds its source and what it remembers.
    run: &'a Run<'a>,
    /// The failure it carries, which always read further than `offset`.
    carried: Option<Carried>,
}

impl<'a> ParserState<'a> {
    /// The start of `run`'s source.
    pub(crate) fn new(run: &'a Run<'a>) -> Self {
        Self {
            offset: 0,
            written: 0,
            string: run.source().text(),
            run,
            carried: None,
        }
    }

    /// The run the parse is: what [`memoize`](crate::memoize) answers from and [`kept`](crate::kept) keeps in.
    pub(crate) fn run(&self) -> &'a Run<'a> {
        self.run
    }

    /// Where the state stands, a byte offset into its source: what a memo is keyed by and a failure or a mark records.
    pub(crate) fn offset(&self) -> usize {
        self.offset
    }

    /// Where the last written text ended, a byte offset into its source no further than [`ParserState::offset`].
    pub(crate) fn written(&self) -> usize {
        self.written
    }

    /// This state, the last written text ending at `written`: what [`trivia`](crate::trivia) leaves a state past what it read, and a memo one it resumes.
    pub(crate) fn written_at(self, written: usize) -> Self {
        Self { written, ..self }
    }

    /// The source the state reads.
    pub(crate) fn source(&self) -> &'a Arc<Source> {
        self.run.source()
    }

    /// The input from here to its end.
    pub(crate) fn rest(&self) -> &'a str {
        self.string
    }

    /// The character just before here, or `None` at the start of the input.
    pub(crate) fn char_before(&self) -> Option<char> {
        self.source().text()[..self.offset].chars().next_back()
    }

    /// The state past `literal`, where the input here starts with it.
    pub(crate) fn after(self, literal: &str) -> Option<Self> {
        self.string
            .starts_with(literal)
            .then(|| self.past(literal.len()))
    }

    /// The state `width` bytes on, those bytes read as written text: the written text ends there where they are any, and where it ended where they are none.
    fn past(self, width: usize) -> Self {
        let offset = self.offset + width;
        Self {
            offset,
            written: match width {
                0 => self.written,
                _ => offset,
            },
            string: &self.string[width..],
            run: self.run,
            carried: self.carried_past(offset),
        }
    }

    /// Whether the parse stands elsewhere than at `earlier`: what a repetition asks of a step to know it consumed input.
    pub(crate) fn moved_from(&self, earlier: &Self) -> bool {
        self.offset != earlier.offset
    }

    /// The span from here to `end`.
    pub(crate) fn span_to(&self, end: &Self) -> Span {
        Span::new(self.source().clone(), self.offset, end.offset)
    }

    /// The place from here to where the text written by `end` ended, never before here: the span from here to `end` without the blanks and comments it read last.
    pub(crate) fn place_to(&self, end: &Self) -> Span {
        Span::new(
            self.source().clone(),
            self.offset,
            end.written.max(self.offset),
        )
    }

    pub(crate) fn take_n(self, n: usize) -> Option<(&'a str, Self)> {
        let mut iter = self.string.char_indices();

        for _ in 0..n {
            iter.next()?;
        }

        let width = iter.next().map_or(self.string.len(), |(i, _)| i);

        Some((&self.string[..width], self.past(width)))
    }

    pub(crate) fn take_while<F>(self, mut predicate: F) -> (&'a str, Self)
    where
        F: FnMut(char) -> bool,
    {
        let width = self
            .string
            .find(|char| !predicate(char))
            .unwrap_or(self.string.len());

        (&self.string[..width], self.past(width))
    }

    pub(crate) fn is_finished(&self) -> bool {
        self.string.is_empty()
    }

    /// Rebuilds the state at an absolute byte `offset` into the same source, the written text ending where it did or at `offset`, whichever is earlier. Used by [`memoize`](crate::memoize) to resume from a cached parse without re-walking the input, by [`recover`](crate::recover) to resume past a broken item, and by [`fail_after`](crate::fail_after) and [`fail_at`](crate::fail_at) to stand a failure where the written text, or the text it is about, ended; all parser offsets are byte offsets, so slicing the source's text is exact.
    pub(crate) fn jump_to(self, offset: usize) -> Self {
        Self {
            offset,
            written: self.written.min(offset),
            string: &self.source().text()[offset..],
            run: self.run,
            carried: self.carried_past(offset),
        }
    }

    /// The failure the state carries.
    pub(crate) fn carried_failure(&self) -> Option<ParserError> {
        self.carried
            .map(|carried| self.run.dropped().failure(carried))
    }

    /// Which failure the state carries, where that one read further than `offset`.
    fn carried_past(&self, offset: usize) -> Option<Carried> {
        self.carried
            .filter(|carried| self.run.dropped().stands_past(*carried, offset))
    }

    /// The state carrying nothing: what a parser is run at whose own failure is reworded or remembered, neither of which a failure dropped before it began may stand in for.
    pub(crate) fn afresh(self) -> Self {
        self.carrying(None)
    }

    /// This state, `error` having been dropped on the way to it: it carries the further of the two where it carried one, and nothing more where `error` read no further than here.
    #[inline]
    pub(crate) fn dropping(self, error: ParserError) -> Self {
        // Nearly every failure dropped read no further than here.
        match error.read_to() > self.offset {
            true => self.dropping_past(error),
            false => self,
        }
    }

    #[cold]
    fn dropping_past(self, error: ParserError) -> Self {
        let dropped = self.run.dropped();

        match self
            .carried
            .is_none_or(|carried| dropped.outranked(carried, &error))
        {
            true => self.carrying(Some(dropped.record(error))),
            false => self,
        }
    }

    /// This state, reached from `earlier` by a parser run [`afresh`](Self::afresh) there: it carries the further of what the two do.
    pub(crate) fn resuming(self, earlier: Self) -> Self {
        match (earlier.carried_past(self.offset), self.carried) {
            (None, _) => self,
            (before, None) => self.carrying(before),
            (Some(before), Some(own)) => {
                self.carrying(Some(self.run.dropped().further(before, own)))
            }
        }
    }

    /// Which failure the state carries, for a memo of what a parser left.
    pub(crate) fn carried(&self) -> Option<Carried> {
        self.carried
    }

    /// The state carrying `carried` alone: what a memo resumes with.
    pub(crate) fn carrying(self, carried: Option<Carried>) -> Self {
        Self { carried, ..self }
    }
}
