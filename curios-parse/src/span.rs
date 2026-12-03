use {
    super::{IntoParser, Parser, ParserState},
    curios_common::{Source, Span},
    std::sync::Arc,
};

/// Pairs the parser's output with the [`Span`] covering exactly the bytes it consumed, the blanks and comments it read last included: what a formatter marks a construct's ends by. A place a report points at is [`placed`].
pub fn spanned<'a, T, M>(parser: impl IntoParser<'a, T, M>) -> impl Parser<'a, (Span, T)> {
    move |state: ParserState<'a>| {
        let start = state;
        let (item, state) = parser.into_parser().parse(state)?;

        Ok(((start.span_to(&state), item), state))
    }
}

/// Pairs the parser's output with its place: the [`Span`] from where it began to where the text it wrote ended, without the blanks and comments it read after that ([`trivia`](crate::trivia)) — how surface parsers attach source locations, so wrap the whole construct rather than its pieces.
pub fn placed<'a, T, M>(parser: impl IntoParser<'a, T, M>) -> impl Parser<'a, (Span, T)> {
    move |state: ParserState<'a>| {
        let start = state;
        let (item, state) = parser.into_parser().parse(state)?;

        Ok(((start.place_to(&state), item), state))
    }
}

/// A bookmarked parse position, for building a [`Span`] after the fact from two positions captured at different points in a grammar — [`spanned`] only covers what its one wrapped parser itself consumes, so a node whose span should reach further (e.g. through a tail parsed by a separate step) needs this instead.
#[derive(Debug, Clone)]
pub struct Mark {
    offset: usize,
    source: Arc<Source>,
}

impl Mark {
    pub(crate) fn offset(&self) -> usize {
        self.offset
    }

    /// The span between this mark and `end` (order-independent — whichever offset is smaller becomes the start).
    pub fn to(&self, end: &Mark) -> Span {
        let (start, end) = match self.offset <= end.offset {
            true => (self.offset, end.offset),
            false => (end.offset, self.offset),
        };

        Span::new(self.source.clone(), start, end)
    }
}

/// The current parse position as a value, for later use with [`Mark::to`]. Consumes no input.
pub fn mark<'a>() -> impl Parser<'a, Mark> {
    |state: ParserState<'a>| {
        Ok((
            Mark {
                offset: state.offset(),
                source: state.source().clone(),
            },
            state,
        ))
    }
}

/// Where the last written text ended, as a value: the end of a place that begins at an earlier [`mark`], which [`placed`] cannot wrap. Consumes no input.
pub fn ended<'a>() -> impl Parser<'a, Mark> {
    |state: ParserState<'a>| {
        Ok((
            Mark {
                offset: state.written(),
                source: state.source().clone(),
            },
            state,
        ))
    }
}
