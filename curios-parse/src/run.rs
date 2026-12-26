use {
    super::{Dropped, IntoParser, Memo, Parsed, Parser, ParserError, ParserState},
    curios_common::{Source, Span, grown},
    curios_tracing::profile,
    std::{cell::RefCell, collections::BTreeMap, fmt, path::Path, sync::Arc},
};

/// One parse of one source and what it remembers: the packrat memo its [`memoize`](crate::memoize)d parsers answer from, the spans its grammar asks it to keep ([`kept`]), and the failures it dropped and went on past, which its states carry. Made by [`run_parser`] and dropped before it returns, so no parse reads what another remembered, and nothing a parse remembered outlives it.
pub struct Run<'a> {
    source: &'a Arc<Source>,
    memo: Memo,
    kept: RefCell<BTreeMap<usize, Span>>,
    dropped: Dropped,
}

impl<'a> Run<'a> {
    /// The source the run reads.
    pub fn source(&self) -> &'a Arc<Source> {
        self.source
    }

    /// The run's packrat memo.
    pub fn memo(&self) -> &Memo {
        &self.memo
    }

    /// The failures the run dropped.
    pub fn dropped(&self) -> &Dropped {
        &self.dropped
    }
}

/// A run prints as the source it reads: what it remembers is the parse's own, and a memoized value has no printing.
impl fmt::Debug for Run<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("Run")
            .field("source", self.source)
            .finish_non_exhaustive()
    }
}

/// What a parse answered, beside the spans its grammar kept ([`kept`]), ascending.
#[derive(Debug)]
pub struct Ran<A> {
    pub value: A,
    pub kept: Vec<Span>,
}

/// Runs `parser` and has the run keep the span it covered, once for where it starts: what a grammar keeps of its own beside the tree it builds, as the surface keeps its comments. Keyed by its start, so a span an alternative reads again after another backtracked is kept once.
pub fn kept<'a, T, M>(parser: impl IntoParser<'a, T, M>) -> impl Parser<'a, T> {
    move |state: ParserState<'a>| {
        let (item, next) = parser.into_parser().parse(state)?;
        let span = state.span_to(&next);
        state.run().kept.borrow_mut().insert(span.start, span);

        Ok((item, next))
    }
}

/// The span [`run_parser`] opens, grouped by the source it parses.
pub const RUN_PARSER: &str = "run_parser";

/// The entry point: runs `parser` from the start of `source` in a run of its own, made here and dropped before this returns, and hands back what it answered beside the spans it kept; a parse that fails hands back nothing. Does *not* require the input to be fully consumed — end the grammar with [`take_eof`](crate::take_eof) if trailing text should be an error.
///
/// A parser is taken for whatever lifetime the run has, so what is handed over is a closure of the state that runs its chain: `run_parser(source, |state| item.and_drop(take_eof).parse(state))`.
pub fn run_parser<A>(
    source: &Arc<Source>,
    parser: impl for<'r> FnOnce(ParserState<'r>) -> Parsed<'r, A>,
) -> Result<Ran<A>, ParserError> {
    // One span per parse, named by what is being parsed: a test that parses several sources otherwise reads as one undifferentiated stream of choices.
    profile!(
        RUN_PARSER,
        group = &source.name().map_or_else(
            || source
                .file()
                .unwrap_or(Path::new("<text>"))
                .display()
                .to_string(),
            ToString::to_string
        )
    );

    // On a segment of its own, as every other stage enters: the grammar's nonterminals recurse per nesting, beneath `recurse`. The run is dropped on it too: the memo's entries share the parsed tree, and a deep one that only they hold drops with them.
    grown(|| {
        let run = Run {
            source,
            memo: Memo::default(),
            kept: RefCell::new(BTreeMap::new()),
            dropped: Dropped::default(),
        };
        let value = parser(ParserState::new(&run)).map(|(value, _)| value)?;

        Ok(Ran {
            value,
            kept: run.kept.into_inner().into_values().collect(),
        })
    })
}
