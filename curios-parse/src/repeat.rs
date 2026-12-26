use {
    super::{Built, Parser, ParserError, ParserState, Ready},
    curios_common::Span,
};

#[cfg(test)]
mod tests;

/// What a repetition takes: something that hands it a parser for each iteration, a [`Parser`] being single-use. A function that builds one, called once an iteration, or a parser that is `Copy` — a nonterminal, which is a function of the input and so is one. `M` says which, and is never written.
pub trait Repeated<'a, T, M> {
    type Parser: Parser<'a, T>;

    /// The parser of the next iteration.
    fn next(&mut self) -> Self::Parser;
}

impl<'a, T, P, F> Repeated<'a, T, Built> for F
where
    P: Parser<'a, T>,
    F: FnMut() -> P,
{
    type Parser = P;

    fn next(&mut self) -> P {
        self()
    }
}

impl<'a, T, P> Repeated<'a, T, Ready> for P
where
    P: Parser<'a, T> + Copy,
{
    type Parser = P;

    fn next(&mut self) -> P {
        *self
    }
}

/// One item of a [`recover`]ed repetition: what parsed, with the text its parse consumed, or what broke and the text the loop skipped to resume.
#[derive(Debug)]
pub enum Recovered<T> {
    Item { item: T, span: Span },
    Broken { error: ParserError, span: Span },
}

/// Where an item of a [`recover`]ed repetition broke: the source's whole text, where the repetition's first item began in it, and where the broken one did.
#[derive(Debug, Clone, Copy)]
pub struct Breakage<'a> {
    pub text: &'a str,
    pub first: usize,
    pub began: usize,
}

/// [`many0`] that resumes past a committed failure instead of aborting on it. The failure is kept as [`Recovered::Broken`] with the span from where the item began to where parsing resumed, and `places` says where an item could next begin: offsets past where the broken one did, in the order they stand. Each is tried, never trusted. One at or past the failure is resumed at whatever stands there, and one short of it, which the broken item read over, only where an item reads or breaks: text there that neither of two readings opens ([`contested`](crate::contested)) is part of the broken item; with none left the broken item takes the rest of the input, and the loop ends. An uncommitted failure ends the loop exactly as [`many0`]'s does, so a caller's tail grammar still gets its turn and the item-or-tail ambiguity gains no heuristic. What was read at the place resumed at is what the loop goes on from, so no item is read twice.
pub fn recover<'a, T, M, P>(
    mut each: impl Repeated<'a, T, M>,
    places: impl Fn(Breakage<'a>) -> P,
) -> impl Parser<'a, Vec<Recovered<T>>>
where
    P: Iterator<Item = usize>,
{
    recovering(
        move |state| match each.next().parse(state) {
            Ok((item, next)) => Found::Item(item, next),
            Err(error) if error.is_committed() => Found::Broken(error),
            Err(error) => Found::Nothing(error),
        },
        places,
    )
}

/// [`recover`] of a list that runs to `end`, which is tried before each item: what neither ends the list nor reads as an item is a broken item, whether or not its failure committed. Of two failures that did not, `end`'s and the item's, the one kept is the one that read further, `end`'s on a tie, so text that begins no item is told what would have ended the list and a malformed item what broke it. A place the list ends at is resumed at too, though the broken item had read past it.
pub fn recover_until<'a, T, M, N, P>(
    mut each: impl Repeated<'a, T, M>,
    mut end: impl Repeated<'a, (), N>,
    places: impl Fn(Breakage<'a>) -> P,
) -> impl Parser<'a, Vec<Recovered<T>>>
where
    P: Iterator<Item = usize>,
{
    recovering(
        move |state| {
            let unended = match end.next().parse(state) {
                Ok(((), next)) => return Found::End(next),
                Err(error) => error,
            };

            match each.next().parse(state) {
                Ok((item, next)) => Found::Item(item, next),
                Err(error) if error.is_committed() => Found::Broken(error),
                Err(error) => Found::Broken(unended.further(error)),
            }
        },
        places,
    )
}

/// What a repetition that recovers finds where it looks for its next item, with where the item, or the list, ends.
enum Found<'a, T> {
    Item(T, ParserState<'a>),
    Broken(ParserError),
    End(ParserState<'a>),
    /// No item, which ends a list that names no end, and what an item wanted there.
    Nothing(ParserError),
}

/// The one loop behind [`recover`]/[`recover_until`]: accumulate what `find` finds until the list ends, resuming past a broken item at one of `places`.
fn recovering<'a, T, P>(
    mut find: impl FnMut(ParserState<'a>) -> Found<'a, T>,
    places: impl Fn(Breakage<'a>) -> P,
) -> impl Parser<'a, Vec<Recovered<T>>>
where
    P: Iterator<Item = usize>,
{
    move |mut state: ParserState<'a>| {
        let text = state.source().text();
        let first = state.offset();
        let mut items = Vec::new();
        let mut found = find(state);

        loop {
            match found {
                Found::Item(item, next_state) => {
                    let next_state = advanced(&state, next_state);

                    items.push(Recovered::Item {
                        item,
                        span: state.span_to(&next_state),
                    });
                    state = next_state;
                    found = find(state);
                }
                Found::Broken(error) => {
                    let resumed = places(Breakage {
                        text,
                        first,
                        began: state.offset(),
                    })
                    .map(|place| advanced(&state, state.afresh().jump_to(place)))
                    .find_map(|place| {
                        let found = find(place);
                        let stands = match &found {
                            Found::Item(..) | Found::End(_) => true,
                            Found::Broken(refusal) => {
                                refusal.is_committed() && !refusal.is_contested()
                            }
                            Found::Nothing(_) => false,
                        };

                        (place.offset() >= error.read_to() || stands).then_some((place, found))
                    });
                    let (place, next) = match resumed {
                        Some((place, next)) => (place, Some(next)),
                        None => (state.jump_to(text.len()), None),
                    };

                    items.push(Recovered::Broken {
                        error,
                        span: state.span_to(&place),
                    });
                    state = place;
                    let Some(next) = next else {
                        return Ok((items, state));
                    };
                    found = next;
                }
                Found::End(state) => return Ok((items, state)),
                Found::Nothing(error) => return Ok((items, state.dropping(error))),
            }
        }
    }
}

/// `next`, where a repetition's step that began at `from` left the input: a step that consumed nothing would be taken again forever, a fault of the grammar and not of its input, so it panics. Every repetition asks it of each step.
fn advanced<'a>(from: &ParserState<'a>, next: ParserState<'a>) -> ParserState<'a> {
    if !next.moved_from(from) {
        panic!("Infinite repetition");
    }

    next
}

/// The one loop behind [`many0`]/[`many1`]: accumulate until the first recoverable failure, panicking on zero-width progress; `require_first` decides whether an empty result reports that failure instead of an empty list.
fn many_core<'a, T, M>(
    mut each: impl Repeated<'a, T, M>,
    require_first: bool,
) -> impl Parser<'a, Vec<T>> {
    move |mut state: ParserState<'a>| {
        let mut items = Vec::new();

        let error = loop {
            match each.next().parse(state) {
                Ok((item, next_state)) => {
                    items.push(item);
                    state = advanced(&state, next_state);
                }
                Err(error) => break error,
            }
        };

        if (require_first && items.is_empty()) || error.is_committed() {
            return Err(error);
        }

        Ok((items, state.dropping(error)))
    }
}

/// Zero or more repetitions of the parser `each` hands over. Takes what hands it a parser for each iteration ([`Repeated`]) rather than a parser because [`Parser`] is single-use — every iteration needs a fresh instance. Stops at the first recoverable failure, which goes with the state it leaves for a parse that stops short of it; a [`commit`](crate::commit)ted failure aborts the whole parse, and a repetition that succeeds without consuming input panics rather than loop forever.
pub fn many0<'a, T, M>(each: impl Repeated<'a, T, M>) -> impl Parser<'a, Vec<T>> {
    many_core(each, false)
}

/// Like [`many0`] but the first item is mandatory: its failure is the whole parser's failure rather than an empty list.
pub fn many1<'a, T, M>(each: impl Repeated<'a, T, M>) -> impl Parser<'a, Vec<T>> {
    many_core(each, true)
}

/// Whether a separator stood between two items, and the state a list goes on, or ends, from.
enum Separated<'a> {
    By(ParserState<'a>),
    Not(ParserState<'a>),
}

/// Consumes one separator between `sep_by*` items: `Separated::By(state)` advances past it, `Separated::Not(state)` means it wasn't there (a recoverable failure, dropped on the way to that state — the caller ends the list), and a committed failure propagates. Panics on zero-width progress, like the repetition combinators. The separator step of [`sep_by_core`]'s loop.
fn parse_separator<'a, S>(
    separator: impl Parser<'a, S>,
    state: ParserState<'a>,
) -> Result<Separated<'a>, ParserError> {
    match separator.parse(state) {
        Ok((_, next_state)) => Ok(Separated::By(advanced(&state, next_state))),
        Err(error) if error.is_committed() => Err(error),
        Err(error) => Ok(Separated::Not(state.dropping(error))),
    }
}

/// The one loop behind the two `sep_by*` combinators. `require_first` decides whether a failed first item is the whole parser's failure or an empty list; a separator followed by a recoverable item failure ends the list with the separator consumed instead of failing. Panics on zero-width progress, like [`many_core`].
fn sep_by_core<'a, T, S, M, N>(
    mut each: impl Repeated<'a, T, M>,
    mut separator: impl Repeated<'a, S, N>,
    require_first: bool,
) -> impl Parser<'a, Vec<T>> {
    move |state: ParserState<'a>| {
        let start = state;

        let (item, mut state) = match each.next().parse(state) {
            Ok((item, next_state)) => (item, advanced(&start, next_state)),
            Err(error) if require_first || error.is_committed() => return Err(error),
            Err(error) => return Ok((Vec::new(), state.dropping(error))),
        };

        let mut items = vec![item];

        loop {
            let after = match parse_separator(separator.next(), state)? {
                Separated::By(after) => after,
                Separated::Not(state) => return Ok((items, state)),
            };
            match each.next().parse(after) {
                Ok((item, next_state)) => {
                    items.push(item);
                    state = advanced(&after, next_state);
                }
                Err(error) if error.is_committed() => return Err(error),
                // The separator was trailing: keep it consumed, end the list.
                Err(error) => return Ok((items, after.dropping(error))),
            }
        }
    }
}

/// Zero or more `each` items separated by `separator` (separators dropped), admitting and dropping one trailing separator: a separator followed by a failed item parse ends the list with the separator consumed instead of failing, so `{ a, b, }` parses like `{ a, b }`. As with [`many0`], `each` and `separator` hand over a fresh single-use [`Parser`] per iteration, and an iteration that consumes no input panics as an infinite repetition.
pub fn sep_by0_trailing<'a, T, S, M, N>(
    each: impl Repeated<'a, T, M>,
    separator: impl Repeated<'a, S, N>,
) -> impl Parser<'a, Vec<T>> {
    sep_by_core(each, separator, false)
}

/// One or more `each` items separated by `separator` (separators dropped), admitting and dropping one trailing separator — the nonempty sibling of [`sep_by0_trailing`]: `(a, b,)` parses like `(a, b)`, while an empty list still fails on the first item.
pub fn sep_by1_trailing<'a, T, S, M, N>(
    each: impl Repeated<'a, T, M>,
    separator: impl Repeated<'a, S, N>,
) -> impl Parser<'a, Vec<T>> {
    sep_by_core(each, separator, true)
}
