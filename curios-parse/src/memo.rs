use {
    super::{IntoParser, Parser, ParserError, ParserState},
    std::{any::Any, cell::RefCell, collections::HashMap, rc::Rc},
};

/// A run's packrat cache for [`memoize`]d parsers, keyed by `(grammar key, byte offset)`: the run's own ([`Run`](crate::Run)), so offsets never collide across independent parses.
#[derive(Default)]
pub struct Memo {
    entries: RefCell<HashMap<(u32, usize), MemoEntry>>,
}

/// One cached parse at a given grammar key and start offset: either the produced value (type-erased, since the table is shared across the memoized parsers) with where it resumes, or the verbatim error the parser failed with.
type MemoEntry = Result<(Rc<dyn Any>, Resume), ParserError>;

/// Where a memoized parse leaves the state: the offset it stopped at, and where its written text ended where it wrote any — a parse that wrote none leaves its caller's, which another caller at the same offset need not share.
#[derive(Clone, Copy)]
struct Resume {
    end: usize,
    written: Option<usize>,
}

/// Wraps a parser so its result at each start offset is computed once and reused. This is what makes the term grammar linear instead of exponential: the same position is probed by several overlapping alternatives (a `(` is tried as a dependent function type, then a non-dependent one, then a lambda, then parens), and without memoization each retry re-parses the whole nested subterm.
///
/// Sound as straight packrat because the wrapped parsers (`curios-surface`'s term, atomic-term and two pattern nonterminals) are pure functions of the offset — parsing carries no symbol table or other context that could make the same input parse differently. `key` distinguishes the grammar nonterminals that share the table. The wrapped parser must never re-enter itself at the *same* offset without consuming input (no left recursion), which the term grammar satisfies.
pub fn memoize<'a, A, M>(key: u32, parser: impl IntoParser<'a, A, M>) -> impl Parser<'a, A>
where
    A: Clone + 'static,
{
    move |state: ParserState<'a>| {
        let offset = state.offset();
        let memo = &state.run().memo().entries;

        // Read into a binding of its own, so the table is not borrowed while the parser below records into it.
        let answered = memo.borrow().get(&(key, offset)).cloned();
        if let Some(entry) = answered {
            return match entry {
                Ok((value, Resume { end, written })) => {
                    let value = value
                        .downcast_ref::<A>()
                        .expect("memoized parser reused a key for a different type")
                        .clone();
                    let written = written.unwrap_or(state.written());

                    Ok((value, state.jump_to(end).written_at(written)))
                }
                Err(error) => Err(error),
            };
        }

        let result = parser.into_parser().parse(state);

        let entry: MemoEntry = match &result {
            Ok((value, next)) => Ok((
                Rc::new(value.clone()) as Rc<dyn Any>,
                Resume {
                    end: next.offset(),
                    written: (next.written() > offset).then_some(next.written()),
                },
            )),
            Err(error) => Err(error.clone()),
        };

        memo.borrow_mut().insert((key, offset), entry);

        result
    }
}
