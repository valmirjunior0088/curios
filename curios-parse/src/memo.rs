use {
    super::{Carried, Parsed, Parser, ParserError, ParserState},
    std::{
        any::{Any, TypeId},
        cell::RefCell,
        collections::HashMap,
        rc::Rc,
    },
};

/// A run's packrat cache for [`memoize`]d parsers, keyed by the parser's own function and a byte offset: the run's own ([`Run`](crate::Run)), so offsets never collide across independent parses.
#[derive(Default)]
pub struct Memo {
    entries: RefCell<HashMap<(TypeId, usize), MemoEntry>>,
}

/// One cached parse of one parser at one start offset: either the produced value (type-erased, since the table is shared across the memoized parsers) with where it resumes, or the verbatim error the parser failed with.
type MemoEntry = Result<(Rc<dyn Any>, Resume), ParserError>;

/// Where a memoized parse leaves the state: the offset it stopped at, where its written text ended where it wrote any — a parse that wrote none leaves its caller's, which another caller at the same offset need not share — and the failure it dropped itself, beside which each caller may carry one of its own.
#[derive(Clone, Copy)]
struct Resume {
    end: usize,
    written: Option<usize>,
    carried: Option<Carried>,
}

/// Wraps a parser so its result at each start offset is computed once and reused. This is what makes the term grammar linear instead of exponential: the same position is probed by several overlapping alternatives (a `(` is tried as a dependent function type, then a non-dependent one, then a lambda, then parens), and without memoization each retry re-parses the whole nested subterm.
///
/// Sound as straight packrat because every wrapped parser is a pure function of the offset — parsing carries no symbol table or other context that could make the same input parse differently, and what the caller dropped before it, which only a failure is told by, is kept out of the entry and weighed as each caller is answered. The wrapped parser must never re-enter itself at the *same* offset without consuming input (no left recursion), which the term grammar satisfies.
///
/// `parser` is told apart from every other by its own type, which a named function has to itself and which fixes its result, so no two parsers answer for each other and a result is never read at another type. A function pointer's type names no one function and a closure that holds a value may answer otherwise for each, so a parser of any size but zero does not compile.
pub fn memoize<'a, A, F>(parser: F) -> impl Parser<'a, A>
where
    F: Fn(ParserState<'a>) -> Parsed<'a, A> + 'static,
    A: Clone + 'static,
{
    const {
        assert!(
            size_of::<F>() == 0,
            "a memoized parser is a named function: a function pointer's type names no one function, and a closure that holds a value may answer otherwise for each"
        );
    }

    move |state: ParserState<'a>| {
        let key = (TypeId::of::<F>(), state.offset());
        let memo = &state.run().memo().entries;

        // Read into a binding of its own, so the table is not borrowed while the parser below records into it.
        let answered = memo.borrow().get(&key).cloned();
        if let Some(entry) = answered {
            return match entry {
                Ok((
                    value,
                    Resume {
                        end,
                        written,
                        carried,
                    },
                )) => {
                    let value = value
                        .downcast_ref::<A>()
                        .expect("a parser's own type fixes its result")
                        .clone();
                    let written = written.unwrap_or(state.written());
                    let next = state.jump_to(end).written_at(written).carrying(carried);

                    Ok((value, next.resuming(state)))
                }
                Err(error) => Err(error.weighed(state)),
            };
        }

        let result = parser(state.afresh());

        let entry: MemoEntry = match &result {
            Ok((value, next)) => Ok((
                Rc::new(value.clone()) as Rc<dyn Any>,
                Resume {
                    end: next.offset(),
                    written: (next.written() > state.offset()).then_some(next.written()),
                    carried: next.carried(),
                },
            )),
            Err(error) => Err(error.clone()),
        };

        memo.borrow_mut().insert(key, entry);

        match result {
            Ok((value, next)) => Ok((value, next.resuming(state))),
            Err(error) => Err(error.weighed(state)),
        }
    }
}
