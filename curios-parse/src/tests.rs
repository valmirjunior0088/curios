//! The packrat memo: a memoized parser answers again where it was asked before, and is told apart from every other by its own function.

use {
    crate::*,
    curios_common::Source,
    std::sync::atomic::{AtomicUsize, Ordering},
};

/// How many times [`one`] was parsed.
static ONES_PARSED: AtomicUsize = AtomicUsize::new(0);

/// How many times [`two`] was parsed.
static TWOS_PARSED: AtomicUsize = AtomicUsize::new(0);

/// A character read as `1`.
fn one<'a>(state: ParserState<'a>) -> Parsed<'a, u32> {
    ONES_PARSED.fetch_add(1, Ordering::Relaxed);
    take_n(1).map(|_| 1).parse(state)
}

/// The same character read as `2`: a parser of the same result as [`one`].
fn two<'a>(state: ParserState<'a>) -> Parsed<'a, u32> {
    TWOS_PARSED.fetch_add(1, Ordering::Relaxed);
    take_n(1).map(|_| 2).parse(state)
}

#[test]
fn two_memoized_parsers_of_one_result_stay_apart_and_are_each_parsed_once() {
    let source = Source::inline("x");

    let ran = run_parser(&source, |state| {
        look_ahead(memoize(one))
            .and(look_ahead(memoize(two)))
            .and(look_ahead(memoize(one)))
            .and(memoize(two))
            .parse(state)
    })
    .unwrap();

    assert_eq!(ran.value, (((1, 2), 1), 2));
    assert_eq!(ONES_PARSED.load(Ordering::Relaxed), 1);
    assert_eq!(TWOS_PARSED.load(Ordering::Relaxed), 1);
}
