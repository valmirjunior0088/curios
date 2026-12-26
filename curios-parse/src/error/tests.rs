//! Where a failure stands: the text its report underlines, which of two failures a choice tells, and which a parse fails as where it had dropped one and gone on.

use {crate::*, curios_common::Source};

/// The report `parser` fails with on `text`, as the text it underlines, where that begins, and what it says.
fn told<A>(
    text: &str,
    parser: impl for<'a> FnOnce(ParserState<'a>) -> Parsed<'a, A>,
) -> (String, usize, String) {
    let Err(error) = run_parser(&Source::inline(text), parser) else {
        panic!("{text:?} is read");
    };
    let report = error.report();
    let span = report.span().expect("a failure is located");

    (
        text[span.start..span.end].to_string(),
        span.start,
        error.format(),
    )
}

/// Refuses the word `ab` by a rule, having read it.
fn refused<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    mark()
        .and_drop(take_exact("ab"))
        .flat_map(|start| fail_from(&start, "`ab` is refused"))
        .parse(state)
}

/// Reads `ab` and misses the `;` after it.
fn owed<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_exact("ab").and_drop(take_exact(";")).parse(state)
}

/// Reads `ab!` and misses the `;` after it.
fn owed_further<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_exact("ab!").and_drop(take_exact(";")).parse(state)
}

#[test]
fn a_refusal_is_told_over_a_token_missed_where_its_text_ends() {
    for (text, start, report) in [
        told("ab!?", |state| refused.or(owed).parse(state)),
        told("ab!?", |state| owed.or(refused).parse(state)),
    ] {
        assert_eq!((text.as_str(), start), ("ab", 0), "{report}");
        assert!(report.contains("`ab` is refused"), "{report}");
    }

    for (text, start, report) in [
        told("ab!?", |state| refused.or(owed_further).parse(state)),
        told("ab!?", |state| owed_further.or(refused).parse(state)),
    ] {
        assert_eq!((text.as_str(), start), ("?", 3), "{report}");
        assert!(report.contains("expected: `;`"), "{report}");
    }
}

/// A look-ahead, a keyword that is another word, and a word a reader judges and declines each read nothing, however much they looked at: what read on is told over each of them.
#[test]
fn what_only_looked_at_its_text_fails_where_it_began() {
    for (text, start, report) in [
        told("abc", |state| {
            look_ahead(owed)
                .or(take_exact("a").and_drop(take_exact("x")))
                .parse(state)
        }),
        told("abc", |state| {
            take_keyword("let")
                .map(|_| ())
                .or(take_exact("a").and_drop(take_exact("x")))
                .parse(state)
        }),
        told("abc", |state| {
            take_while(|char| char != ' ')
                .and_then(|_| Err::<(), _>("no word is read here"))
                .or(take_exact("a").and_drop(take_exact("x")))
                .parse(state)
        }),
    ] {
        assert_eq!((text.as_str(), start), ("bc", 1), "{report}");
        assert!(report.contains("expected: `x`"), "{report}");
    }
}

/// Text two readings may open: where the other opens, the first's failure backtracks and a later alternative has its turn; where neither does, the further failure is the diagnosis, whichever of the two it is, and says that which was meant is not known. A failure the first committed to is its own.
#[test]
fn text_neither_of_two_readings_opens_is_told_by_the_further_failure() {
    let source = Source::inline("ab!?");

    let read = run_parser(&source, |state| {
        contested(owed, take_exact("ab!"))
            .or(take_exact("ab!?"))
            .parse(state)
    });
    assert!(read.is_ok(), "{read:?}");

    for error in [
        run_parser(&source, |state| {
            contested(owed, owed_further)
                .or(take_exact("ab!?"))
                .parse(state)
        }),
        run_parser(&source, |state| {
            contested(owed_further, owed)
                .or(take_exact("ab!?"))
                .parse(state)
        }),
    ]
    .map(Result::unwrap_err)
    {
        assert!(error.is_contested(), "{}", error.format());
        assert_eq!(error.start(), 3, "{}", error.format());
    }

    let own = run_parser(&source, |state| {
        contested(commit(owed), owed_further).parse(state)
    })
    .unwrap_err();
    assert!(!own.is_contested(), "{}", own.format());
    assert_eq!(own.start(), 2, "{}", own.format());
}

#[test]
fn a_production_none_of_whose_alternatives_began_is_told_by_its_name() {
    let (text, start, report) = told("end", |state| {
        production("a letter", take_keyword("a").or(take_keyword("b"))).parse(state)
    });
    assert_eq!((text.as_str(), start), ("end", 0), "{report}");
    assert!(
        report.contains("obtained: `end`\n│  expected: a letter"),
        "{report}"
    );

    // An alternative that began says what it wanted.
    let (text, start, report) = told("ab!", |state| production("a letter", owed).parse(state));
    assert_eq!((text.as_str(), start), ("!", 2), "{report}");
    assert!(report.contains("expected: `;`"), "{report}");
}

/// The pair `(ab)`, whose `b` a text may miss.
fn pair<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_exact("(")
        .and_drop(take_exact("a"))
        .and_drop(take_exact("b"))
        .and_drop(take_exact(")"))
        .parse(state)
}

/// [`pair`], its result remembered.
fn remembered<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    memoize(pair).parse(state)
}

#[test]
fn a_parse_that_stops_short_of_a_failure_it_dropped_fails_as_that_one() {
    for (text, start, report) in [
        // An optional left out, a repetition's end, a list's item and its trailing comma, and a list that recovers.
        told("(ac);", |state| {
            pair.or(pure(())).and_drop(take_exact(";")).parse(state)
        }),
        told("(ab)(ac);", |state| {
            many0(pair).and_drop(take_exact(";")).parse(state)
        }),
        told("(ac);", |state| {
            sep_by0_trailing(pair, || take_exact(","))
                .and_drop(take_exact(";"))
                .parse(state)
        }),
        told("(ab),(ac);", |state| {
            sep_by0_trailing(pair, || take_exact(","))
                .and_drop(take_exact(";"))
                .parse(state)
        }),
        told("(ab)(ac);", |state| {
            recover(pair, |_| std::iter::empty())
                .and_drop(take_exact(";"))
                .parse(state)
        }),
        // Remembered, and answered again from there.
        told("(ac);", |state| {
            remembered
                .or(pure(()))
                .and_drop(remembered.or(pure(())))
                .and_drop(take_exact(";"))
                .parse(state)
        }),
    ] {
        assert_eq!(text, "c", "{start}: {report}");
        assert!(report.contains("expected: `b`"), "{report}");
    }
}

#[test]
fn a_parse_that_reads_past_a_failure_it_dropped_lets_it_go() {
    let (text, start, report) = told("(ac)!", |state| {
        pair.or(take_exact("(ac)"))
            .and_drop(take_exact(";"))
            .parse(state)
    });

    assert_eq!((text.as_str(), start), ("!", 4), "{report}");
    assert!(report.contains("expected: `;`"), "{report}");
}

/// A commitment is the grammar's word for which failure is told, and a refusal of text read past has read more of it than the dropped failure did.
#[test]
fn a_committed_failure_and_a_refusal_of_what_was_read_past_are_told_over_a_dropped_one() {
    let (text, start, report) = told("(ac)", |state| {
        pair.or(commit(take_exact("[")))
            .or(take_exact("(ac)"))
            .parse(state)
    });
    assert_eq!((text.as_str(), start), ("(", 0), "{report}");
    assert!(report.contains("expected: `[`"), "{report}");

    let (text, start, report) = told("x(ac)", |state| {
        placed(take_exact("x"))
            .and_drop(pair.or(pure(())))
            .flat_map(|(read, ())| fail_at::<(), _>(&read, "`x` is refused"))
            .parse(state)
    });
    assert_eq!((text.as_str(), start), ("x", 0), "{report}");
    assert!(report.contains("`x` is refused"), "{report}");
}

/// What a caller dropped before a remembered parser is its own: another caller at the same place, which dropped nothing, is told what the parser says.
#[test]
fn a_remembered_result_holds_nothing_its_caller_dropped() {
    fn bracket<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
        take_exact("[").parse(state)
    }

    let (text, start, report) = told("(ac)", |state| {
        pair.or(pure(()))
            .and_drop(memoize(bracket))
            .or(commit(memoize(bracket)))
            .parse(state)
    });

    assert_eq!((text.as_str(), start), ("(", 0), "{report}");
    assert!(report.contains("expected: `[`"), "{report}");
}
