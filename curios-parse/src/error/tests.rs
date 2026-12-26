//! Where a failure stands: the text its report underlines, and which of two failures a choice tells.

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
