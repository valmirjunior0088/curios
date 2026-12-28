//! Where a slip is told: at the token that is wrong, wherever its reader's failure had been dropped on the way to the next reader's, whose own stands at text that is right.

use {
    crate::{format::test_support::*, parse::parse_number, *},
    curios_common::{Report, Source},
    curios_parse::{Parser, is_blank, placed, run_parser, standing},
    std::ops::Range,
};

/// A slip inside an item of a list, a statement or an operand is told at the slip, as one is that stands where no failure is dropped: the first is that control, a tuple's first field being read by no repetition.
#[test]
fn a_slip_is_told_where_it_stands() {
    for (source, before, at, wanted) in [
        ("def x: Nat = ([1; 2], 1);", "([1", ";", "`]`"),
        ("def x: Nat = (1, [1; 2]);", "[1", ";", "`]`"),
        ("def x: Nat = (1, {Nat; Nat});", "{Nat", ";", "`}`"),
        ("def x: Nat = (1, match 1 | a => 1);", "=> 1", ")", "`end`"),
        ("def x: Nat = f(1, (2 + ));", "+ ", ")", "a term"),
        ("def x: Nat = f(1, Nat/);", "Nat/", ")", "an identifier"),
        ("def x: Nat = 1 + );", "+ ", ")", "a term"),
        ("def x: Nat = 1 +;", "+", ";", "a term"),
        ("def x: Nat = (1, 2).;", ").", "", "a field index or label"),
        ("def f(n: _) -> Nat => 0;", "(n: ", "_", "a term"),
        (
            "def f(o: O) -> Nat => match o | some(n, ..) => n end;",
            "(n, ",
            "..",
            "`)`",
        ),
        (
            "struct S: Type { f: (Nat) -> , n: Nat }",
            "-> ",
            ",",
            "a term",
        ),
        ("def x: Nat = _;", "= ", "_", "a term"),
        ("def x: Nat = end;", "= ", "end", "a term"),
        ("def x: Nat = f(end, 1);", "f(", "end", "`)`"),
        ("def x: {end y} = 1;", "{", "end", "`}`"),
        (
            "def x: Nat = match 1 | a, ) => 1 end;",
            "a, ",
            ")",
            "a term",
        ),
        // A word that belongs in none of these places is told where it stands, by what may stand there.
        (
            "def x: List(Nat) = [1,\npub def y: Nat = 2;",
            "[1,\n",
            "pub",
            "`]`",
        ),
        (
            "def f(p: P) -> Nat => let (a, end) = p; a;",
            "(a, ",
            "end",
            "`)`",
        ),
        ("def x: P = (3, 4,\nend;", "4,\n", "end", "`)`"),
        ("def x: Nat = f(@end);", "(@", "end", "a term"),
        ("def x: Nat = P { use end };", "use ", "end", "a term"),
        ("struct S: Type { @end }", "@", "end", "a field"),
        (
            "def x: Nat = match 1 | end => 1 end;",
            "| ",
            "end",
            "a pattern",
        ),
    ] {
        let report = told(source).unwrap_or_else(|| panic!("{source} is refused"));
        let span = report.span().expect("a syntax error is located");

        assert!(
            source[..span.start].ends_with(before) && &source[span.start..span.end] == at,
            "{source}\n{}",
            report.render()
        );
        assert!(
            report.message().contains(&format!("expected: {wanted}"))
                || report
                    .message()
                    .contains(&format!("expected: the keyword {wanted}")),
            "{source}\n{}",
            report.render()
        );
    }
}

/// How many tokens of the tree one is cut after: each cut is a parse of the item it stands in, and one after every token takes a minute.
const EVERY: usize = 40;

/// How far the numeral `text` opens with runs, its sign and its exponent included.
fn numeral_extent(text: &str) -> Option<usize> {
    if !text.starts_with(|char: char| char.is_ascii_digit() || matches!(char, '+' | '-')) {
        return None;
    }

    run_parser(&Source::inline(text), |state| {
        placed(parse_number::<Program>).parse(state)
    })
    .ok()
    .map(|ran| ran.value.0.end)
}

/// Where each token of `text` stands, its comments passed over: a literal whole, and otherwise what a report quotes as the token standing there.
fn tokens(text: &str) -> Vec<Range<usize>> {
    let mut tokens = Vec::new();
    let mut at = 0;
    while let Some(char) = text[at..].chars().next() {
        let rest = &text[at..];
        if let Some(extent) = comment_extent(rest) {
            at += extent;
        } else if is_blank(char) {
            at += char.len_utf8();
        } else {
            let extent = literal_extent(rest).or_else(|| numeral_extent(rest));
            let end = at + extent.unwrap_or_else(|| standing(rest).len());
            tokens.push(at..end);
            at = end;
        }
    }

    tokens
}

/// What reading `text` as a file reports, where it is refused.
fn told(text: &str) -> Option<Report> {
    parse_for_format(&Source::inline(text))
        .err()
        .map(|error| error.report())
}

/// A source of the tree cut after one of its tokens is right as far as it goes, since the source goes on from there, so what is told of it reaches its last token at least.
#[test]
fn a_source_cut_after_a_token_is_told_at_that_token_or_past_it() {
    let mut met = 0;
    let mut cuts = 0;
    for (path, text) in sources_of_the_tree() {
        let read = parse_for_format(&Source::inline(&text)).expect("a source that parses");
        for token in tokens(&text) {
            met += 1;
            if met % EVERY != 0 {
                continue;
            }

            // The item the cut stands in, or the final term, is all of the text that bears on it.
            let from = read
                .item_spans
                .iter()
                .map(|span| span.end)
                .take_while(|end| *end <= token.start)
                .last()
                .unwrap_or(0);
            let cut = &text[from..token.end];
            let Some(report) = told(cut) else {
                continue;
            };
            let span = report.span().expect("a syntax error is located");
            assert!(
                from + span.end >= token.start,
                "{} cut at {}: {}",
                path.display(),
                token.end,
                report.render()
            );
            cuts += 1;
        }
    }

    assert!(cuts > 1000, "only {cuts} cuts were refused");
}
