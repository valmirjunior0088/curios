//! How far a literal runs whatever its value, held to the readers that take one whose value they accept.

use {
    crate::{
        format::test_support::*,
        parse::{parse_block_str, parse_line_str, parse_quoted_char},
        *,
    },
    curios_common::Source,
    curios_parse::{Parser, placed, run_parser},
};

#[test]
fn a_literal_of_the_tree_runs_as_far_as_its_reader_takes_it() {
    let mut literals = 0;
    for (path, text) in sources_of_the_tree() {
        let mut at = 0;
        while let Some(char) = text[at..].chars().next() {
            let rest = &text[at..];
            let Some(extent) = literal_extent(rest) else {
                at += comment_extent(rest).unwrap_or(char.len_utf8());
                continue;
            };
            let taken = run_parser(&Source::inline(rest), |state| {
                placed(
                    parse_block_str
                        .map(|_| ())
                        .or(parse_line_str.map(|_| ()))
                        .or(parse_quoted_char.map(|_| ())),
                )
                .map(|(span, ())| span.end)
                .parse(state)
            })
            .map(|ran| ran.value);

            assert_eq!(taken.ok(), Some(extent), "{} at {at}", path.display());
            literals += 1;
            at += extent;
        }
    }

    assert!(literals > 1000, "found only {literals} literals");
}
