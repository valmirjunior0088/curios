//! Measures over known lengths: a located window, a concatenation's normal form, and a literal's split.

use crate::*;

#[test]
fn a_located_window_takes_covered_operands_whole_and_narrows_its_edges() {
    assert_eq!(
        locate(&[2, 3, 4], 1, 6),
        Some(Ok(vec![
            Span::Part {
                operand: 0,
                range: 1..2
            },
            Span::Whole(1),
            Span::Part {
                operand: 2,
                range: 0..2
            },
        ]))
    );
    assert_eq!(locate(&[2, 0, 3], 2, 3), Some(Ok(vec![Span::Whole(2)])));
}

#[test]
fn a_window_past_the_end_reports_the_total() {
    assert_eq!(locate(&[2, 3], 4, 2), Some(Err(5)));
    assert_eq!(locate(&[2, 3], usize::MAX, 2), Some(Err(5)));
    assert_eq!(locate(&[usize::MAX, 1], 0, 1), None);
}

#[test]
fn a_concatenation_reads_away_an_empty_operand_and_fuses_only_all_literal_survivors() {
    assert_eq!(
        join(&[Joining::Empty, Joining::Fusible, Joining::Fusible]),
        Concatenated::Fused(vec![1, 2])
    );
    assert_eq!(
        join(&[Joining::Empty, Joining::Empty]),
        Concatenated::Fused(vec![])
    );
    assert_eq!(
        join(&[Joining::Empty, Joining::Standing]),
        Concatenated::Lone(1)
    );
    assert_eq!(
        join(&[Joining::Fusible, Joining::Standing]),
        Concatenated::Kept(vec![0, 1])
    );
    assert_eq!(
        join(&[Joining::Standing, Joining::Empty, Joining::Fusible]),
        Concatenated::Kept(vec![0, 2]),
        "an empty operand before another is read away wherever it stands"
    );
}

// `a ++ []` is `a` by a step of the definition for each generator of `a`, so only where `a` is read to its end: after an operand that stands, the empty one stays, and that the two are one is a lemma.
#[test]
fn an_empty_operand_that_ends_a_concatenation_is_read_away_only_after_one_read_whole() {
    assert_eq!(
        join(&[Joining::Standing, Joining::Empty]),
        Concatenated::Kept(vec![0, 1])
    );
    assert_eq!(
        join(&[Joining::Empty, Joining::Standing, Joining::Empty]),
        Concatenated::Kept(vec![1, 2])
    );
    assert_eq!(
        join(&[Joining::Whole, Joining::Empty]),
        Concatenated::Lone(0)
    );
    assert_eq!(
        join(&[Joining::Standing, Joining::Whole, Joining::Empty]),
        Concatenated::Kept(vec![0, 1])
    );
}

#[test]
fn a_literal_splits_at_known_lengths_and_a_trailing_unknown_takes_the_rest() {
    assert_eq!(
        split(&[Some(2), None], 5),
        Split {
            ranges: vec![0..2, 2..5],
            cut: Cut::Whole
        }
    );
    assert_eq!(
        split(&[Some(2), Some(1), Some(4)], 5),
        Split {
            ranges: vec![0..2, 2..3],
            cut: Cut::Clash
        }
    );
    assert_eq!(
        split(&[Some(2), Some(2)], 5),
        Split {
            ranges: vec![0..2, 2..4],
            cut: Cut::Clash
        }
    );
    assert_eq!(
        split(&[Some(1), Some(1), None, Some(1)], 5),
        Split {
            ranges: vec![0..1, 1..2],
            cut: Cut::Undetermined
        }
    );
}
