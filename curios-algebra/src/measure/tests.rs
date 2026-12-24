//! Measures over known lengths: a located window, a concatenation's normal form, and a literal's split.

use {crate::*, curios_num::Natural};

fn naturals(lengths: &[usize]) -> Vec<Natural> {
    lengths.iter().copied().map(Natural::from).collect()
}

fn window(lengths: &[usize], start: usize, count: usize) -> Result<Vec<Span>, Natural> {
    locate(&naturals(lengths), &start.into(), &count.into())
}

fn part(operand: usize, start: usize, end: usize) -> Span {
    Span::Part {
        operand,
        range: start.into()..end.into(),
    }
}

#[test]
fn a_located_window_takes_covered_operands_whole_and_narrows_its_edges() {
    assert_eq!(
        window(&[2, 3, 4], 1, 6),
        Ok(vec![part(0, 1, 2), Span::Whole(1), part(2, 0, 2)])
    );
    assert_eq!(window(&[2, 0, 3], 2, 3), Ok(vec![Span::Whole(2)]));
}

#[test]
fn a_window_past_the_end_reports_the_total() {
    assert_eq!(window(&[2, 3], 4, 2), Err(5usize.into()));
    assert_eq!(window(&[2, 3], usize::MAX, 2), Err(5usize.into()));
}

// Two operands whose lengths only together pass a machine word: the window over their seam, and the one that covers both.
#[test]
fn a_window_is_located_past_a_machine_word() {
    let lengths = [usize::MAX, usize::MAX];

    assert_eq!(
        window(&lengths, usize::MAX - 1, 2),
        Ok(vec![part(0, usize::MAX - 1, usize::MAX), part(1, 0, 1)])
    );
    let total = Natural::from(usize::MAX) + Natural::from(usize::MAX);
    assert_eq!(
        locate(&naturals(&lengths), &Natural::zero(), &total),
        Ok(vec![Span::Whole(0), Span::Whole(1)])
    );
}

#[test]
fn a_generator_is_held_by_the_operand_its_index_falls_in() {
    let held = |index: usize| holding(&naturals(&[2, 0, 3]), &index.into());

    assert_eq!(held(1), Ok((0, 1usize.into())));
    assert_eq!(held(2), Ok((2, 0usize.into())));
    assert_eq!(held(5), Err(5usize.into()));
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
    let split = |lengths: &[Option<usize>], total| {
        let lengths = lengths
            .iter()
            .map(|length| length.map(Natural::from))
            .collect::<Vec<_>>();
        split(&lengths, total)
    };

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

// A length past a machine word is longer than any literal, so it clashes wherever the split reaches it.
#[test]
fn a_length_past_a_machine_word_clashes() {
    let long = Natural::from(65u128 << 60);

    assert_eq!(
        split(&[Some(Natural::one()), Some(long), None], 5),
        Split {
            ranges: vec![0..1; 1],
            cut: Cut::Clash
        }
    );
}
