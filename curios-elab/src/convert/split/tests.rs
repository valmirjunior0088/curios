//! A literal cut against operands of known lengths.

use {super::*, curios_num::Natural};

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
    assert_eq!(
        split(&[Some(1), None, Some(5)], 5),
        Split {
            ranges: vec![0..1; 1],
            cut: Cut::Clash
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
