//! Where a literal splits against a concatenation whose operands' lengths are known, or all but the last's.

use {curios_num::Natural, std::ops::Range};

/// Where a literal splits against a concatenation: the range of the literal each operand takes, in order, as far as the split was placed, and how far that was.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Split {
    pub ranges: Vec<Range<usize>>,
    pub cut: Cut,
}

/// How far a [`Split`] was placed.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Cut {
    /// Every operand took a range, and together they cover the literal.
    Whole,
    /// The lengths fix a total the literal does not have, or the known ones alone run past it, which no solution for the operands can repair.
    Clash,
    /// An operand of unknown length stands where the split is not fixed.
    Undetermined,
}

/// A literal of `total` elements cut against operands of the given `lengths`, consumed left to right: an operand of unknown length is admitted last, where it takes the remainder, and anywhere else leaves the split undetermined, unless the known lengths together run past the literal, wherever they stand. Lengths that run past the literal, or fall short of it with nothing left to take the rest, clash, a length no machine word counts among them, since the literal's is one.
///
/// The ranges placed before the split stopped are handed back whatever it concluded, so a caller relating each operand to its range as the split reaches it relates exactly those.
pub fn split(lengths: &[Option<Natural>], total: usize) -> Split {
    let mut ranges = Vec::with_capacity(lengths.len());
    let mut offset = 0usize;
    let cut = 'cut: {
        for (index, length) in lengths.iter().enumerate() {
            match length {
                Some(length) => match usize::try_from(length)
                    .ok()
                    .and_then(|length| offset.checked_add(length))
                    .filter(|end| *end <= total)
                {
                    Some(end) => {
                        ranges.push(offset..end);
                        offset = end;
                    }
                    None => break 'cut Cut::Clash,
                },
                None if index + 1 == lengths.len() => {
                    ranges.push(offset..total);
                    break 'cut Cut::Whole;
                }
                None => {
                    let mut known = Natural::zero();
                    for length in lengths.iter().flatten() {
                        known += length;
                    }

                    break 'cut match known > Natural::from(total) {
                        true => Cut::Clash,
                        false => Cut::Undetermined,
                    };
                }
            }
        }
        match offset == total {
            true => Cut::Whole,
            false => Cut::Clash,
        }
    };
    Split { ranges, cut }
}

#[cfg(test)]
mod tests;
