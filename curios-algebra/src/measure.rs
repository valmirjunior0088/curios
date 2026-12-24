//! Measures: where a window lies among a concatenation's operands, what a concatenation normalizes to, and where a literal splits against one.
//!
//! Over lengths known as numbers, [`locate`] places a window exactly, [`holding`] a single generator, and [`split`] cuts a literal against a spine. [`join`] says which operands of a concatenation its definition on the first operand reads away.

use {curios_num::Natural, std::ops::Range};

/// One operand a located window spans: whole, or the half-open range of it the window covers.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Span {
    Whole(usize),
    Part {
        operand: usize,
        range: Range<Natural>,
    },
}

/// The operands a `count`-long window at `start` spans, over operands of the given `lengths`, each narrowed to its overlap — the pieces whose concatenation *is* the window. `Err` carries the total where the window runs past the end.
///
/// An operand the window covers whole is a [`Span::Whole`], which a caller hands back untouched so it shares its payload; only the two at the edges are narrowed. A window is a start and a count, so a reversed range is not a shape this can be handed. A length is a [`Natural`]: a concatenation that names one operand twice at every level outgrows a machine word in sixty of them.
pub fn locate(lengths: &[Natural], start: &Natural, count: &Natural) -> Result<Vec<Span>, Natural> {
    let end = start + count;
    let mut spans = Vec::new();
    let mut from = Natural::zero();
    for (operand, length) in lengths.iter().enumerate() {
        let to = &from + length;
        // Half-open overlap: an operand wholly before or after the window contributes nothing, and an empty overlap is no piece.
        let (lo, hi) = (start.max(&from), (&end).min(&to));
        if lo < hi {
            spans.push(match *lo == from && *hi == to {
                true => Span::Whole(operand),
                false => Span::Part {
                    operand,
                    range: lo - &from..hi - &from,
                },
            });
        }
        from = to;
    }

    match end <= from {
        true => Ok(spans),
        false => Err(from),
    }
}

/// The operand holding the generator at `index`, over operands of the given `lengths`, and which of its own that is. `Err` carries the total where the index is past the end.
pub fn holding(lengths: &[Natural], index: &Natural) -> Result<(usize, Natural), Natural> {
    let mut from = Natural::zero();
    for (operand, length) in lengths.iter().enumerate() {
        let to = &from + length;
        if *index < to {
            return Ok((operand, index - &from));
        }
        from = to;
    }

    Err(from)
}

/// What one operand of a concatenation is to its normal form.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Joining {
    /// The empty value.
    Empty,
    /// A literal run the caller may fuse.
    Fusible,
    /// A value read whole that does not fuse: a run past the caller's cap, a value of one generator, a concatenation of such.
    Whole,
    /// Anything else, which no generator is read off.
    Standing,
}

/// A concatenation's normal form by its definition on the first operand.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Concatenated {
    /// Every surviving operand fuses into one literal, in order; none survives when all were empty.
    Fused(Vec<usize>),
    /// One operand survives, and a concatenation of one is that one.
    Lone(usize),
    /// The surviving operands stand, in order.
    Kept(Vec<usize>),
}

/// What a concatenation of operands like `operands` normalizes to, read as `x1 ++ (x2 ++ …)`: an empty operand dropped where the definition reads it away, every survivor fused where all are literal, and a lone survivor collapsed to itself. Fusion is all or nothing — the first operand that stands stops it — which is what keeps a literal from being copied into a concatenation that stays standing anyway.
///
/// **An empty operand is read away before another, and after one read whole.** `[] ++ b` is `b`, the definition's first equation, so an empty operand before another is no operand; and `a ++ []` is `a` where `a` is read to its end, each generator of it a step of the second. After a standing operand it stays: that `a ++ []` is `a` for every `a` is a law, proved by induction and no step of the definition.
pub fn join(operands: &[Joining]) -> Concatenated {
    let mut kept = Vec::with_capacity(operands.len());
    for (index, joining) in operands.iter().enumerate() {
        let read_away = *joining == Joining::Empty
            && (index + 1 < operands.len()
                || kept
                    .last()
                    .is_none_or(|&previous| operands[previous] != Joining::Standing));
        if !read_away {
            kept.push(index);
        }
    }

    match kept
        .iter()
        .all(|&index| operands[index] == Joining::Fusible)
    {
        true => Concatenated::Fused(kept),
        false if kept.len() == 1 => Concatenated::Lone(kept[0]),
        false => Concatenated::Kept(kept),
    }
}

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
    /// The lengths fix a total the literal does not have, which no solution for the operands can repair.
    Clash,
    /// An operand of unknown length stands where the split is not fixed.
    Undetermined,
}

/// A literal of `total` elements cut against operands of the given `lengths`, consumed left to right: an operand of unknown length is admitted last, where it takes the remainder, and anywhere else leaves the split undetermined. Lengths that run past the literal, or fall short of it with nothing left to take the rest, clash, a length no machine word counts among them, since the literal's is one.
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
                None => break 'cut Cut::Undetermined,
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
