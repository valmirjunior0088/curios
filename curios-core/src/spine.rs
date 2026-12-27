//! The peels inversion (`invert`) and conversion (`convert`) read two intrinsics by: what two values written with constructors conclude of their equation, by those constructors and by no law. A literal is one or another, two naturals share the successors both have, and two sequences the generators they open with.
//!
//! **The two read one statement.** What a peel concludes holds both ways, so inversion solves by what conversion decides by, and where conversion may compare what inversion may not solve from, two concatenations operand by operand, [`paired_fronts`] says so and [`peel_sequence`] keeps it back.

use {
    super::{Build, Cost, Fronts, Intrinsic, Nat, Sequence, Term, fronts},
    curios_num::Natural,
};

/// What a comparison concludes where inversion may read it: every residual is equivalent to the equation it came from, so reading one as an equation to deduce is sound.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Deduction<R> {
    /// The two are one.
    Equal,
    /// The two are apart, whatever a variable of either stands for.
    Impossible,
    /// The residual holds exactly when the equation does.
    Equivalent(R),
    /// Nothing concluded, and nothing refused: the caller keeps its own fallback.
    Undecided,
}

impl<R> Deduction<R> {
    /// The same verdict over a residual `rebuild` makes of this one's.
    pub fn map<S>(self, rebuild: impl FnOnce(R) -> S) -> Deduction<S> {
        match self {
            Deduction::Equal => Deduction::Equal,
            Deduction::Impossible => Deduction::Impossible,
            Deduction::Equivalent(residual) => Deduction::Equivalent(rebuild(residual)),
            Deduction::Undecided => Deduction::Undecided,
        }
    }
}

/// What a peel concludes, over the pair of residuals it hands back: a residual holds exactly when the pair does. `Undecided` is a pair the peel reads and makes no progress on.
pub type Verdict = Deduction<(Term, Term)>;

/// What two reduced intrinsics conclude by constructors alone: two literals are one or two, and two naturals share the successors both have (`peel_successors`). `None` for any other pair, two operations among them, whose equation no constructor decides: that `m + k` is `n + k` where `m` is `n` and nowhere else is a law, which its author proves.
pub fn peel_intrinsic(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    match (left, right) {
        // Finite scalars are the degenerate (zero-generator) spines: no tail.
        (Intrinsic::Bool(actual), Intrinsic::Bool(target)) => Some(decide(actual == target)),
        (Intrinsic::Int(actual), Intrinsic::Int(target)) => Some(decide(actual == target)),
        (Intrinsic::Byte(actual), Intrinsic::Byte(target)) => Some(decide(actual == target)),
        (Intrinsic::Nat(actual), Intrinsic::Nat(target)) => Some(peel_successors(actual, target)),
        _ => None,
    }
}

/// Two naturals read by their successors: the ones both have come off both, two numbers with none left are one or two, and a successor is no nought. `Undecided` where nothing is shared and neither side is nought.
///
/// Two literals are decided here as two runs of successors over nought. A shared successor taken off is what ends the caller's recursion over the residual.
fn peel_successors(left: &Nat, right: &Nat) -> Verdict {
    let [(left_floor, left), (right_floor, right)] =
        [left, right].map(|side| Nat::decompose(&Term::intrinsic(Intrinsic::Nat(side.clone()))));
    let shared = (&left_floor).min(&right_floor).clone();
    let (left_floor, right_floor) = (left_floor - shared.clone(), right_floor - shared.clone());
    let nought = |floor: &Natural, inner: &Term| floor.is_zero() && Nat::is_zero(inner);

    match (Nat::is_zero(&left), Nat::is_zero(&right)) {
        (true, true) => decide(left_floor == right_floor),
        _ if nought(&left_floor, &left) && !right_floor.is_zero()
            || nought(&right_floor, &right) && !left_floor.is_zero() =>
        {
            Deduction::Impossible
        }
        _ if shared.is_zero() => Deduction::Undecided,
        _ => Deduction::Equivalent((
            Nat::rebuild(left_floor, left),
            Nat::rebuild(right_floor, right),
        )),
    }
}

fn decide(equal: bool) -> Verdict {
    match equal {
        true => Deduction::Equal,
        false => Deduction::Impossible,
    }
}

/// What two values of one sequence carrier are one exactly where, once read together.
pub enum Peeled {
    /// What follows the generators they share.
    Rest(Term, Term),
    /// A generator of each, and what follows each.
    Heads {
        heads: (Term, Term),
        tails: (Term, Term),
    },
}

/// `Bytes` and `List` are the free monoids on their bytes and elements, and a generator is a constructor: two values are read together from their fronts (`fronts`), every generator they share as written comes off both, and what follows rides back on `Equivalent`, so the inverter can solve a flex binder forced to equal a leftover suffix. Where the first two are different terms, which may still convert, the pair is the two of them and what follows each. A byte facing a different one, or a generator facing the end, is `Impossible`, and two ends are `Equal`. `Undecided` where an operand no generator is read off stands first, of which nothing is known — that it is no longer than the value it stands in is a law, and no law is read here. `None` means the pair is not two values of one carrier, so the caller keeps its own handling.
///
/// **Inversion's, at [`Deduction`]'s strength.** Two concatenations compared by their operands are one value where those are and may be one where they are not, so the pairing is no residual this can carry: it is [`paired_fronts`]' to hand back, to conversion alone.
pub fn peel_sequence<E>(
    left: &Intrinsic,
    right: &Intrinsic,
    spend: &mut impl FnMut(Cost) -> Result<(), E>,
) -> Result<Option<Deduction<Peeled>>, E> {
    let read = paired_fronts(left, right, spend)?;

    Ok(read.map(|(_, read)| match read {
        Fronts::Equal => Deduction::Equal,
        Fronts::Apart => Deduction::Impossible,
        Fronts::Rest(left, right) => Deduction::Equivalent(Peeled::Rest(left, right)),
        Fronts::Heads { heads, tails } => Deduction::Equivalent(Peeled::Heads { heads, tails }),
        Fronts::Operands { .. } | Fronts::Undecided => Deduction::Undecided,
    }))
}

/// Two intrinsics read together from their fronts (`fronts`) beside the sequence they are values of, or `None` where they are not two values of one carrier.
///
/// **Conversion's alone**: what it hands back may be a pairing that is merely sufficient ([`Fronts::Operands`]), which conversion may establish an equation by and nothing may be solved from. Inversion reads [`peel_sequence`].
pub fn paired_fronts<E>(
    left: &Intrinsic,
    right: &Intrinsic,
    spend: &mut impl FnMut(Cost) -> Result<(), E>,
) -> Result<Option<(Sequence, Fronts)>, E> {
    let Some((sequence, left, right)) = paired_sequences(left, right) else {
        return Ok(None);
    };
    let read = fronts(&sequence, &left, &right, true, spend)?;

    Ok(Some((sequence, read)))
}

/// Two intrinsics as the values of one sequence carrier they are, or `None`.
fn paired_sequences(left: &Intrinsic, right: &Intrinsic) -> Option<(Sequence, Term, Term)> {
    let sequence = Sequence::of(left)?;
    let other = Sequence::of(right)?;

    (sequence.carrier() == other.carrier()).then(|| {
        (
            sequence,
            Term::intrinsic(left.clone()),
            Term::intrinsic(right.clone()),
        )
    })
}

impl Fronts {
    /// The parts conversion compares two values by where the reading takes nothing off them, each pair beside the type it is compared at.
    pub fn parts(self, sequence: &Sequence) -> Option<[(Term, Term, Term); 2]> {
        match self {
            Fronts::Heads { heads, tails } => Some([
                (sequence.generator(), heads.0, heads.1),
                (sequence.type_(), tails.0, tails.1),
            ]),
            Fronts::Operands { firsts, rests } => Some([
                (sequence.type_(), firsts.0, firsts.1),
                (sequence.type_(), rests.0, rests.1),
            ]),
            Fronts::Equal | Fronts::Apart | Fronts::Rest(..) | Fronts::Undecided => None,
        }
    }
}

/// What a `List` or `Bytes` value certainly holds, read off its front ([`sequence_contents`]).
pub struct SequenceContents {
    /// The generators it opens with that are terms: a literal's elements, a symbolic byte. A literal byte is a value, no term.
    pub elements: Vec<Term>,
    /// What follows the generators it opens with, where anything does: one stretch whose contents and length are unknown.
    pub chunks: Vec<Term>,
    /// Whether it opens with any generator at all, a literal byte among them, which makes it longer than what follows them.
    pub spelled: bool,
}

/// A `List` or `Bytes` value read for what it certainly holds. `None` where `intrinsic` is no such value.
///
/// The piece the inverter's cycle rule reads: a value that opens with a generator before `x` is longer than `x`, as a constructor's application is larger than its payload, so `x ~ [1, ..x]` has no solution, and an element is a part of the value as a constructor's payload is. What follows the generators is one chunk, whatever it is spelled as: that a concatenation is no shorter than an operand of it is a law, and no cycle is read off one.
pub fn sequence_contents(intrinsic: &Intrinsic) -> Option<SequenceContents> {
    let sequence = Sequence::of(intrinsic)?;
    let (elements, spelled, rest) = sequence.spelled(&Term::intrinsic(intrinsic.clone()));

    Some(SequenceContents {
        elements,
        chunks: rest.into_iter().collect(),
        spelled,
    })
}

#[cfg(test)]
mod monoid_tests;
#[cfg(test)]
mod nat_tests;
#[cfg(test)]
pub mod test_support;
