//! The peels shared by inversion (`invert`) and conversion (`convert`). An intrinsic whose values are a literal run of generators over a symbolic tail — a `Nat` count or sum, a `Bytes` byte run, a `List` element run — reduces two values by stripping what they carry in common; the residual tails go back to the caller's own recursion. `Bool`/`Int` are the degenerate, zero-generator spines. The point of the seam: a new instance is one `peel_intrinsic` arm and nothing else — the drivers, the verdict vocabulary (`curios-algebra`'s `Deduction`), and the termination argument are shared. `Bytes` and `List` are read as their constructors alone ([`peel_sequence`]): no law of the free monoid is a peel's.
//!
//! `Nat` is the one whose gate is a *shape* rather than a carrier, because it is the one commutative member: its values are also spelled as `NatAdd` spines, which no `Intrinsic::Nat` arm can match. See [`peel_nat_pair`].

use {
    super::{
        Atoms, Build, Declaration, Extremum, Fronts, Intrinsic, Layer, Nat, Operands, Sequence,
        Subterm, Term, fronts, int_cancellation, int_monomial, int_negate, int_preimage,
        int_rebuild_cancelled, same_atom,
    },
    curios_algebra::{Carrier, Conclusion, Deduction, Operation, pair_factors, same_leaves},
};

/// What a peel concludes, over the pair of residuals it hands back. Every peel here is at [`Deduction`]'s strength — a residual it hands back holds exactly when the pair does, a common prefix or summand peeled off or a side regrouped — except [`peel_monomial`]'s and [`peel_comparison`]'s, which are merely sufficient and are therefore [`Conclusion`]s only conversion reads. `Undecided` is a pair the peel reads and makes no progress on, which every reader treats as the refusing direction, so declining can only cost reductions; `None` beside it is a pair the peel does not read at all.
pub type Verdict = Deduction<(Term, Term)>;

/// Classify a reduced intrinsic pair: the entry inversion reads, and so only ever a `Verdict`. `None` means the pair is not a matched spine-intrinsic, so the caller keeps its own handling.
pub fn peel_intrinsic(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    match (left, right) {
        // Finite scalars are the degenerate (zero-generator) spines: no tail.
        (Intrinsic::Bool(actual), Intrinsic::Bool(target)) => Some(decide(actual == target)),
        (Intrinsic::Int(actual), Intrinsic::Int(target)) => Some(decide(actual == target)),
        _ => peel_spine(left, right),
    }
}

/// One of the peels at [`Deduction`]'s strength: what it concludes of a pair, or `None` for a pair that is not its shape.
type Peel = fn(&Intrinsic, &Intrinsic) -> Option<Verdict>;

/// The peels at [`Deduction`]'s strength: `Nat` the free commutative monoid on its summands, `Int` the group, `Bytes` and `List` read by their generators, a symmetric operation's two orders, and a widened natural's division against the natural's own. Each answers `None` for a pair that is not its shape, so the six are one set of alternatives.
const PEELS: [Peel; 6] = [
    peel_nat_pair,
    peel_int_pair,
    peel_sequence,
    peel_lattice,
    peel_symmetric,
    peel_widened_division,
];

/// What `PEELS` conclude of a pair, or `None` where the pair is no peel's shape: the one statement of the list, which inversion reads through [`peel_intrinsic`] and conversion between its own sufficient pairings.
///
/// **A peel's place in the list decides no verdict.** Every peel is asked of every pair, in every build, and the pair is answered as the strongest concludes (`strongest`), so a pair one peel decides is never left undecided, or handed on as a residual, by where another stands.
pub fn peel_spine(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    strongest(&PEELS, left, right)
}

/// The strongest of what `peels` conclude of a pair: a decision before a residual, a residual before a pair left undecided, and the earlier of two alike. `None` where none answers.
///
/// Every peel is exact, so two that answer one pair cannot honestly part: one concluding the pair equal where another concludes it impossible is a peel that is wrong, and the pair is refused with a panic in every build, where an answer either way would be a verdict resting on which was asked first.
fn strongest(peels: &[Peel], left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    let strength = |verdict: &Verdict| match verdict {
        Deduction::Equal | Deduction::Impossible => 2,
        Deduction::Equivalent(_) => 1,
        Deduction::Undecided => 0,
    };

    peels
        .iter()
        .filter_map(|peel| peel(left, right))
        .reduce(|strongest, answer| {
            assert!(
                !matches!(
                    (&strongest, &answer),
                    (Deduction::Equal, Deduction::Impossible)
                        | (Deduction::Impossible, Deduction::Equal)
                ),
                "two peels part over one pair: one concludes it equal and one impossible",
            );

            match strength(&answer) > strength(&strongest) {
                true => answer,
                false => strongest,
            }
        })
}

/// The `Int` peel: ℤ under `+` is a group, so two reduced sums are one value exactly when their difference is zero, and `curios-algebra`'s cancellation moves that difference to the two sides by sign. Two constant residuals decide `Equal` or `Impossible`; a pair the cancellation changed carries on as `Equivalent` over its residuals, so `i + a ~ i + b` becomes `a ~ b` for the caller; and a pair it left untouched is `Undecided`, the stability [`peel_nat_pair`] rests on for the same reason. `None` when neither side is a literal, a sum spine or a product, so the caller keeps its own handling.
pub fn peel_int_pair(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    // Gated before lifting, as [`peel_nat_pair`] is, so a pair that is not an `Int` costs a shape test rather than two allocations.
    (int_shaped_intrinsic(left) || int_shaped_intrinsic(right)).then(|| {
        let this = Term::intrinsic(left.clone());
        let that = Term::intrinsic(right.clone());

        int_cancellation(&this, &that)
            .deduction()
            .map(|cancelled| int_rebuild_cancelled(cancelled, &this, &that))
    })
}

/// `min` and `max` over `Nat` and `Int` are each idempotent, commutative and associative, so two trees of one operation are one value where they hold one set of leaves, each leaf read with the literal offsets of the nodes above it ([`Extremum::leaves`]). `Undecided` otherwise, never `Impossible`, and `None` for any other pair.
///
/// Decided here rather than by a canonical spelling in the fold: the fold has already dropped each leaf another answers for, so what is left to compare is the two sets.
pub fn peel_lattice(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    let (this, ..) = Extremum::of(left)?;
    let (that, ..) = Extremum::of(right)?;
    if this != that {
        return None;
    }

    let mut atoms = Atoms::default();
    let mut read = |tree: &Intrinsic| {
        this.leaves(&Term::intrinsic(tree.clone()))
            .iter()
            .map(|leaf| atoms.handle(leaf))
            .collect::<Vec<_>>()
    };
    let (left_atoms, right_atoms) = (read(left), read(right));
    Some(match same_leaves(&left_atoms, &right_atoms) {
        true => Deduction::Equal,
        false => Deduction::Undecided,
    })
}

/// Two `min` trees, or two `max` trees, that hold the same leaves but one on each side: the two left over are what is left to compare. The congruence of a lattice operation, as [`peel_commutative`]'s residual is of two operands, read over a tree's leaves so it holds whichever way the two trees are nested, which is what solves a metavariable standing for a leaf under an association.
///
/// **Conversion's alone**, as that pairing is: the trees are one value where the two leaves are, and may be where they are not — `min(a, b)` against `min(a, d)` wherever `a` is at most both — so the residual is sufficient and inversion may not deduce it. `None` for any other pair, and where more than one leaf is left on a side.
pub fn peel_lattice_leaf(left: &Intrinsic, right: &Intrinsic) -> Option<Conclusion<(Term, Term)>> {
    let (this, ..) = Extremum::of(left)?;
    let (that, ..) = Extremum::of(right)?;
    if this != that {
        return None;
    }

    let mut ours = this.leaves(&Term::intrinsic(left.clone()));
    let mut theirs = this.leaves(&Term::intrinsic(right.clone()));
    ours.retain(|leaf| {
        match theirs
            .iter()
            .position(|other| same_atom(this.carrier, other, leaf))
        {
            Some(shared) => {
                theirs.remove(shared);
                false
            }
            None => true,
        }
    });
    match (ours.as_slice(), theirs.as_slice()) {
        ([ours], [theirs]) => Some(Conclusion::Sufficient((ours.clone(), theirs.clone()))),
        _ => None,
    }
}

/// A symmetric operation — an equality or an inequality at any carrier the algebra declares one of but `Bool`, the bitwise `and`, `or` and `xor` on ℕ and on ℤ, and a binary64 sum, product, `min` and `max`, a sum or a product in one rounding direction — denotes one value with its operands in either order, so two of one operation are `Equal` when their operand pairs are one pair swapped, and `Undecided` otherwise, never `Impossible`. `None` for any other pair.
///
/// Decided here rather than by spelling the operands in one order at the fold, because a comparison is what a guard refines on, and a refinement is recorded under the guard's *written* spelling: both checkers canonicalize a probe's operands and never its node, so a fold that swapped them would take `rem == 1` past its own refinement inside `Str/utf8/step`. The peel changes no spelling, so every key stays where it was written.
pub fn peel_symmetric(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    let commuting = |intrinsic: &Intrinsic| match intrinsic.algebra() {
        Declaration::Operation {
            carrier,
            operation,
            operands: Operands::Two([a, b]),
        } if operation.commutes(carrier) => Some(((carrier, operation), a.clone(), b.clone())),
        _ => None,
    };
    match (commuting(left), commuting(right)) {
        (Some((this, a, b)), Some((that, c, d))) if this == that => {
            // In either order: two operands that are one atom and no one term stand in place too, where two terms spelled alike never reach a peel.
            let same = |one: &Term, other: &Term| same_atom(this.0, one, other);
            Some(
                match (same(&a, &d) && same(&b, &c)) || (same(&a, &c) && same(&b, &d)) {
                    true => Deduction::Equal,
                    false => Deduction::Undecided,
                },
            )
        }
        _ => None,
    }
}

/// Two applications of one operation the law table declares commutative, with one operand of each paired by identity in either order: the two operands left over are a [`Conclusion::Sufficient`] residual. `None` for anything else — both operands paired is an equality a reader before this one decides, and neither paired is no pairing at all — so nothing is ever concluded from the order a term holds its operands in.
///
/// **This is the congruence of a commutative operation.** A positional congruence compares the first operand with the first and the second with the second, and the order a term holds two operands in is how they were written or, where a fold or a view sorts them, a structural hash: so a positional verdict moves with the spelling or with the order binders were declared in, and where an operand is an unsolved metavariable it also picks which of two solutions is committed. Pairing by identity reads neither.
///
/// **Conversion's alone**, as the monomial pairing is: `a ⋆ b` against `a ⋆ d` holds where `b` and `d` are one and may hold where they are not — `and(a, b)` against `and(a, d)` at `a = 0` — so the residual is sufficient and inversion may not deduce it. It is not in [`peel_intrinsic`].
pub fn peel_commutative(left: &Intrinsic, right: &Intrinsic) -> Option<Conclusion<(Term, Term)>> {
    let (this, a, b) = left.commutative()?;
    let (that, c, d) = right.commutative()?;
    if this != that {
        return None;
    }
    let same = |one: &Term, other: &Term| same_atom(this.0, one, other);
    let (left, right) = if same(a, c) {
        (b, d)
    } else if same(a, d) {
        (b, c)
    } else if same(b, c) {
        (a, d)
    } else if same(b, d) {
        (a, c)
    } else {
        return None;
    };
    Some(Conclusion::Sufficient((left.clone(), right.clone())))
}

/// Two monomials of one carrier — two `Nat` products or two `Int` products — with their factors paired by identity before anything reads them in order: one coefficient and one multiset of factors is `Equal`, and one factor left on each side is `Sufficient` over that pair. `None` for anything else, so the caller's shape congruence decides.
///
/// **A monomial's factor order is a rank, and a rank is not a value.** The product fold sorts factors by their rank, which is canonical only while every factor is what it will stay: an unsolved metavariable ranks as itself and not as the term it is solved to, and so does a factor convertible to another without being identical. The shape congruence compared factors in that order, so `c · ?d · k` against `d · c · k` paired `c` with `d` and refused, where cancellation leaves `?d` against `d` and solves it — and whether the positions happened to line up could turn on a comment line elsewhere in the file. Summands have had exactly this pairing, by cancellation, all along; this is the product's.
///
/// **Conversion's alone, never inversion's.** The residual is a sufficient condition — equal residuals make equal monomials — and `x · f = x · g` does not give `f = g` at `x = 0`, so this is a [`Conclusion`], which inversion's entry cannot hand on: it is not in [`peel_intrinsic`], and both converters ask for it by name.
pub fn peel_monomial(left: &Intrinsic, right: &Intrinsic) -> Option<Conclusion<(Term, Term)>> {
    match (left, right) {
        (Intrinsic::NatMul(..), Intrinsic::NatMul(..)) => {
            let (left_coefficient, left_factors) = Nat::monomial(&Term::intrinsic(left.clone()));
            let (right_coefficient, right_factors) = Nat::monomial(&Term::intrinsic(right.clone()));
            paired(
                (&left_coefficient, &left_factors),
                (&right_coefficient, &right_factors),
            )
        }
        (Intrinsic::IntMul(..), Intrinsic::IntMul(..)) => {
            let (left_coefficient, left_factors) = int_monomial(&Term::intrinsic(left.clone()));
            let (right_coefficient, right_factors) = int_monomial(&Term::intrinsic(right.clone()));
            paired(
                (&left_coefficient, &left_factors),
                (&right_coefficient, &right_factors),
            )
        }
        _ => None,
    }
}

/// Two `Nat` or `Int` equalities with their sides paired by identity rather than by position: one pair of sides is `Equal`, and one side left on each is `Conclusion::Sufficient` over those two. `None` for anything else, so the caller's shape congruence decides.
///
/// **A comparison's side order is a rank**, as a monomial's factor order is ([`peel_monomial`]). The linear views respell two comparisons alike before any peel reads them, each side of the difference where its atoms' ranks put it, and an unsolved metavariable takes its rank from itself and not from the term it will be solved to. The shape congruence then compared sides in that order, so `?w != y` against `x != y` paired `?w` with `x` or with `y` according to where `?w` sorted, which is no property of what `?w` stands for. Pairing by identity leaves `?w` against `x` wherever the two were put.
///
/// **Conversion's alone**, as the monomial pairing is: `a == b` against `c == b` does not give `a = c`, since the two are one value wherever both `a` and `c` differ from `b`. It is not in [`peel_intrinsic`], whose [`Deduction`] has no sufficient variant to carry it.
pub fn peel_comparison(left: &Intrinsic, right: &Intrinsic) -> Option<Conclusion<(Term, Term)>> {
    let sides = |intrinsic: &Intrinsic| match intrinsic.algebra() {
        Declaration::Operation {
            carrier: carrier @ (Carrier::Natural | Carrier::Integer),
            operation: operation @ Operation::Equal,
            operands: Operands::Two([a, b]),
        } => Some(((carrier, operation), [a.clone(), b.clone()])),
        _ => None,
    };
    let (this, left_sides) = sides(left)?;
    let (that, right_sides) = sides(right)?;
    paired((&this, &left_sides), (&that, &right_sides))
}

/// Two monomials' factors paired by `curios-algebra`'s `pair_factors` over their atoms, each leftover read back as the factor it was on its own side.
fn paired<C: PartialEq>(
    left: (&C, &[Term]),
    right: (&C, &[Term]),
) -> Option<Conclusion<(Term, Term)>> {
    let mut atoms = Atoms::default();
    let mut read = |factors: &[Term]| {
        factors
            .iter()
            .map(|factor| atoms.handle(factor))
            .collect::<Vec<_>>()
    };
    let (left_atoms, right_atoms) = (read(left.1), read(right.1));
    let conclusion = pair_factors((left.0, &left_atoms), (right.0, &right_atoms))?;
    Some(conclusion.map(|(at, other)| (left.1[at].clone(), right.1[other].clone())))
}

fn decide(equal: bool) -> Verdict {
    match equal {
        true => Deduction::Equal,
        false => Deduction::Impossible,
    }
}

/// The `Nat` peel over two reduced intrinsics, at the shape [`peel_intrinsic`] and the two congruences hold their operands in. `None` means neither side is a shape the cancellation can read, so the caller keeps its own handling.
///
/// **The gate is a shape, not a carrier, and that is the whole of what floorless sums needed.** `Nat::decompose` reads a successor floor and `Nat::summands` reads a `NatAdd` spine; those two shapes are what the cancellation acts on, and a `Nat`-valued operation that is neither rides in as an opaque summand either way. Admitting a pair where *one* side is one of them is what reaches the mixed case — `(s + 1) + l` reduces to a floored `Succ(1, s + l)` while `s + l` stays a bare `NatAdd`, so a gate demanding both sides be `Intrinsic::Nat` sees neither the reassociation nor the shared floor and hands the pair to a shape congruence that refuses it.
///
/// Sound at that width for the reason [`peel_sequence`] already rests on: conversion and inversion ask about pairs that inhabit one type, so a side carrying a floor or a sum spine makes both sides `Nat`s.
///
/// `Nat` is the free commutative monoid on its symbolic summands: `k + a ~ k' + t` cancels everything the two sides carry in common and the leftover rides on whichever side kept it — `2 ~ ?n + 1` becomes `1 ~ ?n`, and `x + a ~ x + b` becomes `a ~ b`.
///
/// The cancellation itself is `curios-algebra`'s, the one `Nat::cancellation` runs for the reduction-side comparison and subtraction folds — one law, three readers — and so is what it concludes: both residuals gone is equality, a surviving positive floor against nothing is impossible, and anything else is a smaller pair for the caller to keep comparing. `Nat::cancellation_deduced` rebuilds that pair as terms, and this function only gates it. A non-canonical `Succ(0, _)` needs no guard of its own: `Nat::rebuild` collapses a zero floor, so no arm states it.
///
/// Cancelling *summands* rather than only the successor spine is what lets a commuted sum decide equal here instead of being handed to a structural comparison that would refuse it.
///
/// **A pass that changed nothing must decline, not carry.** Every `Equivalent` off a floored pair strips a shared floor, and that structural decrease is the termination argument; a floorless pair sharing no summand comes back from the cancellation *identically* — its no-progress arm returns the operands untouched on purpose — and handing that back as `Equivalent` re-enters the same congruence on the same terms and never settles. So a cancellation that took nothing off is `Undecided`, and the pair falls through to the caller's shape congruence, exactly as `Bytes`'s and `List`'s peels do.
///
/// `Undecided` therefore stays unreachable for a pair of `Nat` *carriers*: two `Nat`s that are not both zero and not zero-against-floored are both `Succ`-headed, so they share a positive floor and always progress.
pub fn peel_nat_pair(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    // Gated before lifting, so a pair that is not a `Nat` at all costs a shape test rather than two allocations.
    (nat_shaped_intrinsic(left) || nat_shaped_intrinsic(right)).then(|| {
        Nat::cancellation_deduced(
            &Term::intrinsic(left.clone()),
            &Term::intrinsic(right.clone()),
        )
    })
}

fn nat_shaped_intrinsic(intrinsic: &Intrinsic) -> bool {
    matches!(intrinsic, Intrinsic::Nat(_) | Intrinsic::NatAdd(..))
}

/// Whether a reduced intrinsic is one of the shapes the `Int` cancellation reads: a literal, a sum spine, or a product.
fn int_shaped_intrinsic(intrinsic: &Intrinsic) -> bool {
    matches!(
        intrinsic,
        Intrinsic::Int(_) | Intrinsic::IntAdd(..) | Intrinsic::IntMul(..)
    )
}

/// A widened natural's `Int` remainder or quotient against the natural's own: Euclid's division of a dividend that is no negative number is the natural's, so `Int/rem(Int/of_nat(a), d)` is `a % |d|` at every nonzero `d`, and `Int/of_nat(a) / d` is `Int/of_nat(a / d)` at every positive one. `Equal` where the `Int` dividend is the image of the natural one ([`int_preimage`]) and the divisors one magnitude — a literal and its absolute value, or `Int/of_nat(k)` and `k` — read as numbers ([`Nat::same`]); `Undecided` for any other pair of the two shapes, and never `Impossible`, since two unlike spellings may still hold one value; `None` for a pair of no such shape.
///
/// Decided here, as a comparison, because reduction cannot take it: each division carries a proof that its divisor is nonzero, `Int`'s stating `d != 0` and `Nat`'s `0 < |d|`, so a fold of one into the other would owe a proof no term in hand is (`documentation/design/arithmetic/a-law-is-decided-where-it-neither-respells-nor-invents.md`). Comparing builds no term, so it owes no proof. A quotient by a negative divisor is the negation of the natural's, a sum no single atom faces, and is left to the comparisons that read sums.
pub fn peel_widened_division(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    let paired = |left: &Intrinsic, right: &Intrinsic| match (left, right) {
        (
            Intrinsic::IntRem {
                dividend, divisor, ..
            },
            Intrinsic::NatRem {
                dividend: natural,
                divisor: by,
                ..
            },
        ) => Some(
            widened(dividend, natural)
                && (widened(divisor, by) || widened(&int_negate(divisor), by)),
        ),
        (
            Intrinsic::IntDiv {
                dividend, divisor, ..
            },
            Intrinsic::NatToInt(quotient),
        ) => match &**quotient {
            Subterm::Intrinsic(Intrinsic::NatDiv {
                dividend: natural,
                divisor: by,
                ..
            }) => Some(widened(dividend, natural) && widened(divisor, by)),
            _ => None,
        },
        _ => None,
    };
    let same = paired(left, right).or_else(|| paired(right, left))?;

    Some(match same {
        true => Deduction::Equal,
        false => Deduction::Undecided,
    })
}

/// Whether the reduced `Int` term `int` is the image of the reduced `Nat` term `nat`, read as numbers.
fn widened(int: &Term, nat: &Term) -> bool {
    int_preimage(int).is_some_and(|preimage| Nat::same(&preimage, nat))
}

/// `Bytes` and `List` are the free monoids on their bytes and elements, and a generator is a constructor: two values are read together from their fronts ([`fronts`]), every generator they share as written comes off both, and what follows rides back on `Equivalent`, so the inverter can solve a flex binder forced to equal a leftover suffix and conversion can enqueue the rest. A byte facing a different one, or a generator facing the end, is `Impossible`, and two ends are `Equal`. `Undecided` where nothing comes off: two generators that are different terms, which may still convert, and an operand no generator is read off, of which nothing is known — that it is no longer than the value it stands in is a law, and no law is read here. `None` means the pair is not two values of one carrier, so the caller keeps its own handling.
pub fn peel_sequence(left: &Intrinsic, right: &Intrinsic) -> Option<Verdict> {
    let (sequence, left, right) = paired_sequences(left, right)?;

    Some(match fronts(&sequence, &left, &right, true) {
        Fronts::Equal => Deduction::Equal,
        Fronts::Apart => Deduction::Impossible,
        Fronts::Rest(left, right) => Deduction::Equivalent((left, right)),
        Fronts::Heads { .. } | Fronts::Operands { .. } | Fronts::Undecided => Deduction::Undecided,
    })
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

/// The parts two values of one sequence carrier are compared by where `peel_sequence` reads nothing off them, each pair beside the type it is compared at: a generator of each and what follows it, or, a concatenation being its first operand before what follows, the two first operands and what follows each. `None` for any other pair.
///
/// **Conversion's alone**, as the monomial pairing is: two concatenations whose first operands differ may still be one value, so the pairs are a sufficient condition and no inversion.
pub fn sequence_parts(left: &Intrinsic, right: &Intrinsic) -> Option<[(Term, Term, Term); 2]> {
    let (sequence, left, right) = paired_sequences(left, right)?;

    match fronts(&sequence, &left, &right, true) {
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

/// A `List` or `Bytes` value's first generator and the value after it, where it opens with one: a literal's first element or byte, a symbolic byte, a fill's atom. `None` where it opens with an operand no generator is read off, where it is empty, and where `intrinsic` is no such value.
///
/// The piece the inverter's injectivity for a sequence reads: a generator is a constructor, so `[a, ..u] = [b, ..v]` holds exactly where `a = b` and `u = v`. The peel above keeps its one residual; which pair to cancel is the caller's.
pub fn leading_element(intrinsic: &Intrinsic) -> Option<(Term, Term)> {
    let sequence = Sequence::of(intrinsic)?;

    match sequence
        .carrier()
        .uncons(Subterm::Intrinsic(intrinsic.clone()))
    {
        Layer::Cons {
            head: Some(head),
            tail,
        } => Some((head, tail)),
        _ => None,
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
mod commutative_tests;
#[cfg(test)]
mod monoid_tests;
#[cfg(test)]
mod nat_tests;
#[cfg(test)]
pub mod test_support;
#[cfg(test)]
mod widened_tests;
