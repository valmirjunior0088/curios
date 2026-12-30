//! The level entailment oracle: whether an assumed constraint set forces `lower <= upper`. Sound and deliberately incomplete — it derives what the hypotheses force by forward reasoning alone, the Horn-clause reading of the level algebra, and refuses what needs the naturals' total order on top. It is a rule that admits programs (levels the hypotheses force equal are equal in every instance satisfying them), which is why it lives with the rules both checkers run, inside the trusted base, rather than beside the representation.
//!
//! # Forward, to a least model
//!
//! Whether `lower ≤ upper` follows is whether every part of `lower` can be *derived* from the parts of `upper` by firing the hypotheses as clauses, which is Bezem and Coquand's characterisation of entailment for the semilattice with an inflationary successor (*Loop-checking and the uniform word problem for join-semilattices with an inflationary endomorphism*, TCS 913, 2022, Theorem 2.2). The derivation is computed rather than searched for: [`LevelModel`] starts from the facts `upper` states and passes over the hypotheses until one raises nothing, and the answer is whether that least model bounds `lower`.
//!
//! **Forward rather than backward, for the cost.** A backward search bounds one atom of `lower` at a time through the first hypothesis mentioning it, recursing into every part of that hypothesis's upper side, with a path guard against cycles, fuel against growth and nothing remembered between branches — and a bound the hypotheses state verbatim can sit behind every dead end such a search tries first, as it does in a transformer's lift between two of its bases, whose constraints' sides are maxima of many parameters. Forward, the hypothesis stating it fires in the first pass. The trade is recorded in the crate's README.

#[cfg(test)]
mod tests;

use {
    super::{LevelModel, Settled},
    curios_core::{Level, UniverseConstraint},
    curios_tracing::profile,
    std::collections::BTreeSet,
};

/// Whether `assumed` proves `lower ≤ upper` — the entailment a generic definition is checked under, where `assumed` is its own declared constraint set with the parameters held abstract.
///
/// Sound and deliberately incomplete, in the trusted base's stated direction: a refusal is a visible disagreement, an over-eager acceptance is silent. Every step of the derivation is valid over the naturals — a left maximum is bounded exactly when each of its parts is, a hypothesis may be shifted up and never down, read with the offset every part of both its sides shares cancelled, and a parameter carries its offset whatever it is assigned. What it cannot see is a consequence of the naturals being *totally* ordered: `u + 1 ≤ max(u, v)` forces `u + 1 ≤ v` in every instance, and no clause says so. Nor does it see one part of a hypothesis come down where another cannot: `max(v + 1, w) ≤ u + 1` forces `v ≤ u`, and its parts share no offset.
pub fn entails<'a>(
    assumed: impl IntoIterator<Item = &'a UniverseConstraint, IntoIter: Clone>,
    lower: &Level,
    upper: &Level,
) -> bool {
    profile!("entails");
    let assumed = assumed.into_iter();
    let mut model = LevelModel::of(upper);

    // The model `upper` states on its own is exactly `Level::structurally_leq`'s, so the fast path is the first answer rather than a second predicate beside this one.
    if model.bounds(lower) {
        return true;
    }
    // A head no hypothesis can raise and `upper` does not state is never reached, which answers most refusals before a pass is spent.
    let raisable = assumed
        .clone()
        .flat_map(|constraint| constraint.lower.atoms().map(|(head, _)| head))
        .collect::<BTreeSet<_>>();
    if lower
        .atoms()
        .any(|(head, _)| !model.reaches(head) && !raisable.contains(&head))
    {
        return false;
    }

    // A least model that does not bound `lower` refuses it. So does a value past the ceiling, climbing without end, which only a loop in the hypotheses can make it do: such a set has no instance in the naturals, a checker refuses it as unsatisfiable before assuming it, and refusing here is the trusted base's direction.
    model.settle(assumed, |model| model.bounds(lower)) == Settled::Asked
}
