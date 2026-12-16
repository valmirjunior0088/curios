//! The canonical linear form of a comparison: the difference of its two sides, over atoms in one order.
//!
//! **One relation, one form.** `a ⋈ b` holds exactly when `a - b ⋈ 0` over ℤ, so a comparison is read as that difference: every monomial once, its coefficient over ℤ, the constant separated, and the monomials in the order of their atoms' ranks. Two comparisons of one relation whose sums differ only in spelling, association, order, or which side a term was written on have one form — and a form with no monomial left is decided by its constant's sign alone.
//!
//! The order is total over a caller's atoms: by rank, then — only where two atoms share a rank — by the order the caller handed them out in. The second key is the one place a form can depend on how its sums were written, and it is reached only when the caller's ranks collide; it can order two atoms, never merge them.

use {
    curios_algebra::{Atom, Combination, Monomial, Operation, Summand},
    curios_num::Integer,
    std::cmp::Ordering,
};

/// The difference of a comparison's two sides over ℤ: its constant, its monomials in canonical order each with its coefficient, and the atoms known to be non-negative — every atom of a `Nat` side, and every atom an `Int` side read through the embedding of ℕ.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct LinearForm {
    pub constant: Integer,
    pub terms: Vec<(Integer, Monomial)>,
    pub nonnegative: Vec<Atom>,
}

impl LinearForm {
    /// `left - right`, from two combinations read over one table of atoms, with `nonnegative` the atoms that stand for naturals.
    pub fn difference<O>(
        left: Combination<Integer, O>,
        right: Combination<Integer, O>,
        mut nonnegative: Vec<Atom>,
    ) -> Self {
        let mut constant = left.constant.clone() - right.constant.clone();
        let negated = right.summands.into_iter().map(|summand| Summand {
            coefficient: -summand.coefficient,
            ..summand
        });
        let difference =
            Combination::collect(Integer::from(0), left.summands.into_iter().chain(negated))
                .without_zeros();
        // A monomial over no atom is a constant, wherever in a sum it was written.
        let mut terms = Vec::with_capacity(difference.summands.len());
        for summand in difference.summands {
            match summand.monomial.atoms().is_empty() {
                true => constant = constant + summand.coefficient,
                false => terms.push((summand.coefficient, summand.monomial)),
            }
        }
        terms.sort_by(|(_, left), (_, right)| canonical(left, right));
        // Only the atoms a monomial still stands on: one that cancelled says nothing about this difference.
        nonnegative.retain(|atom| {
            terms
                .iter()
                .any(|(_, monomial)| monomial.atoms().contains(atom))
        });
        nonnegative.sort_by(atom_order);
        nonnegative.dedup();
        LinearForm {
            constant,
            terms,
            nonnegative,
        }
    }

    /// Whether this form, read `form <= 0`, holds nowhere: no monomial is left of it and its constant is above zero.
    pub fn is_false(&self) -> bool {
        self.terms.is_empty() && self.constant > Integer::from(0)
    }

    /// The two sides `form <= 0` is a bound between, `[low, high]` of `low <= high`: what the form adds and what it takes away, so every coefficient is positive and neither constant is below zero.
    pub fn sides(&self) -> [Part; 2] {
        let zero = Integer::from(0);
        let part = |kept: &dyn Fn(&Integer) -> Option<Integer>| Part {
            constant: kept(&self.constant).unwrap_or_else(|| zero.clone()),
            terms: self
                .terms
                .iter()
                .filter_map(|(coefficient, monomial)| Some((kept(coefficient)?, monomial.clone())))
                .collect(),
        };
        [
            part(&|value| (*value > zero).then(|| value.clone())),
            part(&|value| (*value < zero).then(|| -value.clone())),
        ]
    }

    /// Whether every atom the form stands on is a natural's, so that its sides are terms of `Nat`.
    pub fn is_natural(&self) -> bool {
        self.terms.iter().all(|(_, monomial)| {
            monomial
                .atoms()
                .iter()
                .all(|atom| self.nonnegative.contains(atom))
        })
    }

    /// This form under `relation`, read so that two comparisons of one proposition have one reading: a `<` is the `<=` of the difference plus one, which is exact over ℤ; an equality or an inequality is oriented so its first monomial's coefficient is positive — or, where none is left, its constant — since `a = b` is `-a = -b`; and a `<=` is as it stands.
    ///
    /// **A sum of naturals against zero is its order comparison.** Where an oriented equality has no constant and every monomial is a positive multiple of non-negative atoms, the sum is at least zero, so it is zero exactly where it is at most zero and is not zero exactly where it is at least one: the equality is read as that `<=`, and the inequality as the `<=` of one against the sum. So `n == 0` and `n <= 0` have one reading, as `n != 0` and `0 < n` do.
    pub fn aligned(mut self, relation: Operation) -> (Operation, Self) {
        match relation {
            Operation::Less => {
                self.constant = self.constant + Integer::from(1);
                (Operation::AtMost, self)
            }
            Operation::Equal | Operation::Unequal => {
                let zero = Integer::from(0);
                let negative = match self.terms.first() {
                    Some((coefficient, _)) => *coefficient < zero,
                    None => self.constant < zero,
                };
                if negative {
                    self.constant = -self.constant;
                    for (coefficient, _) in &mut self.terms {
                        *coefficient = -coefficient.clone();
                    }
                }
                if !self.is_a_sum_of_naturals() {
                    return (relation, self);
                }
                if relation == Operation::Unequal {
                    self.constant = Integer::from(1);
                    for (coefficient, _) in &mut self.terms {
                        *coefficient = -coefficient.clone();
                    }
                }
                (Operation::AtMost, self)
            }
            _ => (relation, self),
        }
    }

    /// Whether the form is a sum that is at least zero by its shape alone: no constant, and every monomial a positive multiple of non-negative atoms.
    fn is_a_sum_of_naturals(&self) -> bool {
        let zero = Integer::from(0);
        self.constant == zero
            && !self.terms.is_empty()
            && self.terms.iter().all(|(coefficient, monomial)| {
                *coefficient > zero
                    && monomial
                        .atoms()
                        .iter()
                        .all(|atom| self.nonnegative.contains(atom))
            })
    }
}

/// A combination over a reader's atoms, its constant beside its monomials: what a view spells as a term ([`LinearViews::spell`](super::LinearViews::spell)).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Part {
    pub constant: Integer,
    pub terms: Vec<(Integer, Monomial)>,
}

/// Atoms by rank, then by the order their reader handed them out in: the view's own order.
pub fn atom_order(left: &Atom, right: &Atom) -> Ordering {
    left.rank()
        .cmp(right.rank())
        .then(left.index().cmp(&right.index()))
}

/// Monomials by their atoms, lexicographically in [`atom_order`].
pub fn canonical(left: &Monomial, right: &Monomial) -> Ordering {
    left.atoms()
        .iter()
        .zip(right.atoms())
        .map(|(left, right)| atom_order(left, right))
        .find(|ordering| ordering.is_ne())
        .unwrap_or_else(|| left.atoms().len().cmp(&right.atoms().len()))
}

#[cfg(test)]
mod tests;
