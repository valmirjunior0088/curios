//! Euclid's identity read in the direction that shrinks a sum: `k` remainders `x % d` beside `k` copies of the divisor times the matching quotient, `d · (x / d)`, are `k · x`.
//!
//! **Unconditional, which is what admits it.** `d · (x / d) + x % d = x` holds for every `x` and every nonzero `d`, under flooring and under truncation alike, so no value of an atom can falsify a recombination; the caller's division exists only over its proof that the divisor is nonzero. The caller recognizes a remainder and matches its multiple's monomials against a combination — both term-level, the second proof-insensitive — and this module decides how many copies the combination holds and rewrites it. What the multiple wants is stated by the summand that holds it ([`Wanted`]), so no summand is spent twice.
//!
//! Each recombination removes a remainder and adds the summands of its dividend, a strict subterm, so a caller that recombines until nothing is left terminates.

use {
    crate::{Coefficient, Combination, Summand},
    curios_num::{Integer, Natural},
    std::{
        collections::BTreeMap,
        ops::{Mul, Sub},
    },
};

/// One application of Euclid's identity to a combination: how many copies of the pair it takes, and what each summand it reads gives up, by position in the combination.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Recombination<C> {
    pub copies: C,
    pub spent: Vec<(usize, C)>,
}

/// What a remainder's multiple wants of a combination, keyed by the summand that holds it: for each, by its position, the coefficient one copy of the pair needs of the summand and the coefficient the summand holds.
///
/// **One summand is wanted once.** A caller finds the summand holding a monomial by an identity of its own, and two monomials of one multiple may be one summand's: a divisor that names one quotient under two spellings has a multiple of two monomials that one summand of the combination holds. What they need of it is added ([`Wanted::want`]), so a recombination never takes from a summand twice what it holds once.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Wanted<C> {
    summands: BTreeMap<usize, (C, C)>,
}

impl<C> Default for Wanted<C> {
    fn default() -> Self {
        Self {
            summands: BTreeMap::new(),
        }
    }
}

impl<C: Coefficient> Wanted<C> {
    /// One more monomial of the multiple, which the summand at `at` holds: one copy of the pair needs `per_copy` of it, beside what the monomials before this one needed of that summand, and the summand holds `available`.
    pub fn want(&mut self, at: usize, per_copy: C, available: C) {
        match self.summands.get_mut(&at) {
            Some((needed, _)) => *needed = needed.clone() + per_copy,
            None => {
                self.summands.insert(at, (per_copy, available));
            }
        }
    }
}

impl Recombination<Natural> {
    /// The copies of a remainder's pair a `Nat` combination holds: the remainder at `remainder` held `held` times, and what its multiple wants of each summand holding it as `wanted`. `None` where not a single copy is held.
    pub fn natural(remainder: usize, held: &Natural, wanted: &Wanted<Natural>) -> Option<Self> {
        let mut copies = held.clone();
        for (per_copy, available) in wanted.summands.values() {
            copies = copies.min(available / per_copy);
        }
        if copies.is_zero() {
            return None;
        }

        let mut spent = vec![(remainder, copies.clone())];
        spent.extend(
            wanted
                .summands
                .iter()
                .map(|(at, (per_copy, _))| (*at, per_copy.clone() * &copies)),
        );
        Some(Recombination { copies, spent })
    }
}

impl Recombination<Integer> {
    /// The copies of a remainder's pair an `Int` combination holds, signed: the remainder at `remainder` held `held` times, and what its multiple wants of each summand holding it as `wanted`.
    ///
    /// **A copy counts only where every coefficient agrees in sign with it.** A group lets any combination be rewritten around `x`, but a recombination that left a negative remainder of a multiple behind would trade one spelling for a longer one; taking only the copies the combination actually holds is what keeps the rewrite a shrinking one, and keeps `x - d · (x / d)` and `x % d` the two terms they were — an incompleteness, never a false equation.
    pub fn integer(remainder: usize, held: &Integer, wanted: &Wanted<Integer>) -> Option<Self> {
        let zero = Integer::from(0);
        let positive = *held > zero;
        let mut copies = held.magnitude();
        for (per_copy, available) in wanted.summands.values() {
            // Two monomials one summand holds may need opposite amounts of it, and so nothing: it then bounds no copy and gives nothing up.
            if *per_copy == zero {
                continue;
            }
            if (*available > zero) != (positive == (*per_copy > zero)) {
                return None;
            }
            copies = copies.min(available.magnitude() / per_copy.magnitude());
        }
        if copies.is_zero() {
            return None;
        }

        let copies = match positive {
            true => Integer::from(copies),
            false => -Integer::from(copies),
        };
        let mut spent = vec![(remainder, copies.clone())];
        spent.extend(
            wanted
                .summands
                .iter()
                .map(|(at, (per_copy, _))| (*at, per_copy.clone() * copies.clone())),
        );
        Some(Recombination { copies, spent })
    }
}

impl<C, O> Combination<C, O>
where
    C: Coefficient + Sub<Output = C> + Mul<Output = C>,
{
    /// This combination with `recombination` applied: every summand it reads gives up what it spent, `copies` times `dividend` is added — its constant into this one's, its summands after this one's — and the result is collected again, a summand spent to nothing dropping out where it stood.
    ///
    /// `dividend` must be read over the same atoms as this combination, so that its summands meet this one's.
    pub fn recombined(
        mut self,
        recombination: Recombination<C>,
        dividend: Combination<C, O>,
    ) -> Self {
        let Recombination { copies, spent } = recombination;
        for (index, amount) in spent {
            let summand = &mut self.summands[index];
            summand.coefficient = summand.coefficient.clone() - amount;
        }
        let constant = self.constant + copies.clone() * dividend.constant;
        let scaled = dividend.summands.into_iter().map(|summand| Summand {
            coefficient: copies.clone() * summand.coefficient,
            ..summand
        });
        let kept = self
            .summands
            .into_iter()
            .filter(|summand| !summand.coefficient.is_zero());
        Combination::collect(constant, kept.chain(scaled)).without_zeros()
    }
}
