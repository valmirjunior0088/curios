//! A polynomial over the atoms a reading is over, and the difference of a comparison's two sides as one.
//!
//! **One relation, one form.** `a <= b` holds exactly when `a - b <= 0` over ℤ, so a comparison is read as that difference: every monomial once, its coefficient over ℤ, the constant separated, and the monomials in the order of their atoms. Two comparisons whose sums differ only in spelling, association, order, or which side a term was written on have one form, and a form with no monomial left is decided by its constant's sign alone.

use {
    super::{Integral, Number, Step},
    curios_core::{Cost, ReduceError, Reducer},
    curios_num::Integer,
    std::{collections::BTreeMap, mem},
};

/// A class of terms read as one number: its place among the classes of the table that read it, and the carrier it is a number of. Atoms are ordered by when their classes were opened.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Atom {
    place: usize,
    carrier: Integral,
}

impl Atom {
    pub fn new(place: usize, carrier: Integral) -> Self {
        Atom { place, carrier }
    }

    pub fn place(self) -> usize {
        self.place
    }

    pub fn carrier(self) -> Integral {
        self.carrier
    }

    /// Whether the atom is a natural, and so never below nought.
    pub fn is_natural(self) -> bool {
        self.carrier == Integral::Natural
    }
}

/// A product of atoms, a power an atom repeated: its atoms in their order, so however a product was written it is one monomial.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Monomial(Vec<Atom>);

impl Monomial {
    /// The product of `atoms`.
    pub fn of(mut atoms: Vec<Atom>) -> Self {
        atoms.sort();
        Monomial(atoms)
    }

    pub fn atoms(&self) -> &[Atom] {
        &self.0
    }

    /// Whether every atom of the product is a natural, so that the product is one.
    pub fn is_natural(&self) -> bool {
        self.0.iter().all(|atom| atom.is_natural())
    }
}

/// A polynomial with integer coefficients: each monomial once and none at nought, the constant being the monomial over no atom.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Polynomial(BTreeMap<Monomial, Integer>);

impl Polynomial {
    /// The polynomial `reading` is, a natural widened being the integer it widens to. What a product or a sum writes is paid for.
    pub fn of(reducer: &mut impl Reducer, reading: &Number) -> Result<Self, ReduceError> {
        reading.folded(|_, step: Step<Self>| {
            Ok(match step {
                Step::Literal(value) => Self::monomial(Vec::new(), value),
                Step::Atom(atom) => Self::monomial(vec![atom], Integer::from(1)),
                Step::Add(left, right) => {
                    reducer.spend(left.sum_cost(&right))?;
                    left.plus(right)
                }
                Step::Subtract(left, right) => {
                    reducer.spend(left.sum_cost(&right))?;
                    left.plus(right.negated())
                }
                Step::Multiply(left, right) => {
                    reducer.spend(left.product_cost(&right))?;
                    left.times(&right)
                }
                Step::Widen(natural) => natural,
            })
        })
    }

    fn monomial(atoms: Vec<Atom>, coefficient: Integer) -> Self {
        let mut polynomial = Polynomial::default();
        polynomial.gain(Monomial(atoms), coefficient);
        polynomial
    }

    /// `coefficient` more of `monomial`.
    fn gain(&mut self, monomial: Monomial, coefficient: Integer) {
        let held = self.0.remove(&monomial);
        let sum = match held {
            Some(held) => held + coefficient,
            None => coefficient,
        };
        if !sum.is_zero() {
            self.0.insert(monomial, sum);
        }
    }

    fn plus(mut self, mut other: Self) -> Self {
        // The shorter is written into the longer, so a long sum is not written again at each summand.
        if self.0.len() < other.0.len() {
            mem::swap(&mut self, &mut other);
        }
        for (monomial, coefficient) in other.0 {
            self.gain(monomial, coefficient);
        }
        self
    }

    fn negated(mut self) -> Self {
        for coefficient in self.0.values_mut() {
            *coefficient = -coefficient.clone();
        }
        self
    }

    fn times(&self, other: &Self) -> Self {
        let mut product = Polynomial::default();
        for (left, left_coefficient) in &self.0 {
            for (right, right_coefficient) in &other.0 {
                product.gain(
                    Monomial::of([left.atoms(), right.atoms()].concat()),
                    left_coefficient.clone() * right_coefficient.clone(),
                );
            }
        }
        product
    }

    /// What [`Polynomial::plus`] writes: the shorter's monomials.
    fn sum_cost(&self, other: &Self) -> Cost {
        Cost::collection(self.0.len().min(other.0.len()) as u64)
    }

    /// What [`Polynomial::times`] writes: a monomial for each two, as long as the two, and its coefficient.
    fn product_cost(&self, other: &Self) -> Cost {
        let [
            (left, left_factors, left_bits),
            (right, right_factors, right_bits),
        ] = [self, other].map(|polynomial| {
            polynomial.0.iter().fold(
                (0u64, 0u64, 0u64),
                |(monomials, factors, bits), (monomial, coefficient)| {
                    (
                        monomials.saturating_add(1),
                        factors.saturating_add(monomial.0.len() as u64),
                        bits.saturating_add(coefficient.bits()),
                    )
                },
            )
        });
        let across = |left_own: u64, right_own: u64| {
            left_own
                .saturating_mul(right)
                .saturating_add(right_own.saturating_mul(left))
        };
        Cost::collection(
            left.saturating_mul(right)
                .saturating_add(across(left_factors, right_factors)),
        )
        .saturating_add(Cost::big_number(across(left_bits, right_bits)))
    }
}

/// The difference of a comparison's two sides over ℤ: its constant, and its monomials in their order, each with its coefficient.
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct LinearForm {
    pub constant: Integer,
    pub terms: Vec<(Integer, Monomial)>,
}

impl LinearForm {
    /// `left - right`.
    pub fn difference(left: Polynomial, right: Polynomial) -> Self {
        let mut difference = left.plus(right.negated()).0;
        let constant = difference.remove(&Monomial(Vec::new()));
        LinearForm {
            // A polynomial that names no constant has the constant nought.
            constant: constant.unwrap_or(Integer::from(0)),
            terms: difference
                .into_iter()
                .map(|(monomial, coefficient)| (coefficient, monomial))
                .collect(),
        }
    }

    /// Every atom it names, one for each place it stands at.
    pub fn atoms(&self) -> impl Iterator<Item = Atom> + '_ {
        self.terms
            .iter()
            .flat_map(|(_, monomial)| monomial.atoms().iter().copied())
    }

    /// Whether this form, read `form <= 0`, holds nowhere: no monomial is left of it and its constant is above zero.
    pub fn is_false(&self) -> bool {
        self.terms.is_empty() && self.constant > Integer::from(0)
    }

    /// The two sides `form <= 0` is a bound between, `[low, high]` of `low <= high`: what the form adds and what it takes away, so every coefficient is positive and neither constant is below zero.
    pub fn sides(&self) -> [Part; 2] {
        let zero = Integer::from(0);
        let mut sides = [(); 2].map(|()| Part {
            constant: zero.clone(),
            terms: Vec::new(),
        });
        match self.constant > zero {
            true => sides[0].constant = self.constant.clone(),
            false => sides[1].constant = -self.constant.clone(),
        }
        for (coefficient, monomial) in &self.terms {
            let monomial = monomial.clone();
            match *coefficient > zero {
                true => sides[0].terms.push((coefficient.clone(), monomial)),
                false => sides[1].terms.push((-coefficient.clone(), monomial)),
            }
        }
        sides
    }

    /// Whether every atom the form stands on is a natural, so that its sides are terms of `Nat`.
    pub fn is_natural(&self) -> bool {
        self.terms.iter().all(|(_, monomial)| monomial.is_natural())
    }
}

/// One side of a bound over atoms, its constant beside its monomials: what a table spells as a term ([`Atoms::spell`](super::Atoms::spell)).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Part {
    pub constant: Integer,
    pub terms: Vec<(Integer, Monomial)>,
}

#[cfg(test)]
mod tests;
