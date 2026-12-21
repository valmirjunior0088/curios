//! An integer read through what an absolute value takes out of it: a literal factor every coefficient shares, and a negation.
//!
//! `abs(g · r) = g · abs(r)` for a literal `g` above zero, and `abs(-r) = abs(r)`. So a combination is a literal factor and a negation over what is left ([`Scale::of`]), and `abs` is read of what is left.
//!
//! **A combination and its negation are one reading under opposite signs.** The sign is the leading coefficient's, the caller saying which coefficient leads by an order of its own that a negation does not move, so `i - j` and `j - i` leave the same thing under opposite signs and `abs(-r) = abs(r)` holds of every `r`, a sum of both signs among them.
//!
//! **Only what no substitution undoes is read.** A literal factor of every coefficient stays one whatever is put for an atom. A symbolic factor does not: a product by a sum is distributed, `(l + 1) · j` reaching here as `l · j + j`, so reading one would hold of a term and fail of an instance of it. `abs(a · b) = abs(a) · abs(b)` is therefore a lemma.

use curios_num::{Integer, Natural};

/// The literal an integer combination is a multiple of, and whether it is read negated. [`Scale::of`] alone builds one, so a scale held is one whose factor is at least one.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Scale {
    factor: Natural,
    negated: bool,
}

impl Scale {
    /// The scale of a combination with these coefficients, each monomial's and its constant where it has one, in the order they are handed — the first of them that is not zero the one that leads. `None` for the combination with none and for one whose coefficients are all zero: each is zero, which no literal above zero is the greatest to divide.
    pub fn of(coefficients: &[Integer]) -> Option<Scale> {
        let leading = coefficients
            .iter()
            .find(|coefficient| !coefficient.is_zero())?;
        let factor = coefficients
            .iter()
            .fold(Natural::zero(), |factor, coefficient| {
                factor.gcd(&coefficient.magnitude())
            });

        Some(Scale {
            factor,
            negated: *leading < Integer::from(Natural::zero()),
        })
    }

    /// The greatest literal dividing every coefficient, at least one.
    pub fn factor(&self) -> &Natural {
        &self.factor
    }

    /// Whether the leading coefficient is below zero, so the combination is read as the negation of one whose leading coefficient is above it.
    pub fn negated(&self) -> bool {
        self.negated
    }

    /// What every coefficient is divided by to leave what `abs` is read of: the factor, below zero where the combination is negated.
    pub fn divisor(&self) -> Integer {
        let factor = Integer::from(self.factor.clone());
        match self.negated {
            true => -factor,
            false => factor,
        }
    }
}

#[cfg(test)]
mod tests;
