//! A number of `Nat` or `Int` read as a polynomial over atoms: what the procedure that proves a bound sums its facts by, and what it writes a certificate's polynomials from. The trusted base reads none: both checkers take a comparison by its defining equations.
//!
//! **A number is read off its term as it stands** ([`Atoms::read`]): a literal, a sum, a difference of `Int`, a product and a widened natural taken apart, and any other term an atom. Nothing is distributed, merged or put in an order there, so a reading written back is the term it was read from but for its atoms, and conversion holds the two one by computation alone.
//!
//! **An atom is a class of terms.** Two terms conversion holds one are one atom, so `f(a + 1)` a statement writes and `f(k)` an arm refined `k` for are one number. An atom is ordered by when it was read, the goal's first, which a program decides and no hash does.
//!
//! **A comparison `a <= b` is the difference `a - b` over ℤ** ([`LinearForm`]): every monomial once with its integer coefficient, the constant separated. A `Nat` comparison is read through the embedding ℕ → ℤ, which is a semiring homomorphism, and every one of its atoms is known non-negative, as is one an `Int` side reads through a widened natural.

mod classes;
use classes::*;

mod form;
pub use form::{Atom, LinearForm, Monomial, Part, Polynomial};

mod number;
use number::Walk;
pub use number::{Number, Step};

#[cfg(test)]
mod tests;

use {
    crate::{Context, Error, reduce_with, zonk_solved_term_metas},
    curios_core::{Build, Cases, Intrinsic, Match, Nat, Subterm, Term},
    curios_num::{Integer, Natural},
};

/// One of the two carriers a number is read at.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Integral {
    Natural,
    Integer,
}

impl Integral {
    /// The carrier `type_` is, where it is one.
    pub fn of(type_: &Term) -> Option<Self> {
        match &**type_ {
            Subterm::Intrinsic(Intrinsic::NatType) => Some(Integral::Natural),
            Subterm::Intrinsic(Intrinsic::IntType) => Some(Integral::Integer),
            _ => None,
        }
    }

    /// The type of the carrier's values.
    pub fn type_(self) -> Term {
        Term::intrinsic(match self {
            Integral::Natural => Intrinsic::NatType,
            Integral::Integer => Intrinsic::IntType,
        })
    }

    /// The literal `value`.
    pub fn literal(self, value: impl Into<Natural>) -> Term {
        let value = value.into();
        Term::intrinsic(match self {
            Integral::Natural => Intrinsic::Nat(Nat::new(value)),
            Integral::Integer => Intrinsic::Int(Integer::from(value)),
        })
    }

    /// `value` as a literal, where the carrier holds it.
    pub fn constant(self, value: &Integer) -> Option<Term> {
        match self {
            Integral::Natural => Natural::try_from(value)
                .ok()
                .map(|value| self.literal(value)),
            Integral::Integer => Some(Term::intrinsic(Intrinsic::Int(value.clone()))),
        }
    }

    /// `left + right`.
    pub fn sum(self, left: Term, right: Term) -> Term {
        Term::intrinsic(match self {
            Integral::Natural => Intrinsic::NatAdd(left, right),
            Integral::Integer => Intrinsic::IntAdd(left, right),
        })
    }

    /// `left * right`.
    pub fn product(self, left: Term, right: Term) -> Term {
        Term::intrinsic(match self {
            Integral::Natural => Intrinsic::NatMul(left, right),
            Integral::Integer => Intrinsic::IntMul(left, right),
        })
    }
}

/// How two numbers are compared.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Comparison {
    Less,
    AtMost,
    Equal,
    Unequal,
}

/// What `decision` is `Bool/not` of, as that unfolds: `c`, of `match c | true => false | false => true end`. `None` where `decision` is no negation.
pub fn negation_of(decision: &Term) -> Option<&Term> {
    match &**decision {
        Subterm::Match(Match {
            head,
            cases:
                Cases::Bool {
                    false_case,
                    true_case,
                },
            ..
        }) if false_case.as_bool() == Some(true) && true_case.as_bool() == Some(false) => {
            Some(head)
        }
        _ => None,
    }
}

/// A `Nat` or `Int` comparison by its own node, `<=` or `==`, as its carrier, how it compares and its two sides: `<` among them as the `a + 1 <= b` it is spelled as ([`Intrinsic::nat_lt`], [`Intrinsic::int_lt`]). `None` for anything else.
pub fn compared(comparison: &Term) -> Option<(Integral, Comparison, [&Term; 2])> {
    let Subterm::Intrinsic(comparison) = &**comparison else {
        return None;
    };
    Some(match comparison {
        Intrinsic::NatLe(left, right) => (Integral::Natural, Comparison::AtMost, [left, right]),
        Intrinsic::NatEql(left, right) => (Integral::Natural, Comparison::Equal, [left, right]),
        Intrinsic::IntLe(left, right) => (Integral::Integer, Comparison::AtMost, [left, right]),
        Intrinsic::IntEql(left, right) => (Integral::Integer, Comparison::Equal, [left, right]),
        _ => return None,
    })
}

/// The atoms every reading of one bound is over: readings can be compared only where one table read them, since an atom is a handle it hands out.
#[derive(Default)]
pub struct Atoms {
    classes: Classes,
}

impl Atoms {
    /// `term`, a number of `carrier`, read: each operand reduced, with the metavariables elaboration has solved substituted, and each atom the first term of its class.
    ///
    /// The atoms of one reading are classed together ([`Classes::join`]), so which of them are one depends on no order they stand in.
    pub fn read(
        &mut self,
        context: &mut Context,
        carrier: Integral,
        term: &Term,
    ) -> Result<Number, Error> {
        let walk = Walk::of(context, carrier, term)?;
        let places = self.classes.join(context, walk.atoms())?;
        Ok(walk.over(&places))
    }

    /// The first term read of `atom`'s class: how a caller spells the atom.
    pub fn term(&self, atom: Atom) -> &Term {
        self.classes.term(atom)
    }

    /// `part` spelled as a term of `carrier`: each monomial the product of its atoms' terms by its coefficient, summed over the constant. `None` where no term of the carrier spells it: at `Nat` a coefficient or a constant below nought, or an atom that is no natural.
    pub fn spell(&self, carrier: Integral, part: &Part) -> Option<Term> {
        let mut summands = Vec::with_capacity(part.terms.len() + 1);
        for (coefficient, monomial) in &part.terms {
            let mut factors = monomial
                .atoms()
                .iter()
                .map(|&atom| self.spelled(carrier, atom))
                .collect::<Option<Vec<_>>>()?;
            if *coefficient != Integer::from(1) {
                factors.push(carrier.constant(coefficient)?);
            }
            summands.extend(
                factors
                    .into_iter()
                    .reduce(|left, right| carrier.product(left, right)),
            );
        }
        if !part.constant.is_zero() || summands.is_empty() {
            summands.push(carrier.constant(&part.constant)?);
        }

        summands
            .into_iter()
            .reduce(|left, right| carrier.sum(left, right))
    }

    /// `atom` as a term of `carrier`, a natural widened at `Int`.
    fn spelled(&self, carrier: Integral, atom: Atom) -> Option<Term> {
        let term = self.term(atom).clone();
        match (carrier, atom.carrier()) {
            (Integral::Natural, Integral::Natural) | (Integral::Integer, Integral::Integer) => {
                Some(term)
            }
            (Integral::Integer, Integral::Natural) => {
                Some(Term::intrinsic(Intrinsic::NatToInt(term)))
            }
            (Integral::Natural, Integral::Integer) => None,
        }
    }
}

/// `term` reduced, and the reduct with the metavariables elaboration has solved substituted: an operator's witness stands in a signature as the metavariable its resolution solved and in a bound as the witness itself, which is a spelling and no question.
pub fn solved(context: &mut Context, term: &Term) -> Result<Term, Error> {
    let reduced = reduce_with(context, term)?;
    Ok(zonk_solved_term_metas(context, &reduced))
}
