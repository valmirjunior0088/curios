//! The canonical linear view of a `Nat` or `Int` comparison: what the procedure that proves a bound sums its facts by, and what an equation solved for its one metavariable is read as. The trusted base reads none: both checkers take a comparison by its defining equations.
//!
//! **A view is over atoms, one a term as written.** A product is read as the product of its factors, each an atom; a sum's summands are the monomials. Two terms that are one atom only up to conversion are two here, which a reader that wants them one classes before it hands them over.
//!
//! **The order is total.** Atoms are ordered by the rank of their term ([`curios_core::Atoms`]), and two atoms of one rank by the order the view read them in; a monomial's atoms are put in that order, and a view's monomials are ordered lexicographically by their atoms. The second key is the only way a view can depend on how its sums were written, and it is reached only where two atoms share a rank, where it can order them but never merge them.
//!
//! **A comparison `a ⋈ b` is the difference `a - b ⋈ 0` over ℤ**: every monomial once with its integer coefficient, the constant separated. A `Nat` comparison is read through the embedding ℕ → ℤ, which is a semiring homomorphism, and every one of its atoms is known non-negative, as is one an `Int` side reads through a widened natural.
//!
//! The view is read where it is asked for and rebuilds nothing: it reads the operands as they stand — a caller hands it reduced ones — forces no term, and distributes no product the fold left standing, which stays one atom of its own. It neither searches nor commits anything, and one that proposes a term of its own over a view's atoms spells it through the reader ([`LinearViews::spell`]).

mod form;
pub use form::{LinearForm, Part, atom_order, canonical};

#[cfg(test)]
mod tests;

use {
    curios_algebra::{Atom, Carrier, Combination, Integral, Monomial, Operation, Summand},
    curios_core::{
        Atoms, Build, Intrinsic, Nat, Subterm, Term, int_from_linear, int_monomial, int_terms,
    },
    curios_num::{Integer, Natural},
};

/// A `Nat` or `Int` comparison as the canonical linear view reads it: the relation, and the difference of its sides.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinearView {
    pub relation: Operation,
    pub form: LinearForm,
}

/// The `Nat` or `Int` comparison `comparison` states, as its carrier, its relation and its two sides: what [`ordered`] reads, and `!=` by the negated equality it is spelled as, `xor(a == b, true)` with its operands either way round, which is what `!=` and `Bool/not` of `==` elaborate to. `None` for anything else.
fn compared(comparison: &Intrinsic) -> Option<(Carrier, Operation, [&Term; 2])> {
    let Intrinsic::BoolXor(left, right) = comparison else {
        return ordered(comparison);
    };
    let negated = match (left.as_bool(), right.as_bool()) {
        (_, Some(true)) => left,
        (Some(true), _) => right,
        _ => return None,
    };
    let Subterm::Intrinsic(negated) = &**negated else {
        return None;
    };
    match ordered(negated)? {
        (carrier, Operation::Equal, operands) => Some((carrier, Operation::Unequal, operands)),
        _ => None,
    }
}

/// A `Nat` or `Int` comparison by its own node, `<=` or `==`, as its carrier, its relation and its two sides: `<` among them as the `a + 1 <= b` it is spelled as ([`Intrinsic::nat_lt`], [`Intrinsic::int_lt`]). `None` for anything else.
pub fn ordered(comparison: &Intrinsic) -> Option<(Carrier, Operation, [&Term; 2])> {
    Some(match comparison {
        Intrinsic::NatLe(left, right) => (
            Carrier::Integral(Integral::Natural),
            Operation::AtMost,
            [left, right],
        ),
        Intrinsic::NatEql(left, right) => (
            Carrier::Integral(Integral::Natural),
            Operation::Equal,
            [left, right],
        ),
        Intrinsic::IntLe(left, right) => (
            Carrier::Integral(Integral::Integer),
            Operation::AtMost,
            [left, right],
        ),
        Intrinsic::IntEql(left, right) => (
            Carrier::Integral(Integral::Integer),
            Operation::Equal,
            [left, right],
        ),
        _ => return None,
    })
}

/// Reads views over one table of atoms, so the views it reads can be compared: a view's atoms are handles, and two handles are one atom only when one reader handed them out.
#[derive(Default)]
pub struct LinearViews {
    atoms: Atoms,
}

impl LinearViews {
    /// The view of `comparison`, when it is a `Nat` or `Int` ordering or equality — `<`, `<=`, `==` or `!=`, which is every comparison the roster builds, the last read off the negated equality it is spelled as ([`compared`]) — and `None` for anything else.
    ///
    /// **A truncated difference is the atom it is.** A fact summed with others stands inside their sum, where `a - b` is an atom whatever the fact alone would let it be read as.
    pub fn view(&mut self, comparison: &Intrinsic) -> Option<LinearView> {
        let (carrier, relation, [left, right]) = compared(comparison)?;

        let mut nonnegative = Vec::new();
        let left = side(&mut self.atoms, &mut nonnegative, carrier, left);
        let right = side(&mut self.atoms, &mut nonnegative, carrier, right);
        Some(LinearView {
            relation,
            form: LinearForm::difference(left, right, nonnegative),
        })
    }

    /// The first term `atom` was handed out for by this reader: how a caller spells an atom of a view it read.
    pub fn term(&self, atom: &Atom) -> &Term {
        self.atoms.term(atom)
    }

    /// The term a combination over this reader's atoms spells at `carrier`: each monomial the product of its atoms' terms, summed over the constant, through the carriers' own sums, so the term is in the normal form a fold leaves. `nonnegative` are the atoms read as naturals, which an `Int` spelling widens back. `None` where no term of the carrier spells it: at `Nat` a coefficient that is not positive or a negative constant, and any other carrier.
    pub fn spell(&self, carrier: Carrier, part: &Part, nonnegative: &[Atom]) -> Option<Term> {
        let zero = Integer::from(0);
        match carrier {
            Carrier::Integral(Integral::Natural) => (part.constant >= zero
                && part
                    .terms
                    .iter()
                    .all(|(coefficient, _)| *coefficient > zero))
            .then(|| self.nat_side(part)),
            Carrier::Integral(Integral::Integer) => Some(self.int_side(part, nonnegative)),
            _ => None,
        }
    }

    /// One side as a `Nat`: each monomial the product of its atoms' natural terms, summed over the side's constant.
    fn nat_side(&self, side: &Part) -> Term {
        let summands = side
            .terms
            .iter()
            .map(|(coefficient, monomial)| {
                let factor = monomial
                    .atoms()
                    .iter()
                    .map(|atom| self.atoms.term(atom).clone())
                    .reduce(|left, right| Nat::multiply(&left, &right))
                    .expect("a monomial of a view stands on an atom");
                (
                    Natural::try_from(coefficient).expect("a side's coefficients are positive"),
                    factor,
                )
            })
            .collect();
        let floor = Natural::try_from(&side.constant).expect("a side's constant is non-negative");
        Nat::from_linear(summands, floor)
    }

    /// One side as an `Int`: each monomial over its atoms, a widened natural widened back.
    fn int_side(&self, side: &Part, nonnegative: &[Atom]) -> Term {
        let monomials = side
            .terms
            .iter()
            .map(|(coefficient, monomial)| {
                let factors = monomial
                    .atoms()
                    .iter()
                    .map(|atom| {
                        let term = self.atoms.term(atom).clone();
                        match nonnegative.contains(atom) {
                            true => Term::intrinsic(Intrinsic::NatToInt(term)),
                            false => term,
                        }
                    })
                    .collect();
                (coefficient.clone(), factors)
            })
            .collect();
        int_from_linear(side.constant.clone(), monomials)
    }
}

/// One side of a comparison over `carrier`, read as a combination over ℤ, the atoms it reads as naturals added to `nonnegative`.
fn side(
    atoms: &mut Atoms,
    nonnegative: &mut Vec<Atom>,
    carrier: Carrier,
    term: &Term,
) -> Combination<Integer, ()> {
    match carrier {
        Carrier::Integral(Integral::Natural) => {
            let (floor, inner) = Nat::decompose(term);
            let summands = Nat::summands(&inner)
                .iter()
                .map(|summand| {
                    let (coefficient, factors) = Nat::monomial(summand);
                    let factors = factors
                        .iter()
                        .map(|factor| {
                            let atom = atoms.handle(factor);
                            nonnegative.push(atom.clone());
                            atom
                        })
                        .collect();
                    Summand {
                        coefficient: Integer::from(coefficient),
                        monomial: Monomial::product(factors),
                        origin: (),
                    }
                })
                .collect::<Vec<_>>();
            Combination::collect(Integer::from(floor), summands).without_zeros()
        }
        Carrier::Integral(Integral::Integer) => {
            let (constant, summands) = int_terms(term);
            let summands = summands
                .iter()
                .map(|summand| {
                    let (coefficient, factors) = int_monomial(summand);
                    let factors = factors
                        .iter()
                        .map(|factor| match &**factor {
                            Subterm::Intrinsic(Intrinsic::NatToInt(natural)) => {
                                let atom = atoms.handle(natural);
                                nonnegative.push(atom.clone());
                                atom
                            }
                            _ => atoms.handle(factor),
                        })
                        .collect();
                    Summand {
                        coefficient,
                        monomial: Monomial::product(factors),
                        origin: (),
                    }
                })
                .collect::<Vec<_>>();
            Combination::collect(constant, summands).without_zeros()
        }
        Carrier::Boolean | Carrier::Byte | Carrier::Float | Carrier::Bytes | Carrier::List => {
            unreachable!("a view is read only of a `Nat` or `Int` comparison")
        }
    }
}
