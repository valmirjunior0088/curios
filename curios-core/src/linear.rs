//! The canonical linear view of a `Nat` or `Int` comparison, and the contract of what conversion decides about one — published for procedures outside the converters, which rely on this statement rather than on reading the folds.
//!
//! # Atoms
//!
//! A view is over atoms as [`crate::atoms`] identifies them for the numeric carriers: **one atom per term as written**. A product is read as the product of its factors, each an atom; a sum's summands are the monomials. Two terms that are one atom only up to conversion — `f(x + y)` and `f(y + x)`, or one call at two universe instances — are two atoms here, which is the declining direction: a caller that holds them one hands the view operands whose atoms it has classed (`curios_analysis::Classes`), one spelling to a class.
//!
//! **The order is total.** Atoms are ordered by the rank of their projected term — its shape, then the age of each identity it holds — and two atoms of one rank by the order the view read them in; a monomial's atoms are put in that order, and a view's monomials are ordered lexicographically by their atoms. The second key is the only way a view can depend on how its sums were written, and it is reached only where two atoms share a rank, where it can order them but never merge them.
//!
//! # The view
//!
//! A comparison `a ⋈ b` is read as the difference `a - b ⋈ 0` over ℤ: every monomial once with its integer coefficient, the constant separated. A `Nat` comparison is read through the embedding ℕ → ℤ, which is a semiring homomorphism, and every one of its atoms is recorded as non-negative; an `Int` side reads a widened natural, `Int/of_nat(t)`, as the atom `t`, non-negative, so a view does not tell a natural from its image. So two comparisons of one relation whose sums differ in spelling, association, order, or the side a term was written on have one view.
//!
//! The view is read where it is asked for and rebuilds nothing: it reads the operands as they stand — a caller hands it reduced ones — forces no term, and distributes no product the fold left standing, which stays one atom of its own.
//!
//! # What conversion decides
//!
//! Conversion decides a `Nat` or `Int` comparison, in both checkers and with the context's hypotheses out of it, where one of these holds of its view — the rules `compare_nat` and `compare_int` apply, `Int`'s through the preimages of widened naturals:
//!
//! 1. **Every atom cancelled**: the constant's sign is the answer. `x + y + 2 <= y + x + 3`.
//! 2. **Every monomial of one sign over non-negative atoms**, and a constant that does not oppose them: a sum of naturals is at least its constant, so `0 < x + y + 1` is true and `x < 0` false, while `0 < x` stays open. At `Int` this holds where every atom is a widened natural.
//! 3. **A side bounded by a literal, through an operand it never exceeds, or through the sum a difference is the residual of**: `x % 7 < 7`, `x - y <= x`, `x % 8 - y <= 7` — the bounds oracle, domination, and the adjunction `a - b <= c` iff `a <= b + c` for a difference standing alone once what both sides hold cancels, strict or apart only past a positive `c`.
//! 4. **An equality whose constant the gcd of its coefficients does not divide**, which is false: `2 · x + 1 == 2 · y`.
//!
//! And between two comparisons: 5. **two comparisons whose views agree once aligned** — `<` read as the `<=` of its successor, an equality oriented by its atoms, and an equality of a sum of naturals against zero read as the order comparison clause 2 makes it — are one proposition, whichever carrier each is at: `x + 1 <= y` and `x < y`, `Int/of_nat(m) + 1 <= Int/of_nat(n)` and `m < n`, `x != 0` and `0 < x`, `x + y == 0` and `x + y <= 0`; and so are a comparison whose aligned difference holds a bare truncated difference alone and the comparison the adjunction gives it, where that is exact (`LinearViews::moved`): `x - y <= z` and `x <= y + z`, `z < x - y` and `y + z < x`, `x - y == 0` and `x <= y`, `x - y < z + 1` and `x < y + z + 1`, and `w + 1 <= w + (x - y)` and `y < x`, the summand both sides hold cancelling before the move. Otherwise both are respelled from their views before the congruence compares them ([`LinearViews::align`]).
//!
//! **It decides nothing else about a comparison whose view keeps an atom** — `x + 1 <= y`, `0 < x`, `i + 1 > 0` stay open. Each clause is a held row of `curios`'s law grid, carrier "What conversion decides about a comparison", with its complement a control beside it.
//!
//! A view is read-only: it prepares and reports, and it neither searches nor commits anything. A procedure outside the converters reads the carrier beside a view and the term behind an atom through the same reader, and never rebuilds either; one that proposes a term of its own over a view's atoms spells it through the reader too ([`LinearViews::spell`]), and what it proposes is the proposer's to have judged.

use {
    super::{
        Atoms, Intrinsic, Nat, Operands, Subterm, Term, int_from_linear, int_monomial, int_terms,
    },
    crate::{Build, Declaration},
    curios_algebra::{Atom, Carrier, Combination, LinearForm, Monomial, Operation, Part, Summand},
    curios_num::{Integer, Natural},
};

/// A `Nat` or `Int` comparison as the canonical linear view reads it: the relation, and the difference of its sides.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LinearView {
    relation: Operation,
    form: LinearForm,
}

/// Reads views over one table of atoms, so the views it reads can be compared: a view's atoms are handles, and two handles are one atom only when one reader handed them out. Two comparisons of one relation that agree in their view are one proposition.
#[derive(Default)]
pub struct LinearViews {
    atoms: Atoms,
}

impl LinearViews {
    /// The view of `comparison`, when it is a `Nat` or `Int` ordering or equality — `<`, `<=`, `==` or `!=`, which is every comparison the roster builds — and `None` for anything else.
    pub fn view(&mut self, comparison: &Intrinsic) -> Option<LinearView> {
        self.read(comparison).map(|(_, view)| view)
    }

    /// [`LinearViews::view`], beside the carrier the comparison is at, which a view does not keep: it does not tell a natural from its image. A procedure that writes a proof over the comparison needs the carrier its lemmas are stated at.
    pub fn read(&mut self, comparison: &Intrinsic) -> Option<(Carrier, LinearView)> {
        self.read_moving(comparison, true)
    }

    /// [`LinearViews::read`] with a bare difference kept as the atom it is rather than moved across (`LinearViews::moved`): how a search over facts reads every one of them, since a fact summed with others stands inside their sum, where the difference is an atom whatever the view made of the fact alone, and a fact *about* the atom — `a - b <= a`, stated for the sums it stands in — would moved state `0 <= b` and bound it by nothing. The moved reading is conversion's, which holds the two spellings one wherever a proof written at one meets the other.
    pub fn read_atomic(&mut self, comparison: &Intrinsic) -> Option<(Carrier, LinearView)> {
        self.read_moving(comparison, false)
    }

    fn read_moving(
        &mut self,
        comparison: &Intrinsic,
        moving: bool,
    ) -> Option<(Carrier, LinearView)> {
        let Declaration::Operation {
            carrier,
            operation,
            operands: Operands::Two([left, right]),
        } = comparison.algebra()
        else {
            return None;
        };
        if !matches!(carrier, Carrier::Natural | Carrier::Integer)
            || !matches!(
                operation,
                Operation::Less | Operation::AtMost | Operation::Equal | Operation::Unequal
            )
        {
            return None;
        }

        let mut nonnegative = Vec::new();
        let left = side(&mut self.atoms, &mut nonnegative, carrier, left);
        let right = side(&mut self.atoms, &mut nonnegative, carrier, right);
        let moved = match moving {
            true => self.moved(operation, &left, &right, &mut nonnegative),
            false => None,
        };
        let (relation, left, right) = match moved {
            Some(Across {
                relation,
                left,
                right,
            }) => (relation, left, right),
            None => (operation, left, right),
        };
        Some((
            carrier,
            LinearView {
                relation,
                form: LinearForm::difference(left, right, nonnegative),
            },
        ))
    }

    /// A comparison whose aligned difference holds a bare truncated difference alone, read with the difference moved across as the adjunction `a - b <= c` iff `a <= b + c` allows: the relation and the two sides as combinations over this reader's atoms, or `None` where no such difference stands alone or the move is not exact there. The sides are read as their difference, so what both sides hold cancels before the move is decided: `x + (n - x)` against `x + 1` moves `n - x` as `n - x` against `1` does, which is what lets a view be a function of the difference alone, whatever summand the two sides were written with. The difference is an atom read as a natural — at `Nat` a summand under no coefficient but one, at `Int` exactly `Int/of_nat` of one — and what stands across from it must be natural-valued — every coefficient positive over atoms read as naturals, the constant not below zero — for the comparison to be the naturals' own.
    ///
    /// **Where the move is exact.** With `D` the difference, `O` what stands across from it once the sides cancel and `k` its constant: `D <= O` always, and `O < D` always, the adjunction read at either polarity; `D < O` and `O <= D` only where `k` is at least one, since at `a < b` the difference is zero, which is below `O` or at least `O` only where `O` is positive; `D == O` and `D != O` likewise where `k` is at least one, where the difference is exact; and against the literal zero, `D == 0` is `a <= b` and `D != 0` is `b < a`, a difference being zero exactly where its subtrahend reaches its minuend. Cancelling a summand both sides hold is an equivalence over ℤ, and over ℕ, where a sum never truncates, so it moves no exactness. A difference beside another summand on its own side, a floored one, one under a coefficient, and a second bare difference across from a moved one stay atoms: `x - y <= z - w` moves the left, which stands first among the differences alone, the right then standing across with no constant. The difference's operands are read only once a move is decided, so a difference that stays an atom hands out nothing for them.
    fn moved(
        &mut self,
        relation: Operation,
        left: &Combination<Integer, ()>,
        right: &Combination<Integer, ()>,
        nonnegative: &mut Vec<Atom>,
    ) -> Option<Across> {
        let zero = Integer::from(0);
        let aligned = Combination::collect(
            left.constant.clone() - right.constant.clone(),
            left.summands
                .iter()
                .cloned()
                .chain(right.clone().negated().summands),
        )
        .without_zeros();
        // A difference left on the left side of the aligned comparison stands at one, and on the right at minus one; the left is asked first, as a written comparison's left side was.
        let candidates = [(Integer::from(1), true), (Integer::from(-1), false)]
            .into_iter()
            .flat_map(|(coefficient, lesser)| {
                aligned
                    .summands
                    .iter()
                    .enumerate()
                    .filter(move |(_, summand)| summand.coefficient == coefficient)
                    .map(move |(at, summand)| (at, summand, lesser))
            })
            .collect::<Vec<_>>();
        for (at, summand, lesser) in candidates {
            let [atom] = summand.monomial.atoms() else {
                continue;
            };
            if !nonnegative.contains(atom) {
                continue;
            }
            let Some((minuend, subtrahend)) = bare_difference(self.atoms.term(atom)) else {
                continue;
            };
            // `D + rest ⋈ 0` is `D ⋈ -rest`, and `-D + rest ⋈ 0` is `rest ⋈ D`.
            let rest = Combination {
                constant: aligned.constant.clone(),
                summands: aligned
                    .summands
                    .iter()
                    .enumerate()
                    .filter(|(other, _)| *other != at)
                    .map(|(_, summand)| summand.clone())
                    .collect(),
            };
            let across = match lesser {
                true => rest.negated(),
                false => rest,
            };
            let natural_valued = across.constant >= zero
                && across.summands.iter().all(|summand| {
                    summand.coefficient > zero
                        && summand
                            .monomial
                            .atoms()
                            .iter()
                            .all(|atom| nonnegative.contains(atom))
                });
            if !natural_valued {
                continue;
            }
            let against_zero = across.summands.is_empty() && across.constant == zero;
            let positive = across.constant >= Integer::from(1);
            let moved = match (relation, lesser) {
                (Operation::AtMost, true) | (Operation::Less, false) => Moved::Across,
                (Operation::Less, true) | (Operation::AtMost, false) if positive => Moved::Across,
                (Operation::Equal | Operation::Unequal, _) if positive => Moved::Across,
                (Operation::Equal, _) if against_zero => Moved::OperandsAtMost,
                (Operation::Unequal, _) if against_zero => Moved::OperandsBelow,
                _ => continue,
            };
            let minuend = side(&mut self.atoms, nonnegative, Carrier::Natural, &minuend);
            let subtrahend = side(&mut self.atoms, nonnegative, Carrier::Natural, &subtrahend);
            return Some(match moved {
                Moved::Across => {
                    let constant = minuend.constant.clone() - subtrahend.constant.clone();
                    let summands = minuend
                        .summands
                        .into_iter()
                        .chain(subtrahend.negated().summands);
                    let difference = Combination::collect(constant, summands).without_zeros();
                    match lesser {
                        true => Across {
                            relation,
                            left: difference,
                            right: across,
                        },
                        false => Across {
                            relation,
                            left: across,
                            right: difference,
                        },
                    }
                }
                Moved::OperandsAtMost => Across {
                    relation: Operation::AtMost,
                    left: minuend,
                    right: subtrahend,
                },
                Moved::OperandsBelow => Across {
                    relation: Operation::Less,
                    left: subtrahend,
                    right: minuend,
                },
            });
        }
        None
    }

    /// Two comparisons aligned through their views: one proposition where their views agree once aligned — `x + 1 <= y` and `x < y`, `Int/of_nat(m) < Int/of_nat(n)` and `m < n`, `i < j` and `+0 < j - i`, `x != 0` and `0 < x` — and otherwise both respelled in the one spelling their views give, so a congruence after meets aligned operands: `?n < y + 1` against `x <= y` becomes `?n <= y` against `x <= y`, which solves `?n` as `x`. `None` where either is no `Nat` or `Int` comparison.
    ///
    /// **One reading replaces three.** The successor step between `<` and `<=`, `Int`'s difference split by sign, and the pull-back of an `Int` comparison of widened naturals to `Nat` are each a case of reading both comparisons as the difference of their sides over ℤ in one canonical form.
    pub fn align(&mut self, this: &Intrinsic, that: &Intrinsic) -> Option<Aligned> {
        let (this_carrier, this) = self.read(this)?;
        let (that_carrier, that) = self.read(that)?;
        let (this_relation, this_form) = this.form.aligned(this.relation);
        let (that_relation, that_form) = that.form.aligned(that.relation);
        if this_relation == that_relation && this_form == that_form {
            return Some(Aligned::Same);
        }
        Some(Aligned::Respelled(Box::new((
            self.respell(this_carrier, this_relation, &this_form),
            self.respell(that_carrier, that_relation, &that_form),
        ))))
    }

    /// What a truth value that is `comparison` is known by, beside whether `comparison` is its negation: its view read at the polarity [`LinearForm::polarized`] chooses, over this reader's atoms, so `x < y` and `x + 1 <= y` are one reading at one polarity and `y < x + 1` that reading at the other. `None` where `comparison` is no `Nat` or `Int` comparison, or where its view is decided by its constant, which the fold answers.
    pub fn polarized(&mut self, comparison: &Intrinsic) -> Option<(Operation, LinearForm, bool)> {
        let view = self.view(comparison)?;
        if view.form.terms.is_empty() {
            return None;
        }
        Some(view.form.polarized(view.relation))
    }

    /// The first term `atom` was handed out for by this reader: how a caller spells an atom of a view it read.
    pub fn term(&self, atom: &Atom) -> &Term {
        self.atoms.term(atom)
    }

    /// The term a combination over this reader's atoms spells at `carrier`: each monomial the product of its atoms' terms, summed over the constant, through the carriers' own sums, so the term is in the normal form a fold leaves. `nonnegative` are the atoms read as naturals, which an `Int` spelling widens back. `None` where no term of the carrier spells it: at `Nat` a coefficient that is not positive or a negative constant, and any other carrier.
    pub fn spell(&self, carrier: Carrier, part: &Part, nonnegative: &[Atom]) -> Option<Term> {
        let zero = Integer::from(0);
        match carrier {
            Carrier::Natural => (part.constant >= zero
                && part
                    .terms
                    .iter()
                    .all(|(coefficient, _)| *coefficient > zero))
            .then(|| self.nat_side(part)),
            Carrier::Integer => Some(self.int_side(part, nonnegative)),
            _ => None,
        }
    }

    /// The comparison an aligned view spells: the positive part of its difference on the left, the negated negative part on the right, at the comparison's own carrier — or at `Nat` where every atom is a widened natural, which is what makes an `Int` comparison of widened naturals the `Nat` comparison of their preimages. Rebuilt through the carriers' own sums, so the operands are in the normal form a fold leaves.
    fn respell(&self, carrier: Carrier, relation: Operation, form: &LinearForm) -> Intrinsic {
        let (left, right) = form.sides();
        let every_atom_natural = form.terms.iter().all(|(_, monomial)| {
            monomial
                .atoms()
                .iter()
                .all(|atom| form.nonnegative.contains(atom))
        });
        match carrier == Carrier::Natural || every_atom_natural {
            true => {
                let (left, right) = (self.nat_side(&left), self.nat_side(&right));
                match relation {
                    Operation::AtMost => Intrinsic::NatLe(left, right),
                    Operation::Equal => Intrinsic::NatEql(left, right),
                    _ => Intrinsic::NatNeq(left, right),
                }
            }
            false => {
                let (left, right) = (
                    self.int_side(&left, &form.nonnegative),
                    self.int_side(&right, &form.nonnegative),
                );
                match relation {
                    Operation::AtMost => Intrinsic::IntLe(left, right),
                    Operation::Equal => Intrinsic::IntEql(left, right),
                    _ => Intrinsic::IntNeq(left, right),
                }
            }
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

/// What aligning two comparisons concluded.
pub enum Aligned {
    /// The two are one proposition: their aligned views agree.
    Same,
    /// The pair, each in the spelling its view gives.
    Respelled(Box<(Intrinsic, Intrinsic)>),
}

impl LinearView {
    /// The view of one comparison, read by a reader of its own — [`LinearViews::view`] for a view compared with nothing.
    pub fn of(comparison: &Intrinsic) -> Option<Self> {
        LinearViews::default().view(comparison)
    }

    /// The relation the comparison states of its difference against zero.
    pub fn relation(&self) -> Operation {
        self.relation
    }

    /// The difference of the comparison's sides.
    pub fn form(&self) -> &LinearForm {
        &self.form
    }

    /// The comparison's value where its view is a constant — the case the contract says conversion decides by the view alone; `None` where an atom is left.
    pub fn decided(&self) -> Option<bool> {
        self.form.decided(self.relation)
    }
}

/// A comparison with a bare difference read across it ([`LinearViews::moved`]): its relation, and its two sides as combinations over the reader's atoms.
struct Across {
    relation: Operation,
    left: Combination<Integer, ()>,
    right: Combination<Integer, ()>,
}

/// How a bare difference is read across its comparison ([`LinearViews::moved`]): the difference as a combination on its own side, or a comparison against zero as the order of the difference's operands.
enum Moved {
    Across,
    /// `a - b == 0`, which is `a <= b`.
    OperandsAtMost,
    /// `a - b != 0`, which is `b < a`.
    OperandsBelow,
}

/// `natural`, an atom read as a natural, as the bare truncated difference it is — the difference itself under no floor — as its minuend and subtrahend, or `None`. An `Int` side reads a widened natural as the natural's own atom ([`side`]), so one reading serves both carriers.
fn bare_difference(natural: &Term) -> Option<(Term, Term)> {
    let (floor, inner) = Nat::decompose(natural);
    match floor.is_zero() {
        true => Nat::residual(&inner),
        false => None,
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
        Carrier::Natural => {
            let (floor, inner) = Nat::decompose(term);
            let summands = Nat::summands(&inner)
                .iter()
                .map(|summand| {
                    let (coefficient, factors) = Nat::monomial(summand);
                    let factors = factors
                        .iter()
                        .map(|factor| {
                            let atom = atoms.handle(Carrier::Natural, factor);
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
        Carrier::Integer => {
            let (constant, summands) = int_terms(term);
            let summands = summands
                .iter()
                .map(|summand| {
                    let (coefficient, factors) = int_monomial(summand);
                    let factors = factors
                        .iter()
                        .map(|factor| match &**factor {
                            Subterm::Intrinsic(Intrinsic::NatToInt(natural)) => {
                                let atom = atoms.handle(Carrier::Natural, natural);
                                nonnegative.push(atom.clone());
                                atom
                            }
                            _ => atoms.handle(Carrier::Integer, factor),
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

#[cfg(test)]
mod tests;
