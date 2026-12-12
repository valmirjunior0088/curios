//! An identity between two integers, proved a step at a time: each side taken to one spelling of the polynomial it is, each move a law of `/std/ops/Semiring` or of `/std/ops/Ring` cited at `Int`, as Mathlib's `ring` proves one.
//!
//! **The spelling.** A polynomial is spelled `c₁ * m₁ + (c₂ * m₂ + (… + k))`: each monomial `mᵢ` a product of atoms nested to the right, `a * (b * c)`, its atoms in the order the writer met them; its coefficient `cᵢ` a literal that is not zero; the monomials in the order of their atoms; and the constant `k` last, `+0` included. Two sides that are one polynomial over the integers have one spelling, so the equation between them is the proof of each side's spelling, the second's turned round.
//!
//! **The moves.** Two spellings are summed a monomial at a time, by the associativity of `+` and its left commutativity, two monomials over one product of atoms joining by the distributivity of `*` on the right; a product is distributed by the two distributivities of `*`, two monomials are multiplied by its interchange of factors, and their atoms put in order by its associativity, commutativity and left commutativity; a difference is the sum with the subtrahend times `-1`. Each law is a field of `Semiring`, the difference's of `Ring`, cited through the witness the table holds at `Int` ([`cited_at`]), so the writer names no theorem of the library. Each move is carried to where it stands by `Eq/cong`, and the moves are chained by `Eq/trans`. What is left to conversion is computation: the literals folded, and the sum or the product of two widened naturals, which `Int`'s definition steps to the widened sum or product.
//!
//! **An atom** is any other term: a call, a variable, a truncated difference of naturals widened. Two atoms are one where they are one term as written, so the sides are handed in as the prover's search read them, reduced and each atom the first of its class: two that are one only up to conversion stay two, and conversion pairs no operands of a sum that are not one term, so two spellings of one atom would leave two spellings of one polynomial no equation joins.
//!
//! **The moves are written over variables.** The proof they stand in is written over a variable for each leaf of the sides it relates — each term the spelling reads as it stands, a natural's under a widening at `Nat` — and the function of the variables is applied to the leaves once ([`Leaves`]), so the leaves are taken apart here, as the spelling takes the sides apart, and the proof writer says why (`proof.rs`).

use {
    super::{Respelling, cited_at, citing, global},
    crate::Context,
    curios_algebra::Carrier,
    curios_common::{
        ConceptField, EqualitySyntax, Plicity, RingSyntax, SemiringSyntax, SyntaxName, recurse,
    },
    curios_core::{Build, Free, Global, Intrinsic, Nat, Subterm, Term},
    curios_num::Integer,
    curios_surface::{Lowered, embed},
    std::cmp::Ordering,
};

/// A proof of `left = right` at `type_`, or none where the two are one by computation, which no step need show.
#[derive(Clone)]
pub struct Equation {
    pub type_: Term,
    pub left: Term,
    pub right: Term,
    pub proof: Option<Lowered>,
}

/// A polynomial as it is spelled: its monomials in order, then its constant.
#[derive(Clone)]
struct Polynomial {
    monomials: Vec<Scaled>,
    constant: Integer,
}

/// A monomial: a product of atoms, each an index into the writer's table in the order the table holds them, under a coefficient that is not zero.
#[derive(Clone)]
struct Scaled {
    coefficient: Integer,
    atoms: Vec<usize>,
}

/// What the moves are written over: the laws they cite, and the atoms met so far, in the order met, which is the order a monomial's atoms and a sum's monomials are spelled in.
pub struct Moves {
    equality: EqualitySyntax,
    semiring: SemiringSyntax,
    /// `Int`'s witness of the concept `semiring`'s laws are fields of, which each is cited through.
    semiring_witness: Global,
    ring: RingSyntax,
    /// `Int`'s witness of the concept `ring`'s law is a field of.
    ring_witness: Global,
    atoms: Vec<Term>,
}

impl Moves {
    /// The moves, where `Int`'s witnesses of the concepts their laws are fields of are in scope ([`citing`]).
    pub fn new(context: &Context) -> Option<Self> {
        let syntax = context.syntax();
        let (semiring, ring) = (syntax.entailment.semiring, syntax.entailment.ring);
        Some(Moves {
            equality: syntax.equality,
            semiring,
            semiring_witness: citing(context, semiring.concept(), Carrier::Integer)?,
            ring,
            ring_witness: citing(context, ring.concept(), Carrier::Integer)?,
            atoms: Vec::new(),
        })
    }

    /// Every name a move may apply: the equality's, and the concepts its laws are fields of.
    pub fn names(context: &Context) -> Vec<SyntaxName> {
        let syntax = context.syntax();
        let (equality, entailment) = (syntax.equality, syntax.entailment);
        vec![
            equality.sym,
            equality.trans,
            equality.cong,
            equality.cong2,
            entailment.semiring.concept(),
            entailment.ring.concept(),
        ]
    }

    /// `left = right` at `Int`, proved where the two are one polynomial: each taken to its spelling, the second's equation turned round.
    pub fn equate(&mut self, context: &mut Context, left: &Term, right: &Term) -> Equation {
        let (_, first) = self.spell(context, left);
        let (_, second) = self.spell(context, right);
        let second = self.sym(second);
        self.trans(first, second)
    }

    /// `term` at `Int` taken to its spelling: the equation from it to the spelling.
    pub fn spelled(&mut self, context: &mut Context, term: &Term) -> Equation {
        self.spell(context, term).1
    }

    fn spell(&mut self, context: &mut Context, term: &Term) -> (Polynomial, Equation) {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return self.atom(term);
        };
        match intrinsic {
            Intrinsic::Int(value) => (
                Polynomial::constant(value.clone()),
                computed(term.clone(), term.clone()),
            ),
            Intrinsic::IntAdd(left, right) => {
                let (first, by_first) = recurse(|| self.spell(context, left));
                let (second, by_second) = recurse(|| self.spell(context, right));
                let operands = self.both(context, plus, by_first, by_second);
                let (sum, summed) = self.add(context, &first, &second);
                (sum, self.trans(operands, summed))
            }
            Intrinsic::IntMul(left, right) => {
                let (first, by_first) = recurse(|| self.spell(context, left));
                let (second, by_second) = recurse(|| self.spell(context, right));
                let operands = self.both(context, times, by_first, by_second);
                let (product, multiplied) = self.multiply(context, &first, &second);
                (product, self.trans(operands, multiplied))
            }
            Intrinsic::IntSub(left, right) => {
                let negated = plus(left.clone(), times(int(-1), right.clone()));
                let step = law(
                    self.ring_witness,
                    self.ring.sub_eq,
                    [embed(left), embed(right)],
                    term.clone(),
                    negated.clone(),
                );
                let (difference, rest) = recurse(|| self.spell(context, &negated));
                (difference, self.trans(step, rest))
            }
            Intrinsic::NatToInt(natural) => match widened(natural) {
                Some(Widened::Literal(value)) => (
                    Polynomial::constant(value.clone()),
                    computed(term.clone(), int(value)),
                ),
                // `Int`'s sum and product of two widened naturals step to the widened sum and product, so the spelling of each operand widened is the sum's.
                Some(Widened::Spread(spread)) => {
                    let step = computed(term.clone(), spread.clone());
                    let (spelling, rest) = recurse(|| self.spell(context, &spread));
                    (spelling, self.trans(step, rest))
                }
                None => self.atom(term),
            },
            _ => self.atom(term),
        }
    }

    /// `term` as an atom: `+1 * term + +0`, from `term * +1 = term`, `+1 * term = term * +1` and `+1 * term + +0 = +1 * term` turned round.
    fn atom(&mut self, term: &Term) -> (Polynomial, Equation) {
        let index = match self.atoms.iter().position(|atom| atom == term) {
            Some(index) => index,
            None => {
                self.atoms.push(term.clone());
                self.atoms.len() - 1
            }
        };
        let one = int(1);
        let scaled = times(one.clone(), term.clone());
        let unpadded = law(
            self.semiring_witness,
            self.semiring.add_zero,
            [embed(&scaled)],
            plus(scaled.clone(), int(0)),
            scaled.clone(),
        );
        let turned = law(
            self.semiring_witness,
            self.semiring.mul_comm,
            [embed(&one), embed(term)],
            scaled,
            times(term.clone(), one.clone()),
        );
        let unit = law(
            self.semiring_witness,
            self.semiring.mul_one,
            [embed(term)],
            times(term.clone(), one),
            term.clone(),
        );
        let units = self.trans(turned, unit);
        let units = self.trans(unpadded, units);
        let spelling = Polynomial {
            monomials: vec![Scaled {
                coefficient: Integer::from(1),
                atoms: vec![index],
            }],
            constant: Integer::from(0),
        };
        (spelling, self.sym(units))
    }

    /// `first + second`, two spellings, taken to the spelling of their sum: the first's monomials moved out of the sum one at a time by associativity, each placed in the second's by [`Self::insert`].
    fn add(
        &mut self,
        context: &mut Context,
        first: &Polynomial,
        second: &Polynomial,
    ) -> (Polynomial, Equation) {
        let Some((head, rest)) = first.split_first() else {
            return self.add_constant(context, &first.constant, second);
        };
        let (head_term, rest_term, second_term) =
            (self.scaled_term(head), self.term(&rest), self.term(second));
        let moved = law(
            self.semiring_witness,
            self.semiring.add_assoc,
            [embed(&head_term), embed(&rest_term), embed(&second_term)],
            plus(
                plus(head_term.clone(), rest_term.clone()),
                second_term.clone(),
            ),
            plus(head_term.clone(), plus(rest_term, second_term)),
        );
        let (merged, inner) = recurse(|| self.add(context, &rest, second));
        let carried = self.under(context, |hole| plus(head_term.clone(), hole), inner);
        let (inserted, placed) = recurse(|| self.insert(context, head, &merged));
        let rest = self.trans(carried, placed);
        (inserted, self.trans(moved, rest))
    }

    /// `constant + spelling` taken to a spelling: the constant moved past each monomial by left commutativity to the spelling's own, where the two fold.
    fn add_constant(
        &mut self,
        context: &mut Context,
        constant: &Integer,
        spelling: &Polynomial,
    ) -> (Polynomial, Equation) {
        let (constant_term, spelling_term) = (int(constant.clone()), self.term(spelling));
        let sum = plus(constant_term.clone(), spelling_term.clone());
        let Some((head, rest)) = spelling.split_first() else {
            let folded = constant.clone() + spelling.constant.clone();
            return (
                Polynomial::constant(folded.clone()),
                computed(sum, int(folded)),
            );
        };
        if constant.is_zero() {
            let dropped = law(
                self.semiring_witness,
                self.semiring.add_zero_l,
                [embed(&spelling_term)],
                sum,
                spelling_term,
            );
            return (spelling.clone(), dropped);
        }
        let (head_term, rest_term) = (self.scaled_term(head), self.term(&rest));
        let moved = law(
            self.semiring_witness,
            self.semiring.add_left_comm,
            [embed(&constant_term), embed(&head_term), embed(&rest_term)],
            sum,
            plus(head_term.clone(), plus(constant_term, rest_term)),
        );
        let (added, inner) = recurse(|| self.add_constant(context, constant, &rest));
        let carried = self.under(context, |hole| plus(head_term.clone(), hole), inner);
        (added.after(head.clone()), self.trans(moved, carried))
    }

    /// `scaled + spelling` taken to a spelling: the monomial moved past each that comes before it by left commutativity, and joined with one over the same atoms by distributivity, both dropped where their coefficients cancel.
    fn insert(
        &mut self,
        context: &mut Context,
        scaled: &Scaled,
        spelling: &Polynomial,
    ) -> (Polynomial, Equation) {
        let (scaled_term, spelling_term) = (self.scaled_term(scaled), self.term(spelling));
        let sum = plus(scaled_term.clone(), spelling_term);
        let Some((head, rest)) = spelling.split_first() else {
            return (
                spelling.clone().after(scaled.clone()),
                computed(sum.clone(), sum),
            );
        };
        let (head_term, rest_term) = (self.scaled_term(head), self.term(&rest));
        match scaled.atoms.cmp(&head.atoms) {
            Ordering::Less => (
                spelling.clone().after(scaled.clone()),
                computed(sum.clone(), sum),
            ),
            Ordering::Greater => {
                let moved = law(
                    self.semiring_witness,
                    self.semiring.add_left_comm,
                    [embed(&scaled_term), embed(&head_term), embed(&rest_term)],
                    sum,
                    plus(head_term.clone(), plus(scaled_term, rest_term)),
                );
                let (inserted, inner) = recurse(|| self.insert(context, scaled, &rest));
                let carried = self.under(context, |hole| plus(head_term.clone(), hole), inner);
                (inserted.after(head.clone()), self.trans(moved, carried))
            }
            Ordering::Equal => {
                let atoms = self.atoms_term(&scaled.atoms);
                let coefficient = scaled.coefficient.clone() + head.coefficient.clone();
                let joined = law(
                    self.semiring_witness,
                    self.semiring.add_assoc,
                    [embed(&scaled_term), embed(&head_term), embed(&rest_term)],
                    plus(
                        plus(scaled_term.clone(), head_term.clone()),
                        rest_term.clone(),
                    ),
                    sum,
                );
                let joined = self.sym(joined);
                // `(a + b) * m = a * m + b * m` turned round, its sum of literals spelled folded.
                let collected = law(
                    self.semiring_witness,
                    self.semiring.distrib_r,
                    [
                        embed(&int(scaled.coefficient.clone())),
                        embed(&int(head.coefficient.clone())),
                        embed(&atoms),
                    ],
                    times(int(coefficient.clone()), atoms.clone()),
                    plus(scaled_term, head_term),
                );
                let collected = self.sym(collected);
                let collected =
                    self.under(context, |hole| plus(hole, rest_term.clone()), collected);
                let joined = self.trans(joined, collected);
                if !coefficient.is_zero() {
                    let joined_head = Scaled {
                        coefficient,
                        atoms: scaled.atoms.clone(),
                    };
                    return (rest.after(joined_head), joined);
                }
                let vanished = self.zero_times(&atoms);
                let vanished = self.under(context, |hole| plus(hole, rest_term.clone()), vanished);
                let dropped = law(
                    self.semiring_witness,
                    self.semiring.add_zero_l,
                    [embed(&rest_term)],
                    plus(int(0), rest_term.clone()),
                    rest_term,
                );
                let dropped = self.trans(vanished, dropped);
                (rest, self.trans(joined, dropped))
            }
        }
    }

    /// `first * second`, two spellings, taken to the spelling of their product: the first's monomials distributed over the second one at a time, each product summed into the rest's.
    fn multiply(
        &mut self,
        context: &mut Context,
        first: &Polynomial,
        second: &Polynomial,
    ) -> (Polynomial, Equation) {
        let Some((head, rest)) = first.split_first() else {
            return self.scale(context, &first.constant, second);
        };
        let (head_term, rest_term, second_term) =
            (self.scaled_term(head), self.term(&rest), self.term(second));
        let spread = law(
            self.semiring_witness,
            self.semiring.distrib_r,
            [embed(&head_term), embed(&rest_term), embed(&second_term)],
            times(
                plus(head_term.clone(), rest_term.clone()),
                second_term.clone(),
            ),
            plus(
                times(head_term, second_term.clone()),
                times(rest_term, second_term),
            ),
        );
        let (by_head, headed) = recurse(|| self.times_scaled(context, head, second));
        let (by_rest, rested) = recurse(|| self.multiply(context, &rest, second));
        let parts = self.both(context, plus, headed, rested);
        let (product, summed) = self.add(context, &by_head, &by_rest);
        let rest = self.trans(parts, summed);
        (product, self.trans(spread, rest))
    }

    /// `constant * spelling` taken to a spelling: distributed over each monomial on the left, the constant joining each coefficient by associativity.
    fn scale(
        &mut self,
        context: &mut Context,
        constant: &Integer,
        spelling: &Polynomial,
    ) -> (Polynomial, Equation) {
        let (constant_term, spelling_term) = (int(constant.clone()), self.term(spelling));
        if constant.is_zero() {
            return (
                Polynomial::constant(Integer::from(0)),
                self.zero_times(&spelling_term),
            );
        }
        let product = times(constant_term.clone(), spelling_term);
        let Some((head, rest)) = spelling.split_first() else {
            let folded = constant.clone() * spelling.constant.clone();
            return (
                Polynomial::constant(folded.clone()),
                computed(product, int(folded)),
            );
        };
        let (head_term, rest_term) = (self.scaled_term(head), self.term(&rest));
        let spread = law(
            self.semiring_witness,
            self.semiring.distrib_l,
            [embed(&constant_term), embed(&head_term), embed(&rest_term)],
            product,
            plus(
                times(constant_term.clone(), head_term.clone()),
                times(constant_term.clone(), rest_term),
            ),
        );
        let atoms = self.atoms_term(&head.atoms);
        let coefficient = constant.clone() * head.coefficient.clone();
        // `(k * c) * m = k * (c * m)` turned round, its product of literals spelled folded.
        let regrouped = law(
            self.semiring_witness,
            self.semiring.mul_assoc,
            [
                embed(&constant_term),
                embed(&int(head.coefficient.clone())),
                embed(&atoms),
            ],
            times(int(coefficient.clone()), atoms),
            times(constant_term, head_term),
        );
        let regrouped = self.sym(regrouped);
        let (scaled, inner) = recurse(|| self.scale(context, constant, &rest));
        let parts = self.both(context, plus, regrouped, inner);
        let head = Scaled {
            coefficient,
            atoms: head.atoms.clone(),
        };
        (scaled.after(head), self.trans(spread, parts))
    }

    /// `scaled * spelling` taken to a spelling: distributed over each monomial on the left, each product of two monomials summed into the rest's.
    fn times_scaled(
        &mut self,
        context: &mut Context,
        scaled: &Scaled,
        spelling: &Polynomial,
    ) -> (Polynomial, Equation) {
        let (scaled_term, spelling_term) = (self.scaled_term(scaled), self.term(spelling));
        let product = times(scaled_term.clone(), spelling_term.clone());
        let Some((head, rest)) = spelling.split_first() else {
            if spelling.constant.is_zero() {
                let vanished = law(
                    self.semiring_witness,
                    self.semiring.mul_zero,
                    [embed(&scaled_term)],
                    product,
                    int(0),
                );
                return (Polynomial::constant(Integer::from(0)), vanished);
            }
            // `m * k = k * m`, `k * (c * a) = (k * c) * a` and `x = x + +0`.
            let constant_term = int(spelling.constant.clone());
            let atoms = self.atoms_term(&scaled.atoms);
            let coefficient = spelling.constant.clone() * scaled.coefficient.clone();
            let folded = times(int(coefficient.clone()), atoms.clone());
            let turned = law(
                self.semiring_witness,
                self.semiring.mul_comm,
                [embed(&scaled_term), embed(&constant_term)],
                product,
                times(constant_term.clone(), scaled_term),
            );
            let regrouped = law(
                self.semiring_witness,
                self.semiring.mul_assoc,
                [
                    embed(&constant_term),
                    embed(&int(scaled.coefficient.clone())),
                    embed(&atoms),
                ],
                folded.clone(),
                times(constant_term, times(int(scaled.coefficient.clone()), atoms)),
            );
            let regrouped = self.sym(regrouped);
            let padded = law(
                self.semiring_witness,
                self.semiring.add_zero,
                [embed(&folded)],
                plus(folded.clone(), int(0)),
                folded,
            );
            let padded = self.sym(padded);
            let rest = self.trans(regrouped, padded);
            let spelling = Polynomial {
                monomials: vec![Scaled {
                    coefficient,
                    atoms: scaled.atoms.clone(),
                }],
                constant: Integer::from(0),
            };
            return (spelling, self.trans(turned, rest));
        };
        let (head_term, rest_term) = (self.scaled_term(head), self.term(&rest));
        let spread = law(
            self.semiring_witness,
            self.semiring.distrib_l,
            [embed(&scaled_term), embed(&head_term), embed(&rest_term)],
            product,
            plus(
                times(scaled_term.clone(), head_term.clone()),
                times(scaled_term, rest_term),
            ),
        );
        let (joined, by_head) = self.scaled_times(context, scaled, head);
        let (by_rest, rested) = recurse(|| self.times_scaled(context, scaled, &rest));
        let parts = self.both(context, plus, by_head, rested);
        let (product, placed) = recurse(|| self.insert(context, &joined, &by_rest));
        let rest = self.trans(parts, placed);
        (product, self.trans(spread, rest))
    }

    /// `first * second`, two monomials, as one: `(a * m) * (b * n) = (a * b) * (m * n)` by the interchange of factors, the product of literals spelled folded, and the atoms put in order.
    fn scaled_times(
        &mut self,
        context: &mut Context,
        first: &Scaled,
        second: &Scaled,
    ) -> (Scaled, Equation) {
        let (first_atoms, second_atoms) = (
            self.atoms_term(&first.atoms),
            self.atoms_term(&second.atoms),
        );
        let coefficient = first.coefficient.clone() * second.coefficient.clone();
        let (first_coefficient, second_coefficient) = (
            int(first.coefficient.clone()),
            int(second.coefficient.clone()),
        );
        let swapped = law(
            self.semiring_witness,
            self.semiring.interchange,
            [
                embed(&first_coefficient),
                embed(&first_atoms),
                embed(&second_coefficient),
                embed(&second_atoms),
            ],
            times(
                times(first_coefficient.clone(), first_atoms.clone()),
                times(second_coefficient.clone(), second_atoms.clone()),
            ),
            times(int(coefficient.clone()), times(first_atoms, second_atoms)),
        );
        let (atoms, ordered) = self.atoms_times(context, &first.atoms, &second.atoms);
        let folded = int(coefficient.clone());
        let carried = self.under(context, |hole| times(folded.clone(), hole), ordered);
        let scaled = Scaled { coefficient, atoms };
        (scaled, self.trans(swapped, carried))
    }

    /// `first * second`, two products of atoms in order, as one in order: the first's atoms moved out by associativity and each placed by [`Self::insert_atom`].
    fn atoms_times(
        &mut self,
        context: &mut Context,
        first: &[usize],
        second: &[usize],
    ) -> (Vec<usize>, Equation) {
        let Some((&head, rest)) = first.split_first() else {
            unreachable!("a monomial is a product of at least one atom");
        };
        if rest.is_empty() {
            return self.insert_atom(context, head, second);
        }
        let (head_term, rest_term, second_term) = (
            self.atoms[head].clone(),
            self.atoms_term(rest),
            self.atoms_term(second),
        );
        let moved = law(
            self.semiring_witness,
            self.semiring.mul_assoc,
            [embed(&head_term), embed(&rest_term), embed(&second_term)],
            times(
                times(head_term.clone(), rest_term.clone()),
                second_term.clone(),
            ),
            times(head_term.clone(), times(rest_term, second_term)),
        );
        let (multiplied, inner) = recurse(|| self.atoms_times(context, rest, second));
        let carried = self.under(context, |hole| times(head_term.clone(), hole), inner);
        let (atoms, placed) = recurse(|| self.insert_atom(context, head, &multiplied));
        let rest = self.trans(carried, placed);
        (atoms, self.trans(moved, rest))
    }

    /// `atom * atoms`, a product of atoms in order, as one in order: the atom moved past each that comes before it by left commutativity, or by commutativity past the last.
    fn insert_atom(
        &mut self,
        context: &mut Context,
        atom: usize,
        atoms: &[usize],
    ) -> (Vec<usize>, Equation) {
        let (atom_term, atoms_term) = (self.atoms[atom].clone(), self.atoms_term(atoms));
        let product = times(atom_term.clone(), atoms_term.clone());
        let Some((&head, rest)) = atoms.split_first() else {
            unreachable!("a monomial is a product of at least one atom");
        };
        if atom <= head {
            let ordered = [atom].into_iter().chain(atoms.iter().copied()).collect();
            return (ordered, computed(product.clone(), product));
        }
        let head_term = self.atoms[head].clone();
        if rest.is_empty() {
            let turned = law(
                self.semiring_witness,
                self.semiring.mul_comm,
                [embed(&atom_term), embed(&head_term)],
                product,
                times(head_term, atom_term),
            );
            return (vec![head, atom], turned);
        }
        let rest_term = self.atoms_term(rest);
        let moved = law(
            self.semiring_witness,
            self.semiring.mul_left_comm,
            [embed(&atom_term), embed(&head_term), embed(&rest_term)],
            product,
            times(head_term.clone(), times(atom_term, rest_term)),
        );
        let (placed, inner) = recurse(|| self.insert_atom(context, atom, rest));
        let carried = self.under(context, |hole| times(head_term.clone(), hole), inner);
        let ordered = [head].into_iter().chain(placed).collect();
        (ordered, self.trans(moved, carried))
    }

    /// `+0 * term = +0`, as `+0 * term = term * +0` and `term * +0 = +0`.
    fn zero_times(&mut self, term: &Term) -> Equation {
        let zero = int(0);
        let turned = law(
            self.semiring_witness,
            self.semiring.mul_comm,
            [embed(&zero), embed(term)],
            times(zero.clone(), term.clone()),
            times(term.clone(), zero.clone()),
        );
        let vanished = law(
            self.semiring_witness,
            self.semiring.mul_zero,
            [embed(term)],
            times(term.clone(), zero.clone()),
            zero,
        );
        self.trans(turned, vanished)
    }

    /// `first`, then `second`: `Eq/trans` where both are steps.
    pub fn trans(&self, first: Equation, second: Equation) -> Equation {
        let proof = match (first.proof, second.proof) {
            (None, proof) | (proof, None) => proof,
            (Some(first_proof), Some(second_proof)) => Some(Lowered::apply_marked(
                global(self.equality.trans),
                [
                    (Plicity::Implicit, embed(&first.type_)),
                    (Plicity::Implicit, embed(&first.left)),
                    (Plicity::Implicit, embed(&first.right)),
                    (Plicity::Implicit, embed(&second.right)),
                    (Plicity::Explicit, first_proof),
                    (Plicity::Explicit, second_proof),
                ],
            )),
        };
        Equation {
            type_: first.type_,
            left: first.left,
            right: second.right,
            proof,
        }
    }

    /// `equation` turned round: `Eq/sym` where it is a step.
    pub fn sym(&self, equation: Equation) -> Equation {
        let proof = equation.proof.map(|proof| {
            Lowered::apply_marked(
                global(self.equality.sym),
                [
                    (Plicity::Implicit, embed(&equation.type_)),
                    (Plicity::Implicit, embed(&equation.left)),
                    (Plicity::Implicit, embed(&equation.right)),
                    (Plicity::Explicit, proof),
                ],
            )
        });
        Equation {
            type_: equation.type_,
            left: equation.right,
            right: equation.left,
            proof,
        }
    }

    /// `equation` carried into `hole` at `Int`: `hole(left) = hole(right)` by `Eq/cong`.
    fn under(
        &self,
        context: &mut Context,
        hole: impl Fn(Term) -> Term,
        equation: Equation,
    ) -> Equation {
        self.under_at(context, &int_type(), hole, equation)
    }

    /// `equation` carried into `hole`, whose values are at `codomain`: `hole(left) = hole(right)` by `Eq/cong`.
    pub fn under_at(
        &self,
        context: &mut Context,
        codomain: &Term,
        hole: impl Fn(Term) -> Term,
        equation: Equation,
    ) -> Equation {
        let (left, right) = (hole(equation.left.clone()), hole(equation.right.clone()));
        let proof = equation.proof.map(|proof| {
            self.congruence(
                context,
                codomain,
                &hole,
                (&equation.left, &equation.right),
                proof,
            )
        });
        Equation {
            type_: codomain.clone(),
            left,
            right,
            proof,
        }
    }

    /// `Eq/cong` of `proof`, an equation between `sides` at `Int`, under `hole`: `hole` as a function of one binder.
    fn congruence(
        &self,
        context: &mut Context,
        codomain: &Term,
        hole: impl Fn(Term) -> Term,
        sides: (&Term, &Term),
        proof: Lowered,
    ) -> Lowered {
        let binder = context.fresh(None);
        let function = Term::func([(binder, int_type())], hole(Term::free_var(&binder)));
        Lowered::apply_marked(
            global(self.equality.cong),
            [
                (Plicity::Implicit, embed(&int_type())),
                (Plicity::Implicit, embed(codomain)),
                (Plicity::Implicit, embed(sides.0)),
                (Plicity::Implicit, embed(sides.1)),
                (Plicity::Explicit, embed(&function)),
                (Plicity::Explicit, proof),
            ],
        )
    }

    /// `operation(first.left, second.left) = operation(first.right, second.right)` at `Int`: by `Eq/cong2` where both are steps, by `Eq/cong` where one is, and by computation where neither is.
    fn both(
        &self,
        context: &mut Context,
        operation: fn(Term, Term) -> Term,
        first: Equation,
        second: Equation,
    ) -> Equation {
        let left = operation(first.left.clone(), second.left.clone());
        let right = operation(first.right.clone(), second.right.clone());
        let proof = match (first.proof, second.proof) {
            (None, None) => None,
            // The side that is no step is one with itself by computation, so it is held fixed as written on the left.
            (None, Some(proof)) => {
                let fixed = first.left;
                Some(self.congruence(
                    context,
                    &int_type(),
                    |hole| operation(fixed.clone(), hole),
                    (&second.left, &second.right),
                    proof,
                ))
            }
            (Some(proof), None) => {
                let fixed = second.left;
                Some(self.congruence(
                    context,
                    &int_type(),
                    |hole| operation(hole, fixed.clone()),
                    (&first.left, &first.right),
                    proof,
                ))
            }
            (Some(first_proof), Some(second_proof)) => {
                let (this, that) = (context.fresh(None), context.fresh(None));
                let function = Term::func(
                    [(this, int_type()), (that, int_type())],
                    operation(Term::free_var(&this), Term::free_var(&that)),
                );
                let int = embed(&int_type());
                Some(Lowered::apply_marked(
                    global(self.equality.cong2),
                    [
                        (Plicity::Implicit, int.clone()),
                        (Plicity::Implicit, int.clone()),
                        (Plicity::Implicit, int),
                        (Plicity::Implicit, embed(&first.left)),
                        (Plicity::Implicit, embed(&first.right)),
                        (Plicity::Implicit, embed(&second.left)),
                        (Plicity::Implicit, embed(&second.right)),
                        (Plicity::Explicit, embed(&function)),
                        (Plicity::Explicit, first_proof),
                        (Plicity::Explicit, second_proof),
                    ],
                ))
            }
        };
        Equation {
            type_: int_type(),
            left,
            right,
            proof,
        }
    }

    /// The term `spelling` stands for.
    fn term(&self, spelling: &Polynomial) -> Term {
        spelling
            .monomials
            .iter()
            .rev()
            .fold(int(spelling.constant.clone()), |rest, scaled| {
                plus(self.scaled_term(scaled), rest)
            })
    }

    /// `c * (a * (b * …))`.
    fn scaled_term(&self, scaled: &Scaled) -> Term {
        times(
            int(scaled.coefficient.clone()),
            self.atoms_term(&scaled.atoms),
        )
    }

    /// `a * (b * …)`.
    fn atoms_term(&self, atoms: &[usize]) -> Term {
        let Some((&last, before)) = atoms.split_last() else {
            unreachable!("a monomial is a product of at least one atom");
        };
        before
            .iter()
            .rev()
            .fold(self.atoms[last].clone(), |rest, &atom| {
                times(self.atoms[atom].clone(), rest)
            })
    }
}

/// What a proof is written over: each leaf of the sides it relates, beside the variable put for it and its carrier's type, in the order met, and each hypothesis put for a proof. A leaf met twice as one term as written is put for one variable.
#[derive(Default)]
pub struct Leaves {
    met: Vec<(Term, Free, Term)>,
    hypotheses: Vec<Hypothesis>,
}

/// A proof a written proof is a function of: the variable put for it, its type over the leaves' variables, and the proof put back for it.
struct Hypothesis {
    variable: Free,
    type_: Lowered,
    proof: Lowered,
}

impl Leaves {
    /// `term` at `carrier`, a sum's, each leaf put for its variable ([`Leaves::natural`], [`Leaves::integer`]).
    pub fn at(&mut self, context: &mut Context, carrier: Carrier, term: &Term) -> Term {
        match carrier {
            Carrier::Natural => self.natural(context, term),
            _ => self.integer(context, term),
        }
    }

    /// The variable put for `proof`, a proof of `type_`, which is written over the leaves' variables.
    pub fn hypothesis(&mut self, context: &mut Context, type_: Lowered, proof: Lowered) -> Lowered {
        let variable = context.fresh(None);
        self.hypotheses.push(Hypothesis {
            variable,
            type_,
            proof,
        });
        Lowered::free_var(&variable)
    }

    /// `body`, written over the variables, as the function of them applied once to the leaves and then to the hypotheses' proofs, each written through `respelling`: a leaf and a proof are readings, each reduct in them written as the operand stated beside it, and the body and the binders' types, over the variables, hold none.
    pub fn over(self, body: Lowered, respelling: &Respelling) -> Lowered {
        if self.met.is_empty() && self.hypotheses.is_empty() {
            return body;
        }
        let leaves = self.met.into_iter().map(|(leaf, variable, type_)| {
            ((variable, embed(&type_)), embed(&respelling.write(&leaf)))
        });
        let hypotheses = self.hypotheses.into_iter().map(|hypothesis| {
            let proof = hypothesis
                .proof
                .map_core(|operand| embed(&respelling.write(operand)));
            ((hypothesis.variable, hypothesis.type_), proof)
        });
        let (binders, arguments): (Vec<_>, Vec<_>) = leaves.chain(hypotheses).unzip();
        Lowered::apply(Lowered::func(binders, body), arguments)
    }

    /// `term` at `Int`, each leaf put for its variable, through what [`Moves::spell`] takes apart.
    fn integer(&mut self, context: &mut Context, term: &Term) -> Term {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return self.leaf(context, term, int_type());
        };
        match intrinsic {
            Intrinsic::Int(_) => term.clone(),
            Intrinsic::IntAdd(left, right) => plus(
                recurse(|| self.integer(context, left)),
                recurse(|| self.integer(context, right)),
            ),
            Intrinsic::IntMul(left, right) => times(
                recurse(|| self.integer(context, left)),
                recurse(|| self.integer(context, right)),
            ),
            Intrinsic::IntSub(left, right) => Term::intrinsic(Intrinsic::IntSub(
                recurse(|| self.integer(context, left)),
                recurse(|| self.integer(context, right)),
            )),
            Intrinsic::NatToInt(natural) => Term::intrinsic(Intrinsic::NatToInt(recurse(|| {
                self.natural(context, natural)
            }))),
            _ => self.leaf(context, term, int_type()),
        }
    }

    /// `term` at `Nat`, each leaf put for its variable, through what [`widened`] takes apart.
    fn natural(&mut self, context: &mut Context, term: &Term) -> Term {
        let Subterm::Intrinsic(intrinsic) = &**term else {
            return self.leaf(context, term, nat_type());
        };
        match intrinsic {
            Intrinsic::Nat(Nat::Succ(floor, inner))
                if !matches!(&**inner, Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero))) =>
            {
                Term::intrinsic(Intrinsic::Nat(Nat::Succ(
                    floor.clone(),
                    recurse(|| self.natural(context, inner)),
                )))
            }
            Intrinsic::Nat(_) => term.clone(),
            Intrinsic::NatAdd(left, right) => Term::intrinsic(Intrinsic::NatAdd(
                recurse(|| self.natural(context, left)),
                recurse(|| self.natural(context, right)),
            )),
            Intrinsic::NatMul(left, right) => Term::intrinsic(Intrinsic::NatMul(
                recurse(|| self.natural(context, left)),
                recurse(|| self.natural(context, right)),
            )),
            _ => self.leaf(context, term, nat_type()),
        }
    }

    /// The variable put for `term`, a leaf at `type_`.
    fn leaf(&mut self, context: &mut Context, term: &Term, type_: Term) -> Term {
        if let Some((_, variable, _)) = self.met.iter().find(|(leaf, _, _)| leaf == term) {
            return Term::free_var(variable);
        }
        let variable = context.fresh(None);
        self.met.push((term.clone(), variable, type_));
        Term::free_var(&variable)
    }
}

impl Polynomial {
    fn constant(value: Integer) -> Self {
        Polynomial {
            monomials: Vec::new(),
            constant: value,
        }
    }

    /// Its first monomial, and the spelling of the rest.
    fn split_first(&self) -> Option<(&Scaled, Polynomial)> {
        let (head, rest) = self.monomials.split_first()?;
        Some((
            head,
            Polynomial {
                monomials: rest.to_vec(),
                constant: self.constant.clone(),
            },
        ))
    }

    /// `head` put before this spelling's monomials.
    fn after(mut self, head: Scaled) -> Self {
        self.monomials.insert(0, head);
        self
    }
}

/// A widened natural `Int`'s definition takes apart: a literal, or the sum or the product of its operands widened.
enum Widened {
    Literal(Integer),
    Spread(Term),
}

fn widened(natural: &Term) -> Option<Widened> {
    let Subterm::Intrinsic(intrinsic) = &**natural else {
        return None;
    };
    let widen = |term: &Term| Term::intrinsic(Intrinsic::NatToInt(term.clone()));
    match intrinsic {
        Intrinsic::Nat(nat) => Some(match nat.to_natural() {
            Some(value) => Widened::Literal(Integer::from(value)),
            None => match nat {
                // `x + k` is spelled as `k` successors over `x`.
                Nat::Succ(floor, inner) => Widened::Spread(plus(
                    widen(inner),
                    widen(&Term::intrinsic(Intrinsic::Nat(Nat::new(floor.clone())))),
                )),
                Nat::Zero => Widened::Literal(Integer::from(0)),
            },
        }),
        Intrinsic::NatAdd(left, right) => Some(Widened::Spread(plus(widen(left), widen(right)))),
        Intrinsic::NatMul(left, right) => Some(Widened::Spread(times(widen(left), widen(right)))),
        _ => None,
    }
}

/// The law `field` at `operands`, stating `left = right` at `Int`: cited through `witness`, its concept's there ([`cited_at`]).
fn law(
    witness: Global,
    field: ConceptField,
    operands: impl IntoIterator<Item = Lowered>,
    left: Term,
    right: Term,
) -> Equation {
    Equation {
        type_: int_type(),
        left,
        right,
        proof: Some(cited_at(witness, field, operands)),
    }
}

/// An equation two terms are one by computation.
fn computed(left: Term, right: Term) -> Equation {
    Equation {
        type_: int_type(),
        left,
        right,
        proof: None,
    }
}

fn int_type() -> Term {
    Term::intrinsic(Intrinsic::IntType)
}

fn nat_type() -> Term {
    Term::intrinsic(Intrinsic::NatType)
}

fn int(value: impl Into<Integer>) -> Term {
    Term::intrinsic(Intrinsic::Int(value.into()))
}

fn plus(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntAdd(left, right))
}

fn times(left: Term, right: Term) -> Term {
    Term::intrinsic(Intrinsic::IntMul(left, right))
}
