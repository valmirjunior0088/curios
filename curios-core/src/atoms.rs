//! The atoms of one algebraic operation: the terms `curios-algebra` reasons over, each handed to it as a handle.
//!
//! **Atom identity is the carrier's, and it is stated here, once.** `curios-algebra` never asks whether two handles might denote one value, so what "the same atom" means at a carrier is exactly which terms [`same_atom`] holds one: the terms a table maps to one handle ([`Atoms::handle`]), and the operands a reader that keeps no table compares directly. The rank each handle carries is the order it is put in: the term's shape, then its identities by age, each by the positions it holds ([`Term::rank`]), so the order reads no count of what was minted before.
//!
//! **An atom is known by its term as written, and what conversion holds one besides is the classing's to find.** Two occurrences of one polymorphic name are instantiated independently, so `len(xs)` written twice stands at two levels until something joins them: the classing a reader asks of its atoms puts the two to the checker's conversion, which holds them one where they are, joining two open levels where that makes them one (`curios-analysis`'s `Classes::of`), and they reach a table spelled alike. A comparison that left the levels out would hold one two terms that conversion refuses at a level where their types differ, an answer of its own that no other comparison gives.
//!
//! **A product's factors are atoms as written**, ranked as the terms they are: distribution builds each product's spine from its factors in that order, so two spellings of one factor must stay two factors or the rebuilt spine would change which one it spells.
//!
//! **Two comparisons that state one proposition are one value of `Bool`.** A `Nat` or `Int` comparison is read by its linear view ([`crate::LinearViews`]), which is how conversion reads two comparisons: `x < y`, `x + 1 <= y` and `Int/of_nat(x) < Int/of_nat(y)` state one proposition. So [`same_atom`] holds two comparisons one where their aligned views agree, which a reader asks of two values of `Bool` it compares directly; no table keys a `Bool`, whose connectives are matches on their first operand and no operation of the algebra's.
//!
//! **A collision never merges.** Every identity keys on a term compared by equality, so two keys whose hashes collide are told apart: a collision costs a probe, and at most the order two atoms of one rank are put in.
//!
//! A table lives as long as the operation that made it, and its handles mean nothing outside that operation.

#[cfg(test)]
mod tests;

use {
    super::{Aligned, LinearViews, Subterm, Term},
    curios_algebra::{Atom, Carrier},
    std::collections::HashMap,
};

/// Whether `this` and `that` are one atom of `carrier`: one term, and at `Bool` two comparisons that state one proposition.
pub fn same_atom(carrier: Carrier, this: &Term, that: &Term) -> bool {
    this == that || (carrier == Carrier::Boolean && one_proposition(this, that))
}

/// Whether two terms are `Nat` or `Int` comparisons whose views, read by one reader, agree once aligned.
fn one_proposition(this: &Term, that: &Term) -> bool {
    let (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) = (&**this, &**that) else {
        return false;
    };
    matches!(
        LinearViews::default().align(this, that),
        Some(Aligned::Same)
    )
}

/// The handles one operation has handed out, keyed by the term each stands for as written.
#[derive(Default)]
pub struct Atoms {
    index: HashMap<Term, Atom>,
    terms: Vec<Term>,
}

impl Atoms {
    /// The handle for `term` as written: one handle per term, ranked as itself.
    pub fn handle(&mut self, term: &Term) -> Atom {
        if let Some(atom) = self.index.get(term) {
            return atom.clone();
        }
        let atom = Atom::new(self.terms.len() as u32, term.rank());
        self.index.insert(term.clone(), atom.clone());
        self.terms.push(term.clone());
        atom
    }

    /// The first term `atom` was handed out for.
    pub fn term(&self, atom: &Atom) -> &Term {
        &self.terms[atom.index() as usize]
    }
}
