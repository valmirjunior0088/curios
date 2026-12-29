//! Which two terms may be one, told by their forms before any comparison is made.

use {
    crate::operands,
    curios_core::{Intrinsic, Nat, Subterm, Term, value_former},
    std::mem,
};

/// What a term can be one with, read off its form once forced: the one statement of which two terms a checker is asked about, a stuck form beside the reduced spelling of an equation's scrutinee ([`answers`](crate::answers)) and two atoms the elaborator's prover reads alike.
///
/// **A pair is passed over only where conversion answers no of it**, so the prover's classes of atoms are what asking every pair would make them, and an equation answers every term its checker's conversion holds one with its key. A neutral term is a path of calls and projections over a root ([`Term::call_root`]), and conversion compares two neutral terms by their roots first, as every conversion that unfolds lazily does: a root no reduction opens is one only with itself, and a root a checker may unfold is one with whatever it unfolds to. So the key is the root where reduction leaves it rigid, a value's former where the term is one, and one key holds every other form: two calls may be one whatever their heads, as two definitions whose bodies convert give one number, and a call may be one with a stuck `match`, as a definition's call is with its own unfolding. Case by case:
///
/// - A variable converts with nothing but itself, and a metavariable with nothing a comparison that solves nothing can say, so neither has a key.
/// - A path over a variable or a metavariable is one only with a path over that root. The term is forced, and forcing reduces a local its checker holds a value of and a solved metavariable at a path's root as it does anywhere, so a root left standing is one the checker's conversion cannot open either.
/// - A stuck intrinsic is one only with a stuck intrinsic of its own kind, compared by its operands. A term here is in weak-head form, and a strategy keeps a call as its own weak-head form only where the call's unfolding is a stuck `match` ([`curios_core::Reducer::unfold_kept`]), so no form beside it unfolds to an intrinsic, and one rule of conversion alone takes two intrinsics of two kinds to one: a product of a successor is the sum it steps to (`nat_product_step`), so `2 * n` and `n + n` are one, and a product of naturals and a sum of them have one key.
/// - A value or a type, a former reduction leaves as it is ([`value_former`]), is one only with a term of its own former. No rule of conversion takes a neutral term to a constructor or a type, and eta reads one as a tuple or a structure only at a type with eta, which no two terms put here are at: the prover's atoms are numbers, and an equation's key is mostly at a type a `match` takes apart and eta never builds, that of a field read (`p.0`) alone being any type, where an answer is passed over. A function is no such former: conversion may hold one with a neutral term by eta. Whoever asks conversion of a probe and an equation's key holds a yes to the two types as well ([`answers`](crate::answers)).
///
/// **What conversion answers here, it answers by the two terms' forms**, read at no type. Eta at a type of one inhabitant and irrelevance at a proposition hold any two terms of such a type one, and the statement reads neither: the prover's atoms are numbers, which are neither, and an equation over a scrutinee of such a type assumes of it a value every term of the type is one with already.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Pairing {
    /// An intrinsic but a natural's sum or product, by its kind.
    Intrinsic(mem::Discriminant<Intrinsic>),
    /// A sum or a product of naturals.
    Summed,
    /// A path over a variable or a metavariable, by that root.
    Over(Term),
    /// A value or a type, by its former.
    Former(mem::Discriminant<Subterm>),
    /// Every other form that is no variable or metavariable: a stuck `match`, and a path over a root a checker may unfold.
    Unfolding,
}

impl Pairing {
    /// `term`'s key, where it has one.
    pub fn of(term: &Term) -> Option<Self> {
        match &**term {
            Subterm::Var(_) | Subterm::Metavar(_) => None,
            Subterm::Intrinsic(Intrinsic::NatAdd(..) | Intrinsic::NatMul(..)) => {
                Some(Pairing::Summed)
            }
            Subterm::Intrinsic(intrinsic) => Some(Pairing::Intrinsic(mem::discriminant(intrinsic))),
            former if value_former(term) => Some(Pairing::Former(mem::discriminant(former))),
            _ => Some(match &**term.call_root() {
                Subterm::Var(_) | Subterm::Metavar(_) => Pairing::Over(term.call_root().clone()),
                _ => Pairing::Unfolding,
            }),
        }
    }
}

/// Whether conversion may hold `this` and `that` one, by what each can be one with ([`Pairing`]) and by the literals they hold: two applications of one operation with a literal of one beside another literal of the other are two, operands being compared each in its place and a literal being a value. `false` is conversion's own answer, reached before it is asked, and `true` says nothing.
///
/// What a literal match's catch-all records is told apart by its literals alone: `n == 1`, …, `n == 40` are asked of one form without a comparison each.
pub fn may_be_one(this: &Term, that: &Term) -> bool {
    let (Some(key), Some(other)) = (Pairing::of(this), Pairing::of(that)) else {
        return this == that;
    };
    if key != other {
        return false;
    }
    let (Subterm::Intrinsic(this), Subterm::Intrinsic(that)) = (&**this, &**that) else {
        return true;
    };

    !operands(this)
        .iter()
        .zip(&operands(that))
        .any(|(this, that)| two_literals(this, that))
}

/// Whether `this` and `that` are two different literals, as they are written: two values of one type, which no reduction makes one and no solution beside them changes. A literal is no proof, so irrelevance holds no two of them one.
pub fn two_literals(this: &Term, that: &Term) -> bool {
    literal(this) && literal(that) && this != that
}

/// Whether `term` is a numeral, a byte or a truth value.
fn literal(term: &Term) -> bool {
    let Subterm::Intrinsic(intrinsic) = &**term else {
        return false;
    };
    match intrinsic {
        Intrinsic::Nat(Nat::Succ(_, inner)) => Nat::is_zero(inner),
        Intrinsic::Nat(Nat::Zero) | Intrinsic::Int(_) | Intrinsic::Byte(_) | Intrinsic::Bool(_) => {
            true
        }
        _ => false,
    }
}

#[cfg(test)]
mod tests;
