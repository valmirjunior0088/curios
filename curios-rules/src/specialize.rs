//! What one case's solution does to the context its arm is checked in, stated once for both checkers.
//!
//! [`solve_indices`](crate::solve_indices) finds what an arm learns about the scrutinee's indices, and a variable scrutinee adds the zero-index instance of the same equations, itself standing for the case's value ([`scrutinee_solution`]). The certifier binds each solved variable to its solution, as a `let` binds a local, and reads the arm by value; the elaborator, which is still producing the body, records it as refinements instead. Neither reaches the *types* of the locals already in scope, and those are read where no refinement is consulted — a metavariable born in the arm keeps the types of its birth context and checks its solution against them, retried outside the arm's frame. So both checkers re-assume every local whose type mentions a solved variable at its specialized type ([`retyped`]).
//!
//! # Shared, not duplicated
//!
//! Which locals a case re-types, and at what type, is a total function of the solution and the scope, so a second copy would be a second transcription rather than a second opinion — and two copies that drift read one arm two ways, one checker accepting an arm the other refuses.
//!
//! # Through local definitions
//!
//! The certifier hands these rules its terms by value, each `let`-bound name unfolded; the elaborator keeps a `let` as a local definition. Both rules read through local definitions by the one reading [`Unfolding`] and [`beneath`] state, so they are stated over what the certifier sees: a scrutinee that is a `let` of a variable solves that variable, and a local whose type mentions a `let` reaching a solved variable is re-typed with that definition substituted. The certifier answers no local definition, so for it the reading is the identity.

#[cfg(test)]
mod tests;

use {
    crate::{Driver, Unfolding, beneath},
    curios_core::{Free, Names, Term},
    std::collections::HashMap,
};

/// The scrutinee's own solution for one case: `name := value` when the scrutinee is, through local definitions, a local variable. `None` for any other scrutinee — an expression has no binder to solve, and its equation is recorded against its spelling instead.
///
/// `value` is taken as given: a caller holding index solutions substitutes them into it first, since a case value built from the payload may mention a binder they pinned.
pub fn scrutinee_solution<D: Driver>(
    driver: &D,
    scrutinee: &Term,
    value: &Term,
) -> Option<(Free, Term)> {
    beneath(driver, scrutinee).map(|name| (*name, value.clone()))
}

/// The locals one case re-types, each at its specialized type: every local whose type mentions a solved variable, reading through local definitions, at that type with those definitions inlined and `solutions` substituted.
///
/// A solved variable's own entry is left to the caller, since the scrutinee's type in the arm is its case's, which no substitution of its declared one gives where an index equation is left standing: the certifier binds it there, and a variable the indices solve at its declared type (`bind_solutions`), and the elaborator's arm assumes its scrutinee at its case's.
///
/// `locals` is the scope outermost first, and so is the answer. **A name bound twice is answered once, at its innermost binding**, the one a lookup finds: a caller binds again what is answered, so a local read at each binding it has would double its bindings at every variable solved.
pub fn retyped<D: Driver>(
    driver: &D,
    locals: &[(Free, Term)],
    solutions: &[(Free, Term)],
) -> Vec<(Free, Term)> {
    let names = Names::new(solutions.iter().map(|(name, _)| *name));
    let solved = |term: &Term| term.mentions_any(&names);
    let mut unfolding = Unfolding::toward(driver, solutions);
    let innermost = locals
        .iter()
        .enumerate()
        .map(|(at, (name, _))| (*name, at))
        .collect::<HashMap<_, _>>();

    locals
        .iter()
        .enumerate()
        .filter(|(at, (name, _))| innermost.get(name) == Some(at))
        .filter(|(_, (name, _))| !solutions.iter().any(|(solved, _)| solved == name))
        .filter_map(|(_, (name, type_))| {
            let unfolded = unfolding.term(type_);
            solved(&unfolded).then(|| (*name, unfolded.substitute(solutions)))
        })
        .collect()
}
