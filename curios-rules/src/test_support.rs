//! Test-only scaffolding: the scope this crate's own unit tests read local definitions through, and the calls a chain of forcing has entered.
//!
//! **Behind `test-support`, not `#[cfg(test)]`.** That cfg is set only while *this* crate is its own test harness, so a `cfg(test)` item is invisible to another crate's tests, and `curios-cert`'s and this crate's own `tests/driven/` read the chain: the same reason `curios-native`'s `test_support` is a feature.

use {
    crate::*,
    curios_core::{
        Applications, Free, Global, InductDecl, Member, Polarity, RecursionAt, ReduceError,
        StructDecl, Term, Universes, Variance,
    },
    std::{collections::BTreeMap, convert::Infallible},
};

/// The two facts the local-definition readings take from a checker's scope: which names are locals, and what each local definition is.
///
/// Not a checker and not a mock of one, for the totality tests' `Probe`'s reason: these rules ask no judgment, only these two environment queries, and the certifier — whose locals carry no definitions — cannot pose the question reading through them answers. What the elaborator does with the answer is `curios/src/tests/`'s to show.
#[derive(Default)]
pub struct Scope {
    assumed: Vec<Free>,
    defined: BTreeMap<Free, Term>,
}

impl Scope {
    pub fn assume(&mut self, name: &Free) {
        self.assumed.push(*name);
    }

    pub fn define(&mut self, name: &Free, definition: Term) {
        self.defined.insert(*name, definition);
    }
}

impl Driver for Scope {
    type Error = Infallible;

    fn force(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn force_graded(&mut self, term: &Term) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn reduce_graded(&mut self, term: &Term, _: &mut Reducts) -> Result<Term, Self::Error> {
        Ok(term.clone())
    }

    fn reduce_written(&mut self, type_: &Term, _: &mut Reducts) -> Result<Term, Self::Error> {
        Ok(type_.clone())
    }

    fn member(&self, _: &Global, _: &Universes) -> Option<Member> {
        None
    }

    fn assumption(&self, _: &Free) -> Option<&Term> {
        None
    }

    fn fresh(&mut self, hint: Option<&str>) -> Free {
        Free::local(9_000, hint)
    }

    fn is_local(&self, name: &Free) -> bool {
        self.assumed.contains(name) || self.defined.contains_key(name)
    }

    fn unfold(&self, name: &Free) -> Option<&Term> {
        self.defined.get(name)
    }

    fn body(&self, _: &Global) -> Option<&Term> {
        None
    }

    fn induct_decl(&self, _: &Global) -> Option<&InductDecl> {
        None
    }

    fn struct_decl(&self, _: &Global) -> Option<&StructDecl> {
        None
    }

    fn polarity(&self, _: &Global, _: usize) -> Polarity {
        Polarity::Mixed
    }

    fn judged(&self, _: &Global) -> Result<bool, Self::Error> {
        Ok(false)
    }

    fn applications(&self, _: &Global) -> Option<Applications> {
        None
    }

    fn refined(&self) -> Vec<(Term, Term)> {
        Vec::new()
    }

    fn universe_floor(&self) -> usize {
        0
    }

    fn of_the_scope(&self, term: &Term) -> bool {
        term.has_local_free()
    }

    fn held_kept(&self, _: &RecursionAt) -> Option<HeldHeads> {
        None
    }

    fn keep_held(&mut self, _: RecursionAt, _: HeldHeads) {}

    fn variance(&self, name: &Global, index: usize) -> Variance {
        self.induct_decl(name)
            .map(|declaration| declaration.variance(index))
            .or_else(|| {
                self.struct_decl(name)
                    .map(|declaration| declaration.variance(index))
            })
            .unwrap_or(Variance::Invariant)
    }
}

/// The calls one chain of forcing has entered, as [`force`] keeps them, for the tests of what a chain is charged and what it walks.
#[derive(Default)]
pub struct Chain(LastCalls);

impl Chain {
    /// Take `call` for the last unfolded in `member`'s recursion.
    pub fn enter(&mut self, member: &Member, call: Term) {
        self.0.enter(member, call);
    }

    /// Take the step from `call` to the `body` it unfolds to, at its weak-head form.
    pub fn step(
        &mut self,
        host: &mut impl WeakHeadHost,
        call: Term,
        body: Term,
    ) -> Result<Term, ReduceError> {
        self.0.step(host, call, body)
    }

    /// The form the chain is left at where it ends on the neutral `value`.
    pub fn keep(self, host: &impl WeakHeadHost, value: Term) -> Term {
        self.0.keep(host, value)
    }
}
