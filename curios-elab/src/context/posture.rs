//! The stance a surface judgment is made in.
//!
//! Four facts about *where* elaboration stands, each set for an extent and put back when the extent ends: the module whose item is being elaborated, which the representation-privacy checks judge a use site from; whether the prover that discharges a bound from the facts in scope is running; where what it is asked is a refused bound again, which variables stand there for proofs; and where a refusal is being reported, what its search was told of the facts in scope. None is a fact about a term: a context that elaborates nothing — one that only reads finished terms — is in no stance at all, and the privacy checks, which are a property of *surface* elaboration, are structurally off there.

use {
    crate::ToldConditions,
    curios_common::Qualifier,
    curios_core::{Free, Term},
    std::{collections::HashMap, rc::Rc},
};

/// Where surface elaboration stands.
#[derive(Debug)]
pub struct Posture {
    /// The module whose item is currently being elaborated — the qualifier prefix of that item's name (a fresh context starts at the root, the empty qualifier). `None` means there is no surface use site to judge from, which suppresses the privacy checks structurally: machinery that re-derives types from already-elaborated terms — the metavariable oracle — walks compiler-built projections (witness splices, eta-expansions) that must not be re-adjudicated. A machinery path that forgets its bracket fails loudly (a spurious privacy error), never silently.
    island: Option<Qualifier>,
    /// Whether the procedure that proves a bound from the facts in scope is running. It does not run inside itself: what it elaborates is its own candidate, and a bound one of the candidate's operands carries is not the one it was asked about.
    entailing: bool,
    /// Where a refused bound is being asked again, with the facts of its arms as hypotheses, each variable that stands there for a proof its terms hold, beside that proof. `None` where none is being asked.
    asking_again: Option<HashMap<Free, Term>>,
    /// Where a refusal is being reported, the conditions its search was told of the facts in scope. `None` where none is, and where its search was told none.
    told: Option<Rc<ToldConditions>>,
}

impl Default for Posture {
    /// At the root module, with the prover idle.
    fn default() -> Self {
        Self {
            island: Some(Qualifier::empty()),
            entailing: false,
            asking_again: None,
            told: None,
        }
    }
}

impl Posture {
    /// The module whose item is being elaborated, or `None` when no surface item is.
    pub fn island(&self) -> Option<&Qualifier> {
        self.island.as_ref()
    }

    /// Stand in `island`, or in none, answering where the context stood: the two halves of the bracket that suppresses the privacy checks, and the setter an item boundary uses.
    pub fn stand(&mut self, island: Option<Qualifier>) -> Option<Qualifier> {
        std::mem::replace(&mut self.island, island)
    }

    /// Whether the prover is running.
    pub fn entailing(&self) -> bool {
        self.entailing
    }

    /// Start or stop the prover's extent, answering whether it was running.
    pub fn set_entailing(&mut self, entailing: bool) -> bool {
        std::mem::replace(&mut self.entailing, entailing)
    }

    /// Whether a refused bound is being asked again.
    pub fn asking_again(&self) -> bool {
        self.asking_again.is_some()
    }

    /// The proof `name` stands for, where a refused bound is being asked again and `name` was put for one.
    pub fn proof_behind(&self, name: &Free) -> Option<&Term> {
        self.asking_again.as_ref()?.get(name)
    }

    /// Start or stop the extent a refused bound is asked again in, `asking_again` being the proofs put for variables there, answering what the context stood in.
    pub fn set_asking_again(
        &mut self,
        asking_again: Option<HashMap<Free, Term>>,
    ) -> Option<HashMap<Free, Term>> {
        std::mem::replace(&mut self.asking_again, asking_again)
    }

    /// What the refusal being reported was told.
    pub fn told(&self) -> Option<&Rc<ToldConditions>> {
        self.told.as_ref()
    }

    /// Start or stop the extent a refusal is reported in, `told` being what it was told, answering what the context stood in.
    pub fn set_told(&mut self, told: Option<Rc<ToldConditions>>) -> Option<Rc<ToldConditions>> {
        std::mem::replace(&mut self.told, told)
    }
}
