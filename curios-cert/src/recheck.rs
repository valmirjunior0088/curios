//! Running the certifier over a whole module from nothing: each item judged in the order the module stores them, over what was judged before it and nothing else.
//!
//! **The plain lender.** An [`Environment`] is whoever's that lends it, and the everyday build's stands above this crate (`curios_unit::certify_declarations`): it reads declarations where a unit keeps them, notes what it answers, and decides which verdicts of an earlier build still hold. This one keeps each name as its item's judgment left it, in a map, and believes no unit, so what it answers rests on this crate alone. This crate's suites put their modules through it, and so does the reading of the standard library that holds its images to a judgment from nothing (`curios_prelude`).
//!
//! # Reading a disagreement
//!
//! A refusal is *not* automatically an elaborator bug, and treating it as one would be the wrong reflex. The certifier is deliberately incomplete in one place — conversion compares a stuck elimination's scrutinee, goal and arms, and a projection's or an instance's head, at `Type` rather than at their real types, forfeiting type-directed eta and goal-level irrelevance there — and that refuses valid programs. So a disagreement is a question, and the two answers are "the certifier needs strengthening here" and "the elaborator admitted something it should not have". Both are worth knowing, which is why the certifier runs at all.
//!
//! What a disagreement is *never* is noise to be suppressed. If a rule here has to be weakened to make a real module pass, that weakening is a decision about the trusted base and belongs in a decision file of its own under `documentation/design/soundness/`, beside `an-independent-certifier-re-checks-what-the-elaborator-accepts.md`.

#[cfg(test)]
mod assignment_tests;
#[cfg(test)]
mod budget_tests;
#[cfg(test)]
mod callback_tests;
#[cfg(test)]
mod case_tests;
#[cfg(test)]
mod closed_computation_tests;
#[cfg(test)]
mod conversion_tests;
#[cfg(test)]
mod elimination_tests;
#[cfg(test)]
mod entry_tests;
#[cfg(test)]
mod equation_tests;
#[cfg(test)]
mod foreign_tests;
#[cfg(test)]
mod identity_tests;
#[cfg(test)]
mod implied_tests;
#[cfg(test)]
mod independence_tests;
#[cfg(test)]
mod inhabitant_tests;
#[cfg(test)]
mod intrinsic_tests;
#[cfg(test)]
mod kept_call_tests;
#[cfg(test)]
mod loop_tests;
#[cfg(test)]
mod nominal_tests;
#[cfg(test)]
mod occurrence_tests;
#[cfg(test)]
mod paradox_tests;
#[cfg(test)]
mod plicity_tests;
#[cfg(test)]
mod positivity_tests;
#[cfg(test)]
mod projection_tests;
#[cfg(test)]
mod proposition_tests;
#[cfg(test)]
mod recursion_tests;
#[cfg(test)]
mod registry_tests;
#[cfg(test)]
mod scope_tests;
#[cfg(test)]
mod shape_tests;
#[cfg(test)]
mod sort_tests;
#[cfg(test)]
pub mod test_support;
#[cfg(test)]
mod totality_tests;
#[cfg(test)]
mod unfinished_tests;
#[cfg(test)]
mod universes_tests;
#[cfg(test)]
mod unjudged_tests;
#[cfg(test)]
mod variance_tests;

use {
    super::{
        Body, Closed, Declared, Environment, Judged, Making, Refusal, Refused, Signature, Standing,
        signature_alone,
    },
    curios_core::{Declarations, Entrypoint, Global},
    std::{
        collections::{HashMap, HashSet},
        rc::Rc,
    },
};

/// The items judged so far, of one module or of several, each over the ones before it. See the module documentation.
#[derive(Default)]
pub struct Recheck {
    standing: Standing,
    judged: Judgments,
}

/// Each name judged so far as its item's judgment left it, a refused item's among them: what [`Recheck`] lends.
#[derive(Default)]
struct Judgments {
    declared: HashMap<Global, Declared>,
    /// What the item declaring each name reaches, with the names it declares.
    reached: HashMap<Global, Rc<[Global]>>,
    withdrew: HashSet<Global>,
}

impl Recheck {
    /// Judge each item of `declarations`, in the order the module stores them, over everything judged here before: the module as the certifier states it, or every refusal, in the order of the items refused.
    ///
    /// Every item is judged, whatever was refused before it: one its judgment refuses is read on at its declared type with its real body, so each refusal is its own item's.
    pub fn judge(
        &mut self,
        declarations: &Declarations,
        how: Making<'_>,
    ) -> Result<Declarations, Vec<Refusal>> {
        let mut stated = declarations.clone();
        let mut refused = Vec::new();
        for place in declarations.items.places() {
            let item = &declarations.items[place];
            let stands = match self.standing.judge(item, &self.judged, how) {
                Ok(judged) => Some(judged),
                Err(Refused { refusals, stands }) => {
                    refused.extend(refusals);
                    stands.map(|stands| *stands)
                }
            };
            let Some(Judged {
                item,
                declared,
                withdrew,
            }) = stands
            else {
                continue;
            };
            if withdrew {
                self.judged.withdrew.extend(declared.keys());
            }
            let reached = item.reaches().into_iter().chain(item.declared_names());
            let reached = reached.collect::<Rc<[_]>>();
            for name in declared.keys() {
                self.judged.reached.insert(*name, Rc::clone(&reached));
            }
            self.judged.declared.extend(declared);
            stated.items.replace(place, item);
        }

        match refused.is_empty() {
            true => Ok(stated),
            false => Err(refused),
        }
    }

    /// Judge the term a program closes with, over everything judged here before.
    pub fn close(&self, entry: &Entrypoint, how: Making<'_>) -> Result<Closed, Vec<Refusal>> {
        self.standing.close(entry, &self.judged, how)
    }

    /// Whether judging the item that declares `name` withdrew a refused arm.
    pub fn withdrew(&self, name: &Global) -> bool {
        self.judged.withdrew.contains(name)
    }
}

impl Environment for Recheck {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.judged.signature(name)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.judged.body(name)
    }

    fn believed(&self, name: &Global) -> bool {
        self.judged.believed(name)
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        self.judged.reached(name)
    }
}

impl Environment for Judgments {
    fn signature(&self, name: &Global) -> Option<Signature<'_>> {
        self.declared.get(name).map(Declared::signature)
    }

    fn body(&self, name: &Global) -> Option<Body<'_>> {
        self.declared.get(name).map(Declared::body)
    }

    fn believed(&self, _: &Global) -> bool {
        false
    }

    fn reached(&self, name: &Global) -> Vec<Global> {
        match (signature_alone(self, name), self.reached.get(name)) {
            (Some(signature), _) => signature.type_.reaches().into_iter().collect(),
            (None, Some(reached)) => reached.to_vec(),
            (None, None) => Vec::new(),
        }
    }
}
