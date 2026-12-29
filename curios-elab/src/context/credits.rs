//! The written binders a proof the elaborator wrote read.
//!
//! The lowering records each written binder no written name references, and the one reference no written name makes is a proof the elaborator writes from the facts in scope: it reads the binders it sums. A binder one reads is *credited* here, by its declaration and its place among that declaration's written binders, and the binder lints a declaration's record is filed with report none it credits ([`site_lints`](crate::site_lints)). Appended to as proofs are written, and taken back where the candidate a proof was written inside is rolled back, or the attempt undone.

use {
    curios_core::{Free, Global, Term, WrittenBinder},
    curios_surface::ProofAsked,
    std::collections::{BTreeMap, BTreeSet},
};

/// One written binder a proof the elaborator wrote names: its declaration, its place among that declaration's written binders, whether the proof reads a fact through it ([`Context::facts_read`](super::Context::facts_read)) or only mentions it, and the term the proof was written for, where that is told ([`Credits::place`]).
#[derive(Debug, Clone, Copy)]
struct Credit {
    declaration: Option<Global>,
    place: u32,
    fact: bool,
    at: Option<ProofAsked>,
}

/// The binders opened while one item elaborates, and the ones proofs have read.
#[derive(Debug, Default)]
pub struct Credits {
    /// The written binder each local was opened from, kept while one item elaborates: the declaration it was opened in, and the binder's place among that declaration's written binders. The declaration is read from here rather than from what is current when a proof reads the local, since a group's parked bounds are retried once every member has elaborated. The place is kept here rather than on the local, so a scope rebuilt over the local remembers none: a term that reaches another declaration is credited nothing there.
    opened: BTreeMap<Free, (Option<Global>, u32)>,
    /// Each local a match wrote above itself for what an arm around it says (`Scrutinee::named_above`), kept as long: its author wrote the arm, and no such line.
    repeating: BTreeSet<Free>,
    /// The written binders a proof the elaborator wrote reads, each by its declaration and its place among that declaration's written binders, in the order they were credited. A list rather than a set so a rollback truncates it with the solutions it was credited beside.
    credited: Vec<Credit>,
}

impl Credits {
    /// Record that `local` was opened from the binder written at `written` among `declaration`'s written binders.
    pub fn open(&mut self, local: Free, declaration: Option<Global>, written: u32) {
        self.opened.insert(local, (declaration, written));
    }

    /// The written binder `local` was opened from, while the item it was opened in elaborates: what a place a local stands at answers it is bound at.
    pub fn written_of(&self, local: &Free) -> Option<WrittenBinder> {
        self.opened
            .get(local)
            .map(|(declaration, ordinal)| WrittenBinder {
                declaration: *declaration,
                ordinal: *ordinal,
            })
    }

    /// Record that `local` says again what an arm around it does.
    pub fn repeat(&mut self, local: Free) {
        self.repeating.insert(local);
    }

    /// Whether `local` says again what an arm around it does.
    pub fn is_repeating(&self, local: &Free) -> bool {
        self.repeating.contains(local)
    }

    /// Forget where the previous item's locals were opened, and which of them repeated an arm: a proof is written only while its bound's item elaborates.
    pub fn begin_item(&mut self) {
        self.opened.clear();
        self.repeating.clear();
    }

    /// Credit every written binder `proof` reads: a proof the elaborator wrote, which the author did not, reads it where no written name reaches it.
    ///
    /// `facts` are the locals of it a fact is read through.
    pub fn credit(&mut self, proof: &Term, facts: &BTreeSet<Free>) {
        let read = proof
            .mentions()
            .locals()
            .filter_map(|local| {
                let (declaration, place) = *self.opened.get(local)?;

                Some(Credit {
                    declaration,
                    place,
                    fact: facts.contains(local),
                    at: None,
                })
            })
            .collect::<Vec<_>>();
        self.credited.extend(read);
    }

    /// The written binders proofs have read in a definition `names` holds, each by its definition and its place, in order and each once: what the binder lints of the declaration declaring them leave out.
    pub fn credited_in(&self, names: &[Global]) -> Vec<(Global, u32)> {
        self.credited
            .iter()
            .filter_map(|credit| {
                credit
                    .declaration
                    .filter(|declaration| names.contains(declaration))
                    .map(|declaration| (declaration, credit.place))
            })
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect()
    }

    /// The written binders proofs have read, each by its declaration and its place among that declaration's written binders — each used, though no written reference reaches it.
    pub fn credited(&self) -> BTreeSet<(Option<Global>, u32)> {
        self.credited
            .iter()
            .map(|credit| (credit.declaration, credit.place))
            .collect()
    }

    /// Say that the proofs credited since `mark` were written for `at`: what asks for a proof knows its own place, and the procedure that writes one does not.
    pub fn place(&mut self, mark: usize, at: Option<ProofAsked>) {
        for credit in self.credited.iter_mut().skip(mark) {
            credit.at = at;
        }
    }

    /// The written `_`s proofs have read a fact through, each as [`Credits::credited`] holds a binder, with the terms those proofs were written for, each once and in the order they are written in.
    pub fn facts(&self) -> BTreeMap<(Option<Global>, u32), Vec<ProofAsked>> {
        let mut facts = BTreeMap::<_, Vec<ProofAsked>>::new();
        for credit in self.credited.iter().filter(|credit| credit.fact) {
            let read = facts.entry((credit.declaration, credit.place)).or_default();
            if let Some(at) = credit.at
                && !read.contains(&at)
            {
                read.push(at);
            }
        }
        for read in facts.values_mut() {
            read.sort_by_key(|asked| (asked.at.start, asked.at.end));
        }

        facts
    }

    /// How many binders have been credited: the watermark a rollback takes credits back to.
    pub fn mark(&self) -> usize {
        self.credited.len()
    }

    /// Take back every credit made since `mark`: a proof written inside what is rolled back reads nothing that stands.
    pub fn truncate(&mut self, mark: usize) {
        self.credited.truncate(mark);
    }
}
