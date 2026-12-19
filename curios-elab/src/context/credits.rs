//! The written binders a proof the elaborator wrote read, and those a refusal speaks for.
//!
//! The lowering records each written binder no written name references, and the one reference no written name makes is a proof the elaborator writes from the facts in scope: it reads the binders it sums. A binder one reads is *credited* here, by its declaration and its place among that declaration's written binders, and the binder lints a declaration's record is filed with report none it credits ([`binder_lints`](crate::binder_lints)). A binder a refusal names is credited too: what is wrong with it is said once, by the refusal, and a lint beside it would offer another way out. Appended to as proofs are written and refusals raised, and taken back where the candidate either was made inside is rolled back.

use {
    curios_core::{Free, Global, Term, WrittenBinder},
    std::collections::{BTreeMap, BTreeSet},
};

/// The binders opened while one item elaborates, and the ones proofs have read.
#[derive(Debug, Default)]
pub struct Credits {
    /// The written binder each local was opened from, kept while one item elaborates: the declaration it was opened in, and the binder's place among that declaration's written binders. The declaration is read from here rather than from what is current when a proof reads the local, since a group's parked bounds are retried once every member has elaborated. The place is kept here rather than on the local, so a scope rebuilt over the local remembers none: a term that reaches another declaration is credited nothing there.
    opened: BTreeMap<Free, (Option<Global>, u32)>,
    /// The written binders a proof the elaborator wrote reads, each by its declaration and its place among that declaration's written binders, in the order they were credited. A list rather than a set so a rollback truncates it with the solutions it was credited beside.
    credited: Vec<(Option<Global>, u32)>,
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

    /// Forget where the previous item's locals were opened: a proof is written only while its bound's item elaborates.
    pub fn begin_item(&mut self) {
        self.opened.clear();
    }

    /// Credit every written binder `proof` reads: a proof the elaborator wrote, which the author did not, reads it where no written name reaches it.
    pub fn credit(&mut self, proof: &Term) {
        let read = proof
            .mentions()
            .locals()
            .filter_map(|local| self.opened.get(local).copied())
            .collect::<Vec<_>>();
        self.credited.extend(read);
    }

    /// Credit the binder written at `written` among `declaration`'s written binders, which a refusal of that declaration names and speaks for.
    pub fn credit_refused(&mut self, declaration: Option<Global>, written: u32) {
        self.credited.push((declaration, written));
    }

    /// The written binders proofs have read in a definition `names` holds, each by its definition and its place, in order and each once: what the binder lints of the declaration declaring them leave out.
    pub fn credited_in(&self, names: &[Global]) -> Vec<(Global, u32)> {
        self.credited
            .iter()
            .filter_map(|(declaration, place)| {
                declaration
                    .filter(|declaration| names.contains(declaration))
                    .map(|declaration| (declaration, *place))
            })
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect()
    }

    /// The written binders proofs have read, each by its declaration and its place among that declaration's written binders — each used, though no written reference reaches it.
    pub fn credited(&self) -> BTreeSet<(Option<Global>, u32)> {
        self.credited.iter().copied().collect()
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
