//! Every term elaboration settled, with the type it settled at.
//!
//! The seed of the erasure obligations, which read them once an item has finished. Recorded where elaboration already knows the answer rather than reconstructed afterwards, because what type a term was checked against is a fact elaboration computes for every term and a later walk can only re-derive incompletely (see `crate::totality`). Appended to as terms settle, and taken back where a refused item or a discarded candidate recorded them.

use {
    curios_analysis::Erased,
    curios_core::{Free, Global, Term},
    std::mem,
};

/// The settled terms of the items elaborated so far, each with its type and the definition whose body it was settled in.
#[derive(Debug, Default)]
pub struct CheckedTerms {
    /// The site travels as the definition's identity, a copy, so recording is two pointer bumps beside it.
    terms: Vec<(Term, Term, Option<Global>)>,
    /// The definition whose body is currently elaborating, for those sites: `None` is the entry.
    site: Option<Global>,
    /// What each local binding the items elaborated so far bound stands for, read where its block ended: a recorded term names a binding by its label, a local that says nothing of what it stands for, and the obligations read it as its value.
    labels: Vec<LabelReading>,
}

/// What a local binding stands for, as each half of the erased program reads it, read where its block ended.
#[derive(Debug)]
struct LabelReading {
    /// How many terms were recorded where its block ended.
    at: usize,
    label: Free,
    /// Its value by value, as a type position reads it: the checkers reduce a type, which reads every local by its value.
    by_value: Term,
    /// What a proof position reads it as: its value, every binding the program computes before the proof kept by its name, and nothing where the program computes this one, which a proof reads by its name, a value.
    in_proof: Option<Term>,
}

impl CheckedTerms {
    /// Record one settled term and the type it settled at — proof totality's seed, collected where elaboration already knows the answer.
    ///
    /// Sort-hood is *not* decided here. The type may still carry unsolved metavariables, and deciding would both reduce on the hot path and risk an answer a later solution invalidates; the gate classifies post-zonk, memoized per distinct type.
    pub fn record(&mut self, term: &Term, type_: &Term) {
        self.terms.push((term.clone(), type_.clone(), self.site));
    }

    /// Name the definition whose body is elaborating, for proof totality's diagnostics, answering the site that stood: the two halves of the bracket around a body.
    pub fn set_site(&mut self, site: Option<Global>) -> Option<Global> {
        mem::replace(&mut self.site, site)
    }

    /// The site being elaborated, as [`CheckedTerms::set_site`] last set it.
    pub fn site(&self) -> Option<Global> {
        self.site
    }

    /// The recorded terms, unconsumed — type totality reads them first, and proof totality takes them afterwards.
    pub fn terms(&self) -> &[(Term, Term, Option<Global>)] {
        &self.terms
    }

    /// How many terms are recorded — where an item begins, so [`CheckedTerms::truncate`] can forget what a refused item recorded.
    pub fn mark(&self) -> usize {
        self.terms.len()
    }

    /// Forget every term recorded since `mark`: a refused item's, or a discarded candidate's, which no obligation may read.
    pub fn truncate(&mut self, mark: usize) {
        self.terms.truncate(mark);
        self.drop_labels(mark);
    }

    /// Record that `label` stands for `by_value` as a type position reads it, and for `in_proof` as a proof position does, read where the block binding it ends ([`LabelReading`]).
    pub fn record_label(&mut self, label: Free, by_value: Term, in_proof: Option<Term>) {
        self.labels.push(LabelReading {
            at: self.terms.len(),
            label,
            by_value,
            in_proof,
        });
    }

    /// Each binding recorded since `mark` that a position of the `erased` half reads as a value, with what it stands for there, in the order the blocks binding them ended.
    pub fn labels_since(&self, mark: usize, erased: Erased) -> impl Iterator<Item = (Free, &Term)> {
        self.labels
            .iter()
            .filter(move |reading| reading.at >= mark)
            .filter_map(move |reading| match erased {
                Erased::Type => Some((reading.label, &reading.by_value)),
                Erased::Proof => Some((reading.label, reading.in_proof.as_ref()?)),
            })
    }

    /// Replace what each binding recorded since `mark` stands for, in each reading, by `settle` of it.
    pub fn restate_labels<E>(
        &mut self,
        mark: usize,
        mut settle: impl FnMut(&Term) -> Result<Term, E>,
    ) -> Result<(), E> {
        for reading in self.labels.iter_mut().filter(|reading| reading.at >= mark) {
            reading.by_value = settle(&reading.by_value)?;
            if let Some(in_proof) = &mut reading.in_proof {
                *in_proof = settle(in_proof)?;
            }
        }

        Ok(())
    }

    /// Forget every binding recorded since `mark`, with the terms that name it.
    pub fn drop_labels(&mut self, mark: usize) {
        self.labels.retain(|reading| reading.at < mark);
    }

    /// Take the terms recorded since `mark`: a published declaration's, or the entry's, which proof totality reads last.
    pub fn split_off(&mut self, mark: usize) -> Vec<(Term, Term, Option<Global>)> {
        self.terms.split_off(mark)
    }

    /// Replace the terms recorded since `mark` by `settled`, the same terms zonked: so the obligations read them once the state they were recorded in is gone.
    pub fn replace_since(&mut self, mark: usize, settled: Vec<(Term, Term, Option<Global>)>) {
        self.terms.truncate(mark);
        self.terms.extend(settled);
    }
}
