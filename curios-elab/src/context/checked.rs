//! Every term elaboration settled, with the type it settled at.
//!
//! What a declaration's record says each place its text wrote settled at ([`file_settled_places`](crate::file_settled_places)), read once the item has finished. Recorded where elaboration already knows the answer rather than reconstructed afterwards, because what type a term was checked against is a fact elaboration computes for every term and a later walk can only re-derive incompletely. Appended to as terms settle, and taken back where a refused item or a discarded candidate recorded them.

use {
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
    /// What each local binding the items elaborated so far bound stands for, read where its block ended: a type a term settled at names a binding by its label, a local that says nothing of what it stands for where nobody named it, and is told as its value.
    labels: Vec<LabelReading>,
}

/// What a local binding stands for, read where its block ended.
#[derive(Debug)]
struct LabelReading {
    /// How many terms were recorded where its block ended.
    at: usize,
    label: Free,
    /// Its value, every local in it by value.
    by_value: Term,
}

impl CheckedTerms {
    /// Record one settled term and the type it settled at.
    pub fn record(&mut self, term: &Term, type_: &Term) {
        self.terms.push((term.clone(), type_.clone(), self.site));
    }

    /// Name the definition whose body is elaborating, answering the site that stood: the two halves of the bracket around a body.
    pub fn set_site(&mut self, site: Option<Global>) -> Option<Global> {
        mem::replace(&mut self.site, site)
    }

    /// The site being elaborated, as [`CheckedTerms::set_site`] last set it.
    pub fn site(&self) -> Option<Global> {
        self.site
    }

    /// The recorded terms, unconsumed.
    pub fn terms(&self) -> &[(Term, Term, Option<Global>)] {
        &self.terms
    }

    /// How many terms are recorded — where an item begins, so [`CheckedTerms::truncate`] can forget what a refused item recorded.
    pub fn mark(&self) -> usize {
        self.terms.len()
    }

    /// Forget every term recorded since `mark`, a refused item's or a discarded candidate's, with the bindings recorded since.
    pub fn truncate(&mut self, mark: usize) {
        self.terms.truncate(mark);
        self.drop_labels(mark);
    }

    /// Record that `label` stands for `by_value`, read where the block binding it ends ([`LabelReading`]).
    pub fn record_label(&mut self, label: Free, by_value: Term) {
        self.labels.push(LabelReading {
            at: self.terms.len(),
            label,
            by_value,
        });
    }

    /// Each binding recorded since `mark` with what it stands for, in the order the blocks binding them ended.
    pub fn labels_since(&self, mark: usize) -> impl Iterator<Item = (Free, &Term)> {
        self.labels
            .iter()
            .filter(move |reading| reading.at >= mark)
            .map(|reading| (reading.label, &reading.by_value))
    }

    /// Replace what each binding recorded since `mark` stands for, by `settle` of it.
    pub fn restate_labels<E>(
        &mut self,
        mark: usize,
        mut settle: impl FnMut(&Term) -> Result<Term, E>,
    ) -> Result<(), E> {
        for reading in self.labels.iter_mut().filter(|reading| reading.at >= mark) {
            reading.by_value = settle(&reading.by_value)?;
        }

        Ok(())
    }

    /// Replace every term held since `mark` by what `restate` answers in its place, handed all of them at once: each recorded term and its type, and what each binding stands for. They are each other's subterms, so a pass over them all reads a part several hold once.
    pub fn restate_since<E>(
        &mut self,
        mark: usize,
        restate: impl FnOnce(&Vec<Term>) -> Result<Vec<Term>, E>,
    ) -> Result<(), E> {
        let held = self
            .held_since(mark)
            .map(|term| term.clone())
            .collect::<Vec<_>>();
        let restated = restate(&held)?;
        for (term, restated) in self.held_since(mark).zip(restated) {
            *term = restated;
        }

        Ok(())
    }

    /// Every term held since `mark`, in one order.
    fn held_since(&mut self, mark: usize) -> impl Iterator<Item = &mut Term> {
        let terms = self.terms[mark..]
            .iter_mut()
            .flat_map(|(term, type_, _)| [term, type_]);
        let labels = self
            .labels
            .iter_mut()
            .filter(move |reading| reading.at >= mark)
            .map(|reading| &mut reading.by_value);

        terms.chain(labels)
    }

    /// Forget every binding recorded since `mark`, with the terms that name it.
    pub fn drop_labels(&mut self, mark: usize) {
        self.labels.retain(|reading| reading.at < mark);
    }

    /// Take the terms recorded since `mark`: a published declaration's, or the entry's.
    pub fn split_off(&mut self, mark: usize) -> Vec<(Term, Term, Option<Global>)> {
        self.terms.split_off(mark)
    }

    /// Replace the terms recorded since `mark` by `settled`, the same terms zonked: so they are read once the state they were recorded in is gone.
    pub fn replace_since(&mut self, mark: usize, settled: Vec<(Term, Term, Option<Global>)>) {
        self.terms.truncate(mark);
        self.terms.extend(settled);
    }
}
