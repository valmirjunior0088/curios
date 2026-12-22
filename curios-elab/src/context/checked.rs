//! Every term elaboration settled, with the type it settled at.
//!
//! The seed of the erasure obligations, which read them once an item has finished. Recorded where elaboration already knows the answer rather than reconstructed afterwards, because what type a term was checked against is a fact elaboration computes for every term and a later walk can only re-derive incompletely (see `crate::totality`). Appended to as terms settle, and taken back where a refused item or a discarded candidate recorded them.

use {
    curios_analysis::Erased,
    curios_core::{Exhaustion, Free, Global, Probe, Term},
    std::{iter, mem},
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
    /// Each local the items elaborated so far assumed, at the type it was assumed at, beside how many terms were recorded then: what a type a recorded term settled at is classed under where it is headed by one, once the scope that bound it is gone. An arm that restates a local's type assumes it again, and both are kept.
    locals: Vec<(usize, Free, Term)>,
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

    /// Forget every term recorded since `mark`, and every local assumed past it: a refused item's, or a discarded candidate's, which no obligation may read. A local assumed with nothing recorded since `mark` may have been assumed before the mark was taken, and still stand in scope, so it is kept until its type settles ([`CheckedTerms::restate_locals`]).
    pub fn truncate(&mut self, mark: usize) {
        self.terms.truncate(mark);
        self.drop_labels(mark);
        self.locals.retain(|(at, ..)| *at <= mark);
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

    /// Record that `local` was assumed at `type_`.
    pub fn record_local(&mut self, local: Free, type_: Term) {
        self.locals.push((self.terms.len(), local, type_));
    }

    /// Each local assumed since `mark`, with the type it was assumed at.
    pub fn locals_since(&self, mark: usize) -> impl Iterator<Item = &(usize, Free, Term)> {
        self.locals.iter().filter(move |(at, ..)| *at >= mark)
    }

    /// Replace the type of each local assumed since `mark` by `settle` of it, forgetting a local whose type does not settle: one a discarded candidate assumed where its mark was taken, at a metavariable the candidate's rollback unwound, which no recorded term names. A budget that runs out is no type that fails to settle, and is handed back, the locals after it kept as they stood.
    pub fn restate_locals<E: Exhaustion>(
        &mut self,
        mark: usize,
        mut settle: impl FnMut(&Term) -> Result<Term, E>,
    ) -> Result<(), E> {
        let mut spent = None;
        self.locals.retain_mut(|(at, _, type_)| {
            if *at < mark || spent.is_some() {
                return true;
            }
            match settle(type_).probed() {
                Ok(Some(settled)) => {
                    *type_ = settled;
                    true
                }
                Ok(None) => false,
                Err(error) => {
                    spent = Some(error);
                    true
                }
            }
        });
        spent.map_or(Ok(()), Err)
    }

    /// Forget every local assumed since `mark`: a finished item's, whose proofs have been read.
    pub fn drop_locals(&mut self, mark: usize) {
        self.locals.retain(|(at, ..)| *at < mark);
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

    /// Replace every term held since `mark` by what `restate` answers in its place, handed all of them at once: each recorded term and its type, what each binding stands for, and the type of each local. They are each other's subterms, so a pass over them all reads a part several hold once.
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
            .flat_map(|reading| iter::once(&mut reading.by_value).chain(&mut reading.in_proof));
        let locals = self
            .locals
            .iter_mut()
            .filter(move |(at, ..)| *at >= mark)
            .map(|(_, _, type_)| type_);

        terms.chain(labels).chain(locals)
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
