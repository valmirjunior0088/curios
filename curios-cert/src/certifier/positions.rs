//! The erased positions one item's check recorded — the seed type totality and proof totality run on.
//!
//! This is the certifier's *output*, not an input: nothing here is consulted to decide whether a term is well-typed. It is collected during the typing walk because that is the only place the answer is available, and drained per item by `Certifier::take_checked`.
//!
//! **Classified when recorded, never afterwards.** A position's type routinely mentions the binders the item opened, and those are retracted the moment the item's check returns, so a later pass cannot ask for their sorts at all — it can only fail, and a quiet failure would leave positions silently unconstrained.
//!
//! So is what each head rooted at a local is, for proof totality's reading of what a proof obtains a proposition from ([`curios_analysis::obtained_from_no_value`]): found by the head's type wherever a typing meets it, every typing of one spelling read together, so an arm that restates a local's type is read beside the arms that do not.
//!
//! Two things make that workable. Which half a type's positions belong to is remembered beside the certifier's sorts and under their lives ([`Memos`](super::Memos)), so classifying at every record site costs one question per type for as long as what its sort was read off stands — and a type an arm's equation makes a proposition is classified under each arm's own, where a memo kept here for the whole item would hand one arm's answer to the next. And a classification that could not be decided is kept and surfaced with the drain, since a recording site returns nothing and cannot report it — this component's job rather than a caller's. Deciding a position's erased half records nothing of its own: it classifies in a reading, which offers no recording ([`ByValue`](super::ByValue)).

use {
    super::Error,
    curios_analysis::{Erased, LocalHead},
    curios_core::{Free, Term},
    std::{
        collections::{HashMap, hash_map::Entry},
        mem,
    },
};

/// One erased position an item's check recorded.
pub struct Position {
    pub term: Term,
    pub erased: Erased,
    /// Whether typing `term` closed a group that does not descend — noted where the group was typed, since the group is typed with the binders around it opened and `term` holds it closed.
    pub encloses_partial: bool,
}

/// What one item's check recorded: its positions, what each head rooted at a local was found to be, and the first classification that could not be decided.
pub struct ItemPositions {
    pub positions: Vec<Position>,
    pub heads: Heads,
    pub failure: Option<Error>,
}

/// What each head rooted at a local — a local, or a field projected out of one — was found to be where the item's check typed it, by its spelling in a recorded position ([`LocalHead`]): `None` where two typings found it otherwise, under two arms each restating its type, which a proof's reading takes as no value and a law at once.
pub type Heads = HashMap<Term, Option<LocalHead>>;

#[derive(Default)]
pub struct Positions {
    recorded: Vec<Position>,
    heads: Heads,
    /// The first classification that could not be decided.
    failure: Option<Error>,
    /// Set while a reader reads ([`Certifier::read`](super::Certifier::read)), whose judgments are no item's check.
    reading: bool,
}

impl Positions {
    /// Whether a reader reads, whose judgments are no item's check: the record is dropped.
    pub fn suppressed(&self) -> bool {
        self.reading
    }

    /// Drop every record while `reading`, handing back whether records were already being dropped for a reader.
    pub fn hold_for_reading(&mut self, reading: bool) -> bool {
        mem::replace(&mut self.reading, reading)
    }

    /// Hand back what a type classified as, keeping the first failure to surface with the drain.
    pub fn settle(&mut self, outcome: Result<Option<Erased>, Error>) -> Option<Erased> {
        match outcome {
            Ok(erased) => erased,
            Err(error) => {
                self.failure.get_or_insert(error);
                None
            }
        }
    }

    /// Record `term` at `erased`, handing back where it was recorded for [`Positions::enclose_partial`].
    pub fn push(&mut self, term: &Term, erased: Erased) -> usize {
        self.recorded.push(Position {
            term: term.clone(),
            erased,
            encloses_partial: false,
        });

        self.recorded.len() - 1
    }

    /// `head`, rooted at a local, was found to be `found` where a typing met it: `None` where its type would not read.
    pub fn found(&mut self, head: Term, found: Option<LocalHead>) {
        match self.heads.entry(head) {
            Entry::Vacant(slot) => {
                slot.insert(found);
            }
            Entry::Occupied(mut slot) => {
                if *slot.get() != found {
                    slot.insert(None);
                }
            }
        }
    }

    /// The position recorded at `index` enclosed a group that does not descend.
    pub fn enclose_partial(&mut self, index: usize) {
        if let Some(position) = self.recorded.get_mut(index) {
            position.encloses_partial = true;
        }
    }

    /// Each position recorded since `since` whose term names one of `members`, a group's, read as it stands outside the group: each member as `outside` spells it, where it does — an item's member by its declaration, so the position is judged as any other naming that definition, and a member of a group in a term that descends by its folded selection — and where it does not, a group in a term that does not descend, enclosing that group, which a reading as reduced would unfold without end. The members, assumed while the group's signatures and bodies are checked, stand in those positions as locals that hold no group.
    pub fn close_over_group(&mut self, since: usize, members: &[Free], outside: Option<&[Term]>) {
        let named = outside.map(|outside| {
            members
                .iter()
                .copied()
                .zip(outside.iter().cloned())
                .collect::<Vec<_>>()
        });
        for position in self.recorded.iter_mut().skip(since) {
            if !members
                .iter()
                .any(|member| position.term.mentions_free(member))
            {
                continue;
            }
            match &named {
                Some(named) => position.term = position.term.substitute(named),
                None => position.encloses_partial = true,
            }
        }
    }

    /// How many positions are recorded and whether a classification has failed, for a walk that may be refused to be taken back to.
    pub fn recorded(&self) -> (usize, bool) {
        (self.recorded.len(), self.failure.is_some())
    }

    /// Take back what a refused walk recorded since `recorded`: its positions, and a classification that failed inside it.
    pub fn take_back(&mut self, (positions, failed): (usize, bool)) {
        self.recorded.truncate(positions);
        if !failed {
            self.failure = None;
        }
    }

    /// Take this item's positions, what it found each head rooted at a local to be, and any classification that could not be decided, leaving all three empty for the next item: identities repeat from one declaration to the next, so a head found in one answers in no other.
    pub fn drain(&mut self) -> ItemPositions {
        ItemPositions {
            positions: mem::take(&mut self.recorded),
            heads: mem::take(&mut self.heads),
            failure: self.failure.take(),
        }
    }
}
