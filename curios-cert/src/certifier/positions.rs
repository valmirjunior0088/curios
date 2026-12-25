//! The erased positions one item's check recorded — the seed type totality and proof totality run on.
//!
//! This is the certifier's *output*, not an input: nothing here is consulted to decide whether a term is well-typed. It is collected during the typing walk because that is the only place the answer is available, and drained per item by `Certifier::take_checked`.
//!
//! **Classified when recorded, never afterwards.** A position's type routinely mentions the binders the item opened, and those are retracted the moment the item's check returns, so a later pass cannot ask for their sorts at all — it can only fail, and a quiet failure would leave positions silently unconstrained.
//!
//! Two things make that workable. Which half a type's positions belong to is remembered beside the certifier's sorts and under their lives ([`Memos`](super::Memos)), so classifying at every record site costs one question per type for as long as what its sort was read off stands — and a type an arm's equation makes a proposition is classified under each arm's own, where a memo kept here for the whole item would hand one arm's answer to the next. And a classification that could not be decided is kept and surfaced with the drain, since a recording site returns nothing and cannot report it — this component's job rather than a caller's. Deciding a position's erased half records nothing of its own: it classifies in a reading, which offers no recording ([`ByValue`](super::ByValue)).

use {
    super::Error,
    curios_analysis::Erased,
    curios_core::{Free, Term},
    std::mem,
};

/// One erased position an item's check recorded.
pub struct Position {
    pub term: Term,
    pub erased: Erased,
}

/// What one item's check recorded: its positions, and the first classification that could not be decided.
pub struct ItemPositions {
    pub positions: Vec<Position>,
    pub failure: Option<Error>,
}

#[derive(Default)]
pub struct Positions {
    recorded: Vec<Position>,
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

    /// Record `term` at `erased`.
    pub fn push(&mut self, term: &Term, erased: Erased) {
        self.recorded.push(Position {
            term: term.clone(),
            erased,
        });
    }

    /// Each position recorded since `since` whose term names one of `members`, a group's, read as it stands outside the group: each member as `outside` spells it, its name at the item's own levels.
    pub fn close_over_group(&mut self, since: usize, members: &[Free], outside: &[Term]) {
        let named = members
            .iter()
            .copied()
            .zip(outside.iter().cloned())
            .collect::<Vec<_>>();
        for position in self.recorded.iter_mut().skip(since) {
            if members
                .iter()
                .any(|member| position.term.mentions_free(member))
            {
                position.term = position.term.substitute(&named);
            }
        }
    }

    /// How many positions are recorded and whether a classification has failed, for a walk that may be taken back.
    pub fn recorded(&self) -> (usize, bool) {
        (self.recorded.len(), self.failure.is_some())
    }

    /// Take back what a walk recorded since `recorded`: its positions, and a classification that failed inside it.
    pub fn take_back(&mut self, (positions, failed): (usize, bool)) {
        self.recorded.truncate(positions);
        if !failed {
            self.failure = None;
        }
    }

    /// Take this item's positions and any classification that could not be decided, leaving both empty for the next item.
    pub fn drain(&mut self) -> ItemPositions {
        ItemPositions {
            positions: mem::take(&mut self.recorded),
            failure: self.failure.take(),
        }
    }
}
