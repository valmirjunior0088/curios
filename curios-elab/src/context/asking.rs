//! The questions a judgment's reduction puts to conversion.
//!
//! Reduction is plain or it asks. At a missed equation or a one-arm match of a proposition it may put a question to the elaborator's conversion, whose answer rests on the solutions and the level constraints that stand; a question reduction puts to conversion is itself answered by plain reduction, which is what ends the regress, and a shared analysis reads a term plainly too, since totality may rest on no verdict of conversion's. [`Asking`] is the state of that protocol: whether reduction is plain now, whether conversion is answering a question with nothing committed, and the counts a remembered reduct is held against.

use curios_core::Term;

/// What a comparison's derivation read of the unfoldings it stands inside, which is all it reads of them: a derivation that reads the same decides the same.
#[derive(Debug, Clone, Default)]
pub struct Rested {
    /// The pairs of heads it unfolded where the path held them not, each once.
    pub unfolded: Vec<(Term, Term)>,
    /// The pairs of heads it met inside their own unfolding, and left apart or waiting for it, each once.
    pub met_again: Vec<(Term, Term)>,
}

impl Rested {
    /// Add what `other` read to this.
    fn join(&mut self, other: &Rested) {
        for (into, from) in [
            (&mut self.unfolded, &other.unfolded),
            (&mut self.met_again, &other.met_again),
        ] {
            for pair in from {
                if !into.contains(pair) {
                    into.push(pair.clone());
                }
            }
        }
    }
}

/// What a question asked with nothing committed passed over, where a comparison that may commit would have written to the level solver: how many of each.
#[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
pub struct PassedOver {
    /// Level equations, which the question does not take as held: an answer other than yes reached across one is what the solver's next join could answer otherwise.
    pub withheld: u64,
    /// Weak equations, which require nothing, so no answer moves by one: what one says is that the declaration should close two of its levels as one where it can.
    pub weak: u64,
}

impl PassedOver {
    /// What was passed over since `before`, taken inside the same question.
    pub fn since(self, before: Self) -> Self {
        Self {
            withheld: self.withheld - before.withheld,
            weak: self.weak - before.weak,
        }
    }
}

/// Where a context stands in the protocol by which reduction asks conversion.
#[derive(Debug, Default)]
pub struct Asking {
    /// Whether reduction is plain: it asks the elaborator's conversion nothing.
    plain: bool,
    /// How many questions a judgment's reduction has put to conversion.
    questions: u64,
    /// How many of every question asked with nothing committed were declined for a commit — what a remembered reduct is held against.
    declined: u64,
    /// How many times reduction has asked what a metavariable no solution has reached is: at the metavariable, or through a remembered form that waits on one.
    unsolved: u64,
    /// What the question conversion is answering with nothing committed has passed over, what a question inside it did apart; `None` where it is answering none.
    passed_over: Option<PassedOver>,
    /// For each comparison filed on its own, innermost last, what its derivation has read of the unfoldings around it.
    rested: Vec<Rested>,
}

impl Asking {
    /// Whether reduction is plain.
    pub fn plain(&self) -> bool {
        self.plain
    }

    /// Make reduction plain or asking, answering what it was: the two halves of the bracket that reads a term plainly.
    pub fn set_plain(&mut self, plain: bool) -> bool {
        std::mem::replace(&mut self.plain, plain)
    }

    /// A judgment's reduction is putting a question to conversion. Its answer rests on the level constraints that stand, so a scope that is rolled back with constraints withdrawn after one was asked inside it clears what was reduced meanwhile.
    pub fn note_question(&mut self) {
        self.questions += 1;
    }

    /// How many questions reduction has put to conversion.
    pub fn questions(&self) -> u64 {
        self.questions
    }

    /// A question asked with nothing committed was answered no because answering yes would have committed a solution or a level constraint, a form was answered by no spelling in view while one rests on what a solution could move, or a type was read for no proposition while its sort was open. The answer can change once the solver moves, so a reduct taken across it is remembered only until it does.
    pub fn note_declined(&mut self) {
        self.declined += 1;
    }

    /// How many questions have been declined for a commit.
    pub fn declined(&self) -> u64 {
        self.declined
    }

    /// Reduction asked what a metavariable is and no solution has reached it, or was answered by a remembered form that waits on one. The form being reduced waits on it as well, and its reduct is remembered until a solution lands.
    pub fn note_unsolved(&mut self) {
        self.unsolved += 1;
    }

    /// How many times reduction has met a metavariable no solution has reached.
    pub fn unsolved(&self) -> u64 {
        self.unsolved
    }

    /// Enter or leave a question asked with nothing committed, answering what stood before: one is entered with nothing passed over, and what leaving it reads back says what was.
    pub fn withhold(&mut self, passed_over: Option<PassedOver>) -> Option<PassedOver> {
        std::mem::replace(&mut self.passed_over, passed_over)
    }

    /// Whether conversion is answering a question asked with nothing committed, where it joins no two levels.
    pub fn withholding(&self) -> bool {
        self.passed_over.is_some()
    }

    /// A level equation was withheld inside the question conversion is answering.
    pub fn note_withheld(&mut self) {
        if let Some(passed_over) = &mut self.passed_over {
            passed_over.withheld += 1;
        }
    }

    /// A weak equation was met inside the question conversion is answering.
    pub fn note_weak(&mut self) {
        if let Some(passed_over) = &mut self.passed_over {
            passed_over.weak += 1;
        }
    }

    /// What has been passed over inside the question conversion is answering: nothing where it is answering none.
    pub fn passed_over(&self) -> PassedOver {
        self.passed_over.unwrap_or_default()
    }

    /// Begin a comparison filed on its own: what its derivation reads of the unfoldings around it, [`Asking::end_rested`] hands back.
    pub fn begin_rested(&mut self) {
        self.rested.push(Rested::default());
    }

    /// End the innermost comparison filed on its own, handing back what its derivation read, which the comparison around it rests on too.
    pub fn end_rested(&mut self) -> Rested {
        let rested = self.rested.pop().expect("every comparison ended was begun");
        self.rest_on(&rested);
        rested
    }

    /// End the innermost comparison filed on its own as one nothing around it rests on: a refused comparison asked again for its report ([`parted`](crate::parted)), which is no part of the judgment it reports.
    pub fn end_rested_aside(&mut self) {
        self.rested.pop().expect("every comparison ended was begun");
    }

    /// The comparison in hand rests on what another read.
    pub fn rest_on(&mut self, rested: &Rested) {
        if let Some(own) = self.rested.last_mut() {
            own.join(rested);
        }
    }

    /// The comparison in hand unfolded `this` against `that`, which the path held not.
    pub fn note_unfolded(&mut self, this: &Term, that: &Term) {
        self.rest_on(&Rested {
            unfolded: vec![(this.clone(), that.clone())],
            ..Rested::default()
        });
    }

    /// The comparison in hand met `this` against `that` inside their own unfolding, and left them apart or waiting for it.
    pub fn note_met_again(&mut self, this: &Term, that: &Term) {
        self.rest_on(&Rested {
            met_again: vec![(this.clone(), that.clone())],
            ..Rested::default()
        });
    }
}
