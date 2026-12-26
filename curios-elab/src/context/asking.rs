//! The questions a judgment's reduction puts to conversion.
//!
//! Reduction is plain or it asks. At a stuck fold, a missed equation or a stuck elimination's atoms it may put a question to the elaborator's conversion, whose answer rests on the solutions and the level constraints that stand; a question reduction puts to conversion is itself answered by plain reduction, which is what ends the regress, and a shared analysis reads a term plainly too, since totality may rest on no verdict of conversion's. [`Asking`] is the state of that protocol: whether reduction is plain now, whether conversion is answering a question with nothing committed, and the counts a remembered reduct is held against.

use curios_core::Term;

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
    /// Whether a level equation has been withheld inside the question conversion is answering with nothing committed; `None` where it is answering none.
    withheld: Option<bool>,
    /// How many pairs of heads conversion has met inside their own unfolding and left apart: a verdict reached across one rests on what was being unfolded there.
    apart: u64,
    /// How many level equations conversion has withheld inside the questions it answered with nothing committed: an answer other than yes reached across one is what the solver's next join could answer otherwise.
    withholdings: u64,
    /// For each comparison filed on its own, innermost last, the pairs of heads its derivation has unfolded, each once: what the verdict it reaches rests on ([`Asking::end_unfolded`]).
    unfolded: Vec<Vec<(Term, Term)>>,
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

    /// A question asked with nothing committed was answered no because answering yes would have committed a solution or a level constraint, or a form was answered by no spelling in view while one rests on what a solution could move. The answer can change once the solver moves, so a reduct taken across it is remembered only until it does.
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

    /// A pair of heads was met inside its own unfolding and left apart.
    pub fn note_apart(&mut self) {
        self.apart += 1;
    }

    /// How many pairs have been left apart inside their own unfolding.
    pub fn apart(&self) -> u64 {
        self.apart
    }

    /// Enter or leave a question asked with nothing committed, answering what stood before: one is entered with `Some(false)`, and what leaving it reads back says whether a level equation was withheld inside it.
    pub fn withhold(&mut self, withheld: Option<bool>) -> Option<bool> {
        std::mem::replace(&mut self.withheld, withheld)
    }

    /// Whether conversion is answering a question asked with nothing committed, where it joins no two levels.
    pub fn withholding(&self) -> bool {
        self.withheld.is_some()
    }

    /// A level equation was withheld inside the question conversion is answering.
    pub fn note_withheld(&mut self) {
        if let Some(withheld) = &mut self.withheld {
            *withheld = true;
            self.withholdings += 1;
        }
    }

    /// How many level equations have been withheld.
    pub fn withholdings(&self) -> u64 {
        self.withholdings
    }

    /// Begin a comparison filed on its own, whose derivation's unfolded pairs [`Asking::end_unfolded`] hands back.
    pub fn begin_unfolded(&mut self) {
        self.unfolded.push(Vec::new());
    }

    /// End the innermost comparison filed on its own, handing back the pairs its derivation unfolded, which the comparison around it rests on too.
    pub fn end_unfolded(&mut self) -> Vec<(Term, Term)> {
        let unfolded = self
            .unfolded
            .pop()
            .expect("every comparison ended was begun");
        self.rest_on(&unfolded);
        unfolded
    }

    /// End the innermost comparison filed on its own as one nothing around it rests on: a refused comparison asked again for its report ([`parted`](crate::parted)), which is no part of the judgment it reports.
    pub fn end_unfolded_aside(&mut self) {
        self.unfolded
            .pop()
            .expect("every comparison ended was begun");
    }

    /// The comparison in hand rests on `pairs` having been unfolded.
    pub fn rest_on(&mut self, pairs: &[(Term, Term)]) {
        let Some(rested) = self.unfolded.last_mut() else {
            return;
        };
        for pair in pairs {
            if !rested.contains(pair) {
                rested.push(pair.clone());
            }
        }
    }
}
