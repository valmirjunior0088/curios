//! The context's door to the hearing it was handed: the one declaration whose judgments are written, open only while an item declaring it is judged ([`Hearing`]), and where the context stands among the judgments it writes there.
//!
//! **Work that waits is retried as a judgment of its own.** Work parked to wait — a check whose expected type is not yet known, a bound whose statement is not, a comparison a metavariable holds up — waits in the judgment in force as it parks, which concludes `blocked` where such work waits in the store still as it closes, and a flow leads to its retry out of that judgment's end, or, for a comparison, out of the attempt that waited on its problem ([`Problem`](crate::Problem)). Whatever runs the work again opens a `retry` asking what the work asks, which ends that flow where it begins and is in force while the work runs, so the work's judgments are read beneath it and work that parks again waits in it ([`FLOW_OUT`], [`FLOW_IN`]). Witness resolution writes no judgment, and is retried as none.

use {
    crate::{Context, Entailed, Error, ParkedWork, Refusal, level_judged},
    curios_core::{
        Build, Exhaustion, Global, Hearing, MetavarId, MetavarOrigin, Term, UniverseContext,
        UniverseError,
    },
    curios_surface::{Lowered, Spellable, Spelling},
    curios_tracing::{
        BLOCKED, FAILED, FLOW_IN, FLOW_OUT, HOLDS, MISMATCH, OUTCOME, judged,
        tracing::{Span, field::Empty, span::EnteredSpan},
    },
    std::{fmt, rc::Rc},
};

#[cfg(test)]
mod tests;

/// A hearing as the elaborator is handed it: what both checkers write through, beside the spelling its notation is, which writes a lowered term as the hearing writes Core.
#[derive(Clone)]
pub struct SpelledHearing {
    pub hearing: Rc<Hearing>,
    pub spelling: Rc<Spelling>,
}

// The spelling is the hearing's notation again, which the hearing's own `Debug` leaves out.
impl fmt::Debug for SpelledHearing {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("SpelledHearing")
            .field("hearing", &self.hearing)
            .finish_non_exhaustive()
    }
}

/// What the context writes a declaration's judgments through, and the judgment in force there.
#[derive(Debug, Default)]
pub struct Docket {
    /// The hearing handed, where a declaration's judgments are asked for.
    heard: Option<SpelledHearing>,
    /// The innermost judgment the context is making, which work parked inside it waits in.
    judgment: Option<InForce>,
}

/// A judgment the context holds in force: its number, which work parked inside it waits as, and its span, which a flow out of it is recorded on.
#[derive(Debug, Clone)]
pub struct InForce {
    pub number: u64,
    pub span: Span,
}

/// A judgment the context opened: the one in force until it is closed, which puts back the one it was begun inside.
pub struct OpenJudgment {
    number: u64,
    enclosing: Option<InForce>,
    span: EnteredSpan,
}

/// A typing judgment the context opened ([`Context::open_typing`]), closed by [`Context::close_typing`].
pub struct OpenTyping {
    judgment: OpenJudgment,
    hearing: Rc<Hearing>,
    /// Whether the judgment asks what type the term has, which it answers in a field.
    inferring: bool,
}

impl Context<'_> {
    /// Hand this context `heard`, open while it judges an item declaring the declaration asked.
    pub fn hear(&mut self, heard: Option<SpelledHearing>) {
        self.typing.docket.heard = heard;
    }

    /// Take the hearing handed out of force, for a question no judgment of the declaration is part of: a refused comparison asked again for its report ([`parted`](crate::parted)). [`Context::hear`] hands it back.
    pub(crate) fn set_hearing_aside(&mut self) -> Option<SpelledHearing> {
        self.typing.docket.heard.take()
    }

    /// Open the hearing while the item judged next declares `declared`, where one of them is the declaration asked ([`Hearing::open`]).
    pub(crate) fn open_hearing(&self, declared: &[Global]) {
        if let Some(heard) = &self.typing.docket.heard {
            heard.hearing.open(declared);
        }
    }

    /// Close the hearing: what follows the item judged is no judgment of it, and no judgment of it is in force.
    pub(crate) fn close_hearing(&mut self) {
        if let Some(heard) = &self.typing.docket.heard {
            heard.hearing.close();
        }
        self.typing.docket.judgment = None;
    }

    /// The hearing a judgment is written through, while this context judges an item declaring the declaration asked, and none anywhere else: what its reduction answers ([`Reducer::hearing`](curios_core::Reducer::hearing)).
    pub(crate) fn hearing_in_force(&self) -> Option<Rc<Hearing>> {
        self.heard_in_force().map(|heard| Rc::clone(&heard.hearing))
    }

    /// [`Context::hearing_in_force`], beside the spelling a lowered term is written in.
    fn heard_in_force(&self) -> Option<&SpelledHearing> {
        self.typing
            .docket
            .heard
            .as_ref()
            .filter(|heard| heard.hearing.is_open())
    }

    /// Open the judgment whether `term` has `expected`, or, with none, what type it has, where the hearing is in force: it is the judgment in force until [`Context::close_typing`] closes it.
    pub(crate) fn open_typing(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
    ) -> Option<OpenTyping> {
        let heard = self.heard_in_force()?;
        let hearing = Rc::clone(&heard.hearing);
        let written = term.spelled(&heard.spelling).to_string();
        let question = match expected {
            Some(expected) => hearing.checks(&written, expected),
            None => written,
        };
        let span = judged!(Hearing::TYPING, question, "type" = Empty).entered();

        Some(OpenTyping {
            judgment: self.begin(&hearing, span),
            hearing,
            inferring: expected.is_none(),
        })
    }

    /// Close `typing` on what it concluded: the refusal `typed` holds, or `blocked` where work parked inside it waits still, and the type inferred where that was asked.
    pub(crate) fn close_typing(&mut self, typing: OpenTyping, typed: &Result<(Term, Term), Error>) {
        let OpenTyping {
            judgment,
            hearing,
            inferring,
        } = typing;
        if let (true, Ok((_, type_))) = (inferring, typed) {
            judgment.span.record("type", &*hearing.term(type_));
        }
        let outcome = self.verdict(judgment.number, typed);
        self.conclude(judgment, outcome);
    }

    /// Open the judgment whether `bound` follows from the facts in scope, where the hearing is in force: the one in force until [`Context::close_entailment`] closes it, so the check of a proof written for it reads beneath it.
    pub(crate) fn open_entailment(&mut self, bound: &Term) -> Option<OpenJudgment> {
        let hearing = self.hearing_in_force()?;
        let span = judged!(Hearing::ENTAILMENT, hearing.term(bound)).entered();

        Some(self.begin(&hearing, span))
    }

    /// Close `entailment` on what the procedure concluded: a proof holds, a refusal is a mismatch, out of which a flow leads to whatever reports the refusal, the refusal holding its id ([`Refusal::flow`]), and a spent budget is no verdict.
    pub(crate) fn close_entailment(
        &mut self,
        entailment: Option<OpenJudgment>,
        entailed: &mut Result<Entailed, Error>,
    ) {
        let Some(entailment) = entailment else {
            return;
        };
        let outcome = match entailed {
            Ok(Entailed::Proved(_)) => HOLDS,
            Ok(Entailed::Refused(refusal)) => {
                if let Some(flow) = self.flow_out(&entailment.span) {
                    refusal.concluding(flow);
                }
                MISMATCH
            }
            Err(error) if error.refusal().is_some() => FAILED,
            Err(error) if error.is_undecided() => BLOCKED,
            Err(_) => MISMATCH,
        };
        self.conclude(entailment, outcome);
    }

    /// Judge hole `id`, born of `origin`, which the item judged closes on unsolved, where the hearing is in force: a `solution` of none, `?m : T` as the hole was born, refused, ending the flow out of the judgment that refused its bound where one did, so that refusal is read beneath it ([`FLOW_IN`]). It is written outside every other judgment, the item's judgments having closed.
    pub(crate) fn judge_unsolved(&self, id: MetavarId, origin: &MetavarOrigin) {
        let Some(hearing) = self.hearing_in_force() else {
            return;
        };
        let hole = hearing.term(&Term::metavar_birthed(id, origin.clone(), Vec::new()));
        let entry = self.metavar_entry(id);
        let question = match entry {
            Some(entry) => hearing.checks(&hole, entry.result()),
            None => hole.to_string(),
        };
        let judged = judged!(
            Hearing::SOLUTION,
            question,
            { FLOW_IN } = entry
                .and_then(|entry| entry.refusal())
                .and_then(Refusal::flow)
        )
        .entered();
        judged.record(OUTCOME, MISMATCH);
    }

    /// Judge hole `inner`, born of `origin`, solved by `stand_in`, the stand-in a restriction planned it: a `solution` that holds, its check the restriction, where the hearing is in force.
    pub(crate) fn judge_restriction(
        &self,
        inner: MetavarId,
        origin: &MetavarOrigin,
        stand_in: &Term,
    ) {
        let Some(hearing) = self.hearing_in_force() else {
            return;
        };
        let judged = judged!(
            Hearing::SOLUTION,
            hearing.solves(
                &Term::metavar_birthed(inner, origin.clone(), Vec::new()),
                stand_in
            ),
            check = "restriction"
        )
        .entered();
        judged.record(OUTCOME, HOLDS);
    }

    /// Open the judgment whether the level constraints the item closes on have a model, where the hearing is in force, its question those constraints: the one in force until [`Context::close_levels`] closes it.
    pub(crate) fn open_levels(&mut self) -> Option<OpenJudgment> {
        let hearing = self.hearing_in_force()?;
        let span = judged!(
            Hearing::LEVELS,
            hearing.constraints(self.universes().constraints())
        )
        .entered();

        Some(self.begin(&hearing, span))
    }

    /// Close `levels` on what closing them concluded: a scheme holds, a conflict is a mismatch, and anything else stopped short of a verdict. Beneath it, each weak equation the close dropped is judged a mismatch, the store refusing it, and then, where the levels conflict, each constraint of the least conflict the store holds.
    pub(crate) fn close_levels(
        &mut self,
        levels: Option<OpenJudgment>,
        closed: &Result<UniverseContext, UniverseError>,
    ) {
        let Some(levels) = levels else {
            return;
        };
        if let Some(hearing) = self.hearing_in_force() {
            for (left, right) in self.universes().dropped_weak() {
                level_judged(hearing.equates(left, right), MISMATCH);
            }
            if let Err(UniverseError::Inconsistency { .. }) = closed {
                for constraint in self.universes().least_conflict() {
                    level_judged(
                        hearing.bounds(&constraint.lower, &constraint.upper),
                        MISMATCH,
                    );
                }
            }
        }
        let outcome = match closed {
            Ok(_) => HOLDS,
            Err(UniverseError::Inconsistency { .. }) => MISMATCH,
            Err(_) => FAILED,
        };
        self.conclude(levels, outcome);
    }

    /// What a retry of `work`, taken out of the store to run again, asks where the hearing is in force: what the work asks itself — a check its typing, a bound its entailment, a comparison its problem. None for a witness goal, whose resolution writes no judgment.
    pub(crate) fn retried(&self, work: &ParkedWork) -> Option<String> {
        let heard = self.heard_in_force()?;
        let hearing = &heard.hearing;
        match work {
            ParkedWork::Checking { term, expected, .. } => {
                Some(hearing.checks(&term.spelled(&heard.spelling).to_string(), &expected.type_))
            }
            ParkedWork::Discharge { bound, .. } => Some(hearing.term(bound).to_string()),
            ParkedWork::Conversion { problem, .. } => Some(problem.asked(hearing)),
            ParkedWork::Witness { .. } => None,
        }
    }

    /// Run `retry`, work taken out of the store to run again, as a judgment of its own where `question` was written of it ([`Context::retried`]): a `retry` asking it, ending `flow`, the flow the work waited on, which is read beneath the judgment that flow leads out of. It is in force while the work runs, so the work's judgments are read beneath it and work that parks again waits in it, and it concludes as the work does, `blocked` where work parked inside it waits still.
    pub(crate) fn retrying<T>(
        &mut self,
        question: Option<String>,
        flow: Option<u64>,
        retry: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let (Some(question), Some(hearing)) = (question, self.hearing_in_force()) else {
            return retry(self);
        };
        let span = judged!(Hearing::RETRY, question, { FLOW_IN } = flow).entered();
        let judgment = self.begin(&hearing, span);
        let retried = retry(self);
        let outcome = self.verdict(judgment.number, &retried);
        self.conclude(judgment, outcome);

        retried
    }

    /// What the judgment numbered `number` concludes of `done`, the work it judged: the refusal `done` holds, or `blocked` where work parked inside it waits still.
    fn verdict<T>(&self, number: u64, done: &Result<T, Error>) -> &'static str {
        match done {
            Ok(_) if self.underway.attempt.solutions.waits_inside(number) => BLOCKED,
            Ok(_) => HOLDS,
            // A spent budget is no verdict on the term, and a question an oracle left undecided where a site would have parked waits as parked work does; every other refusal, a report built only where it is shown included, is the term refused at the type.
            Err(error) if error.refusal().is_some() => FAILED,
            Err(error) if error.is_undecided() => BLOCKED,
            Err(_) => MISMATCH,
        }
    }

    /// Begin a judgment, numbered by `hearing`, whose slice is `span`: the one in force until [`Context::conclude`] closes it.
    fn begin(&mut self, hearing: &Hearing, span: EnteredSpan) -> OpenJudgment {
        let number = hearing.number();

        OpenJudgment {
            number,
            enclosing: self.enter_judgment(number, &span),
            span,
        }
    }

    /// Close `judgment` on `outcome`, putting back in force the one it was begun inside.
    fn conclude(&mut self, judgment: OpenJudgment, outcome: &str) {
        self.leave_judgment(judgment.enclosing);
        judgment.span.record(OUTCOME, outcome);
    }

    /// Draw a flow out of `span`'s end where the hearing is in force: an id from its count, recorded on the span ([`FLOW_OUT`]), which the slice the flow leads to ends where it begins.
    pub(crate) fn flow_out(&self, span: &Span) -> Option<u64> {
        let flow = self.hearing_in_force()?.number();
        span.record(FLOW_OUT, flow);

        Some(flow)
    }

    /// The judgment `work` waits in, parked now: the judgment in force, which concludes `blocked` while it waits there; none for a witness goal, whose resolution writes no judgment.
    pub(crate) fn waiting(&self, work: &ParkedWork) -> Option<u64> {
        match work {
            ParkedWork::Witness { .. } => None,
            _ => self
                .typing
                .docket
                .judgment
                .as_ref()
                .map(|judgment| judgment.number),
        }
    }

    /// The flow a retry of `work`, parked now, ends: a comparison's own, drawn out of the attempt that waited on its problem, taken off the problem, and for a check or a bound one drawn now out of the judgment in force. None for a witness goal, whose resolution writes no judgment.
    pub(crate) fn waiting_flow(&self, work: &mut ParkedWork) -> Option<u64> {
        match work {
            ParkedWork::Conversion { problem, .. } => problem.flow.take(),
            ParkedWork::Checking { .. } | ParkedWork::Discharge { .. } => {
                let judgment = self.typing.docket.judgment.as_ref()?;
                self.flow_out(&judgment.span)
            }
            ParkedWork::Witness { .. } => None,
        }
    }

    /// Make the judgment numbered `number`, whose slice is `span`, the one in force, answering the one it was begun inside, which [`Context::leave_judgment`] puts back.
    pub(crate) fn enter_judgment(&mut self, number: u64, span: &Span) -> Option<InForce> {
        self.typing.docket.judgment.replace(InForce {
            number,
            span: span.clone(),
        })
    }

    /// Put `enclosing` back in force, as the judgment begun inside it ends.
    pub(crate) fn leave_judgment(&mut self, enclosing: Option<InForce>) {
        self.typing.docket.judgment = enclosing;
    }
}
