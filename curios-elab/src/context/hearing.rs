//! The context's door to the hearing it was handed: the one declaration whose judgments are written, open only while an item declaring it is judged ([`Hearing`]), and where the context stands among the judgments it writes there.
//!
//! **A judgment that waits is resumed beneath itself.** Work parked to wait — a check whose expected type is not yet known, a bound whose statement is not — names the judgment in force as it parked, which concludes `blocked` where such work waits in the store still as it closes; whatever runs that work again puts that judgment back in force, and each judgment begun directly inside it names that one as the one it continues ([`POSED_BY`]). A comparison names the attempt that waited on its own problem ([`Problem`](crate::Problem)), and witness resolution writes no judgment.

use {
    crate::{Context, Entailed, Error, ParkedWork, Refusal, level_judged},
    curios_core::{
        Build, Exhaustion, Global, Hearing, MetavarId, MetavarOrigin, Term, UniverseContext,
        UniverseError,
    },
    curios_surface::{Lowered, Spellable, Spelling},
    curios_tracing::{
        BLOCKED, FAILED, HOLDS, MISMATCH, OUTCOME, POSED_BY, REFUSED_BY, judged,
        tracing::{field::Empty, span::EnteredSpan},
    },
    std::{fmt, rc::Rc},
};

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

/// What the context writes a declaration's judgments through, and the judgments it has in hand there: the one in force, and the one resumed.
#[derive(Debug, Default)]
pub struct Docket {
    /// The hearing handed, where a declaration's judgments are asked for.
    heard: Option<SpelledHearing>,
    /// The number of the innermost judgment the context is making, which work parked inside it names as the one that waited.
    judgment: Option<u64>,
    /// The judgment the work run again continues, which each judgment it writes directly names ([`Context::continued`]).
    resumed: Option<u64>,
}

/// A judgment the context opened: the one in force until it is closed, which puts back the one it was begun inside.
pub struct OpenJudgment {
    number: u64,
    enclosing: Option<u64>,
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

    /// Open the hearing while the item judged next declares `declared`, where one of them is the declaration asked ([`Hearing::open`]).
    pub(crate) fn open_hearing(&self, declared: &[Global]) {
        if let Some(heard) = &self.typing.docket.heard {
            heard.hearing.open(declared);
        }
    }

    /// Close the hearing: what follows the item judged is no judgment of it, and no judgment of it is in force or resumed.
    pub(crate) fn close_hearing(&mut self) {
        if let Some(heard) = &self.typing.docket.heard {
            heard.hearing.close();
        }
        self.typing.docket.judgment = None;
        self.typing.docket.resumed = None;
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
        let number = hearing.number();
        let span = judged!(
            Hearing::TYPING,
            number,
            question,
            { POSED_BY } = self.continued(),
            "type" = Empty
        )
        .entered();

        Some(OpenTyping {
            judgment: self.begin(number, span),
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
        let outcome = match typed {
            Ok(_)
                if self
                    .underway
                    .attempt
                    .solutions
                    .waits_inside(judgment.number) =>
            {
                BLOCKED
            }
            Ok(_) => HOLDS,
            // A spent budget is no verdict on the term; every other refusal, a report built only where it is shown included, is the term refused at the type.
            Err(error) if error.refusal().is_some() => FAILED,
            Err(_) => MISMATCH,
        };
        self.conclude(judgment, outcome);
    }

    /// Open the judgment whether `bound` follows from the facts in scope, where the hearing is in force: the one in force until [`Context::close_entailment`] closes it, so the check of a proof written for it reads beneath it.
    pub(crate) fn open_entailment(&mut self, bound: &Term) -> Option<OpenJudgment> {
        let hearing = self.hearing_in_force()?;
        let number = hearing.number();
        let span = judged!(
            Hearing::ENTAILMENT,
            number,
            hearing.term(bound),
            { POSED_BY } = self.continued()
        )
        .entered();

        Some(self.begin(number, span))
    }

    /// Close `entailment` on what the procedure concluded: a proof holds, a refusal is a mismatch, which the refusal names as the judgment it concludes, and a spent budget is no verdict.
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
                refusal.concluding(entailment.number);
                MISMATCH
            }
            Err(error) if error.refusal().is_some() => FAILED,
            Err(_) => MISMATCH,
        };
        self.conclude(entailment, outcome);
    }

    /// Judge hole `id`, born of `origin`, which the item judged closes on unsolved, where the hearing is in force: a `solution` of none, `?m : T` as the hole was born, refused, naming the judgment that refused its bound where one did ([`REFUSED_BY`]). It is written outside every other judgment, the item's judgments having closed.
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
            hearing.number(),
            question,
            { REFUSED_BY } = entry
                .and_then(|entry| entry.refusal())
                .and_then(Refusal::judgment)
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
            hearing.number(),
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
        let number = hearing.number();
        let span = judged!(
            Hearing::LEVELS,
            number,
            hearing.constraints(self.universes().constraints())
        )
        .entered();

        Some(self.begin(number, span))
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
                level_judged(&hearing, hearing.equates(left, right), MISMATCH);
            }
            if let Err(UniverseError::Inconsistency { .. }) = closed {
                for constraint in self.universes().least_conflict() {
                    level_judged(
                        &hearing,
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

    /// Begin judgment `number`, whose slice is `span`: the one in force until [`Context::conclude`] closes it.
    fn begin(&mut self, number: u64, span: EnteredSpan) -> OpenJudgment {
        OpenJudgment {
            number,
            enclosing: self.enter_judgment(number),
            span,
        }
    }

    /// Close `judgment` on `outcome`, putting back in force the one it was begun inside.
    fn conclude(&mut self, judgment: OpenJudgment, outcome: &str) {
        self.leave_judgment(judgment.enclosing);
        judgment.span.record(OUTCOME, outcome);
    }

    /// The judgment `work` waits as, parked now: the judgment in force, for a check or a bound whose retry writes a judgment beneath it; none for a comparison, whose problem names the attempt that waited, or a witness goal, whose resolution writes none.
    pub(crate) fn waiting(&self, work: &ParkedWork) -> Option<u64> {
        match work {
            ParkedWork::Checking { .. } | ParkedWork::Discharge { .. } => {
                self.typing.docket.judgment
            }
            ParkedWork::Conversion { .. } | ParkedWork::Witness { .. } => None,
        }
    }

    /// Make judgment `number` the one in force, answering the one it was begun inside, which [`Context::leave_judgment`] puts back.
    pub(crate) fn enter_judgment(&mut self, number: u64) -> Option<u64> {
        self.typing.docket.judgment.replace(number)
    }

    /// Put `enclosing` back in force, as the judgment begun inside it ends.
    pub(crate) fn leave_judgment(&mut self, enclosing: Option<u64>) {
        self.typing.docket.judgment = enclosing;
    }

    /// The judgment one begun now continues, where it is begun directly inside work run again: the judgment that waited for that work, still the one in force.
    pub(crate) fn continued(&self) -> Option<u64> {
        let docket = &self.typing.docket;
        docket.resumed.filter(|_| docket.judgment == docket.resumed)
    }

    /// Run `work` again, parked work that waited as `waited`, taken out of the store: that judgment back in force while it runs, so work that waits again is parked inside it again ([`Context::waiting`]), and named by each judgment begun directly inside it as the one it continues ([`Context::continued`]).
    pub(crate) fn resuming<T>(
        &mut self,
        waited: Option<u64>,
        work: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let (enclosing, continuing) = (self.typing.docket.judgment, self.typing.docket.resumed);
        if waited.is_some() {
            self.typing.docket.judgment = waited;
            self.typing.docket.resumed = waited;
        }
        let resumed = work(self);
        self.typing.docket.judgment = enclosing;
        self.typing.docket.resumed = continuing;

        resumed
    }
}
