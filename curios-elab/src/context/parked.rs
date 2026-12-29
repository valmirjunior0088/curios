//! The context's doors to parked work: what waits on an unsolved metavariable and the frames it waits under, and the brackets a question is asked in.

use {
    super::{Bracket, HeldSpines, MetaKind},
    crate::{
        AwaitId, Context, Conversion, Converted, Error, HeldFrames, Met, ParkedChoice,
        ParkedConversion, ParkedProblem, ParkedWork, ReaderScope, Scoped, ShapedLiteral, Sought,
        UnsortedSlot,
    },
    curios_common::Keyed,
    curios_core::{
        Bound, Build, Extent, Mention, Metavar, MetavarId, MetavarOrigin, Term, WitnessOrigin,
    },
    curios_surface::{Lowered, LoweredNumLit},
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet},
};

impl<'s> Context<'s> {
    /// [`Frames::hold`](super::Frames::hold): the frames above the base as they stand, which a parked problem takes where it parks and a metavariable where it is born.
    pub(crate) fn hold_frames(&mut self) -> HeldFrames {
        self.typing.frames.hold()
    }

    /// Run `work`, a judgment made for what holds `held`, standing on those frames: the live frames above the base are set aside, the held ones stand in their place, `work` runs in a frame of its own above them, and the live ones come back. A parked problem's retry is this, decided in exactly the context the problem parked in.
    ///
    /// A retry is scheduled wherever a solution lands — a turnaround inside the same item, a nested or sibling arm, the drain after the item — and the live context at that point is not the problem's. Running on top of it would go wrong both ways: an arm's re-typed local would lose to the same name live at its unspecialized type when the retry runs outside the arm, and a nested arm's re-typings and refinements would decide a problem from an arm outside it. Standing on the frames held makes the verdict a function of the problem and its context alone, which is what parking promises.
    ///
    /// **Nothing is assumed, defined or registered again**, so the frame an entry stands in is the frame it was registered in: two guards, one read under the other, stand one under the other, and a guard's reduced spelling is the one its frame settled. What `work` writes is written to its own frame and goes with it, and what parks or is born meanwhile holds the frames stood on and that frame.
    ///
    /// **The caches are told what a context rebuilt told them.** A reduct taken with a refinement in view must not answer where it is not, nor the other way round, and neither must one taken under a definition the frames held state otherwise than the live context does. So where the frames set aside or stood on hold a refinement, whether or not they are the same frames, or define a name otherwise, the stand is a bracket: the live window's reducts are set aside and handed back where it ends ([`Caches::enter_window`](super::Caches::enter_window)), what is reduced standing on the held frames is its own, and the elaborations clear at both ends. A definition the held frames bring into view that the live context lacks is a fresh one to the reducts stuck on its absence, and goes at the end as a frame's definitions go; and the binders in view are a write.
    pub(crate) fn standing_on<R>(
        &mut self,
        held: &HeldFrames,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        profile!("ctx::standing_on");
        let set_aside_refined = self.typing.frames.locally_refined();
        let stood_on_refined = held.refined();
        // What the frames held define that the frames in view do not, or define otherwise.
        let mut fresh = Vec::new();
        let mut redefined = false;
        for (name, entry) in self.typing.frames.held_definitions_apart(held) {
            match self.typing.frames.definition(&name) {
                Some(live) if live.body() == entry.body() && live.kind() == entry.kind() => {}
                Some(_) => redefined = true,
                None => fresh.push(name),
            }
        }

        let windowed = set_aside_refined || stood_on_refined || redefined;
        if windowed {
            self.typing.caches.enter_window(Bracket::Stand, None);
            self.typing.caches.invalidate_for_stand();
        }
        if held.binds() || stood_on_refined || redefined {
            self.typing.caches.note_write();
        }
        if redefined {
            self.typing.caches.note_redefinition();
        }
        for name in &fresh {
            let name = Mention::Local(*name);
            self.typing.caches.retain_reductions_without(&name);
            self.typing.frames.forget_spellings_naming(&name);
        }

        let enclosing = self.island().copied();
        let aside = self.typing.frames.stand_on(held);
        self.stood_elsewhere(enclosing);
        let result = self.with_frame(work);
        let stood = self.island().copied();
        self.typing.frames.stand_back(aside);
        self.stood_elsewhere(stood);

        match windowed {
            true => {
                self.typing.caches.leave_window();
                self.typing.caches.invalidate_for_stand();
            }
            false => self
                .typing
                .caches
                .invalidate_frame_exit(false, !fresh.is_empty()),
        }

        result
    }

    /// [`Context::standing_on`] with every frame set aside out of sight, so that `work` is answered as if the frames held were all there are: what an arm is asked once it has closed, asked while a match inside it is open, and what a candidate a guard set aside had refused is asked again. A bracket of its own within the stand's, since a reduct taken with a key set aside must not answer where none is, nor the other way round.
    pub(crate) fn standing_alone_on<R>(
        &mut self,
        held: &HeldFrames,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.standing_on(held, |context| {
            context.typing.caches.enter_window(Bracket::Stand, None);
            context.typing.caches.invalidate_for_stand();
            let aside = context.typing.frames.hide_aside();

            let result = work(context);

            context.typing.frames.show_aside(aside);
            context.typing.caches.leave_window();
            context.typing.caches.invalidate_for_stand();

            result
        })
    }

    /// [`Context::standing_alone_on`] no frame held, so that `work` is answered as if nothing of the scope stood: the frame it runs in is that of the member under way, where one is ([`Context::within_member`]), since what is asked so is asked of that declaration all the same, in the module it is declared in.
    pub(crate) fn standing_on_nothing<R>(&mut self, work: impl FnOnce(&mut Self) -> R) -> R {
        let member = self.typing.frames.member().copied();

        self.standing_alone_on(&HeldFrames::default(), |context| {
            if let Some(member) = member {
                let item = context.island().copied();
                context.typing.frames.open_member(member);
                context.stood_elsewhere(item);
            }

            work(context)
        })
    }

    /// Read `body` as a term that awaits: a metavariable born while it runs is awaited by it, and once it has read its parts and met its expectation it takes the choices left among the problems it awaits ([`Context::complete`]). A refusal completes nothing.
    pub(crate) fn awaiting<R>(
        &mut self,
        body: impl FnOnce(&mut Self) -> Result<R, Error>,
    ) -> Result<R, Error> {
        let (term, enclosing) = self.underway.attempt.solutions.enter_awaiting();
        let result = body(self).and_then(|read| self.complete(Some(term)).map(|()| read));
        self.underway
            .attempt
            .solutions
            .leave_awaiting(term, enclosing);

        result
    }

    /// Run `work`, a parked problem's retry, as awaited by the term that awaits what the problem watched, where one still stands, and by none where none does: the terms being read where the wake found it are not the problem's.
    pub(crate) fn retried_under<R>(
        &mut self,
        watching: &BTreeSet<MetavarId>,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let solutions = &mut self.underway.attempt.solutions;
        let awaiting = solutions.outermost(watching.iter().copied());
        let interrupted = solutions.read_under(awaiting);
        let result = work(self);
        self.underway.attempt.solutions.read_under(interrupted);

        result
    }

    /// [`Solutions::awaits_any`](super::Solutions::awaits_any).
    pub(crate) fn awaits_any(&self, term: &Term) -> bool {
        self.underway.attempt.solutions.awaits_any(term)
    }

    /// [`Solutions::may_be_given`](super::Solutions::may_be_given).
    pub(crate) fn may_be_given(&self, term: &Term) -> bool {
        self.underway.attempt.solutions.may_be_given(term)
    }

    /// [`Solutions::mark_match_result`](super::Solutions::mark_match_result).
    pub(crate) fn mark_match_result(&mut self, id: MetavarId) {
        self.underway.attempt.solutions.mark_match_result(id);
    }

    /// [`Solutions::is_match_result`](super::Solutions::is_match_result).
    pub(crate) fn is_match_result(&self, id: MetavarId) -> bool {
        self.underway.attempt.solutions.is_match_result(id)
    }

    /// Leave what `goal` waits on to the arms of the match about to be read at it ([`Solutions::leave_to_arms`](super::Solutions::leave_to_arms)).
    pub(crate) fn leave_to_arms(&mut self, goal: &Term) {
        let solutions = &mut self.underway.attempt.solutions;
        let open = solutions.unsolved_in([goal]);
        solutions.leave_to_arms(open);
    }

    /// Have the term being read await the unsolved metavariables of `term` that no standing term awaits ([`Solutions::adopt`](super::Solutions::adopt)).
    pub(crate) fn adopt(&mut self, term: &Term) {
        if term.has_metavar() {
            self.underway.attempt.solutions.adopt(term.metavars());
        }
    }

    /// [`Solutions::waiting_numerals`](super::Solutions::waiting_numerals).
    pub(crate) fn waiting_numerals(&self) -> BTreeMap<MetavarId, Vec<LoweredNumLit>> {
        self.underway.attempt.solutions.waiting_numerals()
    }

    /// [`Solutions::choices_awaited_by`](super::Solutions::choices_awaited_by).
    pub(crate) fn choices_awaited_by(
        &self,
        term: Option<AwaitId>,
    ) -> (Vec<ParkedChoice>, Vec<BTreeSet<MetavarId>>) {
        self.underway.attempt.solutions.choices_awaited_by(term)
    }

    /// [`Solutions::conversions_awaited_by`](super::Solutions::conversions_awaited_by).
    pub(crate) fn conversions_awaited_by(&self, term: Option<AwaitId>) -> Vec<ParkedConversion> {
        self.underway.attempt.solutions.conversions_awaited_by(term)
    }

    /// [`Solutions::note_disagreed`](super::Solutions::note_disagreed).
    pub(crate) fn note_disagreed(&mut self, at: u64) {
        self.underway.attempt.solutions.note_disagreed(at);
    }

    /// [`Solutions::drop_conversions`](super::Solutions::drop_conversions).
    pub(crate) fn drop_conversions(&mut self, at: &BTreeSet<u64>) {
        self.underway.attempt.solutions.drop_conversions(at);
    }

    /// [`Solutions::waiting_checks`](super::Solutions::waiting_checks).
    pub(crate) fn waiting_checks(&self) -> Vec<(Lowered, HeldFrames, BTreeSet<MetavarId>)> {
        self.underway.attempt.solutions.waiting_checks()
    }

    /// [`Solutions::witnesses_awaited_by`](super::Solutions::witnesses_awaited_by).
    pub(crate) fn witnesses_awaited_by(&self, term: Option<AwaitId>) -> Vec<MetavarId> {
        self.underway.attempt.solutions.witnesses_awaited_by(term)
    }

    /// [`Solutions::witnesses_ahead`](super::Solutions::witnesses_ahead).
    pub(crate) fn witnesses_ahead(&self, term: Option<AwaitId>) -> Vec<MetavarId> {
        self.underway.attempt.solutions.witnesses_ahead(term)
    }

    /// [`Solutions::take_witness`](super::Solutions::take_witness).
    pub(crate) fn take_witness(&mut self, slot: MetavarId) -> Option<ParkedProblem> {
        self.underway.attempt.solutions.take_witness(slot)
    }

    /// [`Solutions::choice_waiting_on`](super::Solutions::choice_waiting_on).
    pub(crate) fn choice_waiting_on(&self, id: MetavarId) -> Option<(Metavar, ParkedChoice)> {
        self.underway.attempt.solutions.choice_waiting_on(id)
    }

    /// [`Solutions::note_shaped`](super::Solutions::note_shaped).
    pub(crate) fn note_shaped(&mut self, shaped: ShapedLiteral) {
        self.underway.attempt.solutions.note_shaped(shaped);
    }

    /// [`Solutions::take_shaped`](super::Solutions::take_shaped).
    pub(crate) fn take_shaped(&mut self) -> Vec<ShapedLiteral> {
        self.underway.attempt.solutions.take_shaped()
    }

    /// [`Solutions::note_unsorted`](super::Solutions::note_unsorted).
    pub(crate) fn note_unsorted(&mut self, unsorted: UnsortedSlot) {
        self.underway.attempt.solutions.note_unsorted(unsorted);
    }

    /// [`Solutions::take_unsorted`](super::Solutions::take_unsorted).
    pub(crate) fn take_unsorted(&mut self) -> Vec<UnsortedSlot> {
        self.underway.attempt.solutions.take_unsorted()
    }

    /// Park blocked work: hold the local frames as they stand around it and record which unsolved metavariables could unblock it.
    pub(crate) fn park(&mut self, work: ParkedWork, origin: Lowered) {
        profile!("ctx::park");
        let frames = self.hold_frames();
        self.repark(work, origin, frames);
    }

    /// Re-park work that is still blocked after a retry, with the frames it held ([`Solutions::park`](super::Solutions::park)), stamping the write: waiting in the judgment in force ([`Context::waiting`]), with the flow its retry ends ([`Context::waiting_flow`]).
    pub(crate) fn repark(&mut self, mut work: ParkedWork, origin: Lowered, frames: HeldFrames) {
        self.typing.caches.note_write();
        let waited = self.waiting(&work);
        let flow = self.waiting_flow(&mut work);
        self.underway
            .attempt
            .solutions
            .park(work, origin, frames, waited, flow);
    }

    /// Whether any metavariable `terms` wait on is unsolved: one they mention, or one the solution of one they mention comes down to, as [`Solutions::unsolved_in`](super::Solutions::unsolved_in) collects them. Each solution is read once, and the reading stops at the first metavariable left open.
    ///
    /// **The one reading of waiting on a metavariable.** A term that mentions only solved metavariables may still wait on an open one: `pred(?a)`, a call kept whole because its unfolding is stuck on `?a`, names `?a` as written while `?a` is solved to the open `?b`. Read by mention, it waits on nothing, and a reduct remembered on that reading is handed back once `?b` is solved, as stuck as it was.
    pub(crate) fn any_unsolved<'a>(&self, terms: impl IntoIterator<Item = &'a Term>) -> bool {
        self.any_waited_on(terms, |_| false)
    }

    /// Whether `terms` name a member of the recursion being elaborated that has no body yet.
    pub(crate) fn waits_on_its_group<'a>(&self, terms: impl IntoIterator<Item = &'a Term>) -> bool {
        terms.into_iter().any(|term| {
            term.any_metavar(&mut |id| self.is_rec_slot(id) && self.metavar_solution(id).is_none())
        })
    }

    /// [`Context::any_unsolved`] but for what a member of the recursion being elaborated comes to: its slot is filled with the very body the question stands in, so to wait on what is open there is to wait on the question itself.
    pub(crate) fn any_unsolved_past_its_group<'a>(
        &self,
        terms: impl IntoIterator<Item = &'a Term>,
    ) -> bool {
        self.any_waited_on(terms, |id| self.is_rec_slot(id))
    }

    /// Whether `terms` come down to an unsolved metavariable, one that is `passed_over` read neither for itself nor for its solution.
    fn any_waited_on<'a>(
        &self,
        terms: impl IntoIterator<Item = &'a Term>,
        passed_over: impl Fn(MetavarId) -> bool,
    ) -> bool {
        let mut read = BTreeSet::new();
        let mut pending = terms.into_iter().cloned().collect::<Vec<_>>();
        while let Some(next) = pending.pop() {
            let open = next.any_metavar(&mut |id| {
                if passed_over(id) || !read.insert(id) {
                    return false;
                }
                match self.metavar_solution(id) {
                    Some(solution) => {
                        if solution.has_metavar() {
                            pending.push(solution.clone());
                        }
                        false
                    }
                    None => true,
                }
            });
            if open {
                return true;
            }
        }
        false
    }

    /// Mint the placeholder metavariable for a parked checking problem, or for a check already made ([`Context::handed_on`]): birthed like any hole — frozen Γ, identity spine — with no insertion provenance, and of its own kind, since its check is what fills it ([`MetaKind::Placeholder`]). If it survives unsolved, the item drain reports the parked problem at its origin before zonk could ever meet the placeholder.
    pub(crate) fn fresh_placeholder(
        &mut self,
        result: Term,
        extent: Option<Extent>,
    ) -> (MetavarId, Term) {
        let id = self.underway.attempt.solutions.mint();
        let (telescope, spine) = self.identity_snapshot();
        self.birth_metavar_as(id, telescope, Scoped::Held, result, MetaKind::Placeholder);
        let term = Term::metavar_birthed(id, MetavarOrigin::Hole, spine);

        let term = match extent {
            Some(extent) => term.with_extent(extent),
            None => term,
        };

        (id, term)
    }

    pub(crate) fn wake_parked(&mut self) -> Vec<ParkedProblem> {
        profile!("ctx::wake_parked");
        self.underway.attempt.solutions.wake_parked()
    }

    pub(crate) fn take_parked(&mut self) -> Vec<ParkedProblem> {
        self.underway.attempt.solutions.take_parked()
    }

    /// [`Solutions::take_checking`](super::Solutions::take_checking).
    pub(crate) fn take_checking(&mut self, placeholder: MetavarId) -> Option<ParkedProblem> {
        self.underway.attempt.solutions.take_checking(placeholder)
    }

    pub(crate) fn parked_len(&self) -> usize {
        self.underway.attempt.solutions.parked_len()
    }

    /// [`Solutions::awaits_a_proof`](super::Solutions::awaits_a_proof).
    pub(crate) fn awaits_a_proof(&self, id: MetavarId) -> bool {
        self.underway.attempt.solutions.awaits_a_proof(id)
    }

    pub(crate) fn has_newly_solved(&self) -> bool {
        self.underway.attempt.solutions.has_newly_solved()
    }

    /// [`Solutions::own_waits`](super::Solutions::own_waits).
    pub(crate) fn own_waits(&self) -> bool {
        self.underway.attempt.solutions.own_waits()
    }

    /// [`Solutions::own_terms_wait_on`](super::Solutions::own_terms_wait_on).
    pub(crate) fn own_terms_wait_on(&self) -> BTreeSet<MetavarId> {
        self.underway.attempt.solutions.own_terms_wait_on()
    }

    pub(crate) fn in_oracle(&self) -> bool {
        self.underway.attempt.solutions.in_oracle()
    }

    /// [`Solutions::imitates`](super::Solutions::imitates).
    pub(crate) fn imitates(&self) -> bool {
        self.underway.attempt.solutions.imitates()
    }

    /// Run `work`, a `!` reading its region's monad as `monad`, with an application of an unsolved metavariable imitated where conversion meets one: the region is the `!`'s expectation, so nothing read later bears on what its monad is.
    pub(crate) fn imitating<R>(
        &mut self,
        monad: MetavarId,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let before = self.underway.attempt.solutions.set_imitating(Some(monad));
        let result = work(self);
        self.underway.attempt.solutions.set_imitating(before);

        result
    }

    /// [`Solutions::reads_monad`](super::Solutions::reads_monad).
    pub(crate) fn reads_monad(&self, id: MetavarId) -> bool {
        self.underway.attempt.solutions.reads_monad(id)
    }

    /// [`Solutions::witness_goals_on`](super::Solutions::witness_goals_on).
    pub(crate) fn witness_goals_on(&self, id: MetavarId) -> Vec<(MetavarId, Term, WitnessOrigin)> {
        self.underway.attempt.solutions.witness_goals_on(id)
    }

    /// [`Solutions::conversions_on`](super::Solutions::conversions_on).
    pub(crate) fn conversions_on(&self, id: MetavarId) -> Vec<(Term, Term, HeldFrames)> {
        self.underway.attempt.solutions.conversions_on(id)
    }

    /// [`Solutions::literals_on`](super::Solutions::literals_on).
    pub(crate) fn literals_on(&self, ids: &BTreeSet<MetavarId>) -> Vec<ParkedChoice> {
        self.underway.attempt.solutions.literals_on(ids)
    }

    /// [`Solutions::holds_spines`](super::Solutions::holds_spines).
    pub(crate) fn holds_spines(&self) -> bool {
        self.underway.attempt.solutions.holds_spines()
    }

    /// What a completing term seeks of the conversion being asked with spines held, where one is.
    pub(crate) fn sought(&self) -> Option<Sought> {
        self.underway
            .attempt
            .solutions
            .held_spines()
            .map(HeldSpines::sought)
    }

    /// Whether two calls are compared at each step of their unfolding: a completing term holds spines, whichever it seeks of them, and conversion is not answering a question asked with nothing committed, which takes no agreement.
    pub(crate) fn takes_steps(&self) -> bool {
        !self.typing.asking.withholding() && self.holds_spines()
    }

    /// Whether what is sought is what two calls agree on and nothing a comparison that waits would solve beside it.
    pub(crate) fn seeks_agreement(&self) -> bool {
        self.takes_steps() && self.sought() == Some(Sought::Agreement)
    }

    /// [`Solutions::seeks_solution`](super::Solutions::seeks_solution).
    pub(crate) fn seeks_solution(&self) -> bool {
        self.underway.attempt.solutions.seeks_solution()
    }

    /// [`Solutions::guesses`](super::Solutions::guesses).
    pub(crate) fn guesses(&self) -> bool {
        self.underway.attempt.solutions.guesses()
    }

    /// [`HeldSpines::disagreement`](super::HeldSpines::disagreement), in the question asked with spines held where there is one.
    pub(crate) fn disagreement(
        &self,
        met: Met,
        conversion: &Keyed<Conversion>,
    ) -> Option<&Converted> {
        self.underway
            .attempt
            .solutions
            .held_spines()?
            .disagreement(met, conversion)
    }

    /// [`Solutions::note_disagreement`](super::Solutions::note_disagreement).
    pub(crate) fn note_disagreement(
        &mut self,
        met: Met,
        conversion: Keyed<Conversion>,
        converted: Converted,
    ) {
        self.underway
            .attempt
            .solutions
            .note_disagreement(met, conversion, converted);
    }

    /// Run `work`, a conversion a completing term awaits asked again for what is `sought` of it, with spines held: two calls of one head met in it agree where their arguments can be made to, by whatever that solves, and an application of an unsolved metavariable is imitated ([`Context::imitates`]).
    pub(crate) fn holding_spines<R>(
        &mut self,
        sought: Sought,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.with_spines(Some(HeldSpines::new(sought)), work)
    }

    /// Run `work`, the arguments of two calls compared at a step of the question that holds spines, for what they propose ([`HeldSpines::proposes`](super::HeldSpines::proposes)).
    pub(crate) fn proposing<R>(&mut self, work: impl FnOnce(&mut Self) -> R) -> R {
        let before = self.underway.attempt.solutions.set_proposes(true);
        let result = work(self);
        self.underway.attempt.solutions.set_proposes(before);

        result
    }

    /// Whether what conversion solves now is a step's proposal, which the two calls are asked again with ([`Context::proposing`]).
    pub(crate) fn proposes(&self) -> bool {
        self.underway
            .attempt
            .solutions
            .held_spines()
            .is_some_and(HeldSpines::proposes)
    }

    /// Run `work`, a comparison made inside a question that holds spines, with none held: as any pair is compared where it is first met.
    pub(crate) fn releasing_spines<R>(&mut self, work: impl FnOnce(&mut Self) -> R) -> R {
        self.with_spines(None, work)
    }

    /// Begin a question asked with nothing committed, or with levels alone, inside the one that holds spines where one does, answering that one for [`Context::end_inner_question`].
    ///
    /// **It holds the spines the outer one does, and remembers for itself.** Reduction asks one in the middle of a comparison, whether a form is what an arm's guard was asked of, and asks it by plain reduction in the view that guard's spelling was settled in, its own equation withheld ([`Context::settling`]). Two that do not agree there may where every equation stands, and a refusal remembered of the one would answer the other.
    ///
    /// Paired by hand, since these sit on conversion's recursion, where a closure is a stack frame a level.
    pub(crate) fn begin_inner_question(&mut self) -> Option<HeldSpines> {
        let solutions = &mut self.underway.attempt.solutions;
        let inner = solutions.held_spines().map(HeldSpines::unremembering);

        solutions.set_holding(inner)
    }

    /// End the question [`Context::begin_inner_question`] began, `outer` being what it answered.
    pub(crate) fn end_inner_question(&mut self, outer: Option<HeldSpines>) {
        self.underway.attempt.solutions.set_holding(outer);
    }

    fn with_spines<R>(
        &mut self,
        question: Option<HeldSpines>,
        work: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let before = self.underway.attempt.solutions.set_holding(question);
        let result = work(self);
        self.underway.attempt.solutions.set_holding(before);

        result
    }

    /// Run `question` apart from the judgment that asks it, and answer whether work of its own still waits, which goes with it: nothing that waited before is woken or completed inside, and representation privacy, which elaboration adjudicated for whoever asks, is not asked again.
    fn apart<R>(&mut self, question: impl FnOnce(&mut Self) -> R) -> (R, bool) {
        self.apart_here(|context| context.with_suppressed_privacy(question))
    }

    /// [`Context::apart`], the question asked where the declaration under way stands: what is private to its author is private to it.
    fn apart_here<R>(&mut self, question: impl FnOnce(&mut Self) -> R) -> (R, bool) {
        self.typing.caches.begin_oracle();
        let outside = self.underway.attempt.solutions.enter_oracle();
        let answered = question(self);
        let waits = self.underway.attempt.solutions.leave_oracle(outside);
        self.typing.caches.end_oracle();

        (answered, waits)
    }

    /// Run `question` as an *oracle*: elaboration asked what comes of a term, a solution's re-validation or a candidate's fit. The term is read as any other, and where something of its own still waits once it is, the question is undecided ([`Error::Undecided`]).
    pub(crate) fn with_oracle<T>(
        &mut self,
        question: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let answered = self.apart(|context| context.answered_whole(question));

        decided(answered)
    }

    /// [`Context::with_oracle`], asked where the declaration under way stands ([`Context::apart_here`]): of a term written for its author, in the place of one of theirs.
    pub(crate) fn with_oracle_here<T>(
        &mut self,
        question: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let answered = self.apart_here(|context| context.answered_whole(question));

        decided(answered)
    }

    /// What `question` answers, once what a solution of its own woke is answered too.
    fn answered_whole<T>(
        &mut self,
        question: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let answer = question(self)?;
        self.retry_parked()?;

        Ok(answer)
    }

    /// [`Context::with_oracle`] for a question put to conversion and the prover alone, neither of which leaves work of its own waiting.
    pub(crate) fn comparing<R>(&mut self, question: impl FnOnce(&mut Self) -> R) -> R {
        let (answer, waits) = self.apart(question);
        assert!(!waits, "a comparison leaves nothing waiting");

        answer
    }

    /// Whether `term`, just elaborated by a question, holds a hole nothing filled, read once what a solution of its own woke is answered. A bound the prover refuses is such a hole and waits on nothing, so an oracle, which tells of what waits, does not tell of it.
    pub(crate) fn leaves_open(&mut self, term: &Term) -> Result<bool, Error> {
        self.retry_parked()?;

        Ok(self.any_unsolved([term]))
    }

    /// Run `question`, what a report asks of a term it shows, as an oracle ([`Context::with_oracle`]), with every solution it lands rolled back: the answer is all it leaves.
    pub(crate) fn asking<T>(
        &mut self,
        question: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        self.retracting(|context| context.with_oracle(question))
    }

    /// [`Context::comparing`], with every solution it lands rolled back.
    pub(crate) fn asking_comparison<R>(&mut self, question: impl FnOnce(&mut Self) -> R) -> R {
        self.retracting(|context| context.comparing(question))
    }

    fn retracting<R>(&mut self, question: impl FnOnce(&mut Self) -> R) -> R {
        let mark = self.solution_mark();
        let answered = question(self);
        self.rollback_solutions(mark);
        self.end_solutions(mark);

        answered
    }

    /// Run `work`, a report's own judgment of the terms it shows, leaving the attempt under way as it found it: what `work` needs of a declaration that has not finished does not void the attempt, where what it needs of a kept declaration not yet published does ([`Needs::put_back`](super::Needs::put_back)), and what it asks of the declarations around it is no part of the attempt's trace. It has a budget of its own, as large as a declaration's ([`Context::aside_whole`]), so the attempt goes on with what it had left, and a charge refused in it is told as refused after it as well.
    ///
    /// **Nothing `work` computed answers after it.** An answer remembered is a read the trace does not see again, so one `work` was the first to take would hide from the attempt's trace what the attempt reads by it. The tables are emptied as `work` begins too, so `work` is answered by nothing the attempt computed.
    pub(crate) fn reporting<R>(&mut self, work: impl FnOnce(&mut Self) -> R) -> R {
        let needed = self.underway.needs.take();
        let traced = self.typing.traced.set_aside();
        self.typing.caches.begin_declaration();
        let result = self.aside_whole(work);
        self.underway.needs.put_back(needed);
        self.typing.traced.put_back(traced);
        self.typing.caches.begin_declaration();

        result
    }

    /// Where a report about the judgment under way stands: the witness binders in scope, and the frames standing, which its terms are settled on ([`Error::settled`]).
    pub(crate) fn reader_scope(&mut self) -> ReaderScope {
        let witnesses = self
            .witness_scope()
            .map(|(name, _)| *name)
            .collect::<Vec<_>>();

        ReaderScope::held(witnesses, self.members_named(), self.hold_frames())
    }
}

/// What a question answered, or that it is undecided, where work of its own still waits ([`Error::Undecided`]).
fn decided<T>((answered, waits): (Result<T, Error>, bool)) -> Result<T, Error> {
    let answer = answered?;

    match waits {
        true => Err(Error::Undecided),
        false => Ok(answer),
    }
}
