//! The context's doors to reduction's caches and to the protocol by which reduction asks conversion.

use {
    super::{
        ElabProbe, ElaborationStamp, EntryName, Footing, Height, Probes, SpelledAgain, Spelling,
        Stuck,
    },
    crate::{
        AskedAt, Context, Conversion, Converted, Opened, ScrutineeEntry, Settled,
        UniverseStateToken,
    },
    curios_analysis::{Classification, HeldHeads},
    curios_common::Keyed,
    curios_core::{Bound, ClosedMemo, Free, Level, RecursionAt, ReduceError, Sort, Term},
    curios_surface::{Lowered, Node, Transient},
    std::rc::Rc,
};

impl<'s> Context<'s> {
    /// The closed machine's memo for the reduction in progress.
    pub(crate) fn closed_memo_mut(&mut self) -> &mut ClosedMemo {
        let plain = self.typing.asking.plain();

        self.typing.caches.closed_memo(plain)
    }

    /// The read half of the reduction cache. The reducer probes it wherever a term's reduction begins — at entry, and at the scrutinee stack's frame push, where a warm scrutinee dispatches in place instead of framing.
    ///
    /// A reduct a solver could change answers only while it stands. One taken across a declined question ([`Context::reduce_standing`]) leaves the reduction it answers the mark that question does, so what is taken through it is remembered no longer. One that waits on a metavariable alone ([`Context::reduce_waiting`]) leaves the mark the metavariable does, and what is taken through it waits on the metavariable only where it still names it.
    ///
    /// **A universe metavariable in the term does not exclude it.** Reduction is parametric in levels — no rule reads one, `Type u` being a payload and not a scrutinee, and an instantiation substitutes a parameter with whatever level stands in the instance, a metavariable included — so a reduct is the same function of its term whether the metas in it are solved or not, and the in-place rewrites that do change what a level *spells* (defaulting, finalization, instance closure) clear the cache where they happen. Excluding one would remember nothing of a web of universe-polymorphic definitions inside the declaration that instantiates them, whose occurrences all carry that declaration's level metas, and a reduct shared as a graph would be re-derived once per occurrence — the `2^n` the bench's `scrutinee_refinement_measurements` times under `numeric, proved`.
    pub(crate) fn cached_reduced(&mut self, term: &Term) -> Option<Term> {
        let (reduct, footing) = self
            .typing
            .caches
            .reduction_get(term, self.typing.asking.plain())?;
        let Some(footing) = footing else {
            return Some(reduct);
        };
        if !self.stands(&footing) {
            return None;
        }

        // What is reduced through a declined question rests on what it rests on, and is remembered as it is.
        match footing.declined() {
            true => self.note_declined(),
            false => self.note_unsolved(),
        }
        if footing.asked() {
            self.note_question();
        }

        Some(reduct)
    }

    /// Record that `term` reduces to `result` — the write half of the reduction cache, hit wherever a reduction's value lands: the reducer's final return, and its scrutinee stack's frame pop. Memoize only closed terms whose WHNF waits on no *unsolved* term metavariable, read through the solutions of those it names ([`Context::any_unsolved`]). A solve is monotonic, so it can only invalidate a reduct that waits on the metavariable it solved: one the reduct names, or one a solution it names comes down to, as a call kept whole names its arguments as written. An entry waiting on nothing stays valid under forward solves, so `solve_metavar` clears nothing (re-validation's `rollback_solutions`, which *un*-solves, clears separately). A *universe* metavariable excludes nothing, for the reason [`Context::cached_reduced`] gives.
    ///
    /// **Stored for nothing.** The entry dies with the declaration — [`Caches::begin_declaration`](super::Caches::begin_declaration) clears the table where the budget is restored — so the work budget that built it is its bound.
    pub(crate) fn reduce(&mut self, term: Term, result: &Term) {
        if term.closed() && !self.any_unsolved([result]) {
            self.file_reduct(term, result, None);
        }
    }

    /// [`Context::reduce`] for a term whose reduction asked what an unsolved metavariable is ([`Context::unsolved_met`]): where its reduct waits on one, it is filed with its footing and answers until a solution lands, so a form a metavariable holds stuck is taken once however many readers ask for it.
    ///
    /// **A form that only names the metavariable is not filed.** `List(?E)`, or a call that unfolds to it, is reduced by its own steps, with nothing beneath it taken again. Filed, it would be compared whole at every probe, since a key that holds a metavariable has no canonical node and a checker builds an equal one anew at each solution it checks: a list nested `n` deep solves a metavariable a level, and comparing each type it nests at each would cost the cube of `n` to spare a step apiece.
    pub(crate) fn reduce_waiting(&mut self, term: Term, result: &Term) {
        if term.closed() {
            let footing = self.any_unsolved([result]).then(|| {
                let universes = term.has_universe_meta() || result.has_universe_meta();
                self.footing(true, None, universes, false)
            });
            self.file_reduct(term, result, footing);
        }
    }

    /// File `result` as the reduct of `term` under the reduction in progress, resting on `footing`.
    fn file_reduct(&mut self, term: Term, result: &Term, footing: Option<Footing>) {
        self.typing.caches.reduction_insert(
            term,
            result.clone(),
            self.typing.asking.plain(),
            footing,
        );
    }

    /// Record that `term` reduces to `result` until either solver moves: the reduct of a term taken across a question declined for a commit, or across an equation in view that a solution could move, `asked` where a question was put to conversion on the way.
    ///
    /// Filed with its footing whatever it holds, where [`Context::reduce_waiting`] files one only for a reduct that waits on a metavariable: that a solution can change it is no reason to take it again before one lands.
    pub(crate) fn reduce_standing(&mut self, term: Term, result: &Term, asked: bool) {
        if term.closed() {
            let universes = term.has_universe_meta() || result.has_universe_meta();
            let levels = Some(self.universe_state());
            let footing = self.footing(true, levels, universes, asked);
            self.file_reduct(term, result, Some(footing));
        }
    }

    /// What classifying the stuck operation `term` found, where it is remembered ([`Caches::classification`](super::Caches::classification)).
    pub(crate) fn classification(&self, term: &Term) -> Option<Rc<Classification>> {
        self.typing.caches.classification(term)
    }

    /// Remember what classifying the stuck operation `term` found, unless a question was declined for a commit since `declined` was read, where the classing began: a classification its conversion classed across a declined question is one a later solution can change, as a reduct taken across one is (`reduce`'s `remember`). One no question entered reads the operation alone and is kept.
    pub(crate) fn keep_classification(
        &mut self,
        term: Term,
        classification: Classification,
        declined: u64,
    ) {
        if term.closed() && (!classification.classed() || self.declined() == declined) {
            self.typing
                .caches
                .classification_insert(term, classification);
        }
    }

    /// What `term` was forced to, under the reduction in progress ([`Caches::forced`](super::Caches::forced)).
    pub(crate) fn cached_forced(&self, term: &Term) -> Option<Term> {
        self.typing
            .caches
            .forced_get(term, self.typing.asking.plain())
    }

    /// Record that `term` is forced to `value`: [`Context::reduce`] for the forced demand, of a value that waits on no metavariable.
    pub(crate) fn remember_forced(&mut self, term: Term, value: &Term) {
        let cacheable = term.closed() && !self.any_unsolved([value]);

        if cacheable {
            self.typing
                .caches
                .forced_insert(term, value.clone(), self.typing.asking.plain());
        }
    }

    /// The remembered sort of `type_`, where the context stands as it did when it was filed. [`Caches::sorts`](super::Caches::sorts) carries how long that is.
    pub(crate) fn cached_sort(&mut self, type_: &Term) -> Option<Sort> {
        self.typing
            .caches
            .sort_get(type_, self.typing.asking.plain())
    }

    /// The sort `opened` remembers of `type_`, which names a binder it opened, where the context stands as it did when it was read ([`Opened`]).
    pub(crate) fn opened_sort(&self, opened: &Opened, type_: &Term) -> Option<Sort> {
        opened.remembered_sort(
            type_,
            self.typing.asking.plain(),
            &self.typing.caches.stamps(),
        )
    }

    /// Remember in `opened` the sort of `type_`, which names a binder it opened.
    pub(crate) fn record_opened_sort(&self, opened: &mut Opened, type_: Term, sort: Sort) {
        opened.remember_sort(
            type_,
            self.typing.asking.plain(),
            sort,
            self.typing.caches.stamps(),
        );
    }

    /// Remember `type_`'s sort. Stored for nothing, as a reduct is.
    pub(crate) fn record_sort(&mut self, type_: Term, sort: Sort) {
        self.typing
            .caches
            .sort_insert(type_, self.typing.asking.plain(), sort);
    }

    /// [`Context::certifier_spelling`], remembered where no metavariable in it is left unsolved ([`Caches::certifier_spellings`](super::Caches::certifier_spellings)).
    pub(crate) fn certifier_spelled(&self, term: &Term) -> Term {
        if let Some(known) = self.typing.caches.certifier_spelling_get(term) {
            return known;
        }
        let spelled = self.certifier_spelling(term);
        if !self.any_unsolved([&spelled]) {
            self.typing
                .caches
                .certifier_spelling_insert(term.clone(), spelled.clone());
        }
        spelled
    }

    /// Whether the binder `name` is a proof, where that has been asked and remembered ([`Context::remember_proof`]).
    pub(crate) fn cached_proof(&self, name: &Free) -> Option<bool> {
        self.typing.caches.proof_get(name)
    }

    /// Remember whether the binder `name` is a proof, for the declaration, or until a rollback unwinds what the answer may have read.
    pub(crate) fn remember_proof(&mut self, name: Free, proof: bool) {
        self.typing.caches.proof_insert(name, proof);
    }

    /// Forget whether the binder `name` is a proof: the entry it stood under while it was asked ([`Context::remember_proof`]).
    pub(crate) fn forget_proof(&mut self, name: &Free) {
        self.typing.caches.proof_remove(name);
    }

    /// The settled reduced spelling of the scrutinee entry `entry`, at the height the view in force reads one at ([`Context::scrutinee_height`]): `None` if no probe has asked for it there yet, `Some(None)` if reducing it refused. Up to its own bound that is its own spelling ([`Context::own_bound`], [`Context::settled_own_key`]); past it, the spelling settled again there, while the own spelling it was reduced on from is still the entry's own.
    pub(crate) fn settled_key(&self, entry: &EntryName) -> Option<Option<Settled>> {
        self.settled_key_at(entry, self.scrutinee_height())
    }

    /// [`Context::settled_key`] at `height` rather than the height in view.
    pub(crate) fn settled_key_at(
        &self,
        entry: &EntryName,
        height: Height,
    ) -> Option<Option<Settled>> {
        self.spelling_at(entry, height)?
            .settled_while(|footing| self.stands(footing))
    }

    /// Whether the spelling of `entry` a probe at the height in view reads rests on what a solution could move ([`Footing::moves_with_a_solution`]): a form it answers none of now it may answer once one lands.
    pub(crate) fn settled_key_moves(&self, entry: &EntryName) -> bool {
        self.spelling_at(entry, self.scrutinee_height())
            .is_some_and(|spelling| spelling.footing().moves_with_a_solution())
    }

    /// The spelling of `entry` a probe at `height` reads, standing or not: its own up to its own bound ([`Context::own_bound`]), and past it the spelling settled again there.
    fn spelling_at(&self, entry: &EntryName, height: Height) -> Option<Spelling> {
        match height <= self.own_bound(entry) {
            true => self
                .typing
                .frames
                .spelling(entry, self.typing.asking.plain()),
            false => self
                .spelled_again(entry, height)
                .map(|again| again.spelling().clone()),
        }
    }

    /// The spelling the scrutinee entry `entry` was settled to again, or kept at, at `height` past its own, where a probe has asked for it there and it still stands: while the own spelling it was reduced on from is the entry's own, and what it rests on stands.
    pub(crate) fn spelled_again(&self, entry: &EntryName, height: Height) -> Option<SpelledAgain> {
        let from = self.settled_own_key(entry)?.map(|own| own.reduct);
        let again = self
            .typing
            .frames
            .spelling_again(entry, self.typing.asking.plain(), height)?;

        again.settled_from(&from, |footing| self.stands(footing))?;
        Some(again)
    }

    /// The height one equation short of `height` ([`Frames::one_short`](super::Frames::one_short)).
    pub(crate) fn height_below(&self, height: Height) -> Height {
        self.typing.frames.one_short(height)
    }

    /// The entries of the one equation the step up to `height` brings into view, where it brings that alone ([`Frames::added_alone`](super::Frames::added_alone)).
    pub(crate) fn added_alone(&self, height: Height) -> Option<Vec<(EntryName, ScrutineeEntry)>> {
        self.typing.frames.added_alone(height)
    }

    /// The own reduced spelling of the scrutinee entry `entry`, whatever the height in view: `None` if no probe has asked for it yet, `Some(None)` if reducing it refused. [`Frame::scrutinee_spellings`](super::Frame::scrutinee_spellings) carries how long one stands.
    pub(crate) fn settled_own_key(&self, entry: &EntryName) -> Option<Option<Settled>> {
        let spelling = self
            .typing
            .frames
            .spelling(entry, self.typing.asking.plain())?;

        spelling.settled_while(|footing| self.stands(footing))
    }

    /// The height the view in force reads a reduced spelling at ([`Frames::height`](super::Frames::height)).
    pub(crate) fn scrutinee_height(&self) -> Height {
        self.typing.frames.height()
    }

    /// The height up to which the scrutinee entry `entry` reads its own spelling ([`Frames::own_bound`](super::Frames::own_bound)).
    pub(crate) fn own_bound(&self, entry: &EntryName) -> Height {
        self.typing.frames.own_bound(entry)
    }

    /// Record a settlement of an entry's own spelling, on what it rests on ([`Context::footing`]). Every one is recorded, whatever its metavariables: the loop that asks the reduced spellings settles the innermost entry *not yet asked* (`reduce`'s `refined_reduct`), so an unrecorded settlement would be asked for again forever.
    pub(crate) fn record_settled_key(
        &mut self,
        entry: &EntryName,
        settled: Option<Settled>,
        footing: Footing,
    ) {
        self.typing
            .frames
            .settle_spelling(entry, self.typing.asking.plain(), settled, footing);
    }

    /// Record a settlement of an entry's spelling again at `height`, past its own, or the spelling kept there from the one a height down: what it settled to, on what it rests on, beside the own spelling it was reduced on from, what its reduction asked of the entries, and whether it is the spelling a height down as well. Recorded whatever its metavariables, for [`Context::record_settled_key`]'s reason.
    pub(crate) fn record_settled_key_again(
        &mut self,
        entry: EntryName,
        height: Height,
        again: SpelledAgain,
    ) {
        self.typing
            .frames
            .settle_spelling_again(entry, self.typing.asking.plain(), height, again);
    }

    /// Begin recording what a settlement puts to the entries in view ([`Frames::begin_probes`](super::Frames::begin_probes)).
    pub(crate) fn begin_probes(&mut self) {
        self.typing.frames.begin_probes();
    }

    /// End the innermost recording, handing back what it recorded.
    pub(crate) fn end_probes(&mut self) -> Probes {
        self.typing.frames.end_probes()
    }

    /// Record that the settlement in progress asked about `term` as it stands, where one records.
    pub(crate) fn record_written(&mut self, term: &Term) {
        if let Some(probes) = self.typing.frames.probes() {
            probes.written(term);
        }
    }

    /// Whether a settlement in progress records what it asks.
    pub(crate) fn records_probes(&mut self) -> bool {
        self.typing.frames.probes().is_some()
    }

    /// Record that the settlement in progress put a stuck form to the entries' reduced spellings, where one records.
    pub(crate) fn record_stuck(&mut self, stuck: Stuck) {
        if let Some(probes) = self.typing.frames.probes() {
            probes.stuck(stuck);
        }
    }

    /// What an answer taken now rests on beyond the frames it is read under ([`Footing`]): the solutions committed, and the definitions in view. `unsolved` says what it was taken of held an unsolved metavariable, so a solution committed since moves it; `levels` is the universe solver's state where a question was declined for a commit on the way, which moves it once either solver moves; `universes` says it holds a universe metavariable, which a rewrite of levels moves; `asked` says a question was put to conversion on the way, whose answer goes where its level constraints are withdrawn.
    pub(crate) fn footing(
        &self,
        unsolved: bool,
        levels: Option<UniverseStateToken>,
        universes: bool,
        asked: bool,
    ) -> Footing {
        self.typing.caches.footing(
            self.underway.attempt.solutions.prefix(),
            unsolved || levels.is_some(),
            levels,
            universes,
            asked,
        )
    }

    /// [`Footing::stands`] against the stores in force.
    pub(super) fn stands(&self, footing: &Footing) -> bool {
        footing.stands(
            &self.underway.attempt.solutions,
            &self.underway.attempt.universe_solver,
            &self.typing.caches,
        )
    }

    /// How many questions reduction has put to conversion.
    pub(crate) fn questions(&self) -> u64 {
        self.typing.asking.questions()
    }

    /// The elaboration-level counterpart of the reduction cache ([`Context::cached_reduced`] / [`Context::reduce`]): memoize `(term, expected) → (rebuilt, type)` for subterms whose elaboration can neither read nor write anything context-dependent. Eligibility is O(1) per call (the bits are cached per `Term` node): the term — and the expected type, when checking — must contain no metavariable, no unsolved universe metavariable and no local ([`Term::has_local_free`](curios_core::Term::has_local_free)), so every free name it holds is a global. Writes are detected by snapshotting `mutation_stamp` around the computation: an entry is inserted only when the run minted, solved, parked, defined, and refined nothing — a pure run whose replay would be the identity on the context. Errors are never cached. The one deliberate delta on a hit: the skipped run's `expect` does not drain `retry_parked` at that exact point — safe deferral, since retries re-run at every later `expect` and the module drain reports whatever survives.
    ///
    /// A cached entry additionally names only *already-defined* globals: the insert refuses any result — or `Check` expected — naming a not-yet-defined global (`Context::elaboration_cacheable`), the name analogue of the unsolved-metavariable refusal above. Definedness is the one ambient fact a pure, ground elaboration reads (through `expect`'s conversions, which unfold definitions), so an entry that surfaces only settled globals cannot be invalidated by a later *fresh* `define`. That is what lets `define_entry` keep the memo warm, with no wholesale clear, across the definitions that reduction and the frame elaborators mint within one item. (`restore_budget` still clears at each declaration boundary, and `set_island` at each change of item, so the survival is within-item.)
    ///
    /// An oracle's bracket needs no insert refusal. Privacy: validity is directional (an entry that passed an island's strict checks is valid under suppression, but not the reverse), so `island.is_some()` is part of the key — a re-validation under the suppression bracket populates and hits its own partition, and `set_island` clears on every item change. Parked work: `expect` can only be `Blocked` on unsolved metavariables, which the groundness gate excludes, so a cacheable run leaves nothing waiting, inside an oracle or out. Refinements: the registrar, frame-exit, and suppression-boundary clears already remove every entry a live refinement could have influenced, on both sides of the flag.
    ///
    /// Whether reduction is plain is part of the key too ([`Context::plainly`]). A question reduction puts to conversion writes nothing, so a run that rests on one is as pure as one that asked nothing, and plain reduction, which asks nothing, would refuse it.
    ///
    /// Without this cache, elaboration walks a shared term as a tree, a node once for each occurrence; with it, a shared subterm the gate admits elaborates once. No program is known to need it: the ones measured take as long without it.
    ///
    /// Probe, compute under the stamp snapshot, record — the one way in, used by every `elaborate_subterm` dispatch. The halves are split out as [`Context::probe_elaborated`] and [`Context::record_elaborated`] because this method is exactly the two of them with the `compute` call spliced in; nothing else calls them.
    pub(crate) fn get_or_init_elaborated<E>(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
        compute: impl FnOnce(&mut Self) -> Result<(Term, Term), E>,
    ) -> Result<(Term, Term), E> {
        match self.probe_elaborated(term, expected) {
            ElabProbe::Hit(hit) => Ok(hit),
            // A miss as much as a term the gate refuses: a miss is recorded only when its run wrote nothing, and a run over this declaration's levels writes, so a miss is what the oracle's re-runs were.
            probe if self.oracle_memoizable(term, expected) => {
                let privacy_checked = self.underway.posture.island().is_some();
                let plain = self.typing.asking.plain();
                if let Some(hit) =
                    self.typing
                        .caches
                        .oracle_get(term, expected, privacy_checked, plain)
                {
                    return Ok(hit);
                }
                let result = compute(self)?;
                if let ElabProbe::Miss(stamp) = probe {
                    self.record_elaborated(term, expected, stamp, &result);
                }
                if self.oracle_shareable(term, expected, &result) {
                    self.typing.caches.oracle_insert(
                        term,
                        expected,
                        privacy_checked,
                        plain,
                        &result,
                    );
                }
                Ok(result)
            }
            ElabProbe::Uncacheable => compute(self),
            ElabProbe::Miss(stamp) => {
                let result = compute(self)?;
                self.record_elaborated(term, expected, stamp, &result);
                Ok(result)
            }
        }
    }

    /// Whether an elaboration the cache refuses may be remembered for the live oracle bracket: the term, and the expected type when checking, name no metavariable — the locals, the universe metavariables and the impurity the cache's gate refuses are admitted. A name as a program writes it is not: each occurrence is an instance of its own, whose levels and sorts what stands around it decides, `Nat`'s in one place and a proposition's in another, and elaborating it again costs what looking it up does. A name an elaborated term holds states its instance, and is kept with the rest.
    ///
    /// **An entry answers for as long as what it read stands.** Within one bracket the context only accumulates, and what is not accumulation empties the table: a rollback ([`Caches::invalidate_for_rollback`](super::Caches::invalidate_for_rollback)), an arm's equation as it is recorded and as its frame is left, and a local given another type ([`Context::assume_all`], [`Context::reassume_all`]). A nested bracket keeps a table of its own. So elaborating a metavariable-free term again against the same expectation would repeat the first run's writes — mint its own fresh metavariables, solve them alike, add level constraints already present — and reach the same answer, which is what a hit hands back. One the run leaves unsolved is not solved alike, so such an answer is kept for no other occurrence ([`Context::oracle_shareable`]). The cache's purity gate exists because its entries outlive the run that made them; these do not outlive the bracket.
    ///
    /// **What it is for.** A candidate is a reduct, and a reduct is a graph whose tree can be exponential in its depth — a text position built a character at a time mentions the one before it four times, and a line of a program's arithmetic the one before it as often. Elaborating one writes — the level constraints its instances raise, the metavariables its implicit arguments mint — and it names the locals the program stands under, so the cache keeps almost none of it, and without this table re-validation, and the check of a proof the entailment writes, read the tree: re-validating a three-character `Str/trim` claim stated in a type asks for some hundred thousand elaborations, most of them misses the cache declines to record, and runs out of steps.
    fn oracle_memoizable(&self, term: &Lowered, expected: Option<&Term>) -> bool {
        let instantiates = matches!(
            &**term,
            Node::Transient(Transient::Name(_) | Transient::Method(_))
        );

        self.typing.caches.in_oracle()
            && !instantiates
            && !term.has_metavar()
            && expected.is_none_or(|expected| !expected.has_metavar())
    }

    /// Whether what an oracle's elaboration answered may be handed to another occurrence of its term: of a term that names no local, an answer that waits on no unsolved metavariable, and of one that does, an answer that holds none at all.
    ///
    /// **What is still open is each occurrence's own**, since what stands around an occurrence is what solves it: `Eq()` is an equation of `Nat`s in one place and of `Int`s in another. And a metavariable is born under the binders its run opened, so an occurrence outside one of them would hold a spine naming what it cannot see.
    fn oracle_shareable(
        &self,
        term: &Lowered,
        expected: Option<&Term>,
        (rebuilt, type_): &(Term, Term),
    ) -> bool {
        let names_local =
            term.has_local_free() || expected.is_some_and(|expected| expected.has_local_free());

        match names_local {
            true => !rebuilt.has_metavar() && !type_.has_metavar(),
            false => !self.any_unsolved([rebuilt, type_]),
        }
    }

    /// Read half of the elaboration cache (see [`Context::get_or_init_elaborated`] for the full contract). Applies the O(1) groundness gate, then either answers from the cache (`Hit`), reports the term ineligible (`Uncacheable`), or snapshots `mutation_stamp` for the caller to thread back into [`record_elaborated`](Self::record_elaborated) (`Miss`). Pure: it never mutates the context, so a driver may probe speculatively at a frame push.
    fn probe_elaborated(&self, term: &Lowered, expected: Option<&Term>) -> ElabProbe {
        let universes = &self.underway.attempt.universe_solver;
        let ground =
            |t: &Term| !t.has_metavar() && !universes.has_unsolved_meta(t) && !t.has_local_free();
        let written_ground = !term.has_metavar()
            && !universes.has_unsolved_meta_written(term)
            && !term.has_local_free();
        if !written_ground || !expected.is_none_or(ground) {
            return ElabProbe::Uncacheable;
        }

        // Locally-nameless discipline: every scope is opened before descent, so a term in elaboration position carries no loose bound indices — which is what makes it keyable without any binder context.
        assert!(term.closed(), "elaboration-cache key has loose indices");

        match self.typing.caches.elaboration_get(
            term,
            expected,
            self.underway.posture.island().is_some(),
            self.typing.asking.plain(),
        ) {
            Some(hit) => ElabProbe::Hit(hit),
            None => ElabProbe::Miss(self.typing.caches.stamps()),
        }
    }

    /// Write half of the elaboration cache, paired with a [`probe_elaborated`](Self::probe_elaborated) `Miss`. Keys the same way the probe did (extents excluded from `Term` equality, so the un-restamped result the caller passes keys identically) and defers to [`insert_elaborated`](Self::insert_elaborated)'s purity/groundness condition against the snapshotted `stamp`.
    fn record_elaborated(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
        stamp: ElaborationStamp,
        result: &(Term, Term),
    ) {
        self.insert_elaborated(term, expected, &stamp, result);
    }

    /// Insert-side tail of [`Context::get_or_init_elaborated`], kept out of the caller's frame deliberately: `elaborate` recurses natively once per term level with `get_or_init_elaborated` on the stack, so the insert path's locals must not ride along on every level.
    #[inline(never)]
    fn insert_elaborated(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
        stamp: &ElaborationStamp,
        result: &(Term, Term),
    ) {
        if self.elaboration_cacheable(stamp, expected, result) {
            self.typing.caches.elaboration_insert(
                term,
                expected,
                self.underway.posture.island().is_some(),
                self.typing.asking.plain(),
                result,
            );
        }
    }

    /// Whether a [`probe_elaborated`](Self::probe_elaborated) `Miss` may be recorded: the purity and groundness condition, plus the *settled-globals* gate. Every declaration the entry names — in the result, and in the `Check` `expected` half of the key — must already be defined. Definedness is the one ambient fact a pure, ground elaboration reads (through the conversions in `expect`, which unfold definitions), so an entry that surfaces only settled globals cannot be invalidated by a later *fresh* `define` — the name analogue of the reduction cache's unsolved-metavariable refusal (`Context::reduce`), and what lets [`define_entry`](Self::define_entry) keep the elaboration cache across a fresh definition. A constructor, intrinsic, inductive, or struct is no reference, so it never trips the gate; only a reference to a definition does.
    fn elaboration_cacheable(
        &self,
        stamp: &ElaborationStamp,
        expected: Option<&Term>,
        result: &(Term, Term),
    ) -> bool {
        let ground = |t: &Term| {
            !t.has_metavar()
                && !self.underway.attempt.universe_solver.has_unsolved_meta(t)
                && !t.has_local_free()
        };
        let settled = |t: &Term| {
            t.mentions()
                .declarations()
                .all(|name| self.is_declaration_defined(name))
        };
        self.typing.caches.stamps_unchanged(stamp)
            && ground(&result.0)
            && ground(&result.1)
            && settled(&result.0)
            && settled(&result.1)
            && expected.is_none_or(settled)
    }

    /// Whether reduction is plain: it asks the elaborator's conversion nothing ([`Context::plainly`]).
    pub(crate) fn plain(&self) -> bool {
        self.typing.asking.plain()
    }

    /// What a climb of `recursion` found earlier in this declaration, where the caches keep it: it named no local and held no metavariable (`curios_analysis::held_pairs`).
    pub(crate) fn held_kept(&self, recursion: &RecursionAt) -> Option<HeldHeads> {
        self.typing.caches.held_kept(recursion)
    }

    /// Keep what a climb of `recursion`, one naming no local and holding no metavariable, found, for as long as the lasting reducts stand.
    pub(crate) fn keep_held(&mut self, recursion: RecursionAt, held: HeldHeads) {
        self.typing.caches.keep_held(recursion, held);
    }

    /// A judgment's reduction is putting a question to conversion. Its answer rests on the level constraints that stand, so a scope that is rolled back with constraints withdrawn after one was asked inside it clears what was reduced meanwhile ([`Context::rollback_solutions`]).
    pub(crate) fn note_question(&mut self) {
        self.typing.asking.note_question();
    }

    /// A question asked with nothing committed was answered no because answering yes would have committed a solution or a level constraint, or a form was answered by no spelling in view while one rests on what a solution could move ([`Context::settled_key_moves`]). The answer can change once the solver moves, so no reduct taken across it is remembered (`reduce`'s `remember`).
    pub(crate) fn note_declined(&mut self) {
        self.typing.asking.note_declined();
    }

    /// How many questions have been declined for a commit.
    pub(crate) fn declined(&self) -> u64 {
        self.typing.asking.declined()
    }

    /// [`Asking::note_unsolved`](crate::Asking::note_unsolved).
    pub(crate) fn note_unsolved(&mut self) {
        self.typing.asking.note_unsolved();
    }

    /// [`Asking::unsolved`](crate::Asking::unsolved).
    pub(crate) fn unsolved_met(&self) -> u64 {
        self.typing.asking.unsolved()
    }

    /// [`Asking::note_apart`](crate::Asking::note_apart).
    pub(crate) fn note_apart(&mut self) {
        self.typing.asking.note_apart();
    }

    /// [`Asking::apart`](crate::Asking::apart).
    pub(crate) fn left_apart(&self) -> u64 {
        self.typing.asking.apart()
    }

    /// Where the context stands as a comparison is asked: what its answer is held against before it is filed ([`Context::remember_same`]).
    pub(crate) fn asked_at(&self) -> AskedAt {
        AskedAt {
            stamps: self.typing.caches.stamps(),
            declined: self.typing.asking.declined(),
            apart: self.typing.asking.apart(),
            withholdings: self.typing.asking.withholdings(),
        }
    }

    /// Whether what `conversion` is answered now is one answer among several, which a run elsewhere does not give: a metavariable stands in it, and spines are held or one may be imitated.
    fn chooses_in(&self, conversion: &Conversion) -> bool {
        (self.holds_spines() || self.imitates()) && conversion.holds_metavar()
    }

    /// What `conversion` was answered to be, where the context stands as it did then ([`Caches::same`](super::Caches::same)). Nothing is answered where the answer is a choice ([`Self::chooses_in`]).
    pub(crate) fn remembered_same(&mut self, conversion: &Keyed<Conversion>) -> Option<Converted> {
        if self.chooses_in(conversion.key()) {
            return None;
        }
        self.typing
            .caches
            .same_get(conversion, self.typing.asking.plain())
    }

    /// Remember what the comparison asked at `asked` answered, where it is a verdict of the two terms alone: it wrote nothing, so answering it again from the table leaves the context as asking it again would; no question inside it was declined for a commit, and no answer but yes was reached past a withheld level equation, either of which the solver's next move could answer otherwise; no pair was left apart inside its own unfolding, a verdict of that path; and spines were not held nor a metavariable imitable, where conversion takes answers it takes nowhere else. That is the rule the certifier files its own by.
    pub(crate) fn remember_same(
        &mut self,
        asked: &AskedAt,
        conversion: Keyed<Conversion>,
        converted: Converted,
    ) {
        if !self.chooses_in(conversion.key())
            && self.typing.caches.stamps_unchanged(&asked.stamps)
            && self.typing.asking.declined() == asked.declined
            && self.typing.asking.apart() == asked.apart
            && (converted.verdict == Some(true)
                || self.typing.asking.withholdings() == asked.withholdings)
        {
            let plain = self.typing.asking.plain();
            self.typing.caches.same_insert(conversion, plain, converted);
        }
    }

    /// Whether any two terms are known apart to the reduction in progress ([`Caches::apart`](super::Caches::apart)).
    pub(crate) fn knows_apart(&self) -> bool {
        self.typing.caches.knows_apart(self.typing.asking.plain())
    }

    /// Whether `this` and `that`, their solved metavariables spelled as their solutions, are known apart whatever a solver does.
    pub(crate) fn known_apart(&self, this: &Term, that: &Term) -> bool {
        self.typing
            .caches
            .apart_get(this, that, self.typing.asking.plain())
    }

    /// Remember `this` and `that`, spelled so, as apart whatever a solver does. Only two closed terms in which no metavariable is left unsolved: a solution of one may make them one, and whoever asks may be who finds it.
    pub(crate) fn remember_apart(&mut self, this: Term, that: Term) {
        if this.closed() && that.closed() && !self.any_unsolved([&this, &that]) {
            let plain = self.typing.asking.plain();
            self.typing.caches.apart_insert(this, that, plain);
        }
    }

    /// [`Asking::begin_unfolded`](crate::Asking::begin_unfolded).
    pub(crate) fn begin_unfolded(&mut self) {
        self.typing.asking.begin_unfolded();
    }

    /// [`Asking::end_unfolded`](crate::Asking::end_unfolded).
    pub(crate) fn end_unfolded(&mut self) -> Vec<(Term, Term)> {
        self.typing.asking.end_unfolded()
    }

    /// [`Asking::end_unfolded_aside`](crate::Asking::end_unfolded_aside).
    pub(crate) fn end_unfolded_aside(&mut self) {
        self.typing.asking.end_unfolded_aside();
    }

    /// [`Asking::rest_on`](crate::Asking::rest_on).
    pub(crate) fn rest_on(&mut self, pairs: &[(Term, Term)]) {
        self.typing.asking.rest_on(pairs);
    }

    /// Enter or leave a question asked with nothing committed (`same_uncommitted`), answering what stood before: one is entered with `Some(false)`, and what leaving it reads back says whether a level equation was withheld inside it.
    pub(crate) fn withhold(&mut self, withheld: Option<bool>) -> Option<bool> {
        self.typing.asking.withhold(withheld)
    }

    /// Whether an equation of `left` and `right` is withheld: conversion is answering a question asked with nothing committed, which joins no two levels, and the store does not already read the two as one. One withheld where a level is still open is noted on the question, whose no the solver can then change; two levels closed apart are apart whatever it does, as two sorts that each state one are ([`Context::same_quality`]).
    pub(crate) fn withholds(&mut self, left: &Level, right: &Level) -> Result<bool, ReduceError> {
        if !self.typing.asking.withholding()
            || self
                .universes()
                .reads_as_one(left, right)
                .map_err(ReduceError::Universe)?
        {
            return Ok(false);
        }
        for level in [left, right] {
            let level = self
                .universes()
                .zonk(level)
                .map_err(ReduceError::Universe)?;
            if level.metas().next().is_some() {
                self.typing.asking.note_withheld();
                break;
            }
        }

        Ok(true)
    }

    /// Run `read` with reduction plain: it asks the elaborator's conversion nothing, at a stuck fold, at a missed equation or at a stuck elimination's atoms — the certifier's `Certifier::plainly`, for the certifier's two readers. A question reduction puts to conversion is answered by it, which is what ends the regress, and a shared analysis reads a term by it (`Driver::force`), since totality may rest on no verdict of conversion's. Each of the two keeps its own answers: the reducts, the sorts read through them and the settled spellings (`Frame::scrutinee_spellings`) are all filed by which reduction took them.
    pub(crate) fn plainly<R>(&mut self, read: impl FnOnce(&mut Self) -> R) -> R {
        let previous = self.typing.asking.set_plain(true);
        let answer = read(self);
        self.typing.asking.set_plain(previous);

        answer
    }
}
