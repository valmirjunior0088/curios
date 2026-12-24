//! The elaborator's memo tables and the write stamps that police them.
//!
//! The reduction and elaboration caches are sound only under an explicit invalidation protocol: every store write that could change a cached answer must either bump a stamp (so a pending insert is refused), clear a cache, or retain selectively. Each combination is a named method carrying its own justification, so a new mutation site chooses a protocol instead of improvising one.
//!
//! **Every table lives one declaration**, and that is what lets a hit on it be free: [`Caches::begin_declaration`] clears them where the budget is restored, so which entries are present is a fact about the declaration under judgment rather than about the ones compiled before it. `documentation/design/soundness/a-reduction-step-costs-what-it-builds.md` states the rule for both checkers.
//!
//! **Within it, an answer is what asking again would give, for as long as what it read stands**, as that decision states: how long a table keeps an answer is a cost, and never what a declaration elaborates to. Under [`Caches::wholesale`] every boundary clears every table, and the bench's `std_memo_census` requires `/std` to elaborate to one module both ways.
//!
//! **A reduct has one of two lives within it**, as the certifier's memos have them (`curios-cert`'s `memos` module). One whose term and reduct are both [`lasting`] reads nothing a scope holds: no equation is recorded under a spelling that names no local, reduction puts no question to conversion about a term that names none, and such a term names no local definition and no level a rewrite moves. It stands for the declaration, and only a change to what it may have read clears it: a redefinition, and a rollback of a solution it read, which a definition still being elaborated may hold. Every other reduct goes at each boundary of the scope as well.
//!
//! **A reduct is filed with when it was filed** ([`Filed`]), of either life, so a rollback keeps every reduct filed before its mark ([`Caches::invalidate_for_rollback`]): the rollback unwinds what was committed after the mark — solutions, links among metavariables, level constraints — and undefines nothing, so a reduct filed before it read nothing it unwinds. One taken across a question declined for a commit is filed with its [`Footing`] besides, and answers only until either solver moves. Whether a binder is a proof is read off its type under the solutions in force, and is filed and kept the same way.
//!
//! **A bracket of the scope is no boundary of the window around it.** A settlement withholds the frames from its entry's inwards and restores them, and a judgment standing on held frames sets the live ones aside and takes them back; what the live window remembered is what asking again gives once either closes, so each sets it aside at its entry and hands it back at its exit ([`Caches::enter_window`]). What a settlement remembered is kept for the next settlement made under the same refinements, and what the filter in front of the entries remembered for its next reading under the same refined variables, for as long as the deepest frame it read still stands and what else it rests on does (`Frames::begin_reads`, `Frame::settled_windows`, `Frame::filter_windows`, [`Footing`]).
//!
//! The *policies* — what is cacheable, and what a probe's groundness gate admits — stay on `Context`, which alone can read the solution and universe stores they consult. This type owns the storage and the write discipline.

#[cfg(any(test, feature = "test-support"))]
mod test_support;

use {
    super::{SolutionPrefix, Solutions},
    crate::{Binders, EveryPosition, Relation, UniverseSolver, UniverseStateToken},
    curios_analysis::{By, Classification, HeldHeads},
    curios_common::{Entropy, Keyed},
    curios_core::{
        AsideAnswers, Bound, Build, ClosedMemo, Free, Global, Level, LevelHead, Mention, Quality,
        QualityMetaId, QualityParam, RecGroup, Sharing, Sort, Term, UniverseContext,
        UniverseMetaId, UniverseParam, Universes, instantiate_universes, lasting,
        rewrite_universe_qualities, substitute_universe_metas,
    },
    curios_surface::Lowered,
    curios_tracing::sample,
    std::{
        cell::RefCell,
        collections::{HashMap, HashSet},
        convert::Infallible,
        mem,
        rc::Rc,
    },
};

/// Key of one memoized `elaborate` call: the lowered term, the `Check` expected type (`None` for `Infer`), whether an island's representation-privacy checks were live, and whether reduction was plain. Validity under suppressed privacy is directional — an entry that passed strict checks would be valid under suppression, but not the reverse — so checked and suppressed runs each answer only their own partition. A run under plain reduction, which asks the elaborator's conversion nothing (`Context::plainly`), refuses what a judgment's run accepts by a fold or an equation its conversion decided, so a plain run and a judgment's each answer only their own partition as well.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct ElaborationKey {
    term: Lowered,
    expected: Option<Term>,
    privacy_checked: bool,
    plain: bool,
}

impl ElaborationKey {
    /// The key of one `elaborate` call as its table holds it, told apart from another by its hash before either term is compared.
    fn of(
        term: &Lowered,
        expected: Option<&Term>,
        privacy_checked: bool,
        plain: bool,
    ) -> Keyed<Self> {
        Keyed::new(Self {
            term: term.clone(),
            expected: expected.cloned(),
            privacy_checked,
            plain,
        })
    }
}

/// Outcome of `Context::probe_elaborated` — the read half of the elaboration cache, torn out of `Context::get_or_init_elaborated`'s bracket so the iterative `elaborate` driver can probe at a frame push and record at the matching pop (the reduction cache's `cached_reduced`/`reduce` split, one level up). `Hit` carries the memoized, unplaced `(rebuilt, type)`; `Miss` carries the state snapshot the caller threads back into `Context::record_elaborated` as its purity witness; `Uncacheable` marks a term the groundness gate excludes — the caller elaborates it but records nothing.
pub enum ElabProbe {
    Hit((Term, Term)),
    Miss(ElaborationStamp),
    Uncacheable,
}

/// What a settled spelling or a kept window rests on beyond the frames it was read under, filed with it and asked later whether it all still stands (`Context::stands`). Each part is filed only where what it was taken of read what the part names, so a write reaches an answer only where the answer read what the write moves; under [`Caches::wholesale`] every part is filed.
#[derive(Debug, Clone)]
pub struct Footing {
    /// The solutions committed when it was taken: it stands while they all still are.
    solutions: SolutionPrefix,
    /// Whether a solution committed since moves it: what it was taken of held an unsolved metavariable, or a question was declined on the way.
    exact: bool,
    /// The universe solver's state, where a question put to conversion on the way was declined for a commit: it stands while that state does.
    levels: Option<UniverseStateToken>,
    /// How many times levels had been rewritten in place, where what it holds names a universe metavariable: reduction reads no level, so a rewrite moves only an answer holding one it rewrites.
    rewrites: Option<usize>,
    /// How many times answers had been withdrawn, where a question was put to conversion on the way.
    withdrawals: Option<usize>,
    /// How many times the definitions in view had changed at once: at a redefinition, and at a declaration's boundary, which nothing a budget paid for outlives.
    redefinitions: usize,
}

impl Footing {
    /// Whether a solution committed since moves it: what it was taken of held an unsolved metavariable, or a question was declined on the way.
    pub fn moves_with_a_solution(&self) -> bool {
        self.exact
    }

    /// Whether a question was put to conversion on the way.
    pub fn asked(&self) -> bool {
        self.withdrawals.is_some()
    }

    /// Whether everything it rests on still stands: every solution it read is committed as it was, and none since where it was taken of an unsolved metavariable; the universe solver stands where it was where a question was declined; and no rewrite, withdrawal or redefinition it reads has landed since.
    pub fn stands(
        &self,
        solutions: &Solutions,
        universes: &UniverseSolver,
        caches: &Caches,
    ) -> bool {
        solutions.holds(self.solutions, self.exact)
            && self
                .levels
                .is_none_or(|levels| levels == universes.state_token())
            && caches.counts_stand(self)
    }

    /// What an answer read off this one and off what `now` was taken of rests on, `now` taken where it was read and this one standing there: the solutions committed then, and every part either files. A part both file was taken where both stand, so it is the one `now` holds.
    pub fn joined(&self, now: Footing) -> Footing {
        Footing {
            solutions: now.solutions,
            exact: self.exact || now.exact,
            levels: now.levels.or(self.levels),
            rewrites: now.rewrites.or(self.rewrites),
            withdrawals: now.withdrawals.or(self.withdrawals),
            redefinitions: now.redefinitions,
        }
    }
}

/// A reduct or forced value as its table holds it, or whether a binder is a proof: the answer, and how many answers had been filed when it was ([`Caches::filings`]), which a rollback's mark is read against.
#[derive(Debug)]
struct Filed<T = Term> {
    answer: T,
    filed: u64,
    /// What a reduct a solver could change rests on, which answers only while this stands; `None` of every other answer.
    footing: Option<Footing>,
}

#[derive(Debug, Default, Clone, PartialEq, Eq)]
pub struct ElaborationStamp {
    terms: Entropy,
    universes: Entropy,
}

/// The reduction and elaboration caches with their two write stamps. See the module documentation for the protocol; `Context` holds exactly one of these.
#[derive(Debug, Default)]
pub struct Caches {
    /// Reducts that may read the scope, for as long as it stands as it did: every boundary of the scope clears them. [`Caches::begin_declaration`] clears every table where the budget is restored, so every node one holds was built under that budget, a hit on it is free, and nothing charges an insertion; a table that outlived the declaration would carry across an item boundary what the work after finalization reduced — the witness goals retried and the parked ones drained — and whether a declaration could afford its reductions would depend on that.
    ///
    /// **One table for each of the two reductions**, as the certifier's local-bearing memos have: the first for a judgment's, which may ask the elaborator's conversion at a stuck fold, at a missed equation and at a stuck elimination's atoms, and the second for plain reduction, which asks nothing (`Context::plainly`). A term's reduct under one is not its reduct under the other.
    reduction: [HashMap<Term, Filed>; 2],
    /// The reducts that stand for the declaration: a [`lasting`] term's, where its reduct is lasting too. See the module documentation for what clears them.
    lasting: [HashMap<Term, Filed>; 2],
    /// The second door into [`Caches::lasting`], as [`Caches::reduction_door`] is into [`Caches::reduction`]: it lives with the table it indexes.
    lasting_door: [HashMap<u64, Term>; 2],
    /// What a closed term is forced to (`reduce`'s `force_rec`), kept apart from its reduct as the certifier's memos and the closed machine's keep the two demands apart: forced, a recursive call is the value its fold computes, and plain, it is the folded call itself. Served to a plain probe, a forced value would answer a term the plain reduction leaves folded with its unfolding, as a forced reduction happened to have run first. Of the two lives as the reducts are, the scoped one first.
    forced: [HashMap<Term, Filed>; 2],
    lasting_forced: [HashMap<Term, Filed>; 2],
    /// The reduction table's second door, for the terms mentioning no local binder: each hash up to levels and sorts ([`Term::hash_up_to_universes`]) to the first exact key stored under it. A reduct is the same function of its term whatever the levels in it and whatever sorts its instances state, so two spellings differing only in those — two occurrences of one term, each at universe metavariables of its own, or one written with metavariables and read with them solved — are one computation; the exact table cannot see that, and every one of them re-ran the fold. A probe that misses the exact table asks here for a candidate, and a hit is served through [`AcrossUniverses`], which rewrites the stored reduct's levels and sorts to the asking spelling's where the asking spelling is the stored one carried, or declines, as it declines a candidate of another term that shares the hash.
    reduction_door: [HashMap<u64, Term>; 2],
    /// What the closed machine's runs have answered ([`ClosedMemo`]), one for each of the two reductions as the reducts have: each answer discarded and kept wherever a reduct of its life is.
    closed: [ClosedMemo; 2],
    /// What classifying each stuck operation found (`curios_analysis::Classification`), by the operation as reduction left it, for the stuck fold above it to extend rather than walk the operation again. One no conversion class entered reads the operation alone — its walk reduces nothing and asks nothing — so it stands for the declaration and goes with every table at [`Caches::begin_declaration`]; one the elaborator's conversion classed rests on what that question read, as a judgment's reduct does, and goes wherever the reducts go. Only a judgment's reduction takes a stuck fold again, so there is no table for plain reduction.
    classifications: HashMap<Term, Rc<Classification>>,
    classified: HashMap<Term, Rc<Classification>>,
    /// What a climb of each recursive group found, the group naming no local and holding no metavariable, by the group as generalized (`curios_analysis::held_pairs`): plain reduction of such a group reads the definitions alone, so it lives as a lasting reduct does, cleared with them.
    held: HashMap<Keyed<RecGroup>, Option<HeldHeads>>,
    /// The sort of each type classified since the context was last written to — `sort_of_in`'s own answer, remembered so that a type whose graph shares a field is classified once per node where the walk alone classifies it once per path.
    ///
    /// **Valid for a quiet stretch, and that is as long as it needs to be.** A sort is derived by reduction and reads more besides: the type a local is assumed at, what a metavariable is solved to and has for a type, a declaration's sort, the levels the universe solver holds. Each of those changes by a stamped write, by a frame's exit — which closes binders and stamps nothing — or where a reduct is cleared, so the table is emptied at the first probe after either stamp has moved, wherever a frame is left, and wherever the reducts are. One classification does none of the three: it opens its binders beside the context rather than in it, which is why `sort_of_in` threads them, and it is the classification that is per path without the table.
    ///
    /// **Filed by the reduction that read it**, a table for each as the reducts have: a sort is read through reducts, and a term's reduct under a judgment's reduction is not its reduct under plain reduction.
    sorts: [HashMap<Term, Sort>; 2],
    /// What a comparison was answered to be, by a question asked with nothing committed (`same_uncommitted`) or by a run of conversion's own, for the quiet stretch the sorts stand for and filed as they are, by the reduction that asked: a verdict is read through reducts, and reads the types locals are assumed at, the solutions, the levels and the equations in force, as a sort does. It is cleared wherever the sorts are, since nothing clears one and may leave the other.
    ///
    /// **Only a question that wrote nothing is filed** ([`Caches::same_insert`]'s caller holds it to that), so answering one from here leaves the context as asking it again would: no name is minted that the comparison would have minted.
    same: [HashMap<Keyed<Conversion>, Converted>; 2],
    /// The stamps `sorts` and `same` were filled under.
    sorts_at: ElaborationStamp,
    /// Each top-level `rec` group reduction has opened by unfolding a name in the declaration in progress, beside the first name it was opened from: what a term the declaration commits names a stuck call on it by ([`named_members`](crate::named_members)). It lives one declaration, as the instances do. Behind a cell because a name is unfolded through a shared reference.
    opened: RefCell<HashMap<Keyed<RecGroup>, Global>>,
    elaboration: HashMap<Keyed<ElaborationKey>, (Term, Term)>,
    /// Elaborations inside an oracle bracket (`Context::with_oracle`) that the table above must refuse, one table per live bracket, innermost last: see `Context::get_or_init_elaborated` for what they admit and why. Cleared wherever the table above is, and discarded with their bracket.
    oracle: Vec<HashMap<Keyed<ElaborationKey>, (Term, Term)>>,
    /// Whether a binder is itself a proof — assumed at a proposition — for each binder a stuck form naming it has put to the entries in scope (`reduce`'s `proofs_named`). A binder's identity is minted once, so an entry is never another binder's, and the table goes with the declaration. An answer is read off the binder's type under the solutions in force, so it is filed with when it was, as a reduct is, and a rollback drops the ones filed since its mark.
    proofs: HashMap<Free, Filed<bool>>,
    /// One tick per *write* to any certifier store — definitions, refinements, assumptions, name/metavariable minting, solves, parked/deferred work, the witness table. `Context::get_or_init_elaborated` snapshots it around a candidate sub-elaboration: an unchanged stamp certifies the run was pure (replaying it would be the identity on the context), which is what makes skipping the replay on a later cache hit sound.
    mutation_stamp: Entropy,
    /// A recorded scrutinee against itself as the certifier spells it — solved metavariables materialized, local definitions substituted, refined variables as their values — kept where no metavariable in it is left unsolved: what the filter in front of an entry reads (`reduce`'s `could_settle`), which would otherwise rebuild the scrutinee at every stuck form. It rests on the solutions, the definitions and the refinements in the window, so it goes wherever the reducts do, and a bracket sets it aside with them ([`Caches::enter_window`]). Behind a cell because the filter runs while the entries are borrowed.
    certifier_spellings: RefCell<HashMap<Term, Term>>,
    /// Every name a lookup found no definition for, and not defined since: what a remembered reduct can be stuck on — in a table of either life, a window set aside or one a frame keeps — and so the names a fresh definition can unstick one of ([`Caches::retain_reductions_without`]). Kept across every clear of the tables, since a window outlives one; a name leaves it where it is defined. A name minted for a binding is defined before anything reduces under it, so its definition reads no reduct. Behind a cell because a definition is looked up through a shared reference.
    absent: RefCell<HashSet<Mention>>,
    /// Monotonic universe-solver writes are tracked separately. Elaboration entries may survive them only when their keys and results contain no transitively unresolved universe meta; reducts survive them outright, being parametric in levels (see `Context::cached_reduced`); rollback/finalization clears every cache at the non-monotonic boundaries.
    universe_mutation_stamp: Entropy,
    /// Whether every boundary clears every table, as each did before an answer was kept for as long as what it read stands ([`Caches::wholesale`]).
    wholesale: bool,
    /// The windows of the scope the brackets in progress set aside, innermost last ([`Caches::enter_window`]).
    windows: Vec<Window>,
    /// How many times levels have been rewritten in place ([`Caches::invalidate_for_universe_rewrite`]), answers withdrawn with the level constraints they were given on ([`Caches::invalidate_for_withdrawn_answers`]), and the definitions in view changed at once ([`Caches::note_redefinition`]): what a [`Footing`] reads, each where what it was taken of read what the count counts.
    rewrites: usize,
    withdrawals: usize,
    redefinitions: usize,
    /// The canonical node of each lasting key the reducts and the sorts are filed and asked by, for the declaration ([`Caches::key`]).
    keys: Sharing,
    /// How many reducts, forced values and proof binders' answers have been filed: each is filed with the count it raises ([`Filed`]).
    filings: u64,
}

/// A bracket of the scope: a span in which the frames in view are not the ones around it, after which they are again.
#[derive(Debug, Clone, Copy)]
pub enum Bracket {
    /// A settlement, made by plain reduction where `plain`: the frames from its entry inwards are withheld and restored, and nothing but its reduction runs between.
    Settlement { plain: bool },
    /// A judgment standing on held frames: the live frames are set aside and the held ones stand in their place.
    Stand,
}

impl Bracket {
    /// The reductions whose tables the bracket reaches: plain reduction's alone inside a span of it, since nothing else runs there, and both otherwise.
    fn reductions(self) -> &'static [usize] {
        match self {
            Bracket::Settlement { plain: true } => &[1],
            Bracket::Settlement { plain: false } | Bracket::Stand => &[0, 1],
        }
    }

    /// Whether the sorts and the verdicts are handed back with the reducts. A settlement runs reduction alone, which writes nothing a sort or a verdict reads; a stand runs a judgment, which may.
    fn keeps_judgments(self) -> bool {
        matches!(self, Bracket::Settlement { .. })
    }
}

/// What a window of the scope remembered, of the reductions a bracket reaches: the live window's, set aside while the bracket runs, or a settlement's own, which the frame of the entry it settles keeps for the next settlement made there ([`Caches::leave_window`]).
#[derive(Debug)]
pub struct Window {
    bracket: Bracket,
    scoped: [Scoped; 2],
    certifier_spellings: HashMap<Term, Term>,
    /// The classifications the elaborator's conversion classed, a judgment's alone, set aside where the bracket reaches a judgment's reduction.
    classified: HashMap<Term, Rc<Classification>>,
    /// The stamps its sorts and verdicts were judged under.
    judged_at: ElaborationStamp,
}

impl Window {
    /// What [`Caches::retain_reductions_without`] keeps of the live window, kept of this one.
    pub fn retain_without(&mut self, name: &Mention) {
        for scoped in &mut self.scoped {
            scoped.retain_without(name);
        }
    }
}

/// A comparison as the elaborator's table of them files it ([`Caches::same_get`]): what it is compared by, its two sides and the relation it is asked at. The binders it is posed under are what its answer holds under ([`Converted::binders`]), not what it is filed by.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct Conversion {
    pub by: By,
    pub this: Term,
    pub that: Term,
    pub relation: Relation,
}

/// A comparison's remembered verdict, with the binders it can read and the pairs of heads its derivation unfolded: a fact wherever those binders stand and none of the pairs is being unfolded, since a derivation there reads each binder and unfolds each pair as this one did, as the certifier's own is within the scope it was reached in.
#[derive(Debug, Clone)]
pub struct Converted {
    /// Whether the two are one, or `None` where the comparison waited on a metavariable: no to a question asked with nothing committed, and nothing a run answers by, since a run surrenders what waits.
    pub verdict: Option<bool>,
    /// The binders it was posed under, outward from the newest label it names: every binder opened after that label is a fresh one it does not name.
    pub binders: Binders,
    pub unfolded: Rc<[(Term, Term)]>,
}

/// One reduction's scoped answers.
#[derive(Debug, Default)]
struct Scoped {
    reduction: HashMap<Term, Filed>,
    reduction_door: HashMap<u64, Term>,
    forced: HashMap<Term, Filed>,
    closed: AsideAnswers,
    sorts: HashMap<Term, Sort>,
    same: HashMap<Keyed<Conversion>, Converted>,
}

impl Scoped {
    fn clear(&mut self) {
        self.reduction.clear();
        self.reduction_door.clear();
        self.forced.clear();
        self.closed.clear();
        self.sorts.clear();
        self.same.clear();
    }

    /// What [`Caches::retain_reductions_without`] keeps of the live window, kept of this one.
    fn retain_without(&mut self, name: &Mention) {
        self.reduction
            .retain(|_, reduct| !reduct.answer.mentions_name(name));
        let reduction = &self.reduction;
        self.reduction_door
            .retain(|_, key| reduction.contains_key(key));
        self.forced
            .retain(|_, value| !value.answer.mentions_name(name));
        self.closed.retain_without(name);
        self.sorts.clear();
        self.same.clear();
    }
}

impl Caches {
    pub fn new() -> Self {
        Self::default()
    }

    /// The definitions in view changed at once: what a settled spelling or a kept window read of them may have, and nothing names what.
    pub fn note_redefinition(&mut self) {
        self.redefinitions += 1;
    }

    /// The footing of an answer taken now, under the journal of solutions as `solutions` names it ([`Footing`]): `exact` where a solution committed since moves it, `levels` the universe solver's state where a question was declined on the way, `universes` where it holds a universe metavariable, `asked` where a question was put to conversion on the way.
    pub fn footing(
        &self,
        solutions: SolutionPrefix,
        exact: bool,
        levels: Option<UniverseStateToken>,
        universes: bool,
        asked: bool,
    ) -> Footing {
        Footing {
            solutions,
            exact: exact || self.wholesale,
            levels,
            rewrites: (universes || self.wholesale).then_some(self.rewrites),
            withdrawals: (asked || self.wholesale).then_some(self.withdrawals),
            redefinitions: self.redefinitions,
        }
    }

    /// Whether no rewrite, withdrawal or redefinition `footing` reads has landed since it was taken.
    pub fn counts_stand(&self, footing: &Footing) -> bool {
        footing
            .rewrites
            .is_none_or(|rewrites| rewrites == self.rewrites)
            && footing
                .withdrawals
                .is_none_or(|withdrawals| withdrawals == self.withdrawals)
            && footing.redefinitions == self.redefinitions
    }

    /// Record a write to a certifier store, poisoning any elaboration-cache insert whose computation spans it.
    pub fn note_write(&mut self) {
        self.mutation_stamp.fresh();
    }

    /// Record a universe-solver write the guard could not see (seeding); `universe_stamp` covers the guarded path.
    pub fn note_universe_write(&mut self) {
        self.universe_mutation_stamp.fresh();
    }

    /// The universe stamp itself, for `UniverseMutation`'s drop guard: solver mutations bump it only when solver state actually changed, so read-equivalent solver calls stay cache-pure.
    pub fn universe_stamp(&self) -> &Entropy {
        &self.universe_mutation_stamp
    }

    /// Snapshot both stamps — a `Miss`'s purity witness.
    pub fn stamps(&self) -> ElaborationStamp {
        ElaborationStamp {
            terms: self.mutation_stamp.clone(),
            universes: self.universe_mutation_stamp.clone(),
        }
    }

    /// Whether nothing has been written since `stamps` was taken — the purity half of the elaboration cache's insert gate.
    pub fn stamps_unchanged(&self, stamp: &ElaborationStamp) -> bool {
        self.mutation_stamp == stamp.terms && self.universe_mutation_stamp == stamp.universes
    }

    /// The remembered reduct of `term`, as plain reduction took it where `plain` and as a judgment's did otherwise.
    ///
    /// A hit through the second door is served at the asking spelling's levels and sorts, and is declined where the stored spelling's do not map onto them ([`AcrossUniverses`]).
    ///
    /// A spelling holding a term metavariable, and one whose stored reduct holds one, is answered by the exact table alone: a solution can hold a universe metavariable the key holds too, which carrying would move in the key and not in the solution ([`AcrossUniverses`]).
    pub fn reduction_get(&mut self, term: &Term, plain: bool) -> Option<(Term, Option<Footing>)> {
        let plain = usize::from(plain);
        let key = self.key(term);
        if let Some(reduct) = self.lasting[plain]
            .get(&key)
            .or_else(|| self.reduction[plain].get(&key))
        {
            return Some((reduct.answer.clone(), reduct.footing.clone()));
        }
        if term.has_local_free() {
            return None;
        }
        let hash = term.hash_up_to_universes();
        let stored = |door: &HashMap<u64, Term>, table: &HashMap<Term, Filed>| {
            let key = door.get(&hash)?;
            let filed = table.get(key).filter(|filed| filed.footing.is_none())?;
            Some((key.clone(), filed.answer.clone()))
        };
        let (key, reduct) = stored(&self.reduction_door[plain], &self.reduction[plain])
            .or_else(|| stored(&self.lasting_door[plain], &self.lasting[plain]))?;
        // An entry recording that a term is its own weak-head form says the same of every spelling the stored one carries to, as any hit does, and the asking spelling is the one to hand back: the stored one was written elsewhere, and a Π-type served in its place carried that spelling's binder names into a report about this one. A spelling the door equates and the stored one does not carry to is no hit: a polymorphic name standing bare is withheld where its instance unfolds.
        if reduct == key {
            let served = AcrossUniverses::between(&key, term).is_some();
            sample!("reduction::across_levels", u64::from(served));
            return served.then(|| (term.clone(), None));
        }
        let adapted = (!term.has_metavar() && !reduct.has_metavar())
            .then(|| AcrossUniverses::between(&key, term))
            .flatten()
            .and_then(|across| across.carried(&reduct));
        sample!("reduction::across_levels", u64::from(adapted.is_some()));

        adapted.map(|reduct| (reduct, None))
    }

    /// The closed machine's memo for the reduction `plain` names.
    pub fn closed_memo(&mut self, plain: bool) -> &mut ClosedMemo {
        &mut self.closed[usize::from(plain)]
    }

    pub fn reduction_insert(
        &mut self,
        term: Term,
        reduct: Term,
        plain: bool,
        footing: Option<Footing>,
    ) {
        let plain = usize::from(plain);
        let term = self.key(&term);
        let (table, door) = match footing.is_none() && lasting(&term) && lasting(&reduct) {
            true => (&mut self.lasting[plain], &mut self.lasting_door[plain]),
            false => (&mut self.reduction[plain], &mut self.reduction_door[plain]),
        };
        if footing.is_none() && !term.has_local_free() {
            door.entry(term.hash_up_to_universes())
                .or_insert_with(|| term.clone());
        }
        self.filings += 1;
        table.insert(
            term,
            Filed {
                answer: reduct,
                filed: self.filings,
                footing,
            },
        );
    }

    /// How many reducts, forced values and proof binders' answers have been filed: what a rollback's mark records, to keep at the rollback what was filed before it ([`Caches::invalidate_for_rollback`]).
    pub fn filings(&self) -> u64 {
        self.filings
    }

    /// What `term` was forced to, as plain reduction forced it where `plain` and as a judgment's did otherwise ([`Caches::forced`]).
    pub fn forced_get(&self, term: &Term, plain: bool) -> Option<Term> {
        let plain = usize::from(plain);
        let key = self.key(term);

        self.lasting_forced[plain]
            .get(&key)
            .or_else(|| self.forced[plain].get(&key))
            .map(|forced| forced.answer.clone())
    }

    pub fn forced_insert(&mut self, term: Term, value: Term, plain: bool) {
        let plain = usize::from(plain);
        let term = self.key(&term);
        let table = match lasting(&term) && lasting(&value) {
            true => &mut self.lasting_forced[plain],
            false => &mut self.forced[plain],
        };
        self.filings += 1;
        table.insert(
            term,
            Filed {
                answer: value,
                filed: self.filings,
                footing: None,
            },
        );
    }

    /// What a climb of `group` found, where it is remembered: `Some(None)` where the group's unfolding is not read.
    pub fn held_kept(&self, group: &RecGroup) -> Option<Option<HeldHeads>> {
        self.held.get(&Keyed::new(group.clone())).cloned()
    }

    /// Remember what a climb of `group`, a group naming no local and holding no metavariable, found, for as long as the lasting reducts stand.
    pub fn keep_held(&mut self, group: RecGroup, held: Option<HeldHeads>) {
        self.held.insert(Keyed::new(group), held);
    }

    /// What classifying the stuck operation `term` found, where it is remembered.
    pub fn classification(&self, term: &Term) -> Option<Rc<Classification>> {
        self.classifications
            .get(term)
            .or_else(|| self.classified.get(term))
            .cloned()
    }

    /// Remember what classifying the stuck operation `term` found, for as long as what it read stands: stored for nothing, as a reduct is.
    pub fn classification_insert(&mut self, term: Term, classification: Classification) {
        let table = match classification.classed() {
            true => &mut self.classified,
            false => &mut self.classifications,
        };
        table.insert(term, Rc::new(classification));
    }

    /// Every reduct and forced value of both reductions and both lives, the second doors indexing the reducts, the classifications the elaborator's conversion classed, the sorts read through them, and the scrutinees remembered as the certifier spells them.
    fn clear_reductions(&mut self) {
        self.clear_lasting();
        self.clear_scope();
    }

    /// What a boundary of the scope can reach: [`Caches::clear_scope`]. The lasting reducts stay, but under [`Caches::wholesale`].
    fn clear_scoped_reductions(&mut self) {
        if self.wholesale {
            self.clear_lasting();
        }
        self.clear_scope();
    }

    /// The reducts and forced values that stand for the declaration, their second doors, and every closed run's answer.
    fn clear_lasting(&mut self) {
        for table in self.lasting.iter_mut().chain(&mut self.lasting_forced) {
            table.clear();
        }
        for door in &mut self.lasting_door {
            door.clear();
        }
        for closed in &mut self.closed {
            closed.clear();
        }
        self.held.clear();
    }

    /// The reducts and forced values that may read the scope, with the reducts' second doors and the closed runs' answers of that life, the classifications the elaborator's conversion classed, the sorts, and the scrutinees remembered as the certifier spells them.
    fn clear_scope(&mut self) {
        for table in self.reduction.iter_mut().chain(&mut self.forced) {
            table.clear();
        }
        for door in &mut self.reduction_door {
            door.clear();
        }
        for closed in &mut self.closed {
            closed.clear_scoped();
        }
        self.classified.clear();
        self.clear_sorts();
        self.certifier_spellings.get_mut().clear();
    }

    /// A lookup found no definition for `name`: a reduct remembered from here on may be stuck on its absence.
    pub fn note_absent(&self, name: &Mention) {
        self.absent.borrow_mut().insert(*name);
    }

    /// Every remembered sort and every verdict filed beside them, of both reductions.
    fn clear_sorts(&mut self) {
        for sorts in &mut self.sorts {
            sorts.clear();
        }
        for same in &mut self.same {
            same.clear();
        }
    }

    /// The remembered sort of `type_`, where nothing was written since it was filed: as plain reduction read it where `plain`, and as a judgment's did otherwise.
    pub fn sort_get(&mut self, type_: &Term, plain: bool) -> Option<Sort> {
        self.settle_sorts();

        self.sorts[usize::from(plain)]
            .get(&self.key(type_))
            .cloned()
    }

    pub fn sort_insert(&mut self, type_: Term, plain: bool, sort: Sort) {
        self.settle_sorts();
        let type_ = self.key(&type_);
        self.sorts[usize::from(plain)].insert(type_, sort);
    }

    /// `term` as the reducts and the sorts are filed and asked by: its canonical node where it is [`lasting`], and itself otherwise.
    ///
    /// **A lasting term is one node however often it is built.** A type written once and checked against at each level of a value is built again at each, and two equal terms in two allocations are compared node by node at every probe that finds one, so a nesting asks its depth at each of its levels. A key that names a local or a metavariable is the scope's, and stands as it is: a metavariable's spine is as wide as the scope it was born in, which consing it would walk.
    fn key(&self, term: &Term) -> Term {
        match lasting(term) {
            true => self.keys.share(term),
            false => term.clone(),
        }
    }

    /// What `conversion` was answered to be, where nothing was written since, its two sides in either order where it is asked at [`Relation::Equal`]: as plain reduction asked where `plain`, and as a judgment's did otherwise.
    pub fn same_get(&mut self, conversion: &Keyed<Conversion>, plain: bool) -> Option<Converted> {
        self.settle_sorts();

        let same = &self.same[usize::from(plain)];
        if same.is_empty() {
            return None;
        }
        let Conversion {
            by,
            this,
            that,
            relation,
        } = conversion.key();
        let swapped = || {
            Keyed::new(Conversion {
                by: by.clone(),
                this: that.clone(),
                that: this.clone(),
                relation: *relation,
            })
        };
        same.get(conversion)
            .or_else(|| match relation {
                Relation::Equal => same.get(&swapped()),
                Relation::Below => None,
            })
            .cloned()
    }

    pub fn same_insert(
        &mut self,
        conversion: Keyed<Conversion>,
        plain: bool,
        converted: Converted,
    ) {
        self.settle_sorts();
        self.same[usize::from(plain)].insert(conversion, converted);
    }

    /// Empty the sorts and the verdicts where either stamp has moved since they were filed, and file what follows under the stamps as they stand.
    fn settle_sorts(&mut self) {
        if !self.stamps_unchanged(&self.sorts_at) {
            self.clear_sorts();
            self.sorts_at = self.stamps();
        }
    }

    /// `term` as the certifier spells it, where that has been remembered.
    pub fn certifier_spelling_get(&self, term: &Term) -> Option<Term> {
        self.certifier_spellings.borrow().get(term).cloned()
    }

    pub fn certifier_spelling_insert(&self, term: Term, spelled: Term) {
        self.certifier_spellings.borrow_mut().insert(term, spelled);
    }

    /// Whether the binder `name` is a proof, where that has been asked.
    pub fn proof_get(&self, name: &Free) -> Option<bool> {
        self.proofs.get(name).map(|filed| filed.answer)
    }

    pub fn proof_insert(&mut self, name: Free, proof: bool) {
        self.filings += 1;
        self.proofs.insert(
            name,
            Filed {
                answer: proof,
                filed: self.filings,
                footing: None,
            },
        );
    }

    /// Hold no answer of whether the binder `name` is a proof: it is asked again where it is next named.
    pub fn proof_remove(&mut self, name: &Free) {
        self.proofs.remove(name);
    }

    /// A new declaration: every table is discarded — the reducts and the elaborations — so that what one declaration can afford is decided by nothing the declarations before it left behind.
    pub fn begin_declaration(&mut self) {
        self.keys = Sharing::new();
        self.note_redefinition();
        self.proofs.clear();
        self.opened.get_mut().clear();
        self.classifications.clear();
        self.clear_reductions();
        self.clear_elaborations();
        // A bracket in progress hands back what its window held under the state replaced, which answers for nothing here.
        for window in &mut self.windows {
            for scoped in &mut window.scoped {
                scoped.clear();
            }
            window.certifier_spellings.clear();
        }
    }

    /// `group` opened by unfolding `name`, kept where no name opened it before in the declaration in progress.
    pub fn note_opened(&self, group: &RecGroup, name: Global) {
        self.opened
            .borrow_mut()
            .entry(Keyed::new(group.clone()))
            .or_insert(name);
    }

    /// The name reduction first opened `group` from in the declaration in progress.
    pub fn opened_from(&self, group: &RecGroup) -> Option<Global> {
        self.opened
            .borrow()
            .get(&Keyed::new(group.clone()))
            .copied()
    }

    /// The group reduction opened in the declaration in progress that `group` is an instance of, beside the instance `group` stands at ([`instance_between`]): `scheme` answers what the definition a group was opened from is generalized over. A definition generalized over a level is opened as its stored value, and what a reduct holds of it is that value at the levels its occurrence states, which the reduction table may have carried from another occurrence's, so an instance is known by what it is and by no record of its opening.
    ///
    /// The groups are tried in the order of the names they were opened from, so the answer follows no table's order.
    pub fn opened_instance(
        &self,
        group: &RecGroup,
        scheme: impl Fn(&Global) -> Option<UniverseContext>,
    ) -> Option<(RecGroup, Universes)> {
        // Found by the hash up to levels and sorts, which every instance of a group shares with it, and decided by the instantiation.
        let hash = Term::rec_proj(group.clone(), 0).hash_up_to_universes();
        let mut opened = self
            .opened
            .borrow()
            .iter()
            .filter(|(declared, _)| {
                Term::rec_proj(declared.key().clone(), 0).hash_up_to_universes() == hash
            })
            .map(|(declared, name)| (*name, declared.key().clone()))
            .collect::<Vec<_>>();
        opened.sort_by_key(|(name, _)| *name);

        opened.into_iter().find_map(|(name, declared)| {
            let universes = instance_between(&declared, group, &scheme(&name)?)?;

            Some((declared, universes))
        })
    }

    pub fn elaboration_get(
        &self,
        term: &Lowered,
        expected: Option<&Term>,
        privacy_checked: bool,
        plain: bool,
    ) -> Option<(Term, Term)> {
        self.elaboration
            .get(&ElaborationKey::of(term, expected, privacy_checked, plain))
            .cloned()
    }

    pub fn elaboration_insert(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
        privacy_checked: bool,
        plain: bool,
        result: &(Term, Term),
    ) {
        self.elaboration.insert(
            ElaborationKey::of(term, expected, privacy_checked, plain),
            result.clone(),
        );
    }

    /// Open a table for an oracle bracket being entered.
    pub fn begin_oracle(&mut self) {
        self.oracle.push(HashMap::new());
    }

    /// Discard the table of the oracle bracket being left.
    pub fn end_oracle(&mut self) {
        self.oracle.pop();
    }

    /// Whether an oracle bracket is live, so an elaboration the table above refuses may be remembered for it.
    pub fn in_oracle(&self) -> bool {
        !self.oracle.is_empty()
    }

    pub fn oracle_get(
        &self,
        term: &Lowered,
        expected: Option<&Term>,
        privacy_checked: bool,
        plain: bool,
    ) -> Option<(Term, Term)> {
        self.oracle
            .last()?
            .get(&ElaborationKey::of(term, expected, privacy_checked, plain))
            .cloned()
    }

    pub fn oracle_insert(
        &mut self,
        term: &Lowered,
        expected: Option<&Term>,
        privacy_checked: bool,
        plain: bool,
        result: &(Term, Term),
    ) {
        if let Some(table) = self.oracle.last_mut() {
            table.insert(
                ElaborationKey::of(term, expected, privacy_checked, plain),
                result.clone(),
            );
        }
    }

    /// Every remembered elaboration: the table that outlives a bracket and every live bracket's. An oracle's entries rest on everything the table above's do and on more — they may carry level metavariables and certify no purity — so every protocol below that clears the one clears the others through this.
    fn clear_elaborations(&mut self) {
        self.elaboration.clear();
        for table in &mut self.oracle {
            table.clear();
        }
    }

    /// A counterfactual refinement was registered: a refinement key can be a `#`-free stuck application of globals, so it can have influenced any entry that may read the scope — the scoped reducts and the elaborations clear wholesale, and the write is stamped. A lasting reduct stays: no equation answers a term that names no local.
    pub fn invalidate_for_refinement(&mut self) {
        self.note_write();
        self.clear_scoped_reductions();
        self.clear_elaborations();
    }

    /// A name was *re*defined (or an assumption's universe scheme rewritten in place): the old value may sit consumed inside a reduct or an elaboration result that no longer mentions the name, leaving nothing for a selective retain to key on — both caches clear wholesale, and the write is stamped.
    pub fn invalidate_for_redefinition(&mut self) {
        self.note_redefinition();
        self.note_write();
        self.clear_reductions();
        self.clear_elaborations();
    }

    /// A name was *freshly* defined. A fresh definition can only unstick reductions that read this name's absence, and a stuck read always leaves the name free in the WHNF — so the reduction cache retains every entry whose result does not mention it instead of clearing. A name no lookup found absent unstuck nothing, and no reduct is read for it ([`Caches::note_absent`]): the definitions a declaration mints cost what they define, not what was remembered before them. The elaboration cache survives untouched: its insert gate already refused every entry naming a not-yet-defined global. No stamp — definition is the one ambient fact a pure run may read, and the settled-globals gate covers it.
    pub fn retain_reductions_without(&mut self, name: &Mention) {
        if self.absent.get_mut().remove(name) {
            let lives = self
                .reduction
                .iter_mut()
                .zip(&mut self.reduction_door)
                .chain(self.lasting.iter_mut().zip(&mut self.lasting_door));
            for (reduction, door) in lives {
                reduction.retain(|_, reduct| !reduct.answer.mentions_name(name));
                // The second door indexes exact keys, so it keeps exactly the ones the exact table kept.
                door.retain(|_, key| reduction.contains_key(key));
            }
            for forced in self.forced.iter_mut().chain(&mut self.lasting_forced) {
                forced.retain(|_, value| !value.answer.mentions_name(name));
            }
            // A window set aside is handed back after the definition, which may outlive the bracket.
            for window in &mut self.windows {
                for scoped in &mut window.scoped {
                    scoped.retain_without(name);
                }
            }
            for closed in &mut self.closed {
                closed.retain_without(name);
            }
        }
        // A sort is read through reducts and names none, so it has nothing to be retained by.
        self.clear_sorts();
    }

    /// An assumption's type was replaced in place (`reassume`), or an arm bound its locals again at the types its case gives them (`assume_all`): an entry elaborated before could embed the type that stood, a `rec` group's lowered signature among them, so the elaboration cache clears. A reduct can rest on such a type too, through a question it put to conversion, and none goes here: an arm clears them as it opens (`Context::solve`) and as it closes ([`Caches::invalidate_frame_exit`]), and `reassume` puts in place the type that stood, elaborated. Stamped.
    pub fn invalidate_for_reassumption(&mut self) {
        self.note_write();
        self.clear_elaborations();
    }

    /// A local frame was dropped. A refinement dropped with it, or a local it bound again at another type, can have influenced any entry that may read the scope, a type through a question reduction put to conversion, so the scoped reducts and the elaborations clear; a dropped frame *definition* clears only the scoped reducts — `reduce_let` defines under written binder labels a reduct can fold in, while elaboration-position terms name only `/`-qualified globals and `#`-minted locals, so no elaboration entry can reference a written frame label. A lasting reduct names no local, so neither reaches it. No stamp: the frame's own writes were stamped when they landed.
    pub fn invalidate_frame_exit(&mut self, refined_or_retyped: bool, dropped_definitions: bool) {
        // The frame's binders go with it, and a sort is read off a binder's type: the write that opened one was stamped, and nothing stamps its closing.
        self.clear_sorts();
        if refined_or_retyped {
            self.clear_scoped_reductions();
            self.clear_elaborations();
        } else if dropped_definitions {
            self.clear_scoped_reductions();
        }
    }

    /// A bracket of the scope begins: the live window's scoped answers, of the reductions `bracket` reaches, are set aside, and the bracket starts from `kept`, what the last settlement under its window remembered — its sorts and verdicts only where nothing has been written since they were judged — or from none, as a boundary would leave it. What the live window remembered is what asking again gives once the bracket closes — a settlement commits nothing and files a stuck form only once every entry it could match has been settled, and a stand writes nothing to the frames it sets aside — so [`Caches::leave_window`] hands it back. What a bracket clears inside it is its own: a rollback there unwinds what it committed, a rewrite of levels pins the levels it minted, and a redefinition rebinds a label of its frame. Under [`Caches::wholesale`] each side of a bracket is a boundary that clears, and nothing is kept.
    pub fn enter_window(&mut self, bracket: Bracket, kept: Option<Window>) {
        if self.wholesale {
            self.clear_reductions();
            return;
        }
        // A sort or a verdict set aside answers again once the bracket closes, so it is one that answers now.
        self.settle_sorts();
        let live = self.take_window(bracket);
        self.windows.push(live);
        if let Some(mut kept) = kept {
            // A sort or a verdict kept answers only where nothing was written since it was judged: a binder opened or a solution committed since may move what it read.
            if !self.stamps_unchanged(&kept.judged_at) {
                for scoped in &mut kept.scoped {
                    scoped.sorts.clear();
                    scoped.same.clear();
                }
            }
            self.install_window(kept);
        }
    }

    /// The bracket [`Caches::enter_window`] began closes, and the window it set aside is handed back. What a settlement or the filter remembered is handed to its caller, to keep for the next reading of its view for as long as what it read stands (`Frames::keep_window`). A stand's goes. A settlement's sorts and verdicts come back with its reducts and answer under the stamps as they stand, since reduction alone ran in between; a stand's go.
    pub fn leave_window(&mut self) -> Option<Window> {
        if self.wholesale {
            self.clear_reductions();
            return None;
        }
        let live = self.windows.pop().expect("a bracket left was entered");
        let bracket = live.bracket;
        let own = self.take_window(bracket);
        self.install_window(live);
        match bracket.keeps_judgments() {
            true => self.sorts_at = self.stamps(),
            false => {
                for &index in bracket.reductions() {
                    self.sorts[index].clear();
                    self.same[index].clear();
                }
            }
        }

        matches!(bracket, Bracket::Settlement { .. }).then_some(own)
    }

    /// The scoped tables of the reductions `bracket` reaches, taken out and none left in their place.
    fn take_window(&mut self, bracket: Bracket) -> Window {
        let mut window = Window {
            bracket,
            scoped: Default::default(),
            certifier_spellings: mem::take(self.certifier_spellings.get_mut()),
            classified: HashMap::new(),
            judged_at: self.sorts_at.clone(),
        };
        for &index in bracket.reductions() {
            let scoped = &mut window.scoped[index];
            scoped.reduction = mem::take(&mut self.reduction[index]);
            scoped.reduction_door = mem::take(&mut self.reduction_door[index]);
            scoped.forced = mem::take(&mut self.forced[index]);
            scoped.closed = self.closed[index].set_aside();
            scoped.sorts = mem::take(&mut self.sorts[index]);
            scoped.same = mem::take(&mut self.same[index]);
        }
        if bracket.reductions().contains(&0) {
            window.classified = mem::take(&mut self.classified);
        }

        window
    }

    /// `window`'s tables in place of the scoped tables of the reductions its bracket reaches.
    fn install_window(&mut self, mut window: Window) {
        for &index in window.bracket.reductions() {
            let scoped = mem::take(&mut window.scoped[index]);
            self.reduction[index] = scoped.reduction;
            self.reduction_door[index] = scoped.reduction_door;
            self.forced[index] = scoped.forced;
            self.closed[index].hand_back(scoped.closed);
            self.sorts[index] = scoped.sorts;
            self.same[index] = scoped.same;
        }
        *self.certifier_spellings.get_mut() = window.certifier_spellings;
        if window.bracket.reductions().contains(&0) {
            self.classified = window.classified;
        }
    }

    /// A judgment stands on held frames, or leaves them, across a refinement in either set of frames or a definition they state otherwise: an elaboration taken on one side must not answer on the other, so the elaborations clear. The reducts go into the window the stand sets aside ([`Caches::enter_window`]).
    pub fn invalidate_for_stand(&mut self) {
        self.clear_elaborations();
    }

    /// Universe levels were rewritten in place (defaulting, finalization, instance closure): cached reducts and elaborations may embed the pre-rewrite levels, so the scoped reducts and the elaborations clear. A lasting reduct names no universe metavariable, so no rewrite reaches it. The solver write itself is stamped by the `UniverseMutation` guard.
    pub fn invalidate_for_universe_rewrite(&mut self) {
        self.rewrites += 1;
        self.clear_scoped_reductions();
        self.clear_elaborations();
    }

    /// Solutions were rolled back to a mark taken when `filings` answers had been filed — the one *un*-monotonic store transition — and both stamps tick. A reduct or forced value filed since may have read what the rollback unwound, a solution, a link or a level constraint, a lasting one through a definition still being elaborated, and goes, with everything read through reducts: the closed runs' answers, the classifications the elaborator's conversion classed, the sorts, the verdicts and the spellings. One filed before the mark read nothing the rollback unwound, which undefines nothing, and stays ([`Filed`]).
    pub fn invalidate_for_rollback(&mut self, filings: u64) {
        // Whether a binder is a proof was read off its type under the solutions the rollback unwinds, a metavariable in it solved since the mark among them, so an answer filed since is asked again.
        self.proofs.retain(|_, proof| proof.filed <= filings);
        if self.wholesale {
            self.invalidate_for_restamp();
            return;
        }
        self.note_write();
        self.note_universe_write();
        let stands = |filed: &Filed| filed.filed <= filings;
        // How many reducts the rollback throws away.
        sample!(
            "caches::rollback_dropped",
            self.lasting
                .iter()
                .chain(&self.reduction)
                .flat_map(HashMap::values)
                .filter(|filed| !stands(filed))
                .count() as u64
        );
        for plain in 0..2 {
            for table in [
                &mut self.reduction[plain],
                &mut self.lasting[plain],
                &mut self.forced[plain],
                &mut self.lasting_forced[plain],
            ] {
                table.retain(|_, filed| stands(filed));
            }
            // The second doors index exact keys, so each keeps exactly the ones its table kept.
            let (reduction, lasting) = (&self.reduction[plain], &self.lasting[plain]);
            self.reduction_door[plain].retain(|_, key| reduction.contains_key(key));
            self.lasting_door[plain].retain(|_, key| lasting.contains_key(key));
        }
        for closed in &mut self.closed {
            closed.clear();
        }
        self.classified.clear();
        self.clear_sorts();
        self.certifier_spellings.get_mut().clear();
        // Entries are metavar-free on both key and value, so an un-solve cannot invalidate them in principle; cleared anyway while the rollback bracket is young — conservative and cheap.
        self.clear_elaborations();
    }

    /// Standing solutions were rewritten in place to terms they already denote: a reduct of either life may have gone through a spelling replaced, whenever it was filed, so both caches clear whole and both stamps tick.
    pub fn invalidate_for_restamp(&mut self) {
        self.note_write();
        self.note_universe_write();
        self.clear_reductions();
        self.clear_elaborations();
    }

    /// The elaboration island changed (a new top-level item): representation-privacy checks are island-relative, so an entry elaborated under one item's island must not answer for another's. Reducts are island-independent and survive.
    pub fn invalidate_for_island_change(&mut self) {
        self.clear_elaborations();
    }

    /// Universe constraints were discarded at a transaction boundary with actual solver-state change: elaboration entries may have certified purity against constraints that no longer exist.
    pub fn invalidate_for_universe_transaction(&mut self) {
        self.clear_elaborations();
    }

    /// Level constraints were withdrawn from a scope in which a judgment's reduction put a question to conversion: a reduct taken there may rest on an answer those constraints gave, so the scoped reducts go. A lasting one asked nothing: reduction puts no question to conversion about a term that names no local. No stamp: the withdrawal itself was stamped.
    pub fn invalidate_for_withdrawn_answers(&mut self) {
        self.withdrawals += 1;
        // How many reducts the clear throws away.
        sample!(
            "caches::withdrawn_dropped",
            (self.reduction[0].len() + self.reduction[1].len()) as u64
        );
        self.clear_scoped_reductions();
    }
}

/// The instance of `scheme` at which `declared`, a group as its definition states it, is `held`: each parameter the scheme generalizes over at the level `held` states in its place, and each sort at the sort, read off the pairs the two differ in by the walk conversion reads levels by ([`Term::level_differences`]) under [`EveryPosition`]. A parameter the two do not differ at stands for itself, the declaration in progress stating one of its own there.
///
/// **Proposed by the walk, accepted by the instantiation.** The answer is served only where `declared` at the instance read *is* `held`: a parameter stated only inside a larger level, which the walk hands back whole, a parameter sent to two levels, and two groups apart in more than their universes each answer none.
fn instance_between(
    declared: &RecGroup,
    held: &RecGroup,
    scheme: &UniverseContext,
) -> Option<Universes> {
    let declared = Term::rec_proj(declared.clone(), 0);
    let held = Term::rec_proj(held.clone(), 0);
    let differences = declared.level_differences(&held, |_| false, &EveryPosition)?;

    let mut universes = scheme.identity_instance();
    for (stated, standing) in differences.compared {
        let parameter =
            (0..universes.levels.len()).find(|index| stated == Level::param(UniverseParam(*index)));
        if let Some(parameter) = parameter {
            universes.levels[parameter] = standing;
        }
    }
    for (stated, standing) in differences.sorts {
        if let Quality::Param(QualityParam(parameter)) = stated
            && let Some(sort) = universes.qualities.get_mut(parameter)
        {
            *sort = standing;
        }
    }

    (instantiate_universes(&declared, &universes).ok()? == held).then_some(universes)
}

/// How a spelling stored in the reduction table is carried to another that shares its hash up to levels and sorts: each universe metavariable of the stored spelling to the level the asking one states in its place, and each sort metavariable to the sort it states, so that the stored spelling carried is the asking one. A reduct stored under the one is the answer for the other once carried ([`Self::carried`]).
///
/// **A matching, sound by level-parametricity.** No reduction rule reads a level — `Type u` is a payload, never a scrutinee — so a reduct is a function of its term's spelling, every universe metavariable in it a variable of the match whether the solver has solved it or not, and the stored reduct carried is the reduct of the stored spelling carried. What else a reduction reads stays out of the reduct's levels: a definition is closed and instantiated at the key's own levels, an answer conversion gave from a level constraint leaves the reduction remembering nothing (`reduce`'s `remember`), an instance the reduct holds is opened again at the carried levels ([`Caches::reduction_get`]), and a spelling holding a term metavariable, whose solution can hold a universe metavariable the key holds, is kept from the door.
///
/// **Proposed by the walk over the pair, accepted by the contract.** The substitution is read off the pairs the two spellings differ in, by the walk conversion reads levels by ([`Term::level_differences`]) under [`EveryPosition`]: a pair whose stored side is no bare metavariable, a pair under a universe binder, which is its group's to read, and a metavariable sent to two levels each decline ([`Self::between`]). The hit is served only where the stored spelling carried *is* the asking one, which holds what the walk does not report: a metavariable the asking spelling keeps where the substitution would move it, and a level kept as it stands that names a metavariable the substitution moves. Two spellings apart in more than their universes, a recursive group that binds its own levels against one that binds none among them, the walk refuses.
///
/// **Carried as a solution is.** A level a metavariable is sent to is stated at universe-binder depth zero, and is shifted past the binders above each place it lands at by the walk the solver's zonk runs ([`substitute_universe_metas`]).
///
/// **A sort an instance states is a payload as a level is.** The hash passes over an instance whole, the sorts it states with its levels, so two spellings it finds alike may state different sorts: an occurrence of a family at `Prop` beside one at `Type`, or two whose sorts are metavariables of their own. No reduction rule reads one, and the reduct holds them, so they are mapped as the levels are: a stored metavariable to the one sort the asking spelling states in its place, and a stored `Prop`, `Type` or parameter to nothing but itself. Served with the stored sorts, the second occurrence would be read at the first one's.
struct AcrossUniverses {
    levels: Rc<HashMap<UniverseMetaId, Level>>,
    sorts: Rc<HashMap<QualityMetaId, Quality>>,
}

impl AcrossUniverses {
    /// From `key`, a stored spelling, to `query`, which shares its hash up to levels and sorts: the substitution read off the pairs the two differ in, where it carries the one to the other, and none where the two are apart in more.
    fn between(key: &Term, query: &Term) -> Option<Self> {
        // A spelling with no universe data has nothing to carry.
        if !key.has_universe_data() || !query.has_universe_data() {
            return None;
        }
        let differences = key.level_differences(query, |_| false, &EveryPosition)?;

        let mut levels: HashMap<UniverseMetaId, Level> = HashMap::new();
        for (stored, asked) in differences.compared {
            match levels.insert(bare_meta(&stored)?, asked.clone()) {
                Some(previous) if previous != asked => return None,
                _ => {}
            }
        }

        let mut sorts: HashMap<QualityMetaId, Quality> = HashMap::new();
        for (stored, asked) in differences.sorts {
            let Quality::Meta(meta) = stored else {
                return None;
            };
            match sorts.insert(meta, asked) {
                Some(previous) if previous != asked => return None,
                _ => {}
            }
        }

        let across = Self {
            levels: Rc::new(levels),
            sorts: Rc::new(sorts),
        };
        (across.carried(key)? == *query).then_some(across)
    }

    /// `quality`, stated at the stored spelling, as the asking one states it.
    fn quality(sorts: &HashMap<QualityMetaId, Quality>, quality: &Quality) -> Quality {
        match quality {
            Quality::Meta(meta) => sorts.get(meta).copied().unwrap_or(*quality),
            stated => *stated,
        }
    }

    /// `term`, written at the stored spelling's universes, at the asking spelling's.
    fn carried(&self, term: &Term) -> Option<Term> {
        let levelled = match self.levels.is_empty() {
            true => term.clone(),
            false => {
                let levels = Rc::clone(&self.levels);
                substitute_universe_metas(term, move |meta| Ok(levels.get(&meta).cloned())).ok()?
            }
        };
        if self.sorts.is_empty() {
            return Some(levelled);
        }

        let sorts = Rc::clone(&self.sorts);
        rewrite_universe_qualities(&levelled, move |quality| {
            Ok::<_, Infallible>(Self::quality(&sorts, quality))
        })
        .ok()
    }
}

/// The metavariable `level` is, when it is one bare metavariable and nothing else.
fn bare_meta(level: &Level) -> Option<UniverseMetaId> {
    if level.constant != 0 {
        return None;
    }
    let mut atoms = level.atoms();
    match (atoms.next(), atoms.next()) {
        (Some((LevelHead::Meta(meta), 0)), None) => Some(meta),
        _ => None,
    }
}
