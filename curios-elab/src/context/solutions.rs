//! The unification state: metavariable birth records and solutions, the solve journal, and the parked-work store.
//!
//! Everything here is frame-independent — a metavariable's record freezes the Γ it was born under and holds the frames it was born under, and parked work holds the frames it blocked under ([`HeldFrames`]), shared with the context and copied for whatever writes to one, so neither is touched by `enter_frame`/`leave_frame`. Writes that must reach the cache stamps are stamped by the `Context` façade; the transactional watermark (`SolutionMark`) also stays there, because it spans this store and the universe solver together.
//!
//! **Which term awaits a metavariable is kept here, and written at three doors.** A term that reads its parts against types holding metavariables awaits them until it has read them all ([`Solutions::enter_awaiting`]): a metavariable is awaited from its birth by the term being read, and the relation moves only where a link is made — a committed solution holds what it mentions to what it solves, a parked problem holds together what it watches ([`Solutions::birth`], [`Solutions::solve`], [`Solutions::park`]). What links hold together is a class ([`Held`]), joined where the link is made and awaited whole by the outermost standing term that awaited any of it, so a chain of links holds its ends: a numeral under two calls waits for the outer one, which no one link says of it. A term that has completed awaits nothing, which a reader sees without a pass: the record stays and the term no longer stands. So whether a choice may still be informed by what encloses it is read off the metavariable's class, and no pass over the store answers it.

use {
    super::{BirthTelescope, Conversion, Converted, HeldFrames, HeldSpines, Met, RuledOut, Sought},
    crate::{
        DeadArm, Expectation, Problem, QualityMark, Refusal, TupleLiteral, Unreached, tuple_literal,
    },
    curios_common::{Entropy, Keyed},
    curios_core::{
        ArgumentSite, Bound, Extent, Free, Func, Metavar, MetavarId, MetavarOrigin, Subterm, Term,
        WitnessOrigin,
    },
    curios_surface::{Lowered, LoweredNumLit, Node, Transient},
    curios_tracing::sample,
    std::{
        cmp::Reverse,
        collections::{BTreeMap, BTreeSet, HashMap},
        mem,
        rc::Rc,
    },
};

/// One metavariable's record, which only the store writes: what it was born with, frozen there; its solution, which transitions `None -> Some(_)` on solve — rolled back to `None` if re-validation rejects the candidate that solved it (`Context::rollback_solutions`); and what its report reads, noted after birth ([`Solutions::note_written`], [`Solutions::mark_proposition`], [`Solutions::note_reduct`], [`Solutions::note_refusal`], [`Solutions::note_dead_arm`], [`Solutions::note_unreached`]).
#[derive(Debug)]
pub struct MetaEntry {
    /// Γ frozen at birth: the local assumption context in binding order, with birth-time types. Drives the scope check and re-validation.
    telescope: BirthTelescope,
    /// How the telescope stands to `frames`: taken with them, so they bind it, or stated for the metavariable.
    scoped: Scoped,
    /// The frames the metavariable was born under, as they stood: what is judged of it is judged standing on them where they are not the live ones ([`Context::at_birth`](super::Context::at_birth)). Their match-arm refinements are what a solution may rest on beyond Γ, and all it may, each in the frame it was registered in, and containment compares them as it compares Γ; their definitions are the birth's; their witness binders are the reader position a report about the metavariable is spelled for; and their innermost dead arm is why an implicit minted there and never solved has no value to take.
    frames: HeldFrames,
    /// The metavariable's type — the `expected` it was checked against at birth.
    result: Term,
    /// `None` while unsolved; `Some(t)` once solved. `t`'s free `Var`s are a subset of `telescope`'s names.
    solution: Option<Term>,
    /// Ordinary inference holes may be solved by conversion. A recursive elaboration slot is filled only where its recursion is elaborated and a placeholder only by the problem parked behind it; conversion treats either, unfilled, as a blocking dependency ([`Solutions::owner_fills`]).
    kind: MetaKind,
    /// Whether `result` is a proposition, decided where an omitted implicit is minted, or at the item's drain where the sort was open there ([`UnsortedSlot`]). It is what tells a *bound* nothing discharged — `Holds(i < n)`, the whole of why a call was refused — from a type argument nothing determined, `@T: Type`, which never was an obligation; the report reads differently for the two, and zonk, which raises it, holds the context immutably and cannot ask the sort itself.
    proposition: bool,
    /// What `result` reduced to when the mint — or a later attempt at a parked discharge — asked whether it was decided, kept when that is an inductive type: the reduct — `False` — is what the unsolved report says beside the bound's spelling, and the report cannot reduce for itself.
    reduct: Option<Term>,
    /// Why the procedure that proves a bound from the facts in scope proved nothing, the last time it was asked: the facts it considered and what its search concluded, which the unsolved report states beside the bound and cannot ask for itself.
    refusal: Option<Rc<Refusal>>,
    /// Why the arm the metavariable was born in is never taken, where a guard says so: found where the bound it stands for was given up, since the report of the bound is made once the arm has closed, by a walk that cannot reduce a guard. An arm its scrutinee's indices rule out is the frames' to say ([`HeldFrames::dead_arm`]).
    dead_arm: Option<(RuledOut, Rc<DeadArm>)>,
    /// Whether that was not found out, the last time it was asked, for the budget it was asked on: the report of the bound says so ([`Error::ran_out`](crate::Error)).
    ran_out: bool,
    /// What the leaf no arm reaches says of itself, where the metavariable is the proof of `False` that leaf waits behind: an unsolved one is reported as the case's refusal, never as an omitted argument.
    unreached: Option<Rc<Unreached>>,
    /// Where the term the metavariable was minted for is written, where its mint was handed one: a call's for an omitted implicit, a literal's for its element type. An unsolved one is reported there, whichever of its occurrences the report's walk meets, since an occurrence a substitution rebuilt carries no place.
    written: Option<Extent>,
    /// The occurrence another metavariable's candidate was offered at, where this one was born to stand in that candidate for one it held ([`Context::restrict_metavar`](super::Context::restrict_metavar)): what the report of an escape names in its place.
    stands_in_for: Option<Rc<Metavar>>,
    /// Whether a match was read with the metavariable open in its goal, so that its arms are what decides it and no match waits for it again ([`Solutions::leave_to_arms`]).
    left_to_arms: bool,
    /// Whether it is the result of a match nothing expects a type of, which that match's arms are to give ([`Solutions::mark_match_result`]).
    match_result: bool,
    /// Whether its solution is a guess among several functions over types, which nothing stated ([`Solutions::mark_guessed`]).
    guessed: bool,
    /// Its place among the metavariables links hold together.
    held: Held,
    /// How many metavariables were born before it: what tells one a term minted from one that stood before the term ([`Solutions::mark_births`]).
    born: u64,
}

impl MetaEntry {
    pub fn telescope(&self) -> &BirthTelescope {
        &self.telescope
    }

    pub fn scoped(&self) -> Scoped {
        self.scoped
    }

    pub fn frames(&self) -> &HeldFrames {
        &self.frames
    }

    pub fn result(&self) -> &Term {
        &self.result
    }

    pub fn solution(&self) -> Option<&Term> {
        self.solution.as_ref()
    }

    pub fn proposition(&self) -> bool {
        self.proposition
    }

    pub fn reduct(&self) -> Option<&Term> {
        self.reduct.as_ref()
    }

    pub fn refusal(&self) -> Option<&Refusal> {
        self.refusal.as_deref()
    }

    pub fn dead_arm(&self) -> Option<(RuledOut, &Rc<DeadArm>)> {
        self.dead_arm.as_ref().map(|(told, dead)| (*told, dead))
    }

    pub fn ran_out(&self) -> bool {
        self.ran_out
    }

    pub fn unreached(&self) -> Option<&Unreached> {
        self.unreached.as_deref()
    }

    pub fn written(&self) -> Option<Extent> {
        self.written
    }

    pub fn stands_in_for(&self) -> Option<&Metavar> {
        self.stands_in_for.as_deref()
    }

    pub(super) fn kind(&self) -> MetaKind {
        self.kind
    }

    /// Whether its solution is what inference found, and no term of the text's own, as a parked check's placeholder holds.
    pub fn is_inferred(&self) -> bool {
        self.kind == MetaKind::Inference
    }

    /// Whether unification is what fills this metavariable, read at an occurrence of `origin`: an inference metavariable that is no proposition, minted for a hole, an implicit or a domain. A written goal reports by its identity, a witness hole is filled by resolution, a bound by its discharge, a parked check's placeholder by that check and a recursive group's slot by its group, and none of those is restricted to a narrower context ([`Context::metavar_restriction`](super::Context::metavar_restriction), [`Context::block_restriction`](super::Context::block_restriction)).
    pub fn unification_fills(&self, origin: &MetavarOrigin) -> bool {
        self.kind == MetaKind::Inference
            && !self.proposition
            && matches!(
                origin,
                MetavarOrigin::Hole | MetavarOrigin::Implicit(_) | MetavarOrigin::Domain(_)
            )
    }
}

/// A metavariable's place in its class: the metavariables a chain of links holds together, each link a committed solution, which holds what it mentions to what it solves, or a parked problem, which holds together what it watches. Whatever may still inform one of them may inform every other, so one term awaits the class whole.
#[derive(Debug, Clone, Copy)]
enum Held {
    /// At the head of its class: the term that awaits the class, as last written — it awaits only while it stands ([`Solutions::awaited`]) — and how many metavariables the class holds.
    Head {
        awaited: Option<AwaitId>,
        members: usize,
    },
    /// Under another metavariable of its class, on the way to the head.
    Under(MetavarId),
}

/// A term that awaits: one that reads its parts against types holding metavariables and takes the choices left among them once it has read them all.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct AwaitId(usize);

/// One awaiting term's record.
#[derive(Debug)]
struct Awaiting {
    /// How many awaiting terms it is read inside: the outermost of two is the one read inside fewer.
    depth: usize,
    /// Whether it is still reading its parts or completing. A term that has completed awaits nothing.
    standing: bool,
}

/// Where a term began to be read, by how many metavariables had been born ([`Solutions::mark_births`]).
#[derive(Debug, Clone, Copy)]
pub struct BirthMark {
    births: u64,
    /// The serial the next problem to wait would stand at: one at it or past it began to wait inside the term.
    waits: u64,
    /// Which sorts had been decided ([`UniverseSolver::quality_mark`](crate::UniverseSolver::quality_mark)).
    sorts: QualityMark,
    /// What the mark around this one had seen informed ([`Solutions::informed`]).
    outer: Option<u64>,
}

/// Where a run began, by what it may leave behind it ([`Solutions::bore_since`], [`Solutions::waits_since`]).
#[derive(Debug, Clone, Copy)]
pub struct RunMark {
    births: u64,
    /// The serial the next problem to wait would stand at.
    waits: u64,
}

impl BirthMark {
    /// Which sorts had been decided where the term began to be read.
    pub fn sorts(&self) -> QualityMark {
        self.sorts
    }
}

/// How a metavariable's telescope stands to the frames it holds.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Scoped {
    /// Taken with the frames where the metavariable was born: they bind every binder of it, each at its type, and a judgment standing on them reads it without assuming it again.
    Held,
    /// Stated for the metavariable — a restriction's stand-in over a narrower context's binders, which the frames both births held may not bind, or a fixture's: a judgment of it assumes the telescope again.
    Stated,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MetaKind {
    Inference,
    RecSlot,
    /// A check's stand-in for the term it rebuilds: one that waits ([`ParkedWork::Checking`]), or one made already, whose term is handed on. Only that check fills it, with the term it rebuilt, so what stands in the tree is what the program wrote: conversion waits on a placeholder, and nothing re-expresses one in another context.
    Placeholder,
}

/// The two types a comparison is of, and what the first is the type of.
#[derive(Debug, Clone)]
pub struct Sides {
    pub inferred: Term,
    pub expected: Term,
    /// Whether the first is the type written of a parameter, which no value has ([`Expectation::annotation`]).
    pub annotation: bool,
}

/// The work a parked problem will retry.
#[derive(Debug, Clone)]
pub enum ParkedWork {
    /// A conversion constraint that quiesced blocked on unsolved metavariables, beside the slot of the callee whose type it holds a term to, where it holds one: what its retry's refusal names.
    ///
    /// `types` are the two the comparison began from: what waits is a part of them, and its refusal is told of the two. One comparison's parts share them.
    Conversion {
        problem: Problem,
        types: Rc<Sides>,
        site: Option<ArgumentSite>,
    },
    /// A whole checking problem: a form met an expected type whose structure is still an unsolved metavariable. The `placeholder` metavariable stands in for the rebuilt term in the tree and is solved with it once the check can run — the spine machinery then splices it everywhere the occurrence travelled. The term is elaborated once: whatever runs the check — a wake's retry, a term's completion, the drain — holds the problem out of the store while it does.
    Checking {
        term: Lowered,
        expected: Expectation,
        placeholder: MetavarId,
    },
    /// A witness-resolution goal whose key type is not yet rigid: `slot` is the metavariable standing in the omitted `use`-argument's place, `goal` its (concept application) type. Woken when a watched metavariable solves; resolution then retries standing on the frames the goal holds.
    ///
    /// `ahead` is whether it is asked ahead of every choice its term takes ([`Context::complete`](super::Context::complete)): a goal not asked yet, which waits only for what the term's parts say outright of its type ([`ask_witness_goal`](crate::ask_witness_goal)). Asked once and not answered, it takes its turn as any other does.
    Witness {
        slot: MetavarId,
        goal: Term,
        provenance: WitnessOrigin,
        ahead: bool,
    },
    /// A decided bound nothing discharged when it was inserted, because its subject still waited on a metavariable — one a later argument or the expectation pins — or because the procedure that proves a bound refused it under a scope that still held one. `slot` is the hole standing in the bound's place, `bound` its type, and `at` whose bound it is. Woken when a watched metavariable solves; the bound is reduced again and the hole filled if it came to truth.
    Discharge {
        slot: MetavarId,
        bound: Term,
        at: BoundAt,
    },
}

/// Whose bound a parked discharge is: an omitted argument's, or the `False` a leaf no arm reaches is closed over, which waits as an omitted bound at `False` does. The search and its wait are one for both; whose argument it is, or which case, the slot's own record says ([`MetaEntry::unreached`]).
#[derive(Debug, Clone, Copy)]
pub enum BoundAt {
    Argument,
    Case,
    /// A derived law's question, whose refusal is the derivation's ([`MetavarOrigin::Law`]).
    Law,
}

/// A problem parked by `expect` (or a blocked intro-form check) to outlive its call. It holds the local frames it was parked under, and its retry stands on them ([`Context::standing_on`](super::Context::standing_on)).
#[derive(Debug, Clone)]
pub struct ParkedProblem {
    pub work: ParkedWork,
    /// The term being checked at park time; its extent anchors the eventual error if the problem never resolves.
    pub origin: Lowered,
    pub frames: HeldFrames,
    /// The unsolved metavariables whose solutions could unblock this — solving any of them is the wake signal.
    pub watching: BTreeSet<MetavarId>,
    /// Whether a completing term has asked it what two calls agree on, and learned nothing. It watches every metavariable unsolved in it, and is parked anew once one is solved, so while it stands the answer does.
    pub disagreed: bool,
    /// The number of the judgment it waits in, where a hearing wrote one: the one in force as it parked, which concludes `blocked` while it waits ([`Solutions::waits_inside`]).
    pub waited: Option<u64>,
    /// The flow its retry ends, where a hearing drew one: out of the judgment it waits in, or, for a comparison, out of the attempt that waited on its problem ([`Context::retrying`](super::Context::retrying)).
    pub flow: Option<u64>,
}

/// The parked problems, each under the serial it was parked at and read in that order, beside the problems each metavariable wakes and the checks each placeholder stands for: a wake reads the problems its solutions name and leaves the rest where they stand.
#[derive(Debug, Default)]
struct Parked {
    problems: BTreeMap<u64, ParkedProblem>,
    serials: u64,
    watchers: HashMap<MetavarId, BTreeSet<u64>>,
    checks: HashMap<MetavarId, BTreeSet<u64>>,
}

impl Parked {
    /// Park `parked`, answering the serial it stands at.
    fn park(&mut self, parked: ParkedProblem) -> u64 {
        let serial = self.serials;
        self.serials += 1;
        self.stand(serial, parked);

        serial
    }

    /// Have `parked` stand at `serial`.
    fn stand(&mut self, serial: u64, parked: ParkedProblem) {
        for id in &parked.watching {
            self.watchers.entry(*id).or_default().insert(serial);
        }
        if let ParkedWork::Checking { placeholder, .. } = &parked.work {
            self.checks.entry(*placeholder).or_default().insert(serial);
        }
        self.problems.insert(serial, parked);
    }

    fn take(&mut self, serial: u64) -> Option<ParkedProblem> {
        let parked = self.problems.remove(&serial)?;
        for id in &parked.watching {
            unindex(&mut self.watchers, id, serial);
        }
        if let ParkedWork::Checking { placeholder, .. } = &parked.work {
            unindex(&mut self.checks, placeholder, serial);
        }
        Some(parked)
    }

    fn get(&self, serial: u64) -> Option<&ParkedProblem> {
        self.problems.get(&serial)
    }

    fn len(&self) -> usize {
        self.problems.len()
    }

    /// Every problem standing at `from` or past it, with its serial, in the order it was parked.
    fn since(&self, from: u64) -> impl Iterator<Item = (u64, &ParkedProblem)> {
        self.problems
            .range(from..)
            .map(|(serial, parked)| (*serial, parked))
    }

    /// Every problem in the order it was parked.
    fn problems(&self) -> impl Iterator<Item = &ParkedProblem> {
        self.problems.values()
    }

    /// Every problem with its serial, in the order it was parked.
    fn serials(&self) -> impl Iterator<Item = (u64, &ParkedProblem)> {
        self.problems
            .iter()
            .map(|(serial, parked)| (*serial, parked))
    }

    /// Where the problems watching any of `solved` stand, in the order they were parked.
    fn watching(&self, solved: &BTreeSet<MetavarId>) -> BTreeSet<u64> {
        solved
            .iter()
            .filter_map(|id| self.watchers.get(id))
            .flatten()
            .copied()
            .collect()
    }

    /// Where the first check parked behind `placeholder` stands.
    fn checking(&self, placeholder: MetavarId) -> Option<u64> {
        self.checks.get(&placeholder)?.first().copied()
    }
}

/// One change to what waits, as a rollback undoes it.
#[derive(Debug)]
enum Moved {
    /// A problem parked, at this serial.
    Parked(u64),
    /// The problem that stood at this serial, taken.
    Taken(u64, Box<ParkedProblem>),
    /// The conversion at this serial noted to have learned nothing ([`ParkedProblem::disagreed`]).
    Disagreed(u64),
    /// The wake signals a sweep consumed.
    Swept(Vec<MetavarId>),
    /// A metavariable left to the arms of a match ([`Solutions::leave_to_arms`]).
    LeftToArms(MetavarId),
}

/// What stands outside an oracle while it is asked ([`Solutions::enter_oracle`]).
#[derive(Debug)]
pub struct Outside {
    floor: Option<u64>,
    depth: usize,
    reading: Option<AwaitId>,
    holding: Option<HeldSpines>,
    newly_solved: Vec<MetavarId>,
    solved_len: usize,
}

/// What waits at a moment, as a rollback puts it back ([`Solutions::unwind_to`]): how many changes were journaled, how many scopes were open, and how many literals had shaped a metavariable.
#[derive(Debug, Clone, Copy)]
pub struct ParkedMark {
    moved_len: usize,
    open: usize,
    shaped_len: usize,
    unsorted_len: usize,
}

/// `serial` out of what `index` holds under `key`, and the key with it where nothing else stands under it.
fn unindex(index: &mut HashMap<MetavarId, BTreeSet<u64>>, key: &MetavarId, serial: u64) {
    if let Some(serials) = index.get_mut(key) {
        serials.remove(&serial);
        if serials.is_empty() {
            index.remove(key);
        }
    }
}

/// A parked conversion as a completing term reads it ([`Solutions::conversions_awaited_by`]): the serial it stands at in the store, the problem, the term it was parked for and the frames it holds.
#[derive(Debug)]
pub struct ParkedConversion {
    pub at: u64,
    pub problem: Problem,
    /// The two types the comparison began from ([`ParkedWork::Conversion`]).
    pub types: Rc<Sides>,
    /// The slot of the callee whose type the conversion holds a term to, where it holds one.
    pub site: Option<ArgumentSite>,
    pub origin: Lowered,
    pub frames: HeldFrames,
    /// [`ParkedProblem::disagreed`].
    pub disagreed: bool,
}

/// What waits in a parked check a completing term has a choice for, read off the check's term: the literal the choice works on, a choice being the check's own answer where nothing else gives one, one among those it admits. Stated here once, so no consumer of the store recognizes a problem by its shape, and whoever takes a choice is handed its literal where it asks what waits and reads the term for nothing more. The order the choices are taken in is the completing term's ([`Context::complete`](crate::Context::complete)).
#[derive(Debug, Clone, Copy)]
pub enum Waiting<'a> {
    /// A tuple literal with a field, as written with labels or in the normal form, which gives the metavariable it waits on its shape: a non-dependent product of one open type a field.
    Shape(TupleLiteral<'a>),
    /// A numeral: those that wait on one metavariable take their default together.
    Numeral(&'a LoweredNumLit),
    /// A lambda, which is checked: at the type its annotations state where every domain is written, and otherwise, after the spines, at the function type its expectation has come to or at the one its annotations and body state.
    Lambda(&'a Func<Lowered>),
    /// A match that splits into cases, which is read at its goal as that has come to stand, its arms deciding what is open in it ([`waits_for_its_goal`](crate::waits_for_its_goal)).
    Match,
}

impl<'a> Waiting<'a> {
    /// What waits in a check of `term`, or `None` where a completing term has no choice for it.
    pub fn of(term: &'a Lowered) -> Option<Self> {
        if let Some(literal) = tuple_literal(term)
            && !literal.fields.is_empty()
        {
            return Some(Waiting::Shape(literal));
        }
        match &**term {
            Node::Transient(Transient::NumLit(literal)) => Some(Waiting::Numeral(literal)),
            Node::Core(Subterm::Func(func)) => Some(Waiting::Lambda(func)),
            Node::Transient(Transient::Matrix(_)) => Some(Waiting::Match),
            _ => None,
        }
    }
}

/// A parked check with a choice a completing term may take for it ([`Waiting::of`]): the term as written, the type it waits at, the placeholder that stands for it and the frames it holds.
#[derive(Debug, Clone)]
pub struct ParkedChoice {
    pub written: Lowered,
    pub expected: Expectation,
    pub placeholder: MetavarId,
    pub frames: HeldFrames,
}

impl ParkedChoice {
    /// What waits in the check, with the literal its choice works on ([`Waiting::of`]).
    pub fn waiting(&self) -> Option<Waiting<'_>> {
        Waiting::of(&self.written)
    }
}

/// A literal that gave a metavariable its shape, kept for the item's drain ([`Solutions::take_shaped`]): its check, and the metavariable as the check's type came to it, which says where it was declared and reads its solution where the literal stands. The check's type as written says neither where it is another term that reduces to the metavariable, an alias applied to it.
#[derive(Debug, Clone)]
pub struct ShapedLiteral {
    pub choice: ParkedChoice,
    pub metavar: Metavar,
}

/// An omitted `@` slot of type `type_` whose sort nothing had decided where the slot was made, so that whether it is a bound to prove or a value to infer was not known there: `h` of `(@P: Sort, @h: P, _: (P) -> Nat)`, ahead of the argument that says what `P` is. Kept for the item's drain ([`Solutions::take_unsorted`]), beside the call it was left out of.
///
/// In a list and not parked: a parked problem is counted among what a term waits for, and nearly every such slot is a value unification fills.
#[derive(Debug, Clone)]
pub struct UnsortedSlot {
    pub slot: MetavarId,
    pub type_: Term,
    pub origin: Lowered,
}

impl ParkedProblem {
    /// This problem as a check with a choice of its own, where it is one ([`Waiting::of`]).
    fn as_choice(&self) -> Option<ParkedChoice> {
        match &self.work {
            ParkedWork::Checking {
                term,
                expected,
                placeholder,
            } if Waiting::of(term).is_some() => Some(ParkedChoice {
                written: term.clone(),
                expected: expected.clone(),
                placeholder: *placeholder,
                frames: self.frames.clone(),
            }),
            _ => None,
        }
    }
}

/// A prefix of the journal of solutions, as a later moment can ask whether it still stands ([`Solutions::holds`]): how many solutions it holds, and the serial of the last. A rollback past it removes that entry, and a restamp at or before it gives that entry another serial, so the prefix stands while the entry at its end holds its serial.
#[derive(Debug, Clone, Copy)]
pub struct SolutionPrefix {
    len: usize,
    last: u64,
}

/// The flat, frame-independent unification stores. `Context` holds exactly one of these; see the module documentation for the frame-independence contract.
#[derive(Debug)]
pub struct Solutions {
    /// Metavariable records indexed by `Metavar::id` — monotonic facts about the program being elaborated, not lexically-scoped bindings.
    entries: Vec<Option<MetaEntry>>,
    /// The next metavariable id this store may mint (implicit-argument insertion). Seeded by `elaborate_declarations_suffix` with the lowering's count, so core-minted ids sit strictly above `into_core`'s.
    next_metavar: Entropy<MetavarId>,
    /// Parked conversion constraints — frame-independent, like the entries.
    parked: Parked,
    /// Journal of every change to what waits while a scope is open, for a rollback to undo in reverse ([`Moved`]). With none open nothing can roll back, and it holds nothing: a problem taken to be retried is kept no longer than something may put it back.
    moved_log: Vec<Moved>,
    /// How many scopes a rollback may unwind are open ([`Solutions::mark_parked`]).
    open: usize,
    /// Ids solved since the last `wake_parked` sweep: the wake signal.
    newly_solved: Vec<MetavarId>,
    /// Journal of every committed solution id, in commit order — never consumed, only marked and rolled back. The watermark/rollback pair lets re-validation unwind solutions that landed while validating a candidate it then rejected.
    ///
    /// **Each entry beside a serial no other commitment takes**, so a prefix of the journal is named by its length and the serial at its end ([`SolutionPrefix`]): what an answer read of the solutions, asked later whether it still stands.
    solved_log: Vec<(MetavarId, u64)>,
    /// How many serials the journal has handed out: the one before the next.
    serials: u64,
    /// The serial the oracle in progress began at, where one is: what waits at it or past it is the oracle's own, and nothing before it is woken or completed there ([`Solutions::enter_oracle`]).
    floor: Option<u64>,
    /// How many terms the question under way was asked inside ([`Solutions::depth_inside`]): none where no oracle is in progress.
    asked_inside: usize,
    /// The question a completing term is asking of a conversion it awaits, with spines held ([`Solutions::set_holding`]): conversion then takes what two calls of one head would solve, which it otherwise leaves to that term.
    holding: Option<HeldSpines>,
    /// The metavariable a `!` is reading its region's monad as, while it does ([`Solutions::set_imitating`]): conversion then imitates an application of an unsolved metavariable where it meets one.
    imitating: Option<MetavarId>,
    /// Every term that has awaited, by [`AwaitId`].
    awaiting: Vec<Awaiting>,
    /// The awaiting term being read, or `None` outside one: what a metavariable born now is awaited by.
    reading: Option<AwaitId>,
    /// Journal of every change to a metavariable's place in its class, with the place it had: never consumed, only marked ([`Solutions::held_len`]) and rolled back ([`Solutions::unwind_to`]), as `solved_log` is.
    held_log: Vec<(MetavarId, Held)>,
    /// The literals that gave a metavariable its shape since the last drain. A product is sized where it is held to its metavariable, and the drain reads it again once every field is settled.
    shaped: Vec<ShapedLiteral>,
    /// The omitted slots whose sort was open where they were made, since the last drain.
    unsorted: Vec<UnsortedSlot>,
    /// How many metavariables have been born.
    births: u64,
    /// The first born of those solved since the innermost [`BirthMark`] in force was taken: one figure, so a term asks what it settled of what stood before it without reading what it solved.
    informed: Option<u64>,
    /// The member local each recursive slot stands for.
    ///
    /// A slot is the placeholder a recursion's member is known by while its body is being checked, and `elaborate_module_rec` defines the member's *local* to it — so reduction turns a recursive reference into the slot, and a committed solution can carry one. A group closes over its members' **locals** (`RecItem::try_new`), so a slot reaching that point is not something the closing can bind: zonk expands it to the member's body instead, the body mentions that solution again, and the walk never ends. Knowing the local lets both substitution walks spell the member as the bindable thing it is.
    rec_slot_names: BTreeMap<MetavarId, Free>,
    /// The recursive slots whose group descends, which reduction reads through from where the group is settled (`Settling`). Every other slot stands for nothing, filled or not, so no reduction unfolds a member not shown to end.
    unfolded: BTreeSet<MetavarId>,
    /// Why a solve could not commit: the unsolved metavariables `Convert::solve`'s embedded-metavariable guard found riding inside a candidate, with what each one fills and where it was written. The last attempt wins, so a metavariable that never solves leaves the reason it never did.
    ///
    /// This edge is what lets the item drain report the *cause* of an undecided conversion rather than the goal that merely waited on it. An undischarged bound riding inside a helper's unfolded body blocks every metavariable downstream of it, and without the edge the report names the last of them — an implicit the author never wrote, at a line that is not where the fault is — while the bound nothing discharged goes unmentioned entirely.
    solve_blockers: BTreeMap<MetavarId, Vec<(MetavarId, MetavarOrigin, Option<Extent>)>>,
}

impl Solutions {
    /// Whether a standing term awaits an unsolved metavariable `term` mentions.
    pub fn awaits_any(&self, term: &Term) -> bool {
        term.has_metavar()
            && term
                .metavars()
                .into_iter()
                .any(|id| self.solution(id).is_none() && self.awaited(id).is_some())
    }

    /// Whether a match checked at `term` has something to wait for: a metavariable `term` mentions, unsolved, that a standing term awaits and what that term has yet to read may give. A recursive group's slot is none, since the group's end alone fills it, and nor is one left to a match's arms already ([`Solutions::leave_to_arms`]).
    pub fn may_be_given(&self, term: &Term) -> bool {
        term.has_metavar()
            && term.metavars().into_iter().any(|id| {
                self.entry(id).is_some_and(|entry| {
                    entry.solution.is_none()
                        && entry.kind != MetaKind::RecSlot
                        && !entry.left_to_arms
                }) && self.awaited(id).is_some()
            })
    }

    /// Leave `ids` to the arms of a match about to be read with them open in its goal: the term that awaits them has read everything that could give them, so neither that match nor one in its arms waits for them again.
    pub fn leave_to_arms(&mut self, ids: impl IntoIterator<Item = MetavarId>) {
        for id in ids {
            if let Some(Some(entry)) = self.entries.get_mut(id.0)
                && !mem::replace(&mut entry.left_to_arms, true)
            {
                self.note_moved(|| Moved::LeftToArms(id));
            }
        }
    }

    pub fn new() -> Self {
        Self {
            entries: Vec::new(),
            next_metavar: Entropy::<MetavarId>::new(),
            parked: Parked::default(),
            moved_log: Vec::new(),
            open: 0,
            newly_solved: Vec::new(),
            solved_log: Vec::new(),
            serials: 0,
            floor: None,
            asked_inside: 0,
            holding: None,
            imitating: None,
            awaiting: Vec::new(),
            reading: None,
            held_log: Vec::new(),
            shaped: Vec::new(),
            unsorted: Vec::new(),
            births: 0,
            informed: None,
            rec_slot_names: BTreeMap::new(),
            unfolded: BTreeSet::new(),
            solve_blockers: BTreeMap::new(),
        }
    }

    /// Record what blocked `id`'s solve, replacing any earlier record: only the last attempt's reason is worth reporting, since an earlier one may since have been solved away.
    pub fn note_solve_blockers(
        &mut self,
        id: MetavarId,
        blockers: Vec<(MetavarId, MetavarOrigin, Option<Extent>)>,
    ) {
        self.solve_blockers.insert(id, blockers);
    }

    /// What blocked `id`'s solve when it was last tried; nothing where it was never blocked.
    pub fn solve_blockers(&self, id: MetavarId) -> &[(MetavarId, MetavarOrigin, Option<Extent>)] {
        self.solve_blockers.get(&id).map_or(&[], Vec::as_slice)
    }

    /// Record that the recursive slot `id` stands for the member `name`.
    pub fn name_rec_slot(&mut self, id: MetavarId, name: Free) {
        self.rec_slot_names.insert(id, name);
    }

    /// Record that the recursive slot `id`'s group descends, so reduction reads through the slot from here on.
    ///
    /// Only before the slot is filled: a reduct taken while it stood for nothing was then taken of an unsolved metavariable, and the fill moves it as any solution does. Unfolded once filled, a reduct taken of it filled and standing for nothing would stand, nothing having been solved since.
    pub fn unfold_rec_slot(&mut self, id: MetavarId) {
        assert!(
            self.solution(id).is_none(),
            "a recursive slot is unfolded before it is filled"
        );
        self.unfolded.insert(id);
    }

    /// Whether `id` is a recursive slot whose member is not shown to end, which reduction reads as standing for nothing.
    pub fn is_withheld_rec_slot(&self, id: MetavarId) -> bool {
        self.is_rec_slot(id) && !self.unfolded.contains(&id)
    }

    /// Each *filled* recursive slot standing for one of `members`, with the member it stands for ([`Solutions::rec_slot_name`]).
    pub fn filled_rec_slots_of(&self, members: &[&Free]) -> Vec<(MetavarId, Free)> {
        self.rec_slot_names
            .iter()
            .filter(|(id, name)| members.contains(name) && self.solution(**id).is_some())
            .map(|(id, name)| (*id, *name))
            .collect()
    }

    /// The member name a *filled* recursive slot stands for, which is what substitution must put in its place.
    ///
    /// Only once filled. While a slot is unsolved it is deliberately a blocking dependency, on which a reading of a later member parks, and spelling it as a name would let a conversion commit where it must still wait. Nothing is lost by waiting: the cycle needs substitution to expand a slot into a body, so refusing to do that at all is enough however early the slot leaked.
    pub fn rec_slot_name(&self, id: MetavarId) -> Option<&Free> {
        match self.solution(id).is_some() {
            true => self.rec_slot_names.get(&id),
            false => None,
        }
    }

    /// Begin reading a term that awaits, inside the one being read. Answers the term and the one to return to, for [`Solutions::leave_awaiting`].
    pub fn enter_awaiting(&mut self) -> (AwaitId, Option<AwaitId>) {
        let enclosing = self.reading;
        let depth = self.depth_inside(enclosing);
        let term = AwaitId(self.awaiting.len());
        self.awaiting.push(Awaiting {
            depth,
            standing: true,
        });
        self.reading = Some(term);

        (term, enclosing)
    }

    /// How many terms a term read inside `enclosing` is read inside: where none is, as many as the question under way was asked inside.
    fn depth_inside(&self, enclosing: Option<AwaitId>) -> usize {
        match enclosing {
            Some(term) => self.awaiting[term.0].depth + 1,
            None => self.asked_inside,
        }
    }

    /// End a term that awaits, returning to the one it was read inside. What it still awaited is awaited by none from here on.
    pub fn leave_awaiting(&mut self, term: AwaitId, enclosing: Option<AwaitId>) {
        self.awaiting[term.0].standing = false;
        self.reading = enclosing;
    }

    /// Read what follows as awaited by `term`, answering what was being read: how a retried problem runs under the term that awaits it, and how the retry returns.
    pub fn read_under(&mut self, term: Option<AwaitId>) -> Option<AwaitId> {
        mem::replace(&mut self.reading, term)
    }

    /// The head of the class `id` is held in, with the term recorded as awaiting the class and how many metavariables it holds. `None` for an id with no birth record.
    fn class(&self, id: MetavarId) -> Option<(MetavarId, Option<AwaitId>, usize)> {
        let mut id = id;
        loop {
            match self.entry(id)?.held {
                Held::Head { awaited, members } => return Some((id, awaited, members)),
                Held::Under(above) => id = above,
            }
        }
    }

    /// The standing term that awaits `id`, if one does: the one that awaits the class `id` is held in.
    pub fn awaited(&self, id: MetavarId) -> Option<AwaitId> {
        let (_, awaited, _) = self.class(id)?;

        awaited.filter(|term| self.awaiting[term.0].standing)
    }

    /// The outermost standing term among those that await `ids`.
    pub fn outermost(&self, ids: impl IntoIterator<Item = MetavarId>) -> Option<AwaitId> {
        ids.into_iter()
            .filter_map(|id| self.awaited(id))
            .min_by_key(|term| self.awaiting[term.0].depth)
    }

    /// Write `id`'s place in its class, journaling the place it had.
    fn hold(&mut self, id: MetavarId, held: Held) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            self.held_log.push((id, entry.held));
            entry.held = held;
        }
    }

    /// Hold `ids` together: the classes they are held in become one, awaited by the outermost standing term that awaited any of them. The largest keeps its head, of two alike the one with the lower id, so a head is as many steps away as its class's size has binary digits, at most.
    fn link(&mut self, ids: impl IntoIterator<Item = MetavarId>) {
        let classes = ids
            .into_iter()
            .filter_map(|id| self.class(id))
            .map(|(head, _, members)| (head, members))
            .collect::<BTreeMap<_, _>>();
        let Some((&kept, _)) = classes
            .iter()
            .max_by_key(|&(head, members)| (*members, Reverse(*head)))
            .filter(|_| classes.len() > 1)
        else {
            return;
        };
        let awaited = self.outermost(classes.keys().copied());
        let members = classes.values().sum::<usize>();
        for head in classes.into_keys() {
            let held = match head == kept {
                true => Held::Head { awaited, members },
                false => Held::Under(kept),
            };
            self.hold(head, held);
        }
    }

    /// Have the term being read await each class of `ids` that no standing term awaits: the holes a call's head leaves open are the call's, as the implicits it inserts are.
    pub fn adopt(&mut self, ids: impl IntoIterator<Item = MetavarId>) {
        let Some(reading) = self.reading else {
            return;
        };
        for id in ids {
            if let Some((head, awaited, members)) = self.class(id)
                && !awaited.is_some_and(|term| self.awaiting[term.0].standing)
            {
                let awaited = Some(reading);
                self.hold(head, Held::Head { awaited, members });
            }
        }
    }

    /// The parked checks `term` awaits that have a choice of their own, in the order they were first set aside, which for two parts of one term is the order they are written in, and beside them what each conversion `term` awaits watches: the links by which two of those checks wait on one type. `None` asks for what no standing term awaits, which is the item's.
    pub fn choices_awaited_by(
        &self,
        term: Option<AwaitId>,
    ) -> (Vec<ParkedChoice>, Vec<BTreeSet<MetavarId>>) {
        let awaited = |parked: &&ParkedProblem| {
            let unsolved = parked
                .watching
                .iter()
                .copied()
                .filter(|id| self.solution(*id).is_none());
            self.outermost(unsolved) == term
        };
        let mut choices = self
            .parked
            .since(self.own_from())
            .map(|(_, parked)| parked)
            .filter(awaited)
            .filter_map(ParkedProblem::as_choice)
            .collect::<Vec<_>>();
        // A check a solution woke and that waits on takes a new place in the store and keeps its placeholder, minted as it was first set aside: what a part between two of them gave decides nothing between the two.
        choices.sort_by_key(|choice| choice.placeholder);
        let links = self
            .parked
            .since(self.own_from())
            .map(|(_, parked)| parked)
            .filter(awaited)
            .filter(|parked| matches!(parked.work, ParkedWork::Conversion { .. }))
            .map(|parked| parked.watching.clone())
            .collect();

        (choices, links)
    }

    /// The conversions `term` awaits, in the order they were parked: what a completing term may hold to spines that agree. `None` asks for what no standing term awaits, which is the item's.
    pub fn conversions_awaited_by(&self, term: Option<AwaitId>) -> Vec<ParkedConversion> {
        self.parked
            .since(self.own_from())
            .filter(|(_, parked)| {
                let unsolved = parked
                    .watching
                    .iter()
                    .copied()
                    .filter(|id| self.solution(*id).is_none());
                self.outermost(unsolved) == term
            })
            .filter_map(|(at, parked)| match &parked.work {
                ParkedWork::Conversion {
                    problem,
                    types,
                    site,
                } => Some(ParkedConversion {
                    at,
                    problem: problem.clone(),
                    types: Rc::clone(types),
                    site: site.clone(),
                    origin: parked.origin.clone(),
                    frames: parked.frames.clone(),
                    disagreed: parked.disagreed,
                }),
                _ => None,
            })
            .collect()
    }

    /// Note that the conversion standing at `at` learned nothing of what two calls agree on ([`ParkedProblem::disagreed`]).
    pub fn note_disagreed(&mut self, at: u64) {
        if let Some(parked) = self.parked.problems.get_mut(&at)
            && !mem::replace(&mut parked.disagreed, true)
        {
            self.note_moved(|| Moved::Disagreed(at));
        }
    }

    /// Drop the conversions that stand at `at`, each one a completing term has decided by holding its spines. The serials are those [`Solutions::conversions_awaited_by`] answered.
    pub fn drop_conversions(&mut self, at: &BTreeSet<u64>) {
        for serial in at {
            if self
                .parked
                .get(*serial)
                .is_some_and(|parked| matches!(parked.work, ParkedWork::Conversion { .. }))
            {
                self.take(*serial);
            }
        }
    }

    /// The checks that wait, in the order they were parked, each its term, the frames it holds and what it watches: what of the program is still to be read.
    pub fn waiting_checks(&self) -> Vec<(Lowered, HeldFrames, BTreeSet<MetavarId>)> {
        self.parked
            .problems()
            .filter_map(|parked| match &parked.work {
                ParkedWork::Checking { term, .. } => {
                    Some((term.clone(), parked.frames.clone(), parked.watching.clone()))
                }
                _ => None,
            })
            .collect()
    }

    /// The `use` slots nothing has solved whose goals `term` awaits, in the order the goals were parked. `None` asks for what no standing term awaits, which is the item's.
    pub fn witnesses_awaited_by(&self, term: Option<AwaitId>) -> Vec<MetavarId> {
        self.witnesses_where(term, |_| true)
    }

    /// Those of [`Self::witnesses_awaited_by`] whose goals are asked ahead of every choice the term takes ([`ParkedWork::Witness`]).
    pub fn witnesses_ahead(&self, term: Option<AwaitId>) -> Vec<MetavarId> {
        self.witnesses_where(term, |ahead| ahead)
    }

    fn witnesses_where(
        &self,
        term: Option<AwaitId>,
        taken: impl Fn(bool) -> bool,
    ) -> Vec<MetavarId> {
        self.parked
            .since(self.own_from())
            .filter_map(|(_, parked)| match &parked.work {
                ParkedWork::Witness { slot, ahead, .. }
                    if taken(*ahead) && self.solution(*slot).is_none() =>
                {
                    let unsolved = parked
                        .watching
                        .iter()
                        .copied()
                        .filter(|id| self.solution(*id).is_none());
                    (self.outermost(unsolved) == term).then_some(*slot)
                }
                _ => None,
            })
            .collect()
    }

    /// The witness goals that wait on `id`, each with the slot it answers and what that slot is, in the order they were parked: what a hole for a function over types is asked to be ([`FunctionAsked`](crate::FunctionAsked)).
    pub fn witness_goals_on(&self, id: MetavarId) -> Vec<(MetavarId, Term, WitnessOrigin)> {
        self.parked
            .problems()
            .filter_map(|parked| match &parked.work {
                ParkedWork::Witness {
                    slot,
                    goal,
                    provenance,
                    ..
                } if self.solution(*slot).is_none()
                    && self
                        .unsolved_among(parked.watching.iter().copied())
                        .contains(&id) =>
                {
                    Some((*slot, goal.clone(), provenance.clone()))
                }
                _ => None,
            })
            .collect()
    }

    /// The two sides of each conversion that waits on `id` and may give it a type, in the order they were parked: what a hole for a function over types is given where it is applied ([`FunctionAsked`](crate::FunctionAsked)).
    ///
    /// **A pair open at both heads gives neither side a type, and is left out unreduced.** Each value lifted beside the one that gives their monad leaves such a pair on that monad's hole, `?M(Nat)` against `?N(Nat)`, and each asks what the hole is given: handed over, every pair would be reduced for every lift.
    ///
    /// Each comes with the frames it waits on, since an arm may have solved what a side names.
    pub fn conversions_on(&self, id: MetavarId) -> Vec<(Term, Term, HeldFrames)> {
        self.parked
            .problems()
            .filter_map(|parked| match &parked.work {
                ParkedWork::Conversion { problem, .. }
                    if !(self.open_at_its_head(&problem.this)
                        && self.open_at_its_head(&problem.that))
                        && self
                            .unsolved_among(parked.watching.iter().copied())
                            .contains(&id) =>
                {
                    Some((
                        problem.this.clone(),
                        problem.that.clone(),
                        parked.frames.clone(),
                    ))
                }
                _ => None,
            })
            .collect()
    }

    /// Whether `term` is a metavariable nothing has solved, or an application of one, read through each solved to another: no reduction brings a type former or a variable to its head.
    fn open_at_its_head(&self, term: &Term) -> bool {
        let mut head = term;
        loop {
            head = match &**head {
                Subterm::Apply(apply) => &apply.head,
                Subterm::Metavar(metavar) => match self.solution(metavar.id) {
                    Some(solution) => solution,
                    None => return true,
                },
                _ => return false,
            };
        }
    }

    /// Take the goal parked for the `use` slot `slot`, where it still waits: what a completing term answers itself.
    pub fn take_witness(&mut self, slot: MetavarId) -> Option<ParkedProblem> {
        let (serial, _) = self.parked.serials().find(|(_, parked)| {
            matches!(&parked.work, ParkedWork::Witness { slot: held, .. } if *held == slot)
        })?;

        self.take(serial)
    }

    /// The literals that wait for a type one of `ids` stands in, a numeral, a character or a tuple, in the order they were parked: what an answer that solves `ids` may not deny (`PartsGiven`).
    pub fn literals_on(&self, ids: &BTreeSet<MetavarId>) -> Vec<ParkedChoice> {
        self.parked
            .problems()
            .filter(|parked| {
                let ParkedWork::Checking { term, .. } = &parked.work else {
                    return false;
                };

                matches!(
                    Waiting::of(term),
                    Some(Waiting::Numeral(_) | Waiting::Shape(_))
                ) && !self
                    .unsolved_among(parked.watching.iter().copied())
                    .is_disjoint(ids)
            })
            .filter_map(ParkedProblem::as_choice)
            .collect()
    }

    /// The check with a choice of its own parked on the bare metavariable `id`, where one is, with that metavariable as the check's type holds it: the field a part of a shape holds while the shape is being given.
    pub fn choice_waiting_on(&self, id: MetavarId) -> Option<(Metavar, ParkedChoice)> {
        self.parked
            .problems()
            .filter_map(ParkedProblem::as_choice)
            .find_map(|parked| {
                let metavar = match &*parked.expected.type_ {
                    Subterm::Metavar(metavar) if metavar.id == id => metavar.clone(),
                    _ => return None,
                };

                Some((metavar, parked))
            })
    }

    /// Record a literal that shaped the metavariable it waited on: what the item's drain holds to the sort that metavariable was declared at ([`Solutions::take_shaped`]).
    pub fn note_shaped(&mut self, shaped: ShapedLiteral) {
        self.shaped.push(shaped);
    }

    /// Take the literals that shaped a metavariable since the last drain.
    pub fn take_shaped(&mut self) -> Vec<ShapedLiteral> {
        mem::take(&mut self.shaped)
    }

    /// Record an omitted slot whose sort is open: what the item's drain asks again ([`Solutions::take_unsorted`]).
    pub fn note_unsorted(&mut self, unsorted: UnsortedSlot) {
        self.unsorted.push(unsorted);
    }

    /// Take the omitted slots whose sort was open where they were made, since the last drain.
    pub fn take_unsorted(&mut self) -> Vec<UnsortedSlot> {
        mem::take(&mut self.unsorted)
    }

    /// Mint the next metavariable id.
    pub fn mint(&mut self) -> MetavarId {
        self.next_metavar.fresh()
    }

    /// [`Solutions::birth`] for a recursive-elaboration slot, which only `fill_rec_slot` may solve.
    pub fn birth_rec_slot(
        &mut self,
        id: MetavarId,
        telescope: BirthTelescope,
        frames: HeldFrames,
        result: Term,
    ) {
        self.birth(
            id,
            telescope,
            Scoped::Held,
            frames,
            result,
            MetaKind::RecSlot,
        );
    }

    /// Materialize a metavariable's birth record, of the kind `kind`. The store grows to cover `id`; births happen exactly once per id (each `_` is distinct and occurs once). The façade stamps the write.
    pub fn birth(
        &mut self,
        id: MetavarId,
        telescope: BirthTelescope,
        scoped: Scoped,
        frames: HeldFrames,
        result: Term,
        kind: MetaKind,
    ) {
        if id.0 >= self.entries.len() {
            self.entries.resize_with(id.0 + 1, || None);
        }
        // An id with a birth record is never minted again: minting it would birth a second metavariable over this one's record. Elaboration keeps this without help, since every id it births is one it minted, the ones for what lowering left open among them — but a birth at an id the counter has not reached yet, which is how a fixture states its metavariables, would leave the counter free to mint it, and re-validation minting one while checking a candidate would replace a test's solved hole with its own.
        self.next_metavar.seed(id.0 as u64 + 1);
        self.entries[id.0] = Some(MetaEntry {
            telescope,
            scoped,
            frames,
            result,
            solution: None,
            kind,
            proposition: false,
            reduct: None,
            refusal: None,
            dead_arm: None,
            ran_out: false,
            unreached: None,
            stands_in_for: None,
            written: None,
            left_to_arms: false,
            match_result: false,
            guessed: false,
            held: Held::Head {
                awaited: self.reading,
                members: 1,
            },
            born: self.births,
        });
        self.births += 1;
    }

    /// Where a run that begins now begins.
    pub fn mark_run(&self) -> RunMark {
        RunMark {
            births: self.births,
            waits: self.parked.serials,
        }
    }

    /// Whether a metavariable was born in the run `mark` began. Where none was, what the run's answer leaves open stood open before it.
    pub fn bore_since(&self, mark: RunMark) -> bool {
        self.births > mark.births
    }

    /// Whether a problem that began to wait in the run `mark` began waits still.
    pub fn waits_since(&self, mark: RunMark) -> bool {
        self.parked.since(mark.waits).next().is_some()
    }

    /// Begin a term: what [`Solutions::informs_outside`] is asked of until [`Solutions::end_births`] ends it. The marks nest as the terms do.
    pub fn mark_births(&mut self, sorts: QualityMark) -> BirthMark {
        BirthMark {
            births: self.births,
            waits: self.parked.serials,
            sorts,
            outer: self.informed.take(),
        }
    }

    /// Whether anything since `mark`, the innermost in force, solved a metavariable born before it, or leaves a problem that waits on one now, a problem answered since having said only what it solved, and a discharge filling its own hole alone: the term it began says something of what stands outside it.
    pub fn informs_outside(&self, mark: BirthMark) -> bool {
        self.informed.is_some_and(|born| born < mark.births)
            || self
                .parked
                .since(mark.waits)
                .filter(|(_, parked)| !matches!(parked.work, ParkedWork::Discharge { .. }))
                .flat_map(|(_, parked)| &parked.watching)
                .filter_map(|id| self.entry(*id))
                .any(|entry| entry.born < mark.births)
    }

    /// End the term `mark` began, what it informed being informed inside the term around it too.
    pub fn end_births(&mut self, mark: BirthMark) {
        self.informed = self.informed.into_iter().chain(mark.outer).min();
    }

    /// What has been informed since the innermost mark, for a rollback to put back ([`Solutions::restore_informed`]).
    pub fn informed(&self) -> Option<u64> {
        self.informed
    }

    /// Put back what stood informed where a rollback returns to.
    pub fn restore_informed(&mut self, informed: Option<u64>) {
        self.informed = informed;
    }

    /// Note that a metavariable born after `born` others was solved.
    fn inform(&mut self, born: u64) {
        self.informed = Some(self.informed.map_or(born, |first| first.min(born)));
    }

    /// Record where the term `id` was minted for is written, at its birth.
    pub fn note_written(&mut self, id: MetavarId, extent: Extent) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.written = Some(extent);
        }
    }

    /// Record that `id` was born to stand in a candidate offered at `into`, for a metavariable the candidate held.
    pub fn note_stand_in(&mut self, id: MetavarId, into: Metavar) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.stands_in_for = Some(Rc::new(into));
        }
    }

    /// Record that `id`'s `result` is a proposition. Separate from birth because only the implicit-insertion path knows, and it knows after the sort is asked, not at the mint.
    pub fn mark_proposition(&mut self, id: MetavarId) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.proposition = true;
        }
    }

    /// Record that `id`'s solution is a guess: the function that takes a type's last argument, where nothing said which it takes. It goes with the solution where that is undone.
    pub fn mark_guessed(&mut self, id: MetavarId) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.guessed = true;
        }
    }

    /// Whether `id` stands for a guess ([`Solutions::mark_guessed`]), read through each metavariable solved to another.
    pub fn is_guessed(&self, id: MetavarId) -> bool {
        let mut at = id;
        while let Some(entry) = self.entry(at) {
            if entry.guessed {
                return true;
            }
            match entry.solution.as_deref() {
                Some(Subterm::Metavar(next)) => at = next.id,
                _ => return false,
            }
        }

        false
    }

    /// Record that `id` is the result of a match nothing expects a type of. Said of it where that match makes it, since nothing else of it tells it from what an operator, a list or a lambda leaves open.
    pub fn mark_match_result(&mut self, id: MetavarId) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.match_result = true;
        }
    }

    /// Whether `id` is the result of a match nothing expects a type of.
    pub fn is_match_result(&self, id: MetavarId) -> bool {
        self.entry(id).is_some_and(|entry| entry.match_result)
    }

    /// Record what `id`'s `result` reduced to, for the report an unsolved one becomes.
    pub fn note_reduct(&mut self, id: MetavarId, reduct: Term) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.reduct = Some(reduct);
        }
    }

    /// Record why the procedure that proves a bound from the facts in scope proved nothing, for the report the hole becomes.
    pub fn note_refusal(&mut self, id: MetavarId, refusal: Refusal) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.refusal = Some(Rc::new(refusal));
        }
    }

    /// Record why the arm `id` was born in is never taken, for the report the hole becomes.
    pub fn note_dead_arm(&mut self, id: MetavarId, told: RuledOut, dead: DeadArm) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.dead_arm = Some((told, Rc::new(dead)));
            entry.ran_out = false;
        }
    }

    /// Record that whether the arm `id` was born in is ever taken was not found out for the budget, for the report the hole becomes.
    pub fn note_ran_out(&mut self, id: MetavarId) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.ran_out = true;
        }
    }

    /// Record what the leaf `id` closes says of itself, for the report the hole becomes.
    pub fn note_unreached(&mut self, id: MetavarId, unreached: Unreached) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0) {
            entry.unreached = Some(Rc::new(unreached));
        }
    }

    pub fn entry(&self, id: MetavarId) -> Option<&MetaEntry> {
        self.entries.get(id.0).and_then(Option::as_ref)
    }

    pub fn solution(&self, id: MetavarId) -> Option<&Term> {
        self.entry(id).and_then(|entry| entry.solution.as_ref())
    }

    pub fn is_rec_slot(&self, id: MetavarId) -> bool {
        self.entry(id)
            .is_some_and(|entry| entry.kind == MetaKind::RecSlot)
    }

    /// Whether something other than conversion fills `id`: a recursive group its slot, a parked problem its placeholder. Conversion waits on such a hole rather than solve it.
    pub fn owner_fills(&self, id: MetavarId) -> bool {
        self.entry(id)
            .is_some_and(|entry| matches!(entry.kind, MetaKind::RecSlot | MetaKind::Placeholder))
    }

    /// Commit a solution: sets the entry, records the wake signal, and journals for rollback. The façade stamps the write.
    ///
    /// An unborn id is the caller's broken contract, not a program error: every minting path births immediately, and the conversion solver's no-birth-record arm refuses before committing. A silent no-op here would surface as an unsolved metavariable far from the violation.
    pub fn solve(&mut self, id: MetavarId, term: Term) {
        let entry = self
            .entries
            .get_mut(id.0)
            .and_then(Option::as_mut)
            .expect("a solved metavariable has a birth record");
        // A solution holds what it mentions to what it solves: whatever could still inform one informs the other.
        let mentioned = match term.has_metavar() {
            true => term.metavars().into_iter().collect::<Vec<_>>(),
            false => Vec::new(),
        };
        entry.solution = Some(term);
        let born = entry.born;
        self.inform(born);
        self.link(mentioned.into_iter().chain([id]));
        self.newly_solved.push(id);
        self.serials += 1;
        self.solved_log.push((id, self.serials));
    }

    /// If `term` is a witness-resolution hole, its provenance and the concept goal it stands for (e.g. `Add(Nat)`). A conversion left stuck between two such holes is really an unresolved witness — reported as one rather than as a bare metavariable mismatch between two anonymous placeholders.
    pub fn witness_hole(&self, term: &Term) -> Option<(WitnessOrigin, Term)> {
        let Subterm::Metavar(metavar) = &**term else {
            return None;
        };
        let MetavarOrigin::Witness(origin) = &metavar.origin else {
            return None;
        };
        let goal = self.entry(metavar.id)?.result.clone();
        Some((origin.clone(), goal))
    }

    /// Resolve a solved metavariable *at its occurrence*: the stored solution is spelled with the birth telescope's names, and the occurrence's spine records what each of those binders corresponds to here — so resolution is the solution with birth names rewritten through the spine. An empty spine (a never-rebuilt `into_core` hole) resolves as the identity. `None` while unsolved.
    pub fn resolve(&self, metavar: &Metavar) -> Option<Term> {
        let entry = self.entry(metavar.id)?;
        let solution = entry.solution.as_ref()?;

        Some(Self::at_occurrence(entry, metavar, solution))
    }

    /// The type of a metavariable *at its occurrence*: the type it was born at, read through the occurrence's spine as [`Solutions::resolve`] reads its solution. `None` for an id with no birth record.
    pub fn type_at(&self, metavar: &Metavar) -> Option<Term> {
        let entry = self.entry(metavar.id)?;

        Some(Self::at_occurrence(entry, metavar, &entry.result))
    }

    /// `term`, spelled with the names of `entry`'s birth telescope, as it reads at the occurrence `metavar`.
    fn at_occurrence(entry: &MetaEntry, metavar: &Metavar, term: &Term) -> Term {
        // A term naming no binder reads nothing of the spine, which has an entry for every binder the metavariable was born under, and an identity spine reads every binder as itself: resolving either is free whatever the scope.
        if metavar.spine.is_empty()
            || metavar.spine.is_identity()
            || !term.has_local_free() && term.reach() == 0
        {
            return term.clone();
        }

        let binders = entry
            .telescope
            .iter()
            .map(|(name, _)| name)
            .collect::<Vec<_>>();

        let spine = metavar.spine.iter().collect::<Vec<_>>();

        term.capture(&binders).instantiate(&spine)
    }

    /// How many solutions have been committed so far — the term half of `Context::solution_mark`'s watermark.
    pub fn solved_len(&self) -> usize {
        self.solved_log.len()
    }

    /// How many times a metavariable's place in its class has been written so far: the watermark [`Solutions::unwind_to`] restores the classes to. A count of solutions would not serve, a parked problem linking with none committed.
    pub fn held_len(&self) -> usize {
        self.held_log.len()
    }

    /// The solutions committed since `solved_len` that still stand, each with its id.
    pub fn solved_since(&self, solved_len: usize) -> Vec<(MetavarId, Term)> {
        self.solved_log[solved_len.min(self.solved_log.len())..]
            .iter()
            .filter_map(|(id, _)| self.solution(*id).map(|solution| (*id, solution.clone())))
            .collect()
    }

    /// Replace a standing solution with `term`, a term it already denotes, logging no solve: nothing parked on it wakes, and a rollback past its first commitment unwinds it as before. Its entry in the journal, and every one after it, takes a serial of its own again: a prefix that held the solution as it was spelled is not one that stands.
    pub fn restamp(&mut self, id: MetavarId, term: Term) {
        if let Some(Some(entry)) = self.entries.get_mut(id.0)
            && entry.solution.is_some()
        {
            entry.solution = Some(term);
            if let Some(at) = self
                .solved_log
                .iter()
                .rposition(|(logged, _)| *logged == id)
            {
                for (_, serial) in &mut self.solved_log[at..] {
                    self.serials += 1;
                    *serial = self.serials;
                }
            }
        }
    }

    /// The journal as it stands, for [`Solutions::holds`] to be asked about later.
    pub fn prefix(&self) -> SolutionPrefix {
        SolutionPrefix {
            len: self.solved_log.len(),
            last: self.solved_log.last().map_or(0, |(_, serial)| *serial),
        }
    }

    /// Whether every solution `prefix` held is still committed as it was, and where `exact`, whether none has been committed since.
    pub fn holds(&self, prefix: SolutionPrefix, exact: bool) -> bool {
        let end = match prefix.len.checked_sub(1) {
            None => true,
            Some(at) => self
                .solved_log
                .get(at)
                .is_some_and(|(_, serial)| *serial == prefix.last),
        };

        end && (!exact || self.solved_log.len() == prefix.len)
    }

    /// Open a scope [`Solutions::unwind_to`] may unwind, for [`Solutions::end_parked`] to close: from here on what a change to what waits undoes is journaled.
    pub fn mark_parked(&mut self) -> ParkedMark {
        let mark = ParkedMark {
            moved_len: self.moved_log.len(),
            open: self.open,
            shaped_len: self.shaped.len(),
            unsorted_len: self.unsorted.len(),
        };
        self.open += 1;

        mark
    }

    /// Close the scope `mark` opened, and any inner one a refusal left open: restored rather than decremented, as a universe scope is.
    pub fn end_parked(&mut self, mark: ParkedMark) {
        self.open = mark.open;
        if self.open == 0 {
            self.moved_log.clear();
        }
    }

    /// Close every scope a refusal left open, where nothing can roll back any more.
    pub fn abandon_parked(&mut self) {
        self.open = 0;
        self.moved_log.clear();
    }

    /// Journal a change to what waits, where a scope may undo it.
    fn note_moved(&mut self, moved: impl FnOnce() -> Moved) {
        if self.open > 0 {
            self.moved_log.push(moved());
        }
    }

    /// Take the problem that stands at `serial`.
    fn take(&mut self, serial: u64) -> Option<ParkedProblem> {
        let parked = self.parked.take(serial)?;
        self.note_moved(|| Moved::Taken(serial, Box::new(parked.clone())));

        Some(parked)
    }

    /// Put what waits back as it stood at `mark`: what was parked since gone, and what was taken since standing where it stood, with the signals that would wake it.
    fn unwind_parked(&mut self, mark: ParkedMark) {
        let moved = self.moved_log.len().saturating_sub(mark.moved_len);
        if moved > 0 {
            sample!("ctx::unwound_parked", moved);
        }
        while self.moved_log.len() > mark.moved_len {
            let moved = self
                .moved_log
                .pop()
                .expect("a journal longer than the mark holds an entry past it");
            match moved {
                Moved::Parked(serial) => {
                    self.parked.take(serial);
                }
                Moved::Taken(serial, parked) => self.parked.stand(serial, *parked),
                Moved::Disagreed(serial) => {
                    if let Some(parked) = self.parked.problems.get_mut(&serial) {
                        parked.disagreed = false;
                    }
                }
                Moved::Swept(solved) => self.newly_solved.splice(0..0, solved).for_each(drop),
                Moved::LeftToArms(id) => {
                    if let Some(Some(entry)) = self.entries.get_mut(id.0) {
                        entry.left_to_arms = false;
                    }
                }
            }
        }
        self.shaped.truncate(mark.shaped_len);
        self.unsorted.truncate(mark.unsorted_len);
    }

    /// Unwind every solution committed since the watermark and every link made since, with every change to what waits, removing the unwound ids from the wake signals. The façade clears the caches.
    pub fn unwind_to(&mut self, solved_len: usize, held_len: usize, parked: ParkedMark) {
        self.unwind_parked(parked);

        let unwound = self
            .solved_log
            .split_off(solved_len.min(self.solved_log.len()));

        for (id, _) in &unwound {
            if let Some(Some(entry)) = self.entries.get_mut(id.0) {
                entry.solution = None;
                entry.guessed = false;
            }
        }

        let mut signals = mem::take(&mut self.newly_solved);
        signals.retain(|id| self.solution(*id).is_some());
        self.newly_solved = signals;

        let relinked = self.held_log.split_off(held_len.min(self.held_log.len()));
        for (id, before) in relinked.into_iter().rev() {
            if let Some(Some(entry)) = self.entries.get_mut(id.0) {
                entry.held = before;
            }
        }
    }

    /// Park work with the frames it holds, recomputing the watch set from the work's currently unsolved metavariables, and keeping the judgment it `waited` in and the `flow` its retry ends.
    ///
    /// **A refused bound watches its scope as well.** The search that refused it read the scope its hole was born in, so a metavariable solved there may let the next search prove it. Those are watched and not held together: a discharge fills its own hole alone, so no solution comes through it, and held together they would be awaited by whatever awaits any of them.
    pub fn park(
        &mut self,
        work: ParkedWork,
        origin: Lowered,
        frames: HeldFrames,
        waited: Option<u64>,
        flow: Option<u64>,
    ) {
        let mut watching = match &work {
            // Its type as well as its sides: a goal postponed because the type it is compared at is unsolved wakes when that type is.
            ParkedWork::Conversion { problem: goal, .. } => self.unsolved_in(goal.terms()),
            ParkedWork::Checking { expected, .. } => self.unsolved_in([&expected.type_]),
            // Its slot as well as its goal: unification may solve the slot, which ends the goal, and the slot is what a term awaits where the goal holds no metavariable.
            ParkedWork::Witness { slot, goal, .. } => {
                let mut watching = self.unsolved_in([goal]);
                if self.solution(*slot).is_none() {
                    watching.insert(*slot);
                }
                watching
            }
            ParkedWork::Discharge { bound, .. } => self.unsolved_in([bound]),
        };

        // A parked problem holds together what it watches: a solution for one may come by another.
        self.link(watching.iter().copied());

        if let ParkedWork::Discharge { slot, .. } = &work
            && let Some(entry) = self.entry(*slot)
            && entry.refusal.is_some()
        {
            watching.extend(self.unsolved_in(entry.frames().terms()));
        }

        let serial = self.parked.park(ParkedProblem {
            work,
            origin,
            frames,
            watching,
            disagreed: false,
            waited,
            flow,
        });
        self.note_moved(|| Moved::Parked(serial));
    }

    /// The unsolved metavariables `terms` wait on: the ones they mention, and the ones the solutions of the solved ones they mention come down to. A problem parked again keeps the spelling it was first parked under, and a metavariable of that spelling may since have been solved to another, re-expressed in a context that contains its solver's; read by mention alone, such a problem would watch nothing, and nothing would wake it or await it.
    pub fn unsolved_in<'a>(
        &self,
        terms: impl IntoIterator<Item = &'a Term>,
    ) -> BTreeSet<MetavarId> {
        self.unsolved_among(terms.into_iter().flat_map(|term| term.metavars()))
    }

    /// The unsolved metavariables `ids` come down to: each one unsolved, and those the solutions of the solved ones mention, followed to the end.
    pub fn unsolved_among(&self, ids: impl IntoIterator<Item = MetavarId>) -> BTreeSet<MetavarId> {
        let mut unsolved = BTreeSet::new();
        let mut seen = BTreeSet::new();
        let mut pending = ids.into_iter().collect::<Vec<_>>();
        while let Some(id) = pending.pop() {
            if !seen.insert(id) {
                continue;
            }
            match self.solution(id) {
                Some(solution) => pending.extend(solution.metavars()),
                None => {
                    unsolved.insert(id);
                }
            }
        }

        unsolved
    }

    /// Whether work parked inside judgment `judgment` waits in the store still ([`ParkedProblem::waited`]).
    pub fn waits_inside(&self, judgment: u64) -> bool {
        self.parked
            .problems()
            .any(|parked| parked.waited == Some(judgment))
    }

    /// The numerals parked on each bare metavariable, by the metavariable they wait on now: what a report made before their term completes shows that metavariable as ([`numeral_default`](crate::numeral_default)).
    pub fn waiting_numerals(&self) -> BTreeMap<MetavarId, Vec<LoweredNumLit>> {
        let mut waiting = BTreeMap::<MetavarId, Vec<LoweredNumLit>>::new();
        for parked in self.parked.problems() {
            if let ParkedWork::Checking { term, expected, .. } = &parked.work
                && let Node::Transient(Transient::NumLit(literal)) = &**term
                && matches!(&*expected.type_, Subterm::Metavar(_))
                && let [id] = parked.watching.iter().copied().collect::<Vec<_>>()[..]
            {
                waiting.entry(id).or_default().push(literal.clone());
            }
        }

        waiting
    }

    /// Take the parked goals woken by solutions landed since the last sweep. Consumes the wake signals; empty when nothing new has been solved.
    pub fn wake_parked(&mut self) -> Vec<ParkedProblem> {
        if self.newly_solved.is_empty() {
            return Vec::new();
        }
        let solved = mem::take(&mut self.newly_solved);
        let own = self.own_from();
        let woken = self.parked.watching(&solved.iter().copied().collect());
        self.note_moved(|| Moved::Swept(solved));

        woken
            .into_iter()
            .filter(|serial| *serial >= own)
            .filter_map(|serial| self.take(serial))
            .collect()
    }

    /// Take every parked goal — the drain's final sweep.
    pub fn take_parked(&mut self) -> Vec<ParkedProblem> {
        let standing = self.parked.serials().map(|(serial, _)| serial);

        standing
            .collect::<Vec<_>>()
            .into_iter()
            .filter_map(|serial| self.take(serial))
            .collect()
    }

    /// Take the checking problem parked behind `placeholder`, where it still waits: what a completing term runs itself, out of reach of the wakes its own check sets off.
    pub fn take_checking(&mut self, placeholder: MetavarId) -> Option<ParkedProblem> {
        let serial = self.parked.checking(placeholder)?;

        self.take(serial)
    }

    pub fn parked_len(&self) -> usize {
        self.parked.len()
    }

    /// Whether `id` is a hole still open that a proof may fill, reading whatever stands in its scope: a bound yet to be proved, a check yet to be made, which may ask for one, or a slot no sort of which is decided ([`UnsortedSlot`]).
    pub fn awaits_a_proof(&self, id: MetavarId) -> bool {
        self.entry(id).is_some_and(|entry| {
            entry.solution.is_none()
                && (entry.proposition
                    || entry.kind == MetaKind::Placeholder
                    || self.unsorted.iter().any(|unsorted| unsorted.slot == id))
        })
    }

    pub fn has_newly_solved(&self) -> bool {
        !self.newly_solved.is_empty()
    }

    /// Whether an oracle is in progress.
    pub fn in_oracle(&self) -> bool {
        self.floor.is_some()
    }

    /// The first serial that is the asker's own: the one the oracle in progress began at, and every one where none is.
    fn own_from(&self) -> u64 {
        self.floor.unwrap_or(0)
    }

    /// Whether anything of the asker's own waits.
    pub fn own_waits(&self) -> bool {
        self.parked.since(self.own_from()).next().is_some()
    }

    /// The unsolved metavariables that a term of the asker's own waits on to be held to its type, by a conversion or by the check of it whole. What a `use` slot or an omitted bound waits on is not among them: its slot is open, and says so.
    pub fn own_terms_wait_on(&self) -> BTreeSet<MetavarId> {
        self.parked
            .since(self.own_from())
            .filter(|(_, parked)| match parked.work {
                ParkedWork::Conversion { .. } | ParkedWork::Checking { .. } => true,
                ParkedWork::Witness { .. } | ParkedWork::Discharge { .. } => false,
            })
            .flat_map(|(_, parked)| parked.watching.iter().copied())
            .filter(|id| self.solution(*id).is_none())
            .collect()
    }

    /// Whether conversion may take what two spines would solve: a completing term is holding them, and no oracle has been entered since, whose question is no part of that term's.
    pub fn holds_spines(&self) -> bool {
        self.held_spines().is_some()
    }

    /// The question asked with spines held, where conversion answers one now ([`Solutions::holds_spines`]).
    pub fn held_spines(&self) -> Option<&HeldSpines> {
        self.holding.as_ref()
    }

    /// Begin or end a step's proposal in the question asked with spines held, answering what stood before: [`Context::proposing`](crate::Context::proposing)'s bracket.
    pub fn set_proposes(&mut self, proposes: bool) -> bool {
        self.holding
            .as_mut()
            .expect("a step is taken inside a question that holds spines")
            .set_proposes(proposes)
    }

    /// Remember, for the question asked with spines held, that `conversion` did not agree as what it was `met` as.
    pub fn note_disagreement(
        &mut self,
        met: Met,
        conversion: Keyed<Conversion>,
        converted: Converted,
    ) {
        self.holding
            .as_mut()
            .expect("a disagreement is met inside the question it is remembered for")
            .note_disagreement(met, conversion, converted);
    }

    /// Whether a completing term seeks whatever a conversion it awaits would solve, and so takes the answers that nothing the program writes states: an operation's operands compared in their places, an application of a metavariable imitated, two metavariables made one. Two calls that agree hold none of these inside them, since a part not read yet may state another.
    pub fn seeks_solution(&self) -> bool {
        self.held_spines().is_some_and(|held| match held.sought() {
            Sought::Solution | Sought::Guess => true,
            Sought::Agreement => false,
        })
    }

    /// Whether a function over types is guessed at where the goal that would state it is over a family nothing has given ([`Sought::Guess`]).
    pub fn guesses(&self) -> bool {
        self.held_spines()
            .is_some_and(|held| held.sought() == Sought::Guess)
    }

    /// Whether conversion may guess what an unsolved metavariable that is applied stands for, imitating a type former's node or matched to another application's head: a completing term seeks whatever the pair solves, or a `!` is reading its region's monad, which is all the region has to say.
    pub fn imitates(&self) -> bool {
        self.imitating.is_some() || self.seeks_solution()
    }

    /// Whether a `!` is reading its region's monad as `id`: what `id` is asked to be, a monad, with no goal of it minted yet.
    pub fn reads_monad(&self, id: MetavarId) -> bool {
        self.imitating == Some(id)
    }

    /// Begin or end reading a region's monad, answering what stood before: [`Context::imitating`](crate::Context::imitating)'s bracket.
    pub fn set_imitating(&mut self, imitating: Option<MetavarId>) -> Option<MetavarId> {
        mem::replace(&mut self.imitating, imitating)
    }

    /// Begin or end holding spines, answering what stood before: [`Context::holding_spines`](crate::Context::holding_spines)'s bracket.
    pub fn set_holding(&mut self, holding: Option<HeldSpines>) -> Option<HeldSpines> {
        mem::replace(&mut self.holding, holding)
    }

    /// Enter an oracle: from here on what waits is its own, no term being read where it is asked awaits what it bears, no spines are held, and what was solved before it wakes nothing in it. A term it reads is still read inside those its asker is, so a metavariable of theirs held together with one of its own stays theirs ([`Solutions::link`]). What stood is handed to [`Solutions::leave_oracle`].
    pub fn enter_oracle(&mut self) -> Outside {
        let depth = self.depth_inside(self.reading);

        Outside {
            floor: self.floor.replace(self.parked.serials),
            depth: mem::replace(&mut self.asked_inside, depth),
            reading: self.reading.take(),
            holding: self.holding.take(),
            newly_solved: mem::take(&mut self.newly_solved),
            solved_len: self.solved_len(),
        }
    }

    /// Leave an oracle for what stood `outside` it, answering whether something of its own still waited, which goes with it. What it solved and left standing wakes what waits outside, which it woke nothing of.
    pub fn leave_oracle(&mut self, outside: Outside) -> bool {
        let own = self
            .parked
            .since(self.own_from())
            .map(|(serial, _)| serial)
            .collect::<Vec<_>>();
        for serial in &own {
            self.take(*serial);
        }

        let Outside {
            floor,
            depth,
            reading,
            holding,
            newly_solved,
            solved_len,
        } = outside;
        self.floor = floor;
        self.asked_inside = depth;
        self.reading = reading;
        self.holding = holding;
        self.newly_solved = newly_solved;
        self.newly_solved
            .extend(self.solved_log[solved_len..].iter().map(|(id, _)| *id));

        !own.is_empty()
    }
}
