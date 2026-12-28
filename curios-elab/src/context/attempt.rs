//! What one attempt at a declaration solves.
//!
//! A declaration is elaborated in a state no other declaration wrote: its metavariables with their solutions, its universe levels with the solver that settles them, and what it noted of the goals it wrote, each counting from zero, the first of them minted for what its lowering left open, and its binder identities counting from what the declaration's own lowering minted (`curios_surface::Minted`). What a declaration elaborates to then follows nothing of the declarations elaborated before it — neither how many there were nor what they left solved — and every other declaration is read as it was published, which holds none of these. The context elaborates in one [`Attempt`] at a time. An [`Attempted`] is one set aside, with the binder identities it minted beside it: the one a declaration wrote goals in is kept past the declaration, since the goals are known in it alone.

use {
    super::{HeldFrames, Solutions},
    crate::UniverseSolver,
    curios_analysis::Graded,
    curios_common::Entropy,
    curios_core::{Extent, Free, Global, MetavarId, Term},
    std::{
        collections::{BTreeMap, BTreeSet},
        rc::Rc,
    },
};

/// A conversion the item drain surrendered to the written goals holding it up: the goals, and the two sides as a report displays them.
#[derive(Debug, Clone)]
pub struct GoalObligation {
    pub goals: BTreeSet<MetavarId>,
    pub this: Term,
    pub that: Term,
}

/// The metavariables one attempt at a declaration mints with their solutions, its universe levels with the solver that settles them, and what it noted of the goals it wrote: each a store of its own, open to the context, since a write to one stamps or clears a cache and the context is where they are named together.
#[derive(Debug)]
pub struct Attempt {
    pub solutions: Solutions,
    pub universe_solver: UniverseSolver,
    pub goals: Goals,
    /// The declaration each local the attempt named a member of a group by stands for ([`Context::within_group`](crate::Context::within_group)), a witness's among them: which locals state no fact ([`Context::locals_past_its_group`](crate::Context::locals_past_its_group)), and what a report writes each one a program names as ([`Context::members_named`](crate::Context::members_named)). Held as long as the locals are, past the group, since a report is built past it.
    pub members: Rc<[(Free, Global)]>,
    /// Each member of a recursion the attempt found not shown to end ([`Context::withhold_group`](crate::Context::withhold_group)), a lone witness's among them: what a refusal that stops at one names it and its circuit by. Held as `members` is, past the group, since a report is built past it.
    pub loops: Vec<Loop>,
    pub second_matches: SecondMatches,
}

/// A member of a recursion that is not shown to end: the local its group names it by, the declaration that is, and its place in the group as it was graded.
#[derive(Debug)]
pub struct Loop {
    pub local: Free,
    pub name: Global,
    pub place: usize,
    pub graded: Rc<Graded>,
}

/// How an attempt writes a second match, one on a scrutinee whose case is known where the match stands, and what says whether the declaration is to be attempted again with its second matches written otherwise.
///
/// Whether a recursion descends can follow from it, since what names an arm's payload has is what the size order holds below what. So a recursion not shown to end is attempted again with them written otherwise, and stands as it was first written where it is not shown to end so either. So is a declaration that is refused, since what an arm's names are one with is what its claims and its types may rest on, and so may the side of an equation that a call of a match's goal computes to.
#[derive(Debug, Default)]
pub struct SecondMatches {
    pub written: WrittenAs,
    /// Whether the attempt's recursion was found not to descend ([`crate::Settling`]).
    pub undescended: bool,
    /// Whether a match on a variable was written at the names of an arm on another term, or of what the variable was solved to.
    pub lent: bool,
    /// Whether a match on an equation was left at a goal that holds a call, which may compute to a term holding the equation's right side ([`WrittenAs::Unfolded`]).
    pub unsought: bool,
    /// The matches of the attempt left standing with every arm written, whose scrutinee nothing was asked of but what is read. Noted by the first attempt alone.
    pub standing: Vec<StandingMatch>,
}

/// How an attempt writes its second matches.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum WrittenAs {
    /// Each as its arm at the case that is read of its scrutinee, and where an arm is left out at the case the scrutinee computes to: every declaration's first attempt.
    #[default]
    Read,
    /// As [`WrittenAs::Computed`] has them, but that a match on a variable, or on a field read off one, keeps names of its own where no arm on the same term lends it any: it is written within a function of the variable that says its case.
    Apart,
    /// Each as its arm at the case that is read or computed, whichever arms are written.
    Computed,
    /// As [`WrittenAs::Computed`] has them, and each match on an equation at its goal with every call that computes to a term holding the equation's right side put for that term. An arm that answers with what is stated by such a call is refused so, and one answered by what is known of the side is refused at the goal as it is written, so the text is held to the goal as written first.
    Unfolded,
}

/// A match left standing: its scrutinee and the scrutinee's type, in the frames it stood in.
#[derive(Debug, Clone)]
pub struct StandingMatch {
    pub frames: HeldFrames,
    pub scrutinee: Term,
    pub type_: Term,
}

impl Default for Attempt {
    /// An attempt that has minted nothing: what a context holds before its first declaration, after one is set aside, and where an attempt begins, which then mints what its declaration's lowering left open ([`Context::open_item`](crate::Context::open_item)).
    fn default() -> Self {
        Self {
            solutions: Solutions::new(),
            universe_solver: UniverseSolver::new(0),
            goals: Goals::default(),
            members: Rc::default(),
            loops: Vec::new(),
            second_matches: SecondMatches::default(),
        }
    }
}

/// What an attempt noted of the goals `?` it wrote: where each was written, and the conversions the item drain surrendered to them.
#[derive(Debug, Default)]
pub struct Goals {
    // Where each written goal `?` was written, recorded as it is born: a report that names a goal names it by this extent, since an occurrence of the goal inside a type may carry the extent of the binder it was substituted for — a declaration's, not the `?`'s.
    spans: BTreeMap<MetavarId, Extent>,
    // Conversions the item drain gave up on because written goals alone held them up — what each such `?` must make true, carried to the goal batch rather than reported as an error. See [`Goals::note_obligation`].
    obligations: Vec<GoalObligation>,
}

impl Goals {
    /// Record where the written goal `id` was written, at its birth.
    pub fn note_extent(&mut self, id: MetavarId, extent: Extent) {
        self.spans.entry(id).or_insert(extent);
    }

    /// Where the written goal `id` was written, if elaboration reached it.
    pub fn extent(&self, id: MetavarId) -> Option<&Extent> {
        self.spans.get(&id)
    }

    /// Whether the attempt wrote a goal.
    pub fn any(&self) -> bool {
        !self.spans.is_empty()
    }

    /// Every goal the attempt wrote, in the order its lowering numbered them, whatever the terms it settled on hold: an arm a match is known not to take is typed and dropped, with the goal it holds.
    pub fn written(&self) -> impl Iterator<Item = MetavarId> {
        self.spans.keys().copied()
    }

    /// Record a conversion the drain dropped because the written goals in `goals` were all that held it up, with its two sides already in display form. A program holding a goal never compiles, so nothing is lost by not deciding it; what is kept is the constraint the hole must satisfy, which the goal's report shows beside its type.
    pub fn note_obligation(&mut self, goals: BTreeSet<MetavarId>, this: Term, that: Term) {
        self.obligations.push(GoalObligation { goals, this, that });
    }

    /// Every obligation [`Goals::note_obligation`] recorded, in drain order.
    pub fn obligations(&self) -> &[GoalObligation] {
        &self.obligations
    }
}

/// An [`Attempt`] set aside, with the binder identities it minted: what `Context::exchange` takes and hands back.
#[derive(Debug)]
pub struct Attempted {
    fresh_names: Entropy,
    attempt: Attempt,
}

impl Attempted {
    pub(super) fn new(fresh_names: Entropy, attempt: Attempt) -> Self {
        Self {
            fresh_names,
            attempt,
        }
    }

    pub(super) fn into_parts(self) -> (Entropy, Attempt) {
        (self.fresh_names, self.attempt)
    }

    /// A state that has minted nothing, its binder identities above the `binders` a lowering minted.
    pub(super) fn above(binders: u64) -> Self {
        let fresh_names = Entropy::new();
        fresh_names.seed(binders);

        Self {
            fresh_names,
            attempt: Attempt::default(),
        }
    }
}
