//! Indexed storage for the solver's live inequalities.
//!
//! Two invariants make the solver's read paths cheap, and both are the reason this storage is a type rather than a pair of fields.
//!
//! Every stored constraint is *already normalized* against the solutions committed so far. A reader never re-zonks; instead [`ConstraintStore`] rewrites the affected constraints when an assignment lands, which the occurrence index makes proportional to the assigned level's degree rather than to the whole store.
//!
//! Every rewrite records its pre-image, so a solver mark can restore the exact state it named. Truncating the trailing constraints is not enough once an assignment may edit an older one in place.
//!
//! That journal is recorded only while a speculative scope is open. A scope that succeeds commits, and once none is live the pre-images are unreachable — nothing can name a state before them — so they are neither kept nor, at depth zero, ever taken. Recording them unconditionally would make a declaration's peak footprint superlinear: a substitution *widens* the constraints it lands in, so an unconditional journal keeps every intermediate width of every constraint it ever rewrote.
//!
//! **Each constraint is held beside where it was raised, and over which levels.** A scheme stores its constraints as their inequalities alone ([`UniverseConstraint`]), so the two, what a conflict's report reads, are this store's alone: one entry holds the three, so a mark and a release move them as one, and a rewrite moves the inequality and neither of the others.
//!
//! Change detection therefore cannot read the journal's length, which does not count every rewrite. An [`Entropy`] counts them instead — monotonically, and independently of whether a pre-image was stored — and its count is what a [`StoreMark`] compares. That is the same currency the cache stamp above this store already ticks, rather than a second bespoke counter beside it.

#[cfg(test)]
mod test_support;

use {
    curios_common::Entropy,
    curios_core::{
        Level, LevelHead, UniverseConstraint, UniverseConstraintOrigin, UniverseError,
        UniverseMetaId,
    },
    curios_tracing::profile,
    std::collections::{BTreeMap, BTreeSet},
};

fn heads(constraint: &UniverseConstraint) -> impl Iterator<Item = LevelHead> + '_ {
    constraint
        .lower
        .atoms()
        .chain(constraint.upper.atoms())
        .map(|(head, _)| head)
}

/// How much of the store's history a [`super::UniverseMark`] covers.
///
/// `len` and `rewrites` are where a rollback unwinds to; `epoch` is what a reader compares to decide whether anything changed. The two are separate because the journal is conditional and its length does not move on every rewrite.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StoreMark {
    len: usize,
    rewrites: usize,
    epoch: u64,
}

/// Where a speculative scope began: the position to unwind to, and the depth to *restore* rather than decrement.
///
/// Restoring is what makes the depth self-healing. A bracket that returns early without closing leaves its scope open, and a decrementing counter would then stay above zero for the rest of the declaration, silently disarming the journal's one economy. Because closing an enclosing scope assigns the depth outright, any scope left open inside it is closed with it.
///
/// Deliberately not part of [`StoreMark`]: a state token compares marks to decide whether the store changed, and entering a scope is not a change to it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct StoreScope {
    mark: StoreMark,
    depth: usize,
}

/// One live constraint: its inequality, which an assignment rewrites, and beside it what nothing does, where it was raised and over which levels.
///
/// The levels are the ones it named where it was raised, before any was put for another: which of two levels held one stands for both is the solver's choice, and what a reader wrote is the one the constraint was raised over.
#[derive(Debug, Clone)]
struct Raised {
    constraint: UniverseConstraint,
    origin: UniverseConstraintOrigin,
    over: Box<[UniverseMetaId]>,
}

#[derive(Debug, Clone, Default)]
pub struct ConstraintStore {
    raised: Vec<Raised>,
    occurrences: BTreeMap<LevelHead, BTreeSet<usize>>,
    rewrites: Vec<(usize, UniverseConstraint)>,
    /// Ticked once per rewrite actually applied, so a no-op substitution stays invisible to change detection.
    epoch: Entropy,
    /// How many speculative scopes are open. Pre-images are recorded only above zero, and dropped when it returns there.
    speculation: usize,
}

impl ConstraintStore {
    pub fn len(&self) -> usize {
        self.raised.len()
    }

    pub fn iter(&self) -> impl ExactSizeIterator<Item = &UniverseConstraint> + Clone {
        self.raised.iter().map(|raised| &raised.constraint)
    }

    pub fn get(&self, index: usize) -> Option<&UniverseConstraint> {
        self.raised.get(index).map(|raised| &raised.constraint)
    }

    /// Where the constraint at `index` was raised.
    pub fn origin(&self, index: usize) -> Option<&UniverseConstraintOrigin> {
        self.raised.get(index).map(|raised| &raised.origin)
    }

    /// The levels the constraint at `index` was raised over, each as it was named there.
    pub fn over(&self, index: usize) -> Option<&[UniverseMetaId]> {
        self.raised.get(index).map(|raised| &*raised.over)
    }

    /// Snapshot the store's position without opening a scope — what a reader compares to decide whether anything moved.
    pub fn mark(&self) -> StoreMark {
        StoreMark {
            len: self.raised.len(),
            rewrites: self.rewrites.len(),
            epoch: self.epoch.count(),
        }
    }

    /// Open a speculative scope, recording both where the store stood and how deep it already was.
    pub fn enter(&mut self) -> StoreScope {
        let scope = StoreScope {
            mark: self.mark(),
            depth: self.speculation,
        };
        self.speculation += 1;
        scope
    }

    /// End a scope, keeping whatever it left in place. Once nothing is open, the pre-images recorded under the closed scopes can no longer be named and are dropped.
    ///
    /// The depth may only ever be wrong in one direction. A bracket that returns without closing leaves it too *high*, so the journal is dropped later than it could be — wasted memory, and an enclosing close restores past it anyway. Forcing it low while a scope is still open is the unsafe direction: the drop below would take pre-images a pending rollback still needs, and that rollback would then silently restore nothing. Nothing resets this counter outright for exactly that reason.
    pub fn commit(&mut self, scope: StoreScope) {
        self.speculation = scope.depth;
        if self.speculation == 0 {
            self.rewrites.clear();
        }
    }

    /// The constraints mentioning `head`, and those discharged that once did, in insertion order.
    ///
    /// Solving reads a flexible level's bounds through this index. Scanning every constraint per level instead would make finalization quadratic in the number of levels a declaration touches.
    pub fn mentioning(&self, head: LevelHead) -> impl Iterator<Item = usize> + '_ {
        self.occurrences
            .get(&head)
            .into_iter()
            .flat_map(|indices| indices.iter().copied())
    }

    fn index(&mut self, position: usize) {
        for head in heads(&self.raised[position].constraint).collect::<Vec<_>>() {
            self.occurrences.entry(head).or_default().insert(position);
        }
    }

    fn unindex(&mut self, position: usize) {
        for head in heads(&self.raised[position].constraint).collect::<Vec<_>>() {
            if let Some(indices) = self.occurrences.get_mut(&head) {
                indices.remove(&position);
                if indices.is_empty() {
                    self.occurrences.remove(&head);
                }
            }
        }
    }

    /// File `constraint`, raised where `origin` says over the levels `over`, answering its index.
    pub fn push(
        &mut self,
        constraint: UniverseConstraint,
        origin: UniverseConstraintOrigin,
        over: Box<[UniverseMetaId]>,
    ) -> usize {
        let position = self.raised.len();
        self.raised.push(Raised {
            constraint,
            origin,
            over,
        });
        self.index(position);
        position
    }

    /// Drop the most recently pushed constraint. Only valid when nothing has rewritten it since — which [`ConstraintStore::rollback`], its one caller, guarantees by unwinding the rewrite journal before truncating.
    pub fn pop(&mut self) {
        if self.raised.is_empty() {
            return;
        }
        let position = self.raised.len() - 1;
        self.unindex(position);
        self.raised.pop();
    }

    /// Restore the store to where `scope` began: undo every rewrite recorded since, newest first, then drop the constraints appended since.
    ///
    /// Undoing is not ending. A caller may roll back and keep working inside the same scope, so closing it is [`ConstraintStore::commit`]'s job alone and the bracket that opened it is what calls that.
    pub fn rollback(&mut self, scope: StoreScope) {
        while self.rewrites.len() > scope.mark.rewrites {
            let (position, previous) = self.rewrites.pop().expect("rewrite log is non-empty");
            self.unindex(position);
            self.raised[position].constraint = previous;
            self.index(position);
        }
        while self.raised.len() > scope.mark.len {
            self.pop();
        }
    }

    pub fn clear(&mut self) {
        self.raised.clear();
        self.occurrences.clear();
        self.rewrites.clear();
    }

    /// Close every open scope and drop the journal — see `UniverseSolver::abandon_speculation` for where that is sound.
    pub fn abandon(&mut self) {
        self.speculation = 0;
        self.rewrites.clear();
    }

    /// Drop every constraint failing `keep` and rebuild the index.
    ///
    /// Retaining renumbers the survivors, so the rewrite journal — which names positions — cannot outlive it. Callers use this only at a declaration boundary, past any mark that could still be rolled back to.
    pub fn retain(&mut self, mut keep: impl FnMut(&UniverseConstraint) -> bool) {
        self.raised.retain(|raised| keep(&raised.constraint));
        self.occurrences.clear();
        self.rewrites.clear();
        for position in 0..self.raised.len() {
            self.index(position);
        }
    }

    /// Replace `head` by `solution` in every constraint mentioning it, moving the index by the *delta* the substitution makes rather than rebuilding each rewritten constraint's whole entry.
    ///
    /// The delta is the same for every constraint touched — `head` leaves, `solution`'s heads arrive — so it is computed once. An opaque rewriting closure would hide exactly that fact, and so would have to `unindex` then `index` each constraint: two BTree operations per head it *already* carried, against one removal plus one insertion per head the solution *adds*.
    ///
    /// **Widening is rare per substitution and pervasive in aggregate**, which is what the discharge below exists to stop. Almost every individual substitution splices in a constant or a single head and widens nothing — which reads like a refutation of the widening argument and is not one, because the thin tail *compounds*: a widened constraint is then the input to every later substitution landing in it. Without the discharge the store would grow over its own solving, and with it the cost of every consistency check, each a least model over the whole store.
    ///
    /// Inflating the store is a property of materialising substitutions at all. The alternative is recording `meta := level` and dereferencing lazily — which this compiler already does for term metavariables, where a solution lives in a table and nothing is substituted until `zonk` runs; with the discharge in place it would have to earn its way in on the read side.
    pub fn substitute_head(
        &mut self,
        head: LevelHead,
        solution: &Level,
    ) -> Result<(), UniverseError> {
        profile!("universe::substitute_head");
        let positions = self.mentioning(head).collect::<Vec<_>>();
        let arrived = solution
            .atoms()
            .map(|(atom, _)| atom)
            .filter(|atom| *atom != head)
            .collect::<Vec<_>>();

        for position in positions {
            let (lower, upper) = {
                let constraint = &self.raised[position].constraint;
                let lower = constraint
                    .lower
                    .substitute(|found| (found == head).then(|| solution.clone()))?;
                let upper = constraint
                    .upper
                    .substitute(|found| (found == head).then(|| solution.clone()))?;
                if lower == constraint.lower && upper == constraint.upper {
                    continue;
                }
                (lower, upper)
            };
            // A substitution can leave a constraint *trivially* true, and most of them do: a solution is usually a constant, and the level algebra alone proves `0 ≤ anything`. Such a row imposes nothing on any solution that follows it — but kept, it is walked by every remaining pass and widened again by every later substitution that lands in it, which is what turns a thin tail of wide solutions into a store that grows over its own solving.
            //
            // Discharging it to `0 ≤ 0` rather than removing it keeps every position stable, so the occurrence index needs no rebuild. It stays indexed at the other heads it named, which is harmless: a later substitution reaches it there, rewrites nothing, and takes the no-op path above. `structurally_leq` is the right predicate and not an approximation of one — it is true exactly when the constraint is provable without any surrounding constraint, so dropping it cannot make an inconsistent system look consistent, and cannot move a least solution.
            let discharged = lower.structurally_leq(&upper);
            let rebuilt = match discharged {
                true => UniverseConstraint {
                    lower: Level::zero(),
                    upper: Level::zero(),
                },
                false => UniverseConstraint { lower, upper },
            };

            let previous = std::mem::replace(&mut self.raised[position].constraint, rebuilt);
            self.epoch.fresh();
            // Only a live scope can ever ask for this pre-image back. Outside one it is garbage the moment it is taken, and taking it at all would cost a declaration's peak footprint.
            if self.speculation > 0 {
                self.rewrites.push((position, previous));
            }
            // A discharged row names nothing, so what arrived is not indexed at it: a rollback withdraws a dropped row by the heads its inequality names, and an entry for any other would outlive the row.
            if !discharged {
                for atom in &arrived {
                    self.occurrences.entry(*atom).or_default().insert(position);
                }
            }
        }

        // `head` is solved, so nothing mentions it any more — including the constraints the substitution left alone, which by definition did not mention it.
        self.occurrences.remove(&head);
        Ok(())
    }
}
