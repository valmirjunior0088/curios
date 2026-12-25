//! What an attempt at a declaration read of declarations that had not finished.
//!
//! A unit's items are elaborated on demand, each after the declarations it turns out to read. What makes that work is kept here: which of the unit's declarations have not finished, which one is being attempted, and what the attempt read of the others before they had finished. Such a read voids the attempt whatever it goes on to conclude — the record is what voids it, so no site that turns an error into a decision can make a void attempt count — and the unit's demand elaborates what was needed and attempts again.
//!
//! None of this exists where nothing is being elaborated: a context that only reads finished terms has no unfinished declaration to need.

use {
    curios_core::{Global, WitnessOrigin},
    std::{
        cell::{Cell, RefCell},
        collections::{BTreeMap, BTreeSet},
        mem,
    },
};

/// Which of a unit's declarations have not finished, and what the attempt under way needed of them.
#[derive(Debug, Default)]
pub struct Needs {
    /// The names of the unit's declarations that have not finished elaborating: a declaration a recompile keeps without its walk holding it is finished from the start.
    unfinished: BTreeSet<Global>,
    /// The names of the declarations the walk holds, once it has begun: a declaration of the unit it does not hold is kept from the start.
    held: Option<BTreeSet<Global>>,
    /// The names of the declarations the walk held and kept as the baseline holds them.
    kept: BTreeSet<Global>,
    /// The names of the kept declarations published since the walk began: what is read of one from then on is what the context holds.
    published: BTreeSet<Global>,
    /// The names the attempt under way declares, which it reads as its own.
    attempting: BTreeSet<Global>,
    /// The declarations the attempt under way read before they finished, or before they were published where they were kept, each by a name it declares, beside the slot whose goal read it where a goal did. **The reason kept is the first**, in the order the attempt reads its own text, whatever reads the name again: a cycle is told by it (`CycleNeed`), so it follows what the declaration writes and not where another is written. A `RefCell` because a lookup records through a shared borrow.
    needed: RefCell<BTreeMap<Global, Option<WitnessOrigin>>>,
    /// The first name of [`Needs::needed`] the attempt read: up to that read, the attempt is the one that will stand.
    first: Cell<Option<Global>>,
}

impl Needs {
    /// Begin a unit's items: the names of the declarations its walk is to decide, none finished yet, and every other the unit declares kept.
    pub fn begin(&mut self, unfinished: BTreeSet<Global>) {
        self.held = Some(unfinished.clone());
        self.unfinished = unfinished;
    }

    /// The declaration declaring `names`, which the walk held, is kept as the baseline holds it: read, it is published first.
    pub fn keep(&mut self, names: &[Global]) {
        self.kept.extend(names.iter().copied());
    }

    /// The kept declaration declaring `names` is published: a read of it is answered by the context from here on.
    pub fn publish(&mut self, names: &[Global]) {
        for name in names {
            self.kept.remove(name);
            self.published.insert(*name);
        }
    }

    /// Whether `name`, which the unit declares, is a kept declaration's that the context has not published: one the walk does not hold, or one it held and kept. A declaration the walk held and refused is neither, and is read as absent.
    pub fn unpublished(&self, name: &Global) -> bool {
        !self.published.contains(name)
            && (self.kept.contains(name)
                || self.held.as_ref().is_some_and(|held| !held.contains(name)))
    }

    /// Begin an attempt at the declaration declaring `names`, with nothing needed yet.
    pub fn attempt(&mut self, names: &[Global]) {
        self.attempting = names.iter().copied().collect();
        self.needed.get_mut().clear();
        self.first.set(None);
    }

    /// The names the attempt under way declares: none for the entry's.
    pub fn attempting(&self) -> impl Iterator<Item = &Global> {
        self.attempting.iter()
    }

    /// Whether the attempt under way declares `name`, and so reads it as its own.
    pub fn attempts(&self, name: &Global) -> bool {
        self.attempting.contains(name)
    }

    /// The declaration declaring `names` has finished — kept, refused or withheld — and nothing waits on it any more.
    pub fn finish(&mut self, names: &[Global]) {
        for name in names {
            self.unfinished.remove(name);
        }
        self.attempting.clear();
    }

    /// Record that the attempt under way read the declaration declaring `name` before it finished, `why` the slot whose goal read it and `None` where no goal did. The attempt is void whatever it goes on to conclude, and is made again once that declaration has elaborated.
    pub fn need(&self, name: Global, why: Option<&WitnessOrigin>) {
        if self.first.get().is_none() {
            self.first.set(Some(name));
        }
        self.needed
            .borrow_mut()
            .entry(name)
            .or_insert_with(|| why.cloned());
    }

    /// What the attempt under way needed, taken: empty for an attempt that read nothing unfinished, the one whose outcome stands.
    pub fn take(&mut self) -> BTreeMap<Global, Option<WitnessOrigin>> {
        mem::take(self.needed.get_mut())
    }

    /// The first declaration the attempt under way needed, by the name it read.
    pub fn first(&self) -> Option<Global> {
        self.first.get()
    }

    /// Put back what the attempt under way had needed, `needed` as [`Needs::take`] took it. Of what was needed since, by a judgment run beside the attempt, a declaration that has not finished is dropped, since such a judgment reads nothing on the attempt's behalf, and a kept declaration not yet published stays: what the judgment answered without it is not what it answers once it is published, so the attempt is void as for any other read of one.
    pub fn put_back(&mut self, needed: BTreeMap<Global, Option<WitnessOrigin>>) {
        if needed.is_empty() {
            self.first.set(None);
        }
        let since = mem::replace(self.needed.get_mut(), needed);
        for (name, why) in since {
            if self.unpublished(&name) {
                self.need(name, why.as_ref());
            }
        }
    }

    /// Whether the attempt under way has read nothing unfinished so far.
    pub fn nothing(&self) -> bool {
        self.needed.borrow().is_empty()
    }

    /// Record a need where `name` is declared by a declaration of the unit that has not finished, other than the one being attempted. Asked where a lookup of the declaration comes back empty, for its type or for its body — the answer is then not that the name means nothing or reduces no further, only that its declaration has not elaborated — and where a registry entry it keys is read: a family's entry and a record's are registered where their item is whole, and a concept's edges stand from before the unit's first item, so one read before its declaration has elaborated is not the entry the declaration publishes, and the read is answered and the attempt that made it is void.
    pub fn reads(&self, name: &Global) {
        if self.unfinished.contains(name) && !self.attempting.contains(name) {
            self.need(*name, None);
        }
    }

    /// Record a need where `name` is declared by a declaration the walk keeps and the context has not published, other than the one being attempted; `declared` is whether the unit declares `name`. Asked wherever any part of a declaration is read and where a witness is found at a key: a kept declaration's every part is read where the context publishes it, so no read of one finds the answer it will have before it is published, whatever the read is, a lemma's whether it may be applied among them.
    pub fn reads_kept(&self, name: &Global, declared: bool) {
        if declared && self.unpublished(name) && !self.attempting.contains(name) {
            self.need(*name, None);
        }
    }
}
