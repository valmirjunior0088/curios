//! One unit erased over a baseline: which of the baseline's erased forms it keeps.
//!
//! **An erased form is kept where its declaration is the baseline's and everything its erasure read digests as it did.** An item's erased form is a function of its certified declaration and of what its erasure read of the declarations around it. The first is the baseline's where the module holds the declaration as the baseline does, by the certifier's own comparison of the two ([`curios_cert::Filed::owns`]); the second is the item's record, which the baseline's erasure filed (`ErasedUnit`), asked again here. Which arms it left out follows a third, whether judging the item withdrew a refused arm ([`curios_core::Certification::withdrew`]), which two walks may file otherwise of one item, so the two records are held to one answer. So an item is erased again where its declaration is not the baseline's, or where something its erasure read came out another way, and nowhere else: a body respelled to the same binding moves no item that calls it, and a declaration elaborated again to what it was keeps its erased form.
//!
//! **Asked only where an edit could have reached.** The baseline's records read backwards ([`AskedBy`](crate::AskedBy)) say which items read each name, so the walk finds from the edit which items it could reach, as the certifier's does ([`curios_core::Visited`]): an item the module holds otherwise than the baseline's, one the baseline holds no record of, a name the baseline declared and the unit does not, and, of a unit in scope that moved, a part read that digests otherwise now. An item that read one of them is reached, and so is one that read an item reached; those alone are asked what they read, and every other item keeps its erased form unasked, nothing it read having moved: where the module is a version of the baseline's, the unit erased is a version of the baseline's unit, holding every such form where the baseline holds it with nothing visited, and an item the module holds where the baseline held another or none, the baseline's own, is walked to be kept at the place it is held at now.
//!
//! **Asked in the order the items are stored in, which is the order they are read in.** A unit's declarations stand each after the items it reaches, and erasing one reads the erased form of another only where the other is already erased, so what a question is about is decided by the time it is asked: no item waits for another, and none is asked for.
//!
//! **An item to be erased is first looked for in a cabinet.** Where the baseline is handed what a cabinet holds of items erased before ([`ErasedBaseline::candidates`]), an item the walk does not keep is taken from a record filed of an erasure of the item it is, where every part the record read digests as it does now ([`ErasedUnit::complete`]); it is erased otherwise.
//!
//! **A part is the certified declaration's, a binding the erased item's.** A signature or a body read of a declaration of the unit stands where the declaration is the baseline's, and for one that is not where the part digests as it did: a signature and a body by the certifier's own digest, of the module against the record its walk filed and of the baseline against its own ([`curios_cert::part_digest`]). A binding read stands where the item declaring it kept its erased form, and for one erased again where an item naming it reads the two alike (`ErasedItem::read_alike`). An erased form read whole, which an item evaluated where it is erased reads of each item it ran (`evaluate`), stands where the item kept its erased form, and for one erased again where the two forms are stored as the same bytes. A name neither the unit nor its baseline declares is another unit's or no one's, and what was read of it stands where the unit that holds it is the one the baseline was erased after, or where it digests now to what the baseline recorded.

use {
    crate::{
        AskedRecord, ErasedUnit, Erasures, Held, HeldAsked, Part, Read, declared_digest,
        erased_digest,
    },
    curios_common::{Candidates, part_bytes},
    curios_tracing::profile,
    std::{
        collections::{BTreeSet, HashMap},
        rc::Rc,
    },
};

/// The baseline a unit is erased over: an earlier text of the unit as it was certified and as it erased, with every name the new text no longer declares, where the new text's module holds each name and the record its certification filed.
#[derive(Clone, Copy)]
pub struct ErasedBaseline<'a> {
    pub core: &'a curios_core::Declarations,
    pub places: &'a curios_core::Places,
    /// The record the baseline's certification filed: what a part read of it is digested under.
    pub certification: &'a curios_core::Certification,
    pub erased: &'a ErasedUnit,
    pub dropped: &'a BTreeSet<curios_core::Global>,
    /// Whether each unit in scope, in dependency order, is other than the one the baseline was erased after.
    pub moved: &'a [bool],
    /// Where the module being erased holds each name.
    pub now: &'a curios_core::Places,
    /// The record the certifier filed of the module being erased: what a part read of it is digested under.
    pub recorded: &'a curios_core::Certification,
    /// What a cabinet holds of items erased before, where an item to be erased may be taken from one of its records ([`ErasedUnit::complete`]).
    pub candidates: Option<&'a dyn Candidates>,
}

/// An erased form the unit keeps of its baseline, with what erasing it read.
pub type Kept = (Held, HeldAsked);

/// What an erasure over a baseline has decided, as it walks the unit's items in the order they are stored in.
pub struct ErasedOver<'a> {
    baseline: ErasedBaseline<'a>,
    module: &'a curios_core::Declarations,
    /// What the module changed of the baseline's items, where it is a version of the baseline's module, so the two hold an unchanged item at one place.
    changes: Option<curios_core::Changes>,
    /// Whether each item the walk has visited, by place, holds the baseline's own erased form.
    kept: HashMap<usize, bool>,
    /// Whether each part of a declaration that is not the baseline's digests as the baseline's, compared the first time a record asks.
    same: HashMap<(curios_core::Global, Part), bool>,
    /// The units in scope.
    scope: Erasures<'a>,
    /// Whether each part a kept form's erasure read of a declaration the unit does not hold, in a scope that moved, is the one the baseline read: asked again once.
    read: HashMap<(curios_core::Global, Part), bool>,
    /// The places of the items the module holds otherwise than the baseline's, by the certifier's own comparison of the two ([`curios_cert::Filed::owns`]): each held where the baseline held another or none, or at any place where the module is no version of the baseline's, and not the baseline's own.
    otherwise: BTreeSet<usize>,
    /// The places the module holds another item at than the baseline does, every place where the two modules are not one a version of the other: each is walked, an item of the baseline's own among them kept at the place the module holds it at.
    touched: BTreeSet<usize>,
    /// The items an edit could have reached, by the baseline's records read backwards: these are asked what they read, and every other item keeps its erased form unasked.
    visited: curios_core::Visited,
    /// The first names of the baseline's items the unit no longer declares, each one's record the baseline holds.
    lost: Vec<curios_core::Global>,
    /// The module being erased, under the record its certification filed, as a part of it digests.
    now: curios_cert::Filed<'a>,
    /// The baseline's module, under its record, as a part of it digests.
    then: curios_cert::Filed<'a>,
}

impl<'a> ErasedOver<'a> {
    pub fn new(
        baseline: ErasedBaseline<'a>,
        declarations: &'a curios_core::Declarations,
        scope: Erasures<'a>,
    ) -> Self {
        assert_eq!(
            scope.units().len(),
            baseline.moved.len(),
            "what moved is said of each unit in scope",
        );
        let changes = declarations.items.changed_since(&baseline.core.items);
        let then = curios_cert::Filed {
            declarations: baseline.core,
            places: baseline.places,
            certification: baseline.certification,
        };
        let touched = match &changes {
            Some(changes) => changes
                .replaced
                .iter()
                .chain(&changes.inserted)
                .copied()
                .collect::<BTreeSet<_>>(),
            None => declarations.items.places().collect(),
        };
        let otherwise = touched
            .iter()
            .copied()
            .filter(|place| !then.owns(&declarations.items[*place]))
            .collect();
        let mut over = Self {
            baseline,
            module: declarations,
            changes,
            otherwise,
            touched,
            kept: HashMap::new(),
            same: HashMap::new(),
            scope,
            read: HashMap::new(),
            visited: curios_core::Visited::default(),
            lost: Vec::new(),
            now: curios_cert::Filed {
                declarations,
                places: baseline.now,
                certification: baseline.recorded,
            },
            then,
        };
        over.reach();

        over
    }

    /// Find every item an edit could have reached ([`curios_core::Visited`]): each the module holds otherwise than the baseline's, each the walk cannot keep by the baseline's record of it, each that read a part of another unit that moved, and every item that read an item found or a name the unit no longer declares.
    fn reach(&mut self) {
        let (items, baseline) = (&self.module.items, self.baseline);
        let readers = baseline.erased.readers();

        for place in &self.otherwise {
            self.visited.visit(items, *place);
        }
        // An item the baseline holds no erased form of, or no record: nothing says what its erasure read.
        for place in &self.touched {
            let keepable = items.names(*place).first().is_some_and(|first| {
                baseline.erased.held(first).is_some() && baseline.erased.asked(first).is_some()
            });
            if !keepable {
                self.visited.visit(items, *place);
            }
        }
        // An item one of the two walks withdrew a refused arm of and the other did not, which reads its arms otherwise.
        let (then, now) = (self.then.certification, self.now.certification);
        for name in then.withdrawing().chain(now.withdrawing()) {
            if then.withdrew(name) != now.withdrew(name)
                && let Some(place) = baseline.now.place(name)
            {
                self.visited.visit(items, place.item());
            }
        }
        // A name the baseline declared and the unit does not.
        for name in baseline.dropped {
            self.visited.lose(*name);
            if baseline.erased.asked(name).is_some() {
                self.lost.push(*name);
            }
        }
        // A part of a declaration of another unit, where that unit moved and the part digests otherwise now, or the baseline recorded nothing of it.
        if !self.settled() {
            let mut foreign = readers
                .names()
                .filter(|name| {
                    baseline.now.place(name).is_none()
                        && baseline.places.place(name).is_none()
                        && baseline.erased.place(name).is_none()
                })
                .copied()
                .collect::<Vec<_>>();
            foreign.sort_unstable();
            for name in foreign {
                for (reader, read) in readers.of_name(&name) {
                    let moved = read.parts().any(|part| !self.read_stands(&name, part));
                    if moved && let Some(place) = baseline.now.place(reader) {
                        self.visited.visit(items, place.item());
                    }
                }
            }
        }
        self.visited.close(items, baseline.now, |name| {
            readers.of_name(name).iter().map(|(reader, _)| *reader)
        });
    }

    /// The names the module declares at an item it holds otherwise than the baseline's, which the baseline declared nowhere: each is the unit's own now, and read of no other.
    pub(super) fn declared_anew(&self) -> impl Iterator<Item = curios_core::Global> + '_ {
        self.otherwise
            .iter()
            .flat_map(|place| self.module.items.names(*place))
            .filter(|name| self.baseline.places.place(name).is_none())
    }

    /// The places of the items the walk comes to, in the order the module stores them: each an edit could have reached, and each the module holds another item at than the baseline does.
    pub fn visited(&self) -> impl Iterator<Item = usize> {
        self.visited
            .places()
            .chain(self.touched.iter().copied())
            .collect::<BTreeSet<_>>()
            .into_iter()
    }

    /// What the module changed of the baseline's items, where it is a version of the baseline's module.
    pub fn changes(&self) -> Option<&curios_core::Changes> {
        self.changes.as_ref()
    }

    /// The first names of the baseline's items the unit no longer declares.
    pub fn lost(&self) -> &[curios_core::Global] {
        &self.lost
    }

    /// The baseline being erased over.
    pub fn baseline(&self) -> ErasedBaseline<'a> {
        self.baseline
    }

    /// The unit the baseline erased to: its forms, the records of what erasing each item read, and what it recorded of declarations it did not hold.
    pub fn earlier(&self) -> &'a ErasedUnit {
        self.baseline.erased
    }

    /// Whether every unit in scope is the one the baseline was erased after.
    pub fn settled(&self) -> bool {
        !self.baseline.moved.contains(&true)
    }

    /// Whether what the baseline's erasure read of `name`, which the unit does not declare, stands unasked: every unit in scope is the one the baseline was erased after, or the one that declares `name` is.
    pub fn unmoved(&self, name: &curios_core::Global) -> bool {
        self.settled()
            || self
                .scope
                .place(name)
                .is_some_and(|(unit, _)| !self.baseline.moved[unit])
    }

    /// Whether `part` of `name`, a declaration the unit does not hold, is what the baseline's erasure read: the unit that holds it is the one the baseline was erased after, or it digests now to what the baseline recorded of it. A read the baseline recorded nothing of does not stand.
    fn read_stands(&mut self, name: &curios_core::Global, part: Part) -> bool {
        if self.unmoved(name) {
            return true;
        }
        if let Some(stands) = self.read.get(&(*name, part)) {
            return *stands;
        }

        let stands = match (
            self.baseline.erased.asked_items().abroad(name, part),
            self.scope.part_digest((*name, part)),
        ) {
            (Some(then), Ok(now)) => *then == now,
            _ => false,
        };
        self.read.insert((*name, part), stands);

        stands
    }

    /// The baseline's erased form of `item`, at `place`, with what erasing it read, where the unit keeps them: `unit` holds the erased forms of the items before it. What is answered is noted for the items after it.
    pub fn keep(
        &mut self,
        place: usize,
        item: &curios_core::Item,
        unit: &ErasedUnit,
    ) -> Option<Kept> {
        let kept = self.standing(place, item, unit);
        self.kept.insert(place, kept.is_some());

        kept
    }

    fn standing(
        &mut self,
        place: usize,
        item: &curios_core::Item,
        unit: &ErasedUnit,
    ) -> Option<Kept> {
        let names = item.declared_names();
        let first = names.first()?;
        if self.otherwise.contains(&place) {
            return None;
        }
        let erased = self.baseline.erased.held(first)?;
        let record = self.baseline.erased.asked(first)?;
        if self.then.certification.withdrew(first) != self.now.certification.withdrew(first) {
            return None;
        }
        // Nothing an item no edit reached read can have moved.
        if !self.visited.holds(place) {
            return Some((erased, Rc::clone(record)));
        }
        for (name, part) in record.reads() {
            if !self.stands_now(&name, part, unit) {
                return None;
            }
        }

        Some((erased, Rc::clone(record)))
    }

    /// The erased form of `item`, at `place`, taken from a record a cabinet holds of an erasure of the item, where one stands ([`ErasedUnit::complete`]), with the record: `unit` holds the erased forms of the items before it. Asked of an item the walk does not keep.
    pub fn taken(
        &self,
        place: usize,
        item: &curios_core::Item,
        unit: &ErasedUnit,
    ) -> Option<(Held, HeldAsked)> {
        let candidates = self.baseline.candidates?;
        let names = item.declared_names();
        let first = names.first()?;
        profile!("erase::candidates");
        let identity = match self.module.items.part(place) {
            Some(stored) => stored.digest,
            None => curios_core::ItemRun::identity(item).ok()?,
        };

        AskedRecord::found(candidates, &identity, first)
            .into_iter()
            .find_map(|record| {
                let made = record.made()?;
                if !self.stands(&names, made, &record, unit) {
                    return None;
                }
                let form = candidates
                    .blob(&made.forms)
                    .filter(|form| form.member.is_none())?;

                Some((Held::stored(form), Rc::clone(&record)))
            })
    }

    /// Whether judging the item declaring `names`, one of the module being erased, withdrew a refused arm ([`curios_core::Certification::withdrew`]).
    pub fn withdrew(&self, names: &[curios_core::Global]) -> bool {
        names
            .iter()
            .any(|name| self.now.certification.withdrew(name))
    }

    /// What `part` of `name` reads now, as a completed record of the erasure of the item declaring `names` holds it ([`Read`]): `unit` holding the erased forms of the items before the one asking. `None` where it cannot be told: a binding or forms of an item the walk has not come to, or a part that will not digest.
    ///
    /// A binding or forms of an item of the unit are read off what `unit` holds, and a part of a declaration of the unit off the module being erased under the record its walk filed, which are final; one of another unit is the record the baseline holds of it where that unit did not move, and digested again otherwise; and a fixed unit's is recorded nowhere.
    pub fn read_now(
        &self,
        names: &[curios_core::Global],
        (name, part): (curios_core::Global, Part),
        unit: &ErasedUnit,
    ) -> Option<Read> {
        if names.contains(&name) {
            return Some(None);
        }
        let digest = match (part, self.baseline.now.place(&name)) {
            (Part::Binding | Part::Forms, Some(place)) => {
                self.kept_form(place.item())?;
                erased_digest(unit, unit.place(&name)?, (name, part))
            }
            (_, Some(_)) => declared_digest(self.now, (name, part)),
            _ if !self.scope.recorded(&name) => return Some(None),
            _ => match self.baseline.erased.asked_items().abroad(&name, part) {
                Some(then) if self.unmoved(&name) => Ok(then.clone()),
                _ => self.scope.part_digest((name, part)),
            },
        };

        digest
            .ok()
            .and_then(|digest| part_bytes(digest.as_deref()))
            .map(Some)
    }

    /// Whether `part` of `name` reads now as the baseline's erasure read it.
    fn stands_now(&mut self, name: &curios_core::Global, part: Part, unit: &ErasedUnit) -> bool {
        match part {
            Part::Binding => self.read_alike(name, unit),
            Part::Forms => self.ran_alike(name, unit),
            Part::Signature | Part::Body => self.held(name, part),
        }
    }

    /// Whether the item declaring `name`, of the unit, holds the baseline's erased form: one the walk does not visit does, and one it visited where it kept it. `None` for one it visits and has not come to, which nothing before it reads.
    fn kept_form(&self, place: usize) -> Option<bool> {
        match self.visited.holds(place) {
            true => self.kept.get(&place).copied(),
            false => Some(true),
        }
    }

    /// Whether the erased form of the item declaring `name` is, whole, the one an evaluation ran.
    fn ran_alike(&mut self, name: &curios_core::Global, unit: &ErasedUnit) -> bool {
        match self.baseline.now.place(name) {
            None => {
                self.baseline.erased.place(name).is_none() && self.read_stands(name, Part::Forms)
            }
            Some(place) => match self.kept_form(place.item()) {
                Some(true) => true,
                Some(false) => unit.form_alike(self.baseline.erased, name),
                None => false,
            },
        }
    }

    /// Whether an item naming `name` reads the erased form of the item declaring it as it did.
    fn read_alike(&mut self, name: &curios_core::Global, unit: &ErasedUnit) -> bool {
        match self.baseline.now.place(name) {
            None => {
                self.baseline.erased.place(name).is_none() && self.read_stands(name, Part::Binding)
            }
            Some(place) => match self.kept_form(place.item()) {
                Some(true) => true,
                Some(false) => match (
                    unit.place(name).map(|at| unit.item(at)),
                    self.baseline
                        .erased
                        .place(name)
                        .map(|at| self.baseline.erased.item(at)),
                ) {
                    (Some(now), Some(then)) => now.read_alike(then, name),
                    _ => false,
                },
                None => false,
            },
        }
    }

    /// Whether `part` of `name`, a declaration the unit or another unit holds, is as the baseline's erasure read it: of the unit, a declaration the module holds as the baseline does is the baseline's, and any other stands where the part digests as it did, under the record each walk filed of it.
    fn held(&mut self, name: &curios_core::Global, part: Part) -> bool {
        if self.baseline.now.place(name).is_none() {
            return self.baseline.places.place(name).is_none() && self.read_stands(name, part);
        }
        if self
            .baseline
            .now
            .place(name)
            .is_some_and(|place| !self.otherwise.contains(&place.item()))
        {
            return true;
        }
        let (now, then) = (self.now, self.then);

        *self.same.entry((*name, part)).or_insert_with(|| {
            let now = declared_digest(now, (*name, part));
            let then = declared_digest(then, (*name, part));

            matches!((now, then), (Ok(now), Ok(then)) if now == then)
        })
    }
}
