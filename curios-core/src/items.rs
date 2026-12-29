//! A unit's declarations, each in hand or restored the first time it is read.
//!
//! **A stored unit is read by item.** A compilation reads of a unit in scope the declarations it names, and a library holds thousands a program names a few of; restored whole, every process pays for all of them before its first declaration. So a unit that was stored holds a cell for each of its items and the blob each was stored as, and reading the item at a place fills that cell and no other.
//!
//! **A member of a run is read with the run.** Elaborated items are stored several to a run, consed in one table ([`ItemRun`]): a run is read once for every member of it, through one pool where its bytes are a constant of the executable, so a node two members share is one allocation, and whole where they were read for one unit, since a view borrows the bytes it was checked over.
//!
//! **What a place declares is known without its item.** Where a unit holds each name, which of its items are groups and whether two units declare one name are asked of every unit in scope by every compilation, and none of them reads a term: a stored unit keeps the names each place declares beside its cells ([`Outlines`]).
//!
//! **An item stored on its own is stored again as it was read.** A unit whose items were each archived apart is restored from those parts, each a blob of the cabinet with its digest, and a version that shares one of its items hands back the blob it was read from ([`Items::part`]), so a unit filed again names what it did not change by the digest it had, digesting nothing.
//!
//! **What an item reaches is read off it once, and remembered while it is held** ([`Items::reached`]). The certifier asks it of every item whose verdict a recompile keeps, whatever the edit, and an item answers the same as long as it is one. One list an item, beside the item, by whatever holds it: a version shares it with the item, an item put in another's place is another entry with nothing remembered, and the list goes with the last unit that holds the item. It is never stored: every compilation would read it, and it would be a second word on what the item says.
//!
//! **Reading it is indexing it.** Every reader that goes by place is written as it would be over a vector, and a reader that walks every item restores every item: slow where a walk was not looked for, and never another answer.
//!
//! **A version holds items by place.** A unit compiled over a baseline holds the baseline's items and replaces the ones it made: a version shares every item it did not change with the items it was made from, each at the place it had, and holds an item new to it at a place between two others ([`Items::version`]). A unit made whole or restored places its items at their indices; a version made of one spaces them apart first, once, and every version made of a version keeps its places. So a reader goes by the places a unit gives ([`Items::places`]), never by counting.

use {
    crate::{
        ArchivedItemRun, Declarations, Declared, Definition, Foreign, ForeignAt, Global, GroupAt,
        Item, ItemRun, LetAt, Place, RecItem, Shaped, Term,
    },
    curios_archive::{Bytes, Pooled, Proxy, Via},
    curios_common::{Blob, Ordered},
    std::{
        borrow::{Borrow, Cow},
        cell::{OnceCell, RefCell},
        collections::BTreeMap,
        fmt, iter,
        ops::{Index, IndexMut, Range},
        rc::Rc,
    },
};

/// How far apart a version first places the declarations of a unit that placed them at their indices: room for an item new to a later version between any two, many times over.
const SPACING: usize = 1 << 20;

/// What each of a unit's declarations declares, flat: every name in the order of the items and of each item's own, what each is declared as — a former by which kind of declaration it is the former of, with nothing of its entry — where each item's names end, and which items are groups. What is known of the places of a stored unit without its items.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Outlines {
    names: Vec<Global>,
    declared: Vec<Declared>,
    /// The end of each item's names in `names`.
    ends: Vec<u32>,
    groups: Vec<bool>,
}

impl Outlines {
    /// The outlines of `items`, each read off what its place declares: of a stored unit, with nothing restored.
    pub fn of<T: Shaped>(items: &Items<T>) -> Self {
        let mut outlines = Self::default();
        for place in items.places() {
            outlines.push(items.declared(place), items.is_group(place));
        }

        outlines
    }

    /// The outline of an item after the others: each name it declares with what it is declared as, in their order, and whether it is a group. The two lists the outline keeps are extended by one pair at a time and nowhere else, so they are one length.
    pub fn push(&mut self, declared: impl IntoIterator<Item = (Global, Declared)>, group: bool) {
        for (name, declared) in declared {
            self.names.push(name);
            self.declared.push(declared);
        }
        self.ends
            .push(u32::try_from(self.names.len()).expect("a unit's names are counted in a u32"));
        self.groups.push(group);
    }

    /// How many items are outlined.
    pub fn len(&self) -> usize {
        self.ends.len()
    }

    pub fn is_empty(&self) -> bool {
        self.ends.is_empty()
    }

    /// Where the names of the item at `index` lie among every item's.
    fn run(&self, index: usize) -> Range<usize> {
        let start = match index {
            0 => 0,
            _ => self.ends[index - 1] as usize,
        };

        start..self.ends[index] as usize
    }

    fn names(&self, index: usize) -> &[Global] {
        &self.names[self.run(index)]
    }

    /// Each name the item at `index` declares with what it is declared as, in their order.
    fn declared(&self, index: usize) -> Vec<(Global, Declared)> {
        let run = self.run(index);

        iter::zip(&self.names[run.clone()], &self.declared[run])
            .map(|(name, declared)| (*name, *declared))
            .collect()
    }

    fn group(&self, index: usize) -> bool {
        self.groups[index]
    }

    /// Whether `item` is the kind of item the outline at `index` states: a group where it states one, and otherwise what the first name it gives the item says: a declaration where the name is made, a `foreign` where it is one, and a definition in every other case. A place is made of the outline ([`crate::Places`]), so an item it agrees with is read at its place with nothing asked of its kind.
    fn states<T: Shaped>(&self, index: usize, item: &Item<T>) -> bool {
        let first = self.declared[self.run(index)].first();
        let made = first.is_some_and(|declared| declared.is_made());
        let foreign = first == Some(&Declared::Foreign);

        match item {
            Item::Rec(_) => self.group(index),
            Item::Def(_) => !self.group(index) && !made && !foreign,
            Item::Nominal(_) => !self.group(index) && made,
            Item::Foreign(_) => !self.group(index) && foreign,
        }
    }
}

/// The first name `item` declares.
fn first_name<T: Shaped>(item: &Item<T>) -> Option<&Global> {
    match item {
        Item::Def(definition) => Some(&definition.name),
        Item::Rec(rec) => rec.exports().first().map(|definition| &definition.name),
        Item::Nominal(nominals) => nominals.entries().first().map(|(name, _)| name),
        Item::Foreign(foreign) => Some(&foreign.name),
    }
}

/// A stored unit's declarations: a cell for each, what each declares, the blob each was stored as, and how an item is read out of its blob.
struct Stored<T: Shaped> {
    cells: Vec<OnceCell<Item<T>>>,
    /// The names each item reaches, by index, once they are asked for.
    reached: Vec<OnceCell<Vec<Global>>>,
    outlines: Outlines,
    /// The blob each item was stored as: none where they were not handed over, and no item can be read.
    parts: Vec<Blob>,
    /// How an item is read out of the blob it was stored as: its term's own way ([`Storable`]).
    read: Box<ReadItem<T>>,
}

/// How a stored unit's item is read out of the blob it was stored as.
pub type ReadItem<T> = dyn Fn(&Blob) -> Result<Item<T>, String>;

/// A term a unit stores its items over.
pub trait Storable: Shaped {
    /// How a stored unit's declarations over this term are read, each out of the blob it was stored as: made once for a unit, so what one reading restored serves the next.
    fn item_reader() -> Box<ReadItem<Self>>;
}

impl Storable for Term {
    fn item_reader() -> Box<ReadItem<Term>> {
        let runs = Runs::default();

        Box::new(move |part| runs.read(part))
    }
}

/// How a stored Core item is read: out of its own blob, or as a member of a run, each run read the first time one of its members is, by where its bytes lie, so a run is read once for every member of it.
#[derive(Default)]
struct Runs(RefCell<BTreeMap<(usize, usize), Rc<ReadRun>>>);

/// A run read: a view of one that is a constant of the executable, checked once, with the pool its members are restored through; or one read for a unit, restored whole, since a view borrows the bytes it was checked over.
enum ReadRun {
    Viewed(&'static ArchivedItemRun, Pooled),
    Restored(ItemRun),
}

impl<T: Shaped> Stored<T> {
    /// The item at `index`, restored the first time it is asked for.
    fn item(&self, index: usize) -> &Item<T> {
        self.cells[index].get_or_init(|| {
            let part = self
                .parts
                .get(index)
                .expect("a stored unit's declarations are handed over before one is read");
            (self.read)(part)
                .and_then(|item| match self.outlines.states(index, &item) {
                    true => Ok(item),
                    false => Err(format!(
                        "the item at {index} is another kind than its outline states"
                    )),
                })
                .unwrap_or_else(|error| panic!("a stored item failed to restore: {error}"))
        })
    }

    /// The names the item at `index` reaches, read off it the first time they are asked for.
    fn reached(&self, index: usize) -> &[Global] {
        self.reached[index].get_or_init(|| reached(self.item(index)))
    }

    /// The blob the item at `index` was stored as, where it was handed over.
    fn part(&self, index: usize) -> Option<&Blob> {
        self.parts.get(index)
    }
}

impl Runs {
    /// The item `part` holds: its own blob's, or a run's member.
    fn read(&self, part: &Blob) -> Result<Item, String> {
        match part.member {
            None => curios_archive::from_bytes::<Item>(part.bytes.as_slice()),
            Some(member) => self.member(&part.bytes, member.index),
        }
    }

    /// The item that is member `member` of the run `run` holds, the run read the first time one of its members is.
    fn member(&self, run: &Bytes, member: u32) -> Result<Item, String> {
        let key = (run.as_slice().as_ptr() as usize, run.as_slice().len());
        let read = self.0.borrow().get(&key).cloned();
        let read = match read {
            Some(read) => read,
            None => {
                let read = Rc::new(match run {
                    Bytes::Constant(bytes) => ReadRun::Viewed(
                        curios_archive::access::<ArchivedItemRun>(bytes)?,
                        Pooled::new(),
                    ),
                    Bytes::Run { .. } => {
                        ReadRun::Restored(curios_archive::from_bytes::<ItemRun>(run.as_slice())?)
                    }
                });
                self.0.borrow_mut().insert(key, Rc::clone(&read));
                read
            }
        };
        let member = usize::try_from(member).map_err(|error| error.to_string())?;
        let missing = || format!("a run holds no member {member}");

        match &*read {
            ReadRun::Viewed(archived, pooled) => {
                pooled.restore::<Item>(archived.items.get(member).ok_or_else(missing)?)
            }
            ReadRun::Restored(run) => run.items.get(member).cloned().ok_or_else(missing),
        }
    }
}

/// One item of a version [`Items::arranged`] puts in order: one the items hold, at its place among them, or one new to them.
pub enum Arranged<T: Shaped = Term> {
    Held(usize),
    New(Rc<Item<T>>),
}

/// The names `item` reaches, as they are remembered beside it.
fn reached<T: Shaped>(item: &Item<T>) -> Vec<Global> {
    item.reaches().into_iter().collect()
}

/// An item in hand, beside the names it reaches once they are asked for.
struct InHand<T: Shaped> {
    item: Rc<Item<T>>,
    reached: OnceCell<Vec<Global>>,
}

/// An item a version holds: one in hand, or a stored unit's, read where it is first asked for.
#[derive(Clone)]
enum Entry<T: Shaped> {
    Made(Rc<InHand<T>>),
    Stored(Rc<Stored<T>>, usize),
}

impl<T: Shaped> Entry<T> {
    fn made(item: Rc<Item<T>>) -> Self {
        Entry::Made(Rc::new(InHand {
            item,
            reached: OnceCell::new(),
        }))
    }

    /// Whether this is `other`, the one item: an item in hand shared between the two, or one stored unit's item at one place. Two items alike in every term but made apart are two.
    fn is(&self, other: &Entry<T>) -> bool {
        match (self, other) {
            (Entry::Made(this), Entry::Made(that)) => Rc::ptr_eq(&this.item, &that.item),
            (Entry::Stored(this, at), Entry::Stored(that, there)) => {
                Rc::ptr_eq(this, that) && at == there
            }
            _ => false,
        }
    }

    fn first_name(&self) -> Option<&Global> {
        match self {
            Entry::Made(held) => first_name(&held.item),
            Entry::Stored(stored, index) => stored.outlines.names(*index).first(),
        }
    }

    fn item(&self) -> &Item<T> {
        match self {
            Entry::Made(held) => &held.item,
            Entry::Stored(stored, index) => stored.item(*index),
        }
    }

    fn names(&self) -> Vec<Global> {
        match self {
            Entry::Made(held) => held.item.declared_names(),
            Entry::Stored(stored, index) => stored.outlines.names(*index).to_vec(),
        }
    }

    fn declared(&self) -> Vec<(Global, Declared)> {
        match self {
            Entry::Made(held) => held.item.declared(),
            Entry::Stored(stored, index) => stored.outlines.declared(*index),
        }
    }

    fn is_group(&self) -> bool {
        match self {
            Entry::Made(held) => matches!(*held.item, Item::Rec(_)),
            Entry::Stored(stored, index) => stored.outlines.group(*index),
        }
    }

    fn reached(&self) -> &[Global] {
        match self {
            Entry::Made(held) => held.reached.get_or_init(|| reached(&held.item)),
            Entry::Stored(stored, index) => stored.reached(*index),
        }
    }

    fn part(&self) -> Option<&Blob> {
        match self {
            Entry::Made(_) => None,
            Entry::Stored(stored, index) => stored.part(*index),
        }
    }
}

#[derive(Clone)]
enum Held<T: Shaped> {
    /// Every item, as a unit made in this process holds them.
    Made(Vec<Item<T>>),
    /// The declarations of a unit that was stored, shared by every clone of it, so one reading serves them all.
    Stored(Rc<Stored<T>>),
    /// The items of a version, each at its place ([`Items::version`]).
    Placed(Ordered<Entry<T>>),
}

/// The places of a unit's declarations, in order: a version's taken as the walk begins.
#[derive(Debug, Clone)]
pub enum ItemPlaces {
    Indices(Range<usize>),
    Placed(std::vec::IntoIter<usize>),
}

impl Iterator for ItemPlaces {
    type Item = usize;

    fn next(&mut self) -> Option<usize> {
        match self {
            ItemPlaces::Indices(indices) => indices.next(),
            ItemPlaces::Placed(places) => places.next(),
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        match self {
            ItemPlaces::Indices(indices) => indices.size_hint(),
            ItemPlaces::Placed(places) => places.size_hint(),
        }
    }
}

impl DoubleEndedIterator for ItemPlaces {
    fn next_back(&mut self) -> Option<usize> {
        match self {
            ItemPlaces::Indices(indices) => indices.next_back(),
            ItemPlaces::Placed(places) => places.next_back(),
        }
    }
}

impl ExactSizeIterator for ItemPlaces {}

/// What a version changed of the items it was made from, by place ([`Items::changed_since`]).
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Changes {
    /// The places the version holds another item at than the earlier items hold there, in order.
    pub replaced: Vec<usize>,
    /// The places the version holds an item at and the earlier items hold none at, in order.
    pub inserted: Vec<usize>,
    /// The places the earlier items hold an item at and the version holds none at, in order.
    pub removed: Vec<usize>,
}

/// A unit's declarations, in the order it stores them — see the module documentation.
#[derive(Clone)]
pub struct Items<T: Shaped = Term>(Held<T>);

impl<T: Storable> Items<T> {
    /// The items of a stored unit whose items were each stored as a blob: one for each of `outlines`, the item at a place read out of its part the first time it is asked for. No part is handed over yet where `parts` is empty, and reading an item is then a fault; `Err` is parts that are neither none nor one for each item.
    pub fn parted(outlines: Outlines, parts: Vec<Blob>) -> Result<Self, String> {
        if !parts.is_empty() && parts.len() != outlines.len() {
            return Err(format!(
                "a unit outlines {} items and stores {}",
                outlines.len(),
                parts.len()
            ));
        }

        Ok(Self(Held::Stored(Rc::new(Stored {
            cells: (0..outlines.len()).map(|_| OnceCell::new()).collect(),
            reached: (0..outlines.len()).map(|_| OnceCell::new()).collect(),
            outlines,
            parts,
            read: T::item_reader(),
        }))))
    }

    /// These items, a stored unit's ([`Items::parted`]), with `parts` handed over as the blobs they were stored as.
    pub fn with_parts(&self, parts: Vec<Blob>) -> Result<Self, String> {
        match &self.0 {
            Held::Stored(stored) => Self::parted(stored.outlines.clone(), parts),
            _ => Err("items not stored are handed no parts".to_string()),
        }
    }
}

impl<T: Shaped> Items<T> {
    /// The blob the item at `place` was archived as on its own, where it was read from one and these items hold it as it was read: what it is archived as again.
    pub fn part(&self, place: usize) -> Option<&Blob> {
        match &self.0 {
            Held::Made(_) => None,
            Held::Stored(stored) => stored.part(place),
            Held::Placed(placed) => entry(placed, place).part(),
        }
    }

    pub fn len(&self) -> usize {
        match &self.0 {
            Held::Made(items) => items.len(),
            Held::Stored(stored) => stored.cells.len(),
            Held::Placed(placed) => placed.len(),
        }
    }

    /// The places of the items, in order: their indices, where the unit is no version.
    pub fn places(&self) -> ItemPlaces {
        match &self.0 {
            Held::Made(items) => ItemPlaces::Indices(0..items.len()),
            Held::Stored(stored) => ItemPlaces::Indices(0..stored.cells.len()),
            Held::Placed(placed) => ItemPlaces::Placed(
                placed
                    .iter()
                    .map(|(place, _)| place_of(place))
                    .collect::<Vec<_>>()
                    .into_iter(),
            ),
        }
    }

    /// What these items changed of `earlier`, where both are versions and so hold each item by place: every place at which they hold another item than `earlier` holds there, or one where it holds none, and every place `earlier` holds an item at and these do not. An item both share is passed over unread, so two versions are compared at the cost of what they do not share. `None` where either is no version, and nothing says which items they share.
    pub fn changed_since(&self, earlier: &Items<T>) -> Option<Changes> {
        let (Held::Placed(now), Held::Placed(then)) = (&self.0, &earlier.0) else {
            return None;
        };
        let mut changes = Changes::default();
        now.diff(then, Entry::is, |position, earlier, held| {
            let place = place_of(position);
            match (earlier, held) {
                (Some(_), Some(_)) => changes.replaced.push(place),
                (None, _) => changes.inserted.push(place),
                (Some(_), None) => changes.removed.push(place),
            }
        });

        Some(changes)
    }

    /// Whether a copy of these items shares what they hold: a version's and a stored unit's do, and a vector of their own does not.
    pub fn is_shared(&self) -> bool {
        !matches!(self.0, Held::Made(_))
    }

    /// Whether these items are a version's, held at places a version made of them keeps.
    pub fn is_version(&self) -> bool {
        matches!(self.0, Held::Placed(_))
    }

    /// The place a version made of these items ([`Items::version`]) holds the item at `place` at.
    pub fn place_in_version(&self, place: usize) -> usize {
        match &self.0 {
            Held::Placed(_) => place,
            Held::Made(_) | Held::Stored(_) => spaced(place),
        }
    }

    /// The place of the item after the one at `place`.
    pub fn place_after(&self, place: usize) -> Option<usize> {
        match &self.0 {
            Held::Placed(placed) => placed
                .after(position(place))
                .map(|(next, _)| place_of(next)),
            Held::Made(_) | Held::Stored(_) => {
                let next = place + 1;
                (next < self.len()).then_some(next)
            }
        }
    }

    /// The first name the item at `place` declares, with nothing restored.
    pub fn first_name(&self, place: usize) -> Option<&Global> {
        match &self.0 {
            Held::Made(items) => first_name(&items[place]),
            Held::Stored(stored) => stored.outlines.names(place).first(),
            Held::Placed(placed) => entry(placed, place).first_name(),
        }
    }

    /// These items as a version to change, sharing every item with them: their own places where they are a version, and their indices spaced apart otherwise, so an item new to the version has a place between any two.
    pub fn version(&self) -> Items<T> {
        Self(Held::Placed(self.versioned()))
    }

    /// The entries of [`Items::version`], each at its place.
    fn versioned(&self) -> Ordered<Entry<T>> {
        match &self.0 {
            Held::Placed(placed) => placed.clone(),
            Held::Made(items) => {
                let mut placed = Ordered::new();
                for (index, item) in items.iter().enumerate() {
                    placed.insert(position(spaced(index)), Entry::made(Rc::new(item.clone())));
                }
                placed
            }
            Held::Stored(stored) => {
                let mut placed = Ordered::new();
                for index in 0..stored.cells.len() {
                    placed.insert(
                        position(spaced(index)),
                        Entry::Stored(Rc::clone(stored), index),
                    );
                }
                placed
            }
        }
    }

    /// These items as a version placed apart again, each at its rank as a version made of a unit that placed its items at their indices holds it, sharing every item: what a version with no place left between two items is made again as.
    pub fn respaced(&self) -> Items<T> {
        let Held::Placed(placed) = &self.0 else {
            return self.version();
        };
        let mut respaced = Ordered::new();
        for (rank, (_, entry)) in placed.iter().enumerate() {
            respaced.insert(position(spaced(rank)), entry.clone());
        }

        Self(Held::Placed(respaced))
    }

    /// `item` at `place`, in place of what these items held there: a version keeps sharing its others with the one it was made from, and a unit that is no version keeps each at its index.
    pub fn replace(&mut self, place: usize, item: Item<T>) {
        match &mut self.0 {
            Held::Placed(placed) => {
                placed.insert(position(place), Entry::made(Rc::new(item)));
            }
            Held::Made(_) | Held::Stored(_) => self[place] = item,
        }
    }

    /// `item` at a place after `after`, or first where it is `None`, and before the place that follows it, or a version's spacing after `after` where none follows: the place given, or `None` where no place lies between the two, and the version is as it was.
    pub fn insert_after(&mut self, after: Option<usize>, item: Item<T>) -> Option<usize> {
        let placed = self.placed();
        let low = after.map_or(-1, position);
        let place = between(placed, low)?;
        placed.insert(place, Entry::made(Rc::new(item)));

        Some(place_of(place))
    }

    /// `items`, in their order, at places after `after`, or first where it is `None`, spread evenly up to the place that follows it, or spaced as a version first spaces its items where none follows: their places, or `None` where fewer places lie between the two than there are items, and the version is as it was. One item stands midway, so one put between the same two again stands where it stood.
    pub fn insert_run(&mut self, after: Option<usize>, items: Vec<Item<T>>) -> Option<Vec<usize>> {
        let placed = self.placed();
        let low = after.map_or(-1, position);
        let count = i64::try_from(items.len()).ok()?;
        let step = match placed.after(low) {
            Some((high, _)) => (high - low) / (count + 1),
            None => position(SPACING),
        };
        if step < 1 || low.checked_add(step.checked_mul(count)?).is_none() {
            return None;
        }
        let mut places = Vec::with_capacity(items.len());
        let mut at = low;
        for item in items {
            at += step;
            placed.insert(at, Entry::made(Rc::new(item)));
            places.push(place_of(at));
        }

        Some(places)
    }

    /// The item at `place`, taken out of this version.
    pub fn remove(&mut self, place: usize) {
        self.placed().remove(position(place));
    }

    /// The item at `place` moved to a place after `after`, or first where it is `None`, and before the place that follows it, read no more than it was: the place it is moved to, or `None` where no place lies between the two, and the version is as it was.
    pub fn relocate(&mut self, place: usize, after: Option<usize>) -> Option<usize> {
        let placed = self.placed();
        let entry = placed.remove(position(place))?;
        let low = after.map_or(-1, position);
        let Some(moved) = between(placed, low) else {
            placed.insert(position(place), entry);
            return None;
        };
        placed.insert(moved, entry);

        Some(place_of(moved))
    }

    /// These items, as a version, in the order `arranged` gives — each one held at a place of these items, or one new to them — placed apart as a version first places its items, sharing every item held: what a version with no place left between two items is made again as.
    pub fn arranged(&self, arranged: impl IntoIterator<Item = Arranged<T>>) -> Items<T> {
        let placed = self.versioned();
        let mut respaced = Ordered::new();
        for (rank, item) in arranged.into_iter().enumerate() {
            let entry = match item {
                Arranged::Held(place) => placed
                    .get(position(place))
                    .expect("an item held is at a place of the items")
                    .clone(),
                Arranged::New(item) => Entry::made(item),
            };
            respaced.insert(position(spaced(rank)), entry);
        }

        Self(Held::Placed(respaced))
    }

    /// The items as a version's.
    fn placed(&mut self) -> &mut Ordered<Entry<T>> {
        if !matches!(self.0, Held::Placed(_)) {
            self.0 = Held::Placed(self.versioned());
        }
        // Reassigned above: rustc's borrow checker lends into the new variant only through a second match, where Polonius would take the call to itself after converting.
        match &mut self.0 {
            Held::Placed(placed) => placed,
            _ => unreachable!("a version above"),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Every item in order, each restored where it was not in hand.
    pub fn iter(&self) -> Iter<'_, T> {
        Iter {
            items: self,
            places: self.places(),
        }
    }

    /// The names the item at `place` declares, in the order it declares them, with nothing restored.
    pub fn names(&self, place: usize) -> Vec<Global> {
        match &self.0 {
            Held::Made(items) => items[place].declared_names(),
            Held::Stored(stored) => stored.outlines.names(place).to_vec(),
            Held::Placed(placed) => entry(placed, place).names(),
        }
    }

    /// The names the item at `place` reaches ([`Item::reaches`]), read off the item and by nobody's word: the item is restored where it was not in hand, and what it answered is remembered beside it. A unit made whole in this process, which holds its items as a vector, is asked each time.
    pub fn reached(&self, place: usize) -> Cow<'_, [Global]> {
        match &self.0 {
            Held::Made(items) => Cow::Owned(reached(&items[place])),
            Held::Stored(stored) => Cow::Borrowed(stored.reached(place)),
            Held::Placed(placed) => Cow::Borrowed(entry(placed, place).reached()),
        }
    }

    /// Each name the item at `place` declares with what it declares it as, in the order of [`Items::names`], with nothing restored.
    pub fn declared(&self, place: usize) -> Vec<(Global, Declared)> {
        match &self.0 {
            Held::Made(items) => items[place].declared(),
            Held::Stored(stored) => stored.outlines.declared(place),
            Held::Placed(placed) => entry(placed, place).declared(),
        }
    }

    /// What `name`, which `place` says these items hold, is declared as, with nothing restored: its member's kind, a made name's read off its item's names, among which it stands.
    pub fn declared_at(&self, name: &Global, place: Place) -> Declared {
        let declared = self.declared(place.item());
        let (_, declared) = match place {
            Place::Let(_) | Place::Foreign(_) => declared[0],
            Place::Member { member, .. } => declared[member as usize],
            Place::Made { .. } => *declared
                .iter()
                .find(|(held, _)| held == name)
                .expect("a made name is its item's"),
        };

        declared
    }

    /// The definition the item at `at` is.
    pub fn definition(&self, at: LetAt) -> &Definition<T> {
        self[at.item()].definition_at(at)
    }

    /// The group the item at `at` is.
    pub fn group(&self, at: GroupAt) -> &RecItem<T> {
        self[at.item()].group_at(at)
    }

    /// The `foreign` the item at `at` is.
    pub fn foreign(&self, at: ForeignAt) -> &Foreign<T> {
        self[at.item()].foreign_at(at)
    }

    /// Whether the item at `place` is a group, with nothing restored.
    pub fn is_group(&self, place: usize) -> bool {
        match &self.0 {
            Held::Made(items) => matches!(items[place], Item::Rec(_)),
            Held::Stored(stored) => stored.outlines.group(place),
            Held::Placed(placed) => entry(placed, place).is_group(),
        }
    }

    /// The items as a vector of their own, every one restored where the unit was stored.
    pub fn to_vec(&self) -> Vec<Item<T>> {
        self.iter().cloned().collect()
    }

    /// Every item in order, to change: a stored unit's are all restored first, as [`Items::push`] restores them.
    pub fn iter_mut(&mut self) -> std::slice::IterMut<'_, Item<T>> {
        self.made().iter_mut()
    }

    /// Add `item` after the others. A stored unit's declarations are all restored first: a unit that grows is one being made.
    pub fn push(&mut self, item: Item<T>) {
        self.made().push(item);
    }

    /// The items as a vector to change, every one restored where the unit was stored.
    fn made(&mut self) -> &mut Vec<Item<T>> {
        if !matches!(self.0, Held::Made(_)) {
            self.0 = Held::Made(self.iter().cloned().collect());
        }
        // Reassigned above: rustc's borrow checker lends into the new variant only through a second match, where Polonius would take the call to itself after converting.
        match &mut self.0 {
            Held::Made(items) => items,
            _ => unreachable!("made above"),
        }
    }
}

/// The position midway between `low` and the position after it in `placed`, or a version's spacing after `low` where none follows: `None` where no position lies between the two.
fn between<T: Shaped>(placed: &Ordered<Entry<T>>, low: i64) -> Option<i64> {
    let place = match placed.after(low) {
        Some((high, _)) => low + (high - low) / 2,
        None => low.checked_add(position(SPACING))?,
    };

    (place > low).then_some(place)
}

/// The place a version made of a unit that placed its items at their indices holds the item at `index` at: spaced apart, with room before the first.
fn spaced(index: usize) -> usize {
    (index + 1) * SPACING
}

/// A place as a version's position.
fn position(place: usize) -> i64 {
    i64::try_from(place).expect("a place is counted in an i64")
}

/// The place a version's position is.
fn place_of(position: i64) -> usize {
    usize::try_from(position).expect("a version's places are not negative")
}

/// The entry a version holds at `place`, which it must hold.
fn entry<T: Shaped>(placed: &Ordered<Entry<T>>, place: usize) -> &Entry<T> {
    placed
        .get(position(place))
        .expect("a place the version holds")
}

impl<T: Shaped> Default for Items<T> {
    fn default() -> Self {
        Self(Held::Made(Vec::new()))
    }
}

impl<T: Shaped> From<Vec<Item<T>>> for Items<T> {
    fn from(items: Vec<Item<T>>) -> Self {
        Self(Held::Made(items))
    }
}

/// Items added after the others, as [`Items::push`] adds one.
impl<T: Shaped> Extend<Item<T>> for Items<T> {
    fn extend<I: IntoIterator<Item = Item<T>>>(&mut self, items: I) {
        self.made().extend(items);
    }
}

impl<T: Shaped> FromIterator<Item<T>> for Items<T> {
    fn from_iter<I: IntoIterator<Item = Item<T>>>(items: I) -> Self {
        Self(Held::Made(items.into_iter().collect()))
    }
}

impl<T: Shaped> Index<usize> for Items<T> {
    type Output = Item<T>;

    fn index(&self, place: usize) -> &Item<T> {
        match &self.0 {
            Held::Made(items) => &items[place],
            Held::Stored(stored) => stored.item(place),
            Held::Placed(placed) => entry(placed, place).item(),
        }
    }
}

/// The item at a place, to change: a stored unit's are all restored first, as [`Items::push`] restores them.
impl<T: Shaped> IndexMut<usize> for Items<T> {
    fn index_mut(&mut self, place: usize) -> &mut Item<T> {
        &mut self.made()[place]
    }
}

/// The items by value, every one restored where the unit was stored.
impl<T: Shaped> IntoIterator for Items<T> {
    type Item = Item<T>;
    type IntoIter = std::vec::IntoIter<Item<T>>;

    fn into_iter(mut self) -> Self::IntoIter {
        std::mem::take(self.made()).into_iter()
    }
}

impl<'a, T: Shaped> IntoIterator for &'a Items<T> {
    type Item = &'a Item<T>;
    type IntoIter = Iter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

/// A unit's declarations in order ([`Items::iter`]), each restored as it is reached.
pub struct Iter<'a, T: Shaped = Term> {
    items: &'a Items<T>,
    places: ItemPlaces,
}

impl<'a, T: Shaped> Iterator for Iter<'a, T> {
    type Item = &'a Item<T>;

    fn next(&mut self) -> Option<&'a Item<T>> {
        self.places.next().map(|place| &self.items[place])
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        self.places.size_hint()
    }
}

impl<T: Shaped> DoubleEndedIterator for Iter<'_, T> {
    fn next_back(&mut self) -> Option<Self::Item> {
        self.places.next_back().map(|place| &self.items[place])
    }
}

impl<T: Shaped> ExactSizeIterator for Iter<'_, T> {}

/// Two units hold the same items where each place holds an equal one, however either came by them.
impl<T: Shaped> PartialEq for Items<T> {
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().eq(other.iter())
    }
}

/// The items in hand, and how many a stored unit has yet to read: printing a unit restores nothing.
impl<T: Shaped> fmt::Debug for Items<T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.0 {
            Held::Made(items) => items.fmt(formatter),
            Held::Placed(placed) => formatter
                .debug_map()
                .entries(placed.iter().map(|(place, entry)| (place, entry.item())))
                .finish(),
            Held::Stored(stored) => {
                let read = stored.cells.iter().filter_map(OnceCell::get);
                let unread = stored
                    .cells
                    .iter()
                    .filter(|cell| cell.get().is_none())
                    .count();

                formatter
                    .debug_struct("Items<T>")
                    .field("read", &read.collect::<Vec<_>>())
                    .field("unread", &unread)
                    .finish()
            }
        }
    }
}

/// A unit archived without its items: what each item declares, which is what every unit after it reads of it, its witnesses and its tests among it. A registry entry is an item, so it is read as one. An item is stored as a blob of its own, beside the unit, and read by whoever names it: a unit restored holds its items as parts not yet handed over ([`Items::parted`], [`Declarations::with_items`]).
pub struct Itemless;

/// A unit as [`Itemless`] archives it.
#[curios_archive::archived]
pub struct ItemlessModule {
    outlines: Outlines,
}

impl ItemlessModule {
    fn of<T: Shaped>(declarations: &Declarations<T>) -> Self {
        Self {
            outlines: Outlines::of(&declarations.items),
        }
    }

    fn declarations<T: Storable>(self) -> Result<Declarations<T>, String> {
        Ok(Declarations {
            items: Items::parted(self.outlines, Vec::new())?,
        })
    }
}

impl<T: Storable> Proxy<Declarations<T>> for Itemless {
    type Archivable = ItemlessModule;

    fn to_archivable(declarations: &Declarations<T>) -> impl Borrow<ItemlessModule> {
        ItemlessModule::of(declarations)
    }

    fn from_archivable(module: ItemlessModule) -> Result<Declarations<T>, String> {
        module.declarations()
    }
}

impl<T: Storable> Proxy<Rc<Declarations<T>>> for Itemless {
    type Archivable = ItemlessModule;

    fn to_archivable(declarations: &Rc<Declarations<T>>) -> impl Borrow<ItemlessModule> {
        ItemlessModule::of(declarations)
    }

    fn from_archivable(module: ItemlessModule) -> Result<Rc<Declarations<T>>, String> {
        module.declarations().map(Rc::new)
    }
}

/// The field adapter: `#[archived_with(WithoutItems)]`.
pub type WithoutItems = Via<Itemless>;

/// A unit's declarations archived as the vector they are: the ones in hand by reference, and a stored unit's each restored first.
pub struct ItemVector;

pub type AsVector = Via<ItemVector>;

impl<T: Shaped> Proxy<Items<T>> for ItemVector {
    type Archivable = Vec<Item<T>>;

    fn to_archivable(items: &Items<T>) -> impl Borrow<Vec<Item<T>>> {
        match &items.0 {
            Held::Made(items) => Cow::Borrowed(items),
            Held::Stored(_) | Held::Placed(_) => Cow::Owned(items.iter().cloned().collect()),
        }
    }

    fn from_archivable(items: Vec<Item<T>>) -> Result<Items<T>, String> {
        Ok(items.into())
    }
}
