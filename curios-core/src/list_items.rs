//! A list literal's items: a window of a buffer every rest read off it shares, as [`Binary`](curios_num::Binary) is a `Bytes` literal's.
//!
//! **A peel shares its rest.** A list is read from the front (`free_monoid`'s `Reading`), and each rest it hands back is a window of the same buffer, made without copying an item. What a node holding the items reads of them — their reach, newest local, flags and hash — is folded once a buffer for each suffix, so a rest reads its own off the fold rather than walking its items, and two windows of one buffer at one offset are equal without a read. A rest that reduction or a table meets again as a term costs the peel, not its length.
//!
//! **A literal whose items are their own weak-head forms by their shape is its own reduct** ([`settled`]). Reducing such an item hands the item back, so reduction's `List` arm keeps the window and [`weak_head_value`](crate::weak_head_value) takes the literal as a value: the term is the one reducing it would build, and nothing is admitted that was not. Whether a window's items are settled is read off one count a buffer. A literal with any other item has its items reduced where it is met, as before: a literal is call-by-value in its items, and one left as written would leave a reader the work it relies on reduction having done.
//!
//! Archived as its items alone, a vector of their own ([`ItemsAlone`]), as a literal was before it was a window.

use {
    crate::{Bound, Intrinsic, Nat, Shaped, Subterm, Term, value_former},
    curios_archive::{Proxy, Via},
    std::{
        borrow::Borrow,
        cell::OnceCell,
        fmt,
        hash::{DefaultHasher, Hash, Hasher},
        ops::Deref,
        rc::Rc,
    },
};

/// What a run of terms holds, folded: a list literal's items, or the children of a node, each fact one a node's scalars keep (`Scalars`).
#[derive(Clone, Copy, Debug, Default)]
pub struct Folded {
    pub reach: usize,
    pub newest_local: Option<u64>,
    pub has_metavar: bool,
    pub has_universe_meta: bool,
    pub has_universe_data: bool,
    pub has_universes: bool,
    pub states_proofs: bool,
}

impl Folded {
    /// `item` ahead of what `after` folds.
    pub(crate) fn ahead<T: Shaped>(item: &T, after: Folded) -> Folded {
        Folded {
            reach: Bound::reach(item).max(after.reach),
            newest_local: item.newest_local().max(after.newest_local),
            has_metavar: Bound::has_metavar(item) || after.has_metavar,
            has_universe_meta: Bound::has_universe_meta(item) || after.has_universe_meta,
            has_universe_data: item.has_universe_data() || after.has_universe_data,
            has_universes: item.has_universes() || after.has_universes,
            states_proofs: item.states_proofs() || after.states_proofs,
        }
    }

    /// What `items` hold, in whatever order they come: each fact is the most, or the either, of theirs.
    pub fn over<'a, T: Shaped + 'a>(items: impl IntoIterator<Item = &'a T>) -> Folded {
        items
            .into_iter()
            .fold(Folded::default(), |after, item| Folded::ahead(item, after))
    }
}

/// The items every window of one literal and of the rests read off it shares, with what is folded of them once.
struct Buffer<T> {
    items: Box<[T]>,
    /// The fold of each suffix, the one at `i` of the items from `i` on, and one past the end for none.
    suffixes: OnceCell<Box<[Folded]>>,
    /// The hash of each suffix, as `suffixes` folds the rest.
    hashes: OnceCell<Box<[u64]>>,
    /// How many of the items before each position are not their own weak-head form by their shape ([`settled`]), one past the end included.
    unsettled: OnceCell<Box<[u32]>>,
}

/// Whether `term` is its own weak-head form by its shape alone, under any scope and store: a former reduction leaves as it is ([`value_former`]), a literal of a carrier, a carrier's type, or a list literal of such items at such an element type.
pub fn settled(term: &Term) -> bool {
    match &**term {
        Subterm::Intrinsic(intrinsic) => match intrinsic {
            Intrinsic::Nat(Nat::Zero)
            | Intrinsic::Int(_)
            | Intrinsic::Byte(_)
            | Intrinsic::Flt(_)
            | Intrinsic::Bytes(_)
            | Intrinsic::BoolType
            | Intrinsic::NatType
            | Intrinsic::IntType
            | Intrinsic::ByteType
            | Intrinsic::FltType
            | Intrinsic::BytesType
            | Intrinsic::ListType(_) => true,
            Intrinsic::Nat(Nat::Succ(_, floor)) => {
                matches!(&**floor, Subterm::Intrinsic(Intrinsic::Nat(Nat::Zero)))
            }
            Intrinsic::List { element, items } => settled(element) && items.is_settled(),
            _ => false,
        },
        _ => value_former(term),
    }
}

impl ListItems<Term> {
    /// Whether every item of this window is its own weak-head form by its shape ([`settled`]): read off one count per buffer.
    pub fn is_settled(&self) -> bool {
        let counts = self.buffer.unsettled.get_or_init(|| {
            let mut counts = vec![0u32; self.buffer.items.len() + 1];
            for (at, item) in self.buffer.items.iter().enumerate() {
                counts[at + 1] = counts[at] + u32::from(!settled(item));
            }
            counts.into_boxed_slice()
        });
        counts[self.offset + self.length] == counts[self.offset]
    }
}

/// `item`'s hash ahead of the hash of what follows it.
fn hash_ahead<T: Hash>(item: &T, after: u64) -> u64 {
    let mut hasher = DefaultHasher::new();
    item.hash(&mut hasher);
    after.hash(&mut hasher);
    hasher.finish()
}

/// A list literal's items, `length` of them from `offset` on in a buffer shared with every window made of it — see the module documentation.
pub struct ListItems<T> {
    buffer: Rc<Buffer<T>>,
    offset: usize,
    length: usize,
}

impl<T> ListItems<T> {
    /// The items, in order.
    pub fn as_slice(&self) -> &[T] {
        &self.buffer.items[self.offset..self.offset + self.length]
    }

    /// The items from `start` on, sharing this buffer.
    pub fn from_start(&self, start: usize) -> Self {
        assert!(start <= self.length, "a window starts inside its items");
        Self {
            buffer: Rc::clone(&self.buffer),
            offset: self.offset + start,
            length: self.length - start,
        }
    }

    fn reaches_end(&self) -> bool {
        self.offset + self.length == self.buffer.items.len()
    }

    /// Whether this window's facts are read off its buffer's folds, already made: a window ending where the buffer does, once a window of it was folded.
    pub fn is_folded(&self) -> bool {
        self.reaches_end()
            && self.buffer.suffixes.get().is_some()
            && self.buffer.hashes.get().is_some()
    }
}

impl<T: Hash> ListItems<T> {
    fn folded_hash(&self) -> u64 {
        match self.reaches_end() {
            true => self.buffer.hashes.get_or_init(|| {
                let mut hashes = vec![0; self.buffer.items.len() + 1];
                for at in (0..self.buffer.items.len()).rev() {
                    hashes[at] = hash_ahead(&self.buffer.items[at], hashes[at + 1]);
                }
                hashes.into_boxed_slice()
            })[self.offset],
            false => self
                .as_slice()
                .iter()
                .rev()
                .fold(0, |after, item| hash_ahead(item, after)),
        }
    }
}

impl<T: Shaped> ListItems<T> {
    /// What these items hold, folded: once per buffer for a window ending where it does, and walked for any other.
    pub fn folded(&self) -> Folded {
        match self.reaches_end() {
            true => self.buffer.suffixes.get_or_init(|| {
                let mut suffixes = vec![Folded::default(); self.buffer.items.len() + 1];
                for at in (0..self.buffer.items.len()).rev() {
                    suffixes[at] = Folded::ahead(&self.buffer.items[at], suffixes[at + 1]);
                }
                suffixes.into_boxed_slice()
            })[self.offset],
            false => Folded::over(self.as_slice()),
        }
    }
}

impl<T> Deref for ListItems<T> {
    type Target = [T];

    fn deref(&self) -> &[T] {
        self.as_slice()
    }
}

impl<T> From<Vec<T>> for ListItems<T> {
    fn from(items: Vec<T>) -> Self {
        let length = items.len();
        Self {
            buffer: Rc::new(Buffer {
                items: items.into_boxed_slice(),
                suffixes: OnceCell::new(),
                hashes: OnceCell::new(),
                unsettled: OnceCell::new(),
            }),
            offset: 0,
            length,
        }
    }
}

impl<T> FromIterator<T> for ListItems<T> {
    fn from_iter<I: IntoIterator<Item = T>>(iter: I) -> Self {
        iter.into_iter().collect::<Vec<_>>().into()
    }
}

impl<'a, T> IntoIterator for &'a ListItems<T> {
    type Item = &'a T;
    type IntoIter = std::slice::Iter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        self.as_slice().iter()
    }
}

impl<T> Clone for ListItems<T> {
    fn clone(&self) -> Self {
        Self {
            buffer: Rc::clone(&self.buffer),
            offset: self.offset,
            length: self.length,
        }
    }
}

impl<T: fmt::Debug> fmt::Debug for ListItems<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.as_slice().fmt(f)
    }
}

/// Two windows of one buffer at one offset are the same items, equal without a read, as two of `Binary`'s are.
impl<T: PartialEq> PartialEq for ListItems<T> {
    fn eq(&self, other: &Self) -> bool {
        (Rc::ptr_eq(&self.buffer, &other.buffer)
            && self.offset == other.offset
            && self.length == other.length)
            || self.as_slice() == other.as_slice()
    }
}

impl<T: Eq> Eq for ListItems<T> {}

/// The fold of the items' hashes, so a window and a literal built of the same items hash alike, and a suffix window reads its fold rather than its items.
impl<T: Hash> Hash for ListItems<T> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.length.hash(state);
        self.folded_hash().hash(state);
    }
}

/// How [`ListItems`] are archived: as the window's items alone, a vector of their own, and read back as a buffer of them.
pub struct ItemsAlone;

/// The field adapter: `#[archived_with(InItemsAlone)]`.
pub type InItemsAlone = Via<ItemsAlone>;

impl<T: Clone> Proxy<ListItems<T>> for ItemsAlone {
    type Archivable = Vec<T>;

    fn to_archivable(value: &ListItems<T>) -> impl Borrow<Vec<T>> {
        value.as_slice().to_vec()
    }

    fn from_archivable(items: Vec<T>) -> Result<ListItems<T>, String> {
        Ok(items.into())
    }
}
