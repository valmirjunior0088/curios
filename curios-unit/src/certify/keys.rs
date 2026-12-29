//! The key of an item: the digest of the item and of all it reaches, by which a verdict on it is found again.
//!
//! # A key covers everything a judgment can read
//!
//! A judgment reads other items by name, and comes to a name through what its item reaches and through what that reaches in its turn. A key is the digest of the item, byte for byte as a unit stores it, and of what each name it reaches says ([`Keyed::said`]), which is taken the same way: so a key stands for the item and for everything beneath it, and where any of that moved the key is another. The certifier answers a judgment of nothing else (`curios_cert::Environment::reached`), so a name a key does not cover ends the walk where the item is first judged, and no verdict is kept over an edit to it.
//!
//! # What a name says to whoever reaches it
//!
//! A name whose body is handed to a judgment says its item's key. One whose body is handed to nobody, a proof's or a recursion's that is not shown to end, says what is answered of it, its type and scheme with what the certifier concluded, and what its type reaches: an edit to a proof moves no key but its own item's.
//!
//! **Names are written in the item as they are**, so two names of one item that say the same are told apart by whoever names one.
//!
//! **The two are digests of different things, and say which** ([`Of`]): the bytes a key is the digest of are never those of what a name with its body withheld says.

use {
    super::{Filed, Globals},
    curios_cert::{Environment, Signature, signature_alone},
    curios_common::{Digest, InKeyOrder, Records, Sorted},
    curios_core::{Declarations, Global, ItemRun, Items, Sharing},
    std::{
        cell::RefCell,
        collections::{BTreeSet, HashMap},
    },
};

/// What is held of a name a walk settled: the key of its item, and what the name says to whoever reaches it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Keyed {
    pub item: [u8; 32],
    pub said: [u8; 32],
}

/// What is held of each name of a unit, stored beside its certification for a walk over the unit, or over one that reads it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct KeyTable {
    #[archived_with(InKeyOrder)]
    pub by: Sorted<Global, Keyed>,
}

impl Records for KeyTable {
    fn restored(table: &[u8], _: &[curios_common::Blob]) -> Result<Self, String> {
        curios_archive::from_bytes::<KeyTable>(table)
    }
}

/// What a digest is taken of, the first of the bytes digested.
#[derive(Clone, Copy)]
enum Of {
    /// An item, by its identity.
    Item = 0,
    /// All that is answered of a name whose body is handed to nobody.
    Answer = 1,
}

/// What a name in scope says.
pub enum Said {
    /// The compiler's own: a constant of whoever judges, so its name says it whole.
    Fixed,
    Of([u8; 32]),
}

/// The keys of the module a walk goes through, as far as it has come.
pub struct Keys<'w> {
    globals: &'w Globals<'w>,
    baseline: Option<Filed<'w>>,
    /// What each name settled says.
    said: HashMap<Global, [u8; 32]>,
    /// The identity of each item asked after, by its place.
    identities: RefCell<HashMap<usize, Option<Digest>>>,
}

impl<'w> Keys<'w> {
    pub fn over(globals: &'w Globals<'w>, baseline: Option<Filed<'w>>) -> Self {
        Self {
            globals,
            baseline,
            said: HashMap::new(),
            identities: RefCell::default(),
        }
    }

    fn said(&self, name: &Global) -> Option<Said> {
        match self.said.get(name) {
            Some(said) => Some(Said::Of(*said)),
            None => self.globals.said(name),
        }
    }

    /// The identity of the item of `items` at `place`: the digest it was stored under, or that of its form consed alone ([`ItemRun::identity`]).
    fn identity(&self, items: &Items, place: usize) -> Option<Digest> {
        if let Some(stored) = items.part(place) {
            return Some(stored.digest);
        }

        *self
            .identities
            .borrow_mut()
            .entry(place)
            .or_insert_with(|| ItemRun::identity(&items[place]).ok())
    }

    /// The key of the item of `items` at `place`, which declares `own`. `None` where a name it reaches says nothing: one not settled that no unit in scope holds, or one of an item refused. So too of an item that will not archive, whose unit is refused with the reason where it is filed.
    pub fn of(&self, items: &Items, place: usize, own: &[Global]) -> Option<Digest> {
        let identity = self.identity(items, place)?;

        self.digest(Of::Item, &identity, own, &items.reached(place))
    }

    /// [`Keys::of`] the item as the walk has stated it.
    pub fn restated(&self, items: &Items, place: usize, own: &[Global]) -> Option<Digest> {
        let identity = ItemRun::identity(&items[place]).ok()?;

        self.digest(Of::Item, &identity, own, &items.reached(place))
    }

    /// The places of the items of `declarations` a walk over `baseline` expects to judge: each whose key is not the baseline's, a name of one so found whose body the baseline hands on being taken to have moved. An expectation: a proof made again may say something else, or an item what it did.
    pub fn expected(&self, declarations: &Declarations, baseline: Filed<'_>) -> BTreeSet<usize> {
        let mut said = Keys::over(self.globals, self.baseline);
        let mut expected = BTreeSet::new();
        for place in declarations.items.places() {
            let names = declarations.items.names(place);
            let key = said.of(&declarations.items, place, &names);
            if key.is_some_and(|key| said.stands(&names, &key)) {
                said.keep(&names);
                continue;
            }
            expected.insert(place);
            for name in &names {
                // What a proof or a loop says is taken to stand until it is judged.
                if let Some(keyed) = baseline.certification.keyed(name)
                    && keyed.said != keyed.item
                {
                    said.said.insert(*name, keyed.said);
                }
            }
        }

        expected
    }

    /// The digest of `held`, that of an item or of an answer as `of` says, and of what each of `reached` says but the names of `own`.
    ///
    /// Which names there are, and in which order, follows from what `held` is the digest of.
    fn digest(&self, of: Of, held: &Digest, own: &[Global], reached: &[Global]) -> Option<Digest> {
        let mut bytes = Vec::with_capacity(1 + 32 + 33 * reached.len());
        bytes.push(of as u8);
        bytes.extend_from_slice(held.as_bytes());
        for name in reached.iter().filter(|name| !own.contains(name)) {
            match self.said(name)? {
                Said::Fixed => bytes.push(0),
                Said::Of(said) => {
                    bytes.push(1);
                    bytes.extend_from_slice(&said);
                }
            }
        }

        Some(Digest::of(&bytes))
    }

    /// Whether the baseline's verdict on the item declaring `own` was reached under `key`, by what it holds of every name.
    pub fn stands(&self, own: &[Global], key: &Digest) -> bool {
        self.baseline.is_some_and(|baseline| {
            own.iter().all(|name| {
                baseline
                    .certification
                    .keyed(name)
                    .is_some_and(|keyed| keyed.item == *key.as_bytes())
            })
        })
    }

    /// Hold the names `own`, of an item whose verdict stands ([`Keys::stands`]), as saying what the baseline's record holds of them.
    pub fn keep(&mut self, own: &[Global]) {
        let baseline = self.baseline.expect("a verdict is kept over a baseline");
        for name in own {
            let keyed = baseline
                .certification
                .keyed(name)
                .expect("a verdict that stands was reached under a key held of every name");
            self.said.insert(*name, keyed.said);
        }
    }

    /// Hold `name`, one of the names `own` the item of `key` declares, as `lent` answers for it: what is filed of it. `None` where what is answered of it will not archive: it says nothing, and what reaches it has no key.
    pub fn settle(
        &mut self,
        own: &[Global],
        name: &Global,
        key: &Digest,
        lent: &dyn Environment,
    ) -> Option<Keyed> {
        let keyed = Keyed {
            item: *key.as_bytes(),
            said: *self.says(own, name, key, lent)?.as_bytes(),
        };
        self.said.insert(*name, keyed.said);

        Some(keyed)
    }

    /// What `name`, one of the names `own` the item of `key` declares, says to whoever reaches it: the key where its body is handed on, and otherwise the digest of all that is answered of it and of what its type reaches, but where that reaches its own item, which the key alone is taken of.
    fn says(
        &self,
        own: &[Global],
        name: &Global,
        key: &Digest,
        lent: &dyn Environment,
    ) -> Option<Digest> {
        let Some(signature) = signature_alone(lent, name) else {
            return Some(*key);
        };
        let reached = signature.type_.reaches().into_iter().collect::<Vec<_>>();
        if reached.iter().any(|reached| own.contains(reached)) {
            return Some(*key);
        }

        self.digest(Of::Answer, &answered(signature).ok()?, own, &reached)
    }
}

/// The digest of all that is answered of a name whose signature alone is ([`signature_alone`]).
///
/// Every field is decided on here: the answer is taken apart whole, so one it gains is no part of a digest unread.
fn answered(signature: Signature<'_>) -> Result<Digest, String> {
    let Signature {
        type_,
        universes,
        value_sort,
        // A name of no former, which holds none of these.
        family: _,
        record: _,
        polarities: _,
        variances: _,
        totality,
        applications,
    } = signature;

    curios_archive::to_bytes(&(
        (Sharing::new().share(type_), universes.clone()),
        (value_sort.cloned(), totality, applications.cloned()),
    ))
    .map(|bytes| Digest::of(&bytes))
}
