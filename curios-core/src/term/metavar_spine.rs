//! A metavariable's spine: what each binder it was born under stands for at one occurrence, in binding order — the delayed substitution its solution is read through ([`Metavar::spine`](super::Metavar)).
//!
//! **Persistent, and carrying its facts.** The entries are a persistent vector, shared between every occurrence born under one scope and with the scope that holds them, so a birth costs nothing more than the one before it and an entry added for a binder costs a logarithm of the scope. Beside the entries the spine keeps what a node derives from its children — the hash, the reach, the containment flags, the free names and the rank's summary, each entry counted once at its rank — so a node holding a spine derives its own without reading it, and two spines are told apart by their hashes before their entries.
//!
//! **The identity is known as such.** A spine a metavariable is born with names each of its birth binders as itself, and a reader that would apply or invert it reads it as the identity without walking it ([`MetavarSpine::is_identity`]). Any spine a walk rewrote, or one built from a list, is not known to be one, which is the cautious answer: it is read entry by entry.
//!
//! Entries stand at their ranks, so two spines of one length that hold the same terms are one spine, whatever built them.

#[cfg(test)]
mod tests;

use {
    super::{
        Bound, Free, Mention, Mentions, Names, Term,
        rank::{Ranked, SpineRanked},
    },
    curios_common::{Ordered, Sorted, Summary},
    std::{
        borrow::Borrow,
        fmt,
        hash::{Hash, Hasher},
    },
};

/// What a spine reads of an entry to keep the facts a node derives from its children without reading them, beside what [`Bound`] answers of any value: [`Term`] is one, and any term the shapes hold a metavariable over is another.
pub trait SpineEntry: Bound<Self> {
    /// The entry standing for `binder` itself: what a spine born under it holds at its rank.
    fn binder(binder: &Free) -> Self;

    /// The newest binder occurring free in the entry, by its index, or `None` where no local does.
    fn newest_local(&self) -> Option<u64>;

    /// The entry's structural hash, the one its `Hash` writes: what a spine's own hash sums, placed at each rank.
    fn hash_value(&self) -> u64;

    /// Whether a level or quality is held anywhere in the entry, a variable's or a constant's.
    fn has_universe_data(&self) -> bool;

    /// Whether an occurrence's instance is held anywhere in the entry.
    fn has_universes(&self) -> bool;

    /// Whether a recursive group occurs in the entry.
    fn has_group(&self) -> bool;

    /// The entry's rank summary.
    fn ranked(&self) -> &Ranked;
}

impl SpineEntry for Term {
    fn binder(binder: &Free) -> Self {
        Term::free_var(binder)
    }

    fn newest_local(&self) -> Option<u64> {
        Term::newest_local(self)
    }

    fn hash_value(&self) -> u64 {
        self.get_or_init_hash()
    }

    fn has_universe_data(&self) -> bool {
        Term::has_universe_data(self)
    }

    fn has_universes(&self) -> bool {
        Term::has_universes(self)
    }

    fn has_group(&self) -> bool {
        Term::has_group(self)
    }

    fn ranked(&self) -> &Ranked {
        Term::ranked(self)
    }
}

/// The deepest reach and the newest local of a run of a spine's entries, kept on each subtree of the entries: what the spine's own reach and newest local are, read off the whole, and what a rewrite reads to pass over a run whole ([`MetavarSpine::rewritten`]).
#[derive(Clone, Copy, Default)]
struct Reaches {
    reach: usize,
    newest_local: Option<u64>,
}

impl<T: SpineEntry> Summary<T> for Reaches {
    fn of(entry: &T) -> Self {
        Self {
            reach: entry.reach(),
            newest_local: entry.newest_local(),
        }
    }

    fn join(&self, other: &Self) -> Self {
        Self {
            reach: self.reach.max(other.reach),
            newest_local: self.newest_local.max(other.newest_local),
        }
    }
}

/// What a node reads of its children beside what [`Reaches`] keeps, kept for a spine's entries together: the hash of each entry at its rank, combined so an entry added or removed moves it by that entry alone, and how many entries hold each containment.
#[derive(Clone, Copy, Default)]
struct Facts {
    hash: u64,
    metavar: usize,
    transient: usize,
    universe_meta: usize,
    universe_data: usize,
    universes: usize,
    group: usize,
}

impl Facts {
    /// `entry`'s share of the facts at `rank`: one side of [`Facts::add`] and [`Facts::remove`].
    fn of<T: SpineEntry>(rank: i64, entry: &T) -> Self {
        Self {
            hash: placed_hash(rank, entry.hash_value()),
            metavar: usize::from(entry.has_metavar()),
            transient: usize::from(entry.has_transient()),
            universe_meta: usize::from(entry.has_universe_meta()),
            universe_data: usize::from(entry.has_universe_data()),
            universes: usize::from(entry.has_universes()),
            group: usize::from(entry.has_group()),
        }
    }

    fn add(&mut self, share: Self) {
        self.hash = self.hash.wrapping_add(share.hash);
        self.metavar += share.metavar;
        self.transient += share.transient;
        self.universe_meta += share.universe_meta;
        self.universe_data += share.universe_data;
        self.universes += share.universes;
        self.group += share.group;
    }

    /// Take `share` out.
    fn remove(&mut self, share: Self) {
        self.hash = self.hash.wrapping_sub(share.hash);
        self.metavar -= share.metavar;
        self.transient -= share.transient;
        self.universe_meta -= share.universe_meta;
        self.universe_data -= share.universe_data;
        self.universes -= share.universes;
        self.group -= share.group;
    }
}

/// An entry's hash mixed with its rank, so a spine's hash, a sum of these, tells two orders of one set of entries apart.
fn placed_hash(rank: i64, hash: u64) -> u64 {
    let mut mixed = hash ^ (rank as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    mixed = (mixed ^ (mixed >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
    mixed = (mixed ^ (mixed >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
    mixed ^ (mixed >> 31)
}

/// The free names a spine's entries hold: how many entries hold each, and the set of them, which a name enters with the first entry holding it and leaves with the last. Counted so that an entry taken out takes out only the names no other entry holds, as the containment counts beside it do.
#[derive(Clone)]
struct Held {
    counts: Sorted<Mention, u32>,
    names: Mentions,
}

impl Default for Held {
    fn default() -> Self {
        Self {
            counts: Sorted::new(),
            names: Mentions::empty(),
        }
    }
}

impl Held {
    fn add<T: SpineEntry>(&mut self, entry: &T) {
        for name in &entry.mentions() {
            match self.counts.get(name).copied() {
                Some(count) => self.counts.insert(*name, count + 1),
                None => {
                    self.counts.insert(*name, 1);
                    self.names.insert(*name);
                }
            }
        }
    }

    fn remove<T: SpineEntry>(&mut self, entry: &T) {
        for name in &entry.mentions() {
            match self.counts.get(name).copied() {
                Some(1) => {
                    self.counts.remove(name);
                    self.names.remove(name);
                }
                Some(count) => self.counts.insert(*name, count - 1),
                None => unreachable!("an entry taken out was counted where it was put in"),
            }
        }
    }
}

/// A metavariable's spine. See the module documentation.
#[derive(Clone)]
pub struct MetavarSpine<T = Term> {
    entries: Ordered<T, Reaches>,
    facts: Facts,
    held: Held,
    /// The rank's summary of the entries, each placed at its rank: what a metavariable's node is ranked by beside its own identity.
    ranked: SpineRanked,
    /// Whether each entry is known to be its own birth binder: so for the spine a metavariable is born with, and an empty one; not for one a walk rewrote or one built from a list.
    identity: bool,
}

impl<T: SpineEntry> Default for MetavarSpine<T> {
    fn default() -> Self {
        Self {
            entries: Ordered::default(),
            facts: Facts::default(),
            held: Held::default(),
            ranked: SpineRanked::default(),
            identity: false,
        }
    }
}

impl<T: SpineEntry> MetavarSpine<T> {
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    /// Whether every entry is known to be its own birth binder, so that applying the spine changes nothing and inverting it is the identity. False is the cautious answer for a spine nothing built as one.
    pub fn is_identity(&self) -> bool {
        self.identity
    }

    /// Whether the two are one version of one spine, and so hold the same entries, told without reading them.
    pub(crate) fn same_version(&self, other: &Self) -> bool {
        self.entries.same_version(&other.entries)
    }

    /// The version of the entries this is ([`Ordered::version`]): what a visit remembers its rewrite of a spine by, the metavariables born under one scope sharing one.
    pub(crate) fn version(&self) -> usize {
        self.entries.version()
    }

    /// The entries in binding order.
    pub fn iter(&self) -> impl Iterator<Item = &T> + Clone {
        self.entries.iter().map(|(_, entry)| entry)
    }

    /// The spine of no binder, which every reader takes as the identity.
    pub fn new() -> Self {
        Self {
            identity: true,
            ..Self::default()
        }
    }

    /// The identity over the binders `self` names, one more bound after them: what a scope keeps beside its locals, so a metavariable born under them takes it as it stands.
    pub fn bound(&mut self, binder: &Free) {
        self.push(T::binder(binder));
    }

    /// `entry` after every other. The identity stays one only where the entry is its own binder, which [`MetavarSpine::bound`] says.
    fn push(&mut self, entry: T) {
        let rank = self.entries.len() as i64;
        self.facts.add(Facts::of(rank, &entry));
        self.held.add(&entry);
        self.ranked.changed(rank, entry.ranked(), true);
        self.entries.insert(rank, entry);
    }

    /// The spine over `binders`, each standing for itself: the identity a metavariable is born with, built again where a reader has only its binders.
    pub fn identity_over<'a>(binders: impl IntoIterator<Item = &'a Free>) -> Self {
        let mut spine = Self::new();
        for binder in binders {
            spine.bound(binder);
        }
        spine
    }

    /// The spine with each entry replaced by what `visit` makes of it, or `None` where it makes nothing new of any: a walk keeps a spine it leaves alone, identity and all. A run of entries whose deepest reach and newest local `passes` holds is passed over unvisited, so a capture of the binders just opened reads the entries that hold them and not the whole scope the metavariable was born in.
    pub(crate) fn rewritten(
        &self,
        passes: impl Fn(usize, Option<u64>) -> bool,
        mut visit: impl FnMut(&T) -> Option<T>,
    ) -> Option<Self> {
        let mut replaced = Vec::new();
        let entries = self.entries.rewritten_where(
            |reaches| passes(reaches.reach, reaches.newest_local),
            |rank, entry| {
                let new = visit(entry)?;
                replaced.push((rank, entry.clone(), new.clone()));
                Some(new)
            },
        )?;
        let mut spine = Self {
            entries,
            facts: self.facts,
            held: self.held.clone(),
            ranked: self.ranked.clone(),
            identity: false,
        };
        for (rank, old, new) in replaced {
            spine.facts.remove(Facts::of(rank, &old));
            spine.facts.add(Facts::of(rank, &new));
            spine.held.remove(&old);
            spine.held.add(&new);
            spine.ranked.changed(rank, old.ranked(), false);
            spine.ranked.changed(rank, new.ranked(), true);
        }

        Some(spine)
    }

    /// The rank's summary of the entries, kept as the spine is built and rewritten: what a metavariable's node is ranked by, read without reading an entry.
    pub(crate) fn ranked(&self) -> &Ranked {
        self.ranked.ranked()
    }

    pub(crate) fn reach(&self) -> usize {
        self.entries.summary().map_or(0, |reaches| reaches.reach)
    }

    /// The newest binder an entry holds free, by its index.
    pub(crate) fn newest_local(&self) -> Option<u64> {
        self.entries
            .summary()
            .and_then(|reaches| reaches.newest_local)
    }

    /// The free names its entries hold, kept as the spine is built and rewritten: a metavariable's free variables, read without reading an entry.
    pub fn mentions(&self) -> Mentions {
        self.held.names.clone()
    }

    /// Whether an entry holds any of `names` free: none does where every one is a local newer than the newest local an entry holds, and otherwise the spine's names answer.
    pub fn mentions_any(&self, names: &Names) -> bool {
        if names.is_empty() {
            return false;
        }
        if let Some(oldest) = names.oldest_local()
            && self.newest_local().is_none_or(|newest| newest < oldest)
        {
            return false;
        }
        self.held.names.holds_any(names)
    }

    /// Whether an entry holds a metavariable: what a walk looking for metavariables asks before it reads the spine, and passes over it where none does.
    pub fn has_metavar(&self) -> bool {
        self.facts.metavar > 0
    }

    pub(crate) fn has_transient(&self) -> bool {
        self.facts.transient > 0
    }

    pub(crate) fn has_universe_meta(&self) -> bool {
        self.facts.universe_meta > 0
    }

    pub(crate) fn has_universe_data(&self) -> bool {
        self.facts.universe_data > 0
    }

    pub(crate) fn has_universes(&self) -> bool {
        self.facts.universes > 0
    }

    pub(crate) fn has_group(&self) -> bool {
        self.facts.group > 0
    }
}

impl<T: SpineEntry> From<Vec<T>> for MetavarSpine<T> {
    /// A spine of `entries`, which nothing says is an identity unless it is empty.
    fn from(entries: Vec<T>) -> Self {
        let mut spine = Self::new();
        spine.identity = entries.is_empty();
        for entry in entries {
            spine.push(entry);
        }
        spine
    }
}

impl<T: SpineEntry> PartialEq for MetavarSpine<T> {
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len()
            && self.facts.hash == other.facts.hash
            && (self.same_version(other) || self.iter().eq(other.iter()))
    }
}

impl<T: SpineEntry> Eq for MetavarSpine<T> {}

impl<T: SpineEntry> Hash for MetavarSpine<T> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        state.write_usize(self.len());
        state.write_u64(self.facts.hash);
    }
}

impl<T: SpineEntry> fmt::Debug for MetavarSpine<T> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_list().entries(self.iter()).finish()
    }
}

/// A spine archived as its entries in binding order beside whether it is known to be the identity.
pub struct SpineEntries;

pub type AsSpineEntries = curios_archive::Via<SpineEntries>;

impl<T: SpineEntry> curios_archive::Proxy<MetavarSpine<T>> for SpineEntries {
    type Archivable = (Vec<T>, bool);

    fn to_archivable(spine: &MetavarSpine<T>) -> impl Borrow<(Vec<T>, bool)> {
        (spine.iter().cloned().collect(), spine.identity)
    }

    fn from_archivable((entries, identity): (Vec<T>, bool)) -> Result<MetavarSpine<T>, String> {
        let mut spine = MetavarSpine::from(entries);
        spine.identity = identity;

        Ok(spine)
    }
}
