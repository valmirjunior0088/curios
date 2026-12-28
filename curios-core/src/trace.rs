//! What a task asked of what it read, in the order it asked: the record its result is reused by.
//!
//! What one task made of one input — a declaration's lowered form of its text, its elaboration of that form — is the same result again where its input is the same and everything it asked is answered as it was. A [`Trace`] holds the second half: each question with the answer it was given. What a question is belongs to the stage that asks it, so the type is generic over both and knows one rule.
//!
//! **A record is completed where it is filed.** A unit holds what a task read as a [`TaskRecord`], shared with every version of the unit that keeps it. A cabinet's filing completes it with what the task was made from and what it made, and a completed record is named as a candidate by the facet it is, that input and its own bytes (`curios_common::candidate_name`), which is how a later compile of the same input finds it. What a task read, what completes it and how it is stored are its stage's to say ([`Task`]); what a record is, is said once.
//!
//! **A record is read back one way.** Each stage writes its records as the members of runs, in a table of its own ([`Task::read`], [`Task::member`]). How a unit's own come back out of the blobs it stores ([`TaskRecord::stored`]), and which of a cabinet's a later compile may ask whether they stand ([`TaskRecord::candidate`]), is one rule for every stage; whether one stands is the stage's to judge.
//!
//! **What a read of another unit stands on is one table.** A record holds no answer for a part of a declaration, the declaration being the one to hold it, and of a declaration its unit does not hold what the read stands on is the digest the part had: an [`Abroad`], keyed by the question each stage asks a part with.
//!
//! **Records are read backwards by one map.** What an edit reaches is found from the edit, by who read what moved, and never by asking every task whether it was reached. A stage's index of that is its own, since what it reads and who reads it are, and each of its maps is a [`ReadersOf`].
//!
//! **What an edit reaches is one walk.** The items a walk over a baseline asks again are found alike by the certifier and by erasure, a [`Visited`]: seeded with what the stage's own comparison of its input and its baseline says moved, and closed over the stage's own readers.

use {
    crate::{Global, Items, Places},
    curios_common::{
        Blob, Candidates, Digest, Facet, InKeyOrder, Persistent, Sorted, candidate_name,
    },
    std::{
        cell::OnceCell,
        collections::{BTreeMap, BTreeSet, HashMap, hash_map::Entry},
        hash::Hash,
        ops::Deref,
        rc::Rc,
    },
};

/// The questions one task put to what it read, each with its answer, in the order they were asked.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Trace<Q, A> {
    asked: Vec<(Q, A)>,
}

impl<Q, A> Default for Trace<Q, A> {
    fn default() -> Self {
        Self { asked: Vec::new() }
    }
}

impl<Q, A> Trace<Q, A> {
    /// Record that `question` was answered `answer`, after everything recorded so far.
    pub fn record(&mut self, question: Q, answer: A) {
        self.asked.push((question, answer));
    }

    /// How many questions were asked.
    pub fn len(&self) -> usize {
        self.asked.len()
    }

    /// Whether nothing was asked.
    pub fn is_empty(&self) -> bool {
        self.asked.is_empty()
    }

    /// Each question with its answer, in the order they were asked.
    pub fn asked(&self) -> &[(Q, A)] {
        &self.asked
    }

    /// Whether every question is `answered` as it was, asked again in the order it was made: the first that is not ends the asking, since what was asked after it was asked of an answer that no longer stands.
    pub fn stands(&self, mut answered: impl FnMut(&Q, &A) -> bool) -> bool {
        self.asked
            .iter()
            .all(|(question, answer)| answered(question, answer))
    }
}

/// A task's record as a run holds it: the name of the task, what it read, and what a filing completed it with.
pub type TaskEntry<R> = (Global, R, Option<<R as Task>::Made>);

/// What a stage's task read, as a [`TaskRecord`] holds it: the facet of a compile its record is, what a filing completes the record with, and what a record is stored as and read back from.
pub trait Task: Sized {
    /// What a filing completes the record with: what the task was made from, and what it made.
    type Made;

    /// The facet a candidate made of the record is named under.
    const FACET: Facet;

    /// The kind a pack's entry names for a member of a run of the task's records ([`curios_common::Member`]).
    const KIND: u8;

    /// The identity of what `made` was made from.
    fn input(made: &Self::Made) -> &Digest;

    /// The run a record of the task at `name` is stored as, complete with `made` or not yet.
    fn run(&self, name: &Global, made: Option<&Self::Made>) -> Result<Vec<u8>, String>;

    /// The records the run `bytes` holds, in their order. `Err` is bytes that hold no run of them.
    fn read(bytes: &[u8]) -> Result<Vec<TaskEntry<Self>>, String>;

    /// The record the run `bytes` holds as its member `member`, no other of the run restored.
    fn member(bytes: &[u8], member: u32) -> Result<TaskEntry<Self>, String>;

    /// Whether `made` holds a digest for each part this read and no more, so the two are asked side by side with neither cut short.
    fn fits(&self, made: &Self::Made) -> bool;
}

/// One task's record as a unit holds it: what the task read, and once a filing completed it, what it was made from and made. Shared with every version that keeps it, beside the digest it is stored under.
#[derive(Debug)]
pub struct TaskRecord<R: Task> {
    read: R,
    /// What a filing completed it with: unset until one did, `None` where nothing completes it.
    made: OnceCell<Option<R::Made>>,
    /// The digest it is stored under, kept once it is complete: what a record not yet completed is stored under moves where a filing completes it.
    digest: OnceCell<Digest>,
}

impl<R: Task> TaskRecord<R> {
    /// The record of a task that read `read`, which no filing has completed.
    pub fn new(read: R) -> Self {
        Self {
            read,
            made: OnceCell::new(),
            digest: OnceCell::new(),
        }
    }

    /// The record a cabinet held under `digest`: complete where it was filed with `made`, and otherwise left for a filing to complete.
    pub fn restored(read: R, made: Option<R::Made>, digest: Digest) -> Self {
        let record = Self::new(read);
        if let Some(made) = made {
            let _ = record.made.set(Some(made));
            let _ = record.digest.set(digest);
        }

        record
    }

    /// The records `entries` store, each a member of a run, restored beside the name of its task and in their order. A run several lie in is read once. `Err` is a blob that is no member of a run of them, or a member named twice.
    pub fn stored(entries: &[Blob]) -> Result<Vec<(Global, Rc<Self>)>, String> {
        let mut runs = HashMap::<(usize, usize), Vec<Option<TaskEntry<R>>>>::new();
        let mut records = Vec::with_capacity(entries.len());
        for blob in entries {
            let member = blob
                .member
                .ok_or("a task's record is stored as a member of a run")?;
            let bytes = blob.bytes.as_slice();
            let run = match runs.entry((bytes.as_ptr() as usize, bytes.len())) {
                Entry::Occupied(held) => held.into_mut(),
                Entry::Vacant(unread) => {
                    unread.insert(R::read(bytes)?.into_iter().map(Some).collect())
                }
            };
            let (name, read, made) = usize::try_from(member.index)
                .ok()
                .and_then(|index| run.get_mut(index))
                .and_then(Option::take)
                .ok_or_else(|| {
                    format!("a run of records holds no member {} to read", member.index)
                })?;
            records.push((name, Rc::new(Self::restored(read, made, blob.digest))));
        }

        Ok(records)
    }

    /// The record `blob` holds beside the name of its task, where it is a completed one of a task made from `input`: what a later compile of that input may ask whether it stands. `None` for a blob of another kind, one that does not read back, and one whose completion does not fit what was read ([`Task::fits`]).
    pub fn candidate(blob: &Blob, input: &Digest) -> Option<(Global, Rc<Self>)> {
        let member = blob.member.filter(|member| member.kind == R::KIND)?;
        let (name, read, made) = R::member(blob.bytes.as_slice(), member.index).ok()?;
        let made = made.filter(|made| R::input(made) == input && read.fits(made))?;

        Some((name, Rc::new(Self::restored(read, Some(made), blob.digest))))
    }

    /// The completed records of the task at `name` made from `input` that `candidates` holds, each with the digest it is stored under: what a walk looks among before it runs the task.
    pub fn found(candidates: &dyn Candidates, input: &Digest, name: &Global) -> Vec<Rc<Self>> {
        candidates
            .candidates(R::FACET, input)
            .iter()
            .filter_map(|blob| Self::candidate(blob, input))
            .filter(|(named, _)| named == name)
            .map(|(_, record)| record)
            .collect()
    }

    /// What the task was made from and made, where a filing completed the record with it.
    pub fn made(&self) -> Option<&R::Made> {
        self.made.get()?.as_ref()
    }

    /// Whether a filing has completed the record, with what the task made or with nothing.
    pub fn completed(&self) -> bool {
        self.made.get().is_some()
    }

    /// Complete the record with `made`, where nothing has: the record of every version that holds it. `None` is a record nothing completes.
    pub fn complete(&self, made: Option<R::Made>) {
        let _ = self.made.set(made);
    }

    /// The digest a cabinet names this record of the task at `name` by: where it is complete, the candidate's name, which a cabinet finds it among the records filed for its input by ([`candidate_name`]), and otherwise the digest of its run alone.
    pub fn digest(&self, name: &Global) -> Result<Digest, String> {
        if let Some(digest) = self.digest.get() {
            return Ok(*digest);
        }
        let run = self.read.run(name, self.made())?;
        let digest = match self.made() {
            Some(made) => candidate_name(R::FACET, R::input(made), &run),
            None => Digest::of(&run),
        };
        if self.completed() {
            let _ = self.digest.set(digest);
        }

        Ok(digest)
    }
}

/// A record reads as what its task read.
impl<R: Task> Deref for TaskRecord<R> {
    type Target = R;

    fn deref(&self) -> &R {
        &self.read
    }
}

/// Two records are one where they say the same was read: what completed them is a function of that and of the unit.
impl<R: Task + PartialEq> PartialEq for TaskRecord<R> {
    fn eq(&self, other: &Self) -> bool {
        self.read == other.read
    }
}

impl<R: Task + Eq> Eq for TaskRecord<R> {}

/// Who read what, of a stage's records read backwards: under each key, an entry for each reader of it.
///
/// **Looked up, never walked.** The map is persistent and keyed by hash, so its order follows the process, and what reads it asks after one key at a time. An index made over a baseline's shares everything but the keys whose readers moved.
#[derive(Debug, Clone)]
pub struct ReadersOf<K, E> {
    by: Persistent<K, Vec<E>>,
}

impl<K, E> Default for ReadersOf<K, E> {
    fn default() -> Self {
        Self {
            by: Persistent::default(),
        }
    }
}

impl<K: Hash + Eq + Clone, E: Clone> ReadersOf<K, E> {
    /// The map of `edges`, each a key with a reader's entry under it, the entries of a key in the order they come.
    pub fn of(edges: impl IntoIterator<Item = (K, E)>) -> Self
    where
        K: Ord,
    {
        // Gathered whole first, so each key's list is built once and not copied at every reader a persistent insert would add.
        let mut gathered = BTreeMap::<K, Vec<E>>::new();
        for (key, entry) in edges {
            gathered.entry(key).or_default().push(entry);
        }
        let mut readers = Self::default();
        for (key, entries) in gathered {
            readers.by.insert(key, entries);
        }

        readers
    }

    /// The entries under `key`, one for each reader of it.
    pub fn of_key(&self, key: &K) -> &[E] {
        self.by.get(key).map_or(&[], Vec::as_slice)
    }

    /// Whether anything read `key`.
    pub fn holds(&self, key: &K) -> bool {
        self.by.contains_key(key)
    }

    /// Every key something read, each once, in no stated order.
    pub fn keys(&self) -> impl Iterator<Item = &K> {
        self.by.iter().map(|(key, _)| key)
    }

    /// Replace one reader's entries: under each key of `earlier`, what it read before, those `its` holds of are taken out, and the key with them where none is left; then each entry of `now`, what it reads, is put under its key.
    pub fn replace(
        &mut self,
        earlier: impl IntoIterator<Item = K>,
        its: impl Fn(&E) -> bool,
        now: impl IntoIterator<Item = (K, E)>,
    ) {
        for key in earlier {
            let Some(held) = self.by.get(&key) else {
                continue;
            };
            let kept = held
                .iter()
                .filter(|entry| !its(entry))
                .cloned()
                .collect::<Vec<_>>();
            match kept.is_empty() {
                true => {
                    self.by.remove(&key);
                }
                false => self.by.insert(key, kept),
            }
        }
        for (key, entry) in now {
            let mut held = self.by.get(&key).cloned().unwrap_or_default();
            held.push(entry);
            self.by.insert(key, held);
        }
    }
}

/// The places of a module's items an edit could have reached, found from the edit by who read what moved: the items a walk over a baseline asks again, every other keeping what the baseline holds of it unasked, nothing it read having moved.
///
/// **Seeded alike by the certifier and by erasure, and closed over each one's own readers.** A stage hands the walk what moved, in any order: each item its input holds otherwise than its baseline's, by its own comparison of the two ([`Visited::visit`]); each name the baseline declared and the module does not ([`Visited::lose`]); and each reader of a part of another unit that moved, visited as an item is. The walk finds for itself a declaration stored ahead of one it read ([`Visited::visit_ahead`]), and [`Visited::close`] visits every reader of a name handed on, and every reader of what those declare, by the index the stage reads its records backwards with.
///
/// **A place visited has handed its names on.** No place is held here that has not: an item a stage walks for a reason of its own, one it holds at another place than its baseline did, is the stage's to hold beside this, so an item reached through a reader is never passed over for being walked already.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Visited {
    places: BTreeSet<usize>,
    /// The names whose readers are still to be visited: those the items visited declare, and those lost.
    frontier: Vec<Global>,
}

impl Visited {
    /// The walk that visits `places` and nothing they reach: a choice of items, and no edit's reach.
    pub fn of(places: BTreeSet<usize>) -> Self {
        Self {
            places,
            frontier: Vec::new(),
        }
    }

    /// Visit the item `items` holds at `place`, and hand on each name it declares, whose readers [`Visited::close`] visits: nothing where the place is visited already.
    pub fn visit(&mut self, items: &Items, place: usize) {
        if self.places.insert(place) {
            self.frontier.extend(items.names(place));
        }
    }

    /// Hand on `name`, one the baseline declared and the module does not: its readers are visited.
    pub fn lose(&mut self, name: Global) {
        self.frontier.push(name);
    }

    /// Visit each of `places` whose item is stored ahead of a declaration it read: `read` is what the baseline's record of a name read, and `held` where the module holds each name. A walk in the module's order adopts nothing of such an item, what it read being unsettled in its turn.
    pub fn visit_ahead<R: IntoIterator<Item = Global>>(
        &mut self,
        items: &Items,
        held: &Places,
        places: impl IntoIterator<Item = usize>,
        read: impl Fn(&Global) -> R,
    ) {
        for place in places {
            let ahead = items.names(place).iter().any(|name| {
                read(name)
                    .into_iter()
                    .any(|read| held.place(&read).is_some_and(|at| at.item() > place))
            });
            if ahead {
                self.visit(items, place);
            }
        }
    }

    /// Visit every reader of a name handed on, and every reader of the names those declare, until none is left: `readers` is who read a name, by the stage's index, and `held` where the module holds each.
    pub fn close<R: IntoIterator<Item = Global>>(
        &mut self,
        items: &Items,
        held: &Places,
        readers: impl Fn(&Global) -> R,
    ) {
        while let Some(name) = self.frontier.pop() {
            for reader in readers(&name) {
                if let Some(place) = held.place(&reader) {
                    self.visit(items, place.item());
                }
            }
        }
    }

    /// Whether the item at `place` is visited.
    pub fn holds(&self, place: usize) -> bool {
        self.places.contains(&place)
    }

    /// The places visited, in the order the module stores them.
    pub fn places(&self) -> impl Iterator<Item = usize> + '_ {
        self.places.iter().copied()
    }

    /// The names the items visited declare, as `items` holds them.
    pub fn names<'a>(&'a self, items: &'a Items) -> impl Iterator<Item = Global> + 'a {
        self.places.iter().flat_map(|place| items.names(*place))
    }
}

/// What a walk read of declarations its unit does not hold, another unit's or no one's: each part asked of one, by the question its stage asks it with, beside the digest the part had, none where the name declared no such part.
///
/// **What a read of another unit stands on.** A record holds no answer for a part, the declaration being the one to hold it: of a declaration of the unit that is the baseline's own, and of one of another unit it is this digest. A walk over a baseline asks nothing of a unit that is the one the baseline was made after, and of any other asks each part again by what it digests to now.
///
/// **One table for a unit**, every task of one walk having read one scope: a part is digested once however many tasks asked it, and the table is read back in the order of its questions, so one made by reading every record and one kept by the changes of a walk over a baseline are one table.
#[derive(Debug, Clone, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Abroad<Q> {
    #[archived_with(InKeyOrder)]
    read: Sorted<Q, Option<String>>,
}

impl<Q> Default for Abroad<Q> {
    fn default() -> Self {
        Self {
            read: Sorted::default(),
        }
    }
}

impl<Q: Ord + Hash + Clone> Abroad<Q> {
    /// The digest recorded of the part `question` asks: `None` where nothing asked it, `Some(None)` where the name declared no such part.
    pub fn digest(&self, question: &Q) -> Option<&Option<String>> {
        self.read.get(question)
    }

    /// Record `digest` as what the part `question` asks had, in place of what was recorded of it.
    pub fn record(&mut self, question: Q, digest: Option<String>) {
        self.read.insert(question, digest);
    }

    /// Take out what was recorded of the part `question` asks: no task reads it now.
    pub fn forget(&mut self, question: &Q) {
        self.read.remove(question);
    }

    /// This table as a walk revises it that made again or dropped some of the tasks it was read off, the table of every other standing: each part of `read`, one a task made again reads now, recorded, digested again where nothing was recorded of it or its unit `moved`, and forgotten where it will not digest; each part of `dropped`, one a task made again or dropped read before, forgotten where nothing is `read_now` of it; and each part of `declared`, one the unit holds itself now, forgotten.
    pub fn revised<E>(
        &self,
        read: impl IntoIterator<Item = Q>,
        dropped: impl IntoIterator<Item = Q>,
        declared: impl IntoIterator<Item = Q>,
        moved: impl Fn(&Q) -> bool,
        digest: impl Fn(&Q) -> Result<Option<String>, E>,
        read_now: impl Fn(&Q) -> bool,
    ) -> Self {
        let mut revised = self.clone();
        for part in read {
            if revised.digest(&part).is_some() && !moved(&part) {
                continue;
            }
            match digest(&part) {
                Ok(digest) => revised.record(part, digest),
                Err(_) => revised.forget(&part),
            }
        }
        for part in dropped {
            if !read_now(&part) {
                revised.forget(&part);
            }
        }
        for part in declared {
            revised.forget(&part);
        }

        revised
    }
}
