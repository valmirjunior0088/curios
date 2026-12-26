//! A declaration finished ahead of the walk: what it crosses from one thread to another as, what a helper makes, and how the walk takes it.
//!
//! **The walk stays the authority.** It asks for each declaration as it does alone, and where it is about to make one it asks the shelf first ([`Demand::claim`]), and makes it itself where a helper has not finished it, until one does. What a helper finished is taken where everything it read stands here as it stood there; whatever a helper did not finish — a refusal, a goal, a cycle, an obligation broken — the walk makes as if no helper had tried, so every report is its own.
//!
//! **A helper elaborates in a context of its own and shares nothing.** What it reads of another declaration it takes from the shelf as the walk does, and what it finishes it leaves there as bytes ([`Crossing`]). A read of a declaration that has not finished voids its attempt, as it voids the walk's, and the declaration waits on the shelf behind what it needed.
//!
//! **The prover's vocabulary is finished before anything is made with it on offer.** The walk lets helpers take the vocabulary and what it reads, and every other declaration only once it has offered the lemmas ([`Demand::offer`]).
//!
//! **Over a baseline the walk alone decides what is kept.** It puts each on the shelf in the bytes the baseline holds it in, finished as one it made is, and asks for each it is to make as it finds that out. So a helper knows nothing of a baseline, and makes no declaration the walk may yet keep.

use {
    super::{Cycle, Demand, Held, ItemStamp, Outcome, Standing, Void, registers},
    crate::{
        Answered, Claim, Claimed, Concluded, Context, HeldTrace, Prospect, Question, Shelf,
        TraceRecord, TraceTable, Traced,
    },
    curios_common::{Blob, strongly_connected},
    curios_core::{Declarations, Definitions, Global, Item, Trace},
    curios_surface::Lowered,
    curios_tracing::{profile, sample},
    std::{
        collections::{BTreeMap, BTreeSet, HashMap},
        fmt,
        rc::Rc,
        sync::{
            Arc,
            atomic::{AtomicBool, Ordering},
        },
    },
};

/// How much a declaration taken from the shelf wrote there, a sample a declaration.
pub const DEMAND_TAKEN: &str = "demand::taken";

/// An attempt of the walk's that a helper's overtook, a sample an attempt.
pub const DEMAND_OVERTAKEN: &str = "demand::overtaken";

/// What is said of bytes this process wrote and will not read back.
const WRITTEN: &str = "a finished declaration is read back as it was written";

/// A finished declaration as it crosses from one thread to another, whether this compile made it or the walk keeps it from a baseline: bytes, and the declarations it rests on, each by the first name it declares, since a walk and its helpers number their items apart.
#[derive(Debug)]
pub struct Crossing {
    /// The declarations it is, in written order: itself, and every member of its recursion where it is one.
    members: Vec<Global>,
    /// Its elaborated item, with the positions this compile gave it where it made it.
    item: Blob,
    /// What it asked and what elaboration concluded of it, a run of one entry ([`TraceTable::run`]).
    record: Vec<u8>,
    /// The declarations of its unit its elaborated items name: what whoever publishes it publishes with it.
    reached: BTreeSet<Global>,
    /// The declarations of its unit it waited for ([`Question::awaited`]).
    asked: BTreeSet<Global>,
}

/// What the walk over a unit's declarations and its helpers share: the shelf of its declarations, and whether the walk has offered the unit's lemmas.
///
/// **A recursion its declarations' texts show is one task.** Declarations whose lowered items reach one another are one recursion whatever they turn out to read, so a helper ties them and makes them as one. A cycle closed through a witness no text shows: its tasks wait for each other, no helper is handed one of them, and the walk ties them and leaves the recursion here for them all.
#[derive(Debug)]
pub struct Ahead {
    shelf: Shelf<Crossing>,
    /// The tasks each task's lowered items reach.
    needs: Vec<BTreeSet<usize>>,
    /// The declarations of each task, each by its first name, in written order.
    members: Vec<Vec<Global>>,
    /// The task each declaration is made by, by its first name.
    tasks: HashMap<Global, usize>,
    offered: AtomicBool,
}

impl Ahead {
    /// The declarations `definitions`' items make, each task known to need the ones its lowered items reach: over a baseline, of those `undecided` holds, since the walk makes no other.
    pub(super) fn of(
        definitions: &Definitions<Lowered>,
        declarations: &Declarations,
        undecided: Option<&BTreeSet<usize>>,
    ) -> Self {
        let reached = definitions
            .items
            .places()
            .map(|place| {
                let reached = match undecided {
                    Some(undecided) if !undecided.contains(&place) => BTreeSet::new(),
                    _ => definitions.items[place]
                        .reaches()
                        .into_iter()
                        .filter_map(|name| declarations.declaration(&name))
                        .collect(),
                };

                (place, reached)
            })
            .collect::<BTreeMap<_, _>>();
        let mut components = strongly_connected(reached.keys().copied(), |place| {
            reached[&place].iter().copied()
        });
        // A helper is handed the first task that waits for nothing, and so the one written first.
        components.sort_unstable();
        let task_of = components
            .iter()
            .enumerate()
            .flat_map(|(task, members)| members.iter().map(move |member| (*member, task)))
            .collect::<HashMap<_, _>>();
        let needs = components
            .iter()
            .enumerate()
            .map(|(task, members)| {
                members
                    .iter()
                    .flat_map(|member| &reached[member])
                    .map(|place| task_of[place])
                    .filter(|needed| *needed != task)
                    .collect()
            })
            .collect::<Vec<_>>();
        let first = |place: &usize| definitions.items.names(*place)[0];
        let members = components
            .iter()
            .map(|members| members.iter().map(first).collect())
            .collect();
        let tasks = task_of
            .iter()
            .map(|(place, task)| (first(place), *task))
            .collect();

        Self {
            shelf: Shelf::new(needs.iter().cloned()),
            needs,
            members,
            tasks,
            offered: AtomicBool::new(false),
        }
    }

    /// Let helpers take `declarations`, each once what it needs is finished.
    pub(super) fn ask(&self, declarations: impl IntoIterator<Item = Global>) {
        self.shelf
            .ask(declarations.into_iter().map(|first| self.tasks[&first]));
    }

    /// Let helpers take `declarations` and everything their lowered items reach.
    fn ask_through(&self, declarations: impl IntoIterator<Item = Global>) {
        let mut asked = BTreeSet::new();
        let mut pending = declarations
            .into_iter()
            .map(|first| self.tasks[&first])
            .collect::<Vec<_>>();
        while let Some(task) = pending.pop() {
            if asked.insert(task) {
                pending.extend(&self.needs[task]);
            }
        }
        self.shelf.ask(asked);
    }

    /// How `declaration` stands for a walk choosing what to come to next.
    pub(super) fn prospect(&self, declaration: &Global) -> Prospect {
        self.shelf.prospect(self.tasks[declaration])
    }

    /// What `declaration` was finished as, with its recursion where it is of one.
    fn finished(&self, declaration: &Global) -> Option<Arc<Crossing>> {
        self.shelf.finished(self.tasks[declaration])
    }

    /// Hold the declarations of `crossing` as finished by the walk, each of their tasks.
    fn settle(&self, crossing: Crossing) {
        let crossing = Arc::new(crossing);
        let tasks = crossing
            .members
            .iter()
            .map(|member| self.tasks[member])
            .collect::<BTreeSet<_>>();
        for task in tasks {
            if let Claim::Yours(claimed) = self.shelf.claim(task) {
                claimed.finish(Arc::clone(&crossing));
            }
        }
    }

    /// Send every helper home. The host's, where the walk has ended, however it ended.
    pub fn close(&self) {
        self.shelf.close();
    }
}

/// What starts a walk's helpers, asked each time the walk is about to make a declaration: told how many it has made and how many it knows it is to make, those among them, and handed what makes the shelf they share, it answers with that shelf once they are beside it.
type Joining<'a> = &'a dyn Fn(usize, usize, &dyn Fn() -> Ahead) -> Option<Arc<Ahead>>;

/// A walk's helpers as the walk knows them. Whether any starts, and when, is their host's to decide, and no part of what the walk concludes.
#[derive(Clone, Copy)]
pub struct Helping<'a> {
    pub joining: Joining<'a>,
}

impl fmt::Debug for Helping<'_> {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.debug_struct("Helping").finish_non_exhaustive()
    }
}

/// What the walk is to do about a declaration it was about to make.
pub(super) enum Asked<'a> {
    /// Nothing: a helper finished it, and the walk holds it.
    Taken,
    /// Make it, and leave it on the shelf where this holds a claim to it: one for each task of a recursion a cycle through a witness closed.
    Make(Vec<Claimed<'a, Crossing>>),
}

impl Crossing {
    fn record(&self) -> HeldTrace {
        let (_, trace, concluded, _) = TraceTable::read(&self.record)
            .expect(WRITTEN)
            .pop()
            .expect("a declaration crosses with its record");

        Rc::new(TraceRecord::new(Traced::new(trace, concluded)))
    }
}

impl<'a> Demand<'a> {
    /// The shelf the walk shares with its helpers, asked for where it is about to make a declaration: `None` while there is none beside it. As they join, it is told of everything the walk has finished, and what they may take.
    ///
    /// **Over a baseline they join once the unit's lemmas are on offer.** Until then the walk is finding which declarations the prover's vocabulary still reads, by asking what each read, and what it has yet to ask of may be kept.
    pub(super) fn joined(&mut self, context: &Context) -> Option<Arc<Ahead>> {
        if self.ahead.is_some() {
            return self.ahead.clone();
        }
        let helping = self.helping?;
        if self.over.is_some() && !context.offers_lemmas() {
            return None;
        }
        let undecided = self.over.map(|_| {
            self.held
                .iter()
                .filter(|(_, held)| held.standing != Standing::Finished)
                .flat_map(|(leader, _)| self.recursions.members(*leader))
                .collect::<BTreeSet<_>>()
        });
        // Over a baseline what the walk holds is what the edit could reach, most of which it may keep.
        let (made, of) = match self.over {
            None => (self.done, self.holds),
            Some(_) => {
                let made = |held: &&Held| held.moved && held.standing == Standing::Finished;
                (
                    self.held.values().filter(made).count(),
                    self.held.values().filter(|held| held.moved).count(),
                )
            }
        };
        let ahead = (helping.joining)(made, of, &|| {
            Ahead::of(self.definitions, self.declarations, undecided.as_ref())
        })?;

        profile!("demand::joined");
        // What the walk does not hold is kept.
        if let Some(over) = self.over {
            let items = &over.baseline.items;
            for place in items.places() {
                if let Some(leader) = self.recursions.owner(&items.names(place)[0])
                    && !self.held.contains_key(&leader)
                {
                    self.shelve(context, &ahead, leader);
                }
            }
        }
        let finished = self
            .held
            .iter()
            .filter(|(_, held)| held.standing == Standing::Finished)
            .map(|(leader, _)| *leader)
            .collect::<Vec<_>>();
        for leader in finished {
            self.shelve(context, &ahead, leader);
        }
        self.ahead = Some(Arc::clone(&ahead));
        match context.offers_lemmas() {
            true => self.offer(),
            false => ahead.ask_through(self.firsts(&self.vocabulary)),
        }

        self.ahead.clone()
    }

    /// Put the declaration led by `leader`, which the walk has finished, on the shelf as it stands, and after it each that waited only for it: as the baseline holds it where it is kept, and as it was made where it is one to hand over, published, holding no goal and breaking no obligation. The walk elaborates over a declaration that holds a goal, which never crosses, so what reads one is the walk's as well.
    ///
    /// **One goes up once everything it rests on has**, so whoever publishes it has all it names. That may be later than the walk finished it: a declaration kept is decided by what it asked, and may name one it asked nothing of.
    pub(super) fn shelve(&mut self, context: &Context, ahead: &Ahead, leader: usize) {
        let mut pending = vec![leader];
        while let Some(leader) = pending.pop() {
            let members = self.written_members(leader);
            // One a helper finished is there already.
            if ahead.finished(&members[0]).is_none() {
                match self.crossing(context, ahead, leader) {
                    Ok(crossing) => ahead.settle(crossing),
                    Err(resting) => {
                        if let Some(on) = resting {
                            self.resting.entry(on).or_default().push(leader);
                        }
                        continue;
                    }
                }
            }
            for member in members {
                pending.extend(self.resting.remove(&member).into_iter().flatten());
            }
        }
    }

    /// The declaration led by `leader`, which the walk has finished, as it crosses on `ahead`. `Err` is one that does not, with what it rests on that has not finished there, where that is why.
    fn crossing(
        &self,
        context: &Context,
        ahead: &Ahead,
        leader: usize,
    ) -> Result<Crossing, Option<Global>> {
        let first = self.recursions.names(leader)[0];
        if let Some(over) = self.over
            && self.held.get(&leader).is_none_or(|held| held.kept)
        {
            const HELD: &str = "a declaration kept is the baseline's";
            let place = over.places.place(&first).expect(HELD).item();
            let item = || match over.baseline.items.part(place) {
                Some(stored) => stored.clone(),
                None => written(&over.baseline.items[place]),
            };
            let reach = over.traces.order().reach(&first).expect(HELD);
            let record = over.traces.held(&first).expect(HELD);

            return self
                .crossed(
                    ahead,
                    leader,
                    item,
                    reach.names.iter().copied(),
                    (record, record.concluded()),
                )
                .map_err(Some);
        }
        let (item, record) = self
            .survivors
            .unbroken(&first)
            .zip(self.traces.held(&first))
            .ok_or(None)?;

        self.made(context, ahead, leader, item, (record, record.concluded()))
            .map_err(Some)
    }

    /// The unit's lemmas are on offer, so the helpers beside the walk, where any are, take every declaration it is to make. They are sent home where one of the prover's vocabulary did not cross, since a helper would then be without a lemma the walk's own reports speak of.
    pub(super) fn offer(&mut self) {
        let Some(ahead) = self.ahead.clone() else {
            return;
        };
        if self
            .firsts(&self.vocabulary)
            .any(|first| ahead.finished(&first).is_none())
        {
            ahead.close();
            self.ahead = None;
            self.helping = None;
            return;
        }
        ahead.offered.store(true, Ordering::Release);
        let made = match self.over {
            None => self.in_written_order(),
            Some(_) => self
                .held
                .iter()
                .filter(|(_, held)| held.moved && held.standing != Standing::Finished)
                .flat_map(|(leader, _)| self.recursions.members(*leader))
                .collect(),
        };
        ahead.ask(self.firsts(&made));
    }

    /// The first name each of `declarations` declares: what the walk and its helpers know a declaration by between them.
    pub(super) fn firsts<'d>(
        &'d self,
        declarations: impl IntoIterator<Item = &'d usize> + 'd,
    ) -> impl Iterator<Item = Global> + 'd {
        declarations
            .into_iter()
            .map(|declaration| self.definitions.items.names(*declaration)[0])
    }

    /// The declarations of the recursion `leader` leads, each by its first name, in written order: itself where it stands alone.
    fn written_members(&self, leader: usize) -> Vec<Global> {
        let mut members = self.recursions.members(leader);
        members.sort_unstable();

        self.firsts(&members).collect()
    }

    /// Ask the shelf for `declaration`, which the walk is about to make: for each task of it where it is a recursion no text shows, none of which a helper finishes, since each waits for the others.
    pub(super) fn claim<'s>(
        &mut self,
        context: &mut Context,
        ahead: Option<&'s Ahead>,
        declaration: usize,
    ) -> Result<Asked<'s>, Cycle> {
        let Some(ahead) = ahead else {
            return Ok(Asked::Make(Vec::new()));
        };
        let members = self.written_members(declaration);
        let tasks = members
            .iter()
            .map(|member| ahead.tasks[member])
            .collect::<BTreeSet<_>>();
        let mut claims = Vec::new();
        for task in tasks {
            match ahead.shelf.claim(task) {
                Claim::Yours(claimed) => claims.push(claimed),
                Claim::Finished(crossing) => {
                    assert_eq!(
                        members, crossing.members,
                        "a recursion is finished whole or not at all"
                    );
                    if self.taken(context, declaration, &crossing)? {
                        return Ok(Asked::Taken);
                    }
                }
            }
        }

        Ok(Asked::Make(claims))
    }

    /// Hold `declaration` as a helper finished it, after every declaration it waited for: whether it stands here. It does not where one of them was refused, or where a witness it declares would not register ([`registers`]), which the walk refuses.
    fn taken(
        &mut self,
        context: &mut Context,
        declaration: usize,
        crossing: &Crossing,
    ) -> Result<bool, Cycle> {
        let mut refused = false;
        for owner in self.declaring(crossing.asked.union(&crossing.reached)) {
            self.finished_with(context, owner, Some(declaration))?;
            refused |= self
                .recursions
                .names(owner)
                .iter()
                .any(|name| self.poison.holds(name));
        }
        let names = self.recursions.names(declaration);
        if refused || !registers(context, &names) {
            return Ok(false);
        }

        profile!("demand::take");
        sample!(DEMAND_TAKEN, crossing.item.bytes.as_slice().len());
        let item = (self.reader)(&crossing.item).expect(WRITTEN);
        let record = crossing.record();
        context.publish_crossed(&item, &record.concluded().classified);
        self.publisher().publish_formers(context, item.reaches());
        self.compare(context, &item);
        self.survivors
            .keep(ItemStamp(declaration), item, Vec::new());
        self.file(&names, record);

        Ok(true)
    }

    /// `declaration`, which this compile elaborated to `item`, as it crosses on `ahead`.
    fn made(
        &self,
        context: &Context,
        ahead: &Ahead,
        declaration: usize,
        item: &Item,
        record: (&Trace<Question, Answered>, &Concluded),
    ) -> Result<Crossing, Global> {
        let item = context.carrying(item.clone());

        self.crossed(
            ahead,
            declaration,
            || written(&item),
            item.reaches(),
            record,
        )
    }

    /// `declaration` as it crosses on `ahead`: its `item`, which reaches the names `reached`, with what it asked and what elaboration concluded of it. `Err` is a declaration it rests on that is not finished there.
    fn crossed(
        &self,
        ahead: &Ahead,
        declaration: usize,
        item: impl FnOnce() -> Blob,
        reached: impl IntoIterator<Item = Global>,
        (trace, concluded): (&Trace<Question, Answered>, &Concluded),
    ) -> Result<Crossing, Global> {
        profile!("demand::cross");
        let members = self.written_members(declaration);
        let others = |names: Vec<Global>| {
            self.firsts(&self.declaring(&names))
                .filter(|owner| !members.contains(owner))
                .collect::<BTreeSet<_>>()
        };
        let reached = others(reached.into_iter().collect());
        let asked = others(asked_about(trace));
        if let Some(owner) = reached
            .union(&asked)
            .find(|owner| ahead.finished(owner).is_none())
        {
            return Err(*owner);
        }
        let first = self.recursions.names(declaration)[0];

        Ok(Crossing {
            record: TraceTable::run([(&first, trace, concluded, None)])
                .expect("a finished declaration's record is written as a unit's is"),
            item: item(),
            members,
            reached,
            asked,
        })
    }

    /// Make what the shelf hands out, one declaration after another, until the walk closes it.
    pub fn help(&mut self, context: &mut Context, vocabulary: &BTreeSet<Global>, ahead: &Ahead) {
        while let Some(claimed) = ahead.shelf.next() {
            if ahead.offered.load(Ordering::Acquire) && !context.offers_lemmas() {
                let vocabulary = self.firsts(&self.declaring(vocabulary)).collect::<Vec<_>>();
                self.publish_finished(context, ahead, vocabulary);
                context.offer_lemmas();
            }
            self.make_ahead(context, ahead, claimed);
        }
    }

    /// Make the task `claimed`, and leave it on the shelf: finished, behind what it turned out to need, or to the walk, which refuses several that can be no recursion.
    ///
    /// **A witness is made ahead only where it would register** ([`registers`]). The second at a key is the walk's to refuse, and made here before the first it would answer whoever asks this helper at the key, and what they are finished as would name it.
    fn make_ahead(&mut self, context: &mut Context, ahead: &Ahead, claimed: Claimed<'_, Crossing>) {
        let members = self.placed(&ahead.members[claimed.task()]);
        let declared = members
            .iter()
            .flat_map(|member| self.definitions.items.names(*member))
            .collect::<Vec<_>>();
        if !self.recursions.joinable(&members) || !registers(context, &declared) {
            return;
        }
        let declaration = self.led(&members);
        self.publish_finished(
            context,
            ahead,
            claimed
                .needed()
                .into_iter()
                .map(|need| ahead.members[need][0]),
        );
        loop {
            // The shelf was closed: the walk has no use for what would be made here.
            let Some(overtaken) = claimed.overtaken() else {
                return;
            };
            context.race(Some(overtaken));
            let stood = self.stood(context, declaration);
            context.race(None);
            let needed = match stood {
                Ok(stood) => {
                    let crossing = match &stood.outcome {
                        Outcome::Kept(item, obligations) if obligations.is_empty() => self
                            .made(
                                context,
                                ahead,
                                declaration,
                                item,
                                (&stood.trace, &stood.concluded),
                            )
                            .ok(),
                        Outcome::Kept(..)
                        | Outcome::Held { .. }
                        | Outcome::Refused(_)
                        | Outcome::Withheld => None,
                    };
                    match crossing {
                        Some(crossing) => {
                            self.stands_finished(context, declaration);
                            claimed.finish(Arc::new(crossing));
                        }
                        // The walk's to make and to report: what this attempt wrote goes, and nothing here reads the declaration again.
                        None => stood.mark.void(
                            context,
                            self.definitions,
                            &self.recursions.names(declaration),
                        ),
                    }
                    return;
                }
                Err(Void::Needs(needed)) => needed.first,
                // The walk finished it meanwhile, which stands, or has ended.
                Err(Void::Overtaken) => return,
            };
            let needed = self
                .firsts(&self.declaring([&needed]))
                .next()
                .expect("an attempt needs what its unit declares");
            if ahead.finished(&needed).is_none() {
                claimed.needs([ahead.tasks[&needed]]);
                // The vocabulary reads it, so it is asked for with the vocabulary. After the offer the walk has asked for all it is to make.
                if !context.offers_lemmas() {
                    ahead.ask_through([needed]);
                }
                return;
            }
            self.publish_finished(context, ahead, [needed]);
        }
    }

    /// Publish each of `declarations`, finished on the shelf, in a helper's context, with every declaration its elaborated item names: a published term names only declarations in hand.
    fn publish_finished(
        &mut self,
        context: &mut Context,
        ahead: &Ahead,
        declarations: impl IntoIterator<Item = Global>,
    ) {
        let mut pending = declarations.into_iter().collect::<Vec<_>>();
        while let Some(declaration) = pending.pop() {
            let placed = self.placed(&[declaration])[0];
            if self.standing(self.recursions.leader(placed)) == Standing::Finished {
                continue;
            }
            profile!("demand::publish_finished");
            let crossing = ahead
                .finished(&declaration)
                .expect("a finished declaration names finished ones");
            let leader = self.led(&self.placed(&crossing.members));
            let item = (self.reader)(&crossing.item).expect(WRITTEN);
            context.publish_crossed(&item, &crossing.record().concluded().classified);
            self.stands_finished(context, leader);
            pending.extend(&crossing.reached);
        }
    }

    /// Where the unit's items here declare each of `firsts`, in their order.
    fn placed(&self, firsts: &[Global]) -> Vec<usize> {
        firsts
            .iter()
            .map(|first| {
                self.declarations
                    .declaration(first)
                    .expect("a walk and its helpers hold the same unit")
            })
            .collect()
    }

    /// What a helper asks for `members` by, tied into the recursion they are where they are several.
    fn led(&mut self, members: &[usize]) -> usize {
        if let [alone] = members {
            return *alone;
        }
        for member in members {
            self.held.remove(member);
        }
        let leader = self.recursions.tie(members);
        self.hold(leader);

        leader
    }

    /// Note that the declaration led by `leader` is finished, and published in a helper's context.
    fn stands_finished(&mut self, context: &mut Context, leader: usize) {
        self.held_mut(leader).standing = Standing::Finished;
        context.finish(&self.recursions.names(leader));
    }
}

/// `item` alone, as the bytes it crosses as.
fn written(item: &Item) -> Blob {
    let written = curios_archive::to_bytes(item)
        .expect("a finished item is written as a unit's is")
        .to_vec();

    Blob::of(written)
}

/// What tells the walk that a helper finished what it holds `claims` to: nothing for a recursion of several tasks, of which no helper finishes one.
pub(super) fn overtaken(claims: &[Claimed<'_, Crossing>]) -> Option<Arc<AtomicBool>> {
    match claims {
        [claimed] => claimed.overtaken(),
        [] | [_, _, ..] => None,
    }
}

/// The names whose declarations a declaration that asked `trace` waited for.
fn asked_about(trace: &Trace<Question, Answered>) -> Vec<Global> {
    trace
        .asked()
        .iter()
        .filter_map(|(question, answered)| question.awaited(answered).copied())
        .collect()
}
