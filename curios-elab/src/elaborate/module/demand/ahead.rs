//! A declaration finished ahead of the walk: what it crosses from one thread to another as, what a helper makes, and how the walk takes it.
//!
//! **The walk stays the authority.** It asks for each declaration as it does alone, and where it is about to make one it asks the shelf first ([`Demand::claim`]), and makes it itself where a helper has not finished it, until one does. What a helper finished is taken where everything it read stands here as it stood there; whatever a helper did not finish — a refusal, a goal, a cycle, an obligation broken — the walk makes as if no helper had tried, so every report is its own.
//!
//! **A helper elaborates in a context of its own and shares nothing.** What it reads of another declaration it takes from the shelf as the walk does, and what it finishes it leaves there as bytes ([`Crossing`]). A read of a declaration that has not finished voids its attempt, as it voids the walk's, and the declaration waits on the shelf behind what it needed.
//!
//! **The prover's vocabulary is finished before anything is made with it on offer.** The walk lets helpers take the vocabulary and what it reads, and every other declaration only once it has offered the lemmas ([`Ahead::offer`]).

use {
    super::{Cycle, Demand, ItemStamp, Outcome, Standing, Stood, Void, registers},
    crate::{
        Answered, Claim, Claimed, Context, HeldTrace, Question, Shelf, TraceRecord, TraceTable,
        Traced, Walked,
    },
    curios_common::strongly_connected,
    curios_core::{Declarations, Definitions, Global, Item, Trace},
    curios_surface::Lowered,
    curios_tracing::{profile, sample},
    std::{
        collections::BTreeSet,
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

/// A finished declaration as it crosses from one thread to another: bytes, and the places of the declarations it rests on.
#[derive(Debug)]
pub struct Crossing {
    /// The declarations it is, in written order: itself, and every member of its recursion where it is one.
    members: Vec<usize>,
    /// Its elaborated item, with its positions.
    item: Vec<u8>,
    /// What it asked and what elaboration concluded of it, a run of one entry ([`TraceTable::run`]).
    record: Vec<u8>,
    /// The declarations of its unit its elaborated items name: what whoever publishes it publishes with it.
    reached: BTreeSet<usize>,
    /// The declarations of its unit it waited for ([`Question::awaited`]).
    asked: BTreeSet<usize>,
}

/// What the walk over a unit's declarations and its helpers share: the shelf of its declarations, and whether the walk has offered the unit's lemmas.
///
/// **A recursion its declarations' texts show is one task.** Declarations whose lowered items reach one another are one recursion whatever they turn out to read, so a helper ties them and makes them as one. A cycle closed through a witness no text shows: its tasks wait for each other, no helper is handed one of them, and the walk ties them and leaves the recursion here for them all.
#[derive(Debug)]
pub struct Ahead {
    shelf: Shelf<Crossing>,
    /// The declarations of each task, in written order.
    members: Vec<Vec<usize>>,
    /// The task each declaration is made by, by its place.
    tasks: Vec<usize>,
    offered: AtomicBool,
}

impl Ahead {
    /// The declarations `definitions`' items make, each task known to need the ones its lowered items reach.
    pub fn of(definitions: &Definitions<Lowered>, declarations: &Declarations) -> Self {
        let reached = definitions
            .items
            .places()
            .map(|place| {
                definitions.items[place]
                    .reaches()
                    .into_iter()
                    .filter_map(|name| declarations.declaration(&name))
                    .collect::<BTreeSet<_>>()
            })
            .collect::<Vec<_>>();
        let mut members =
            strongly_connected(0..reached.len(), |place| reached[place].iter().copied());
        // A helper is handed the first task that waits for nothing, and so the one written first.
        members.sort_unstable();
        let mut tasks = vec![0; reached.len()];
        for (task, members) in members.iter().enumerate() {
            for member in members {
                tasks[*member] = task;
            }
        }
        let needs = members
            .iter()
            .enumerate()
            .map(|(task, members)| {
                members
                    .iter()
                    .flat_map(|member| &reached[*member])
                    .map(|place| tasks[*place])
                    .filter(|needed| *needed != task)
                    .collect()
            })
            .collect::<Vec<_>>();

        Self {
            shelf: Shelf::new(needs),
            members,
            tasks,
            offered: AtomicBool::new(false),
        }
    }

    /// Let helpers take `declarations`, and everything they need.
    fn ask(&self, declarations: impl IntoIterator<Item = usize>) {
        self.shelf
            .ask(declarations.into_iter().map(|place| self.tasks[place]));
    }

    /// What `declaration` was finished as, with its recursion where it is of one.
    fn finished(&self, declaration: usize) -> Option<Arc<Crossing>> {
        self.shelf.finished(self.tasks[declaration])
    }

    /// Let helpers take the prover's `vocabulary`, and everything it needs, with no lemma of the unit on offer.
    pub(super) fn begin(&self, vocabulary: impl IntoIterator<Item = usize>) {
        self.ask(vocabulary);
    }

    /// The walk has offered the unit's lemmas, so helpers take every declaration: none where one of `vocabulary` was not finished, since a helper would then be without a lemma the walk's own reports speak of.
    pub(super) fn offer(
        &self,
        vocabulary: impl IntoIterator<Item = usize>,
        every: impl IntoIterator<Item = usize>,
    ) {
        if vocabulary
            .into_iter()
            .any(|declaration| self.finished(declaration).is_none())
        {
            return self.close();
        }
        self.offered.store(true, Ordering::Release);
        self.ask(every);
    }

    /// Send every helper home. The host's, where the walk has ended, however it ended.
    pub fn close(&self) {
        self.shelf.close();
    }
}

/// A walk's helpers as the walk knows them. Whether any starts, and when, is their host's to decide, and no part of what the walk concludes.
#[derive(Clone, Copy)]
pub struct Helping<'a> {
    pub ahead: &'a Ahead,
    /// Told how far the walk has come each time it is about to make a declaration.
    pub making: &'a dyn Fn(Walked<'_>),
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
    fn item(&self) -> Item {
        curios_archive::from_bytes::<Item>(&self.item).expect(WRITTEN)
    }

    fn record(&self) -> HeldTrace {
        let (_, trace, concluded, _) = TraceTable::read(&self.record)
            .expect(WRITTEN)
            .pop()
            .expect("a declaration crosses with its record");

        Rc::new(TraceRecord::new(Traced::new(trace, concluded)))
    }
}

impl<'a> Demand<'a> {
    /// Ask the shelf for `declaration`, which the walk is about to make: for each task of it where it is a recursion no text shows, none of which a helper finishes, since each waits for the others.
    pub(super) fn claim(
        &mut self,
        context: &mut Context,
        declaration: usize,
    ) -> Result<Asked<'a>, Cycle> {
        let Some(Helping { ahead, making }) = self.helping else {
            return Ok(Asked::Make(Vec::new()));
        };
        making(self.walked(Some(&self.recursions.names(declaration)[0])));

        let members = self
            .recursions
            .members(declaration)
            .into_iter()
            .collect::<BTreeSet<_>>();
        let tasks = members
            .iter()
            .map(|member| ahead.tasks[*member])
            .collect::<BTreeSet<_>>();
        let mut claims = Vec::new();
        for task in tasks {
            match ahead.shelf.claim(task) {
                Claim::Yours(claimed) => claims.push(claimed),
                Claim::Finished(crossing) => {
                    assert!(
                        members.iter().eq(&crossing.members),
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
        for owner in crossing.asked.union(&crossing.reached) {
            self.finished_with(context, *owner, Some(declaration))?;
            refused |= self
                .recursions
                .names(*owner)
                .iter()
                .any(|name| self.poison.holds(name));
        }
        let names = self.recursions.names(declaration);
        if refused || !registers(context, &names) {
            return Ok(false);
        }

        profile!("demand::take");
        sample!(DEMAND_TAKEN, crossing.item.len());
        let (item, record) = (crossing.item(), crossing.record());
        context.publish_crossed(&item, &record.concluded().classified);
        self.survivors
            .keep(ItemStamp(declaration), item, Vec::new());
        self.file(&names, record);

        Ok(true)
    }

    /// Leave what `stood` of `declaration` on the shelf by the walk's `claims` to it, where it is one to hand over. A claim it makes nothing of tells helpers that the declaration is the walk's.
    pub(super) fn hand_over(
        &self,
        context: &Context,
        declaration: usize,
        claims: Vec<Claimed<'a, Crossing>>,
        stood: &Stood,
    ) {
        if let Some(Helping { ahead, .. }) = self.helping
            && !claims.is_empty()
            && let Some(crossing) = self.crossing(context, ahead, declaration, stood)
        {
            let crossing = Arc::new(crossing);
            for claimed in claims {
                claimed.finish(Arc::clone(&crossing));
            }
        }
    }

    /// `declaration` as it crosses on `ahead`, where it is one to hand over: published, holding no goal and breaking no obligation, and everything it rests on finished there too. The walk elaborates over a declaration that holds a goal, which never crosses, so what reads one never does.
    fn crossing(
        &self,
        context: &Context,
        ahead: &Ahead,
        declaration: usize,
        stood: &Stood,
    ) -> Option<Crossing> {
        profile!("demand::cross");
        let item = match &stood.outcome {
            Outcome::Kept(item, obligations) if obligations.is_empty() => {
                context.carrying(item.clone())
            }
            Outcome::Kept(..) | Outcome::Held { .. } | Outcome::Refused(_) | Outcome::Withheld => {
                return None;
            }
        };
        let mut members = self.recursions.members(declaration);
        members.sort_unstable();
        let others = |names: Vec<Global>| {
            let mut others = self.declaring(&names);
            others.retain(|owner| !members.contains(owner));
            others
        };
        let reached = others(item.reaches().into_iter().collect());
        let asked = others(asked_about(&stood.trace));
        if reached
            .union(&asked)
            .any(|owner| ahead.finished(*owner).is_none())
        {
            return None;
        }
        let first = self.recursions.names(declaration)[0];

        Some(Crossing {
            record: TraceTable::run([(&first, &stood.trace, &stood.concluded, None)])
                .expect("a finished declaration's record is written as a unit's is"),
            item: curios_archive::to_bytes(&item)
                .expect("a finished item is written as a unit's is")
                .to_vec(),
            members,
            reached,
            asked,
        })
    }

    /// Make what the shelf hands out, one declaration after another, until the walk closes it.
    pub fn help(&mut self, context: &mut Context, vocabulary: &BTreeSet<Global>, ahead: &Ahead) {
        while let Some(claimed) = ahead.shelf.next() {
            if ahead.offered.load(Ordering::Acquire) && !context.offers_lemmas() {
                for declaration in self.declaring(vocabulary) {
                    self.publish_finished(context, ahead, declaration);
                }
                context.offer_lemmas();
            }
            self.make_ahead(context, ahead, claimed);
        }
    }

    /// Make the task `claimed`, and leave it on the shelf: finished, behind what it turned out to need, or to the walk, which refuses several that can be no recursion.
    ///
    /// **A witness is made ahead only where it would register** ([`registers`]). The second at a key is the walk's to refuse, and made here before the first it would answer whoever asks this helper at the key, and what they are finished as would name it.
    fn make_ahead(&mut self, context: &mut Context, ahead: &Ahead, claimed: Claimed<'_, Crossing>) {
        let members = &ahead.members[claimed.task()];
        let declared = members
            .iter()
            .flat_map(|member| self.definitions.items.names(*member))
            .collect::<Vec<_>>();
        if !self.recursions.joinable(members) || !registers(context, &declared) {
            return;
        }
        let declaration = self.led(members);
        for need in claimed.needed() {
            self.publish_finished(context, ahead, ahead.members[need][0]);
        }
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
                    match self.crossing(context, ahead, declaration, &stood) {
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
                .declarations
                .declaration(&needed)
                .expect("an attempt needs what its unit declares");
            if ahead.finished(needed).is_none() {
                return claimed.needs([ahead.tasks[needed]]);
            }
            self.publish_finished(context, ahead, needed);
        }
    }

    /// Publish `declaration`, finished on the shelf, in a helper's context, with every declaration its elaborated item names: a published term names only declarations in hand.
    fn publish_finished(&mut self, context: &mut Context, ahead: &Ahead, declaration: usize) {
        let mut pending = vec![declaration];
        while let Some(declaration) = pending.pop() {
            if self.standing(self.recursions.leader(declaration)) == Standing::Finished {
                continue;
            }
            profile!("demand::publish_finished");
            let crossing = ahead
                .finished(declaration)
                .expect("a finished declaration names finished ones");
            let leader = self.led(&crossing.members);
            context.publish_crossed(&crossing.item(), &crossing.record().concluded().classified);
            self.stands_finished(context, leader);
            pending.extend(&crossing.reached);
        }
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
