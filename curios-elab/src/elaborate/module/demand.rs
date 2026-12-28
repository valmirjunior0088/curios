//! The order a unit's declarations elaborate in: each when it is asked for, after everything it reads.
//!
//! **The declaration is the unit of work.** A declaration is one item: a type former with its constructors, a definition, a witness ([`Declarations`]). Several that need one another are one recursion ([`Recursions`]), attempted together as one item, in one state, and published together, and what is said here of a declaration is said of a recursion as of one declaration.
//!
//! **A declaration elaborates after what it reads, wherever each was written.** The walk asks for the declarations in the order they are written, which is the order the lowering hands them on in, and asking for one first asks for every declaration its lowered form reaches. What it turns out to read beyond that — the witness a goal resolves to, a registry entry no name it writes reaches — it meets while it elaborates: the read records the declaration it needed ([`Context::need`]), and an attempt that recorded one is void whatever it went on to conclude. A void attempt is undone as a refused item is, poisoning nothing; what it needed is elaborated; and the attempt is made again. No attempt is suspended to run another inside it, so one context serves them all.
//!
//! **The prover's vocabulary is asked for first.** A proof the elaborator writes applies lemmas no declaration names, so nothing a declaration writes says it reads them. The walk therefore begins with the declarations of the vocabulary the unit declares, which brings in every declaration they read, with no lemma of the unit on offer; and only then offers them ([`Context::offer_lemmas`]) and asks for the rest. A declaration the vocabulary reads is thereby proved without it, every other finds all of it elaborated, and no proof makes one declaration wait on another.
//!
//! **Over a baseline, the walk visits what the edit reached and nothing else.** A unit compiled over an earlier text of itself marks the declarations its edit could reach, through who asked what of the baseline's traces ([`Readers`]), and holds those alone: every other declaration is kept from the start, the baseline answering which names it declares and where ([`Established::answer_but`]) and the context publishing it as it is first read or, a type former, named by what is published ([`Publisher`]), and its trace is the baseline's. A marked declaration is decided once every marked declaration it read is, kept where none of what it read moved and made otherwise; one asked for ahead of that asks again the questions its elaboration put, in the order it asked them ([`Traces`]), each after the declaration it is about has been asked for, and is kept where every one is answered as it was. A question about a declaration that was kept is answered as it was; one about a declaration elaborated again is answered as it was where the part asked came out equal, so an edit redoes what read the part it changed and nothing behind that.
//!
//! **A declaration to be made is first looked for in a cabinet.** Where the walk is handed what a cabinet holds of declarations elaborated before ([`Over::candidates`]), a declaration it would elaborate is taken from a record filed for what it was lowered to, where every answer the record's elaboration was given is the walk's now and every part it read digests as it did ([`TraceRecord::found`]); it is elaborated otherwise.
//!
//! **A cycle is a recursion.** A declaration asked for while it is being asked for closes a cycle, through a name it wrote or a witness a goal of its resolves to alike. Every declaration on it stands back, and they are asked for again as one ([`Recursions::tie`]), with every other their texts show to be of the recursion, so one of hundreds is tied once and not a member at a time; one the baseline holds that a cycle meets is taken apart first and its members asked for alone, so what is found is what the text now makes and never what an earlier text made ([`Recursions::take_apart`]).
//!
//! **A cycle that can be no recursion is refused by its members.** Types of two kinds, and a type with a function, are no one item Core holds. Every member is refused, the report is raised once, at the first member in source order, naming them all and saying what each needs of the next, and what reaches a member is withheld as a dependent of any refusal is.
//!
//! **Whoever listens is told how far the walk has come** ([`Context::tell_walked`]): as each declaration is asked for and as each finishes, how many of the declarations the walk holds are finished and the one it is asking for. A declaration finishes once, however many of its attempts were voided, so the count only grows.

mod ahead;
use ahead::*;
pub use ahead::{Ahead, DEMAND_OVERTAKEN, DEMAND_TAKEN, Helping};

use {
    super::{
        Elaborated, Holding, ItemMark, ItemStamp, Poison, Recursions, Survivors,
        elaborate_module_item, withhold,
    },
    crate::{
        Answered, Compared, Concluded, Context, CycleNeed, CycleReason, Error, Established,
        GoalSite, HeldTrace, Made, Parts, Question, Read, Readers, Same, TraceRecord, Traced,
        Traces, Walked, WrittenAs, callee, concepts_alike, declaration_input, entries_alike,
        inducts_alike, item_of, item_part_digest, lowered_digest, other_ways, part_digest,
        structs_alike,
    },
    curios_common::{Candidates, CompilerFault, part_bytes, recurse},
    curios_core::{
        Abroad, CalleeId, Declarations, Definitions, Exhaustion, Global, Item, Mention, Nominal,
        Place, Places, ReadItem, Storable, Term, Trace, WitnessOrigin,
    },
    curios_surface::{Lowered, Minted},
    curios_tracing::{profile, sample},
    std::{
        cell::{OnceCell, RefCell},
        collections::{BTreeMap, BTreeSet, HashMap},
        rc::Rc,
        sync::Arc,
    },
};

/// The sample taken of each attempt a need made void, a declaration's or the entry's, one made to tell a cycle among them, its magnitude the needs the attempt met.
pub const DEMAND_VOID: &str = "demand::void";

/// The sample taken of each further attempt at a recursion not shown to end, made with its second matches written otherwise.
pub const DEMAND_FURTHER: &str = "demand::further";

/// Where one declaration stands in the walk.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Standing {
    Pending,
    /// Asked for and not finished: asking again closes a cycle.
    Demanded,
    /// Kept, refused or withheld.
    Finished,
}

/// The declarations a demand found on a cycle, in the order they were asked for.
struct Cycle {
    /// By their leaders.
    members: Vec<usize>,
    /// The others the texts show to be of the recursion, by their leaders, none of which is being asked for ([`Demand::shown_around`]).
    beside: Vec<usize>,
    /// What each member needs of the next, and the last of the first, where it is a cycle Core holds no recursion for, whose every member is refused; `None` where it is a recursion.
    refused: Option<Vec<CycleNeed>>,
}

/// What one attempt at a declaration came to, held until the attempt is known to stand.
enum Outcome {
    /// The item as it was published.
    Kept(Item),
    /// The item as it elaborated and where it holds the goals it wrote, which are reported in its place, and whether it is published by its types alone.
    Held {
        item: Item,
        sites: Vec<GoalSite>,
        published: bool,
    },
    Refused(Error),
    Withheld,
}

/// Which of its attempts an attempt at a declaration is, where none was void. A declaration has one, but for a recursion not shown to end, which is attempted again with its second matches written otherwise ([`WrittenAs`]).
#[derive(Clone, Copy)]
enum Turn {
    First,
    /// One that stands only where it is accepted and its recursion is shown to end.
    Further(WrittenAs),
    /// As the first, no further one having stood, so that what stands and what is reported is what the first came to.
    Last,
}

/// What stood of a declaration once an attempt at it read nothing unfinished.
struct Stood {
    outcome: Outcome,
    /// What the attempt asked of the declarations around it.
    trace: Trace<Question, Answered>,
    concluded: Concluded,
    /// Where the attempt began, for whoever undoes it.
    mark: ItemMark,
}

/// Why an attempt did not stand.
enum Void {
    /// Another finished the declaration first, and this attempt was cut short.
    Overtaken,
    Needs(Needed),
}

/// What an attempt read before it was there to read.
struct Needed {
    /// The first name of a declaration that has not finished, or that the baseline keeps and the context has not published.
    first: Global,
    /// Every such name.
    names: BTreeSet<Global>,
}

/// The baseline a unit is compiled over, as its walk reads it: an earlier text of the unit as it elaborated, what each of its declarations asked, and what the new text's lowering made again of it.
#[derive(Clone, Copy)]
pub struct Over<'a> {
    pub baseline: &'a Definitions,
    pub places: &'a Places,
    pub traces: &'a Traces,
    /// What the baseline's lowering recorded of each of its declarations: the module each is declared in.
    pub minted: &'a Minted,
    /// The names whose lowered item is not the baseline's own: new to the unit, or lowered again (`PreparedText::lowered_anew`).
    pub relowered: &'a BTreeSet<Global>,
    /// The names the baseline declared and the new text's lowering does not (`PreparedText::dropped`).
    pub dropped: &'a BTreeSet<Global>,
    /// Who asked what, of the baseline's traces: what the walk finds the declarations an edit could reach by.
    pub readers: &'a Readers,
    /// The scope, whose baseline layer answers which names every declaration the walk does not hold declares and where, and each it holds from where the walk keeps it, and none of their terms or entries: a kept declaration is read where the context publishes it (`Publisher::publish_kept`).
    pub established: &'a Established<'a>,
    /// What a cabinet holds of declarations elaborated before, where the walk may take a declaration from it ([`TraceRecord::found`]).
    pub candidates: Option<&'a dyn Candidates>,
}

impl<'a> Over<'a> {
    /// Each item of the baseline the walk keeps, where `made` names every declaration it elaborated again: neither one of those nor one the new text dropped.
    pub fn kept(&self, made: &BTreeSet<Global>) -> impl Iterator<Item = &'a Item> {
        self.baseline.items.iter().filter(move |item| {
            item.declared_names()
                .iter()
                .all(|name| !made.contains(name) && !self.dropped.contains(name))
        })
    }
}

/// What publishes a declaration a unit compiled over a baseline keeps, from the baseline, where the context has not published it yet: the walk's, before an attempt that reads it, once one needs it and, a type former, with what names it, and the entry's, whose attempt is made once the walk is done. It works by the baseline's items, each published whole, so which declarations are one recursion is nothing it asks.
#[derive(Clone, Copy)]
pub struct Publisher<'a> {
    over: Option<Over<'a>>,
    declarations: &'a Declarations,
}

impl Publisher<'_> {
    /// Publish the kept declaration of `name` and nothing its stored form names, answering the names that form reaches: `None` where the unit declares no such name, or its declaration is not kept, or is published already. The item is published with what its record concluded of each definition, consed as every declaration a declaration reads is (`Context::publish_kept`).
    fn publish_alone(&self, context: &mut Context, name: &Global) -> Option<Vec<Global>> {
        let over = self.over?;
        self.declarations.declaration(name)?;
        if !context.unpublished(name) {
            return None;
        }
        profile!("demand::publish_kept");
        let place = over
            .places
            .place(name)
            .expect("a declaration kept is the baseline's");
        let item = &over.baseline.items[place.item()];
        let names = item.declared_names();
        let classified = names
            .iter()
            .filter_map(|name| Some((*name, over.traces.classified(name)?.clone())))
            .collect::<Vec<_>>();
        context.publish_kept(item, &classified, over.traces.graded(&names[0]));
        context.published_kept(&names);

        Some(
            over.traces
                .order()
                .reach(&names[0])
                .expect("a baseline's order places every item it holds")
                .names
                .to_vec(),
        )
    }

    /// Publish each kept type former among `names`, and through each the formers its stored form reaches. A published term hands a former's node on with nothing read of its record, so what publishes a declaration nothing elaborated, from the baseline or from a cabinet, publishes the formers it names: a term in hand then names only formers in hand, which a read of one's record rests on. A former is told by its place, which the baseline's outline states, so no item is read to ask, and the formers still to publish are a list, a tower of them being as deep as its data.
    pub fn publish_formers(&self, context: &mut Context, names: impl IntoIterator<Item = Global>) {
        let Some(over) = self.over else {
            return;
        };
        let mut pending = names.into_iter().collect::<Vec<_>>();
        while let Some(name) = pending.pop() {
            if matches!(over.places.place(&name), Some(Place::Made { .. })) {
                pending.extend(self.publish_alone(context, &name).into_iter().flatten());
            }
        }
    }

    /// Publish each kept declaration among those declaring `names`, where the context has not published it yet, with the kept formers its stored form reaches ([`Publisher::publish_formers`]): what the entry names, before its first attempt, and what an attempt needed, before it is made again, since a read of a kept declaration waits on this as a read of an unfinished one waits on its elaboration. Whether it published any.
    pub fn publish_needed(
        &self,
        context: &mut Context,
        names: impl IntoIterator<Item = Global>,
    ) -> bool {
        let mut published = false;
        // In the names' order, so what is published first follows nothing of how they were gathered.
        for name in names.into_iter().collect::<BTreeSet<_>>() {
            if let Some(reached) = self.publish_alone(context, &name) {
                self.publish_formers(context, reached);
                published = true;
            }
        }

        published
    }
}

/// One declaration the walk holds: where it stands, whether it was kept, and over a baseline what the walk knows of what the edit reached of it.
///
/// **Marked through the baseline's readers, decided when what it read is.** A seed is a declaration that must be made, or that read an answer that moved; every declaration that read a seed is marked, and every one that read a marked one. A marked declaration counts the marked declarations it read that are undecided, and is decided once the count reaches nothing: made where it must be or a part it read moved, kept otherwise, unasked. A declaration never marked read nothing that can have moved: over a baseline the walk holds none, and it is kept, published from the baseline where it is read or named (`Publisher`).
#[derive(Clone, Copy)]
struct Held {
    standing: Standing,
    /// Kept as the baseline holds it.
    kept: bool,
    /// A seed can reach it.
    marked: bool,
    /// How many names of marked declarations not yet decided it asked about, where it is marked.
    waiting: u32,
    /// To be made: it must be, or a part it read moved.
    moved: bool,
}

impl Held {
    const PENDING: Held = Held {
        standing: Standing::Pending,
        kept: false,
        marked: false,
        waiting: 0,
        moved: false,
    };
}

/// The marked declarations a walk over a baseline is yet to take or to mark the readers of.
struct Reached {
    /// The marked declarations nothing undecided holds back, by their leaders, each with whether it is to be made: those to be kept are taken first, and of either the one written first.
    ready: BTreeSet<(bool, usize)>,
    /// The marked declarations whose readers are still to be marked.
    frontier: Vec<usize>,
}

/// The walk over one unit's declarations.
pub struct Demand<'a> {
    definitions: &'a Definitions<Lowered>,
    /// The names `definitions` declares as witnesses, read off its items once for every question the walk asks of one.
    witnesses: BTreeSet<Global>,
    /// The declarations `definitions`' items make.
    declarations: &'a Declarations,
    /// Which of them are one recursion, by which a name is asked for.
    recursions: Recursions<'a>,
    /// Each declaration of a recursion the texts show, beside all of it ([`Recursions::shown`]): found where the first cycle closes, over a baseline among the declarations then undecided. One held later is in none, and is tied as a cycle meets it.
    shown: OnceCell<HashMap<usize, Rc<[usize]>>>,
    /// The declarations the walk holds, by the leaders of the recursions they stand in ([`Recursions::leader`]), which is a declaration's own place where it stands alone: every one for a unit compiled whole, and for one compiled over a baseline whose edit reached the prover's vocabulary; over a baseline otherwise, the ones the edit could reach. A declaration of the unit the walk does not hold is kept as the baseline holds it, and stands finished from the start.
    held: BTreeMap<usize, Held>,
    /// The declarations being asked for, outermost first.
    demanded: Vec<usize>,
    /// How many declarations the walk holds, and how many of them are finished, each member of a recursion counted: what it tells whoever listens ([`Context::tell_walked`]).
    holds: usize,
    done: usize,
    poison: Poison,
    survivors: Survivors,
    /// What each declaration's standing attempt asked of the declarations around it, and what each kept declaration's did where the baseline elaborated it: over a baseline, the baseline's traces with each declaration made filed in place of the one it replaces, and each the unit no longer declares taken out.
    traces: Traces,
    /// The baseline the unit is compiled over, where it is compiled over one.
    over: Option<Over<'a>>,
    /// What each name elaborated again over a baseline left as the baseline holds it.
    same: HashMap<Global, Same>,
    /// Whether each part a kept declaration asked of a declaration the unit does not hold, in a scope that moved, is the part the baseline read: asked again once, a part being asked by every declaration that read it.
    read: RefCell<HashMap<Global, Vec<(Question, bool)>>>,
    /// The marked declarations still to be taken, where the unit is compiled over a baseline.
    reached: Option<Reached>,
    /// Whether the edit reached the prover's vocabulary, which is then asked for as a walk over no baseline asks for it, every declaration held.
    vocabulary_reached: bool,
    /// Whether a declaration is decided by asking its trace again, as a walk that knows nothing of what an edit reached does: while the prover's vocabulary is asked for where the edit reached it, so the declarations settled before the offer are the ones its new reads reach.
    asking: bool,
    /// Who asked what, of the unit's traces as the walk files them: the baseline's, with the edges of each declaration made or dropped replaced. `None` for a unit compiled whole, whose readers are made where a recompile over it first asks.
    readers: Option<Readers>,
    /// The names the unit declares and the baseline did not.
    gained: Vec<Global>,
    /// What reads back the item of a declaration that crosses.
    reader: Box<ReadItem<Term>>,
    /// What each part a record read of a finished declaration, or of another unit, digests to now: asked once, however many records read it. `None` where it will not digest.
    now: RefCell<HashMap<Question, Option<Read>>>,
    /// The prover's vocabulary as far as the unit declares it, which the walk asks for first.
    vocabulary: BTreeSet<usize>,
    /// The finished declarations that rest on one not yet on the shelf, by it.
    resting: HashMap<Global, Vec<usize>>,
    /// What starts the walk's helpers, where it may have any.
    helping: Option<Helping<'a>>,
    /// The shelf the walk shares with its helpers, once they are beside it.
    ahead: Option<Arc<Ahead>>,
}

/// What a finished walk leaves.
pub struct Walk {
    /// What the refusals poisoned.
    pub poison: Poison,
    /// The declarations kept.
    pub survivors: Survivors,
    pub traces: Traces,
    /// Who asked what, of `traces`: `None` for a unit compiled whole.
    pub readers: Option<Readers>,
}

/// Whether each witness among `names`, which one declaration declares, would register where the walk or a helper in `context` stands: it is the first its unit declares at its key, and none stands there yet. The second to register at a key is refused, whichever is asked for first.
fn registers(context: &Context, names: &[Global]) -> bool {
    names
        .iter()
        .all(|name| match context.spelled_witness(name) {
            Some(Some((concept, key))) => {
                context.witness_pending(concept, key) == Some(*name)
                    && context.witness_standing(concept, key).is_none()
            }
            Some(None) => false,
            None => true,
        })
}

/// Whether the part `question` asks, of a declaration the unit does not hold, digests now to what the baseline recorded of it. A part the baseline recorded nothing of does not stand, and neither does one that will not digest.
fn read_again(over: Over<'_>, question: &Question) -> bool {
    match (
        over.traces.abroad().digest(question),
        over.established.part_digest(question),
    ) {
        (Some(then), Ok(now)) => *then == now,
        _ => false,
    }
}

impl<'a> Demand<'a> {
    /// What the finished walk leaves.
    pub fn into_parts(self) -> Walk {
        Walk {
            poison: self.poison,
            survivors: self.survivors,
            traces: self.traces,
            readers: self.readers,
        }
    }

    /// The walk over `definitions`, whose items make `declarations`: holding every declaration where the unit is compiled whole, and none until it is told what an edit reached ([`Demand::reach`]) where it is compiled `over` a baseline.
    pub fn new(
        definitions: &'a Definitions<Lowered>,
        declarations: &'a Declarations,
        poison: Poison,
        survivors: Survivors,
        over: Option<Over<'a>>,
    ) -> Self {
        let mut held = BTreeMap::new();
        if over.is_none() {
            held.extend(
                definitions
                    .items
                    .places()
                    .map(|declaration| (declaration, Held::PENDING)),
            );
        }

        Self {
            definitions,
            witnesses: definitions.witnesses().into_iter().collect(),
            declarations,
            recursions: Recursions::new(definitions, declarations, over),
            shown: OnceCell::new(),
            holds: held.len(),
            held,
            demanded: Vec::new(),
            done: 0,
            poison,
            survivors,
            traces: over.map(|over| over.traces.clone()).unwrap_or_default(),
            over,
            same: HashMap::new(),
            read: RefCell::new(HashMap::new()),
            reached: None,
            vocabulary_reached: false,
            asking: false,
            readers: over.map(|over| over.readers.clone()),
            gained: Vec::new(),
            reader: Term::item_reader(),
            now: RefCell::new(HashMap::new()),
            vocabulary: BTreeSet::new(),
            resting: HashMap::new(),
            helping: None,
            ahead: None,
        }
    }

    /// This walk with what `helping` starts beside it, where it is given any.
    pub fn beside(self, helping: Option<Helping<'a>>) -> Self {
        Self { helping, ..self }
    }

    /// The items of every declaration the walk holds, in the order the declarations are written: whose concepts the context registers and whose witnesses it declares, before anything is asked for.
    pub fn held_items(&self) -> impl Iterator<Item = &'a Item<Lowered>> + '_ {
        let definitions = self.definitions;

        self.in_written_order()
            .into_iter()
            .map(move |declaration| &definitions.items[declaration])
    }

    /// Every name of a declaration the walk holds: the ones not finished when the walk begins.
    pub fn held_names(&self) -> BTreeSet<Global> {
        self.held_items().flat_map(Item::declared_names).collect()
    }

    /// Every name of a declaration elaborated again over a baseline: each one the walk holds and did not keep. Empty for a unit compiled whole.
    pub fn made_names(&self) -> BTreeSet<Global> {
        if self.over.is_none() {
            return BTreeSet::new();
        }

        self.held
            .iter()
            .filter(|(_, held)| !held.kept)
            .flat_map(|(declaration, _)| self.recursions.names(*declaration))
            .collect()
    }

    /// Record what the unit's declarations read of the declarations it does not hold, each part by the digest it has in `scope`: what a later compile over this unit asks a read of another unit again by ([`Abroad`]).
    ///
    /// Taken where the walk ends, off the traces that stood. A part that will not digest is recorded nowhere, and a read with no record does not stand.
    ///
    /// **Kept by its changes over a baseline.** The baseline's table records what the baseline's traces read, which the walk's traces began as and changed only at the declarations it made or dropped: a part one of those read and no declaration reads now is taken out, and so is every part of a name the unit now declares; a part a declaration made reads is recorded, digested again where the unit declaring it moved. A part a kept declaration read of a unit that moved digests to what it did, or the declaration would have been made, so its record stands; and a walk that made and dropped nothing, in a scope that did not move, holds the baseline's table. Compiled whole, every trace is read.
    pub fn note_abroad(&mut self, scope: &Established<'_>) {
        let Some(over) = self.over else {
            let mut read = Abroad::default();
            for trace in self.traces.each() {
                for part in self.abroad_parts(trace, scope) {
                    if read.digest(&part).is_none()
                        && let Ok(digest) = scope.part_digest(&part)
                    {
                        read.record(part, digest);
                    }
                }
            }
            self.traces.read(Rc::new(read));
            return;
        };
        let made = self
            .held
            .iter()
            .filter(|(_, held)| !held.kept)
            .map(|(declaration, _)| *declaration)
            .collect::<Vec<_>>();
        if scope.settled() && made.is_empty() && over.dropped.is_empty() {
            return;
        }

        let (mut read, mut dropped) = (Vec::new(), Vec::new());
        for declaration in made {
            let names = self.recursions.names(declaration);
            for name in &names {
                if let Some(earlier) = over.traces.of(name) {
                    dropped.extend(self.abroad_parts(earlier, scope));
                }
            }
            if let Some(trace) = self.traces.of(&names[0]) {
                read.extend(self.abroad_parts(trace, scope));
            }
        }
        for name in over.dropped {
            if let Some(earlier) = over.traces.of(name) {
                dropped.extend(self.abroad_parts(earlier, scope));
            }
        }
        let readers = self
            .readers
            .as_ref()
            .expect("a walk over a baseline keeps who asked what");
        let revised = over.traces.abroad().revised(
            read,
            dropped,
            self.gained
                .iter()
                .flat_map(|name| Parts::ALL.questions(*name)),
            |part| part.subject().is_some_and(|name| !scope.unmoved(name)),
            |part| scope.part_digest(part),
            |part| readers.asks(part),
        );
        self.traces.read(Rc::new(revised));
    }

    /// The parts `trace` reads of declarations the unit does not hold, as the table of them records each: every part asked, and the signature of each witness found, which its own question does not ask; none of a declaration of a fixed unit.
    fn abroad_parts<'t>(
        &'t self,
        trace: &'t Trace<Question, Answered>,
        scope: &'t Established<'_>,
    ) -> impl Iterator<Item = Question> + 't {
        trace
            .asked()
            .iter()
            .filter_map(move |(question, answered)| {
                let part = match (question, answered) {
                    (Question::Witness(..), Answered::Witness(Some(witness))) => {
                        Question::Signature(*witness)
                    }
                    (part, Answered::Part) => *part,
                    _ => return None,
                };
                let name = part.subject()?;

                (self.declarations.declaration(name).is_none() && scope.recorded(name))
                    .then_some(part)
            })
    }

    /// Whether the part `question` asks of `name`, a declaration the unit does not hold, is the part the baseline read: the unit that holds it is the one the baseline was compiled after, or the part digests now to what the baseline recorded of it.
    fn read_stands(&self, over: Over<'_>, name: &Global, question: &Question) -> bool {
        if over.established.unmoved(name) {
            return true;
        }
        let asked = self
            .read
            .borrow()
            .get(name)
            .and_then(|asked| asked.iter().find(|(asked, _)| asked == question))
            .map(|(_, stands)| *stands);
        if let Some(stands) = asked {
            return stands;
        }

        let stands = read_again(over, question);
        self.read
            .borrow_mut()
            .entry(*name)
            .or_default()
            .push((*question, stands));

        stands
    }

    /// Elaborate every declaration the walk holds, each after what it reads: the declarations of `vocabulary` and what they read first, then the rest with the unit's lemmas on offer.
    ///
    /// **Over a baseline, what the edit reached is decided as what it read is, and nothing else is asked.** Each marked declaration is taken once what it read is decided ([`Held`]). The vocabulary reads what it read where the edit reached none of the declarations settled before the offer, so each declaration stands on its side of the offer and none is asked for ahead of it; where the edit reached one, the vocabulary is asked for as a walk over no baseline asks for it, and a declaration that falls out of what it reads is answered otherwise about the offer, and made.
    pub fn all(&mut self, context: &mut Context, vocabulary: &BTreeSet<Global>) {
        let owners = self.declaring(vocabulary);
        self.vocabulary = owners.clone();
        let Some(over) = self.over else {
            for declaration in owners {
                self.ask_for(context, declaration);
            }
            self.traces.settle_before(self.finished());
            context.offer_lemmas();
            self.offer();
            for declaration in self.in_written_order() {
                self.ask_for(context, declaration);
            }
            return;
        };

        // Where the vocabulary was not reached, the declarations settled before the offer are the baseline's, which the traces began with.
        if self.vocabulary_reached {
            self.asking = true;
            for declaration in owners {
                self.ask_for(context, declaration);
            }
            self.asking = false;
            let before = self.finished();
            // Settled before the offer where the baseline elaborated it, and no longer: it is answered otherwise whether lemmas are on offer.
            for name in over.traces.before() {
                if !before.contains(name)
                    && over.readers.lemmas(name).is_some()
                    && let Some(declaration) = self.recursions.owner(name)
                {
                    self.seed(declaration);
                }
            }
            self.mark();
            self.traces.settle_before(before);
            // Every declaration no seed reaches is kept before anything is made after the offer: a read some door notes no need for — a lemma a proof applies — finds it standing, as a walk in the order the declarations are written finds every declaration kept ahead of the ones after it. A walk that holds only what the edit reached holds no such declaration: each is kept from the start, published from the baseline where it is read or named (`Publisher`).
            for declaration in self.in_written_order() {
                if !self.is_marked(declaration) {
                    self.ask_for(context, declaration);
                }
            }
        }
        context.offer_lemmas();

        while let Some(declaration) = self.next_ready() {
            self.ask_for(context, declaration);
        }
        // What the counting left: a marked declaration held back by one no counting reached, asked for as its trace asks.
        for declaration in self.in_written_order() {
            self.ask_for(context, declaration);
        }
    }

    /// The marked declaration to take next, of those nothing undecided holds back ([`Reached`]). Beside helpers, of those to be made, one a helper finished comes before one nobody is making, and one a helper is making last: what the walk decides is what helpers may go on to, and while it makes a declaration it decides nothing.
    fn next_ready(&mut self) -> Option<usize> {
        let ready = &self.reached.as_ref()?.ready;
        let next = match (*ready.first()?, &self.ahead) {
            ((true, _), Some(ahead)) => *ready
                .iter()
                .min_by_key(|(_, leader)| ahead.prospect(&self.recursions.names(*leader)[0]))?,
            (first, _) => first,
        };
        self.reached.as_mut()?.ready.remove(&next);

        Some(next.1)
    }

    /// Ask for `declaration`, which nothing is being asked for ahead of: a cycle it closes is closed by itself.
    fn ask_for(&mut self, context: &mut Context, declaration: usize) {
        let closed = self.finished_with(context, declaration, None);
        assert!(
            closed.is_ok(),
            "a cycle is closed by the member asked for first, which nothing here asked for"
        );
    }

    /// Every declaration the walk holds, each member of a recursion among them, in the order the declarations are written, which is their written items'.
    fn in_written_order(&self) -> Vec<usize> {
        let mut declarations = self
            .held
            .keys()
            .flat_map(|leader| self.recursions.members(*leader))
            .collect::<Vec<_>>();
        declarations.sort_unstable();

        declarations
    }

    /// The names the finished declarations the walk holds are written as.
    fn finished(&self) -> BTreeSet<Global> {
        self.held
            .iter()
            .filter(|(_, held)| held.standing == Standing::Finished)
            .map(|(declaration, _)| self.recursions.names(*declaration)[0])
            .collect()
    }

    /// The declarations the walk has yet to decide, over a baseline, each member of a recursion among them: `None` where the unit is compiled whole, and the walk makes every one.
    fn undecided(&self) -> Option<BTreeSet<usize>> {
        self.over.map(|_| {
            self.held
                .iter()
                .filter(|(_, held)| held.standing != Standing::Finished)
                .flat_map(|(leader, _)| self.recursions.members(*leader))
                .collect()
        })
    }

    /// Where the declaration led by `leader` stands: one the walk does not hold is kept as the baseline holds it, and finished.
    fn standing(&self, leader: usize) -> Standing {
        self.held
            .get(&leader)
            .map_or(Standing::Finished, |held| held.standing)
    }

    /// What the walk knows of `declaration`, holding it from here on where it did not.
    fn hold(&mut self, declaration: usize) -> &mut Held {
        self.held.entry(declaration).or_insert_with(|| {
            self.holds += self.recursions.members(declaration).len();
            Held::PENDING
        })
    }

    /// What the walk knows of `declaration`, which it holds.
    fn held_mut(&mut self, declaration: usize) -> &mut Held {
        self.held
            .get_mut(&declaration)
            .expect("a declaration asked for is one the walk holds")
    }

    /// Whether a seed can reach `declaration`.
    fn is_marked(&self, declaration: usize) -> bool {
        self.reached.is_some()
            && self
                .held
                .get(&self.recursions.leader(declaration))
                .is_some_and(|held| held.marked)
    }

    /// Mark what the edit could reach, holding each declaration marked: every declaration the lowering made again, every reader of an answer that moved, then every declaration that read a marked one. Where that reaches the prover's vocabulary, every declaration is held. The baseline answers which names every declaration not held declares and where, and every name it held that the unit no longer declares is withheld, from here on.
    ///
    /// Asked before the context holds anything of the unit: what stands at a witness key here is the scope's alone, and the baseline answers for nothing yet.
    pub fn reach(&mut self, context: &Context, vocabulary: &BTreeSet<Global>) {
        let Some(over) = self.over else {
            return;
        };
        self.reached = Some(Reached {
            ready: BTreeSet::new(),
            frontier: Vec::new(),
        });

        // A declaration the lowering made again: a name of it lowered anew, or new to the unit.
        for name in over.relowered {
            if let Some(declaration) = self.recursions.owner(name) {
                self.seed(declaration);
            }
        }
        // A recursion the baseline holds that lost a member, or holds one lowered anew, is none here: each declaration left of it is found again.
        let broken = over
            .relowered
            .iter()
            .chain(over.dropped)
            .filter_map(|name| over.places.place(name))
            .map(|place| place.item())
            .collect::<BTreeSet<_>>();
        for name in broken
            .into_iter()
            .flat_map(|item| over.baseline.items.names(item))
        {
            if let Some(declaration) = self.recursions.owner(&name) {
                self.seed(declaration);
            }
        }
        // A name the unit declares now and the baseline did not, read where it was no one's; and one the baseline declared and the unit does not, read where it stood.
        let gained = over
            .relowered
            .iter()
            .filter(|name| over.places.place(name).is_none())
            .copied()
            .collect::<Vec<_>>();
        for name in gained.iter().chain(over.dropped) {
            self.flag_readers(name, Parts::ALL);
        }
        for name in over.dropped {
            if let (Some(readers), Some(trace)) = (&mut self.readers, over.traces.of(name)) {
                readers.replace(*name, Some(trace), None);
            }
            self.traces.forget(name);
        }
        // A key at which the unit declares other witnesses than the baseline did: a witness's name states its key, so a key moved where a witness was gained or dropped there. Every witness the unit declares there is attempted, so the one registered first is the one a whole compile registers.
        let moved = gained
            .iter()
            .filter(|name| self.witnesses.contains(*name))
            .chain(
                over.dropped
                    .iter()
                    .filter(|name| over.places.is_witness(name)),
            )
            .filter_map(Global::witness_key)
            .collect::<BTreeSet<_>>();
        for (concept, key) in &moved {
            for reader in over.readers.at_key(*concept, *key).to_vec() {
                self.flag(&reader);
            }
            let witnesses = self
                .witnesses
                .iter()
                .filter(|name| name.witness_key() == Some((*concept, *key)))
                .copied()
                .collect::<Vec<_>>();
            for witness in witnesses {
                self.flag(&witness);
            }
        }
        self.gained = gained;
        if !over.established.settled() {
            // A part of a declaration of another unit, where that unit moved and the part digests otherwise now, or the baseline recorded nothing of it.
            let mut foreign = over
                .readers
                .names()
                .filter(|name| {
                    self.declarations.declaration(name).is_none()
                        && over.places.place(name).is_none()
                })
                .copied()
                .collect::<Vec<_>>();
            foreign.sort_unstable();
            for name in foreign {
                let moved = over
                    .readers
                    .of_name(&name)
                    .iter()
                    .filter(|(_, read)| {
                        read.questions(name)
                            .any(|question| !self.read_stands(over, &name, &question))
                    })
                    .map(|(reader, _)| *reader)
                    .collect::<Vec<_>>();
                for reader in moved {
                    self.flag(&reader);
                }
            }
            // A witness the units in scope now hold at a key the unit declares one at collides with it.
            let now = self
                .witnesses
                .iter()
                .filter_map(|name| Some((name.witness_key()?, *name)))
                .collect::<Vec<_>>();
            for ((concept, key), name) in &now {
                if context.witness_standing(concept, key).is_some() {
                    self.flag(name);
                }
            }
            // A key the unit declares no witness at is answered by the units in scope, and where one of them moved, a question asked there may be answered otherwise now. Whether one is declared at a key is the scope's answer or the unit's own.
            let declared = now.iter().map(|(key, _)| *key).collect::<BTreeSet<_>>();
            let mut answered_otherwise =
                over.readers
                    .keys()
                    .filter(|((concept, key), keyed)| {
                        let found_otherwise = !declared.contains(&(*concept, *key))
                            && keyed.answered.found.is_some_and(|found| {
                                found != context.witness_standing(concept, key)
                            });
                        let declared_otherwise = keyed.answered.declared.is_some_and(|stands| {
                            stands
                                != (context.witness_stands(concept, key)
                                    || declared.contains(&(*concept, *key)))
                        });
                        found_otherwise || declared_otherwise
                    })
                    .flat_map(|(_, keyed)| keyed.readers.iter().copied())
                    .collect::<Vec<_>>();
            answered_otherwise.sort_unstable();
            for reader in answered_otherwise {
                self.flag(&reader);
            }
        }
        self.mark();

        self.vocabulary_reached = vocabulary
            .iter()
            .filter_map(|name| self.declarations.declaration(name))
            .any(|declaration| self.is_marked(declaration))
            || over.traces.before().iter().any(|name| {
                self.declarations
                    .declaration(name)
                    .is_none_or(|declaration| self.is_marked(declaration))
            });
        // Where the vocabulary was reached, every declaration is held, as a walk over no baseline holds it, and the baseline answers for each from where the walk keeps it.
        if self.vocabulary_reached {
            for declaration in self.definitions.items.places() {
                self.hold(self.recursions.leader(declaration));
            }
        } else {
            let withheld = self.held_names();
            over.established
                .answer_but(withheld.iter().chain(over.dropped));
        }
    }

    /// Hold `declaration` to be made, and mark it.
    fn seed(&mut self, declaration: usize) {
        let held = self.hold(declaration);
        held.moved = true;
        if !held.marked {
            held.marked = true;
            self.reached
                .as_mut()
                .expect("a seed is a recompile's")
                .frontier
                .push(declaration);
        }
    }

    /// Hold the declaration written as `reader` to be made, where the unit declares it and it is undecided: an answer it read moved. Asked before the walk begins, where every declaration is undecided, or where it holds every one.
    fn flag(&mut self, reader: &Global) {
        if let Some(declaration) = self.recursions.owner(reader)
            && self
                .held
                .get(&declaration)
                .is_none_or(|held| held.standing == Standing::Pending)
        {
            self.seed(declaration);
        }
    }

    /// Hold each declaration that read one of `parts` of `name` to be made.
    fn flag_readers(&mut self, name: &Global, parts: Parts) {
        let over = self.over.expect("a reader is a recompile's");
        for (reader, read) in over.readers.of_name(name) {
            if read.meets(parts) {
                self.flag(reader);
            }
        }
    }

    /// Mark every undecided declaration that read a marked one, holding it, counting for each the names of marked declarations it asked about, and make ready each newly marked declaration that waits on nothing.
    fn mark(&mut self) {
        let (Some(over), Some(mut reached)) = (self.over, self.reached.take()) else {
            return;
        };
        let mut marked = Vec::new();
        while let Some(declaration) = reached.frontier.pop() {
            marked.push(declaration);
            for name in self.recursions.names(declaration) {
                for (reader, _) in over.readers.of_name(&name) {
                    // A declaration does not wait on itself: what a recursion asks of its own members is decided with it.
                    let Some(read) = self.recursions.owner(reader) else {
                        continue;
                    };
                    if read == declaration {
                        continue;
                    }
                    let held = self.hold(read);
                    if held.standing != Standing::Pending {
                        continue;
                    }
                    held.waiting += 1;
                    if !held.marked {
                        held.marked = true;
                        reached.frontier.push(read);
                    }
                }
            }
        }
        for declaration in marked {
            let held = self.held[&declaration];
            if held.waiting == 0 && held.standing == Standing::Pending {
                reached.ready.insert((held.moved, declaration));
            }
        }
        self.reached = Some(reached);
    }

    /// Tell the readers of `declaration`, just decided, what of it moved: each marked one that read a part that moved is to be made, and waits on one declaration fewer.
    ///
    /// **One decided outside the counting** — asked for by its trace while the prover's vocabulary was, every declaration held — marks each reader of a part of it that moved, which is to be made, as a seed would.
    fn propagated(&mut self, declaration: usize) {
        let (Some(over), Some(mut reached)) = (self.over, self.reached.take()) else {
            return;
        };
        let counted = self.held[&declaration].marked;
        let mut made = Vec::new();
        for name in self.recursions.names(declaration) {
            let moved = self.moved(&name, declaration);
            for (reader, read) in over.readers.of_name(&name) {
                let Some(read_by) = self.recursions.owner(reader) else {
                    continue;
                };
                let Some(held) = self.held.get_mut(&read_by) else {
                    continue;
                };
                if held.standing != Standing::Pending {
                    continue;
                }
                match counted {
                    true if held.marked => {
                        if read.meets(moved) && !held.moved {
                            held.moved = true;
                            made.push(read_by);
                        }
                        held.waiting = held.waiting.saturating_sub(1);
                        if held.waiting == 0 {
                            reached.ready.insert((held.moved, read_by));
                        }
                    }
                    true => {}
                    false if read.meets(moved) => {
                        if !held.moved {
                            held.moved = true;
                            made.push(read_by);
                        }
                        if !held.marked {
                            held.marked = true;
                            reached.frontier.push(read_by);
                        }
                    }
                    false => {}
                }
            }
        }
        let marking = !reached.frontier.is_empty();
        self.reached = Some(reached);
        if marking {
            self.mark();
        }
        if let Some(ahead) = &self.ahead {
            for leader in made {
                ahead.ask(self.firsts(&self.recursions.members(leader)));
            }
        }
    }

    /// The parts of `name`, of `declaration` just decided, that are not as the baseline holds them: none of one kept, and every one of one refused, withheld, or with nothing of the baseline's to compare with.
    fn moved(&self, name: &Global, declaration: usize) -> Parts {
        if self.poison.holds(name) {
            return Parts::ALL;
        }
        if self.held[&declaration].kept {
            return Parts::default();
        }

        self.same.get(name).map_or(Parts::ALL, Same::moved)
    }

    /// Whether the walk decides `declaration` without asking its trace, and how: `Some(true)` keeps it, being one no seed reaches or one whose every marked dependency is decided and none moved, and `Some(false)` makes it, being one to be made; `None` asks, where nothing is known of what the edit reached, the vocabulary is being asked for, or the declaration is asked for ahead of what it waits on.
    fn unasked(&self, declaration: usize) -> Option<bool> {
        self.reached.as_ref().filter(|_| !self.asking)?;
        let held = self.held.get(&declaration)?;
        if !held.marked {
            return Some(true);
        }
        if held.moved {
            return Some(false);
        }

        (held.waiting == 0).then_some(true)
    }

    /// Finish `declaration`: ask for the recursion it stands in, elaborating it unless it is finished, until the one it stands in is, since asking may take a recursion apart. Nothing is asked of one `within` led, which is being asked for already and is to be made whole.
    fn finished_with(
        &mut self,
        context: &mut Context,
        declaration: usize,
        within: Option<usize>,
    ) -> Result<(), Cycle> {
        loop {
            let leader = self.recursions.leader(declaration);
            if Some(leader) == within || self.standing(leader) == Standing::Finished {
                return Ok(());
            }
            self.demand(context, leader)?;
        }
    }

    /// Ask for the declaration led by `leader`, which is not finished: elaborate it, and hand back the cycle where it is already being asked for.
    ///
    /// **A cycle that is a recursion is asked for again as one**, by the declaration of it that was asked for first: each of the others hands the cycle on, standing as it stood before it was asked for. Every pass ties declarations that stood apart or takes apart a recursion of the baseline's, of which there are only so many.
    fn demand(&mut self, context: &mut Context, leader: usize) -> Result<(), Cycle> {
        let mut leader = leader;
        loop {
            if self.standing(leader) == Standing::Demanded {
                return Err(self.cycle_through(context, leader));
            }
            self.held_mut(leader).standing = Standing::Demanded;
            self.demanded.push(leader);
            self.tell(context);
            let settled = recurse(|| self.settle(context, leader));
            self.demanded.pop();

            let Err(cycle) = settled else {
                self.finish(context, leader);
                return Ok(());
            };
            // A cycle is closed by the member asked for first: what asked for that one reads what became of it, as it would of any other.
            let closes = cycle.members.first() == Some(&leader);
            match &cycle.refused {
                Some(needs) => {
                    self.refuse(context, leader, &cycle.members, needs);
                    self.finish(context, leader);
                }
                None => self.held_mut(leader).standing = Standing::Pending,
            }
            match (closes, cycle.refused.is_some()) {
                (false, _) => return Err(cycle),
                (true, true) => return Ok(()),
                (true, false) => leader = self.join(leader, &cycle),
            }
        }
    }

    /// Make a recursion of `cycle`, closed by `leader`, answering what is to be asked for in its place. One of the baseline's on it is taken apart and nothing is joined: what held that one together may be gone, and what still needs what is found by asking again.
    fn join(&mut self, leader: usize, cycle: &Cycle) -> usize {
        let inherited = cycle
            .members
            .iter()
            .copied()
            .filter(|member| self.recursions.stands_inherited(*member))
            .collect::<Vec<_>>();
        if !inherited.is_empty() {
            for recursion in inherited {
                self.take_apart(recursion);
            }
            return leader;
        }

        let tied = [cycle.members.as_slice(), &cycle.beside].concat();
        let led = self.recursions.tie(&tied);
        sample!("demand::tied", self.recursions.members(led).len());
        // What a member waited on is asked for as the recursion is made, and it is to be made: none of it stood as one before.
        let marked = tied
            .iter()
            .filter_map(|member| self.held.remove(member))
            .any(|held| held.marked);
        self.held.insert(
            led,
            Held {
                marked,
                moved: true,
                ..Held::PENDING
            },
        );

        led
    }

    /// Take the recursion led by `leader`, the baseline's, apart, each of its members to be made and standing as the recursion stood.
    fn take_apart(&mut self, leader: usize) {
        let held = self
            .held
            .remove(&leader)
            .expect("a recursion to be made is one the walk holds");
        for member in self.recursions.take_apart(leader) {
            self.held.insert(
                member,
                Held {
                    standing: Standing::Pending,
                    waiting: 0,
                    moved: true,
                    ..held
                },
            );
            if held.marked
                && let Some(reached) = &mut self.reached
            {
                reached.ready.insert((true, member));
            }
        }
    }

    /// Refuse the declaration led by `leader`, one of `members`, a cycle that is no recursion Core holds, each needing of the next what `needs` says.
    fn refuse(
        &mut self,
        context: &mut Context,
        leader: usize,
        members: &[usize],
        needs: &[CycleNeed],
    ) {
        // No attempt at it stands, so it concludes nothing: what the baseline recorded is of a text it was refused in place of.
        let names = self.recursions.names(leader);
        self.unfile(&names);
        withhold(context, &names);
        self.poison.declare(&names);
        // The report is the first member's in source order, and placed at its name, as any report with no position of its own is.
        if members.iter().min() == Some(&leader) {
            let definitions = self.definitions;
            // From this member round, so the lines follow the cycle whichever of it was asked for first.
            let first = members
                .iter()
                .position(|member| *member == leader)
                .expect("the member refused is on the cycle");
            let needs = needs[first..]
                .iter()
                .chain(&needs[..first])
                .cloned()
                .collect::<Vec<_>>();
            // A recursion the cycle passes through is told by the members it passes through: one beside the way needs none of the others to be on it, and was tied to them before the cycle closed or after, as the declarations are written.
            let members = members
                .iter()
                .flat_map(|member| self.recursions.members(*member))
                .collect::<BTreeSet<_>>()
                .into_iter()
                .map(|member| &definitions.items[member])
                .filter(|item| needs.iter().any(|need| need.names(item)))
                .collect::<Vec<_>>();
            let error = Error::declaration_cycle(&members, needs)
                .in_declaration(definitions.items[leader].declared_names());
            self.survivors.refuse(ItemStamp(leader), error);
        }
    }

    /// The declaration led by `leader` is kept, refused or withheld, and nothing waits on it any more.
    fn finish(&mut self, context: &mut Context, leader: usize) {
        self.held_mut(leader).standing = Standing::Finished;
        self.done += self.recursions.members(leader).len();
        context.finish(&self.recursions.names(leader));
        if let Some(ahead) = self.ahead.clone() {
            self.shelve(context, &ahead, leader);
        }
        self.propagated(leader);
        self.tell(context);
    }

    /// Tell whoever listens how far the walk has come: how many of the declarations it holds are finished, and the one it is asking for, the innermost, by its first name. A voided attempt finishes nothing, so a declaration is counted once, when the attempt that stands ends.
    fn tell(&self, context: &mut Context) {
        let on = self
            .demanded
            .last()
            .map(|leader| self.recursions.names(*leader)[0]);

        context.tell_walked(self.walked(on.as_ref()));
    }

    /// How far the walk has come, `on` the declaration it is asking for.
    fn walked<'n>(&self, on: Option<&'n Global>) -> Walked<'n> {
        Walked {
            done: self.done,
            of: self.holds,
            on,
        }
    }

    /// The declarations being asked for from the demand of the one led by `leader` on: the cycle a second demand of it closes.
    ///
    /// **One that meets a recursion of the baseline's is refused for nothing**, since what that recursion's members need now is not known: it is taken apart, and what its members make is judged when it is met again.
    fn cycle_through(&self, context: &mut Context, leader: usize) -> Cycle {
        if let Some((from, whole)) = self.shown_around(leader) {
            let members = self.demanded[from..].to_vec();
            let asked = members.iter().copied().collect::<BTreeSet<_>>();

            return Cycle {
                members,
                beside: whole.difference(&asked).copied().collect(),
                refused: None,
            };
        }
        let from = self
            .demanded
            .iter()
            .position(|demanded| *demanded == leader)
            .expect("a declaration being asked for is among those asked for");
        let members = self.demanded[from..].to_vec();
        let is_refused = !members
            .iter()
            .any(|member| self.recursions.stands_inherited(*member))
            && !self.recursions.joinable(&members);
        let refused = is_refused.then(|| {
            members
                .iter()
                .zip(members.iter().cycle().skip(1))
                .map(|(member, next)| self.need_of(context, *member, *next))
                .collect()
        });

        Cycle {
            members,
            beside: Vec::new(),
            refused,
        }
    }

    /// The recursion around the declaration led by `leader`, whose second demand closes a cycle, by its leaders, with where the outermost of them stands among the declarations being asked for. It is every declaration on the cycle, every one the text of any of them shows to be of one recursion with it, and what those bring in turn, a witness joining what no text does.
    ///
    /// **Tied whole, it is asked for again once.** Every declaration its texts reach is asked for before any of it is made, so each of these would close a cycle in its turn; tied so, a recursion of hundreds has the whole of it asked for again at each member.
    ///
    /// **`None` leaves the cycle as it was met**: where one of them is finished, which the texts alone hold to be of it; where one stands in a recursion of the baseline's, which is taken apart first; and where together they can be no recursion, since what is refused is told by the cycle the walk met.
    fn shown_around(&self, leader: usize) -> Option<(usize, BTreeSet<usize>)> {
        let shown = self
            .shown
            .get_or_init(|| self.recursions.shown(self.undecided().as_ref()));
        let (mut whole, mut read) = (BTreeSet::new(), BTreeSet::new());
        let mut pending = vec![leader];
        loop {
            while let Some(next) = pending.pop() {
                if self.standing(next) == Standing::Finished
                    || self.recursions.stands_inherited(next)
                {
                    return None;
                }
                if !whole.insert(next) {
                    continue;
                }
                for member in self.recursions.members(next) {
                    // Each recursion the texts show is read once, by whichever of it is met first.
                    if let Some(shown) = shown.get(&member)
                        && read.insert(shown[0])
                    {
                        pending.extend(shown.iter().map(|other| self.recursions.leader(*other)));
                    }
                }
            }
            let from = self
                .demanded
                .iter()
                .position(|demanded| whole.contains(demanded))
                .expect("a declaration being asked for is among those asked for");
            pending.extend(
                self.demanded[from..]
                    .iter()
                    .filter(|demanded| !whole.contains(*demanded)),
            );
            if pending.is_empty() {
                let leaders = whole.iter().copied().collect::<Vec<_>>();

                return self.recursions.joinable(&leaders).then_some((from, whole));
            }
        }
    }

    /// What `member` of a cycle needs of `next`, the declaration it asked for: its name where `member` writes it, and otherwise what an attempt at `member` reads of it.
    ///
    /// **Attempted here, whichever way it asked.** A declaration asks for another by an attempt that read it or by the trace its baseline holds, which says what was read and not why. So each member is attempted once its cycle is closed and before any of it is withheld, whatever it asked for ahead of `next` having finished: a cycle an edit closes is told as a whole compile tells it, and no record keeps a reason. The attempt is void, as every one that reads something unfinished is.
    fn need_of(&self, context: &mut Context, member: usize, next: usize) -> CycleNeed {
        let recursions = &self.recursions;
        let (names, sought) = (recursions.names(member), recursions.names(next));
        // Of a recursion's members, the one that writes the name is the one that needs it.
        for item in recursions.items(member) {
            let written = item.reaches();
            if let Some(name) = sought.iter().find(|name| written.contains(*name)) {
                return CycleNeed::new([item], recursions.items(next), *name, CycleReason::Names);
            }
        }
        let need = |name: &Global, why| {
            CycleNeed::new(recursions.items(member), recursions.items(next), *name, why)
        };

        loop {
            let mark = ItemMark::begin(context);
            context.attempt(&names);
            if !self.poisoned(member) {
                let elaborated = self.elaborated(context, member);
                came_to(context, &names, elaborated, mark);
            }
            let needs = context.take_needs();
            sample!(DEMAND_VOID, needs.len());
            // Told before the void takes out what the member registered: a goal of a premise of its own witness names that witness, which is read off the table.
            let told = sought.iter().find_map(|name| {
                let why = match needs.get(name)? {
                    Some(origin) => self.goal_of(context, member, origin),
                    None => CycleReason::Reads,
                };

                Some(need(name, why))
            });
            mark.void(context, self.definitions, &names);
            if let Some(told) = told {
                return told;
            }
            // What it read of a kept declaration not yet published is published, as for any attempt. An attempt that reads neither says nothing of `next`, which is told by its first name.
            if !self.publisher().publish_needed(context, needs.into_keys()) {
                return need(&sought[0], CycleReason::Reads);
            }
        }
    }

    /// The reason a goal of the slot `origin` names gives `declaration`, whose attempt asked it.
    fn goal_of(
        &self,
        context: &Context,
        declaration: usize,
        origin: &WitnessOrigin,
    ) -> CycleReason {
        // What a slot of a concept is to the concept, it is to its witness, and to no declaration beside it.
        let own = match (self.recursions.names(declaration).as_slice(), &origin.func) {
            (
                [witness],
                CalleeId::Function(Mention::Declaration(named)) | CalleeId::Structure(named),
            ) => context
                .spelled_witness(witness)
                .flatten()
                .is_some_and(|(concept, _)| concept == named),
            _ => false,
        };

        CycleReason::Goal {
            callee: Box::new(callee(context, &origin.func)),
            role: origin.role.clone().map(Box::new),
            own,
        }
    }

    /// The unit's declarations declaring `names`, in the order they are written.
    fn declaring<'n>(&self, names: impl IntoIterator<Item = &'n Global>) -> BTreeSet<usize> {
        names
            .into_iter()
            .filter_map(|name| self.declarations.declaration(name))
            .collect()
    }

    /// Ask for the declaration declaring `name`, where the unit declares it in another declaration than the one led by `leader`.
    fn ask(&mut self, context: &mut Context, name: &Global, leader: usize) -> Result<(), Cycle> {
        match self.declarations.declaration(name) {
            Some(declaration) => self.finished_with(context, declaration, Some(leader)),
            None => Ok(()),
        }
    }

    /// Ask for every declaration the lowered form of the one led by `leader` reaches, in the order they are written.
    fn reached(&mut self, context: &mut Context, leader: usize) -> Result<(), Cycle> {
        let dependencies = {
            profile!("demand::reached");

            self.recursions.reached(leader)
        };
        for dependency in dependencies {
            self.finished_with(context, dependency, Some(leader))?;
        }

        Ok(())
    }

    /// Whether the baseline holds what `names` declare as one item that declares nothing else.
    fn whole_in_baseline(over: Over<'_>, names: &[Global]) -> bool {
        let Some(place) = over.places.place(&names[0]) else {
            return false;
        };
        let held = over.baseline.items.names(place.item());

        held.len() == names.len() && names.iter().all(|name| held.contains(name))
    }

    /// What `declaration` asked where the baseline elaborated it, where the walk may keep it by that: the lowering kept it, the baseline holds it as one item, nothing it reaches is refused, and a witness it declares is alone at its key.
    ///
    /// **A witness is kept where it would register** ([`registers`]). A witness registers under its key as its signature elaborates; a kept one registers nothing, so it is asked here what registering would have. One that would not is attempted, and refused where a whole compile refuses it.
    fn recorded(&self, context: &Context, declaration: usize) -> Option<HeldTrace> {
        let over = self.over?;
        let names = self.recursions.names(declaration);
        let kept = names.iter().all(|name| !over.relowered.contains(name))
            && Self::whole_in_baseline(over, &names);
        let poisoned = self.poisoned(declaration);
        if !(kept && registers(context, &names)) || poisoned {
            return None;
        }

        over.traces.held(&names[0]).cloned()
    }

    /// Whether `declaration` reaches what a refused or withheld one declares, or declares a name of one, and is withheld for it.
    fn poisoned(&self, declaration: usize) -> bool {
        self.recursions
            .items(declaration)
            .any(|item| self.poison.reaches(item))
    }

    /// Whether every question of `trace`, `declaration`'s where the baseline elaborated it, is answered as it was, each asked after the declaration it is about: the first that is not ends the asking.
    ///
    /// **Asked again as it was asked.** A read of a declaration's part waited for the declaration, and is asked again after it; one that waited for nothing — whether a witness is declared at a key, whether lemmas are on offer — is asked of the walk as it stands. So asking a trace again asks for no declaration its elaboration did not wait for, and closes no cycle that elaboration would not.
    fn stands(
        &mut self,
        context: &mut Context,
        declaration: usize,
        trace: &Trace<Question, Answered>,
    ) -> Result<bool, Cycle> {
        for (question, answered) in trace.asked() {
            // A goal waits for the witness the unit declares at its key, whether it found one there or none.
            if let Question::Witness(concept, key) = question
                && let Some(declared) = context.witness_pending(concept, key)
            {
                self.ask(context, &declared, declaration)?;
            }
            if let Some(awaited) = question.awaited(answered) {
                self.ask(context, awaited, declaration)?;
            }
            if !self.answered(context, question, answered) {
                return Ok(false);
            }
        }

        Ok(true)
    }

    /// Whether `question` is answered `answered` now, every declaration it is about having finished.
    fn answered(&self, context: &Context, question: &Question, answered: &Answered) -> bool {
        match question {
            Question::Lemmas => *answered == Answered::Whether(context.offers_lemmas()),
            Question::WitnessDeclared(concept, key) => {
                *answered == Answered::Whether(context.witness_stands(concept, key))
            }
            // The witness found is read by its signature, which the table holds beside its name.
            Question::Witness(concept, key) => {
                let found = context.witness_standing(concept, key);

                *answered == Answered::Witness(found)
                    && found.is_none_or(|witness| self.held(&Question::Signature(witness)))
            }
            part => self.held(part),
        }
    }

    /// Whether the part of a declaration that `question` asks is as the baseline holds it: a kept declaration's is, the walk held it or not, one elaborated again where it came out equal, and one neither the unit nor the baseline declares is another unit's or no one's, which stands where the baseline read what is read now ([`Self::read_stands`]).
    fn held(&self, question: &Question) -> bool {
        let over = self.over.expect("a trace is asked again over a baseline");
        let Some(name) = question.subject() else {
            return false;
        };

        let Some(owner) = self.recursions.owner(name) else {
            return over.places.place(name).is_none() && self.read_stands(over, name, question);
        };
        match self.held.get(&owner) {
            None => true,
            Some(held) if held.kept => true,
            Some(_) => self
                .same
                .get(name)
                .is_some_and(|same| same.answers(question)),
        }
    }

    /// Keep `declaration` as the baseline holds it: what the unit seeded for it is taken out, the baseline answers which names it declares and where from here on, and a read of any part of it publishes it first (`Publisher::publish_kept`); its trace is the baseline's own, which the walk's traces began with. No item is made for it: the unit takes the baseline's where it is assembled.
    fn keep(&mut self, context: &mut Context, declaration: usize) {
        let over = self.over.expect("a declaration is kept over a baseline");
        let names = self.recursions.names(declaration);
        for name in &names {
            context.remove_induct(name);
            context.remove_struct(name);
            context.remove_concept(name);
        }
        over.established.keep(&names);
        context.keep_declaration(&names);
        self.held_mut(declaration).kept = true;
    }

    /// What publishes a declaration the walk keeps ([`Publisher`]), for the walk and for the entry's attempt once it is done.
    pub fn publisher(&self) -> Publisher<'a> {
        Publisher {
            over: self.over,
            declarations: self.declarations,
        }
    }

    /// File `record` as the declaration declaring `names`'s, under the first: in place of the baseline's record of it, and of any record the baseline held under another of its names, which was a declaration this one now holds the name of. A record made now, or one a cabinet held, which the declaration was taken from.
    fn file(&mut self, names: &[Global], record: HeldTrace) {
        let (first, others) = names.split_first().expect("a declaration declares a name");
        self.unfile(others);
        if let (Some(over), Some(readers)) = (self.over, &mut self.readers) {
            readers.replace(*first, over.traces.of(first), Some(&**record));
        }
        self.traces.share(*first, record);
    }

    /// Take out each record the baseline held under one of `names`, with what it read: none over no baseline.
    fn unfile(&mut self, names: &[Global]) {
        let Some(over) = self.over else {
            return;
        };
        for name in names {
            if let (Some(readers), Some(held)) = (&mut self.readers, over.traces.of(name)) {
                readers.replace(*name, Some(held), None);
            }
            self.traces.forget(name);
        }
    }

    /// Note which parts of `made`, an item elaborated again over a baseline, came out as the baseline holds them.
    fn compare(&mut self, context: &Context, made: &Item) {
        let Some(over) = self.over else {
            return;
        };
        // A constructor is no definition of the item's, so the definitions are compared without them, and each is noted below as its family's entry came out.
        for (name, _) in made
            .declared()
            .into_iter()
            .filter(|(_, declared)| *declared != curios_core::Declared::Constructor)
        {
            let Some(place) = over.places.place(&name) else {
                continue;
            };
            let held = &over.baseline.items[place.item()];
            // The baseline's entry rides in the former that declares it.
            let entry = held.nominal(&name);
            let same = Same::of(
                Compared {
                    item: made,
                    classified: &context.classified(&name),
                    island: context.own_island(&name),
                },
                Compared {
                    item: held,
                    classified: over.traces.classified(&name).expect(
                        "a baseline holds the record that concludes each declaration of it",
                    ),
                    island: over.minted.island(&name),
                },
                &name,
            )
            .keying(
                entries_alike(
                    context.induct_decl(&name),
                    entry.and_then(Nominal::inductive),
                    inducts_alike,
                ),
                entries_alike(
                    context.struct_decl(&name),
                    entry.and_then(Nominal::record),
                    structs_alike,
                ),
                entries_alike(
                    context.concept(&name),
                    entry.and_then(Nominal::concept),
                    concepts_alike,
                ),
            );
            self.same.insert(name, same);
        }
        // A constructor is its family's by construction (`Item::constructors`): every part a reader asks of it is read off the family's entry, so it came out as the baseline holds it exactly where that entry did.
        for constructor in made.constructors() {
            let Some(owner) = constructor.owner() else {
                continue;
            };
            let family = Global::Authored(owner);
            let Some(place) = over.places.place(&family) else {
                continue;
            };
            let held = &over.baseline.items[place.item()];
            let alike = entries_alike(
                context.induct_decl(&family),
                held.nominal(&family).and_then(Nominal::inductive),
                inducts_alike,
            );
            self.same.insert(constructor.name, Same::alike(alike));
        }
    }

    /// Take `declaration`'s item from a record a cabinet holds for what it was lowered to, where one stands ([`TraceRecord::found`]): every answer its elaboration was given is the one the walk gives now, and every part it read digests as it did. A recursion is looked for by what all its members were lowered to, in its order. Whether one was taken.
    ///
    /// **Nothing is asked for to decide it.** A record's questions are answered of declarations finished and of other units alone, so a record that read a declaration not yet decided is passed over, and the declaration elaborated as it would have been: taking one closes no cycle and decides nothing ahead of the order its readers are counted in.
    ///
    /// **Taken as elaborated.** The item is published as its elaboration published it ([`Context::publish_adopted`]) and compared with the baseline's, and the record, which holds its binder lints as they were decided, is filed as the declaration's, complete as the cabinet held it, so the declarations that read it, the unit's record and a later filing find what they would have of an elaboration.
    fn adopted(&mut self, context: &mut Context, declaration: usize) -> bool {
        let Some(candidates) = self.over.and_then(|over| over.candidates) else {
            return false;
        };
        let names = self.recursions.names(declaration);
        if names.iter().any(|name| self.witnesses.contains(name)) || self.poisoned(declaration) {
            return false;
        }
        profile!("demand::candidates");
        let Ok(inputs) = self
            .recursions
            .members(declaration)
            .into_iter()
            .map(|member| lowered_digest(self.definitions, member))
            .collect::<Result<Vec<_>, _>>()
        else {
            return false;
        };
        let input = declaration_input(inputs);

        for record in TraceRecord::found(candidates, &input, &names[0]) {
            let Some(made) = record.made() else {
                continue;
            };
            if !self.reads_stand(context, &names, made, &record) {
                continue;
            }
            let Some(item) = candidates.blob(&made.output).and_then(item_of) else {
                continue;
            };
            if item.declared_names() != names {
                continue;
            }

            sample!("demand::adopted", record.len());
            let Concluded {
                classified, graded, ..
            } = record.concluded();
            context.publish_adopted(&item, classified, graded.as_deref());
            self.publisher().publish_formers(context, item.reaches());
            self.compare(context, &item);
            self.survivors.keep(ItemStamp(declaration), item);
            self.file(&names, Rc::clone(&record));
            return true;
        }

        false
    }

    /// Whether every question of `asked`, the declaration declaring `names` elaborated where `made` was filed, is answered now as it was, and every part it read digests as it did, each of a declaration finished or of another unit.
    fn reads_stand(
        &self,
        context: &Context,
        names: &[Global],
        made: &Made,
        asked: &Trace<Question, Answered>,
    ) -> bool {
        asked
            .asked()
            .iter()
            .zip(&made.reads)
            .all(|((question, answered), read)| match question {
                Question::Lemmas => {
                    read.is_none() && *answered == Answered::Whether(context.offers_lemmas())
                }
                Question::WitnessDeclared(concept, key) => {
                    read.is_none()
                        && *answered == Answered::Whether(context.witness_stands(concept, key))
                }
                // A witness the unit declares at the key and has not finished may yet stand there.
                Question::Witness(concept, key) => {
                    let found = context.witness_standing(concept, key);

                    context.witness_pending(concept, key).is_none()
                        && *answered == Answered::Witness(found)
                        && match found {
                            Some(witness) => {
                                self.read_now(context, names, &Question::Signature(witness))
                                    == Some(*read)
                            }
                            None => read.is_none(),
                        }
                }
                part => self.read_now(context, names, part) == Some(*read),
            })
    }

    /// What the part `question` asks reads now, as a completed record of the declaration declaring `names` holds it ([`Read`]): `None` where it cannot be told — of a declaration not finished, refused or withheld, or a part that will not digest.
    ///
    /// A part of a declaration kept is the baseline's, one made or taken now is the item the walk keeps for it, and one of another unit is the record the baseline holds of it where that unit did not move, and digested again otherwise.
    fn read_now(&self, context: &Context, names: &[Global], question: &Question) -> Option<Read> {
        let over = self.over?;
        let subject = question.subject()?;
        if names.contains(subject) {
            return Some(None);
        }
        if let Some(read) = self.now.borrow().get(question) {
            return *read;
        }

        let digest = match self.recursions.owner(subject) {
            Some(owner) => {
                if self.standing(owner) != Standing::Finished || self.poison.holds(subject) {
                    return None;
                }
                match self.held.get(&owner).is_none_or(|held| held.kept) {
                    true => part_digest(
                        over.baseline,
                        over.places,
                        |name| over.traces.classified(name),
                        |name| over.minted.island(name),
                        question,
                    ),
                    false => {
                        let item = context.carrying(self.survivors.item(subject)?.clone());
                        let place = item.placed_alone(subject)?;
                        item_part_digest(
                            &item,
                            place,
                            &context.classified(subject),
                            context.own_island(subject),
                            question,
                        )
                    }
                }
            }
            // A fixed unit's part is the compiler's, which no record holds.
            None if !over.established.recorded(subject) => {
                self.now.borrow_mut().insert(*question, Some(None));
                return Some(None);
            }
            None => match over.traces.abroad().digest(question) {
                Some(then) if over.established.unmoved(subject) => Ok(then.clone()),
                _ => over.established.part_digest(question),
            },
        };
        let read = digest
            .ok()
            .and_then(|digest| part_bytes(digest.as_deref()))
            .map(Some);
        self.now.borrow_mut().insert(*question, read);

        read
    }

    /// Elaborate `declaration` after what it reads: kept as its baseline holds it where everything it asked there is answered as it was, and otherwise attempt by attempt, until one reads nothing unfinished.
    ///
    /// **Over a baseline, decided unasked where the walk knows how** ([`Demand::unasked`]): kept where no seed reaches it, or what it waited on is decided and none of it moved, and made where it is to be made. Only a declaration asked for ahead of what it waits on, or while the vocabulary is asked for, asks its trace again.
    ///
    /// **A recursion of the baseline's that is not kept is taken apart**, and what is asked for is its first member alone: the members are found again by what they need now, as a whole compile finds them.
    fn settle(&mut self, context: &mut Context, declaration: usize) -> Result<(), Cycle> {
        let unasked = self.unasked(declaration);
        if unasked == Some(true) && self.recorded(context, declaration).is_some() {
            self.keep(context, declaration);
            return Ok(());
        }
        if unasked == Some(false) && self.recursions.stands_inherited(declaration) {
            return self.settle_apart(context, declaration);
        }
        // What its lowered form reaches is asked for first, in the order it is written, whether the declaration is then kept or made: the order a whole compile asks in, so a cycle closed through a name it writes has the members a whole compile finds.
        self.reached(context, declaration)?;

        if unasked.is_none()
            && let Some(trace) = self.recorded(context, declaration)
            && self.stands(context, declaration, &trace)?
        {
            sample!("demand::kept", trace.len());
            self.keep(context, declaration);
            return Ok(());
        }
        if self.recursions.stands_inherited(declaration) {
            return self.settle_apart(context, declaration);
        }
        if self.adopted(context, declaration) {
            return Ok(());
        }

        self.make(context, declaration)
    }

    /// Take the baseline's recursion led by `leader`, which is being asked for, apart, and settle the declaration that led it.
    fn settle_apart(&mut self, context: &mut Context, leader: usize) -> Result<(), Cycle> {
        self.take_apart(leader);
        self.held_mut(leader).standing = Standing::Demanded;

        self.settle(context, leader)
    }

    /// Elaborate `declaration`, attempt by attempt, until one reads nothing unfinished.
    fn make(&mut self, context: &mut Context, declaration: usize) -> Result<(), Cycle> {
        let names = self.recursions.names(declaration);
        let ahead = self.joined(context);
        let mut claims = match self.claim(context, ahead.as_deref(), declaration)? {
            Asked::Taken => return Ok(()),
            Asked::Make(claims) => claims,
        };

        // What the declaration will read, published ahead of its first attempt where it was kept, since each read unpublished would void an attempt: what its lowered form names, which a declaration the baseline never held, a test among them, has nothing else to go by, and what it read where the baseline elaborated it, the witness each of its questions found at a key among it, which the question names by its concept.
        if let Some(over) = self.over {
            let mut read = self.recursions.reaches(declaration);
            for (question, answered) in over.traces.of(&names[0]).map_or(&[][..], Trace::asked) {
                read.extend(question.subject().copied());
                if let Answered::Witness(Some(found)) = answered {
                    read.insert(*found);
                }
            }
            self.publisher().publish_needed(context, read);
        }

        loop {
            context.race(overtaken(&claims));
            let stood = self.stood(context, declaration);
            context.race(None);
            let needed = match stood {
                Ok(stood) => {
                    self.stand(context, declaration, &names, stood);
                    return Ok(());
                }
                Err(Void::Overtaken) => {
                    claims = match self.claim(context, ahead.as_deref(), declaration)? {
                        Asked::Taken => return Ok(()),
                        Asked::Make(claims) => claims,
                    };
                    continue;
                }
                Err(Void::Needs(needed)) => needed,
            };
            // The declaration first needed is elaborated where it has not finished, and each that was kept is published: either way, read from the context next time.
            let first = self
                .declarations
                .declaration(&needed.first)
                .expect("an attempt needs what its unit declares");
            self.finished_with(context, first, Some(declaration))?;
            self.publisher().publish_needed(context, needed.names);
        }
    }

    /// The attempt at `declaration` that stands, made in a state of its own: what stood of it where it read nothing unfinished and nobody overtook it, and otherwise, the attempt undone, why it is void. A recursion not shown to end may be attempted more than once for it ([`Turn`]).
    ///
    /// **Whoever makes a void attempt again asks for the declaration it needed first, and for no other.** An attempt goes on past a read it was not answered, so what it needs after that the attempt that stands may never read. Asked for, such a declaration would be settled before the unit's lemmas are on offer, or close a cycle and be tied into a recursion it is no part of, and which one is would follow what had finished when. Up to its first need an attempt is one that is made whatever finished when: the one that will stand, or one whose verdict says which will.
    fn stood(&self, context: &mut Context, declaration: usize) -> Result<Stood, Void> {
        let names = self.recursions.names(declaration);
        let written = self.recursions.written(declaration);
        let mut turn = Turn::First;
        // The ways a recursion not shown to end is still to be attempted in, the first of them last.
        let mut ways = Vec::new();
        // Whether the budget is why a further attempt was not made or does not stand, which a refusal that stands says.
        let mut ran_out = false;
        loop {
            // What an attempt makes is held until it is known to stand: a void attempt refused nothing and poisoned nothing.
            let mark = ItemMark::begin(context);
            match turn {
                Turn::First => context.attempt(&names),
                Turn::Further(written_as) => {
                    sample!(DEMAND_FURTHER, 1u64);
                    context.attempt_again(written_as);
                }
                Turn::Last => context.attempt_again(WrittenAs::default()),
            }
            let outcome = match self.poisoned(declaration) {
                true => Outcome::Withheld,
                false => {
                    let elaborated = self.elaborated(context, declaration);
                    if let Some(next) =
                        gives_way(context, &elaborated, turn, &mut ways, &mut ran_out)
                    {
                        mark.void(context, self.definitions, &names);
                        turn = next;
                        continue;
                    }
                    let elaborated = match ran_out {
                        true => elaborated.map_err(Error::ran_out),
                        false => elaborated,
                    };

                    came_to(context, &names, elaborated, mark)
                }
            };

            return self.concluded(context, &names, &written, outcome, mark);
        }
    }

    /// What stood of the attempt under way at the declaration declaring `names`, its items' `written` ones, which came to `outcome`; or, the attempt undone, why it is void.
    fn concluded(
        &self,
        context: &mut Context,
        names: &[Global],
        written: &[Global],
        outcome: Outcome,
        mark: ItemMark,
    ) -> Result<Stood, Void> {
        // What each written binder was opened at, read before the lints take the sites; then the binder lints, decided before the trace is taken, so what deciding what each written site binds read is the declaration's too, and before the needs are, so what it read unfinished voids the attempt as any other read of one does.
        let decided = context.needs_nothing().then(|| {
            let binders = context.binders_in(names);
            let stands = matches!(outcome, Outcome::Kept(..));

            (binders, context.lints_in(names, written, stands))
        });
        let first = context.first_need();
        let needs = context.take_needs();
        // Cut short anywhere, it was answered from there on as one that may do nothing more, whatever it read.
        if context.is_cut_short() {
            sample!(DEMAND_OVERTAKEN, 1u64);
            mark.void(context, self.definitions, names);

            return Err(Void::Overtaken);
        }
        if let Some(first) = first {
            sample!(DEMAND_VOID, needs.len());
            mark.void(context, self.definitions, names);

            return Err(Void::Needs(Needed {
                first,
                names: needs.into_keys().collect(),
            }));
        }
        let (binders, lints) = decided.expect("an attempt that needed nothing is decided of");
        let settled = context.take_settled();
        let resolved = context.take_resolved();
        let exposed = context.take_exposed();
        // What the attempt that stands asked of the declarations around it is its declaration's, and what those before it in their turns did, whose verdicts say that it is the one.
        let trace = context.take_trace();
        sample!("demand::asked", trace.len());
        // What elaboration concluded of each definition an item that stands made, filed with the record that keeps it.
        let classified = match &outcome {
            Outcome::Kept(elaborated) => elaborated
                .declared_names()
                .into_iter()
                .map(|name| (name, context.classified(&name)))
                .collect(),
            Outcome::Held { .. } | Outcome::Refused(_) | Outcome::Withheld => Vec::new(),
        };
        let graded = match &outcome {
            Outcome::Kept(elaborated) => elaborated
                .declared_names()
                .iter()
                .find_map(|name| context.graded(name))
                .map(|(graded, _)| Box::new(graded.clone())),
            Outcome::Held { .. } | Outcome::Refused(_) | Outcome::Withheld => None,
        };

        Ok(Stood {
            outcome,
            trace,
            concluded: Concluded {
                classified,
                lints,
                settled,
                binders,
                resolved,
                exposed,
                graded,
            },
            mark,
        })
    }

    /// `declaration`, which nothing withholds, elaborated in the state of the attempt just begun.
    fn elaborated(&self, context: &mut Context, declaration: usize) -> Result<Elaborated, Error> {
        let item = self.recursions.opened(context, declaration);
        // Heard while the item is judged and no further: what follows settles a report and undoes a void attempt, and judges nothing of it.
        context.open_hearing(&item.declared_names());
        let elaborated = CompilerFault::during(format!("`{}`", item.keyed()), || {
            elaborate_module_item(context, &item)
        });
        context.close_hearing();

        elaborated
    }

    /// Take what `stood` of `declaration`, which declares `names`, and file its record.
    fn stand(&mut self, context: &mut Context, declaration: usize, names: &[Global], stood: Stood) {
        let Stood {
            outcome,
            trace,
            concluded,
            mark: _,
        } = stood;
        self.file(
            names,
            Rc::new(TraceRecord::new(Traced::new(trace, concluded))),
        );
        match outcome {
            Outcome::Kept(elaborated) => {
                self.compare(context, &elaborated);
                self.survivors.keep(ItemStamp(declaration), elaborated);
            }
            // The goals are known in this attempt's state alone, which is kept for their report.
            Outcome::Held {
                item,
                sites,
                published,
            } => {
                if !published {
                    self.poison.declare(names);
                }
                self.survivors.hold(Holding {
                    state: context.set_aside(),
                    item,
                    sites,
                });
            }
            Outcome::Refused(error) => {
                self.poison.declare(names);
                self.survivors.refuse(ItemStamp(declaration), error);
            }
            Outcome::Withheld => {
                self.poison.declare(names);
                withhold(context, names);
            }
        }
    }
}

/// The turn an attempt in its `turn` that came to `elaborated` gives way to, which only an attempt at a recursion does. `ways` are the ones it is still to be attempted in, which the first attempt says, and `ran_out` is raised where the budget is why one was not made or does not stand.
///
/// **The first gives way where its recursion is not shown to end and a second match of it can be written otherwise** ([`other_ways`]). One that wrote a goal does not, since its report is of what its author wrote, nor does one that needed a declaration, which is made again whole. **A further one gives way unless it was accepted and its recursion is shown to end**: what it was refused for is no error of the program's.
fn gives_way(
    context: &mut Context,
    elaborated: &Result<Elaborated, Error>,
    turn: Turn,
    ways: &mut Vec<WrittenAs>,
    ran_out: &mut bool,
) -> Option<Turn> {
    if !context.needs_nothing() {
        return None;
    }
    let next = match (turn, elaborated) {
        (Turn::Last, _) | (Turn::First, Ok(Elaborated::Held { .. })) => None,
        (_, Ok(Elaborated::Published(_))) if !context.is_undescended() => None,
        (Turn::First, _) if !context.is_undescended() => None,
        (Turn::First, _) => {
            *ways = other_ways(context, ran_out);
            ways.reverse();
            ways.pop().map(Turn::Further)
        }
        (Turn::Further(_), elaborated) => {
            *ran_out |= elaborated.as_ref().is_err_and(Error::is_exhausted);
            Some(ways.pop().map_or(Turn::Last, Turn::Further))
        }
    };

    // What was asked to answer may itself have read something unfinished, or been overtaken: the attempt is then void.
    next.filter(|_| context.needs_nothing() && !context.is_cut_short())
}

/// What an attempt at the declaration declaring `names`, begun at `mark`, came to, `elaborated` being what its item did: a refusal that stands is told, and its item taken out.
fn came_to(
    context: &mut Context,
    names: &[Global],
    elaborated: Result<Elaborated, Error>,
    mark: ItemMark,
) -> Outcome {
    match elaborated {
        Ok(Elaborated::Published(item)) => Outcome::Kept(item),
        Ok(Elaborated::Held {
            item,
            sites,
            published,
        }) => {
            // An item that could not be published by its types alone is taken out as a refused one is, and what reaches it is withheld.
            if !published && context.needs_nothing() {
                mark.undo(context, names);
            }
            Outcome::Held {
                item,
                sites,
                published,
            }
        }
        // A refusal that stands is reported, so its report is built and settled for its reader here, before what its attempt wrote is undone; a void attempt's is thrown away unbuilt, and so is one whose report read a kept declaration not yet published.
        Err(error) if context.needs_nothing() => {
            let error = error.settled(context);
            if context.needs_nothing() {
                mark.undo(context, names);
            }
            Outcome::Refused(error)
        }
        Err(error) => Outcome::Refused(error),
    }
}
