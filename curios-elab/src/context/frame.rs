//! One frame of the context: what a binder scope adds, and the scope through it, as one value.
//!
//! A frame is entered where a scope opens and left where it closes ([`Frames`]). Each holds its refinements of a variable and of any other scrutinee, the reduced spelling each of the last was settled to, why its arm is dead where it is, and whether it is an arm or a function's body.
//!
//! **A frame carries the scope through it.** A frame entered over another refers to it and carries what the local frames through it hold — the assumptions and the definitions by name, the locals and the witness binders in the order they were bound — in persistent maps it shares with the frame beneath: entering a frame copies nothing, a binding costs a map's logarithm, and a lookup asks the innermost frame and the base frame, walking no stack. The base frame is the elaboration's and carries only its own, so a frame held while a declaration is published reads the base frame as it stands. A frame's refinements are its own, which few frames register, and it links the nearest frame beneath that registers any, so a question put to every refinement in view walks only the frames that register one; and it carries the variables the frames through it refine as it carries the scope, each at its innermost refinement beside the frame that registers it, so what a variable is refined to, which variables are and whether any is are asked of the innermost frame in view and the base frame, and walk none. The keys the frames through it set aside it carries as it carries the scope, so whether an arm inside a frame set one of that frame's entries aside is a lookup and walks none. A second link reaches the frame at any depth beneath in a logarithm of the depth, as in Myers' applicative random-access stack.
//!
//! **A frame is shared.** The context holds the innermost behind a count, and so does what waits in it ([`HeldFrames`]): a parked problem where it parks, and a metavariable where it is born. Holding the innermost frame holds every frame beneath it. A frame written to while something else holds it is copied for the writer first ([`Frames`] writes through `Rc::make_mut`), which copies its own records and shares the scope's maps, so a holder has what stood and nothing written since. Only the innermost frame and the base frame are written. What a frame remembers of its guards' reduced spellings is the one thing written through a shared frame, since it is the frame's wherever the frame is held.
//!
//! **A frame is numbered where it is entered**, and a copy made for a writer keeps the number: it is the same frame with more written to it. A frame is entered at one depth over one chain of frames, so two frames at one depth that bear one number stand over the same frames, and whether the frames a metavariable was born under still stand is read off the numbers.
//!
//! **A frame may hold a name twice.** An arm assumes its own payload binder again at the type its case's solution gives it (`retype_locals`), so the locals are a list, read by the later entry, with the assumptions beside them by name.

mod frames;
pub use frames::*;

use {
    super::{BirthTelescope, Footing, Window},
    crate::DeadArm,
    curios_common::{InfixOp, Ordered, Persistent, Qualifier},
    curios_core::{
        Atom, DefinitionKind, Free, Global, HeadTag, Keys, MetavarSpine, Recursion, ReduceError,
        Subterm, Term,
    },
    curios_surface::{Lowered, WrittenAt, embed},
    std::{
        cell::RefCell,
        collections::{BTreeSet, HashMap, HashSet},
        fmt, iter,
        rc::Rc,
    },
};

/// One definition: the definiens, plus the [`DefinitionKind`] of the module item that introduced it. Every `DefEntry` — whether a plain `def`, a recursive member or one being elaborated — is treated uniformly; there is no `recursive` marker distinguishing them.
///
/// `kind` is `None` for a genuine *local* binding — a `let` binder, an opened match scrutinee, a lambda parameter — which no module item declared. It is carried rather than re-derived: the kind is elaboration metadata `into_core` attached where the item was generated, and splitting the definition's name apart to recover it would misread an ordinary definition that merely happens to sit under a generated namespace (see [`DefinitionKind`]'s own docs).
#[derive(Debug, Clone)]
pub struct DefEntry {
    term: Term,
    kind: Option<DefinitionKind>,
    /// Whether the name is withheld: a proof its item published ([`curios_core::Definition::proof`]), or a name of an item whose recursion does not descend ([`curios_core::Totality::Unfounded`]). It stays bound to `term`, which is what says which group it is a member of, and unfolds to nothing.
    withheld: bool,
    /// The depth of the frame that defines the name: what a settlement reading the definition rests on ([`Frames::begin_reads`](super::Frames::begin_reads)). No part of what the definition is, so two definitions alike in all else are one.
    depth: usize,
    /// What a local definition's term is by value, read where the name was defined ([`Context::by_value`](crate::Context::by_value)): its solved metavariables materialized and each local definition it names replaced by what that one is by value, read in place of the term wherever the certifier's spelling of a term is asked, so a chain of definitions is read once, where each link is made, and not again at every spelling. `None` for a published item's name, which is never read by value here, and for a group's member while its bodies are checked, which is read by value as its name ([`Context::define_slot`](crate::Context::define_slot)). Derived from the term and the definitions it names, so no part of what the definition is either.
    by_value: Option<Term>,
    /// The recursion it is a member of and its position there, where it is one.
    member: Option<(Recursion, usize)>,
}

impl PartialEq for DefEntry {
    fn eq(&self, other: &Self) -> bool {
        self.term == other.term && self.kind == other.kind && self.withheld == other.withheld
    }
}

impl DefEntry {
    pub fn new(term: Term, kind: Option<DefinitionKind>) -> Self {
        Self {
            by_value: None,
            term,
            kind,
            withheld: false,
            depth: 0,
            member: None,
        }
    }

    /// The entry a published item's name is bound by: `term`, withheld where `withheld`.
    pub fn published(term: Term, kind: Option<DefinitionKind>, withheld: bool) -> Self {
        Self {
            by_value: None,
            term,
            kind,
            withheld,
            depth: 0,
            member: None,
        }
    }

    /// The entry as `member` names it: a call of it stands under its name, and unfolds only on demand.
    pub fn of_member(self, member: Option<(Recursion, usize)>) -> Self {
        Self { member, ..self }
    }

    /// The recursion the name is a member of and its position there, where it is one that unfolds.
    pub fn member(&self) -> Option<(&Recursion, usize)> {
        self.member
            .as_ref()
            .filter(|_| !self.withheld)
            .map(|(recursion, index)| (recursion, *index))
    }

    /// The entry as the frame at `depth` defines it.
    pub fn defined_at(self, depth: usize) -> Self {
        Self { depth, ..self }
    }

    /// The depth of the frame that defines the name.
    pub fn depth(&self) -> usize {
        self.depth
    }

    /// The entry of a local definition with its term read by value as `by_value`, where it is defined.
    pub fn read_by_value(self, by_value: Term) -> Self {
        Self {
            by_value: Some(by_value),
            ..self
        }
    }

    /// The term by value, as it was read where the name was defined, where the name is a local definition's.
    pub fn by_value(&self) -> Option<&Term> {
        self.by_value.as_ref()
    }

    pub fn body(&self) -> &Term {
        &self.term
    }

    pub fn kind(&self) -> Option<&DefinitionKind> {
        self.kind.as_ref()
    }

    /// What the name unfolds to: its term, and nothing where it is withheld.
    pub fn reduct(&self) -> Option<&Term> {
        (!self.withheld).then_some(&self.term)
    }
}

/// A key a catch-all passed, as its author wrote it: what a report names the equation of its test by ([`ScrutineeEntry::passed`]).
#[derive(Debug, Clone)]
pub struct Passed {
    /// The value dispatched on: a character, where the test reads its code.
    pub subject: Term,
    /// The key's literal: a character as its first row writes it, and a number as its type writes one.
    pub key: Lowered,
    /// The key as the test reads it: a character's code, and of a literal a split of successors around the dispatch took apart what is left of it, `6` over the predecessor of `n` where `key` is `7`.
    pub tested: Term,
    /// The key's place among those the dispatch writes, in the order of its rows.
    pub place: usize,
}

impl Passed {
    /// Each of `keys`, a dispatch's on `subject` that no row is at hand of, by the literal it is.
    pub fn of_keys(subject: &Term, keys: &Keys) -> Vec<Self> {
        keys.literals()
            .enumerate()
            .map(|(place, (key, _))| Self {
                subject: subject.clone(),
                key: embed(&key),
                tested: key,
                place,
            })
            .collect()
    }
}

/// One stuck-application refinement: the key it is held under, which its reduced spelling is settled from, the scrutinee as *written*, and the arm's value.
#[derive(Debug, Clone)]
pub struct ScrutineeEntry {
    /// The spelling the entry is held under (`reduce`'s `key_spelling`), its levels and sorts as written: its own spelling's where it was registered, the spelling of the entry it sets aside where it withholds or restates one outside ([`Frame`]'s `entries_aside`), and where the frame held another spelling of its equation under a key it was one with then, that one's ([`Equations`]).
    pub key: Term,
    /// The scrutinee as written, a local definition under its name and a variable an arm solved as its solution: what a report prints and what the reader of facts reads.
    pub original: Term,
    pub value: Term,
    /// The scrutinee and its case as the arm wrote them, at every solution since: what a restatement starts from and a report on the arm names. `original` and `value` where the equation is recorded under the scrutinee, and apart from them where it is recorded under another term (`curios_rules::recorded_equation`).
    pub written: (Term, Term),
    /// Whether this spelling is an alias of an equation recorded under another: the scrutinee of an equation recorded under another term. The exact lookup reads it, and settlement skips it.
    pub alias: bool,
    /// Whether this entry withholds an equation rather than recording one: an arm that solves a variable leaves it under the key of every equation outside whose instance is spelled otherwise, and in place of each its own frame recorded and has restated or left naming no local (`Context::restate_equations`, `Context::withhold_closed_equations`). It keeps the equation as the arm wrote it, which a report on the arm names.
    pub withheld: bool,
    /// Whether this entry stands in for the equation its key holds in a frame outside: an arm restated that equation at its solution and the spelling came out as it was, so the recorded entry answers nothing, and is settled nothing, while this frame stands (`Context::restate_equations`). Its spelling is settled in this frame and goes with it.
    pub restates: bool,
    /// The number of the frame that last said something of the equation: the one that registered it, or the innermost whose solution changed its scrutinee or its value since. An arm that restated it unchanged is not that one, so what the entry answers marks no read of such an arm ([`Frames::watch_above`](super::Frames::watch_above)).
    pub said_by: u64,
    /// The equation the entry spells, numbered among those its frame registers: an arm registers one equation under every spelling it is met by, and a catch-all one for each key it passed. What a view withholds alone while that equation's spelling is settled again ([`Frames::withhold_equation`](super::Frames::withhold_equation)).
    pub equation: usize,
    /// Whether the equation speaks of a loop: whether one of its spellings or its value names a definition not shown to end (`Context::names_a_loop`). While one that does is in view, a term that names a loop is the scope's (`Context::of_the_scope`).
    pub of_a_loop: bool,
    /// The key whose failed test the equation is, where a catch-all passed one: a pattern its author wrote, where the equation spells a comparison nobody did. `None` for a scrutinee's case and a guard's. It stands beside the depth of the frame that catch-all is typed in, which a restatement keeps: a dispatch's keys come ahead of those of one nested in it. Reduction reads nothing of either.
    pub passed: Option<(usize, Passed)>,
}

/// Two are one where they state one equation one way: the key a report names it by, and the frame a lint asks after, are no part of what a judgment reads.
impl PartialEq for ScrutineeEntry {
    fn eq(&self, other: &Self) -> bool {
        let Self {
            key,
            original,
            value,
            written,
            alias,
            withheld,
            restates,
            said_by: _,
            equation,
            of_a_loop,
            passed: _,
        } = self;

        *key == other.key
            && *original == other.original
            && *value == other.value
            && *written == other.written
            && *alias == other.alias
            && *withheld == other.withheld
            && *restates == other.restates
            && *equation == other.equation
            && *of_a_loop == other.of_a_loop
    }
}

/// A scrutinee entry's reduced spelling once settled: the form a probe is compared at, solved metavariables materialized, which a hit holds at the probe's instance.
#[derive(Debug, Clone)]
pub struct Settled {
    pub reduct: Term,
}

/// What a settlement remembered, beside the deepest frame it read and what else it rests on: it answers only while both stand.
#[derive(Debug)]
pub struct KeptWindow {
    window: Window,
    stood: Prefix,
    footing: Footing,
}

impl KeptWindow {
    /// Whether the settlement still answers, the deepest frame it read standing where it was taken ([`Frames::take_window`]): `stands` says whether the rest of what it rests on does.
    pub fn stands(&self, stands: impl FnOnce(&Footing) -> bool) -> bool {
        stands(&self.footing)
    }

    /// The deepest frame the settlement read: what one that starts from it counts its reads from ([`Frames::begin_reads`]).
    pub fn deepest_read(&self) -> usize {
        self.stood.depth - 1
    }

    pub fn into_window(self) -> Window {
        self.window
    }
}

/// A view whose reading starts from what the last reading of it remembered, and what tells it apart from the others of its kind.
#[derive(Debug, Clone, Copy)]
pub enum KeptView {
    /// A settlement's, of an entry registered in the frame at this depth: told apart by the nearest frame beneath that registers a refinement, whose refinements it reads innermost.
    Settlement(usize),
    /// The filter's, which withholds every equation: told apart by the innermost frame in view that refines a variable, whose variables it reads innermost.
    Filter,
}

/// The frames through one that stands at one moment, as a later moment can ask whether they all still do: the stand they stand in, how many there are, and the number the last took.
///
/// A frame leaves only after every frame inside it, and no two frames take one number, so they all stand while the last does. A copy a stand holds keeps the number of the frame it copies and may hold less than that frame does now, so the stand is what tells the two apart.
#[derive(Debug, Clone, Copy)]
pub struct Prefix {
    stand: u64,
    depth: usize,
    innermost: u64,
}

/// What a settlement left for one scrutinee entry.
#[derive(Debug, Clone)]
pub struct Spelling {
    /// The reduced spelling, or `None` where reducing the key refused.
    settled: Option<Settled>,
    /// What it rests on beyond the frames outside its entry: it is what its key reduces to while that stands.
    footing: Footing,
}

impl Spelling {
    /// The entry's reduced spelling while `stands` says what it rests on beyond its frames still stands, and nothing once it does not.
    pub fn settled_while(self, stands: impl FnOnce(&Footing) -> bool) -> Option<Option<Settled>> {
        stands(&self.footing).then_some(self.settled)
    }

    /// What the spelling rests on beyond its frames.
    pub fn footing(&self) -> &Footing {
        &self.footing
    }
}

/// A scrutinee entry as the lookup that found it names it: the frame that registers it, by its depth and by the number it took where it was entered; the equation it spells, numbered among those its frame registers ([`ScrutineeEntry::equation`]); and the place it holds among the frame's entries ([`Equations`]).
///
/// **A depth and a place do not name an entry.** A frame's depth is taken again once the frame has left, where its number never is, and a key registered again in one frame is another entry, of a later equation. So a name is made where an entry is found and handed on whole, and nothing that reads an entry's spelling finds the entry again by where it stood.
///
/// **Named by its place and never by its key.** A key is a spelling its levels are open in, and two keys apart in them alone are two entries or one as the solver stands where they were registered, which is the frame's to say, once; a name holds what the frame said.
///
/// **Only the frames make one** ([`Frames::visible_scrutinee_entries`], [`Frames::added_alone`]), as they list the entries in view and as they answer the equation a height adds.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct EntryName {
    depth: usize,
    number: u64,
    equation: usize,
    place: i64,
}

impl EntryName {
    /// The name of `entry`, which `frame` holds at `place`.
    fn of(frame: &Frame, place: i64, entry: &ScrutineeEntry) -> Self {
        Self {
            depth: frame.depth,
            number: frame.number,
            equation: entry.equation,
            place,
        }
    }

    /// The depth of the frame that registers the entry.
    pub fn depth(&self) -> usize {
        self.depth
    }

    /// The equation the entry spells, numbered among those its frame registers.
    pub fn equation(&self) -> usize {
        self.equation
    }
}

/// The entry a spelling settled again is of, and the height it was settled at ([`Frame::spellings_again`]).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct EntryAt {
    pub entry: EntryName,
    pub height: Height,
}

/// A reading of a guard that ran out ([`Frame::ran_out`]).
#[derive(Debug, Clone)]
pub struct RanOut {
    /// The guard as it was read, by value and with what was solved put in: one a solution has moved since is spelled otherwise, and is read again.
    pub read: Term,
    /// What there was to spend as the reading began.
    pub spent: u64,
    /// The refusal it ended in.
    pub refusal: ReduceError,
    /// What it rests on beyond that spelling and its frames: the definitions in view, which change at once where a judgment stands on frames that define a name otherwise, and at the end of a report, nothing of which answers after it (`Context::reporting`).
    pub footing: Footing,
}

/// What a settlement of an entry's spelling again, at a height past its own, left: its spelling there, beside the entry's own spelling it was reduced on from.
///
/// **It answers only while that is still the entry's own.** An entry's own spelling is settled again where what it rests on moves (a solution landing where it held an unsolved metavariable, a rewrite of levels, an answer withdrawn), and a spelling reduced on from the one before is no reduct of the new one; its own footing reads only what its own reduction met.
#[derive(Debug, Clone)]
pub struct SpelledAgain {
    /// The own spelling's reduct it was reduced on from, or `None` where that one refused.
    from: Option<Term>,
    spelling: Spelling,
    /// What the reduction that settled it put to the entries in view, shared with each height it was kept at: a spelling one height up is the same reduction where the equation that height adds answers none of it (`reduce`'s `kept_spelling`).
    probes: Rc<Probes>,
    /// Whether it is the entry's spelling one height down as well: a spelling of another entry that read this one stands past the height only where this one does.
    unchanged: bool,
}

impl SpelledAgain {
    pub fn new(
        from: Option<Term>,
        settled: Option<Settled>,
        footing: Footing,
        probes: Rc<Probes>,
        unchanged: bool,
    ) -> Self {
        Self {
            from,
            spelling: Spelling { settled, footing },
            probes,
            unchanged,
        }
    }

    /// What the reduction that settled it put to the entries in view.
    pub fn probes(&self) -> &Rc<Probes> {
        &self.probes
    }

    /// Whether it is the entry's spelling one height down as well.
    pub fn unchanged(&self) -> bool {
        self.unchanged
    }

    /// The spelling, beside what it rests on.
    pub fn spelling(&self) -> &Spelling {
        &self.spelling
    }

    /// This spelling kept one height up, resting on `footing`: the same reduct beside the same own spelling and the same probes, and the spelling one height down as well.
    pub fn kept(&self, footing: Footing) -> Self {
        Self {
            from: self.from.clone(),
            spelling: Spelling {
                settled: self.spelling.settled.clone(),
                footing,
            },
            probes: Rc::clone(&self.probes),
            unchanged: true,
        }
    }

    /// The spelling again while `from` is still the entry's own spelling it was reduced on from, and `stands` says what it rests on still stands.
    pub fn settled_from(
        &self,
        from: &Option<Term>,
        stands: impl FnOnce(&Footing) -> bool,
    ) -> Option<Option<Settled>> {
        (self.from == *from)
            .then(|| self.spelling.clone().settled_while(stands))
            .flatten()
    }
}

/// The forms a settlement of a spelling again put to the entries in view, which a spelling kept past a height asks of the equation that height adds. The certifier's `Probes`.
///
/// **A reduction differs between two views only where it asks the entries something.** It asks at two points, before a form is taken apart and where it stopped, so a form it asked about at neither is one no entry reaches; and where the equation a height adds answers none of the forms asked and every other entry answers each as before, the reduction is the same one, step for step. The forms a conversion question or a dispatch's tests reduce pass the same points, inside the settlement.
#[derive(Debug, Default)]
pub struct Probes {
    /// Each form asked about as it stands, by an entry's key and by the key of each of its other spellings: before it was taken apart, and where it stopped.
    written: Vec<Term>,
    /// Each stuck form put to the entries' reduced spellings.
    stuck: Vec<Stuck>,
    /// The forms in `written`, so one asked twice is kept once.
    seen: HashSet<Term>,
    /// Where each form in `stuck` stands there, so one put to the spellings twice is kept once, beside what either scan of it read.
    put: HashMap<Term, usize>,
}

impl Probes {
    /// Record a form asked about as it stands.
    pub fn written(&mut self, term: &Term) {
        if self.seen.insert(term.clone()) {
            self.written.push(term.clone());
        }
    }

    /// Record a stuck form put to the reduced spellings.
    pub fn stuck(&mut self, stuck: Stuck) {
        if let Some(&at) = self.put.get(&stuck.probe) {
            let held = &mut self.stuck[at].read;
            for entry in stuck.read {
                if !held.contains(&entry) {
                    held.push(entry);
                }
            }
            return;
        }
        self.put.insert(stuck.probe.clone(), self.stuck.len());
        self.stuck.push(stuck);
    }

    /// The forms asked about as they stand.
    pub fn asked(&self) -> &[Term] {
        &self.written
    }

    /// The stuck forms put to the reduced spellings.
    pub fn stopped(&self) -> &[Stuck] {
        &self.stuck
    }
}

/// A stuck form a settlement put to the entries' reduced spellings (`reduce`'s `refined_reduct`): the form at the spelling it is compared in, and the entries its scan read, those the filter admitted for it that the scan left settled, each by its name.
#[derive(Debug)]
pub struct Stuck {
    pub probe: Term,
    pub read: Vec<EntryName>,
}

/// What a term is told apart by before it is keyed and looked up among the entries: its head key; where it has none, its slot, for a projection, or the slot it is called through, or that it is a match. Read of a key and of what a probe asks about alike, so an arm on a projection is asked for no more than a guard's head is.
///
/// **An operator is told by its field's place**, being a call through a field of its witness: the witness stands as a metavariable where the operator is written, and as what solved it in the key. `&&` and `||` at `Bool` are matches, and told as one.
///
/// The elaborator's own, since the certifier compares each term it asks about and gates none: [`Term::head_key`] says more than what a probe is gated on, the spelling a dispatch resolves to and the form a settled comparison takes being read off it in both checkers.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum KeyHead {
    Head(HeadTag),
    Slot(usize),
    /// A call of what the field at this place holds.
    SlotCall(usize),
    Match,
}

impl KeyHead {
    /// What `term` is told apart by, where it can be a key a probe asks for.
    pub fn of(term: &Term) -> Option<Self> {
        if let Some(named) = Self::named(term) {
            return Some(named);
        }
        let mut head = term;
        while let Subterm::Apply(apply) = &**head {
            head = &apply.head;
        }

        match (&**term, &**head) {
            (Subterm::Match(_), _) => Some(Self::Match),
            (_, Subterm::Proj(projection)) => Some(Self::SlotCall(projection.field.slot())),
            _ => None,
        }
    }

    /// The head key of `term`, or its slot where it is a projection, which has none, so a term with a head key is read for it alone.
    pub fn named(term: &Term) -> Option<Self> {
        if let Some(head) = term.head_key() {
            return Some(Self::Head(head));
        }
        match &**term {
            Subterm::Proj(projection) => Some(Self::Slot(projection.field.slot())),
            _ => None,
        }
    }
}

/// A frame's case equations, persistent: a clone shares every entry, and a registration into either leaves the other as it was. Each entry stands at the place it took where its key was first registered, is read back in that order, and is found by its key's level-blind hash ([`Term::hash_up_to_universes`]).
///
/// **The order is the proof's.** The guards a proof the elaborator writes is built from are admitted as they are met, and a hash map's own order differs from one process to the next, so a frame holding two in that order would yield two proofs of one bound, by the run.
///
/// **A key is found up to its levels and held as it is spelled.** Every occurrence of a polymorphic scrutinee mints universe metavariables of its own, so a probe and the key it is a spelling of are apart in their levels until something holds them one, and the index is blind to them: the entries under one hash are the candidates a spelling may be one with, and whether it is one is asked of each where it is read — a hit's by holding the two at one instance, a registration's by whether they are one now — never answered by the index. Two keys apart in no more than their levels are two entries unless they were one where the second was registered.
///
/// **An entry is named by its place** ([`EntryName`]), which another spelling of its equation under the same key keeps.
#[derive(Clone)]
pub struct Equations {
    /// The places of the entries under each level-blind hash, in the order they were taken.
    buckets: Persistent<u64, Rc<[i64]>>,
    /// Each entry at its place.
    entries: Ordered<ScrutineeEntry>,
    /// The place the next key takes.
    next: i64,
    /// Whether an entry held here was of an equation that speaks of a loop ([`ScrutineeEntry::of_a_loop`]): what spares a view the reading of the entries of a frame that registers none.
    of_a_loop: bool,
}

impl fmt::Debug for Equations {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.entries.fmt(formatter)
    }
}

impl Equations {
    fn new() -> Self {
        Self {
            buckets: Persistent::new(),
            entries: Ordered::new(),
            next: 0,
            of_a_loop: false,
        }
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// Whether an entry held here was of an equation that speaks of a loop.
    pub fn speaks_of_a_loop(&self) -> bool {
        self.of_a_loop
    }

    /// The entry at `place`.
    pub fn at(&self, place: i64) -> Option<&ScrutineeEntry> {
        self.entries.get(place)
    }

    /// Every entry by its place, in the order the places were taken.
    pub fn iter(&self) -> impl Iterator<Item = (i64, &ScrutineeEntry)> {
        self.entries.iter()
    }

    /// The entries held under a key of `key`'s level-blind hash, by place, in the order their places were taken: those a spelling of `key` may be one with.
    pub fn candidates(&self, key: &Term) -> impl Iterator<Item = (i64, &ScrutineeEntry)> {
        self.buckets
            .get(&key.hash_up_to_universes())
            .into_iter()
            .flat_map(|places| places.iter())
            .filter_map(|place| Some((*place, self.entries.get(*place)?)))
    }

    /// Hold `entry` under its key, at the place an entry in force of its equation holds under that very key where one does, and at a place of its own otherwise; the place it takes.
    ///
    /// **One key is one entry within one equation alone.** Two equations spelled alike are two, as the certifier holds them: the later reads the earlier, and one written between them is settled with the earlier in view. An alias under its equation's own spelling adds nothing, and leaves that one standing.
    fn insert(&mut self, entry: ScrutineeEntry) -> i64 {
        self.of_a_loop |= entry.of_a_loop;
        let held = self
            .candidates(&entry.key)
            .find(|(_, held)| {
                !held.withheld && held.equation == entry.equation && held.key == entry.key
            })
            .map(|(place, held)| (place, held.alias));
        let place = match held {
            Some((place, false)) if entry.alias && !entry.withheld => return place,
            Some((place, _)) => place,
            None => {
                let place = self.next;
                self.next += 1;
                let hash = entry.key.hash_up_to_universes();
                let places = self
                    .buckets
                    .get(&hash)
                    .into_iter()
                    .flat_map(|places| places.iter().copied())
                    .chain([place])
                    .collect();
                self.buckets.insert(hash, places);
                place
            }
        };
        self.entries.insert(place, entry);

        place
    }

    /// Name each entry in force of `equation` by `passed`, the key whose test it is beside its frame's depth ([`ScrutineeEntry::passed`]).
    fn name(&mut self, equation: usize, passed: &(usize, Passed)) {
        let named = self
            .iter()
            .filter(|(_, entry)| entry.equation == equation && !entry.withheld)
            .map(|(place, entry)| {
                let entry = ScrutineeEntry {
                    passed: Some(passed.clone()),
                    ..entry.clone()
                };

                (place, entry)
            })
            .collect::<Vec<_>>();
        for (place, entry) in named {
            self.entries.insert(place, entry);
        }
    }

    /// Whether the two hold the same entries at the same places.
    fn same_as(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().eq(other.iter())
    }

    /// Whether every entry here is one `others` hold, in any of them.
    fn within<'a>(&self, others: impl Iterator<Item = &'a Self> + Clone) -> bool {
        self.iter().all(|(_, entry)| {
            others
                .clone()
                .any(|other| other.candidates(&entry.key).any(|(_, held)| held == entry))
        })
    }
}

/// One name as the scope binds it: its type, its universe context, and the place of its binding among the locals.
#[derive(Debug, Clone)]
pub struct Binding {
    type_: Term,
    place: i64,
    /// The depth of the frame that binds the name: what a settlement reading the binding rests on.
    depth: usize,
}

/// A variable's refinement as the scope through a frame carries it: the value its innermost arm gives it, beside the number of the frame that registers it, which a lookup answered by it marks.
#[derive(Clone)]
pub struct Refined {
    pub value: Term,
    pub number: u64,
}

/// The declaration whose frame stands, a group's member or one whose signature is elaborated: its name, and the module it is declared in.
#[derive(Debug, Clone, Copy)]
pub struct MemberUnderway {
    pub declaration: Global,
    pub island: Qualifier,
    /// What is elaborated of what the declaration states to whoever sees it, where that is what is.
    pub stating: Option<Stating>,
}

/// What a declaration states to whoever sees it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Stating {
    /// Its type, a former's parameters among it, or a concept's method ([`Context::within_signature`](crate::Context::within_signature)).
    Type,
    /// The fields or constructors of a representation it opens, and may keep instead ([`Context::within_representation`](crate::Context::within_representation)).
    Representation,
}

/// What a reason that no value takes an arm is told of, as the refusal it is told with stands ([`HeldFrames::ruled_out`]).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RuledOut {
    /// Whether it is one alternative of several, the arm being a case that alternative is at, and not the arm its reader wrote.
    pub alternative: bool,
    /// Whether it stands in a body typed for one alternative of an arm around it: under another a value may take it, so nothing is said of leaving it out.
    pub under_one: bool,
}

impl RuledOut {
    /// The arm its reader wrote, whatever is matched.
    pub const ARM: Self = Self {
        alternative: false,
        under_one: false,
    };

    /// Whether it stands in the body of an alternative, and is none itself: told ahead of the alternative, as what stands further in is.
    pub fn stands_inside(self) -> bool {
        self.under_one && !self.alternative
    }
}

/// Where the body of an arm of several alternatives is typed for one of them, which is under that one's cases: what the facts say there they say of that alternative, and not of the arm its reader wrote.
struct OneOfSeveral {
    /// Where the alternative is written.
    at: WrittenAt,
    /// The depth of the frames its match was entered over: the arms past it and beneath the body are the alternative's cases.
    entered: usize,
    /// The depth of the frame the body is typed in.
    body: usize,
    /// The one the match itself stands under, where it stands in the body of another.
    around: Option<Rc<OneOfSeveral>>,
}

/// One frame: what the scope it was entered for adds, and the scope through it. See the module documentation.
#[derive(Clone)]
pub struct Frame {
    /// The number the frame took where it was entered, which no other frame of the elaboration takes: a copy made for a writer keeps it.
    number: u64,
    /// Where the frame stands: the base frame at nought, and a frame entered over another one past it.
    depth: usize,
    /// The local frame this one was entered over, as it stood: `None` for the base frame and for the outermost local frame.
    beneath: Option<Rc<Frame>>,
    /// A frame further beneath, which reaching a depth takes where it does not pass the depth: chosen as Myers' applicative random-access stack chooses it, so that reaching any depth takes a logarithm of the distance ([`at`]).
    jump: Option<Rc<Frame>>,
    /// The nearest frame beneath that registers a refinement of any kind.
    refined_beneath: Option<Rc<Frame>>,
    /// How many scrutinee entries the frames beneath register, together.
    scrutinees_beneath: usize,
    /// The keys this frame and the frames beneath it set aside, each with the depth of the innermost frame that does: a frame sets a key aside where the entry it registers under it withholds or restates the equation the key holds outside ([`ScrutineeEntry::withheld`], [`ScrutineeEntry::restates`]). Shared with the frame beneath as the scope is, so whether an arm standing inside a frame set one of its entries aside is one lookup, and none where no arm set any.
    ///
    /// **Held as spelled.** An entry that sets one outside aside is held under that entry's own key ([`ScrutineeEntry::key`]), the very term, so this names the entries it sets aside and compares no two spellings.
    entries_aside: Persistent<Term, usize>,
    /// What each key this frame and the frames beneath it register is told apart by ([`KeyHead`]), or, for the base frame, each of its own: shared with the frame beneath as the scope is, so whether some key is told apart as a form is takes one lookup, and a frame that leaves takes its own with it.
    heads: Persistent<KeyHead, ()>,
    /// The nearest frame beneath that is an arm refining its scrutinee to a case.
    armed_beneath: Option<Rc<Frame>>,
    /// The nearest frame beneath that is an arm whose match was not written at the parts of its scrutinee ([`Frame::at_parts`]).
    naming_beneath: Option<Rc<Frame>>,
    /// The nearest frame beneath that refines a variable.
    refining_beneath: Option<Rc<Frame>>,
    /// Every name the local frames through this one assume, at its innermost binding — or, for the base frame, the names it assumes itself.
    assumptions: Persistent<Free, Binding>,
    /// Every name the local frames through this one define, at its innermost definition — or the base frame's own.
    definitions: Persistent<Free, DefEntry>,
    /// What each name the local frames through this one take for a function elaboration writes stands for, as a reader writes it: `q.0` of the parameter a record's first field is ([`Frames::hand`](super::Frames::hand)). A report's alone, since typing knows such a name by its type and by what its arm solves.
    handed: Persistent<Free, Term>,
    /// Whether this frame defines a name itself, which its leaving reports.
    defines: bool,
    /// The locals of the local frames through this one in binding order, a name bound twice at both places — or the base frame's own.
    locals: Ordered<(Free, Term)>,
    /// The place the next local takes, and the first place this frame bound itself.
    next_local: i64,
    first_local: i64,
    /// Each name the local frames through this one bind, once, at its innermost binding and in binding order, beside the identity spine over them: what a metavariable born where this frame is innermost is born over, shared, so a birth costs nothing more than the one before it. The base frame keeps neither, its names being no metavariable's binders.
    ///
    /// One entry per name: an arm assumes a generalized hypothesis again under its case-specialized type (`retype_locals`), and a telescope holding a name twice would give every metavariable born there a spine with a repeated argument, which `Convert::solve` cannot invert. The innermost binding is kept, which keeps the telescope well-scoped: everything a generalized hypothesis's type can mention was generalized with it and bound again after it.
    telescope: BirthTelescope,
    spine: MetavarSpine,
    /// How many times the local frames through this one bound a name again or replaced its type: two frames over one chain that count alike bind every name the frame beneath both binds as it does ([`Frames::binds_as`](super::Frames::binds_as)).
    rebound: usize,
    /// The depth of the innermost frame, of this one and those beneath, that binds a local of a frame outside it again at another type. No equation registered outside that frame answers while it stands ([`Frames::withheld_inside`](super::Frames)): what it settled to there would rest on the frame's types and outlive them.
    retyped_at: Option<usize>,
    /// The `use`-plicity binders among the locals, in binding order: resolution's search space, scanned innermost first.
    witnesses: Ordered<(Free, Term)>,
    next_witness: i64,
    /// Counterfactual match-arm refinements of a variable (`refine_head`), kept beside the definitions but suppressible: re-validation of a metavariable solution must keep stable definitions yet ignore these.
    refinements: Persistent<Free, Term>,
    /// Every variable the local frames through this one refine, at its innermost refinement — or, for the base frame, each of its own: carried as the definitions are, so what a variable is refined to is asked of the innermost frame in view and of the base frame, whatever the depth of the scope. Written with `refinements`, by [`Frame::refine`] alone.
    refined_variables: Persistent<Free, Refined>,
    /// Counterfactual refinements of every scrutinee that is no variable — a stuck application (`classify(c)`, `Nat/in_range(...)`) or a projection (`p.0`). Held under the scrutinee by value, nothing of it reduced (`reduce`'s `key_spelling`), and found by its hash up to its levels ([`Equations`]); an occurrence that surfaces spelled differently is met at the entry's reduced spelling (`scrutinee_spellings`). The term-keyed analogue of the store above, suppressed by the same flag.
    refinement_scrutinees: Equations,
    /// Each scrutinee with its case, as its arm wrote them, that the local frames through this one assumed and recorded nothing of, the two being one term already or the case always read through the scrutinee (`curios_rules::recorded_equation`). Shared with the frame beneath as the scope is. No reader of an equation asks them: a report on an arm does ([`HeldFrames::unrecorded`]).
    unrecorded: Ordered<(Term, Term)>,
    /// What each catch-all among the local frames through this one is past constructors of, beside which those are, and recorded nothing of.
    passed_over: Ordered<(Term, Rc<[Atom]>)>,
    /// Each scrutinee entry's *reduced* spelling once a probe has asked for it, by its place — `reduce::refined_reduct`'s memo, the elaborator's copy of the certifier's per-entry reduct.
    ///
    /// **It lives as long as its entry, and is forgotten by what can change what its key reduces to.** A spelling is settled with its entry's frame and every frame inside it withheld, and read only through the window, so it rests on the refinements of the frames outside its entry — which cannot change while the entry stands: a registration lands in the innermost frame, and a frame leaves after every frame inside it — and on what reduction reads of everything else: the definitions, the solutions and the universe levels. So a registration and the exit of an inner frame leave it alone, and it is forgotten with its frame and where its key is registered again; otherwise it stands while what it read of the rest does, which it is filed with ([`Footing`]): the solutions committed when it settled, all of them while it held an unsolved metavariable, the levels where it holds a universe metavariable, the answers it was given where it asked a question, and the definitions in view. A footing is read against the stores rather than walked by them, so a frame only a parked problem holds forgets as the live ones do. A fresh definition forgets the spellings naming it, as it does the reducts.
    ///
    /// **It is the frame's, behind a cell.** The live context and every judgment that stands on the frame read one memo and settle a key once between them: a spelling rests on the frames below its own, and a frame stands on the same ones wherever it is held.
    ///
    /// **Settled once for each of the two reductions**, a table for each (`Context::plainly`): a probe is compared with the spelling reduced the way the probe was, as the certifier settles an equation's reduct once for each.
    scrutinee_spellings: RefCell<[HashMap<i64, Spelling>; 2]>,
    /// The reduced spelling again of each scrutinee entry settled at a height past its own whose view this frame ends ([`Height::ends_at`]): this frame whole, or its equations below a number: under the entry's name and the height, for each of the two reductions as [`Frame::scrutinee_spellings`] is.
    ///
    /// **An arm moves what an entry outside it is spelled as, and nothing else of it.** The arm registers an equation of its own, which an entry registered outside did not read: under a guard `pick(c)` whose definition matches on `e(c)`, an arm on `e(c)` is where the guard's spelling is a case of that match. Which entries an arm's own moves is read off what each spelling's reduction asked ([`SpelledAgain`]'s probes): an entry is settled again at a height it is asked at ([`Frames::height`](super::Frames::height)), from its own spelling and with its own equation alone withheld ([`Frames::withhold_equation`](super::Frames::withhold_equation)), or kept from the height below where the equation that height adds answers none of what the spelling there asked (`reduce`'s `kept_spelling`), and none until a probe asks. The entry keeps its frame and its value, so an arm's own equation still answers before one registered outside it.
    ///
    /// **It lives as long as this frame registers nothing more.** It rests on the refinements of this frame and the frames beneath, which hold still until this one registers another, and it is forgotten there; otherwise it stands while its [`Footing`] does, as an entry's own spelling does.
    spellings_again: RefCell<[HashMap<EntryAt, SpelledAgain>; 2]>,
    /// Each guard whose reading for the facts its arm states ran out in a view this frame ends ([`Height::ends_at`]), by the guard, the height and whether its heads alone were opened (`Context::reading_guard`), whichever of the two reductions read it, since a proof is sought under the one: every bound in the guard's scope would read it as far again.
    ///
    /// **It says that so much is not enough, and nothing of what the guard comes to**: with more to spend the guard is read, and what is noted then is the more. It rests on this frame and the frames beneath as [`Frame::spellings_again`] does, and goes with it.
    ran_out: RefCell<HashMap<(EntryAt, bool), RanOut>>,
    /// What the last settlement made under this frame's refinements remembered, of each of the two reductions: the settlement of an entry registered in a frame this is the nearest one beneath to register a refinement, or, kept by the base frame, of one no frame beneath refines. The next settlement made under them starts from it (`Caches::enter_window`).
    ///
    /// **It rests on the refinements it read, and on the deepest frame it read.** Every settlement of such an entry withholds the frames from its entry's inwards and reads the refinements of this frame and the frames beneath, which hold still while this one registers nothing more: a registration, and an equation withheld, land in the innermost frame and forget what is kept here. But what a settlement remembers is not its key's alone: a stuck form put to an entry is the probe's, and names what the frames inside stand for, a local definition under a label another frame may define again among them. So the window is filed with the deepest frame it read ([`Prefix`], `Frames::begin_reads`) and answers only while that frame still stands, and with a footing that reads every part, since its reducts are many.
    ///
    /// **Shared by the frame's copies**, which the prefix tells apart where a stand holds one.
    settled_windows: Rc<RefCell<[Option<KeptWindow>; 2]>>,
    /// What the filter's last reading remembered where this frame is the innermost in view that refines a variable, of each of the two reductions, or, kept by the base frame, where none does. The next reading there starts from it.
    ///
    /// **It rests on the variables refined, and not on the equations.** The filter reads with every equation withheld, so a frame inside that registers one alone changes nothing it reads, and the variables this frame and the frames beneath refine hold still until this one refines another, which forgets what is kept here. A frame inside that refines a variable is the innermost in its turn and keeps its own. Like a settlement's, it answers only while the deepest frame it read stands and its footing does, and the frame's copies share it.
    filter_windows: Rc<RefCell<[Option<KeptWindow>; 2]>>,
    /// Why the innermost arm through this frame is never taken, where it is an arm its scrutinee's indices rule out. The reason is known where the arm opens, and an implicit bound nothing discharges under it is reported once the arm has closed, so it is kept here for the metavariable born there to read ([`HeldFrames::dead_arm`]), beside the depth of that arm's frame.
    dead_arm: Option<(usize, Rc<DeadArm>)>,
    /// Whether this frame or one beneath is an arm that holds the value matched to a case at another type than the value's own, an index equation being left standing: `cons(k, _)`, a `Vect(k + 1)`, for `v : Vect(List/length(xs))`. A term that names the value may then be none once the case is read in its place, as the certifier reads it, so what is built on such a term asks there first.
    case_apart: bool,
    /// The alternatives this frame and those beneath are typed for, innermost first.
    alternatives: Option<Rc<OneOfSeveral>>,
    /// The frames outside the outermost right side of a `&&` or a `||` this frame stands in, where it stands in one: those a bound asked here is asked on first, where no left side says anything.
    outside_right_sides: Option<HeldFrames>,
    /// The operator the frame is the right side of, where it is one's: the arm it is, its reader wrote none of, and a report tells it by the operator.
    right_side_of: Option<InfixOp>,
    /// The guard and the case of the arm the frame is, where it is an arm that refines its scrutinee to a case — `None` for every other frame. Whether a value reaches such an arm is found by reducing its guard, which nothing does where the arm opens: it is asked where an error leaves the arm, and where a bound nothing discharges under it is given up ([`HeldFrames::arms`]).
    arm: Option<(Term, Term)>,
    /// Whether the arm's match is written at the parts its scrutinee is known to hold, so that the arm gives them no name of its own. A match that looks for the arm that does passes over it, and over any number of such arms at once ([`HeldFrames::naming_arms`]).
    at_parts: bool,
    /// Whether the frame holds the names a match binds above itself (`Scrutinee::named_above`), which state none of its cases: a lookup answered from it is no read of a case, and a proof that names one of them is ([`Frames::mark_named`](super::Frames::mark_named)).
    above_a_match: bool,
    /// Whether this frame or one beneath is a function's body, whose result type is the region a `!` within it sequences in. Known where the body opens, and read where a `!` there is refused, which may be a retry standing on the frame.
    body: bool,
    /// The result of the function whose body this frame or the innermost beneath it that is one is, where its author wrote it beside the function ([`Expectation::stated`](crate::Expectation::stated)). `None` where whoever takes the function fixes what it answers.
    result: Option<Term>,
    /// The member this frame or the innermost beneath it that says so was entered for, where a group elaborates: whose written binders are counted, whose unbound names are asked about and whose module is stood in. The frame's, so that what waits in it is resumed as that member's, whichever member is under way by then.
    member: Option<MemberUnderway>,
}

impl Frame {
    /// The base frame, which persists for the whole elaboration.
    pub fn base() -> Self {
        Self::entered(0, None)
    }

    /// The frame entered as `number` over `beneath`, the innermost local frame, where one stands: it carries the scope through `beneath`.
    pub fn entered(number: u64, beneath: Option<&Rc<Frame>>) -> Self {
        let Some(beneath) = beneath else {
            return Self {
                number,
                depth: usize::from(number != 0),
                beneath: None,
                jump: None,
                refined_beneath: None,
                scrutinees_beneath: 0,
                entries_aside: Persistent::new(),
                heads: Persistent::new(),
                armed_beneath: None,
                naming_beneath: None,
                refining_beneath: None,
                assumptions: Persistent::new(),
                definitions: Persistent::new(),
                defines: false,
                locals: Ordered::new(),
                next_local: 0,
                first_local: 0,
                rebound: 0,
                retyped_at: None,
                telescope: BirthTelescope::default(),
                spine: MetavarSpine::new(),
                witnesses: Ordered::new(),
                next_witness: 0,
                refinements: Persistent::new(),
                refined_variables: Persistent::new(),
                refinement_scrutinees: Equations::new(),
                unrecorded: Default::default(),
                passed_over: Default::default(),
                scrutinee_spellings: Default::default(),
                spellings_again: Default::default(),
                ran_out: Default::default(),
                settled_windows: Default::default(),
                filter_windows: Default::default(),
                dead_arm: None,
                case_apart: false,
                alternatives: None,
                outside_right_sides: None,
                right_side_of: None,
                arm: None,
                at_parts: false,
                above_a_match: false,
                handed: Persistent::new(),
                body: false,
                result: None,
                member: None,
            };
        };

        Self {
            number,
            depth: beneath.depth + 1,
            beneath: Some(Rc::clone(beneath)),
            jump: Some(jump_over(beneath)),
            refined_beneath: match beneath.refined() {
                true => Some(Rc::clone(beneath)),
                false => beneath.refined_beneath.clone(),
            },
            scrutinees_beneath: beneath.scrutinees_through(),
            entries_aside: beneath.entries_aside.clone(),
            heads: beneath.heads.clone(),
            armed_beneath: match beneath.arm.is_some() {
                true => Some(Rc::clone(beneath)),
                false => beneath.armed_beneath.clone(),
            },
            naming_beneath: match beneath.names_parts() {
                true => Some(Rc::clone(beneath)),
                false => beneath.naming_beneath.clone(),
            },
            refining_beneath: match beneath.refinements.is_empty() {
                true => beneath.refining_beneath.clone(),
                false => Some(Rc::clone(beneath)),
            },
            assumptions: beneath.assumptions.clone(),
            definitions: beneath.definitions.clone(),
            defines: false,
            locals: beneath.locals.clone(),
            next_local: beneath.next_local,
            first_local: beneath.next_local,
            rebound: beneath.rebound,
            retyped_at: beneath.retyped_at,
            telescope: beneath.telescope.clone(),
            spine: beneath.spine.clone(),
            witnesses: beneath.witnesses.clone(),
            next_witness: beneath.next_witness,
            refinements: Persistent::new(),
            refined_variables: beneath.refined_variables.clone(),
            refinement_scrutinees: Equations::new(),
            unrecorded: beneath.unrecorded.clone(),
            passed_over: beneath.passed_over.clone(),
            scrutinee_spellings: Default::default(),
            spellings_again: Default::default(),
            ran_out: Default::default(),
            settled_windows: Default::default(),
            filter_windows: Default::default(),
            dead_arm: beneath.dead_arm.clone(),
            case_apart: beneath.case_apart,
            alternatives: beneath.alternatives.clone(),
            outside_right_sides: beneath.outside_right_sides.clone(),
            right_side_of: None,
            arm: None,
            at_parts: false,
            above_a_match: false,
            handed: beneath.handed.clone(),
            body: beneath.body,
            result: beneath.result.clone(),
            member: beneath.member,
        }
    }

    /// Whether the frame is an arm that may name the parts of its scrutinee.
    fn names_parts(&self) -> bool {
        self.arm.is_some() && !self.at_parts
    }

    /// The nearest frame beneath that registers a refinement of any kind, where one does.
    pub fn refined_beneath(&self) -> Option<&Rc<Frame>> {
        self.refined_beneath.as_ref()
    }

    /// This frame where it refines a variable, or the nearest beneath that does, where one does.
    pub fn refining(&self) -> Option<&Frame> {
        match self.refinements.is_empty() {
            true => self.refining_beneath.as_deref(),
            false => Some(self),
        }
    }

    /// Refine the variable `name` to `value` here: the frame registers it, and the scope through it carries it in place of what a frame beneath refined the name to.
    pub fn refine(&mut self, name: Free, value: Term) {
        self.refinements.insert(name, value.clone());
        self.refined_variables.insert(
            name,
            Refined {
                value,
                number: self.number,
            },
        );
    }

    /// The windows kept on this frame: the settlements', then the filter's.
    pub fn kept_windows(&self) -> [&RefCell<[Option<KeptWindow>; 2]>; 2] {
        [&*self.settled_windows, &*self.filter_windows]
    }

    /// Whether the frame registers a refinement of any kind.
    pub fn refined(&self) -> bool {
        !self.refinements.is_empty() || !self.refinement_scrutinees.is_empty()
    }

    /// How many scrutinee entries this frame and the frames beneath it register.
    pub fn scrutinees_through(&self) -> usize {
        self.scrutinees_beneath + self.refinement_scrutinees.len()
    }

    /// Whether every refinement the frame registers, of every kind, is one of `others` registers, in any of them.
    fn within<'a>(&self, others: impl Iterator<Item = &'a Frame> + Clone) -> bool {
        self.refinements.iter().all(|(name, value)| {
            others
                .clone()
                .any(|other| other.refinements.get(name) == Some(value))
        }) && self
            .refinement_scrutinees
            .within(others.map(|other| &other.refinement_scrutinees))
    }

    /// Whether the two frames refine the same variables to the same values and register the same equations in the same order.
    fn refined_as(&self, other: &Frame) -> bool {
        self.refinements.len() == other.refinements.len()
            && self.refinements.apart_from(&other.refinements).is_empty()
            && self
                .refinement_scrutinees
                .same_as(&other.refinement_scrutinees)
    }

    /// Bind `name` at `type_`, a local after every other.
    pub fn bind(&mut self, name: Free, type_: Term) {
        let again = self.place(name, &type_);
        if self.depth == 0 {
            return;
        }
        if again {
            self.take_out(&HashSet::from([name]));
        }
        self.spine.bound(&name);
        self.telescope.bound(name, type_);
    }

    /// Bind each of `bindings` in order, as [`Frame::bind`] binds one, those bound already taken out together: what an arm retyping its locals binds.
    pub fn bind_all(&mut self, bindings: Vec<(Free, Term)>) {
        let mut again = HashSet::new();
        let mut innermost = HashMap::with_capacity(bindings.len());
        for (at, (name, type_)) in bindings.iter().enumerate() {
            if self.place(*name, type_) && !innermost.contains_key(name) {
                again.insert(*name);
            }
            innermost.insert(*name, at);
        }
        if self.depth == 0 {
            return;
        }
        self.take_out(&again);
        for (at, (name, type_)) in bindings.into_iter().enumerate() {
            if innermost[&name] == at {
                self.spine.bound(&name);
                self.telescope.bound(name, type_);
            }
        }
    }

    /// Take `names`, each bound already, out of the telescope and the spine, what stood behind them left in its order. Only what stands behind the first of them is read, so an arm that types again what was bound last costs nothing of the scope it stands in.
    fn take_out(&mut self, names: &HashSet<Free>) {
        let mut left = names.len();
        let mut behind = Vec::new();
        while left > 0 {
            let (name, type_) = self
                .telescope
                .pop()
                .expect("a name bound already stands in the telescope");
            self.spine
                .pop()
                .expect("the spine holds an entry for each binder of the telescope");
            match names.contains(&name) {
                true => left -= 1,
                false => behind.push((name, type_)),
            }
        }
        for (name, type_) in behind.into_iter().rev() {
            self.spine.bound(&name);
            self.telescope.bound(name, type_);
        }
    }

    /// Record `name`'s binding at `type_`, at the place among the locals after every other: whether the name was bound already.
    fn place(&mut self, name: Free, type_: &Term) -> bool {
        let place = self.next_local;
        self.next_local += 1;
        let held = self.assumptions.get(&name);
        let again = held.is_some();
        if held.is_some_and(|held| held.depth < self.depth && held.type_ != *type_) {
            self.retyped_at = Some(self.depth);
        }
        self.rebound += usize::from(again);
        self.locals.insert(place, (name, type_.clone()));
        self.assumptions.insert(
            name,
            Binding {
                type_: type_.clone(),
                place,
                depth: self.depth,
            },
        );

        again
    }

    /// Whether this frame binds a local of a frame outside it again at another type.
    pub fn retypes(&self) -> bool {
        self.retyped_at == Some(self.depth)
    }

    /// The telescope and the spine stated again from the locals, each name at its innermost binding: where the types of binders are replaced at their places ([`Frame::rebind_all`]).
    fn restate_scope(&mut self) {
        let locals = self
            .locals
            .iter()
            .map(|(_, local)| local)
            .collect::<Vec<_>>();
        let mut innermost = HashMap::with_capacity(locals.len());
        for (rank, (name, _)) in locals.iter().enumerate() {
            innermost.insert(name, rank);
        }

        self.telescope = BirthTelescope::default();
        self.spine = MetavarSpine::new();
        for (rank, (name, type_)) in locals.iter().enumerate() {
            if innermost[name] == rank {
                self.spine.bound(name);
                self.telescope.bound(*name, type_.clone());
            }
        }
    }

    /// Whether the innermost binding of `name` is this frame's own, rather than a frame's beneath it.
    pub fn binds_itself(&self, name: &Free) -> bool {
        self.assumptions
            .get(name)
            .is_some_and(|binding| binding.place >= self.first_local)
    }

    /// Replace the type of each of `bindings`, binders of this frame's own, at its place among the locals, with the scope restated once for them all. Panics where the frame binds one of them in none of its own.
    pub fn rebind_all(&mut self, bindings: Vec<(Free, Term)>) {
        for (name, type_) in bindings {
            assert!(
                self.binds_itself(&name),
                "'{}' is no binder of the frame that binds the others",
                name.faithful()
            );
            let mut binding = self
                .assumptions
                .get(&name)
                .cloned()
                .expect("a binder of the frame's own is bound");
            binding.type_ = type_.clone();
            self.rebound += 1;
            self.locals.insert(binding.place, (name, type_));
            self.assumptions.insert(name, binding);
        }
        if self.depth > 0 {
            self.restate_scope();
        }
    }

    /// Join `name` to the witness binders, after every other.
    pub fn witness(&mut self, name: Free, type_: Term) {
        self.witnesses.insert(self.next_witness, (name, type_));
        self.next_witness += 1;
    }
}

impl fmt::Debug for Frame {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("Frame")
            .field("number", &self.number)
            .field("depth", &self.depth)
            .field("refinements", &self.refinements)
            .field("refinement_scrutinees", &self.refinement_scrutinees)
            .field("arm", &self.arm.is_some())
            .field("body", &self.body)
            .finish_non_exhaustive()
    }
}

impl Drop for Frame {
    /// A frame nothing else holds drops the frame beneath it, and that one the next: each is taken apart here in turn rather than inside the drop of the one above, so a scope of any depth drops on a bounded stack. The links past the frame beneath name frames it holds, and only lower their counts: a frame taken out of the chain lets its own go as it drops, at the end of its turn, so none of them holds the frame taken next.
    fn drop(&mut self) {
        self.jump = None;
        self.refined_beneath = None;
        self.armed_beneath = None;
        self.naming_beneath = None;
        self.refining_beneath = None;
        self.outside_right_sides = None;
        let mut beneath = self.beneath.take();
        while let Some(frame) = beneath {
            let Ok(mut frame) = Rc::try_unwrap(frame) else {
                break;
            };
            beneath = frame.beneath.take();
        }
    }
}

/// The frame a frame entered over `parent` jumps to: `parent`'s second jump where `parent`'s two jumps span equal distances, and `parent` otherwise. Myers' rule, under which reaching any depth takes a logarithm of the distance.
fn jump_over(parent: &Rc<Frame>) -> Rc<Frame> {
    if let Some(jump) = &parent.jump
        && let Some(further) = &jump.jump
        && parent.depth - jump.depth == jump.depth - further.depth
    {
        return Rc::clone(further);
    }

    Rc::clone(parent)
}

/// The frame at `depth` beneath or at `frame`, a local frame: `None` past it and at the base frame's depth.
pub fn at(frame: &Rc<Frame>, depth: usize) -> Option<&Rc<Frame>> {
    if depth == 0 || depth > frame.depth {
        return None;
    }
    let mut frame = frame;
    while frame.depth > depth {
        frame = match &frame.jump {
            Some(jump) if jump.depth >= depth => jump,
            _ => frame
                .beneath
                .as_ref()
                .expect("a frame past the outermost local frame stands over one"),
        };
    }

    Some(frame)
}

/// The frames through `frame` that register a refinement, innermost first.
pub fn refined_through(frame: Option<&Rc<Frame>>) -> Through<'_> {
    fn link(frame: &Frame) -> Option<&Rc<Frame>> {
        frame.refined_beneath.as_ref()
    }

    Through {
        next: frame.and_then(|frame| match frame.refined() {
            true => Some(frame),
            false => link(frame),
        }),
        link,
    }
}

/// The frames through `frame` that are arms refining a scrutinee to a case, innermost first.
fn armed_through(frame: Option<&Rc<Frame>>) -> Through<'_> {
    fn link(frame: &Frame) -> Option<&Rc<Frame>> {
        frame.armed_beneath.as_ref()
    }

    Through {
        next: frame.and_then(|frame| match frame.arm.is_some() {
            true => Some(frame),
            false => link(frame),
        }),
        link,
    }
}

/// The frames through `frame` that are arms that may name the parts of their scrutinee, innermost first.
fn naming_through(frame: Option<&Rc<Frame>>) -> Through<'_> {
    fn link(frame: &Frame) -> Option<&Rc<Frame>> {
        frame.naming_beneath.as_ref()
    }

    Through {
        next: frame.and_then(|frame| match frame.names_parts() {
            true => Some(frame),
            false => link(frame),
        }),
        link,
    }
}

/// A walk down one of a frame's links.
#[derive(Clone)]
pub struct Through<'f> {
    next: Option<&'f Rc<Frame>>,
    link: fn(&Frame) -> Option<&Rc<Frame>>,
}

impl<'f> Iterator for Through<'f> {
    type Item = &'f Rc<Frame>;

    fn next(&mut self) -> Option<Self::Item> {
        let frame = self.next?;
        self.next = (self.link)(frame);
        Some(frame)
    }
}

/// The frames through `one` and through `other` that register a refinement and that the two do not share, each innermost first. A frame the two share is one node, and so is everything beneath it, so the walk ends at the first: it costs what stands above it on either side, and not the depth of the scope.
pub fn refined_apart<'f>(
    one: Option<&'f Rc<Frame>>,
    other: Option<&'f Rc<Frame>>,
) -> [Vec<&'f Frame>; 2] {
    let mut one = refined_through(one).peekable();
    let mut other = refined_through(other).peekable();
    let mut apart = [Vec::new(), Vec::new()];
    loop {
        let depths = match (one.peek(), other.peek()) {
            (None, None) => return apart,
            (Some(ours), Some(theirs)) if Rc::ptr_eq(ours, theirs) => return apart,
            (ours, theirs) => (
                ours.map(|frame| frame.depth),
                theirs.map(|frame| frame.depth),
            ),
        };
        if depths.0 >= depths.1 {
            apart[0].extend(one.next().map(|frame| &**frame));
        }
        if depths.1 >= depths.0 {
            apart[1].extend(other.next().map(|frame| &**frame));
        }
    }
}

/// Whether `live`, the innermost local frame that stands, stands over the frames `held` ends in: at `held`'s depth stands the same frame, by its number, with the refinements it had where it was held, and so beneath it. What is added past them, binders and definitions, is not asked about here.
pub fn stand(live: Option<&Rc<Frame>>, held: Option<&Rc<Frame>>) -> bool {
    let Some(mut held) = held else {
        return true;
    };
    let Some(mut live) = live.and_then(|live| at(live, held.depth)) else {
        return false;
    };
    loop {
        if Rc::ptr_eq(live, held) {
            return true;
        }
        if live.number != held.number || !live.refined_as(held) {
            return false;
        }
        match (&live.beneath, &held.beneath) {
            (Some(live_beneath), Some(held_beneath)) => {
                live = live_beneath;
                held = held_beneath;
            }
            (None, None) => return true,
            _ => return false,
        }
    }
}

/// The frames above the base as they stood where something that waits took them: a parked problem where it parks, and a metavariable where it is born. Held as the innermost of them, which holds the rest, shared with the context and with every other holder and never copied: a frame written to since was copied for its writer, so these are what stood. A judgment made for what holds them stands on them (`Context::standing_on`).
///
/// The base frame is the elaboration's and is never held: what waits with no local frame standing holds none.
#[derive(Debug, Clone, Default)]
pub struct HeldFrames(Option<Rc<Frame>>);

impl HeldFrames {
    pub(super) fn of(innermost: Option<&Rc<Frame>>) -> Self {
        Self(innermost.cloned())
    }

    /// The innermost frame held.
    pub(super) fn innermost(&self) -> Option<&Rc<Frame>> {
        self.0.as_ref()
    }

    /// The frames held that register a refinement, innermost first.
    pub(super) fn refined_frames(&self) -> impl Iterator<Item = &Frame> + Clone {
        refined_through(self.0.as_ref()).map(|frame| &**frame)
    }

    /// The declaration of the member of a group the frames held are of, where they are of one.
    pub fn member(&self) -> Option<&Global> {
        let member = self.0.as_ref()?.member.as_ref()?;

        Some(&member.declaration)
    }

    /// Whether a frame held binds `name` as a local: whether it is a binder of the telescope a metavariable born where the frames were held is born over.
    pub fn binds_locally(&self, name: &Free) -> bool {
        self.0
            .as_ref()
            .is_some_and(|frame| frame.assumptions.contains_key(name))
    }

    /// `telescope` with each binder a frame held binds at the type it is bound at there. A stand-in is judged on the frames two births share, so a type an arm past them gave a local is not its own: a solution that rests on it would leave the arm.
    ///
    /// `None` where a type so taken names a binder these frames bind and `telescope` lacks: the arm's `F(true)` names nothing where `F(c)` names `c`, which a telescope narrowed to what a stand-in may take can have left out.
    pub(super) fn typed_as_bound(&self, telescope: &BirthTelescope) -> Option<BirthTelescope> {
        let kept = telescope
            .iter()
            .map(|(name, _)| name)
            .collect::<BTreeSet<_>>();
        let binders = telescope
            .iter()
            .map(|(name, type_)| {
                let bound = self
                    .0
                    .as_ref()
                    .and_then(|frame| frame.assumptions.get(name))
                    .map(|bound| &bound.type_)
                    .filter(|bound| *bound != type_);
                let Some(bound) = bound else {
                    return Some((*name, type_.clone()));
                };
                let spelled = bound
                    .mentions()
                    .locals()
                    .all(|named| kept.contains(named) || !self.binds_locally(named));

                spelled.then(|| (*name, bound.clone()))
            })
            .collect::<Option<Vec<_>>>()?;

        Some(binders.into())
    }

    /// Whether no frame is held: what waits where no local frame stood.
    pub fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    /// Whether a frame held registers a refinement of any kind: the residual-constraint report notes it, and the caches are told of a judgment that stands on one.
    pub fn refined(&self) -> bool {
        refined_through(self.0.as_ref()).next().is_some()
    }

    /// Whether a frame held binds a local: what a judgment standing on these reads that the base frame does not hold.
    pub fn binds(&self) -> bool {
        self.0
            .as_ref()
            .is_some_and(|frame| !frame.locals.is_empty())
    }

    /// The `use`-plicity binders the frames hold, outermost first: the reader position a report about a metavariable born under them is spelled for.
    pub fn witnesses(&self) -> impl Iterator<Item = &(Free, Term)> {
        self.0
            .iter()
            .flat_map(|frame| frame.witnesses.iter().map(|(_, witness)| witness))
    }

    /// The locals the frames hold, outermost first: the binders a report about what was judged under them spells a global past, where one's written name is the global's spelling.
    pub fn locals(&self) -> impl Iterator<Item = &Free> {
        self.0
            .iter()
            .flat_map(|frame| frame.locals.iter().map(|(_, (name, _))| name))
    }

    /// The terms a judgment standing on these frames reads of its scope: the type of each binder, a `use` premise among them, what each local definition and each refined variable stands for, and each guard with the case it was taken at.
    pub fn terms(&self) -> impl Iterator<Item = &Term> {
        let bound = self.0.iter().flat_map(|frame| {
            let types = frame.telescope.iter().map(|(_, type_)| type_);
            let definitions = frame.definitions.iter().map(|(_, entry)| entry.body());

            types.chain(definitions)
        });
        let refined = refined_through(self.0.as_ref()).flat_map(|frame| {
            let variables = frame.refinements.iter().map(|(_, value)| value);
            let guards = frame
                .refinement_scrutinees
                .iter()
                .flat_map(|(_, entry)| [&entry.original, &entry.value]);

            variables.chain(guards)
        });

        bound.chain(refined)
    }

    /// Why the innermost arm among the frames is never taken, where its scrutinee's indices rule one out: an implicit born there and never solved is reported with it once the arm has closed, beside what it is told of here.
    pub fn dead_arm(&self) -> Option<(RuledOut, &Rc<DeadArm>)> {
        let (depth, dead) = self.0.as_ref()?.dead_arm.as_ref()?;

        Some((self.ruled_out_at(*depth), dead))
    }

    /// The frames the innermost one held was entered over: for an arm's, those outside the arm.
    pub fn outside(&self) -> Self {
        Self(self.0.as_ref().and_then(|frame| frame.beneath.clone()))
    }

    /// The equations the innermost frame held withholds, aliases left out: for an arm's, those of the guards around it that what it solved restates or leaves naming no local.
    pub(crate) fn withheld(&self) -> Vec<ScrutineeEntry> {
        self.0
            .iter()
            .flat_map(|frame| frame.refinement_scrutinees.iter().map(|(_, entry)| entry))
            .filter(|entry| entry.withheld && !entry.alias)
            .cloned()
            .collect()
    }

    /// What the arms among the frames assumed and recorded nothing of, outermost first: each scrutinee with its case.
    pub(crate) fn unrecorded(&self) -> Vec<(Term, Term)> {
        self.0
            .iter()
            .flat_map(|frame| frame.unrecorded.iter().map(|(_, written)| written.clone()))
            .collect()
    }

    /// How deep the innermost frame held is: none is held at the base's.
    pub(super) fn depth(&self) -> usize {
        self.0.as_ref().map_or(0, |frame| frame.depth)
    }

    /// Whether the innermost frame of `arm` is one of these.
    pub fn stand_in(&self, arm: &HeldFrames) -> bool {
        let (Some(held), Some(arm)) = (&self.0, &arm.0) else {
            return false;
        };

        at(held, arm.depth).is_some_and(|frame| frame.number == arm.number)
    }

    /// Where each alternative the frames are typed for is written, innermost first: what a report made once its arm has closed knows of them.
    pub fn alternatives(&self) -> impl Iterator<Item = WrittenAt> {
        let innermost = self
            .0
            .as_ref()
            .and_then(|frame| frame.alternatives.as_deref());

        iter::successors(innermost, |one| one.around.as_deref()).map(|one| one.at)
    }

    /// What a reason that no value takes `arm`, an arm these frames stand in, is told of with a refusal that stands on them.
    pub fn ruled_out(&self, arm: &HeldFrames) -> RuledOut {
        self.ruled_out_at(arm.depth())
    }

    fn ruled_out_at(&self, arm: usize) -> RuledOut {
        let innermost = self
            .0
            .as_ref()
            .and_then(|frame| frame.alternatives.as_deref());
        let mut told = RuledOut::ARM;
        for one in iter::successors(innermost, |one| one.around.as_deref()) {
            told.alternative |= one.entered < arm && arm < one.body;
            told.under_one |= one.body < arm;
        }

        told
    }

    /// The operator the innermost frame held is the right side of, where it is one's.
    pub fn right_side_of(&self) -> Option<InfixOp> {
        self.0.as_ref()?.right_side_of
    }

    /// The arms among the frames that refine a scrutinee to a case, innermost first: each with its guard and its case, and the frames as far as its own, under which a guard around it is read, and its own on those outside ([`HeldFrames::outside`]).
    pub fn arms(&self) -> Vec<(HeldFrames, Term, Term)> {
        armed_through(self.0.as_ref())
            .filter_map(|frame| {
                let (guard, case) = frame.arm.as_ref()?;

                Some((Self(Some(Rc::clone(frame))), guard.clone(), case.clone()))
            })
            .collect()
    }

    /// [`HeldFrames::arms`] but for each whose match was written at the parts of its scrutinee, read as it is walked to: what a match looks among for the names a term's parts have. Matches on one term nested in one another are all written so but the outermost, and are passed over in one step.
    pub fn naming_arms(&self) -> impl Iterator<Item = (HeldFrames, &Term, &Term)> {
        naming_through(self.0.as_ref()).filter_map(|frame| {
            let (guard, case) = frame.arm.as_ref()?;

            Some((Self(Some(Rc::clone(frame))), guard, case))
        })
    }

    /// Whether every refinement these frames register is one `other`'s register: what containment between two birth contexts asks beside their names, since a solution resting on a guard is scoped to the arm the guard opens. Asked entry by entry of the frames the two do not share, one they share answering for itself.
    pub fn refinements_within(&self, other: &HeldFrames) -> bool {
        let [apart, _] = refined_apart(self.innermost(), other.innermost());

        apart
            .into_iter()
            .all(|frame| frame.within(other.refined_frames()))
    }

    /// The frames both hold, outermost first for as far as they are the same frames, each as `self` holds it: what a metavariable is restricted to when a solution born under `other` embeds it, `self` being the earlier of the two births, whose frames are the ones nothing was written to since.
    ///
    /// Two frames at one depth that bear one number stand over the same frames, so the frames agree up to a depth and differ past it, and the depth is found by halving.
    pub fn shared_with(&self, other: &HeldFrames) -> HeldFrames {
        let (Some(mine), Some(theirs)) = (&self.0, &other.0) else {
            return Self::default();
        };
        let agree = |depth| {
            at(mine, depth)
                .zip(at(theirs, depth))
                .is_some_and(|(mine, theirs)| mine.number == theirs.number)
        };
        let (mut agreed, mut apart) = (0, mine.depth.min(theirs.depth) + 1);
        while apart - agreed > 1 {
            let middle = agreed + (apart - agreed) / 2;
            match agree(middle) {
                true => agreed = middle,
                false => apart = middle,
            }
        }

        Self(at(mine, agreed).cloned())
    }

    /// The frames held beneath the one numbered as `frame` is, the innermost that stands: what a metavariable born in a block is restricted to where the block ends. Every frame held, where none is that one.
    pub(super) fn beneath(&self, frame: &Frame) -> HeldFrames {
        let Some(held) = &self.0 else {
            return Self::default();
        };
        match at(held, frame.depth) {
            Some(at) if at.number == frame.number => Self(at.beneath.clone()),
            _ => self.clone(),
        }
    }
}
