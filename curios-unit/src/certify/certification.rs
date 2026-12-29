//! What a walk of the certifier concluded of a unit, with what each judgment read: the record a later walk decides by which of its verdicts stand.
//!
//! **No judgment reads one.** The certifier judges over the environment it is lent and knows of no record; whoever lends it an earlier unit's declarations answers by the unit's record ([`Filed`](super::Filed)).

use {
    super::{ReadEntry, ReadTable},
    curios_common::{Blob, Digest, Facet, InKeyOrder, Recorded, Records, Sorted},
    curios_core::{
        Abroad, Applications, Definition, DefinitionKind, Global, Polarity, ReadersOf, Task,
        TaskRecord, Totality, Variance,
    },
    curios_tracing::profile,
    std::{cell::OnceCell, collections::BTreeSet, rc::Rc},
};

/// What the certifier concluded about the declarations one of its walks judged: each definition's totality, closed over what it rests on ([`Definition::closed_over`]), with what judging it read of other items, and each `induct` and `struct` entry's polarity vector.
///
/// **A version of its baseline's where its walk was over one.** Its tables are persistent and read back in the order of their names, so a walk over the unit as a baseline starts from the record it adopts verdicts from and changes it at the declarations it judges or drops alone (`Certification::revised`).
///
/// Only the walk makes one — [`certify_declarations`](super::certify_declarations) — and a later walk reads it as the verdicts on the definitions it covers: no [`Definition`] carries elaboration's. It is filed with the unit whose definitions it covers, and that unit's address is its identity: a stored unit is found only under the compiler that judged it, and the fixed prelude's record is a constant of the build that certified it. It answers for every name its unit holds, a totality for each definition and both vectors for each family and record, as every walk's record does, and is read per name where its unit is in scope ([`Filed`](super::Filed)), a name it misses being a construction bug; no reading walk takes elaboration's word for a unit.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct Certification {
    /// Each judged definition's totality: `Unfounded` where its item's recursion does not descend, and otherwise closed over what it rests on ([`Definition::closed_over`]).
    #[archived_with(InKeyOrder)]
    totalities: Sorted<Global, Totality>,
    /// How each judged definition applies its parameters, where it applies one every use of which is seen: what a later walk grades a call in a callback the definition is handed by.
    #[archived_with(InKeyOrder)]
    applications: Sorted<Global, Applications>,
    /// How each `induct` and `struct` entry the walk accepted uses its parameters, as the walk computed it: what a later walk composes through where a family it judges mentions this one. The vector the entry itself carries is elaboration's, which no walk reads.
    #[archived_with(InKeyOrder)]
    polarities: Sorted<Global, Vec<Polarity>>,
    /// How two instances of each `induct` and `struct` entry the walk accepted compare in each of its universe parameters, as the walk computed it: what a later walk compares two instances of the family by. The vector the entry itself carries is elaboration's, which the walk holds to this one and no judgment reads.
    #[archived_with(InKeyOrder)]
    variances: Sorted<Global, Vec<Variance>>,
    /// Each judged definition whose item's judgment withdrew a refused arm: what a reader of the item asks its arms by, since an arm withdrawn was typed by nothing. Nothing is filed of any other, and no judgment reads it.
    #[archived_with(InKeyOrder)]
    withdrew: Sorted<Global, ()>,
    /// What judging each definition read of other items: what a later walk over the unit decides by which of these verdicts stand, and what nothing compiled after the unit reads.
    ///
    /// **Of the unit's baseline half**, as its traces are: skipped where the record is stored, stored beside it, each definition's reads a blob ([`Certification::recorded`]), handed back where it is restored ([`Certification::with_reads`]), and read when a walk over the unit first asks.
    #[archived_skip]
    reads: Recorded<Read>,
    /// What judging each definition read, read backwards. See [`ReadBy`].
    #[archived_skip]
    read_by: OnceCell<ReadBy>,
}

/// Who read what of a certifier's record, read backwards: for each name, the definitions whose judgment read its signature, and those whose judgment asked for its body. What a walk over the record's unit as a baseline finds the declarations an edit could reach by, from the edit, where asking every definition's reads asks the whole record.
///
/// **Read off the record, never stored.** Made the first time a walk over the unit asks, and held with the record for as long as its unit is held; a walk over a baseline hands the record it files the baseline's, with the edges of every definition it judged or the module no longer holds replaced ([`ReadBy::replace`]), so a session reads no record backwards twice.
///
/// **Looked up, never walked.** Its maps are persistent and keyed by hash, so their order follows the process, and what reads them asks after one name at a time.
#[derive(Debug, Clone, Default)]
pub struct ReadBy {
    signatures: ReadersOf<Global, Global>,
    bodies: ReadersOf<Global, Global>,
}

impl ReadBy {
    /// Who read what, of what judging each definition of `by` read.
    fn of(by: &Sorted<Global, HeldReads>) -> Self {
        Self {
            signatures: ReadersOf::of(by.iter().flat_map(|(reader, reads)| {
                reads.signatures.iter().map(move |name| (*name, *reader))
            })),
            bodies: ReadersOf::of(
                by.iter().flat_map(|(reader, reads)| {
                    reads.bodies.iter().map(move |name| (*name, *reader))
                }),
            ),
        }
    }

    /// The definitions whose judgment read `name`'s signature: its type, universe scheme, registry entry or verdict.
    pub fn signature(&self, name: &Global) -> &[Global] {
        self.signatures.of_key(name)
    }

    /// The definitions whose judgment asked for `name`'s body.
    pub fn body(&self, name: &Global) -> &[Global] {
        self.bodies.of_key(name)
    }

    /// Every name some judgment read, each once, in no stated order.
    pub fn names(&self) -> impl Iterator<Item = &Global> {
        self.signatures.keys().chain(
            self.bodies
                .keys()
                .filter(|name| !self.signatures.holds(name)),
        )
    }

    /// Replace the edges of the definition `reader`: those `earlier`, what judging it read, added are taken out, and those `now`, what it reads, adds are put in. `None` on either side is a definition that was, or is, not judged.
    pub fn replace(&mut self, reader: Global, earlier: Option<&Reads>, now: Option<&Reads>) {
        self.signatures.replace(
            earlier
                .into_iter()
                .flat_map(|reads| reads.signatures.iter().copied()),
            |held| *held == reader,
            now.into_iter()
                .flat_map(|reads| reads.signatures.iter().map(move |name| (*name, reader))),
        );
        self.bodies.replace(
            earlier
                .into_iter()
                .flat_map(|reads| reads.bodies.iter().copied()),
            |held| *held == reader,
            now.into_iter()
                .flat_map(|reads| reads.bodies.iter().map(move |name| (*name, reader))),
        );
    }
}

/// What a definition's reads are completed with where its unit is filed: the identity of the item judged, the digest of each part read, and what the certifier concluded of the definition. What a later walk takes the verdict from where it judges an item of that identity and finds every part read digesting as it did.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Concluded {
    /// The identity of the item judged ([`ItemRun::identity`](curios_core::ItemRun::identity)).
    pub input: Digest,
    /// The digest of what each signature read read, in the order of the reads: `None` where nothing is recorded of it — a fixed unit's, of which no read is recorded, or a part of another unit that would not digest — and otherwise the digest, `None` within where the unit holds no such part.
    pub signatures: Vec<Option<Option<[u8; 32]>>>,
    /// The same, of each body read.
    pub bodies: Vec<Option<Option<[u8; 32]>>>,
    /// The definition's totality: `Unfounded` where its item's recursion does not descend, and otherwise closed over what it rests on ([`Definition::closed_over`]).
    pub totality: Totality,
    /// How it applies its parameters ([`Applications`]).
    pub applications: Applications,
    /// Whether its item's judgment withdrew a refused arm ([`Certification::withdrew`]).
    pub withdrew: bool,
    /// The vectors of the registry entry it is the former of, where it is a former.
    pub vectors: Option<(Vec<Polarity>, Vec<Variance>)>,
}

/// What judging a definition read as a record holds it, and once a filing completed it, what judged it and what it concluded ([`Concluded`]): shared with every version that keeps it, beside the digest it is stored under.
pub type ReadRecord = TaskRecord<Reads>;

impl Task for Reads {
    type Made = Concluded;

    const FACET: Facet = Facet::Judgment;

    const KIND: u8 = ReadTable::KIND;

    fn input(made: &Concluded) -> &Digest {
        &made.input
    }

    fn run(&self, name: &Global, made: Option<&Concluded>) -> Result<Vec<u8>, String> {
        ReadTable::run([(name, self, made)])
    }

    fn read(bytes: &[u8]) -> Result<Vec<ReadEntry>, String> {
        ReadTable::read(bytes)
    }

    fn member(bytes: &[u8], member: u32) -> Result<ReadEntry, String> {
        ReadTable::member(bytes, member)
    }

    fn fits(&self, made: &Concluded) -> bool {
        made.signatures.len() == self.signatures.len() && made.bodies.len() == self.bodies.len()
    }
}

/// What judging a definition read, as a record holds it: shared with every version that keeps it, beside the digest it is stored under.
pub type HeldReads = Rc<ReadRecord>;

/// What a walk's judgments read, held apart from what they concluded: of the items of its own unit, by name, and of the declarations of other units, each by the digest of the part read.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Read {
    /// What judging each definition read of other items: stored apart, a blob for each ([`ReadTable`]), and handed back where the record is restored ([`Records`]), what is archived with it being the rest.
    #[archived_skip]
    by: Sorted<Global, HeldReads>,
    /// What the walk read of each declaration its unit does not hold, another unit's: by the name, and whether it is the body that was read. See [`Abroad`].
    abroad: Abroad<(Global, bool)>,
}

impl Read {
    /// What judging each definition read, as the record holds it, in the order of the definitions' names: what the record stores a blob for.
    pub fn definitions(&self) -> impl Iterator<Item = (&Global, &HeldReads)> {
        self.by.iter()
    }
}

/// What a walk's judgments read restored out of what a unit stores of them: the rest, archived with the record, and what judging each definition read, a member of a run ([`ReadRecord::stored`]).
impl Records for Read {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut read = curios_archive::from_bytes::<Read>(table)?;
        for (name, record) in ReadRecord::stored(entries)? {
            read.by.insert(name, record);
        }

        Ok(read)
    }
}

/// Two records are one where they conclude the same of every definition and every entry and judging each read the same: a record's reads are part of what it says, wherever they are held.
impl PartialEq for Certification {
    fn eq(&self, other: &Self) -> bool {
        self.totalities == other.totalities
            && self.applications == other.applications
            && self.polarities == other.polarities
            && self.variances == other.variances
            && self.withdrew == other.withdrew
            && self.read() == other.read()
    }
}

impl Eq for Certification {}

/// What the certifier concluded about one definition it judged.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Certified {
    /// Whether the definition terminates: `Unfounded` where its item's recursion does not descend, and otherwise closed over what it rests on ([`Definition::closed_over`]).
    pub totality: Totality,
    /// How it applies its parameters ([`Applications`]).
    pub applications: Applications,
    /// Whether judging its item withdrew a refused arm, one no reduction takes. A recursive group is judged as one item, so an arm withdrawn in one member is every member's.
    pub withdrew: bool,
    /// What judging it read of other items. A recursive group is judged as one item, so each of its members holds the group's reads; a declaration's registry entry is accepted as part of its type former, whose entry holds what that acceptance read.
    pub reads: Reads,
}

/// The items one judgment read, and how: its type, or its body.
///
/// Recorded where the certifier consults its environment — a name's type or universe scheme, a declaration's registry entry, a definition's body — so a read counts however the judgment reached it. A remembered reduct included: every memo lives one declaration, so the bodies a remembered reduct unfolds were asked for within the judgment that hits it. A body counts as read whenever it is asked for, unfolded or not, because asking is what makes the answer depend on it.
///
/// A definition's classification also reads the verdict of every name it mentions, which the totality closure runs over, and that read is a signature read of the name: typing a mention reads its type, but a mention in an arm no reduction takes is typed by no rule, so the certifier asks the name's signature where it classifies the definition, the walk notes it, and a verdict closed over such a name is judged again once the name's verdict moves. A proof's totality reads the verdict of every name the proof reaches as it reduces, recorded the same way.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[curios_archive::archived]
pub struct Reads {
    /// The items whose type, universe scheme, registry entry or verdict was read.
    pub signatures: BTreeSet<Global>,
    /// The definitions whose body was asked for.
    pub bodies: BTreeSet<Global>,
}

impl Reads {
    /// Every name read, in either part.
    pub fn names(&self) -> impl Iterator<Item = &Global> {
        self.signatures.iter().chain(&self.bodies)
    }

    /// These reads with `other`'s beside them.
    pub fn extend(&mut self, other: Reads) {
        self.signatures.extend(other.signatures);
        self.bodies.extend(other.bodies);
    }
}

impl Certification {
    /// A record of each of `definitions`, of the vectors of each entry in `polarities` and in `variances`, and of what the walk read of each declaration of another unit, `abroad`.
    pub fn of(
        definitions: impl IntoIterator<Item = (Global, Certified)>,
        polarities: impl IntoIterator<Item = (Global, Vec<Polarity>)>,
        variances: impl IntoIterator<Item = (Global, Vec<Variance>)>,
        abroad: Abroad<(Global, bool)>,
    ) -> Self {
        let mut revision = Certification::default().revised();
        for (name, certified) in definitions {
            revision.judged(name, certified);
        }
        for (name, vector) in polarities {
            revision.polarities.insert(name, vector);
        }
        for (name, vector) in variances {
            revision.variances.insert(name, vector);
        }
        revision.abroad = abroad;

        revision.filed()
    }

    /// This record as the start of a later walk's over its unit as a baseline: every table shared, to be changed where that walk judges or drops a declaration ([`Revision`]).
    pub(crate) fn revised(&self) -> Revision {
        let read = self.read();

        Revision {
            totalities: self.totalities.clone(),
            applications: self.applications.clone(),
            polarities: self.polarities.clone(),
            variances: self.variances.clone(),
            withdrew: self.withdrew.clone(),
            by: read.by.clone(),
            abroad: read.abroad.clone(),
        }
    }

    /// This record holding `read_by` as who read what of it: the index a walk over a baseline made of the baseline's, with the edges of what it judged replaced. See [`ReadBy`].
    pub fn reading(self, read_by: ReadBy) -> Self {
        let held = OnceCell::new();
        let _ = held.set(read_by);

        Self {
            read_by: held,
            ..self
        }
    }

    /// Who read what of this record, read backwards the first time it is asked. See [`ReadBy`].
    pub fn read_by(&self) -> &ReadBy {
        self.read_by.get_or_init(|| {
            profile!("read_by::of", definitions = self.read().by.len());
            ReadBy::of(&self.read().by)
        })
    }

    /// What the walk's judgments read, read out of its bytes now where the record was restored and no walk has asked before.
    fn read(&self) -> &Read {
        self.reads
            .get()
            .unwrap_or_else(|error| panic!("a certifier's reads failed to restore: {error}"))
    }

    /// What judging each definition read, as the record holds it: stored apart from the record, each definition's reads a blob, since only a walk over its unit as a baseline reads them.
    pub fn recorded(&self) -> &Recorded<Read> {
        &self.reads
    }

    /// This record with `table` and `entries` as what judging each definition read ([`Certification::recorded`]), read when a walk over its unit first asks: what a restored record is given, since restoring it leaves it with none.
    pub fn with_reads(
        mut self,
        table: impl Into<curios_archive::Bytes>,
        entries: Vec<Blob>,
    ) -> Self {
        self.reads = Recorded::stored(table, entries);
        self
    }

    /// The polarity vector the certifier computed for the registry entry `name`, when this record holds one.
    pub fn polarities(&self, name: &Global) -> Option<&[Polarity]> {
        self.polarities.get(name).map(Vec::as_slice)
    }

    /// The variance vector the certifier computed for the registry entry `name`, when this record holds one.
    pub fn variances(&self, name: &Global) -> Option<&[Variance]> {
        self.variances.get(name).map(Vec::as_slice)
    }

    /// The certifier's classification of `name`, where this record files one.
    pub fn totality(&self, name: &Global) -> Option<Totality> {
        self.totalities.get(name).copied()
    }

    /// What a reader is told of the totality of `definition`, one of the unit this record is of: the classification of a function, a value or a type its author wrote, whose own recursion may not be shown to end.
    ///
    /// **A proof is told none.** It is closed over nothing ([`Definition::closed_over`]), so it is filed total though it rest on a loop, and that it answers on every input was shown of nothing; nothing runs a proof, and no judgment unfolds one. Neither is a witness or a test, whose body answers whoever resolves or runs it and is named by no program.
    pub fn told(&self, definition: &Definition) -> Option<Totality> {
        match definition.kind {
            DefinitionKind::Authored if !definition.proof => self.totality(&definition.name),
            DefinitionKind::Authored | DefinitionKind::Witness | DefinitionKind::Test => None,
        }
    }

    /// How `name` applies its parameters, where this record files it: a definition applying none of them, or using each it applies otherwise as well, has nothing filed.
    pub fn applications(&self, name: &Global) -> Option<&Applications> {
        self.applications.get(name)
    }

    /// Whether judging the item declaring `name` withdrew a refused arm.
    pub fn withdrew(&self, name: &Global) -> bool {
        self.withdrew.contains_key(name)
    }

    /// Every definition whose item's judgment withdrew a refused arm.
    pub fn withdrawing(&self) -> impl Iterator<Item = &Global> {
        self.withdrew.iter().map(|(name, ())| name)
    }

    /// What judging `name` read of other items, where this record files it.
    pub fn reads(&self, name: &Global) -> Option<&Reads> {
        self.read().by.get(name).map(|held| &***held)
    }

    /// What the walk read of the declarations of other units, each part by the digest it had.
    pub fn abroad(&self) -> &Abroad<(Global, bool)> {
        &self.read().abroad
    }

    /// What judging `name` read, as the record holds it: `None` where it holds none.
    pub fn held(&self, name: &Global) -> Option<&HeldReads> {
        self.read().by.get(name)
    }

    /// What judging each definition read, as the record holds it, in the order of the definitions' names: what a filing completes.
    pub fn records(&self) -> impl Iterator<Item = (&Global, &HeldReads)> {
        self.read().definitions()
    }

    /// Every classification this record holds.
    pub fn iter(&self) -> impl Iterator<Item = (&Global, Totality)> {
        self.totalities
            .iter()
            .map(|(name, totality)| (name, *totality))
    }
}

/// A certifier's record being revised by a walk over its unit as a baseline: the record's tables, shared with it, changed where the walk judges or drops a declaration ([`Certification::revised`]), and filed as a record of its own.
#[derive(Debug, Clone)]
pub struct Revision {
    totalities: Sorted<Global, Totality>,
    applications: Sorted<Global, Applications>,
    polarities: Sorted<Global, Vec<Polarity>>,
    variances: Sorted<Global, Vec<Variance>>,
    withdrew: Sorted<Global, ()>,
    by: Sorted<Global, HeldReads>,
    abroad: Abroad<(Global, bool)>,
}

impl Revision {
    /// Record what the walk concluded of `name`, which it judged.
    pub fn judged(&mut self, name: Global, certified: Certified) {
        self.totalities.insert(name, certified.totality);
        self.applied(name, certified.applications);
        self.withdrawn(name, certified.withdrew);
        self.by
            .insert(name, Rc::new(ReadRecord::new(certified.reads)));
    }

    /// Record `record`, a record a cabinet held, as what judging `name` read, and its verdict as the walk's: a definition whose verdict the walk took from it.
    pub fn adopted(&mut self, name: Global, record: HeldReads) {
        let made = record
            .made()
            .expect("a record a walk takes a verdict from holds one");
        self.totalities.insert(name, made.totality);
        self.applied(name, made.applications.clone());
        self.withdrawn(name, made.withdrew);
        self.by.insert(name, record);
    }

    /// Take out everything recorded of `name`, which the unit no longer declares.
    pub fn dropped(&mut self, name: &Global) {
        self.totalities.remove(name);
        self.applications.remove(name);
        self.withdrew.remove(name);
        self.by.remove(name);
        self.polarities.remove(name);
        self.variances.remove(name);
    }

    /// File how `name` applies its parameters, or take out what was filed where it states nothing of any ([`Applications::states_nothing`]).
    fn applied(&mut self, name: Global, applications: Applications) {
        match applications.states_nothing() {
            true => {
                self.applications.remove(&name);
            }
            false => {
                self.applications.insert(name, applications);
            }
        }
    }

    /// File whether judging the item declaring `name` withdrew a refused arm, in place of what was filed.
    fn withdrawn(&mut self, name: Global, withdrew: bool) {
        match withdrew {
            true => self.withdrew.insert(name, ()),
            false => {
                self.withdrew.remove(&name);
            }
        }
    }

    /// File the vectors of the registry entry the walk accepted under `name`, or take out the ones filed under it where it accepted none there.
    pub fn vectors(&mut self, name: Global, vectors: Option<(Vec<Polarity>, Vec<Variance>)>) {
        match vectors {
            Some((polarities, variances)) => {
                self.polarities.insert(name, polarities);
                self.variances.insert(name, variances);
            }
            None => {
                self.polarities.remove(&name);
                self.variances.remove(&name);
            }
        }
    }

    /// What the record holds of what was read of the declarations of other units.
    pub fn abroad(&self) -> &Abroad<(Global, bool)> {
        &self.abroad
    }

    /// Hold `abroad` as what was read of the declarations of other units, in place of what the record held.
    pub fn read_abroad(&mut self, abroad: Abroad<(Global, bool)>) {
        self.abroad = abroad;
    }

    /// The revised record, with who read what of it unmade until something asks.
    pub fn filed(self) -> Certification {
        Certification {
            totalities: self.totalities,
            applications: self.applications,
            polarities: self.polarities,
            variances: self.variances,
            withdrew: self.withdrew,
            reads: Recorded::held(Read {
                by: self.by,
                abroad: self.abroad,
            }),
            read_by: OnceCell::new(),
        }
    }
}
