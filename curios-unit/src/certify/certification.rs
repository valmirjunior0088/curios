//! What a walk of the certifier concluded of a unit, with the key each verdict was reached under: the record a later walk decides by which of its verdicts stand.
//!
//! **No judgment reads one.** The certifier judges over the environment it is lent and knows of no record; whoever lends it an earlier unit's declarations answers by the unit's record ([`Filed`](super::Filed)).

use {
    super::{KeyTable, Keyed},
    curios_common::{Blob, InKeyOrder, Recorded, Sorted},
    curios_core::{Applications, Definition, DefinitionKind, Global, Polarity, Totality, Variance},
};

/// What the certifier concluded about the declarations one of its walks judged: each definition's totality, closed over what it rests on ([`Definition::closed_over`]), each `induct` and `struct` entry's vectors, and the key each item was judged under.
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
    /// The key each name's item was judged under, and what the name says to whoever reaches it ([`Keyed`]): what a later walk over the unit, or over one that reads it, finds by which verdicts stand, and what nothing else compiled after the unit reads.
    ///
    /// **Of the unit's baseline half**, as its traces are: skipped where the record is stored, stored beside it ([`Certification::recorded`]), handed back where it is restored ([`Certification::with_keys`]), and read when a walk first asks.
    #[archived_skip]
    keys: Recorded<KeyTable>,
}

/// Two records are one where they conclude the same of every definition and every entry, each under the same key: a record's keys are part of what it says, wherever they are held.
impl PartialEq for Certification {
    fn eq(&self, other: &Self) -> bool {
        self.totalities == other.totalities
            && self.applications == other.applications
            && self.polarities == other.polarities
            && self.variances == other.variances
            && self.withdrew == other.withdrew
            && self.table() == other.table()
    }
}

impl Eq for Certification {}

/// What the certifier concluded about one definition it judged.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Certified {
    /// Whether the definition terminates: `Unfounded` where its item's recursion does not descend, and otherwise closed over what it rests on ([`Definition::closed_over`]).
    pub totality: Totality,
    /// How it applies its parameters ([`Applications`]).
    pub applications: Applications,
    /// Whether judging its item withdrew a refused arm, one no reduction takes. A recursive group is judged as one item, so an arm withdrawn in one member is every member's.
    pub withdrew: bool,
    /// The vectors of the registry entry it is the former of, where it is a former.
    pub vectors: Option<(Vec<Polarity>, Vec<Variance>)>,
    /// The key it was judged under, and what it says to whoever reaches it: `None` where its item was given none, as one that reaches a refused item is.
    pub keyed: Option<Keyed>,
}

impl Certification {
    /// A record of each of `definitions`.
    pub fn of(definitions: impl IntoIterator<Item = (Global, Certified)>) -> Self {
        let mut revision = Certification::default().revised();
        for (name, certified) in definitions {
            revision.judged(name, certified);
        }

        revision.filed()
    }

    /// This record as the start of a later walk's over its unit as a baseline: every table shared, to be changed where that walk judges or drops a declaration ([`Revision`]).
    pub(crate) fn revised(&self) -> Revision {
        Revision {
            totalities: self.totalities.clone(),
            applications: self.applications.clone(),
            polarities: self.polarities.clone(),
            variances: self.variances.clone(),
            withdrew: self.withdrew.clone(),
            keys: self.table().by.clone(),
        }
    }

    /// The keys, read out of their bytes now where the record was restored and no walk has asked before.
    fn table(&self) -> &KeyTable {
        self.keys
            .get()
            .unwrap_or_else(|error| panic!("a certifier's keys failed to restore: {error}"))
    }

    /// The keys, as the record holds them: stored apart from it, since only a walk over its unit, or over one that reads it, asks for them.
    pub fn recorded(&self) -> &Recorded<KeyTable> {
        &self.keys
    }

    /// This record with `table` as its keys and `verdicts` as the blobs its verdicts are filed as ([`Certification::recorded`]), the keys read when a walk first asks: what a restored record is given, since restoring it leaves it with none.
    pub fn with_keys(
        mut self,
        table: impl Into<curios_archive::Bytes>,
        verdicts: Vec<Blob>,
    ) -> Self {
        self.keys = Recorded::stored(table, verdicts);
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

    /// All this record holds of `name`: `None` where it classifies no such name.
    pub fn certified(&self, name: &Global) -> Option<Certified> {
        Some(Certified {
            totality: self.totality(name)?,
            applications: self.applications(name).cloned().unwrap_or_default(),
            withdrew: self.withdrew(name),
            vectors: self
                .polarities(name)
                .zip(self.variances(name))
                .map(|(polarities, variances)| (polarities.to_vec(), variances.to_vec())),
            keyed: self.keyed(name).copied(),
        })
    }

    /// The key `name`'s item was judged under, and what `name` says to whoever reaches it, where this record files it.
    pub fn keyed(&self, name: &Global) -> Option<&Keyed> {
        self.table().by.get(name)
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
    keys: Sorted<Global, Keyed>,
}

impl Revision {
    /// Record what the walk concluded of `name`, which it judged.
    pub fn judged(&mut self, name: Global, certified: Certified) {
        self.totalities.insert(name, certified.totality);
        self.applied(name, certified.applications);
        self.withdrawn(name, certified.withdrew);
        self.vectors(name, certified.vectors);
        match certified.keyed {
            Some(keyed) => self.keys.insert(name, keyed),
            None => {
                self.keys.remove(&name);
            }
        }
    }

    /// Take out everything recorded of `name`, which the unit no longer declares.
    pub fn dropped(&mut self, name: &Global) {
        self.totalities.remove(name);
        self.applications.remove(name);
        self.withdrew.remove(name);
        self.keys.remove(name);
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
    fn vectors(&mut self, name: Global, vectors: Option<(Vec<Polarity>, Vec<Variance>)>) {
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

    /// The revised record.
    pub fn filed(self) -> Certification {
        Certification {
            totalities: self.totalities,
            applications: self.applications,
            polarities: self.polarities,
            variances: self.variances,
            withdrew: self.withdrew,
            keys: Recorded::held(KeyTable { by: self.keys }),
        }
    }
}
