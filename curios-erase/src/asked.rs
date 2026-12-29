//! What erasing each item of a unit read of the declarations around it, kept with the unit: the record a later erasure of the same unit keeps an item's erased forms by.
//!
//! **Erasure's own record.** An item's erased forms are a function of the item and of what erasing it read: of a declaration around it, its signature and its body as the certifier that certified the unit read them; and of another item's erased forms, how a name is bound in them, or the forms whole where an evaluation ran them ([`Part`]). Each part is noted once as the item is erased ([`Asked`]), and the unit keeps each item's record as its baseline half, with the digest of each part read of a declaration it does not hold ([`AskedItems`]).
//!
//! **A part is digested by whoever reads it.** A signature and a body by the digest the certifier's walk compares its reads by ([`declared_digest`]), so a recompile compares one digest of a declaration for both; a binding and forms whole by erasure's ([`erased_digest`]).
//!
//! **Completed where it is filed, and found by the item it erased.** A cabinet's filing completes each record with the item's identity, the digest of each part read and the digest of the item's forms ([`Made`]), and names it by those, as the certifier's records are named ([`curios_common::candidate_name`]), so a later erasure of an item of that identity takes its forms out of the cabinet where every part read digests now as it did. A constructive trace, which "additionally stores the resulting value" (Mokhov, Mitchell and Peyton Jones, [Build Systems à la Carte](https://www.microsoft.com/en-us/research/wp-content/uploads/2018/03/build-systems.pdf), section 4.2.3), the value held by its identity in the cabinet beside it.

mod table;
pub use table::{ArchivedAskedTable, AskedEntry, AskedTable};

mod by;
pub use by::{AskedBy, Parts};

use {
    crate::{CertifiedUnit, ErasedUnit},
    curios_common::{Blob, Digest, Facet, Records, Sorted},
    std::{cell::RefCell, collections::BTreeSet, mem, rc::Rc},
};

/// A part of a declaration that erasing an item read.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[curios_archive::archived]
pub enum Part {
    /// Its signature as the certifier reads one: its type, its universe context, the registry entry it is the former of, its totality and the entry's vectors.
    Signature,
    /// What it unfolds to, as the certifier reads it.
    Body,
    /// How it is bound in the erased forms of the item declaring it, with the row it declares there.
    Binding,
    /// The erased forms of the item declaring it, whole, as an evaluation runs them.
    Forms,
}

impl Part {
    /// Every part, in the order a record holds them.
    pub const ALL: [Part; 4] = [Part::Signature, Part::Body, Part::Binding, Part::Forms];
}

/// What erasing an item's forms read: each part of each declaration around it, once, in the order of the names and then of the parts, which is the order a completed record digests them in.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct Asked {
    read: BTreeSet<(curios_core::Global, Part)>,
}

impl Asked {
    /// Note `part` of `name` as read.
    pub(super) fn note(&mut self, name: curios_core::Global, part: Part) {
        self.read.insert((name, part));
    }

    /// Each part read, in order.
    pub fn reads(&self) -> impl Iterator<Item = (curios_core::Global, Part)> + '_ {
        self.read.iter().copied()
    }

    /// How many parts were read.
    pub fn len(&self) -> usize {
        self.read.len()
    }

    /// Whether nothing was read.
    pub fn is_empty(&self) -> bool {
        self.read.is_empty()
    }
}

/// What a completed record holds of a read: `None` where nothing is recorded of it, a part of a fixed unit's, which a cabinet's address names; and otherwise the digest of the part, `None` within where the name holds no such part.
pub type Read = Option<Option<[u8; 32]>>;

/// What a filing completes an item's record with: what the item was, what each of its reads read and what it erased to. See the module documentation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Made {
    /// The identity of the item erased ([`curios_core::ItemRun::identity`]).
    pub input: Digest,
    /// Whether judging the item had withdrawn a refused arm, by which its erasure asked its arms ([`CertifiedUnit::withdrew`]).
    pub withdrew: bool,
    /// What each read read, in the record's order.
    pub reads: Vec<Read>,
    /// The digest of the item's erased forms, as they are stored.
    pub forms: Digest,
}

/// An item's record as a unit holds it: what erasing it read, and once a filing completed it, what it was erased from and to (`Made`). Shared with every version that keeps it, beside the digest it is stored under.
pub type AskedRecord = curios_core::TaskRecord<Asked>;

impl curios_core::Task for Asked {
    type Made = Made;

    const FACET: Facet = Facet::Erasure;

    const KIND: u8 = AskedTable::KIND;

    fn input(made: &Made) -> &Digest {
        &made.input
    }

    fn run(&self, name: &curios_core::Global, made: Option<&Made>) -> Result<Vec<u8>, String> {
        AskedTable::run([(name, self, made)])
    }

    fn read(bytes: &[u8]) -> Result<Vec<AskedEntry>, String> {
        AskedTable::read(bytes)
    }

    fn member(bytes: &[u8], member: u32) -> Result<AskedEntry, String> {
        AskedTable::member(bytes, member)
    }

    fn fits(&self, made: &Made) -> bool {
        made.reads.len() == self.len()
    }
}

/// An item's record as a unit holds it: shared with every version that keeps it.
pub type HeldAsked = Rc<AskedRecord>;

/// What erasing each of a unit's items read, by the first name the item declares, and what the items read of declarations the unit does not hold: the unit's baseline half. See the module documentation.
///
/// **A version of the baseline's.** A unit erased over a baseline holds its baseline's records with the record of each item it erased again filed in place of the one it replaces and each item it dropped taken out: the table is persistent and read back in the order of its names, so a record kept is shared, never copied.
#[derive(Debug, Clone, Default)]
#[curios_archive::archived]
pub struct AskedItems {
    /// **Stored apart, a blob for each**, and handed back where the records are restored ([`Records`]): what is archived with the unit is the rest.
    #[archived_skip]
    items: Sorted<curios_core::Global, HeldAsked>,
    /// What the items read of declarations the unit does not hold, another unit's or no one's: each part with the digest it had, `None` where the name held no such part.
    ///
    /// **What a read of another unit stands on.** A record holds no answer for a part, the declaration being the one to hold it; of a declaration of the unit that is the baseline's own, and of one of another unit it is this digest. A unit erased over a baseline asks nothing of a unit that is the one the baseline was erased after, and of any other asks each part again by what it digests to now. One table for a unit, every item of one erasure having read one scope: a part is digested once however many items read it.
    abroad: curios_core::Abroad<(curios_core::Global, Part)>,
}

impl AskedItems {
    /// File `record` as the item declaring `name` first's: another unit's record of it, held where that unit holds it, or one a cabinet held.
    pub(super) fn share(&mut self, name: curios_core::Global, record: HeldAsked) {
        self.items.insert(name, record);
    }

    /// Take out the record held under `name`, where one is: an item no longer declaring it first.
    pub(super) fn forget(&mut self, name: &curios_core::Global) {
        self.items.remove(name);
    }

    /// The record of the item declaring `name` first, as the unit holds it.
    pub(super) fn held(&self, name: &curios_core::Global) -> Option<&HeldAsked> {
        self.items.get(name)
    }

    /// Each item's record as the unit holds it, in the order of the names the items declare first: what the unit stores a blob for.
    pub fn records(&self) -> impl Iterator<Item = (&curios_core::Global, &HeldAsked)> {
        self.items.iter()
    }

    /// The digest recorded of `part` of `name`, a declaration the unit does not hold: `None` where nothing read it, `Some(None)` where the name held no such part.
    pub(super) fn abroad(&self, name: &curios_core::Global, part: Part) -> Option<&Option<String>> {
        self.abroad.digest(&(*name, part))
    }

    /// Record `digest` as what `part` of `name` had, in place of what was recorded of it.
    pub(super) fn record_abroad(
        &mut self,
        (name, part): (curios_core::Global, Part),
        digest: Option<String>,
    ) {
        self.abroad.record((name, part), digest);
    }

    /// Hold what `other` recorded of declarations its unit did not hold, in place of what this recorded: where a revision of the baseline's table starts.
    pub(super) fn read_abroad_of(&mut self, other: &AskedItems) {
        self.abroad = other.abroad.clone();
    }

    /// Hold what `other` recorded of declarations its unit did not hold as `revised` makes it, in place of what this recorded: what an erasure over `other`'s unit that erased some of its items again holds.
    pub(super) fn revise_abroad_of(
        &mut self,
        other: &AskedItems,
        revised: impl FnOnce(
            &curios_core::Abroad<(curios_core::Global, Part)>,
        ) -> curios_core::Abroad<(curios_core::Global, Part)>,
    ) {
        self.abroad = revised(&other.abroad);
    }
}

/// A unit's records restored out of what it stores of them: the rest, archived with the unit, and each item's record, a member of a run ([`AskedRecord::stored`]).
impl Records for AskedItems {
    fn restored(table: &[u8], entries: &[Blob]) -> Result<Self, String> {
        let mut items = curios_archive::from_bytes::<AskedItems>(table)?;
        for (name, record) in AskedRecord::stored(entries)? {
            items.share(name, record);
        }

        Ok(items)
    }
}

/// The environment erasure's reader reads the declarations around an item in, each question noted as the part it reads.
///
/// **The note is made where the question is answered**, so what erasing an item read of a declaration is what its reader was answered of one, a miss included. The reader keeps an answer for as long as one budget lasts and asks again on the next ([`curios_cert::Reader::restore_budget`]), so what is taken after an item's reading is what that reading asked.
pub struct Noting<'e> {
    environment: &'e dyn curios_cert::Environment,
    asked: RefCell<Asked>,
}

impl<'e> Noting<'e> {
    /// `environment`, asked nothing yet.
    pub fn over(environment: &'e dyn curios_cert::Environment) -> Self {
        Self {
            environment,
            asked: RefCell::new(Asked::default()),
        }
    }

    /// What was asked since it was last taken.
    pub fn take(&self) -> Asked {
        mem::take(&mut self.asked.borrow_mut())
    }
}

impl curios_cert::Environment for Noting<'_> {
    fn signature(&self, name: &curios_core::Global) -> Option<curios_cert::Signature<'_>> {
        self.asked.borrow_mut().note(*name, Part::Signature);

        self.environment.signature(name)
    }

    fn body(&self, name: &curios_core::Global) -> Option<curios_cert::Body<'_>> {
        self.asked.borrow_mut().note(*name, Part::Body);

        self.environment.body(name)
    }

    fn believed(&self, name: &curios_core::Global) -> bool {
        self.environment.believed(name)
    }

    fn reached(&self, name: &curios_core::Global) -> Vec<curios_core::Global> {
        self.environment.reached(name)
    }
}

/// The digest of `part` of `name`, a declaration of `unit`: a signature or a body, by the unit's own digest of one ([`CertifiedUnit`]). `Ok(None)` where the unit declares no such part, a binding and forms whole being read off its erased forms instead.
pub fn declared_digest(
    unit: &dyn CertifiedUnit,
    (name, part): (curios_core::Global, Part),
) -> Result<Option<String>, String> {
    match part {
        Part::Signature => unit.signature_digest(&name),
        Part::Body => unit.body_digest(&name),
        Part::Binding | Part::Forms => Ok(None),
    }
}

/// The digest of what an item naming `name` reads under `part` of the erased forms `unit` holds at `place`, which declare it: a binding as [`ErasedForms::read_digest`](crate::ErasedForms::read_digest) reads it, and the forms whole as `unit` stores them.
pub fn erased_digest(
    unit: &ErasedUnit,
    place: usize,
    (name, part): (curios_core::Global, Part),
) -> Result<Option<String>, String> {
    match part {
        Part::Binding => unit.item(place).read_digest(&name).map(Some),
        Part::Forms => unit.form_digest(place).map(Some),
        Part::Signature | Part::Body => Ok(None),
    }
}
