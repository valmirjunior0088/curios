//! An item's erasure as a cabinet keeps it to be found by the item: its record, completed where it is filed with the item's identity, the digest of every part it read and the erased forms it made ([`ErasedUnit::complete`]).
//!
//! **Found by the item it erased.** A completed record is named by the item's identity ([`curios_core::ItemRun::identity`]), which says what the item means and nothing of where it was written, so an item elaborated again to what it was, or taken from a cabinet, finds the records of every erasure of it.
//!
//! **Taken where every part it read digests as it did.** An item's erased form is a function of its item and of what its erasure read ([`ErasedOver`]): the parts of the declarations around it, how each name it uses is bound in the erased form that declares it, and the forms its evaluation ran, whole. A completed record holds a digest of each, as the certifier's holds one of each part its judgment read (`curios_core::Concluded`), so it is told standing by what is erased now and never by what its erasure read then.

use {
    crate::{
        AskedRecord, AskedTable, ErasedOver, ErasedUnit, HeldAsked, Made, Part, Read,
        declared_digest, erased_digest,
    },
    curios_common::{Candidates, Digest, Facet, part_bytes},
    curios_tracing::profile,
    std::{collections::HashMap, rc::Rc},
};

impl ErasedOver<'_> {
    /// Whether `asked`, the erasure of the item declaring `names` where `made` was filed, stands: judging the item withdrew a refused arm now where it did then and nowhere else, and every part the erasure read digests now as it did, `unit` holding the erased forms of the items before it.
    pub fn stands(
        &self,
        names: &[curios_core::Global],
        made: &Made,
        asked: &AskedRecord,
        unit: &ErasedUnit,
    ) -> bool {
        made.withdrew == self.withdrew(names)
            && asked
                .reads()
                .zip(&made.reads)
                .all(|(read, then)| self.read_now(names, read, unit) == Some(*then))
    }
}

impl ErasedUnit {
    /// Complete the record of the erasure of each item `definitions` holds, where `places` holds each name and `certification` is the record its walk filed, that no filing has: the item's identity, from `items`, what its erasure read, and its erased forms, from `forms`, each by the item's place. Nothing completes one that read a part of the unit that will not digest; what it read of another unit is as the unit recorded it (`recorded_read`).
    pub fn complete(
        &self,
        definitions: &curios_core::Definitions,
        places: &curios_core::Places,
        certification: &curios_core::Certification,
        items: &HashMap<usize, Digest>,
        forms: &HashMap<usize, Digest>,
    ) {
        profile!("erasures::complete");
        let unit = curios_cert::Filed {
            definitions,
            places,
            certification,
        };
        // What each part read digests to, made once however many items read it.
        let mut digests = HashMap::<(curios_core::Global, Part), Option<Read>>::new();
        for place in definitions.items.places() {
            let names = definitions.items.names(place);
            let Some(held) = names.first().and_then(|first| self.asked(first)) else {
                continue;
            };
            if held.completed() {
                continue;
            }
            let (Some(identity), Some(form)) = (items.get(&place), forms.get(&place)) else {
                held.complete(None);
                continue;
            };

            let reads = held
                .reads()
                .map(|read| match names.contains(&read.0) {
                    true => Some(None),
                    false => *digests
                        .entry(read)
                        .or_insert_with(|| self.read_then(unit, read)),
                })
                .collect::<Option<Vec<_>>>();
            held.complete(reads.map(|reads| Made {
                input: *identity,
                withdrew: names.iter().any(|name| certification.withdrew(name)),
                reads,
                forms: *form,
            }));
        }
    }

    /// What an item read of `part` of `name`, as a completed record holds it ([`Read`]), off this unit, its module held where `places` says under `certification`, and what its erasure recorded of other units: `None` where it will not digest.
    fn read_then(
        &self,
        unit: curios_cert::Filed<'_>,
        (name, part): (curios_core::Global, Part),
    ) -> Option<Read> {
        let digest = match (part, self.place(&name), unit.places.place(&name)) {
            (Part::Binding | Part::Forms, Some(place), _) => {
                erased_digest(self, place, (name, part))
            }
            (Part::Signature | Part::Body, _, Some(_)) => declared_digest(unit, (name, part)),
            _ => return self.recorded_read(&name, part),
        };

        digest
            .ok()
            .and_then(|digest| part_bytes(digest.as_deref()))
            .map(Some)
    }

    /// What the unit's erasure recorded of `part` of `name`, a declaration of another unit: nothing of a fixed unit's, which it records nothing of, and `None` where what it recorded spells no digest. A part of any other unit that would not digest is recorded nowhere either (`note_abroad`), and is spelled the same: no lookup takes such a record, since `ErasedOver::read_now` answers a digest for that name or that it cannot tell, and never that nothing is recorded.
    fn recorded_read(&self, name: &curios_core::Global, part: Part) -> Option<Read> {
        match self.asked_items().abroad(name, part) {
            Some(digest) => part_bytes(digest.as_deref()).map(Some),
            None => Some(None),
        }
    }
}

/// The completed records of the erasure of the item declaring `name` first, made from `input`, as `candidates` holds them, each with the digest it is stored under: what an erasure looks among before it erases the item.
pub fn found(
    candidates: &dyn Candidates,
    input: &Digest,
    name: &curios_core::Global,
) -> Vec<HeldAsked> {
    candidates
        .candidates(Facet::Erasure, input)
        .into_iter()
        .filter_map(|blob| {
            let member = blob
                .member
                .filter(|member| member.kind == AskedTable::KIND)?;
            let (named, asked, made) =
                AskedTable::member(blob.bytes.as_slice(), member.index).ok()?;
            let made =
                made.filter(|made| made.input == *input && made.reads.len() == asked.len())?;

            (named == *name).then(|| Rc::new(AskedRecord::restored(asked, Some(made), blob.digest)))
        })
        .collect()
}
