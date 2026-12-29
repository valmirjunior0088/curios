//! One unit compiled over a baseline: each declaration's lowering kept where its text and the names it resolved stand, the declaration kept as the baseline holds it where nothing its elaboration asked there moved, with every other elaborated and judged; and each erased form kept where what its erasure read digests as it did.
//!
//! **A baseline is a [`Unit`] compiled from an earlier text of the same sources**, handed in by whatever the fold consults; nothing here knows where it came from. Which of its declarations stand is decided by no one stage for another. The lowering keeps a declaration whose text and resolutions stand, makes the unit a version of the baseline's, and says which it lowered anew (`PreparedText::lowered_anew`). The elaborator walks what those could reach, through who asked what of the baseline's traces (`curios_elab::Traces`), keeps every declaration none of them reached without asking it, and keeps a reached one where nothing it asked moved, so an edit elaborates again what read the part it changed and nothing behind that: a declaration elaborated again that came out as it was moves none of its readers. The certifier is handed the baseline whole and adopts a verdict by the reads its own walk filed ([Cached verdicts](../../documentation/design/soundness/cached-verdicts.md)). Erasure keeps the erased form of a declaration the elaborator kept where every question its erasure put is answered as it was, of the declarations around it and of the erased forms it read a binding in (`curios_erase::ErasedBaseline`).
//!
//! **A declaration lowered again is elaborated again.** Nothing compares two lowerings: an edit that leaves a declaration's meaning alone costs that declaration's elaboration, and what it comes to is compared part by part with what the baseline holds, by whatever read it.

use {
    curios_common::{Blob, Candidates, Digest, Facet},
    curios_core::Places,
    curios_unit::{CertifiedBaseline, Unit},
};

/// What a unit is compiled over ([`compile_unit`](crate::compile_unit)): its baseline, which predecessors the baseline was not compiled after, and what a cabinet holds of what was made before.
///
/// The unit made over one is a unit like a whole compile's — the same lowering, a core module holding every item in the order a module is stored in, an erased form for each — differing in which items were elaborated, judged and erased now and which were taken from the baseline. An item's erased form is its own, in identities of its own, so one taken from the baseline is the one a whole compile makes.
#[derive(Clone, Copy)]
pub struct Over<'a> {
    pub baseline: &'a Unit,
    /// Which predecessors the baseline was not compiled after, one for each in their order: a unit whose contents changed since, or one the baseline's compile was never handed. What the baseline read of a unit that did not move stands unasked, at every stage; what it read of one that moved is asked again by the digest each stage recorded of the part read (`curios_elab::Traces::abroad`, `curios_erase::AskedItems`, `curios_core::Abroad`). Whoever offers the baseline says which is which, and where it cannot say, every one moved.
    pub moved: &'a [bool],
    /// What a cabinet holds of what was made before: a declaration's elaboration by what it was lowered to, and an item's erasure and verdict by the item. Each is taken from a record there where every part it read stands (`curios_elab::Candidating`, `curios_erase::ErasedUnit::complete`, `curios_unit::certify_declarations`).
    pub candidates: Option<&'a dyn Candidates>,
}

impl<'a> Over<'a> {
    /// Whether no predecessor moved: every unit in scope is one the baseline was compiled after. One that has left the scope is not told of here: the lowering compares the mounts a unit may name, and the certifier keeps no verdict on an item that reaches a name nothing declares.
    pub fn settled(&self) -> bool {
        self.moved.iter().all(|moved| !moved)
    }

    /// The baseline as the certifier's walk is handed it, with `places`, where the module being judged holds each name: its module and its record whole, of which the walk adopts each verdict that still stands, by the reads its own walk filed (`curios_unit::Filed`).
    ///
    /// Nothing here says which declarations are kept. A declaration elaborated again that came out as the baseline holds it, reading nothing that moved, is adopted like one never touched, and one the elaborator kept is judged where what the certifier's own walk read for it has changed: the verdicts that are filed rest on the certifier's record, and on one claim of the fold's, which of the units in scope are the ones the baseline was compiled after, `moved` naming the others ([`Cache::baseline`](crate::Cache::baseline)).
    pub fn certified(&self, places: &'a Places) -> CertifiedBaseline<'a> {
        CertifiedBaseline {
            baseline: self.baseline.filed(),
            places,
        }
    }

    /// The verdicts what a cabinet holds of an item's judgments records, by the item's identity: what the certifier's walk is handed beside the baseline (`curios_unit::Alongside`).
    pub fn judgments(&self) -> Option<impl Fn(&Digest) -> Vec<Blob> + use<'a>> {
        let candidates = self.candidates?;

        Some(move |item: &Digest| candidates.candidates(Facet::Judgment, item))
    }
}

/// Complete what the certifier recorded of `unit`'s judgments where no filing has (`curios_unit::complete`): what a cabinet asks before it files the unit, so a later walk at its address finds each verdict by the item it judged, by what the certifier alone computed.
pub fn complete_records(unit: &Unit) {
    curios_unit::complete(unit.filed());
}
