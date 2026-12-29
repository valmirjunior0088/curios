//! One unit compiled over a baseline: each declaration's lowering kept where its text and the names it resolved stand, the declaration kept as the baseline holds it where nothing its elaboration asked there moved, with every other elaborated and judged; and each erased form kept where what its erasure read digests as it did.
//!
//! **A baseline is a [`Unit`] compiled from an earlier text of the same sources**, handed in by whatever the fold consults; nothing here knows where it came from. Which of its declarations stand is decided by no one stage for another. The lowering keeps a declaration whose text and resolutions stand, makes the unit a version of the baseline's, and says which it lowered anew (`PreparedText::lowered_anew`). The elaborator walks what those could reach, through who asked what of the baseline's traces (`curios_elab::Traces`), keeps every declaration none of them reached without asking it, and keeps a reached one where nothing it asked moved, so an edit elaborates again what read the part it changed and nothing behind that: a declaration elaborated again that came out as it was moves none of its readers. The certifier's walk is handed the baseline whole and adopts a verdict by the key of its item, the digest of the item and of all it reaches ([Cached verdicts](../../documentation/design/soundness/cached-verdicts.md)). Erasure keeps the erased form of a declaration the elaborator kept where every question its erasure put is answered as it was, of the declarations around it and of the erased forms it read a binding in (`curios_erase::ErasedBaseline`).
//!
//! **A declaration lowered again is elaborated again.** Nothing compares two lowerings: an edit that leaves a declaration's meaning alone costs that declaration's elaboration, and what it comes to is compared part by part with what the baseline holds, by whatever read it.

use {
    curios_common::{Candidates, Digest},
    curios_core::Places,
    curios_unit::{CertifiedBaseline, Unit, Verdict},
};

/// What a unit is compiled over ([`compile_unit`](crate::compile_unit)): its baseline, which predecessors the baseline was not compiled after, and what a cabinet holds of what was made before.
///
/// The unit made over one is a unit like a whole compile's — the same lowering, a core module holding every item in the order a module is stored in, an erased form for each — differing in which items were elaborated, judged and erased now and which were taken from the baseline. An item's erased form is its own, in identities of its own, so one taken from the baseline is the one a whole compile makes.
#[derive(Clone, Copy)]
pub struct Over<'a> {
    pub baseline: &'a Unit,
    /// Which predecessors the baseline was not compiled after, one for each in their order: a unit whose contents changed since, or one the baseline's compile was never handed. What elaboration and erasure read of a unit that did not move stands unasked; what either read of one that moved is asked again by the digest it recorded of the part read (`curios_elab::Traces::abroad`, `curios_erase::AskedItems`). Whoever offers the baseline says which is which, and where it cannot say, every one moved.
    pub moved: &'a [bool],
    /// What a cabinet holds of what was made before: a declaration's elaboration by what it was lowered to, and an item's erasure and verdict by the item. Each is taken from a record there where every part it read stands (`curios_elab::Candidating`, `curios_erase::ErasedUnit::complete`, `curios_unit::certify_declarations`).
    pub candidates: Option<&'a dyn Candidates>,
}

impl<'a> Over<'a> {
    /// Whether no predecessor moved: every unit in scope is one the baseline was compiled after. One that has left the scope is not told of here: the lowering compares the mounts a unit may name, and the certifier keeps no verdict on an item that reaches a name nothing declares.
    pub fn settled(&self) -> bool {
        self.moved.iter().all(|moved| !moved)
    }

    /// The baseline as the certifier's walk is handed it, with `places`, where the module being judged holds each name: its module and its record whole, of which the walk adopts each verdict reached under the key its item has now (`curios_unit::Filed`).
    ///
    /// Nothing here says which declarations are kept. A declaration elaborated again that came out as the baseline holds it, reaching nothing that moved, is adopted like one never touched, and one the elaborator kept is judged where anything it reaches has changed: the verdicts that are filed rest on no claim of the fold's.
    pub fn certified(&self, places: &'a Places) -> CertifiedBaseline<'a> {
        CertifiedBaseline {
            baseline: self.baseline.filed(),
            places,
        }
    }

    /// The verdict a cabinet holds under an item's key, where it holds one that can be read: what the certifier's walk is handed beside the baseline (`curios_unit::Alongside`).
    pub fn judgments(&self) -> Option<impl Fn(usize, &Digest) -> Option<Verdict> + use<'a>> {
        let candidates = self.candidates?;

        Some(move |_, key: &Digest| {
            let blob = candidates.blob(&Verdict::name(key))?;
            let member = blob.member.filter(|member| member.kind == Verdict::KIND)?;

            Verdict::member(blob.bytes.as_slice(), member.index).ok()
        })
    }
}
