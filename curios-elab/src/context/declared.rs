//! The witnesses a unit declares, as they are known before they elaborate.
//!
//! A witness is known under the concept and the key its name states (`curios_core::WitnessId`), so what a goal, the auto-lift's monad check and a report's survey each ask — whether a witness stands at a key — is answered from every witness the unit declares, whichever of them has elaborated. The witness table (`Program`) holds the ones that have; the ones still to elaborate are kept here, with the keys a refused one stood at, since an answer read off the table alone would follow the order items elaborate in.
//!
//! None of this exists where nothing is being elaborated: a context that only reads finished terms declares no witness, and every one it can be asked about is in the table.

use {
    curios_common::Qualifier,
    curios_core::{Global, WitnessKey},
    std::collections::{BTreeMap, BTreeSet},
};

/// A witness the unit declares, as it is known before it elaborates.
#[derive(Debug)]
pub struct Declared {
    /// The concept and the key its signature is spelled at ([`Keying`](curios_surface::Keying)). `None` where the spelling decides neither: no question is answered by it, and its registration refuses it.
    pub spelled: Option<(Global, WitnessKey)>,
    /// The module declaring it, the coordinate a report names an anonymous witness by.
    pub module: Qualifier,
    /// Where its item sits in the unit's order, which says which of two witnesses spelled alike is the duplicate.
    pub position: usize,
}

/// The witnesses of the unit being elaborated: which definitions are witness declarations, the ones that have not finished, and the keys refused ones stood at.
#[derive(Debug, Default)]
pub struct DeclaredWitnesses {
    /// The definition names `into_core` marked as witness declarations; each registers into the witness table when its signature elaborates (`elaborate_module_def` → `register_witness`).
    marked: BTreeSet<Global>,
    /// The witnesses the unit declares that have not finished elaborating, each under the key its signature is spelled at. With the table this is every witness a question about a concept is answered by, whichever of them has elaborated: the table alone holds the ones that have, and an answer read off it would follow the order items elaborate in.
    unfinished: BTreeMap<Global, Declared>,
    /// The keys a refused declaration's witnesses stood under. A goal keyed here would have resolved through the refused witness, so it is the refusal's dependent and reports nothing of its own — where a plain miss would report `no witness` for a witness the reader can see.
    poisoned: BTreeMap<(Global, WitnessKey), Qualifier>,
}

impl DeclaredWitnesses {
    /// Mark a definition name as a witness declaration; when its signature elaborates, `elaborate_declarations_suffix` registers it into the witness table.
    pub fn mark(&mut self, name: &Global) {
        self.marked.insert(*name);
    }

    /// Whether `name` is a witness declaration of the unit.
    pub fn is_marked(&self, name: &Global) -> bool {
        self.marked.contains(name)
    }

    /// Record that the unit declares the witness `name` — once per witness declaration as a module is seeded, before any item elaborates.
    pub fn declare(&mut self, name: Global, declared: Declared) {
        self.unfinished.insert(name, declared);
    }

    /// Forget the declared witness `name`, handing back the key it was spelled at and the module declaring it: it has elaborated and the table answers for it, or it was refused and nothing does.
    pub fn settle(&mut self, name: &Global) -> Option<(Global, WitnessKey, Qualifier)> {
        let declared = self.unfinished.remove(name)?;
        let (concept, key) = declared.spelled?;

        Some((concept, key, declared.module))
    }

    /// The key the declared witness `name` is spelled at — `Some(None)` where its spelling decides none, and `None` for a name the unit does not hold as a declared witness: one a unit in scope registered, or one that has finished.
    pub fn spelled(&self, name: &Global) -> Option<Option<&(Global, WitnessKey)>> {
        self.unfinished
            .get(name)
            .map(|declared| declared.spelled.as_ref())
    }

    /// The declared witness spelled at `(concept, key)`: the one that registers there once it elaborates. Where two are spelled alike it is the first as written, so the second is the duplicate whichever of them a goal asks for first.
    pub fn at(&self, concept: &Global, key: &WitnessKey) -> Option<Global> {
        self.unfinished
            .iter()
            .filter(|(_, declared)| {
                declared
                    .spelled
                    .as_ref()
                    .is_some_and(|(spelled, at)| spelled == concept && at == key)
            })
            .min_by_key(|(_, declared)| declared.position)
            .map(|(name, _)| *name)
    }

    /// Every key a declared witness of `concept` is spelled at, with the module declaring it: the ones still to elaborate, then the ones refused, which a survey of what the unit declares lists as it lists the others.
    pub fn keys(&self, concept: &Global) -> impl Iterator<Item = (&WitnessKey, &Qualifier)> {
        let unfinished = self.unfinished.values().filter_map(move |declared| {
            let (spelled, key) = declared.spelled.as_ref()?;
            (spelled == concept).then_some((key, &declared.module))
        });
        let poisoned = self
            .poisoned
            .iter()
            .filter(move |((poisoned, _), _)| poisoned == concept)
            .map(|((_, key), module)| (key, module));

        unfinished.chain(poisoned)
    }

    /// Mark `(concept, key)` as a slot a refused witness stood in, declared in `module`.
    pub fn poison(&mut self, concept: Global, key: WitnessKey, module: Qualifier) {
        self.poisoned.insert((concept, key), module);
    }

    /// Whether a refused witness stood at `(concept, key)`.
    pub fn is_poisoned(&self, concept: &Global, key: &WitnessKey) -> bool {
        self.poisoned.contains_key(&(*concept, *key))
    }
}
