//! A unit as the certifier accepted it, as erasure asks of one.

use curios_cert::{Filed, part_digest};

/// A unit the certifier accepted: its module, where that holds each name, and what of the certifier's verdicts erasure reads — a unit being erased, the baseline it is erased over, and each unit in scope.
///
/// **Only a module the certifier refused nothing of is one.** Erasure reads its terms by the reductions that accepted them, and checks none.
///
/// **How the verdicts are kept is whoever holds the unit's to know**, and so is how a declaration is digested: erasure compares what it is answered and reads nothing else of it.
pub trait CertifiedUnit {
    /// The module, as the certifier stated it.
    fn declarations(&self) -> &curios_core::Declarations;

    /// Where the module holds each name.
    fn places(&self) -> &curios_core::Places;

    /// Whether `item` is this unit's own, held as this unit holds it.
    fn owns(&self, item: &curios_core::Item) -> bool;

    /// Whether judging the item declaring `name` withdrew a refused arm: each arm of such an item is asked, before it is read, whether it is one.
    fn withdrew(&self, name: &curios_core::Global) -> bool;

    /// Each name whose item's judgment withdrew a refused arm.
    fn withdrawing(&self) -> Vec<curios_core::Global>;

    /// Whether the unit declares `name` and the certifier found it to end on every input.
    fn is_total(&self, name: &curios_core::Global) -> bool;

    /// The digest of `name`'s signature, as the certifier reads one: its type, its universe context, the registry entry it is the former of and the verdicts on it. `Ok(None)` where the unit does not declare the name, and `Err` where the part will not digest.
    fn signature_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String>;

    /// The digest of what `name` unfolds to, as the certifier reads it: [`CertifiedUnit::signature_digest`]'s answers of its body.
    fn body_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String>;
}

/// Each of `units`, as a scope holds them ([`Erasures::of`](crate::Erasures::of)).
pub fn certified_units<U: CertifiedUnit>(units: &[U]) -> Vec<&dyn CertifiedUnit> {
    units
        .iter()
        .map(|unit| unit as &dyn CertifiedUnit)
        .collect()
}

impl CertifiedUnit for Filed<'_> {
    fn declarations(&self) -> &curios_core::Declarations {
        self.declarations
    }

    fn places(&self) -> &curios_core::Places {
        self.places
    }

    fn owns(&self, item: &curios_core::Item) -> bool {
        Filed::owns(self, item)
    }

    fn withdrew(&self, name: &curios_core::Global) -> bool {
        self.certification.withdrew(name)
    }

    fn withdrawing(&self) -> Vec<curios_core::Global> {
        self.certification.withdrawing().copied().collect()
    }

    fn is_total(&self, name: &curios_core::Global) -> bool {
        self.certification
            .totality(name)
            .is_some_and(curios_core::Totality::is_total)
    }

    fn signature_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String> {
        part_digest(*self, name, false)
    }

    fn body_digest(&self, name: &curios_core::Global) -> Result<Option<String>, String> {
        part_digest(*self, name, true)
    }
}
