//! A unit as its walk filed it, answering what erasure asks of a unit the certifier accepted.

use {
    super::{Filed, part_digest},
    curios_core::{Declarations, Global, Item, Places, Totality},
    curios_erase::CertifiedUnit,
};

impl CertifiedUnit for Filed<'_> {
    fn declarations(&self) -> &Declarations {
        self.declarations
    }

    fn places(&self) -> &Places {
        self.places
    }

    fn owns(&self, item: &Item) -> bool {
        Filed::owns(self, item)
    }

    fn withdrew(&self, name: &Global) -> bool {
        self.certification.withdrew(name)
    }

    fn withdrawing(&self) -> Vec<Global> {
        self.certification.withdrawing().copied().collect()
    }

    fn is_total(&self, name: &Global) -> bool {
        self.certification
            .totality(name)
            .is_some_and(Totality::is_total)
    }

    fn signature_digest(&self, name: &Global) -> Result<Option<String>, String> {
        part_digest(*self, name, false)
    }

    fn body_digest(&self, name: &Global) -> Result<Option<String>, String> {
        part_digest(*self, name, true)
    }
}
