//! What a suite reaches of the eraser beyond its entry points: a unit's items erased through a reader the suite holds, so it can set the reader up first or read what the certifier answered after.

use {super::unit::erase_items, crate::*, curios_cert::Reader, curios_surface::SYNTAX};

/// The items of `declarations`, which a walk filed `certification` of, erased through `reader` with nothing in scope and no baseline: the walk `erase_unit` runs inside the certifier's read, with the reader handed to the suite.
pub fn erase_through(
    reader: &mut Reader,
    declarations: &curios_core::Declarations,
    certification: &curios_core::Certification,
) -> Result<ErasedUnit, Error> {
    erase_items(
        reader,
        Erasures::nothing(),
        (declarations, certification),
        None,
        SYNTAX,
    )
}
