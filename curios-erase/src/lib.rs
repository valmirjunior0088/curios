//! Core erasure into the erased representation ([`curios_anf::Module`]).
//!
//! It consumes the meta-free Core [`Declarations`](curios_core::Declarations) and erases them through the checked [`curios_anf::Builder`] into a verified [`curios_anf::Module`], preserving the language's semantic identities — distinct `Bool`/`Byte` shapes, first-class switches and case splits, schema-carrying products and variants. Every encoding decision (carriers, tag layouts, dispatch, the reads a peel makes) belongs to the stage that leaves the representation, not to erasure.
//!
//! Erasure is a transcription under the **operand law**: every source subexpression erases to exactly one operand ([`curios_anf::Atom`]) — an atomic value directly, a compound one bound by a statement in the builder's innermost open block, in evaluation order — and every reuse references the bound atom, never a re-erased copy. Divergence is explicit: an expression that provably never yields a value (a process exit, a vacuous elimination) reports the terminator that seals its block instead of an atom, and dead code after it is never erased.
//!
//! Core classifies and traverses; the builder owns construction. An item erases into a fragment of its own, which names what another item binds as an import ([`ErasedItem`]), and a unit holds its items' fragments ([`ErasedUnit`]). Production compilation erases the fixed prelude once at compiler build time, imaged by `curios-prelude`, and every later unit reads how its names are bound ([`Erasures`]). [`erase_unit`] erases a unit, the prelude's included, and [`erase_program`] is the same walk with the entry erased and what it reaches linked into one module.
//!
//! **Erasure reads the module the certifier accepted, through a certifier over the environment that accepted it** ([`curios_cert::Reader`]): every type the walk is directed by is the certifier's reading of a term it accepted, at the sorts it judged. An item that leaves sorts to its caller erases at each assignment of them ([`ErasedForms`], [`Sorts`]), and a level carries nothing at run time, so no universe reaches ANF.

mod error;
pub use error::{ErasedCallee, ErasedName, Error};

mod sorts;
use sorts::AtSorts;
pub use sorts::{ArchivedSorts, Sorts};

mod read;
use read::*;

mod classify;
use classify::*;

mod environment;
pub use environment::{
    ArchivedConstructorRow, ArchivedEnvironment, ArchivedFamilyRow, ArchivedImportedFamily,
    ArchivedProductRow, ConstructorRow, Environment, FamilyRow, ImportedFamily, Origin, ProductRow,
};

mod eraser;
use eraser::*;
pub use eraser::{ERASE_ITEM, ERASE_UNIT, ErasedNames, ErasedProgram, erase_program, erase_unit};

mod certified_unit;
pub use certified_unit::{CertifiedUnit, certified_units};

mod erased;
use erased::*;
pub use erased::{
    ArchivedErasedForms, ArchivedErasedItem, ArchivedErasedUnit, ErasedForms, ErasedItem,
    ErasedUnit, Erasures,
};

mod asked;
use asked::*;
pub use asked::{
    ArchivedAskedItems, ArchivedAskedTable, ArchivedPart, Asked, AskedBy, AskedEntry, AskedItems,
    AskedRecord, AskedTable, HeldAsked, Made, Part, Parts,
};

mod over;
pub use over::ErasedBaseline;
use over::*;

mod erased_candidate;

mod link;
use link::*;

mod evaluated;
pub use evaluated::EVALUATE_ITEM;
use evaluated::*;

#[cfg(test)]
mod tests;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_erase::test_support::declared_families` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

/// Unwrap an [`Outcome`] to its emitted atom, propagating divergence to the caller (the rest of the enclosing block is dead and is never erased).
macro_rules! emitted {
    ($outcome:expr) => {
        match $outcome {
            $crate::Outcome::Emitted(atom) => atom,
            diverged @ $crate::Outcome::Diverged(_) => return Ok(diverged),
        }
    };
}
use emitted;
