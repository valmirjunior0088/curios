//! The compilation unit: what one unit provides to its successors, one opaque artifact per stage, and the borrowed predecessors each stage is compiled against.
//!
//! A compilation is a set of units folded over a dependency order. Each stage takes its *predecessors* — what earlier units established — and one unit, and a [`Unit`] is defined by what it hands the next one rather than by what it is. The standard library is a unit; a package is a unit; the program you asked for is the unit with no successors, which is what lets it carry the entrypoint.
//!
//! A unit's serialized form is a *stored unit*: a [`Record`] of what it was compiled from, framed ahead of the archived unit in one file. The cabinet keeps a [`Unit`] as an object, and the fixed prelude's build images each of its roots the same way, and the framing lives here because the prelude's build sits below every cabinet — see `stored`.
//!
//! The unit lives here and no stage does: the driver above it runs each stage and interleaves judgment, and a unit is made with the certifier's record, never by this crate's walking anything.
//!
//! What a finished unit's interface is, for its consumers, is read here too ([`document_unit`]): the one reading that takes the lowering, the certifier's record and the written tree together.
//!
//! # What the predecessors hand to each stage
//!
//! Not one merged value. Each stage receives every predecessor *borrowed*, as its own opaque type rather than as anything this crate unpacks: `curios-module`'s resolution state and `curios-erase`'s erased unit keep their fields private, so [`Predecessors`] hands each stage a slice of the type that stage owns and lets it build its own view. Why borrowed and why opaque are `README.md`'s decisions.

mod predecessors;
pub use predecessors::Predecessors;

mod unit;
pub use unit::{ArchivedUnit, Unit};

mod document;
pub use document::{DOCUMENT, Heading, HeadingMember, document_unit, heading};

mod helpers;
pub use helpers::{HELPER, certifying_with_helpers, elaborating_with_helpers, helpers_here};

mod stored;
use stored::*;
pub use stored::{
    ArchivedRecord, PREAMBLE, Record, apart_parts, framed, halves, record_length, recorded,
    segments,
};

mod pack;
use pack::*;
pub use pack::{Pack, pack_name, pack_names, packed, repacked};

mod indexed;
pub use indexed::Indexed;
use indexed::*;

// A namespace rather than a root export, for `curios-native`'s `test_support` reason: `curios_unit::test_support::reads_filed` says at its use site that the caller reached for scaffolding rather than product API.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
