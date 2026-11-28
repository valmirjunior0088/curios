//! The Curios numeric tower: the one crate that names `num-bigint` and `num-traits`.
//!
//! Two layers, each with its own reading key. [`Natural`] and [`Integer`] are *type-level* values — unbounded, pretending ℕ and ℤ, sealed newtypes whose magnitudes are private — and [`Floating`] is the binary64 model beside them, computed exactly over [`Natural`] and rounded once. The same types are the *erased* carriers' exact semantics — `Nat` as [`Natural`] and `Int` as [`Integer`], unbounded too, as the running program is — whose methods every stage's constant folder calls so their arithmetic cannot drift from Core's; the `scalar` module states the contract a signature keeps, and [`ScalarTrap`] names why an operation traps. [`Binary`] is the packed value a `Bytes` is. The `archive` module holds the rkyv proxies both magnitudes archive through.
//!
//! Why the magnitudes are sealed rather than re-exported, and why one carrier serves both layers rather than a layer of free functions beside it, are `README.md`'s decisions; why the dependency is named here and nowhere else is `documentation/design/one-crate-is-the-authority-for-one-external-concern.md`'s.

mod natural;
pub use natural::{ArchivedNatural, Natural, OutOfRange};

mod integer;
pub use integer::{ArchivedInteger, Integer};

mod floating;
pub use floating::{ArchivedFloating, ArchivedRounding, Floating, Rounding};

mod binary;
pub use binary::{ArchivedBinary, Binary};

mod scalar;
pub use scalar::ScalarTrap;
use scalar::*;

mod archive;
use archive::*;
pub use archive::{IntegerBytes, NaturalBytes, OwnedBuffer};

// A namespace rather than a root export: what holds the float model to the host's is scaffolding, for this crate's tests and the bench's sweep.
#[cfg(any(test, feature = "test-support"))]
pub mod test_support;
