//! Zero-copy archiving for the Curios workspace: the one crate that names rkyv.
//!
//! Why the dependency is named here and nowhere else, why a type rkyv cannot archive is described by a stand-in written once, and why the entry points fix rkyv's error type are `README.md`'s decisions.
//!
//! **Nothing outside this crate and its `curios-archive-derive` companion names `rkyv`**: the derive's expansion reaches it through this crate's re-export, hidden from its documentation, and nothing else does — not a type, not a trait, not a function, not an adapter, not the helper attribute.
//!
//! # Using it
//!
//! Depend on this crate, and annotate the types that are archived, and their fields where a field needs saying something:
//!
//! ```text
//! #[curios_archive::archived]
//! pub struct Qualifier {
//!     #[archived_with(Interned)]
//!     segments: &'static Vec<String>,
//! }
//! ```
//!
//! [`archived`] takes two words: `key`, for a type a stored table is keyed by, whose archived form compares, orders and hashes as the value does; and `recursive(T::Place)`, naming a type the field through which a type reaches itself holds and no parameter of the item bounds. Anything else is refused where it is written.
//!
//! Fields say `#[archived_with(Adapter)]`, `#[archived_skip]` and `#[archived_recursive]`, the last on the field through which a type reaches itself, from which the type takes the serialize/deserialize/bytecheck bounds rkyv cannot infer for one, and at which each level of a value is written, checked and restored with room for the next ([`Roomed`]). Each is an inert marker the macro consumes, refusing one written otherwise or on the type itself; nothing declares them, so one written outside an `#[archived]` item is an unresolved-attribute error rather than a line that silently does nothing.
//!
//! # When rkyv cannot archive a type directly
//!
//! Implement [`Proxy`] to say what stands in for it — a bignum its little-endian bytes, a hash map its sorted entries, an interned path or spelling the content the process table holds — and use [`Via`] as the adapter. The three `ArchiveWith`/`SerializeWith`/`DeserializeWith` impls are supplied once, here, which is what keeps rkyv's trait vocabulary from leaking into the crate that owns the type. A path is archived as its text by [`PathText`].
//!
//! # Reading and writing
//!
//! [`to_bytes`], [`from_bytes`], [`access`] and [`deserialize`] are rkyv's four entry points with the error type fixed and the bounds taken on. Callers get a `String` back.

pub use curios_archive_derive::archived;

mod deferred;
pub use deferred::{Bytes, Deferred, joined, parted};

mod pooled;
pub use pooled::Pooled;

mod proxy;
pub use proxy::{PathText, Proxy, Shared, Sharing, Via, rising};

mod reason;
pub use reason::Reason;

mod room;
pub use room::{ArchivedRoomed, Room, Roomed};

mod spelled;
pub use spelled::{BySpelling, ByText, Segments, Spelled, SpelledText};

mod serialize;
pub use serialize::{Serialized, access, deserialize, from_bytes, to_bytes};

// The path [`archived`]'s expansion names rkyv through, which resolves in the crate that declares a stored type: the expansion's, and no caller's, so it stands outside this crate's documentation.
#[doc(hidden)]
pub use rkyv;
