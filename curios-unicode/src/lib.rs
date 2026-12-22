//! The Unicode Character Database the toolchain pins, read once.
//!
//! The build script reads the files of one version of the database, which a step keeps beside this crate at the digest the task files pin, and writes the runs of scalars each property gives a class: a lookup named for each property answers from them, and [`graphemes()`] segments text by them into extended grapheme clusters (UAX #29). The same tables are handed on packed, as [`packed_tables`], [`packed_mappings`], [`packed_normalization`] and [`class_codes`] spell them, for `curios-module` to bake into `/sys`, where `/std` answers the same properties, maps case and normalizes in Curios, so what the compiler reads of a character and what a program reads of it are one table.
//!
//! The pieces are neutral — a property is the database's and segmentation is UAX #29's — as `README.md` decides, and a choice made over them is its consumer's.

mod property;
pub use property::{
    EastAsianWidth, GraphemeBreak, IndicConjunctBreak, case_folding, east_asian_width,
    grapheme_break, indic_conjunct_break, is_alphabetic, is_control, is_default_ignorable,
    is_emoji_presentation, is_extended_pictographic, is_numeric, is_white_space,
};

mod graphemes;
pub use graphemes::{Graphemes, graphemes};

mod packed;
pub use packed::{
    ClassCodes, PACKED_COMPOSITE, PACKED_ENTRY, PACKED_RECORD, PACKED_RUN, PackedTable,
    class_codes, packed_mappings, packed_normalization, packed_tables,
};

#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

#[cfg(test)]
mod tests;

include!(concat!(env!("OUT_DIR"), "/tables.rs"));

/// The tables this library was built with, as the text the build script wrote: what a key over everything a build reads holds of the database, whose files stand outside this crate's sources. A database file that changes changes this text exactly where it changes a table.
pub const TABLES: &str = include_str!(concat!(env!("OUT_DIR"), "/tables.rs"));
