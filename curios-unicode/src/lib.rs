//! The Unicode Character Database the toolchain pins, read once.
//!
//! The build script reads the files of one version of the database, which a step keeps beside this crate at the digest the task files pin, and writes the runs of scalars each property gives a class: a lookup named for each property answers from them, [`graphemes()`] segments text by them into extended grapheme clusters (UAX #29), and [`canonical_decomposition()`] normalizes it by them (UAX #15). The same tables are handed on packed, as [`packed_tables`], [`packed_mappings`], [`packed_normalization`] and [`class_codes`] spell them, for `curios-lower` to bake into `/sys`, where `/std` answers the same properties, maps case and normalizes in Curios, so what the compiler reads of a character and what a program reads of it are one table.
//!
//! The pieces are neutral — a property is the database's, segmentation is UAX #29's and normalization UAX #15's — as `README.md` decides, and a choice made over them is its consumer's.

mod property;
pub use property::{
    EastAsianWidth, GraphemeBreak, IndicConjunctBreak, case_folding, east_asian_width,
    grapheme_break, indic_conjunct_break, is_alphabetic, is_control, is_default_ignorable,
    is_emoji_presentation, is_extended_pictographic, is_numeric, is_white_space,
};

mod graphemes;
pub use graphemes::{Graphemes, graphemes};

mod normalization;
pub use normalization::canonical_decomposition;

mod packed;
pub use packed::{
    ClassCodes, PACKED_COMPOSITE, PACKED_CONJUNCT, PACKED_ENTRY, PACKED_PAGE, PACKED_PICTOGRAPHIC,
    PACKED_RECORD, PACKED_RUN, PackedTable, class_codes, packed_mappings, packed_normalization,
    packed_tables,
};

#[cfg(any(test, feature = "test-support"))]
pub mod test_support;

#[cfg(test)]
mod tests;

include!(concat!(env!("OUT_DIR"), "/tables.rs"));
