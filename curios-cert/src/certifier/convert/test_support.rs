//! Fixtures the certifier's conversion suites share: the certifier they start from, and the families they compare at.
//!
//! `pub(super)` rather than private: consumed by the sibling suites across `convert`, and nothing outside it.

use {
    super::{Pairs, compare},
    crate::{test_support::*, *},
    curios_analysis::{By, test_support::*},
    curios_common::fill,
    curios_core::Term,
};

pub fn certifier() -> Certifier<'static> {
    Certifier::new(100_000, SYNTAX)
}

/// Whether `this` and `that` convert, compared by `by`: what a suite asks of two values no type directs, which no entry point poses.
pub fn convert_by(
    certifier: &mut Certifier,
    by: &By,
    this: &Term,
    that: &Term,
) -> Result<bool, Error> {
    certifier.reading(|certifier| compare(certifier, &mut Pairs::default(), by, this, that))
}

/// A nominal family `path` with no constructor at `sort` — the only way to obtain a base proposition, since the registry is what says a nominal type is one — declared in `certifier`, and the text of its type.
pub fn declare(certifier: &mut Certifier, path: &str, sort: &str) -> String {
    declared(
        certifier,
        &fill!("induct /${path}: pub ${sort}\nend", path, sort),
    );

    fill!("#{node = InductType} /${path}()", path)
}
