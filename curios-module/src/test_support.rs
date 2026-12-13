//! The refusal a lowering's unresolved names make ([`unresolved`]), which another crate's suites read too.

use {curios_surface::Minted, std::collections::HashSet};

/// The names a lowering filed as resolving to nothing, as the refusal they are: each rendered as elaboration reports it, a line apart, declaration by declaration in the order of their names, the entry's last. `Ok` where it filed none.
pub fn unresolved(minted: &Minted) -> Result<(), String> {
    let mut seen = HashSet::new();
    let filed = minted
        .each()
        .map(|(_, mints)| mints)
        .filter(|mints| seen.insert(std::ptr::from_ref(*mints)))
        .chain([&minted.entry])
        .flat_map(|mints| mints.unbound.values())
        .map(ToString::to_string)
        .collect::<Vec<_>>();

    match filed.is_empty() {
        true => Ok(()),
        false => Err(filed.join("\n")),
    }
}
