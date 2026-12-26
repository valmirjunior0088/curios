//! Text in its canonical decomposition, by the rules of UAX #15 over the tables the database gives.

use crate::{CANONICAL_DECOMPOSITION, property::combining_class};

/// `text` in its canonical decomposition, Unicode's Normalization Form D: each scalar as every scalar it decomposes to, and the marks after a starter in the order of their combining classes. Two spellings of one letter, `é` as one scalar and as an `e` with an accent after it, have one.
pub fn canonical_decomposition(text: &str) -> String {
    let mut scalars = Vec::new();
    for scalar in text.chars() {
        decompose(scalar, &mut scalars);
    }

    let mut scalars = scalars
        .into_iter()
        .map(|scalar| (combining_class(scalar), scalar))
        .collect::<Vec<_>>();
    // A starter's class is the least, so it stays ahead of its marks, and the marks of one class stay in their order.
    for marked in scalars.chunk_by_mut(|_, &(class, _)| class != 0) {
        marked.sort_by_key(|&(class, _)| class);
    }

    scalars.into_iter().map(|(_, scalar)| scalar).collect()
}

/// Every scalar `scalar` canonically decomposes to, put after `scalars`: the jamo of a Hangul syllable, which decomposes by arithmetic (The Unicode Standard, §3.12), what the table gives any other, and `scalar` itself where it gives nothing.
fn decompose(scalar: char, scalars: &mut Vec<char>) {
    let code = u32::from(scalar);
    let becomes = |code| char::from_u32(code).expect("a scalar decomposes to scalars");

    if let Some(syllable) = code.checked_sub(0xAC00).filter(|&place| place < 11_172) {
        let trailing = syllable % 28;
        scalars.push(becomes(0x1100 + syllable / 588));
        scalars.push(becomes(0x1161 + syllable % 588 / 28));
        scalars.extend((trailing != 0).then(|| becomes(0x11A7 + trailing)));
        return;
    }

    match CANONICAL_DECOMPOSITION.binary_search_by_key(&code, |&(decomposed, _)| decomposed) {
        Ok(at) => scalars.extend(CANONICAL_DECOMPOSITION[at].1.iter().copied().map(becomes)),
        Err(_) => scalars.push(scalar),
    }
}
