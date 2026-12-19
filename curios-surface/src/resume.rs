//! Where parsing resumes past a broken item: read off where the items around it stand, and never off where the parser gave up, which `README.md` decides.

#[cfg(test)]
mod tests;

use {
    crate::*,
    curios_common::{Keyword, is_identifier_char},
    curios_parse::{Breakage, is_blank},
    std::iter,
};

/// The places an item could next begin past a broken one, in the order they stand: each line past its head that begins an item, no deeper than the first item beside it stands and outside every string and comment. The text is read once, from the broken item on.
pub fn places_past(Breakage { text, first, began }: Breakage<'_>) -> impl Iterator<Item = usize> {
    let margin = column(text, first);
    let mut at = past_comments(text, began);

    iter::from_fn(move || {
        loop {
            let rest = &text[at..];
            if let Some(extent) = comment_extent(rest).or_else(|| literal_extent(rest)) {
                at += extent;
                continue;
            }
            let char = rest.chars().next()?;
            at += char.len_utf8();
            if char != '\n' {
                continue;
            }

            let line = &text[at..];
            let place = text.len() - line.trim_start_matches([' ', '\t']).len();
            if place - at > margin {
                continue;
            }
            // A documentation block is one candidate, judged by the head it documents.
            at = match text[place..].starts_with("---") {
                true => past_comments(text, place),
                false => place,
            };
            if begins_item(&text[at..]) {
                return Some(place);
            }
        }
    })
}

/// How far into its line `at` stands, a byte-order mark that leads the file counting for nothing.
fn column(text: &str, at: usize) -> usize {
    let start = text[..at].rfind('\n').map_or(0, |index| index + 1);

    text[start..at].trim_start_matches('\u{FEFF}').len()
}

/// Past the blanks and comments at `at`, a documentation block among them.
fn past_comments(text: &str, mut at: usize) -> usize {
    loop {
        at = text.len() - text[at..].trim_start_matches(is_blank).len();
        match comment_extent(&text[at..]) {
            Some(extent) => at += extent,
            None => return at,
        }
    }
}

/// Whether `text` opens with an item's head: `pub` or a declaring word, and a blank after it. A `pub and` goes on with a group and begins none.
fn begins_item(text: &str) -> bool {
    match keyword(text) {
        Some((Keyword::Pub, rest)) => !matches!(keyword(rest), Some((Keyword::And, _))),
        Some((word, _)) => ITEM_HEADS.contains(&word),
        None => false,
    }
}

/// The keyword `text` opens with and what follows it past the blanks that end it, where it opens with one.
fn keyword(text: &str) -> Option<(Keyword, &str)> {
    let (word, rest) = text.split_at(text.find(|char| !is_identifier_char(char))?);
    if !rest.starts_with(is_blank) {
        return None;
    }

    Some((Keyword::read(word)?, rest.trim_start_matches(is_blank)))
}
