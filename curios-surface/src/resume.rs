//! Where parsing resumes past a broken item, and where an inline module that nothing closes ends: read off where the items around it stand, and never off where the parser gave up, which `README.md` decides.

#[cfg(test)]
mod tests;

use {
    crate::*,
    curios_common::{Keyword, Span, is_identifier_char, recurse},
    curios_parse::{Breakage, Parsed, Parser, ParserState, ahead, is_blank, memoize, take_n},
    std::iter,
};

/// The places an item could next begin past a broken one, in the order they stand, each outside every string and comment: on its head's line, a word past a `;` in no bracket opened since the head that begins a declaration and never a term; and each line past its head that begins an item, no deeper than the first item beside it stands. The text is read once, from the broken item on.
pub fn places_past(broken: Breakage<'_>) -> impl Iterator<Item = usize> {
    places(broken, false)
}

/// [`places_past`] for an item of an inline module, the `}` that ends the module among them: the one that balances its `{`, or one that begins its line nearer the margin than the module's first item and whose line goes on as a module's end may ([`ends_a_module`]), which says that a brace within was left open.
pub fn places_in_module(broken: Breakage<'_>) -> impl Iterator<Item = usize> {
    places(broken, true)
}

/// Where the first item shares its line with what stands before it, no line can be told to stand where it does: there is no margin, and no line is a place.
///
/// **On the broken item's own line a place needs no margin.** Past a `;` that stands in none of that line's brackets, a word that begins a declaration and never a term ([`DECLARATION_HEADS`]) begins an item, since no body goes on with one: `pub let x : Nat = ; pub let y : Nat = 2;` loses `x` alone. A `let` there is a body's own and is no place. The brackets are counted from the broken item's head to the first newline outside a string or comment, so a string carried over a newline, or a block string, carries the count to the line it ends on and no further; a closer that closes nothing the count opened ends it, where a depth would be made up.
fn places(
    Breakage { text, first, began }: Breakage<'_>,
    inline: bool,
) -> impl Iterator<Item = usize> {
    let margin = indentation(text, first);
    let mut at = past_comments(text, began);
    let mut open = 0;
    let mut own = Some(0_usize);

    iter::from_fn(move || {
        loop {
            let rest = &text[at..];
            if let Some(extent) = comment_extent(rest).or_else(|| literal_extent(rest)) {
                at += extent;
                continue;
            }
            let here = at;
            let char = rest.chars().next()?;
            at += char.len_utf8();
            own = match (own, char) {
                (Some(depth), '(' | '[' | '{') => Some(depth + 1),
                (Some(depth), ')' | ']' | '}') => depth.checked_sub(1),
                (_, '\n') => None,
                (own, _) => own,
            };
            match char {
                ';' if own == Some(0) => {
                    let place = text.len() - text[at..].trim_start_matches([' ', '\t']).len();
                    if begins_declaration(&text[place..]) {
                        at = place;
                        return Some(place);
                    }
                }
                '{' if inline => open += 1,
                '}' if inline => {
                    let nearer = matches!(
                        (indentation(text, here), margin),
                        (Some(here), Some(margin)) if here < margin
                    );
                    if open == 0 || nearer && ends_a_module(&text[at..]) {
                        return Some(here);
                    }
                    open -= 1;
                }
                '\n' => {
                    let line = &text[at..];
                    let place = text.len() - line.trim_start_matches([' ', '\t']).len();
                    if margin.is_none_or(|margin| place - at > margin) {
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
                _ => {}
            }
        }
    })
}

/// Whether the line `rest` opens with goes on as one may past the `}` that ends a module: with nothing but blanks and a comment, with another `}`, or with an item's head. What goes on with an item, an `=` or a `,`, says the `}` before it was that item's own, wherever on its line it was written.
fn ends_a_module(rest: &str) -> bool {
    let rest = rest.trim_start_matches([' ', '\t', '\r']);

    rest.is_empty()
        || rest.starts_with(['\n', '}'])
        || comment_extent(rest).is_some()
        || begins_item(rest)
}

/// Whether an inline module was left open before `state`: something stands there no deeper than the module and nearer the margin than its first item, and the `}`s ahead are too few to close it and the `within` modules around it. `head` is the module's text from its first word to its first item.
pub fn left_open<'a>(head: &Span, within: usize, state: ParserState<'a>) -> Parsed<'a, bool> {
    let text = head.source.text();
    let (rest, state) = ahead().parse(state)?;
    let at = text.len() - rest.len();
    let outside = at > head.end
        && matches!(
            (indentation(text, at), indentation(text, head.start), indentation(text, head.end)),
            (Some(here), Some(own), Some(first)) if here <= own && here < first
        );
    if !outside {
        return Ok((false, state));
    }
    let (closers, state) = closers_ahead(state)?;

    Ok((closers <= within, state))
}

/// How many `}`s ahead balance no `{` ahead, remembered at each line and each brace, so that a text is read once however many of its items ask.
fn closers_ahead<'a>(state: ParserState<'a>) -> Parsed<'a, usize> {
    recurse(|| memoize(count_closers).parse(state))
}

fn count_closers<'a>(state: ParserState<'a>) -> Parsed<'a, usize> {
    let (rest, state) = ahead().parse(state)?;
    let mut at = 0;
    while let Some(char) = rest[at..].chars().next() {
        if let Some(extent) = comment_extent(&rest[at..]).or_else(|| literal_extent(&rest[at..])) {
            at += extent;
            continue;
        }
        at += char.len_utf8();
        if !matches!(char, '{' | '}' | '\n') {
            continue;
        }

        let (_, past) = take_n(rest[..at].chars().count()).parse(state)?;
        let (closers, _) = closers_ahead(past)?;
        let closers = match char {
            '}' => closers + 1,
            // It takes the first of them, where there is one.
            '{' => closers.saturating_sub(1),
            _ => closers,
        };
        return Ok((closers, state));
    }

    Ok((0, state))
}

/// How far into its line what stands at `at` does, where it is the first thing on it. A byte-order mark that leads the file is no thing on its line.
fn indentation(text: &str, at: usize) -> Option<usize> {
    let before = text[..at].trim_end_matches([' ', '\t']);

    (before.is_empty() || before.ends_with(['\n', '\u{FEFF}'])).then_some(at - before.len())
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

/// Whether `text` opens with a word that begins a declaration and can begin no term ([`DECLARATION_HEADS`]), a blank after it. A `pub and` goes on with a group and begins none.
fn begins_declaration(text: &str) -> bool {
    match keyword(text) {
        Some((Keyword::Pub, rest)) => !matches!(keyword(rest), Some((Keyword::And, _))),
        Some((word, _)) => DECLARATION_HEADS.contains(&word),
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
