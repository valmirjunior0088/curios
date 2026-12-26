use {
    super::{Mark, Parsed, Parser, ParserError, ParserState, Stated},
    curios_common::{Span, is_identifier_char},
    curios_unicode::{is_control, is_default_ignorable, is_white_space},
};

/// Succeeds with `a` without consuming input — the monadic return, for injecting an already-known value into a combinator chain.
pub fn pure<'a, A>(a: A) -> impl Parser<'a, A> {
    move |state: ParserState<'a>| Ok((a, state))
}

/// Always fails with `message` at the current offset. Since it consumes nothing, the failure is recoverable by an enclosing [`Parser::or`] at the same position — the usual way to reject a value from inside [`Parser::flat_map`] after semantic inspection.
pub fn fail<'a, A>(message: impl Into<Stated>) -> impl Parser<'a, A> {
    move |state: ParserState<'a>| -> Parsed<'a, A> { Err(ParserError::missed(state, message)) }
}

/// Always fails for want of `wanted` at the current offset, saying what stands there in its place.
pub fn miss<'a, A>(wanted: &'static str) -> impl Parser<'a, A> {
    move |state: ParserState<'a>| -> Parsed<'a, A> { Err(ParserError::production(state, wanted)) }
}

/// Always fails with `error` — for a caller that read an error out of a recovered repetition and decided the parse as a whole must not survive it, or that caught one with [`refusal`] to raise once it knew more.
pub fn raise<'a, A>(error: ParserError) -> impl Parser<'a, A> {
    move |state: ParserState<'a>| -> Parsed<'a, A> { Err(error.weighed(state)) }
}

/// Succeeds with the value in hand, or fails with the error in hand as it stands: [`pure`] and [`raise`] over a result already decided, for a grammar that read a form, weighed it, and now answers one way or the other.
pub fn settled<'a, A>(result: Result<A, ParserError>) -> impl Parser<'a, A> {
    move |state: ParserState<'a>| result.map(|item| (item, state))
}

/// Always refuses, with `message`, the text from `start` to the current offset: text the grammar has read and a rule of its own forbids. The report covers that text, and the failure weighs at the current offset, so [`Parser::or`] tells it over a token another alternative missed there.
pub fn fail_from<'a, A, S>(start: &Mark, message: S) -> impl Parser<'a, A> + use<'a, A, S>
where
    S: Into<Stated>,
{
    let start = start.offset();
    move |state: ParserState<'a>| -> Parsed<'a, A> {
        Err(ParserError::refused(state.source(), start, state.offset(), message).weighed(state))
    }
}

/// Always fails with `message` where the last written text ended: for a token owed right after the text before it, which the parse misses only once it has read on over the blanks and comments that follow, refused where it is owed rather than at the word that stands next. The failure sits where it is reported, so in [`Parser::or`]'s tie-break it ranks behind an alternative that read further, and a caller that owes the token commits it.
pub fn fail_after<'a, A, S>(message: S) -> impl Parser<'a, A> + use<'a, A, S>
where
    S: Into<Stated>,
{
    move |state: ParserState<'a>| -> Parsed<'a, A> {
        Err(ParserError::missed(state.jump_to(state.written()), message))
    }
}

/// Always refuses, with `message`, `read`, text the parse has read past: a word, a path or a label refused for what was learned after it. The report covers that text and nothing after it, the blanks the parse read on over included, and the failure weighs where the text ends, which is where [`Parser::or`] ranks it.
pub fn fail_at<'a, A, S>(read: &Span, message: S) -> impl Parser<'a, A> + use<'a, A, S>
where
    S: Into<Stated>,
{
    let (start, end) = (read.start, read.end);
    move |state: ParserState<'a>| -> Parsed<'a, A> {
        Err(ParserError::refused(state.source(), start, end, message))
    }
}

/// Always declines `read`, text the parse has read, with `message`: it is not what is read here, and another reading may take it. [`fail_at`]'s report, weighed where the text begins, as [`Parser::and_then`]'s is.
pub fn decline_at<'a, A, S>(read: &Span, message: S) -> impl Parser<'a, A> + use<'a, A, S>
where
    S: Into<Stated>,
{
    let (start, end) = (read.start, read.end);
    move |state: ParserState<'a>| -> Parsed<'a, A> {
        Err(ParserError::declined(state.source(), start, end, message))
    }
}

/// The failure [`fail_from`] would report here, as a value and without failing: for a grammar that reads a form it will refuse before it has read the token that makes the refusal its own, and [`raise`]s it once it has. The report covers the text from `start` to the current offset, as `fail_from`'s does.
pub fn refusal<'a, S>(start: &Mark, message: S) -> impl Parser<'a, ParserError> + use<'a, S>
where
    S: Into<Stated>,
{
    let start = start.offset();
    move |state: ParserState<'a>| {
        Ok((
            ParserError::refused(state.source(), start, state.offset(), message),
            state,
        ))
    }
}

/// Consumes exactly the literal `expected`, yielding nothing. On mismatch the error sits at the *pre-consumption* offset, so it loses [`Parser::or`]'s tie-break to any alternative that read further — which, the failure being uncommitted, is what makes a keyword or punctuation probe safe as the first token of an alternative. The mismatch message quotes the token standing there whole ([`obtained`]), never cut to the literal's length.
pub fn take_exact<'a>(expected: &'static str) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| match state.after(expected) {
        Some(next) => Ok(((), next)),
        None => Err(ParserError::expected(state, expected)),
    }
}

/// Consumes the keyword `expected`, the word standing here where it is that one, and yields its span: a word is the run of identifier characters, so `end` is not read off the head of `ending`. On another word, and where no word begins, the failure sits here, as a missed literal's does: a word that is not the keyword was looked at and not read, so a reader of keywords gets no further into it than one that never asked.
///
/// The failure holds the keyword alone, and what stood in its place is read off the source where a report asks: a grammar tries a keyword wherever an alternative could begin, so nearly every such failure is dropped unread, and one worded as it is raised would copy the run of punctuation ahead of it at every probe.
pub fn take_keyword<'a>(expected: &'static str) -> impl Parser<'a, Span> {
    move |state: ParserState<'a>| {
        let (word, next) = state.take_while(is_identifier_char);

        match word == expected {
            true => Ok((state.span_to(&next), next)),
            false => Err(ParserError::keyword(state, expected)),
        }
    }
}

/// Consumes exactly `expected` characters — counted as `char`s, not bytes — and yields them; fails if the input ends first. How the lexical layer grabs one character to dispatch on via [`Parser::flat_map`], e.g. reading the character after a string-literal `\` escape.
pub fn take_n<'a>(expected: usize) -> impl Parser<'a, &'a str> {
    move |state: ParserState<'a>| match state.take_n(expected) {
        Some((obtained, state)) => Ok((obtained, state)),
        None => Err(ParserError::missed(
            state,
            vec![
                "obtained: the end of the file".to_string(),
                format!("expected: {expected} more characters"),
            ],
        )),
    }
}

/// Consumes the longest (possibly empty) prefix of characters satisfying `f` and yields it. Never fails — pair it with a non-empty check (or start it with a mandatory first character) when the empty match must not count as progress.
pub fn take_while<'a>(f: impl FnMut(char) -> bool) -> impl Parser<'a, &'a str> {
    move |state: ParserState<'a>| Ok(state.take_while(f))
}

/// The input from the current offset to its end, consuming none of it and reading none: what a grammar asks for where a failure says what it found in a token's place, or where the next character alone decides. A slice of the source, so asking costs nothing the input's length sets — where [`look_ahead`](crate::look_ahead) over a [`take_while`] that accepts everything reads every character left, at every position it is tried.
pub fn ahead<'a>() -> impl Parser<'a, &'a str> {
    |state: ParserState<'a>| Ok((state.rest(), state))
}

/// Succeeds (consuming nothing) only when the input is exhausted. Top-level grammars end with this so trailing garbage is a parse error — [`run_parser`](crate::run_parser) itself does not require the input to be fully consumed.
pub fn take_eof<'a>() -> impl Parser<'a, ()> {
    |state: ParserState<'a>| match state.is_finished() {
        true => Ok(((), state)),
        false => Err(ParserError::missed(state, "expected: the end of the file")),
    }
}

/// Whether `char` is a blank: a space, a tab, a newline or a carriage return, the characters that separate tokens and mean nothing else. Unicode calls more characters white space, and a grammar that took them would read a no-break space as a separator its reader cannot see.
pub fn is_blank(char: char) -> bool {
    matches!(char, ' ' | '\t' | '\n' | '\r')
}

/// Whether `char` prints as nothing, or as a blank the grammar does not take: what the Unicode Character Database the toolchain pins calls white space other than a blank, a control character, or default-ignorable — a zero-width space or joiner, a byte-order mark, a soft hyphen, a direction mark or override, a variation selector, a Hangul filler, a tag.
pub fn unseen(char: char) -> bool {
    !is_blank(char) && (is_white_space(char) || is_control(char) || is_default_ignorable(char))
}

/// `text` as a report quotes it: a character its reader could not see is spelled by its code point, `U+200B`.
pub fn shown(text: &str) -> String {
    let mut shown = String::with_capacity(text.len());
    for char in text.chars() {
        match unseen(char) {
            true => shown.push_str(&format!("U+{:04X}", char as u32)),
            false => shown.push(char),
        }
    }

    shown
}

/// The token `rest` opens with, as a report quotes and underlines what stands in a missed one's place: a word whole; a bracket, a comma, a semicolon or a quote alone, since none is ever part of a longer token; and otherwise the run of symbols up to one of those, a blank or a word. Empty where a blank or the end of the input stands.
///
/// The token is what its reader wrote. Cut to the length of the literal that was expected, a missed `|` would name the `e` of the `end` standing in its place, a fragment that names nothing; run on over its neighbours, a missed operand would name the `);` that closes a call and ends its statement.
pub fn standing(rest: &str) -> &str {
    let alone = |char: char| {
        matches!(
            char,
            '(' | ')' | '[' | ']' | '{' | '}' | ',' | ';' | '"' | '\''
        )
    };
    let width = match rest.chars().next() {
        None => 0,
        Some(first) if is_blank(first) => 0,
        Some(first) if alone(first) => first.len_utf8(),
        Some(first) => {
            let worded = is_identifier_char(first);
            rest.find(|char| is_blank(char) || alone(char) || is_identifier_char(char) != worded)
                .unwrap_or(rest.len())
        }
    };

    &rest[..width]
}

/// What stands at the head of `rest`, as a failure says it after `obtained`: the token there ([`standing`]), quoted; a blank, where one stands first; and the end of the file at it alone, since a caret before a blank has text after it.
pub fn obtained(rest: &str) -> String {
    let found = standing(rest);

    match (found.is_empty(), rest.is_empty()) {
        (false, _) => format!("`{}`", shown(found)),
        (true, true) => "the end of the file".to_string(),
        (true, false) => "a blank".to_string(),
    }
}

/// Succeeds (consuming nothing) only where a blank ([`is_blank`]) stands immediately before the current offset, or at the start of the input. The infix operator parser uses it to require a space on the *left* of an operator — the right space is required by consuming whitespace after the symbol — so `a - 42` is subtraction while the glued `-42` stays a literal.
pub fn preceded_by_space<'a>() -> impl Parser<'a, ()> {
    |state: ParserState<'a>| {
        let preceded = state.char_before().is_none_or(is_blank);

        match preceded {
            true => Ok(((), state)),
            false => Err(ParserError::missed(
                state,
                "expected whitespace before operator",
            )),
        }
    }
}

/// Succeeds (consuming nothing) only when the remaining input does *not* start with `unexpected`. A negative look-ahead — e.g. to read a postfix `!` only when it is not the start of the `!=` operator.
pub fn not_ahead<'a>(unexpected: &'static str) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| match state.rest().starts_with(unexpected) {
        true => Err(ParserError::unexpected(state, unexpected)),
        false => Ok(((), state)),
    }
}
