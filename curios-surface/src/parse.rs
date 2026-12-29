mod literals;
pub use literals::literal_extent;
use literals::*;

mod marks;
use marks::*;

mod tuples;
use tuples::*;

mod patterns;
use patterns::*;

mod match_expr;
use match_expr::*;

mod expr;
use expr::*;
pub use expr::{DECLARATION_HEADS, nests_right, op_precedence, parse_body, parse_term};

mod top_level;
use top_level::*;
pub use top_level::{ITEM_HEADS, parse_opening_word, parse_top_item};

mod core_text;
pub use core_text::{CoreFormatInput, parse_core_for_format, witness_named};

#[cfg(test)]
mod test_support;
#[cfg(test)]
mod tests;

use {
    super::{Dialect, Doc, Label, MatchPattern, Name, Program, Term},
    curios_common::{
        Keyword, Qualifier, Source, Span, Standing, is_identifier_char, is_identifier_start,
        is_reserved, series,
    },
    curios_parse::{
        Breakage, Parsed, Parser, ParserError, ParserState, Recovered, Stated, ahead, commit,
        decline_at, fail, fail_after, fail_at, fail_from, is_blank, kept, look_ahead, many0, mark,
        miss, not_ahead, placed, pure, recover, run_parser, spanned, standing, tagging, take_eof,
        take_exact, take_keyword, take_n, take_while, trivia, uncommit,
    },
    curios_tracing::profile,
    std::{fmt, iter, sync::Arc},
};

/// What the grammar reads in one dialect and not the other ([`Dialect`]): the productions of the forms only Curios/Core writes. A program has none, so where Curios/Core reads one the program's grammar fails without consuming, and what stands there is refused as a token it did not expect.
pub trait Grammar: Dialect {
    /// Whether a `use` member is written with the word its binder is read by: in Curios/Core, where a witness binder is a variable, and not in a program, where resolution reaches it.
    const NAMES_WITNESSES: bool;

    /// An operand only this dialect writes, a call chain and all.
    fn parse_form<'a>(state: ParserState<'a>) -> Parsed<'a, Term<Self>>;

    /// A primary only this dialect writes, which a call chain may follow.
    fn parse_atom<'a>(state: ParserState<'a>) -> Parsed<'a, Term<Self>>;

    /// The sort a nominal declaration's head lands in.
    fn parse_result_sort<'a>(state: ParserState<'a>) -> Parsed<'a, Term<Self>>;

    /// What a decorator states before a declaration's word, or before a case.
    fn parse_fields<'a>(state: ParserState<'a>) -> Parsed<'a, Self::Fields>;

    /// A pattern only this dialect writes, and none in a program.
    fn parse_pattern_form<'a>(state: ParserState<'a>) -> Parsed<'a, MatchPattern<Self>>;

    /// A declaration's name and what follows it, with the head the dialect writes beside the label: a program declares a label, and Curios/Core the absolute path the label ends, under the decorator `fields` read before the declaring word.
    fn declaring<'a, T: 'a>(
        fields: Self::Fields,
        rest: impl Parser<'a, T>,
    ) -> impl Parser<'a, ((Self::Head, Label), T)>;
}

impl Grammar for Program {
    const NAMES_WITNESSES: bool = false;

    fn parse_form<'a>(state: ParserState<'a>) -> Parsed<'a, Term> {
        fail("a program writes no form of Curios/Core").parse(state)
    }

    fn parse_atom<'a>(state: ParserState<'a>) -> Parsed<'a, Term> {
        fail("a program writes no form of Curios/Core").parse(state)
    }

    fn parse_result_sort<'a>(state: ParserState<'a>) -> Parsed<'a, Term> {
        parse_sort(state)
    }

    fn parse_pattern_form<'a>(state: ParserState<'a>) -> Parsed<'a, MatchPattern> {
        fail("a pattern only Curios/Core writes").parse(state)
    }

    fn parse_fields<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
        pure(()).parse(state)
    }

    fn declaring<'a, T: 'a>((): (), rest: impl Parser<'a, T>) -> impl Parser<'a, (((), Label), T)> {
        declared(rest).map(|(label, rest)| (((), label), rest))
    }
}

/// The leave a program's sugar is read under, consuming nothing: granted where the dialect holds sugar, and in Curios/Core, which holds none, a failure, so a production that begins with it is none there and the token it would have read is refused as one the grammar did not expect.
fn parse_leave<'a, D: Dialect>(state: ParserState<'a>) -> Parsed<'a, D::Leave> {
    match D::leave() {
        Some(leave) => pure(leave).parse(state),
        None => fail("Curios/Core writes no program's sugar").parse(state),
    }
}

/// `parser`'s form as a program's sugar, read under [`parse_leave`].
fn sugar<'a, D: Dialect, T: Clone + fmt::Debug + PartialEq>(
    parser: impl Parser<'a, T>,
) -> impl Parser<'a, D::Sugar<T>> {
    move |state: ParserState<'a>| {
        parse_leave::<D>
            .and(parser)
            .map(|(leave, form)| D::sugar(leave, form))
            .parse(state)
    }
}

/// What `parser` reads, which a program may leave out and Curios/Core always writes ([`Dialect::Stated`]).
fn omissible<'a, D: Dialect, T: Clone + fmt::Debug + PartialEq>(
    parser: impl Parser<'a, T>,
) -> impl Parser<'a, D::Stated<T>> {
    move |state: ParserState<'a>| match D::leave() {
        Some(leave) => parser
            .map(D::stated)
            .or(pure(D::omitted(leave)))
            .parse(state),
        None => parser.map(D::stated).parse(state),
    }
}

/// The span every reading of a source opens, grouped by what it reads the source as.
pub const PARSE: &str = "parse";

/// The term `source` holds, whole, in the dialect `D`.
pub fn parse_whole_term<D: Grammar>(source: &Arc<Source>) -> Result<Term<D>, ParserError> {
    profile!(PARSE, group = "term");
    run_parser(source, |state| {
        parse_whitespace
            .and_keep(parse_body::<D>)
            .and_drop(take_eof)
            .parse(state)
    })
    .map(|ran| ran.value)
}

/// The formatter's optional tail: a whole term when one follows, `None` at end of input. The term comes first so that a tail garbled past its first token commits under [`Parser::or`]'s progress rule and is refused with the term's own message at its own position — what the compiler reports for the same program. A module file's items end at end of input, where the term fails without progress, and the alternative answers `None`.
pub fn parse_optional_term<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, Option<Term<D>>> {
    parse_body::<D>
        .map(Some)
        .or(take_eof().map(|()| None))
        .parse(state)
}

/// What refuses a `--` glued to what follows it: the plain comment is `-- `, with the space, or a bare `--` ending its line.
const COMMENT_SPACING: &str = "a comment opens with `-- `, with the space, or ends its line";

/// What refuses a `---` glued to what follows it.
const DOC_SPACING: &[&str] = &[
    "a documentation comment opens with `--- `, its space included",
    "without the space, the line ends after `---`",
];

/// What refuses a `---` after code on its line.
const DOC_TRAILING: &[&str] = &[
    "a documentation comment takes a line of its own",
    "`---` cannot follow code",
];

/// What refuses two `---` blocks with a blank line or a plain comment between them and nothing declared in between.
const DOC_TWICE: &[&str] = &[
    "two documentation comments precede one declaration",
    "an empty `---` line is a paragraph break",
    "join them",
];

/// What refuses a `---` block followed by anything but what it may document.
pub const DOC_BEFORE_NOTHING: &[&str] = &[
    "a documentation comment stands right above what it documents",
    "that is a declaration, a constructor, a field or a concept method",
];

/// What refuses a term standing past a program's final one. It states the rule and not the reader's intent: that the term before it is an action is nothing the grammar knows, so the sequencing form is given as what is written where it is one, `()` for the `{}` most actions yield, which `unit-wildcard` asks for, and `_` for a result dropped.
const PROGRAM_CLOSES_WITH_ONE_TERM: &[&str] = &[
    "a program ends in one term, the description it performs",
    "this is a second term",
    "an action that answers `{}` runs before it as `let () = …!;`",
    "one whose answer is dropped runs before it as `let _ = …!;`",
];

/// What refuses a `;` standing past a program's final term.
const PROGRAM_TAKES_NO_SEMICOLON: &[&str] = &[
    "a program ends in one term, the description it performs",
    "no `;` follows it",
    "an action that answers `{}` runs before it as `let () = …!;`",
    "one whose answer is dropped runs before it as `let _ = …!;`",
];

/// The end of a program: its input exhausted past the final term. What stands there in its place is refused as what it is, rather than left for `take_eof` to report as a token the grammar did not expect: a documentation block, which documents nothing; a `;`, which closes a declaration and no term; and a second term, where a program has one.
///
/// The last two consume what they refuse, so each stands past the choice point and outranks `take_eof` in [`Parser::or`]'s tie-break, with its caret on what it read. Whether a term stands there is probed and the probe's own failure dropped: what begins no term is still a token the end of input was expected in place of, and not a term that was wanted.
pub fn parse_program_end<'a, D: Grammar>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_eof()
        .or(look_ahead(take_exact("---")).and_keep(commit(fail(DOC_BEFORE_NOTHING))))
        .or(mark()
            .and_drop(take_exact(";"))
            .flat_map(|start| fail_from(&start, PROGRAM_TAKES_NO_SEMICOLON)))
        .or(mark()
            .and(look_ahead(parse_body::<D>).map(|_| true).or(pure(false)))
            .flat_map(|(start, begins_a_term)| match begins_a_term {
                true => take_n(1)
                    .and_keep(fail_from(&start, PROGRAM_CLOSES_WITH_ONE_TERM))
                    .boxed(),
                false => take_eof().boxed(),
            }))
        .parse(state)
}

/// The head of a file: a byte-order mark where one leads it, then blanks and comments. The mark is no part of the program, so it is passed over where it stands and every span keeps the file's own offsets; nothing writes one back, and a mark anywhere else is a character the grammar does not take.
pub fn parse_file_head<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    take_exact("\u{FEFF}")
        .or(pure(()))
        .and_keep(parse_whitespace)
        .parse(state)
}

/// The blanks and comments after a token, read as [`trivia`]: a place ends before them.
pub fn parse_whitespace<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    // A `many0` loop over comment-then-whitespace runs, not recursion per comment line: an N-line comment banner would otherwise nest N native frames.
    trivia(take_while(is_blank).and(many0(|| parse_comment)))
        .map(|_| ())
        .parse(state)
}

/// A comment and the blanks after it.
fn parse_comment<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    // The head is recoverable, because the absence of a comment is how a run of them ends and a `---` is not a comment but the documentation syntax the caller reads next. Everything after the head is not: a `--` glued to a word is a mistake nothing else can diagnose.
    //
    // The span kept covers `--` through the end of the line, newline excluded. Keeping it is sound here because this parser never runs inside a string or character literal — literal interiors are consumed atomically by their own parsers — so every kept span is a genuine comment of the winning parse. A memoized result that skips text has kept its comments already, when it was first parsed.
    kept(not_ahead("---").and_drop(take_exact("--")).and_drop(commit(
        comment_spacing(COMMENT_SPACING).and_drop(take_while(|char| char != '\n')),
    )))
    .and_drop(take_while(is_blank))
    .map(|_| ())
    .parse(state)
}

/// [`parse_whitespace`] that reads past each comment it cannot read, answering them as [`recover`] does.
pub fn parse_whitespace_past_broken<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<Recovered<()>>> {
    trivia(take_while(is_blank).and_keep(recover(
        || parse_comment,
        |Breakage { text, began, .. }: Breakage<'_>| {
            let after = began + line_end(&text[began..]);

            iter::once(text.len() - text[after..].trim_start_matches(is_blank).len())
        },
    )))
    .parse(state)
}

/// How far the comment `text` opens with runs, whatever it says: to the end of its line, newline excluded, a line of a documentation block as a plain comment. `None` where `text` opens with none.
pub fn comment_extent(text: &str) -> Option<usize> {
    text.starts_with("--").then(|| line_end(text))
}

/// Where the line `text` opens with ends: at its newline, or with the text.
fn line_end(text: &str) -> usize {
    text.find('\n').unwrap_or(text.len())
}

/// After a comment's opener: a space, consumed, or the line's end, left alone — and anything else refused with `message`, fatally, since the opener was consumed.
fn comment_spacing<'a>(message: impl Into<Stated> + 'a) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| {
        ahead()
            .flat_map(move |rest| match rest.chars().next() {
                Some(' ') => take_exact(" ").boxed(),
                None | Some('\n') | Some('\r') => pure(()).boxed(),
                Some(_) => fail(message).boxed(),
            })
            .parse(state)
    }
}

/// One line of a documentation comment: `---` at the start of its line, its separator, the text to the line's end, and the line break with the indentation of the next line — so the next `---` is read as the same block only when it is on the very next line.
fn parse_doc_line<'a>(state: ParserState<'a>) -> Parsed<'a, String> {
    spanned(take_exact("---"))
        .flat_map(|(span, ())| {
            let text = &span.source.text();
            let line_start = text[..span.start].rfind('\n').map_or(0, |index| index + 1);
            match text[line_start..span.start].chars().all(is_blank) {
                true => pure(()).boxed(),
                false => commit(fail(DOC_TRAILING)).boxed(),
            }
        })
        .and_drop(commit(comment_spacing(DOC_SPACING)))
        .and_keep(
            take_while(|char| char != '\n').map(|line| line.trim_end_matches('\r').to_string()),
        )
        .and_drop(take_exact("\n").or(take_eof))
        .and_drop(take_while(|char| char == ' ' || char == '\t'))
        .parse(state)
}

/// The source from the head a documentation block runs up to.
pub fn text_after(doc: &Doc) -> &str {
    match &doc.span {
        Some(span) => &span.source.text()[span.end..],
        None => "",
    }
}

/// The documentation comment above what comes next, or `None` when there is none: consecutive `---` lines, then the whitespace and plain comments up to the documented head. A second block before that head is refused, so a stray block far above can never be silently absorbed into a declaration's prose.
///
/// The head itself is not parsed here. Every caller reads it next and decides what a block may precede, committing the failure when there was a block: a documentation comment followed by nothing it may document is the diagnosis, never a reason to backtrack.
pub fn parse_doc<'a>(state: ParserState<'a>) -> Parsed<'a, Option<Doc>> {
    mark()
        .and(many0(parse_doc_line))
        .flat_map(|(start, lines)| match lines.is_empty() {
            true => pure(None).boxed(),
            // Committed: a block has been read, so a second one before the head is the diagnosis, and backtracking would hand the first to the term grammar, whose decimal reader takes `---` for a literal's head.
            false => parse_whitespace
                .and_keep(commit(not_ahead("---").map_err(DOC_TWICE)))
                .and_keep(mark)
                .map(move |end| {
                    Some(Doc {
                        lines,
                        span: Some(start.to(&end)),
                    })
                })
                .boxed(),
        })
        .parse(state)
}

fn parse_literal<'a>(expected: &'static str) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| take_exact(expected).and_drop(parse_whitespace).parse(state)
}

/// What refuses a `=` that stands past a whole term.
const A_TERM_HOLDS_NO_EQUALS: &[&str] = &[
    "`=` gives a name its value, as in `let x = …;`",
    "a comparison is written `==`",
];

/// What refuses a `=` past an argument: another language's argument given under its parameter's name, or a comparison.
const AN_ARGUMENT_HAS_NO_NAME: &[&str] = &[
    "arguments are written in the parameters' order, without names",
    "a comparison is written `==`",
];

/// The `=` of a bind: one `=`, neither the `=>` that opens a body nor `==`, each refused where it begins.
fn parse_binds<'a>(state: ParserState<'a>) -> Parsed<'a, ()> {
    not_ahead("=>")
        .and_drop(not_ahead("=="))
        .and_keep(take_exact("="))
        .parse(state)
}

/// What follows a whole term, read by whoever wants a token of its own there: nothing of this reader's, save a `=`, which is refused where it stands with `message`, what it can have been meant for. The refusal commits, since no reading of the text takes a `=` there. A `=` after an annotation's type is the bind's, so this is asked past a value alone, and never by a lambda past its own body, since an annotation may be one; and Curios/Core, which writes no operator, refuses one as any token it does not want.
fn refuse_equals<'a, D: Dialect>(message: &'static [&'static str]) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| {
        parse_leave::<D>
            .and_keep(look_ahead(parse_binds))
            .and_keep(mark())
            .and_drop(take_exact("="))
            .flat_map(move |start| commit(fail_from(&start, message)))
            .or(pure(()))
            .parse(state)
    }
}

/// The `;` that ends `item`, consuming nothing after it. It is read where it stands, past the blanks and comments after the item's last character, and refused where it is missing just past that character, where it is written, naming what it ends, rather than at the word that stands next, lines below. The refusal is committed: the item is read whole, so its `;` is owed and nothing reads the text another way.
fn parse_terminator<'a>(item: &'static str) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| {
        take_exact(";")
            .or(|| {
                commit(fail_after(vec![
                    "expected: `;`".to_string(),
                    format!("{item} ends with `;`"),
                ]))
            })
            .parse(state)
    }
}

// A word: a non-empty run of the identifier characters, consuming no whitespace. An identifier is one, and so are a keyword and a word that begins with a digit, which whoever reads a name refuses by its own rule.
fn parse_word_raw<'a>(state: ParserState<'a>) -> Parsed<'a, &'a str> {
    take_while(is_identifier_char)
        .flat_map(|word| match word.is_empty() {
            true => miss("an identifier").boxed(),
            false => pure(word).boxed(),
        })
        .parse(state)
}

// An identifier alone, consuming no whitespace — the building block of the tight (whitespace-free) positions, as a projection's label glued to its `.`. A word that begins with a digit is none: wherever a term stands it is read as a number, so a name spelled by one could be declared and never read.
pub fn parse_identifier_raw<'a>(state: ParserState<'a>) -> Parsed<'a, &'a str> {
    parse_word_raw
        .and_then(|word| match begins_a_name(word) {
            true => Ok(word),
            false => Err(digit_led(word)),
        })
        .parse(state)
}

// Whether `word`, a non-empty run of the identifier characters, begins as an identifier does.
fn begins_a_name(word: &str) -> bool {
    word.chars().next().is_some_and(is_identifier_start)
}

fn parse_identifier<'a>(state: ParserState<'a>) -> Parsed<'a, &'a str> {
    parse_identifier_raw.and_drop(parse_whitespace).parse(state)
}

// A word as [`parse_identifier`] reads one, carrying the span of the word alone, so what it names can be answered where it is written. A reserved word is read as any other is, by a reader that refuses it by name itself.
fn parse_written_word<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    parse_written_word_raw
        .and_drop(parse_whitespace)
        .parse(state)
}

/// The word of a member written `word: type`, read through its `:`. A reserved word with no `:` after it opens the term such a member may be as well, so it is declined where it stands, and not read for the `:` to be missed after it.
fn parse_member_word<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    parse_written_word
        .and(ahead())
        .and_then(
            |(word, rest)| match is_reserved(word.as_str()) && !rest.starts_with(':') {
                true => Err(reserved_keyword(word.as_str())),
                false => Ok(word),
            },
        )
        .and_drop(parse_literal(":"))
        .parse(state)
}

// [`parse_written_word`], consuming no whitespace: a projection's label, glued to its `.`.
fn parse_written_word_raw<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    spanned(parse_identifier_raw)
        .map(|(span, word)| Label::spanned(word, span))
        .parse(state)
}

// An identifier at a declaring position, or where a field's label or a constructor's tag is written again, carrying the span of the word alone: the trailing whitespace is consumed after the span closes, so a report about the declaration underlines the name and nothing after it.
//
// A keyword is refused here for the reason `parse_name` refuses one in a path (`name_from_segments`): the declaring and the referring side have to agree on what a name is, or a declaration binds a word no reference can spell. Accepted, `def match : Nat = 1;` would be unreachable — every later `match` is the keyword, so the binding would report only as unused, and in expression position the tail would read as a match with no scrutinee.
//
// A word that begins with a digit is refused for the same reason: every later `5` is the number, so `let 5 = 3;` would bind what nothing reads, and `[5, ..tail]` would bind the head where its writer meant to test it.
//
// Safe as the last alternative of a choice because every keyword-valued spelling the grammar does admit is parsed by an earlier one: `parse_bool_match_pattern` precedes `parse_slot` in `parse_match_pattern_inner`.
fn parse_label<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    parse_word_as(unnameable).parse(state)
}

// A binder's name: [`parse_label`], refusing a sort as well, which no term can read as the binder — every term reading `Type` reads the sort. A field's label and a declaration's name keep [`parse_label`]'s refusals alone, since a projection reads `.Type` and a path `/Sort`.
fn parse_binder_label<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    parse_word_as(unbindable).parse(state)
}

// The word a member written `word: type` states in its name's place, read through its `:`, carrying the span of the word alone: the name its binder takes, or `_` where nothing reads one. Past the colon the word is a binder's and nothing else's, so a word no term can read is refused there, committed, with the caret on the word: uncommitted, the term the same word opens would be tried in its place and fail at the colon, naming the colon for a mistake about the name.
fn parse_bound_word<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    mark()
        .and(parse_member_word)
        .flat_map(|(start, word)| match unbindable(&word) {
            None => pure(word).boxed(),
            Some(refusal) => commit(fail_from(&start, refusal)).boxed(),
        })
        .parse(state)
}

// A *declaration's own* name — the word after `def`, `mod`, `induct`, `struct`, `concept`, `foreign` or `test`, and each selector of a `use` group. [`parse_label`] past a word that can be none, refused ([`refuse_unnameable`]) and the refusal committed: these positions sit past the prefix that discriminates them, so the refusal is the branch's diagnosis rather than a guess, and `Parser::or` must not discard it for a sibling that happened to read further before giving up.
//
// Uncommitted, it would be weighed as a word another reading may take, and lose to any that read on: `use /std/{match}` would expect a `}`, naming the brace for a mistake about a name.
pub fn parse_declared_label<'a>(state: ParserState<'a>) -> Parsed<'a, Label> {
    commit(refuse_unnameable(DECLARATION_HAS_A_NAME, pure(())))
        .and_keep(parse_label)
        .parse(state)
}

/// A declared label and what follows it, the failure of the rest named for the label ([`tagging`]): what lets a loop recovering past the item say which declaration broke.
pub fn declared<'a, T: 'a>(rest: impl Parser<'a, T>) -> impl Parser<'a, (Label, T)> {
    named(parse_declared_label, rest)
}

/// `name`'s label and what follows it, the failure of the rest named for the label.
fn named<'a, T: 'a>(
    name: impl Parser<'a, Label>,
    rest: impl Parser<'a, T>,
) -> impl Parser<'a, (Label, T)> {
    move |state: ParserState<'a>| {
        name.flat_map(move |label| {
            tagging(Some(label.to_string()), rest).map(move |rest| (label, rest))
        })
        .parse(state)
    }
}

// A word as a name, declined where `refusal` says why it cannot be one: another reading may take the word.
fn parse_word_as<'a>(refusal: fn(&str) -> Option<String>) -> impl Parser<'a, Label> {
    move |state: ParserState<'a>| {
        spanned(parse_word_raw)
            .flat_map(move |(span, text)| match refusal(text) {
                None => pure(Label::spanned(text, span)).boxed(),
                Some(refusal) => decline_at(&span, refusal).boxed(),
            })
            .and_drop(parse_whitespace)
            .parse(state)
    }
}

// A word that can be no name, written where a declaration is named, a field labelled or a constructor's tag stands, refused at the word: a keyword, a word that begins with a digit, and `_`, of which the site says what it would have named (`nameless`). `introducer` is what makes a word a name there, and what follows it is only looked at, so a site asks this ahead of its own forms: a term may open with a reserved word, and `true` and `5` are each one whole, past which no later alternative is tried. What `introducer` refuses is no refusal of this one's, the text being a term's as readily.
//
// The refusal is the site's to commit, where no other reading takes such a word with `introducer` after it.
fn refuse_unnameable<'a, T: 'a>(
    nameless: &'static [&'static str],
    introducer: impl Parser<'a, T>,
) -> impl Parser<'a, ()> {
    refuse_word(move |word| undeclarable(word, nameless), introducer)
}

// The word ahead refused at the word where `refusal` says what is wrong with it and `introducer` follows it, and the text left alone, unread, everywhere else.
fn refuse_word<'a, T: 'a>(
    refusal: impl FnOnce(&str) -> Option<Stated>,
    introducer: impl Parser<'a, T>,
) -> impl Parser<'a, ()> {
    look_ahead(
        placed(parse_word_raw)
            .and_then(|(span, word)| {
                refusal(word)
                    .map(|refusal| (span, refusal))
                    .ok_or("a word nothing is wrong with")
            })
            .and_drop(parse_whitespace)
            .and_drop(uncommit(introducer)),
    )
    .map(Some)
    .or(pure(None))
    .flat_map(|read| match read {
        Some((span, refusal)) => fail_at(&span, refusal).boxed(),
        None => pure(()).boxed(),
    })
}

/// The columns a fact is written within: a report's line is at most seventy, and its trunk takes three.
const FACT_WIDTH: usize = 67;

/// `items` after `lead`, as `one of a, b or c`: what a message naming the words a position takes spells them by, read from where they are stated. A list wider than a fact goes on over the next line past one of its commas.
pub fn listed(lead: &str, items: impl IntoIterator<Item = String>) -> String {
    let items = items.into_iter().collect::<Vec<_>>();
    let mut said = format!("{lead} ");
    let mut width = said.len();
    for part in series(&items, "or").split_inclusive(", ") {
        if width + part.trim_end().len() > FACT_WIDTH {
            said.truncate(said.trim_end().len());
            said.push('\n');
            width = 0;
        }
        said.push_str(part);
        width += part.len();
    }

    said
}

/// The token beside a word on its line, `rest` being what stands past the word: empty where the line ends there.
fn token_beside(rest: &str) -> &str {
    standing(rest.trim_start_matches([' ', '\t']))
}

/// Whether a path stands beside a word on its line, `rest` being what stands past the word: a `/` that a blank parts from the word and none from the name after it, where an operator has a blank on either side. No term goes on so.
fn path_beside(rest: &str) -> bool {
    let past = rest.trim_start_matches([' ', '\t']);

    past.len() < rest.len()
        && past
            .strip_prefix('/')
            .is_some_and(|name| name.starts_with(is_identifier_start))
}

pub fn reserved_keyword(word: &str) -> String {
    format!("`{word}` is a reserved keyword, so it cannot be a name")
}

/// What refuses a word that begins with a digit where a name stands.
pub fn digit_led(word: &str) -> String {
    format!("`{word}` begins with a digit, so it cannot be a name")
}

// Why `word` cannot be a name, where it cannot: a keyword is the grammar's own, and a word that begins with a digit is read as a number wherever a term stands.
fn unnameable(word: &str) -> Option<String> {
    match (is_reserved(word), begins_a_name(word)) {
        (true, _) => Some(reserved_keyword(word)),
        (false, false) => Some(digit_led(word)),
        (false, true) => None,
    }
}

// What refuses `word` as the name of a declaration or the label of a field, where it can be neither: why it cannot be a name ([`unnameable`]), and of `_`, which stands where a name would and is none, `nameless`, what the site says of it. A binder may be `_`, which then binds nothing.
fn undeclarable(word: &str, nameless: &'static [&'static str]) -> Option<Stated> {
    match word {
        "_" => Some(nameless.into()),
        _ => unnameable(word).map(Stated::from),
    }
}

// Why `word` cannot name a binder, where it cannot: what cannot be a name, and a sort, which every term reading the word reads as itself, so a binder of it binds what nothing reads.
fn unbindable(word: &str) -> Option<String> {
    let sort = Keyword::read(word).is_some_and(|keyword| keyword.standing() == Standing::Sort);
    unnameable(word).or_else(|| {
        sort.then(|| format!("a binder cannot be named `{word}`, which is always a sort"))
    })
}

// A path of two segments or more is read past the prefix that discriminates it, since `a/b` is only ever a path (`parse_name`), so its refusal is committed: uncommitted, a list it stands in took the refused item for the list's end and reported the bracket, `f(Bool/true)` as "expected `)`". A single word's is no refusal, since `true` and `match` are read by the forms they begin: it is declined where it stands.
//
// The refusal stands at the segment it is about, wherever in the path that is.
fn name_from_segments<'a>(is_abs: bool, segments: Vec<(Span, &'a str)>) -> impl Parser<'a, Name> {
    move |state: ParserState<'a>| {
        let written = segments
            .iter()
            .map(|(_, segment)| segment.to_string())
            .collect::<Vec<_>>();
        let keyword = segments.iter().find(|(_, segment)| is_reserved(segment));
        let numbered = segments.iter().find(|(_, segment)| !begins_a_name(segment));
        let word = segments.len() == 1;
        let name = match (keyword, numbered) {
            (Some((span, segment)), _) if word => {
                decline_at(span, reserved_keyword(segment)).boxed()
            }
            (Some((span, _)), _) => fail_at(
                span,
                format!(
                    "the path `{}` contains a reserved keyword",
                    written.join("/")
                ),
            )
            .boxed(),
            (None, Some((span, segment))) if word => decline_at(span, digit_led(segment)).boxed(),
            (None, Some((span, _))) => fail_at(
                span,
                format!(
                    "the path `{}` contains a segment that begins with a digit",
                    written.join("/")
                ),
            )
            .boxed(),
            (None, None) => pure(Name::new(is_abs, Qualifier::from(written))).boxed(),
        };

        match word {
            true => name.parse(state),
            false => commit(name).parse(state),
        }
    }
}

// The segments of a path past the `/` that makes it absolute, each where it is written.
fn parse_segments<'a>(state: ParserState<'a>) -> Parsed<'a, Vec<(Span, &'a str)>> {
    spanned(parse_word_raw)
        .and(many0(|| take_exact("/").and_keep(spanned(parse_word_raw))))
        .map(|(first, rest)| iter::once(first).chain(rest).collect())
        .parse(state)
}

fn parse_name<'a>(state: ParserState<'a>) -> Parsed<'a, Name> {
    // A path is whitespace-free: every separator touches both of its neighbors. That tightness is the whole disambiguation against division — the operator grammar requires whitespace on both sides of `/` (`parse_infix_op`), so `a/b` is only ever a path and `a / b` only ever a division, and the asymmetric spellings satisfy neither grammar. Trailing whitespace is consumed once, after the whole name, keeping the span tight.
    spanned(
        take_exact("/")
            .map(|()| true)
            .or(pure(false))
            .and(parse_segments)
            .flat_map(|(is_abs, segments)| name_from_segments(is_abs, segments)),
    )
    .map(|(span, name)| name.with_span(span))
    .and_drop(parse_whitespace)
    .parse(state)
}

fn parse_qualified_name<'a>(state: ParserState<'a>) -> Parsed<'a, Name> {
    parse_name
        .and_then(|name| match name.is_single() {
            true => Err("expected: a qualified path"),
            false => Ok(name),
        })
        .parse(state)
}

// The word is read *raw* and the whitespace after it consumed only once it matched, so a mismatch is reported against the word rather than wherever that whitespace ended — which for a line-final keyword is the next line, or past the end of the file. `end` is habitually written line-final, so reading the whitespace first would put a misspelled one's caret on the innocent declaration below it. `parse_top_item` reads its head raw for the same reason.
//
// Where no word begins at all — a `;` or a `/` standing where `end` belongs — the word run is empty and the report names the keyword and what was found, in `take_exact`'s style. Left to `parse_identifier_raw`, the report would expect an identifier, which names neither.
fn parse_keyword<'a>(keyword: Keyword) -> impl Parser<'a, ()> {
    move |state: ParserState<'a>| {
        take_keyword(keyword.spelling())
            .and_drop(parse_whitespace)
            .map(|_| ())
            .parse(state)
    }
}
