//! A term's place is its own text, whatever was parsed before it: where a parse ends a place is read off the parse itself, never off what another parse left behind.

use {
    crate::*,
    curios_common::{Source, Span},
    curios_parse::{Parser, look_ahead, placed, run_parser},
};

/// The text `term`'s place covers.
fn place<D: Dialect>(term: &Term<D>) -> String {
    spelled(term.span().expect("a parsed term carries its place"))
}

/// The text `span` covers.
fn spelled(span: &Span) -> String {
    span.source.text()[span.start..span.end].to_string()
}

/// A module refused past its first comment leaves nothing behind that a term read after it is placed by.
#[test]
fn a_refused_module_leaves_no_comment_to_place_a_term_by() {
    let report = "  -- c\ndef".parse::<Module>().unwrap_err().format();
    assert!(
        report.contains("obtained: the end of the file\n│  expected: an identifier"),
        "{report}"
    );

    let term = "f(abc)".parse::<Term>().unwrap();
    assert_eq!(place(&term), "f(abc)");
}

/// Two texts of Curios/Core read one after the other are each placed by their own comments alone.
#[test]
fn two_core_texts_are_each_placed_by_their_own_text() {
    CoreFile::parse(&Source::inline("  -- c\n")).unwrap();

    let file = CoreFile::parse(&Source::inline("f(abc)")).unwrap();
    assert_eq!(place(&file.entry.unwrap().body), "f(abc)");
}

/// A witness's name read with a comment after it, as `--name` reads one, leaves nothing behind that the Curios/Core read after it is placed by.
#[test]
fn a_witness_name_leaves_no_comment_to_place_a_core_text_by() {
    assert!(witness_named("/m/witness~3 -- x").is_some());

    let file = CoreFile::parse(&Source::inline("/std/Nat/zzzzzzzz")).unwrap();
    assert_eq!(place(&file.entry.unwrap().body), "/std/Nat/zzzzzzzz");
}

/// A term is placed whole where another text's comment began inside one of its characters, rather than cut there.
#[test]
fn a_term_is_placed_whole_where_another_texts_comment_began_inside_a_character() {
    assert!(witness_named("/m/witness~3 -- x").is_some());

    let term = "\"aééééééé\"".parse::<Term>().unwrap();
    assert_eq!(place(&term), "\"aééééééé\"");
}

/// A term the memo answers is placed as one that is parsed: a memoized result keeps where its written text ended, so the comment read after it stays out of a place that ends with it.
#[test]
fn a_term_the_memo_answers_is_placed_as_one_that_is_parsed() {
    let source = Source::inline("f(abc)  -- c\n");

    let parsed = run_parser(&source, |state| placed(parse_term::<Program>).parse(state)).unwrap();
    let answered = run_parser(&source, |state| {
        look_ahead(parse_term::<Program>)
            .and_keep(placed(parse_term::<Program>))
            .parse(state)
    })
    .unwrap();
    assert_eq!(spelled(&parsed.value.0), "f(abc)");
    assert_eq!(spelled(&answered.value.0), "f(abc)");
}
