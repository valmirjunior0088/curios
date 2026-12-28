//! Character and string literals: their escapes, braced and refused, and the block string's lines.

use crate::{SYNTAX, *};

#[test]
fn char_literal_ascii() {
    assert_eq!(
        "'a'".parse::<Term>().unwrap(),
        Term::from(Subterm::ProofLiteral(ProofLiteral::Char('a'.into())))
    );
}

#[test]
fn char_literal_escape() {
    assert_eq!(
        "'\\n'".parse::<Term>().unwrap(),
        Term::from(Subterm::ProofLiteral(ProofLiteral::Char('\n'.into())))
    );
}

#[test]
fn char_literals_round_trip_unicode_and_supported_escapes() {
    for source in [
        "'a'", "'λ'", "'😀'", "'\\n'", "'\\t'", "'\\r'", "'\\''", "'\\\\'",
    ] {
        assert_eq!(
            source.parse::<Term>().unwrap().printed(&SYNTAX).to_string(),
            source
        );
    }
}

/// A run of characters between single quotes is refused from its opening quote as the string it most often is, in a term and in a pattern alike.
#[test]
fn a_run_between_single_quotes_is_refused_with_the_double_quoted_form() {
    for (source, column) in [
        ("def s : Str = 'hello';\ns", 15),
        ("match 97 | 'ab' => 0 | _ => 1 end", 12),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        assert!(
            report.contains("a character literal holds one character")
                && report.contains("a string is written between double quotes"),
            "{source:?} reported {report}"
        );
        assert_eq!(
            error.report().span().expect("located").line_column(),
            (1, column),
            "{source:?} reported {report}"
        );
    }
}

#[test]
fn a_character_literal_is_a_dispatch_pattern() {
    // The former exclusion, overturned: a character pattern is a `Nat` dispatch case spelled by its scalar value, and it round-trips as written.
    let source = "match 97 | 'a' => 0 | '\\n' => 1 | _ => 2 end";
    let term = source.parse::<Term>().unwrap();
    let Subterm::Match(match_) = term.as_subterm() else {
        panic!("expected a match");
    };
    assert!(
        matches!(
            match_.arms[0].first.pattern,
            MatchPattern::Char(CharLit { value: 'a', .. })
        ),
        "{:?}",
        match_.arms[0].first.pattern
    );
    assert!(
        matches!(
            match_.arms[1].first.pattern,
            MatchPattern::Char(CharLit { value: '\n', .. })
        ),
        "{:?}",
        match_.arms[1].first.pattern
    );
    assert_eq!(term.printed(&SYNTAX).to_string(), source);
}

#[test]
fn string_literal_is_str() {
    assert_eq!(
        "\"a\"".parse::<Term>().unwrap(),
        Term::from(Subterm::ProofLiteral(ProofLiteral::Str(StrLit::line("a"))))
    );
}

#[test]
fn unrecognized_string_escape_is_literal_backslash_and_char() {
    assert_eq!(
        "\"\\%\"".parse::<Term>().unwrap(),
        Term::from(Subterm::ProofLiteral(ProofLiteral::Str(StrLit::line(
            "\\%"
        ))))
    );
}

#[test]
fn a_braced_unicode_escape_names_a_scalar_in_a_string() {
    // `\u{…}` is the one way to spell a scalar without pasting it; a combining mark is the case that needs it.
    for (source, expected) in [
        ("\"\\u{65}\"", "e"),
        ("\"e\\u{301}\"", "e\u{301}"),
        ("\"\\u{1F600}\"", "😀"),
        ("\"\\u{0}\"", "\0"),
    ] {
        assert_eq!(
            source.parse::<Term>().unwrap(),
            Term::from(Subterm::ProofLiteral(ProofLiteral::Str(StrLit::line(
                expected
            )))),
            "{source}"
        );
    }
}

#[test]
fn a_braced_unicode_escape_names_a_scalar_in_a_character() {
    assert_eq!(
        "'\\u{301}'".parse::<Term>().unwrap(),
        Term::from(Subterm::ProofLiteral(ProofLiteral::Char('\u{301}'.into())))
    );
    // A literal read from text prints as it was written, its escape among it, and one the compiler built writes a visible scalar itself.
    assert_eq!(
        "'\\u{65}'"
            .parse::<Term>()
            .unwrap()
            .printed(&SYNTAX)
            .to_string(),
        "'\\u{65}'"
    );
    assert_eq!(
        "\"\\u{65}\""
            .parse::<Term>()
            .unwrap()
            .printed(&SYNTAX)
            .to_string(),
        "\"\\u{65}\""
    );
    assert_eq!(
        Term::from(Subterm::ProofLiteral(ProofLiteral::Char('e'.into())))
            .printed(&SYNTAX)
            .to_string(),
        "'e'"
    );
}

/// A control character's one spelling is its braced escape, in a character literal, a string and a match pattern alike: written verbatim it would be a byte no reader sees, which is what `curios format` made of `'\u{8}'` before.
#[test]
fn a_control_character_prints_as_its_braced_escape() {
    for source in [
        "'\\u{0}'",
        "'\\u{8}'",
        "'\\u{C}'",
        "'\\u{1B}'",
        "'\\u{7F}'",
        "'\\u{9F}'",
        "\"a\\u{8}b\\u{C}\"",
        "match 8 | '\\u{8}' => 0 | _ => 1 end",
    ] {
        assert_eq!(
            source.parse::<Term>().unwrap().printed(&SYNTAX).to_string(),
            source
        );
    }
    // An escape read from text keeps the case its digits were written in, and one the compiler built prints them in the numerals' case.
    assert_eq!(
        "'\\u{1b}'"
            .parse::<Term>()
            .unwrap()
            .printed(&SYNTAX)
            .to_string(),
        "'\\u{1b}'"
    );
    assert_eq!(
        Term::from(Subterm::ProofLiteral(ProofLiteral::Char('\u{1b}'.into())))
            .printed(&SYNTAX)
            .to_string(),
        "'\\u{1B}'"
    );
}

#[test]
fn a_backslash_u_without_a_brace_still_stands_for_itself() {
    // Only the brace reserves the form: the break is confined to source that spelled `\u{`.
    for (source, expected) in [
        ("\"\\u\"", "\\u"),
        ("\"\\ux\"", "\\ux"),
        ("\"\\u {41}\"", "\\u {41}"),
    ] {
        assert_eq!(
            source.parse::<Term>().unwrap(),
            Term::from(Subterm::ProofLiteral(ProofLiteral::Str(StrLit::line(
                expected
            )))),
            "{source}"
        );
    }
}

#[test]
fn a_malformed_braced_escape_is_refused() {
    // Once `\u{` is read the form is committed: an empty brace, a non-hex digit, a surrogate, a value past the last scalar, a seventh digit, or a missing brace is the diagnosis rather than a fallback, in a string and in a character alike.
    let (digits, scalar) = ("takes one to six hex digits", "names no character");
    for (source, told) in [
        ("\"\\u{}\"", digits),
        ("\"\\u{zz}\"", digits),
        ("\"\\u{D800}\"", scalar),
        ("\"\\u{110000}\"", scalar),
        ("\"\\u{0000041}\"", digits),
        ("\"\\u{41\"", "expected: `}`"),
        ("'\\u{}'", digits),
        ("'\\u{D800}'", scalar),
        ("'\\u{41'", "expected: `}`"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains(told), "{report}");
    }
    // The fault is named: a digit count, or a value that is no scalar — a reader told to write one to six digits when they wrote four would only count them again.
    let report = "'\\u{D800}'".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("`\\u{D800}` names no character\n│  U+D800 through U+DFFF are surrogates"),
        "reported {report}"
    );
    let report = "'\\u{0000041}'".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("takes one to six hex digits") && !report.contains("names no character"),
        "reported {report}"
    );
}

#[test]
fn an_unrecognized_character_escape_is_refused_by_name() {
    // The backslash discriminates the escape, so what follows it is the diagnosis. Uncommitted, the alternative below it reads the backslash as an ordinary character and the closing quote takes the blame for the reader's mistyped escape. A string literal is the opposite case, above: there an unrecognized escape stands for itself.
    let report = "'\\q'".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("a character escape is"),
        "reported {report}"
    );
}

#[test]
fn char_literal_multi_char_is_error() {
    let report = "'ab'".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("a character literal holds one character"),
        "{report}"
    );
}

#[test]
fn char_literal_empty_is_error() {
    // Empty, or the quote itself unescaped: either way the second quote closes a literal that holds nothing.
    for source in ["''", "'''"] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains("this one holds none\n│  a single quote is written `'\\''`\n│  an empty string is written `\"\"`"),
            "{report}"
        );
        assert!(
            report.contains(&format!("│  1 │ {source}\n│    │ ^^\n")),
            "{report}"
        );
    }
}

fn block(value: &str) -> Term {
    Term::from(Subterm::ProofLiteral(ProofLiteral::Str(StrLit::block(
        value,
    ))))
}

/// A block's value is the lines between its delimiters with the indentation they share with the closer removed: a block reads at the indentation of the code around it.
#[test]
fn a_block_string_is_the_lines_between_its_delimiters_dedented() {
    for (source, expected) in [
        (
            "\"\"\"\n    <ul>\n      <li>\n    </ul>\n    \"\"\"",
            "<ul>\n  <li>\n</ul>",
        ),
        // Content indented past the closer keeps the difference: the closer's column is the dial.
        ("\"\"\"\n        a\n        b\n    \"\"\"", "    a\n    b"),
        // A whitespace-only line becomes an empty line and takes no part in the prefix.
        ("\"\"\"\n    a\n  \n    b\n    \"\"\"", "a\n\nb"),
        // Trailing whitespace is stripped; `\u{20}` is translated after the stripping and stays.
        ("\"\"\"\n    a   \n    b\\u{20}\n    \"\"\"", "a\nb "),
        // A backslash before a newline joins the lines, keeping the space before it.
        ("\"\"\"\n    a \\\n    b\n    \"\"\"", "a b"),
        // An escape at a line's start ends its leading whitespace, so one escape keeps every line's indentation.
        (
            "\"\"\"\n    \\u{20}   a\n        b\n    \"\"\"",
            "    a\n    b",
        ),
        // A quote is itself; three are spelled with an escape.
        (
            "\"\"\"\n    say \"hi\" and \"\"\\\"\n    \"\"\"",
            "say \"hi\" and \"\"\"",
        ),
        // Nothing between the delimiters is the empty string.
        ("\"\"\"\n\"\"\"", ""),
    ] {
        assert_eq!(source.parse::<Term>().unwrap(), block(expected), "{source}");
    }
}

/// A line holding only the backslash that joins it to the next is written and not blank: its indentation counts toward what the lines share and is kept past it, as any other line's is, and the text it was written as reads back.
#[test]
fn a_line_of_a_block_holding_only_its_join_counts_as_written() {
    for (indented, expected) in [
        (0, "    a\n    b"),
        (2, "  a\n  b"),
        (4, "a\nb"),
        (6, "a\n  b"),
    ] {
        let source = format!(
            "\"\"\"\n    a\n{}\\\n    b\n    \"\"\"",
            " ".repeat(indented)
        );
        let read = source.parse::<Term>().unwrap();
        let printed = read.printed(&SYNTAX).to_string();

        assert_eq!(read, block(expected), "{source}");
        assert!(printed.contains("\\\n"), "{printed}");
        assert_eq!(printed.parse::<Term>().unwrap(), read, "{printed}");
    }
}

/// The delimiters own their newlines, so a closer sharing a line with content and an opener followed by content are each refused by name, and a one-line literal that spans lines is sent to the block form.
#[test]
fn a_string_that_spans_lines_is_a_block_or_is_refused() {
    for (source, expected) in [
        ("\"\"\"\n    a\"\"\"", "closes with a newline"),
        ("\"\"\"a\n\"\"\"", "opens with `\"\"\"` and a newline"),
        ("\"a\nb\"", "ends before its line does"),
        ("\"a\\\nb\"", "ends before its line does"),
        ("\"a\\\r\nb\"", "ends before its line does"),
        ("\"\"\"\ra\n\"\"\"", "opens with `\"\"\"` and a newline"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains(expected), "{source} reported {report}");
    }
}

/// A block prints as a block: its lines and its closer at the opener's column, which begins the line a term printed alone starts on, and what a reader would strip, mistake or close on escaped — so the printed text reads back as the value it prints.
#[test]
fn a_block_string_prints_as_a_block_that_reads_back() {
    for (value, printed) in [
        ("a\nb", "\"\"\"\na\nb\n\"\"\""),
        // Shared leading whitespace sits right of the closer, which is exactly what the reader keeps.
        ("  a\n  b", "\"\"\"\n  a\n  b\n\"\"\""),
        // A trailing space, a tab and a third consecutive quote are escaped; a lone quote is not.
        (
            "a \n\t\"b\"\n\"\"\"\"",
            "\"\"\"\na\\u{20}\n\\t\"b\"\n\"\"\\\"\"\n\"\"\"",
        ),
        // An empty line prints empty, and a whitespace-only one as escapes.
        ("a\n\n \nb", "\"\"\"\na\n\n\\u{20}\nb\n\"\"\""),
        // A control character prints as its braced escape, as in the one-line form.
        ("a\u{8}b", "\"\"\"\na\\u{8}b\n\"\"\""),
    ] {
        assert_eq!(
            block(value).printed(&SYNTAX).to_string(),
            printed,
            "{value:?}"
        );
        assert_eq!(printed.parse::<Term>().unwrap(), block(value), "{printed}");
    }
}

/// A backslash joins two lines past the blanks after it, a line's last blanks being stripped before its escapes are read. One that another escapes joins nothing, and one before a blank within a line stands for itself.
#[test]
fn a_backslash_joins_two_lines_past_the_blanks_after_it() {
    for (line, expected) in [
        ("a\\", "ab"),
        ("a\\ ", "ab"),
        ("a\\\t ", "ab"),
        ("a \\ ", "a b"),
        ("\\ ", "b"),
        ("a\\\\ ", "a\\\nb"),
        ("a\\ c", "a\\ c\nb"),
    ] {
        let source = format!("\"\"\"\n    {line}\n    b\n    \"\"\"");
        let read = source.parse::<Term>().unwrap();
        let printed = read.printed(&SYNTAX).to_string();

        assert_eq!(read, block(expected), "{source}");
        assert_eq!(printed.parse::<Term>().unwrap(), read, "{printed}");
    }
}

/// A character no reader sees prints as its escape, and a backslash that stood for itself before it as its own, so the string reads back as it was.
#[test]
fn a_backslash_before_an_unseen_character_prints_as_its_own_escape() {
    for (source, printed) in [
        ("\"\\\ta\"", "\"\\\\\\ta\""),
        ("\"\\\ra\"", "\"\\\\\\ra\""),
        ("\"\\\u{200B}a\"", "\"\\\\\\u{200B}a\""),
        // Two backslashes are one escaped already, and a tab with none before it takes its escape alone.
        ("\"\\\\\ta\"", "\"\\\\\\ta\""),
        ("\"a\ta\"", "\"a\\ta\""),
        ("\"\"\"\n\\\ta\n\"\"\"", "\"\"\"\n\\\\\\ta\n\"\"\""),
    ] {
        let read = source.parse::<Term>().unwrap();

        assert_eq!(read.printed(&SYNTAX).to_string(), printed, "{source:?}");
        assert_eq!(printed.parse::<Term>().unwrap(), read, "{printed}");
    }
}

/// A line of a block ends at a newline or at a carriage return and a newline, the opener's and a joined one's alike, so a block says one thing however its file ends lines.
#[test]
fn a_block_reads_alike_however_its_lines_are_ended() {
    for (source, expected) in [
        ("\"\"\"\n    a\n    b\n    \"\"\"", "a\nb"),
        ("\"\"\" \n    a  \n\n  \n    b\n    \"\"\"", "a\n\n\nb"),
        ("\"\"\"\n    a \\\n    b\\ \n    c\n    \"\"\"", "a bc"),
        ("\"\"\"\n    \\\n    a\n    \"\"\"", "a"),
        ("\"\"\"\n\"\"\"", ""),
    ] {
        let read = source.parse::<Term>().unwrap();
        let ended = source.replace('\n', "\r\n").parse::<Term>().unwrap();

        assert_eq!(read, block(expected), "{source}");
        assert_eq!(ended, read, "{source}");
        assert_eq!(
            ended.printed(&SYNTAX).to_string(),
            read.printed(&SYNTAX).to_string()
        );
    }
}

/// A carriage return that no newline follows is a character of its line, as in a one-line string, and prints as its escape. Of two before a newline, the last ends the line and the first is kept.
#[test]
fn a_carriage_return_that_ends_no_line_is_a_character_of_a_block() {
    for (source, expected, printed) in [
        ("\"\"\"\na\rb\n\"\"\"", "a\rb", "\"\"\"\na\\rb\n\"\"\""),
        (
            "\"\"\"\na\r\r\nb\n\"\"\"",
            "a\r\nb",
            "\"\"\"\na\\r\nb\n\"\"\"",
        ),
        (
            "\"\"\"\na\\\r\r\nb\n\"\"\"",
            "a\\\r\nb",
            "\"\"\"\na\\\\\\r\nb\n\"\"\"",
        ),
    ] {
        let read = source.parse::<Term>().unwrap();

        assert_eq!(read, block(expected), "{source:?}");
        assert_eq!(read.printed(&SYNTAX).to_string(), printed, "{source:?}");
        assert_eq!(printed.parse::<Term>().unwrap(), read, "{printed}");
    }
}
