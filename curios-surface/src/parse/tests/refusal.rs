//! A form the grammar does not have, refused by what was read: two terms side by side, where the refusal stands and what follows a term without being one; a head or a form missing a part, named for the part; and a word another language reserves, named with the form written in its place.

use {crate::*, curios_common::Source};

fn refusal(source: &str) -> String {
    source.parse::<Entrypoint>().unwrap_err().format()
}

#[test]
fn two_terms_on_one_line_are_refused_as_standing_side_by_side() {
    for source in [
        // In a `let`'s body, in an argument and in an arm's body; a word another language reserves is the next test's.
        "let three : Nat = add 1 2;\nthree",
        "f(add 1 2)",
        "match b | true => add 1 2 | false => 0 end",
        // Glued, as another language indexes.
        "let first(xs : List(Nat)) -> Nat => xs[0];\nfirst([1])",
    ] {
        let report = refusal(source);
        assert!(
            report.contains("two terms stand side by side"),
            "{source:?} reported {report}"
        );
    }
}

#[test]
fn the_refusal_of_two_terms_stands_at_the_second() {
    let error = "let three : Nat = add 1 2;\nthree"
        .parse::<Entrypoint>()
        .unwrap_err();

    assert_eq!(
        error.report().span().expect("located").line_column(),
        (1, 23),
        "{}",
        error.format()
    );
}

/// What follows a term and begins none is left alone: the next member of a `let` group, which `and` opens on the same line; a call's list after a blank; and a term on a later line, a sequence the form around it words.
#[test]
fn what_rightly_follows_a_term_is_not_a_second_term() {
    for source in [
        "let f(n : Nat) -> Nat => n and g(n : Nat) -> Nat => f(n);\ng(1)",
        "let f = (n) => n and g : Nat = f(1); g",
        "let x = 1; let y = f (x); y",
        "match b | true => 1 | false => 0 end",
    ] {
        if let Err(error) = source.parse::<Entrypoint>() {
            panic!("{source:?} stopped parsing: {}", error.format());
        }
    }

    let later = refusal("let a : Nat = 1\nlet b : Nat = 2;\nb");
    assert!(later.contains("expected: `;`"), "{later}");
}

/// A head or a form missing a part its grammar requires is refused in a sentence that names the part: a structure's and a concept's sort, a definition's result, the `=` a definition is written with, a lambda's parentheses and the pattern its parameter is, a constructor's payload list, and the bars of a `match`.
#[test]
fn a_form_missing_its_part_is_refused_by_naming_the_part() {
    for (source, said) in [
        (
            "struct Point { x : Nat, y : Nat }\n0",
            "a structure states its sort before its fields",
        ),
        (
            "pub concept Shape(A : Type) { area(A) -> Nat }\n0",
            "a concept states its sort before its fields",
        ),
        (
            "let double(n : Nat) = n + n;\ndouble(1)",
            "a definition with parameters states its result",
        ),
        ("let x : Nat := 3;\nx", "`:=` is no token of Curios"),
        ("let x := 3; x", "`:=` is no token of Curios"),
        (
            "List/map(xs, x => x + 1)",
            "a lambda's parameters are written in parentheses",
        ),
        (
            "let f = x => x + 1; f(1)",
            "a lambda's parameters are written in parentheses",
        ),
        // Written in parentheses, a parameter that is no pattern is refused as what it is, where it stands.
        (
            "let f = ((1)) => 1; f(1)",
            "a parameter is a name or a pattern",
        ),
        (
            "let f = (a + b) => 1; f(1)",
            "a parameter is a name or a pattern",
        ),
        (
            "let f = (x, 1 + 2) => x; f(1, 2)",
            "a parameter is a name or a pattern",
        ),
        ("(g(x + 1) => 2)", "a parameter is a name or a pattern"),
        (
            "induct Color : Type | red | green end\n0",
            "a constructor is declared with its payload list",
        ),
        (
            "match n { 0 => 1, _ => 2 }",
            "a `match` writes its arms after bars",
        ),
    ] {
        let report = refusal(source);
        assert!(report.contains(said), "{source:?} reported {report}");
    }
}

/// The braced `match` is refused only where no structure literal could be meant: a scrutinee that is one is still a scrutinee, a positional entry that is a lambda included.
#[test]
fn a_match_on_a_structure_literal_is_still_a_match() {
    for source in [
        "match Point { x = 1, y = 2 } | Point { x, y } => x end",
        "match Wrap { (x) => x } | Wrap { f } => f(1) end",
    ] {
        if let Err(error) = source.parse::<Entrypoint>() {
            panic!("{source:?} stopped parsing: {}", error.format());
        }
    }
}

/// A word another language reserves, standing in the refusal of two terms, is named with what Curios writes in its place, whether it ends the first term or begins the second, and is the whole of the refusal: the lines on calls and operators say nothing its author meant, and the caret stands on the word. Each is a name like any other: a function declared under one and called compiles as it did.
#[test]
fn a_word_another_language_reserves_is_named_with_the_form_written_instead() {
    let leading = [
        "if", "return", "fn", "def", "fun", "function", "var", "const", "type", "enum", "data",
        "class", "import", "for", "while",
    ];
    let trailing = ["then", "else"];
    let written = leading
        .iter()
        .map(|word| (word, format!("let f(n : Nat) -> Nat => {word} n;\nf(1)")))
        .chain(
            trailing
                .iter()
                .map(|word| (word, format!("let f(n : Nat) -> Nat => n {word} 1;\nf(1)"))),
        );
    for (word, source) in written {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        let column = source
            .find(&format!("{word} "))
            .expect("the word is written")
            + 1;
        assert!(
            report.contains(&format!("`{word}` is no keyword of Curios"))
                && !report.contains("two terms stand side by side"),
            "{source:?} reported {report}"
        );
        assert_eq!(
            error.report().span().expect("located").line_column(),
            (1, column),
            "{source:?} reported {report}"
        );

        let declared = format!("let {word}(n : Nat) -> Nat => n;\n{word}(1)");
        if let Err(error) = declared.parse::<Entrypoint>() {
            panic!("{declared:?} stopped parsing: {}", error.format());
        }
    }

    // A refusal that names no such word says nothing of one.
    let plain = refusal("let three : Nat = add 1 2;\nthree");
    assert!(!plain.contains("is no keyword of Curios"), "{plain}");
}

/// A literal missed names the token standing in its place whole: a word to its end, and punctuation up to the next blank or word, where the literal's own length would cut a word to a letter that names nothing.
#[test]
fn a_missed_literal_names_the_token_in_its_place() {
    for (source, expected) in [
        (
            "let x : Nat = (1 end;\nx",
            "obtained: `end`\n│  expected: `)`",
        ),
        (
            "let x : Nat = (1 ]] y;\nx",
            "obtained: `]]`\n│  expected: `)`",
        ),
        (
            "let x : List(Nat) = [1, 2 end;\nx",
            "obtained: `end`\n│  expected: `]`",
        ),
        (
            "let x : Nat = (1",
            "obtained: the end of the file\n│  expected: `)`",
        ),
    ] {
        let report = refusal(source);
        assert!(report.contains(expected), "{source:?} reported {report}");
    }
}

/// A `;` an item owes is refused where it is missing, just past the item's last character, naming what it ends, and not at the word that stands next: a blank line and a comment between the two leave the caret where the `;` is written. A local `let` owes its `;` alike. A `;` written on a later line, after a comment, is still read.
#[test]
fn a_missing_semicolon_is_refused_where_it_is_written() {
    for (source, at, item) in [
        (
            "pub let a: Nat = 1\n\n-- next\npub let b: Nat = 2;\nb",
            (1, 19),
            "a `let`",
        ),
        ("use /std/{Nat}\n\n-- next\n()", (1, 15), "a `use`"),
        (
            "test t => Test/assert(true)\n\n-- next\nlet b: Nat = 2;\nb",
            (1, 28),
            "a `test`",
        ),
        (
            "foreign clock() -> Nat\n\n-- next\n()",
            (1, 23),
            "a `foreign` declaration",
        ),
        (
            "let f(n: Nat) -> Nat =>\n    let m = n + 1\n\n    -- next\n    m;\nf(1)",
            (2, 18),
            "a `let`",
        ),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();

        assert_eq!(
            error.report().span().expect("located").line_column(),
            at,
            "{source:?}: {report}"
        );
        assert!(
            report.contains(&format!("{item} ends with `;`")),
            "{source:?}: {report}"
        );
    }

    for source in [
        "pub let a: Nat = 1\n-- the end\n;\na",
        "use /std/{Nat} -- one name\n;\n()",
    ] {
        source.parse::<Entrypoint>().unwrap();
    }
}

/// A text whose declarations close it is refused at its end for the term a program closes with, rather than as a term the end of the input stood in place of, and says where declarations alone belong; a broken declaration standing last is still refused as itself.
#[test]
fn a_text_of_declarations_alone_is_refused_for_the_term_a_program_closes_with() {
    for (source, place) in [("pub let w : /std/Str = \"a\";\n", (2, 1)), ("", (1, 1))] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        assert!(
            report.contains("a program closes with one term, the description it performs, and this text ends before one")
                && report.contains("declarations alone are a module"),
            "{source:?} reported {report}"
        );
        assert!(
            !report.contains("expected: a term"),
            "{source:?} reported {report}"
        );
        assert_eq!(
            error.report().span().expect("located").line_column(),
            place,
            "{source:?} reported {report}"
        );
    }

    // Read as a compilation reads a program, recovering past the broken declaration.
    let broken = Entrypoint::parse(&Source::inline("pub let w : /std/Str = ;\n"))
        .unwrap_err()
        .first()
        .format();
    assert!(!broken.contains("this text ends before one"), "{broken}");
}
