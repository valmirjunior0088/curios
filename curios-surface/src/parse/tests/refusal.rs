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

/// What follows a term and begins none is left alone: a call's list after a blank; and a term on a later line, a sequence the form around it words.
#[test]
fn what_rightly_follows_a_term_is_not_a_second_term() {
    for source in [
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
        // Its parameters are a definition's until an arrow says otherwise, so one a lambda refuses is not refused before it.
        (
            "let sorted(@K : Type, use Ord(K), keys : List(K))",
            "a definition with parameters states its result",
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

/// A literal missed quotes and underlines the token standing in its place, whole and alone: a word to its end, an operator with every symbol of it, and a bracket without what stands beside it. The literal's own length would cut a word to a letter that names nothing. At the end of the input nothing stands, and nothing is underlined.
#[test]
fn a_missed_literal_names_the_token_in_its_place() {
    for (source, at, expected) in [
        (
            "let x : Nat = (1 end;\nx",
            "end",
            "obtained: `end`\n│  expected: `)`",
        ),
        (
            "let x : Nat = (1 ]] y;\nx",
            "]",
            "obtained: `]`\n│  expected: `)`",
        ),
        (
            "let x : Nat = (1 => 2);\nx",
            "=>",
            "obtained: `=>`\n│  expected: `)`",
        ),
        (
            "let x : List(Nat) = [1, 2);\nx",
            ")",
            "obtained: `)`\n│  expected: `]`",
        ),
        (
            "let x : List(Nat) = [1, 2 end;\nx",
            "end",
            "obtained: `end`\n│  expected: `]`",
        ),
        (
            "let x : Nat = (1",
            "",
            "obtained: the end of the file\n│  expected: `)`",
        ),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        assert_eq!(underlined(&error), at, "{source:?} reported {report}");
        assert!(report.contains(expected), "{source:?} reported {report}");
    }
}

/// A `=` past a whole term is refused where it stands and told what it can have been meant for, in a definition's body, a local `let`'s value, a match's head and an arm's body, and never as the token the form around it would want there.
#[test]
fn an_equals_past_a_term_is_refused_where_it_stands() {
    for (source, at) in [
        (
            "let same(a: Nat, b: Nat) -> Bool => a = b;\nsame(1, 2)",
            (1, 39),
        ),
        (
            "let f() -> Nat =>\n    let same = 1 = 2;\n    0;\nf()",
            (2, 18),
        ),
        ("match n = 0 | true => 1 | false => 2 end", (1, 9)),
        ("match n | 0 => a = b | _ => c end", (1, 18)),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();

        assert_eq!(
            error.report().span().expect("located").line_column(),
            at,
            "{source:?}: {report}"
        );
        assert!(
            report.contains("a comparison is written `==`"),
            "{source:?}: {report}"
        );
    }
}

/// A lambda leaves a `=` past its body to whoever reads the lambda: the bind's own where it is an annotation, and an argument's where it is one, which is told how arguments are written, as one given under its parameter's name is.
#[test]
fn a_lambda_leaves_an_equals_past_it_to_its_reader() {
    let annotated = "let f: (n: Nat) => Nat = (n) => n;\nf(1)";
    assert!(annotated.parse::<Entrypoint>().is_ok());

    for (source, at) in [
        ("area(width = 3, height = 4)", (1, 12)),
        ("each(xs, (x) => x = 3)", (1, 19)),
        ("pick(@n = 3)", (1, 9)),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();

        assert_eq!(
            error.report().span().expect("located").line_column(),
            at,
            "{source:?}: {report}"
        );
        assert!(
            report
                .contains("arguments are written in their parameters' order, without their names"),
            "{source:?}: {report}"
        );
    }
}

/// A `match` with no `end` is refused where the `end` was wanted, and the report shows the `match` left open and how each is closed: of two with one `end` written, the outer, since the `end` is read as the inner's.
#[test]
fn a_match_left_open_shows_where_it_was_opened() {
    let source = "let f(a: Nat, b: Nat) -> Nat =>\n    match a\n    | 0 => match b | 0 => 1 | _ => 2\n    | _ => 3\n    end;\nf(0, 0)";
    let error = source.parse::<Entrypoint>().unwrap_err();
    let report = error.format();

    assert_eq!(
        error.report().span().expect("located").line_column(),
        (5, 8),
        "{report}"
    );
    assert!(
        report.contains(
            "expected: the keyword `end`\n│  each `match` has an `end` of its own, and an `end` closes the last one open"
        ),
        "{report}"
    );
    assert!(
        report.contains("│  2 │     match a\n│    │     ^^^^^\n│\n├─ opened here"),
        "{report}"
    );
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

    "pub let a: Nat = 1\n-- the end\n;\na"
        .parse::<Entrypoint>()
        .unwrap();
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

/// The text `error` underlines.
fn underlined(error: &curios_parse::ParserError) -> String {
    let report = error.report();
    let span = report.span().expect("a refusal is located");

    span.source.text()[span.start..span.end].to_string()
}

/// A refusal of a word the grammar has read past stands at that word alone, whatever was read after it: a case by its own label wherever in the family it stands, a path's segment wherever in the path, a qualified pattern whole, and a keyword for a field without the blank after it.
#[test]
fn a_refusal_stands_at_the_word_it_is_about() {
    for (source, at, words) in [
        (
            "induct V: (n: Nat) -> Type\n| a(): (0)\n| b()\n| c(): (1)\nend\n0",
            "b",
            "case `b` of indexed inductive `V` must state its index target",
        ),
        (
            "induct V: Type\n| a()\n| b(): (0)\n| c()\nend\n0",
            "b",
            "case `b` states an index target, but inductive `V` declares no indices",
        ),
        (
            "induct V: (n: Nat) -> Type\n| a(): (0, 1)\nend\n0",
            "a",
            "states 2 index expression(s), but the head declares 1",
        ),
        (
            "use /a/match/b/{c}\n0",
            "match",
            "the path `a/match/b` contains a reserved keyword",
        ),
        (
            "f(a/2d/b)",
            "2d",
            "the path `a/2d/b` contains a segment that begins with a digit",
        ),
        (
            "match o | Option/some(n) => n | none() => 0 end",
            "Option/some",
            "names its constructor bare: write `some`",
        ),
        (
            "struct P: Type { end : Nat }\n0",
            "end",
            "`end` is a reserved keyword, so it cannot be a name",
        ),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        assert_eq!(underlined(&error), at, "{source}\n{}", error.format());
        assert!(error.format().contains(words), "{}", error.format());
    }

    let source = "let f: #NatType = 1;\n";
    let error = source.parse::<CoreFile>().unwrap_err();
    assert_eq!(underlined(&error), "f", "{source}\n{}", error.format());
    assert!(
        error
            .format()
            .contains("a declaration of Curios/Core is named by its absolute path"),
        "{}",
        error.format()
    );
}

/// A family refused at a case's target has declared its name, so the item is kept under it, and what names the family is not refused for that.
#[test]
fn a_family_refused_at_a_case_is_kept_under_its_name() {
    let module = Module::parse(&Source::inline(
        "induct V: (n: Nat) -> Type\n| a()\nend\nlet x: V(0) = V/a();\n",
    ))
    .expect("a module recovers past an item");

    let [TopItem::Broken(broken), TopItem::Let(_)] = module.items.as_slice() else {
        panic!("a refused family and a definition, got {:?}", module.items);
    };
    assert_eq!(
        broken.declares.as_ref().map(Label::to_string).as_deref(),
        Some("V")
    );
}
