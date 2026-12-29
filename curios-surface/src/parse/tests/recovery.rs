//! Resynchronization past a broken item: what is skipped, where parsing resumes, what a broken item says it declared, and which reading refuses instead.

use {
    crate::*,
    curios_common::{Report, Source, SourceName},
};

fn items(text: &str) -> Vec<TopItem> {
    Module::parse(&Source::inline(text)).unwrap().items
}

fn broken(item: &TopItem) -> &TopBroken {
    match item {
        TopItem::Broken(broken) => broken,
        other => panic!("not a broken item: {other:?}"),
    }
}

#[test]
fn a_broken_item_is_skipped_to_the_next_item() {
    let items = items("pub def a : Nat = ;\npub def b : Nat = 1;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    let first = broken(first);
    assert_eq!(first.text(), "pub def a : Nat = ;\n");
    assert!(
        first.error.report().message().contains("expected: a term"),
        "{}",
        first.error.report().message()
    );
    assert!(matches!(second, TopItem::Def(_)));
}

/// A line that begins with no head word is skipped without a word: it is part of the broken text, and the next that does is where the loop resumes.
#[test]
fn a_line_that_begins_no_item_is_skipped_silently() {
    let items = items("pub def a : Nat = ;\nnot an item\n  neither this\ndef b : Nat = 1;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    assert_eq!(
        broken(first).text(),
        "pub def a : Nat = ;\nnot an item\n  neither this\n"
    );
    assert!(matches!(second, TopItem::Def(_)));
}

/// What each of `items` declares, a broken one marked and an inline module followed by its own.
fn declared_by(items: &[TopItem]) -> Vec<String> {
    items
        .iter()
        .map(|item| match item {
            TopItem::Def(definition) => definition.label.as_str().to_string(),
            TopItem::Struct(structure) => structure.label.as_str().to_string(),
            TopItem::Witness(_) => "a witness".to_string(),
            TopItem::Broken(broken) => match &broken.declares {
                Some(label) => format!("broken {}", label.as_str()),
                None => "broken".to_string(),
            },
            TopItem::Mod(TopMod {
                label,
                module: Some(module),
                ..
            }) => format!(
                "{} {{ {} }}",
                label.as_str(),
                declared_by(&module.items).join(", ")
            ),
            other => panic!("no item these tests write: {other:?}"),
        })
        .collect()
}

fn declared(text: &str) -> Vec<String> {
    declared_by(&items(text))
}

/// Where the parser gave up says nothing of where the item ended, which may be lines short of it or within a string: every item after the broken one is read, and no line of it is taken for another.
#[test]
fn a_broken_item_costs_itself_alone() {
    for (broken, text) in [
        (
            "a body left out",
            "def x : Nat =\ndef y : Nat = 2;\ndef z : Nat = y;\n",
        ),
        (
            "a body left out before a `pub`",
            "def x : Nat =\npub def y : Nat = 2;\ndef z : Nat = y;\n",
        ),
        (
            "a bracket left open",
            "pub def x : Nat = (1;\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a bracket opened past the failure",
            "pub def x : Nat = , (;\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a line of a block string",
            "pub def x : Str = cat(, \"\"\"\npub def inner : Nat = 1;\n\"\"\");\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a block string nothing closes",
            "pub def x : Str = \"\"\"\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a string whose line a backslash ends",
            "pub def x : Str = \"a\\\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a malformed escape",
            "pub def x : Str = \"\\u{zz}\";\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a documented item",
            "--- A number.\npub def x : Nat = ;\ndef y : Nat = 2;\n--- Another.\ndef z : Nat = 3;\n",
        ),
        (
            "documented constructors",
            "induct x : pub Type\n--- One.\n| a(n : )\n--- Two.\n| b()\nend\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "a local binding at the margin",
            "pub def x : Nat =\nlet a = 1;\na + ;\ndef y : Nat = 2;\ndef z : Nat = 3;\n",
        ),
        (
            "an indented file",
            "  pub def x : Nat = ;\n  def y : Nat = 2;\n  def z : Nat = 3;\n",
        ),
    ] {
        assert_eq!(declared(text), ["broken x", "y", "z"], "{broken}");

        let within = format!("mod inner {{\n{text}}}\ndef after : Nat = 4;\n");
        assert_eq!(
            declared(&within),
            ["inner { broken x, y, z }", "after"],
            "{broken}, in an inline module"
        );
        let deeper = format!("mod outer {{\n{within}}}\ndef last : Nat = 5;\n");
        assert_eq!(
            declared(&deeper),
            ["outer { inner { broken x, y, z }, after }", "last"],
            "{broken}, in a module of a module"
        );
    }
}

/// An item written on a broken one's line, past the `;` that ends it, is read where its head is a word no term begins with: the broken item costs itself alone there too. A word a body may go on with, as `test` is, is lost with the item, and so is what a bracket of the line, a string or a comment holds, and a `pub and`, which goes on with a group.
#[test]
fn an_item_on_a_broken_ones_line_is_read_where_its_head_begins_no_term() {
    for (text, read) in [
        (
            "pub def x : Nat = ; pub def y : Nat = 2;\ndef z : Nat = y;\n",
            vec!["broken x", "y", "z"],
        ),
        (
            "def x : Nat = ; struct S : Type { n : Nat }\ndef z : Nat = 3;\n",
            vec!["broken x", "S", "z"],
        ),
        (
            "mod m { pub def x : Nat = ; pub def y : Nat = 2; }\ndef z : Nat = 3;\n",
            vec!["m { broken x, y }", "z"],
        ),
        (
            "def x : Nat = ; def y : Nat = 2;\ndef z : Nat = 3;\n",
            vec!["broken x", "y", "z"],
        ),
        (
            "def x : Nat = ; test y => 1;\ndef z : Nat = 3;\n",
            vec!["broken x", "z"],
        ),
        (
            "def x : Nat = f(; pub def y : Nat = 2;\ndef z : Nat = 3;\n",
            vec!["broken x", "z"],
        ),
        (
            "def x : Nat = , \"; pub def q : Nat = 1;\";\ndef z : Nat = 3;\n",
            vec!["broken x", "z"],
        ),
        (
            "def x : Nat = , -- ; pub def q : Nat = 1;\ndef z : Nat = 3;\n",
            vec!["broken x", "z"],
        ),
        (
            "pub def x : Nat = ; pub and w : Nat = 1;\ndef z : Nat = 3;\n",
            vec!["broken x", "broken", "z"],
        ),
        (
            "pub mod m { pub def x : Nat = ; pub def y : Nat = 2; }\ndef z : Nat = 3;\n",
            vec!["m { broken x, y }", "z"],
        ),
    ] {
        assert_eq!(declared(text), read, "{text:?}");
    }
}

/// Nothing but items stands in a module, so text that begins none is broken where it stands, after a broken item as after a sound one, and what follows it is read.
#[test]
fn text_of_a_module_that_is_no_item_is_a_broken_item() {
    for (text, read) in [
        (
            "def x : Nat = 1;\n%%%\ndef y : Nat = 2;\n",
            ["x", "broken", "y"],
        ),
        (
            "def x : Nat = 1;\ndef y : Nat = 2;\n%%%\n",
            ["x", "y", "broken"],
        ),
        (
            "def x : Nat = ;\nlet y = 1;\ndef z : Nat = 2;\n",
            ["broken x", "broken y", "z"],
        ),
    ] {
        assert_eq!(declared(text), read, "{text:?}");
    }
}

#[test]
fn an_uncommitted_failure_still_ends_the_loop() {
    let entrypoint = "let x = 1;\nx".parse::<Entrypoint>().unwrap();

    assert!(entrypoint.module.items.is_empty());
}

#[test]
fn a_broken_item_names_what_its_head_declared() {
    let by_def = items("pub def broken : Nat = ;\n");
    assert_eq!(
        broken(&by_def[0])
            .declares
            .as_ref()
            .map(|label| label.as_str()),
        Some("broken")
    );

    let by_induct = items("induct Bad : pub Type\n| bad(x : )\nend\n");
    assert_eq!(
        broken(&by_induct[0])
            .declares
            .as_ref()
            .map(|label| label.as_str()),
        Some("Bad")
    );

    let by_nothing = items("pub def = 1;\n");
    assert!(broken(&by_nothing[0]).declares.is_none());
}

/// A word past the name a definition was read by leaves in doubt which of the two it declares, so it says neither; a bracket there opens parameters, and the name before one is the item's.
#[test]
fn a_definition_with_two_words_for_a_name_says_neither() {
    for (source, declares) in [
        ("pub def mut b: Nat = 1;\n", None),
        ("pub def b Nat = 1;\n", None),
        ("pub def my-b: Nat = 1;\n", None),
        ("pub def b[A](a: A) -> A => a;\n", Some("b")),
        ("pub def b<A>(a: A) -> A => a;\n", Some("b")),
        ("pub def b{A: Type}(a: A) -> A => a;\n", Some("b")),
    ] {
        let read = items(source);

        assert_eq!(
            broken(&read[0])
                .declares
                .as_ref()
                .map(|label| label.as_str()),
            declares,
            "{source}"
        );
    }
}

/// A witness declares no name, so one that breaks within a `let` of its body says none, in the first witness and in a later one, and the item after it is read as its own.
#[test]
fn a_broken_witness_names_nothing_its_body_declared() {
    for (broken, read) in [
        (
            r#"satisfy Show(One) { show(x) => let f() -> Str => "a"; let g() -> Str => ; f() }
"#,
            vec!["broken", "g"],
        ),
        (
            r#"satisfy Show(One) { show(x) => "a" }
satisfy Show(Two) { show(x) => let f() -> Str => "a"; let g() -> Str => ; f() }
"#,
            vec!["a witness", "broken", "g"],
        ),
    ] {
        assert_eq!(
            declared(&format!("{broken}def g(n: Nat) -> Nat => n;\n")),
            read,
            "{broken}"
        );
    }
}

/// The `}` that ends a module is told from one of a string and one of an item, and is found though the broken item had read past it, or had left a `{` open before it.
#[test]
fn a_broken_item_ends_no_later_than_its_module() {
    for (broken, text) in [
        (
            "a brace within a block string",
            "mod m {\n    def x : Str = cat(, \"\"\"\n    }\n    \"\"\");\n    def y : Nat = 1;\n}\ndef z : Nat = 2;\n",
        ),
        (
            "a brace of the item's own",
            "mod m {\n    def x : { a : Nat } = ;\n    def y : Nat = 1;\n}\ndef z : Nat = 2;\n",
        ),
        (
            "a brace of the item's own, written at the margin",
            "mod m {\n    def x : { a : Nat\n} = ;\n    def y : Nat = 1;\n}\ndef z : Nat = 2;\n",
        ),
    ] {
        assert_eq!(declared(text), ["m { broken x, y }", "z"], "{broken}");
    }

    for (broken, text) in [
        (
            "a body left out",
            "mod m {\n    def y : Nat = 1;\n    def x : Nat =\n}\ndef z : Nat = 2;\n",
        ),
        (
            "a brace left open before the failure",
            "mod m {\n    def y : Nat = 1;\n    def x : { a : Nat\n}\ndef z : Nat = 2;\n",
        ),
        (
            "a brace left open and read past",
            "mod m {\n    def y : Nat = 1;\n    def x : { a : Nat, ;\n}\ndef z : Nat = 2;\n",
        ),
    ] {
        assert_eq!(declared(text), ["m { y, broken x }", "z"], "{broken}");
    }
}

/// Two modules closed on one line, past a brace the inner one's last item left open: each `}` is followed by what may follow a module's end, the other `}` and then the line's end, so each ends its module and the item after them is read.
#[test]
fn two_modules_closed_on_one_line_end_past_a_brace_left_open() {
    assert_eq!(
        declared("mod a {\n    mod b {\n        def x : { n : Nat\n}}\ndef z : Nat = 2;\n"),
        ["a { b { broken x } }", "z"]
    );
}

/// Where the `}`s ahead are too few, the margin says which module was left open, and its missing `}` is told there: what follows is its neighbour, whatever broke within it.
#[test]
fn a_module_left_open_ends_where_its_neighbour_begins() {
    for (text, read) in [
        (
            "mod m {\n    def x : Nat = 1;\n\ndef y : Nat = 2;\nmod n {\n    def z : Nat = 3;\n}\n",
            ["m { x, broken }", "y", "n { z }"].as_slice(),
        ),
        (
            "mod m {\n    def x : Nat = ;\n\ndef y : Nat = 2;\n",
            &["m { broken x, broken }", "y"],
        ),
        (
            "mod m {\n    mod n {\n        def x : Nat = 1;\n\n    def y : Nat = 2;\n}\ndef z : Nat = 3;\n",
            &["m { n { x, broken }, y }", "z"],
        ),
        (
            "mod m {\n    mod n {\n        def x : Nat = 1;\n}\ndef z : Nat = 3;\n",
            &["m { n { x }, broken }", "z"],
        ),
    ] {
        assert_eq!(declared(text), read, "{text}");
    }

    let program = Entrypoint::parse(&Source::inline("mod m {\n    def x : Nat = 1;\n\nx\n"))
        .expect("the final term is the program's");
    assert_eq!(declared_by(&program.module.items), ["m { x, broken }"]);
}

/// A comment that cannot be read, beside a brace of a module, is told and costs no item: failing the module for it would have each module around it read its items again.
#[test]
fn a_malformed_comment_beside_a_brace_costs_its_module_no_item() {
    for (text, read) in [
        (
            "mod m {\n    def x : Nat = 1;\n}\n--a\n-- b\n--c\ndef y : Nat = 2;\n",
            ["m { x, broken, broken }", "y"],
        ),
        (
            "mod m {\n    --a\n    def x : Nat = 1;\n}\ndef y : Nat = 2;\n",
            ["m { broken, x }", "y"],
        ),
        (
            "mod m {\nmod n {\ndef x : Nat = 1;\n}\n--a\n}\n--b\ndef y : Nat = 2;\n",
            ["m { n { x, broken }, broken }", "y"],
        ),
    ] {
        assert_eq!(declared(text), read, "{text}");
    }
}

/// No margin ends a module that is closed: an item nearer it than its module's others, or than the module itself, is still that module's.
#[test]
fn a_closed_module_holds_its_items_at_any_column() {
    for text in [
        "    mod m {\n        def x : Nat = 1;\n    def y : Nat = 2;\n}\ndef z : Nat = 3;\n",
        "  mod m {\n    def x : Nat = 1;\ndef y : Nat = 2;\n    }\ndef z : Nat = 3;\n",
    ] {
        assert_eq!(declared(text), ["m { x, y }", "z"], "{text}");
    }
}

#[test]
fn modules_left_open_one_in_another_are_each_told_of_their_brace() {
    const DEPTH: usize = 20_000;
    let module = Module::parse(&Source::inline("mod m {\n".repeat(DEPTH))).unwrap();

    let mut opened = 0;
    let mut items = module.items.as_slice();
    while let [
        TopItem::Mod(TopMod {
            module: Some(inner),
            ..
        }),
        rest @ ..,
    ] = items
    {
        // The text's own end closes the file, and is where each module misses its brace.
        match opened {
            0 => assert!(rest.is_empty(), "{rest:?}"),
            _ => assert!(matches!(rest, [TopItem::Broken(_)]), "{rest:?}"),
        }
        opened += 1;
        items = &inner.items;
    }
    assert!(matches!(items, [TopItem::Broken(_)]), "{items:?}");
    assert_eq!(opened, DEPTH);
}

/// A formatter, and a package reading what its header declares, act on no module with a hole in it, however deep the hole is.
#[test]
fn a_whole_reading_refuses_a_broken_item_at_any_depth() {
    let text = "mod m {\n    mod n {\n        def x : Nat = ;\n    }\n}\n";

    let read = text.parse::<Module>().unwrap_err();
    let formatted = parse_for_format(&Source::inline(text))
        .err()
        .expect("the formatter refuses it");

    for error in [read, formatted] {
        assert_eq!(error.report().span().expect("located").line_column().0, 3);
    }
}

/// A module that closes holds what broke in it, so the text that ends with it is whole; one that does not may have taken a program's final term.
#[test]
fn a_text_ending_in_a_module_is_a_module_where_that_module_is_closed() {
    for (text, form) in [
        ("mod m {\n    def x : Nat = ;\n}\n", Form::Module),
        ("mod m {\n    def x : Nat = ;\n", Form::Program),
        ("mod m {\n    def x : Nat = 1;\n", Form::Program),
    ] {
        assert_eq!(
            Form::of(&Source::inline(text), WrittenIn::Program),
            form,
            "{text}"
        );
    }
}

#[test]
fn the_whole_or_nothing_reading_refuses_at_the_first_broken_item() {
    let error = "pub def a : Nat = ;\npub def b : Nat = 1;"
        .parse::<Module>()
        .unwrap_err();

    assert!(
        error.format().contains("expected: a term"),
        "{}",
        error.format()
    );
    assert_eq!(
        error.report().span().expect("located").line_column().0,
        1,
        "the first item's own location"
    );
}

/// A loose text whose declarations end it, the last of them read whole, is a module whatever broke between them, and its reading holds each broken item.
#[test]
fn a_loose_module_holds_each_broken_item() {
    let source = Source::named(
        SourceName::stdin(),
        "def a : Nat = (1 +;\npub def b : Nat = 2;\ndef c : Nat = );\npub def d : Nat = 4;\n",
    );

    assert_eq!(Form::of(&source, WrittenIn::Program), Form::Module);
    let module = Module::parse(&source).expect("read past its broken items");
    assert_eq!(
        module
            .items
            .iter()
            .map(|item| matches!(item, TopItem::Broken(_)))
            .collect::<Vec<_>>(),
        [true, false, true, false]
    );
}

/// A broken last item swallows a program's tail, since a tail begins with no word an item does; the report is the item's, not a term missing at the end of the input.
#[test]
fn a_broken_last_item_reports_itself_rather_than_the_missing_tail() {
    let unread = Entrypoint::parse(&Source::named(
        SourceName::stdin(),
        "pub def a : Nat = ;\n/std/print(\"\")\n",
    ))
    .expect_err("the tail was swallowed");
    let error = unread.first();

    assert!(
        error.format().contains("expected: a term"),
        "{}",
        error.format()
    );
    assert_eq!(
        error.report().span().expect("located").line_column().0,
        1,
        "the item's own location"
    );
    assert_eq!(
        unread.reports().len(),
        1,
        "the one item, and nothing of a term"
    );
}

/// A program whose final term a broken item took is refused with every broken item it read, in the order they stand: the one that took the term, and each before it, whose own fault is no less the author's to mend.
#[test]
fn a_program_that_lost_its_final_term_reports_each_broken_item() {
    let unread = Entrypoint::parse(&Source::named(
        SourceName::stdin(),
        "def a : Nat = (1 +;\ndef b : Nat = 2;\ndef c : Nat = );\n/std/print(\"\")\n",
    ))
    .expect_err("the final term was taken");

    assert_eq!(
        unread
            .reports()
            .iter()
            .map(|report| report.span().expect("located").line_column().0)
            .collect::<Vec<_>>(),
        [1, 3]
    );
}

/// A final term that does not read is a failure of its own, told after the broken items before it and hiding none of them.
#[test]
fn a_final_term_that_does_not_read_is_told_after_each_broken_item() {
    let unread = Entrypoint::parse(&Source::named(
        SourceName::stdin(),
        "pub def x : Nat = ;\npub def y : Nat = 2;\n\"\"\"x\n",
    ))
    .expect_err("neither `x` nor the term reads");

    assert_eq!(
        unread
            .reports()
            .iter()
            .map(|report| report.span().expect("located").line_column().0)
            .collect::<Vec<_>>(),
        [1, 3]
    );
}

/// The `;` a private definition owes is its own to report, as an operand is that an operator before it wants, and the items around it are still read.
#[test]
fn a_private_definition_that_fails_at_its_semicolon_costs_one_item() {
    for (failing, wanted) in [
        ("def b(n : Nat) -> Nat => n\n", "expected: `;`"),
        ("def b : Nat = 1\n", "expected: `;`"),
        ("def b(n : Nat) -> Nat => n +;\n", "expected: a term"),
    ] {
        let items = items(&format!("def a : Nat = 1;\n{failing}def c : Nat = 3;\n"));

        let [first, second, third] = items.as_slice() else {
            panic!("three items, got {items:?}");
        };
        assert!(matches!(first, TopItem::Def(_)));
        let second = broken(second);
        assert_eq!(second.text(), failing);
        assert!(
            second.error.report().message().contains(wanted),
            "{}",
            second.error.report().message()
        );
        assert_eq!(
            second.declares.as_ref().map(|label| label.as_str()),
            Some("b")
        );
        assert!(matches!(third, TopItem::Def(_)));
    }
}

/// Each report of `text` read as a program.
fn reports(text: &str) -> Vec<Report> {
    match Entrypoint::parse(&Source::inline(text)) {
        Ok(program) => program.module.unread(),
        Err(unread) => unread.reports(),
    }
}

/// What each report of `text` read as a program spans.
fn quoted(text: &str) -> Vec<&str> {
    reports(text)
        .iter()
        .map(|report| {
            let span = report.span().expect("a syntax error is located");
            &text[span.start..span.end]
        })
        .collect()
}

/// A private item of a program is a declaration at its `def`, and a witness once a parameter or a premise of its states a type, so a slip in one costs that item alone and the mistake after it is told too. The control is the same definition under `pub`, which no witness takes.
#[test]
fn a_private_item_broken_in_its_signature_costs_one_item() {
    for (failing, slip) in [
        ("def b: Option(List(Nat) = none();", "="),
        ("def b(n: List(Nat; 1)) -> Nat => n;", ";"),
        ("def b(n: List(Nat, m: Nat) -> Nat => n;", ":"),
        ("def b(n: Nat -> Nat => n;", "->"),
        ("def b(n: Nat, m( Nat) -> Nat => n;", "->"),
        ("def b(n(: Nat) -> Nat => n;", ":"),
        ("def b(use Show(Nat; 1)) -> Nat => 1;", ";"),
        ("def b(n: Nat) -> Option(List(Nat) => none();", "=>"),
        ("satisfy (n: List(Nat; 1)) -> Show(Nat) { show = n }", ";"),
        ("satisfy (use Show(Nat; 1)) -> Show(Nat) { show = 1 }", ";"),
    ] {
        let publics: &[&str] = match failing.starts_with("def") {
            true => &["", "pub "],
            false => &[""],
        };
        for public in publics {
            assert_eq!(
                quoted(&format!(
                    "def a: Nat = 1;\n{public}{failing}\ndef c: Nat = );\n1"
                )),
                [slip, ")"],
                "{public}{failing}"
            );
        }
    }
}

/// What stands from where each report of `text` read as a program begins to the end of its line.
fn told_from(text: &str) -> Vec<&str> {
    reports(text)
        .iter()
        .map(|report| {
            let span = report.span().expect("a syntax error is located");
            text[span.start..].lines().next().unwrap_or_default()
        })
        .collect()
}

/// A definition broken before its value, or a head misspelt, costs that item alone, and the mistake after it is told too.
#[test]
fn a_definition_broken_before_its_value_or_a_head_misspelt_costs_one_item() {
    for (failing, slip) in [
        ("def b Nat = 1;", "Nat = 1;"),
        ("def b(n) Nat => n;", "Nat => n;"),
        ("def b(n: Nat) Nat => n;", "Nat => n;"),
        ("def b(n: Nat) = n;", "= n;"),
        ("def b[n: Nat] -> Nat => n;", "[n: Nat] -> Nat => n;"),
        (
            "def b{A: Type}(a: A) -> A => a;",
            "A: Type}(a: A) -> A => a;",
        ),
        ("def my-b: Nat = 1;", "-b: Nat = 1;"),
        ("def mut b = 1;", "b = 1;"),
        ("def b <- read();", "<- read();"),
        ("deff b: Nat = 1;", "deff b: Nat = 1;"),
        ("fun b(n: Nat) -> Nat => n;", "b(n: Nat) -> Nat => n;"),
        ("pubb def b: Nat = 1;", "pubb def b: Nat = 1;"),
        ("usee /std/{Str}", "usee /std/{Str}"),
    ] {
        assert_eq!(
            told_from(&format!("def a: Nat = 1;\n{failing}\ndef c: Nat = );\n1")),
            [slip, ");"],
            "{failing}"
        );
    }
}

/// A word that heads no item is told by the head it was written for: `use` where a path stands beside it, and otherwise the one it is near to. A word near none is told as a second term beside the first, and in a module with every head. A quotient spaced on both sides is a term.
#[test]
fn a_misspelt_head_is_told_by_the_head_it_was_written_for() {
    let written_for = |word: &str, head: &str| {
        format!("`{word}` begins no declaration\n│  did you mean `{head}`?\n")
    };
    for (text, word, head) in [
        ("usee /std/{Str}", "usee", "use"),
        ("import /std/{Str}", "import", "use"),
        ("Use /std/{Str}", "Use", "use"),
        ("deff b: Nat = 1;", "deff", "def"),
        ("pubb def b: Nat = 1;", "pubb", "pub"),
        ("pub strcut P: pub Type { Nat }", "strcut", "struct"),
    ] {
        let program = text.parse::<Entrypoint>().unwrap_err().format();
        let module = text.parse::<Module>().unwrap_err().format();

        assert!(program.contains(&written_for(word, head)), "{program}");
        assert!(module.contains(&written_for(word, head)), "{module}");
    }

    let far = "fun b(n: Nat) -> Nat => n;";
    let program = far.parse::<Entrypoint>().unwrap_err().format();
    let module = far.parse::<Module>().unwrap_err().format();
    assert!(
        program.contains("two terms stand side by side"),
        "{program}"
    );
    assert!(module.contains("a declaration begins with"), "{module}");

    assert!("total / count".parse::<Entrypoint>().is_ok());
}

/// A program with a misspelt head is read past it as past any broken item: the mistake is told once, and the items after it and a final term that opens on a `let` are read.
#[test]
fn a_misspelt_head_costs_its_program_that_item_alone() {
    for failing in [
        "deff b: Nat = 1;",
        "fun b() -> Nat => 1;",
        "def b <- read();",
    ] {
        for following in [
            "let c = b; c",
            "let c: Nat = b; c",
            "def c: Nat = b;\nc",
            "pub def c: Nat = 1;\nc",
        ] {
            let text = format!("def a: Nat = 1;\n{failing}\n{following}");
            let program = Entrypoint::parse(&Source::inline(&text)).expect(&text);

            assert_eq!(program.module.unread().len(), 1, "{text}");
        }
    }
}

/// A value left out ends at the `def` after it, which begins no term: the definition with none is told of it, and the one after it is read, or told of its own mistake.
#[test]
fn a_value_left_out_costs_its_definition_alone() {
    let one = "def a: Nat =\ndef b: Nat = 1;\ndef c: Nat = b;\nc";
    assert_eq!(told_from(one), ["def b: Nat = 1;"]);

    let two = "def a: Nat =\ndef b\ndef c: Nat = b;\nc";
    assert_eq!(quoted(two), ["def", "def"]);
}

/// A program is read once however many of its items break so, and a chain is read once where a mistake stands past all of its statements: read again from each, either would not end.
#[test]
fn a_program_of_broken_items_and_a_long_chain_are_each_read_once() {
    const LINES: usize = 20_000;

    let broken = "def b Nat = 1;\n".repeat(LINES);
    assert_eq!(quoted(&broken), vec!["Nat"; LINES]);

    let chain = format!("{}(1, 2;\n", "let b = 1;\n".repeat(LINES));
    assert_eq!(quoted(&chain), [";"]);
}

/// A value left out is read on into a witness after it, whose word may be a name's, so one mistake breaks both, and is told once, whether or not the program has its final term.
#[test]
fn a_mistake_two_items_are_broken_by_is_told_once() {
    for (text, slip) in [
        ("def a: Nat =\nsatisfy(use Show(A;\ndef c: Nat = 1;\n1", ";"),
        ("def a: Nat =\nsatisfy(use Show(A;", ";"),
    ] {
        assert_eq!(quoted(text), [slip], "{text}");
    }
}

/// What opens as a private item may and goes on as a term does is still a program's final term.
#[test]
fn a_tail_that_opens_as_a_private_item_does_is_still_a_tail() {
    for tail in [
        "satisfy(use _)",
        "satisfy(1)",
        "satisfy(1 + 2, use shown + 1, @_)",
        "let x = 1; x",
        "let x: Nat = 1; x",
    ] {
        let program = format!("def a: Nat = 1;\n{tail}")
            .parse::<Entrypoint>()
            .unwrap_or_else(|error| panic!("{tail}\n{}", error.report().render()));

        assert!(
            matches!(program.module.items.as_slice(), [TopItem::Def(_)]),
            "{tail}"
        );
    }
}

/// A `concept`'s fall-through ends at its label, as a `test`'s does: past it a broken concept is its own diagnosis, and the items around it are still read.
#[test]
fn a_private_concept_broken_past_its_label_costs_one_item() {
    let items = items("concept Shape(A : Type) { area(A) -> Nat }\ndef c : Nat = 3;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    let first = broken(first);
    assert!(
        first
            .error
            .report()
            .message()
            .contains("a concept states its sort"),
        "{}",
        first.error.report().message()
    );
    assert_eq!(
        first.declares.as_ref().map(|label| label.as_str()),
        Some("Shape")
    );
    assert!(matches!(second, TopItem::Def(_)));
}

/// `concept` stays a contextual word: a program whose tail calls a function of that name holds no broken concept.
#[test]
fn a_tail_that_calls_a_function_named_concept_is_still_a_tail() {
    let entrypoint = "def concept(n : Nat) -> Nat => n;\nconcept(1)"
        .parse::<Entrypoint>()
        .unwrap();

    assert!(matches!(
        entrypoint.module.items.as_slice(),
        [TopItem::Def(_)]
    ));
}
