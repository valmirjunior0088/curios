//! Resynchronization past a broken item: what is skipped, where parsing resumes, what a broken item says it declared, and which reading refuses instead.

use {
    crate::*,
    curios_common::{Source, SourceName},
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
    let items = items("pub let a : Nat = ;\npub let b : Nat = 1;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    let first = broken(first);
    assert_eq!(first.text(), "pub let a : Nat = ;\n");
    assert!(
        first.error.report().message().contains("expected: a term"),
        "{}",
        first.error.report().message()
    );
    assert!(matches!(second, TopItem::Let(_)));
}

/// A line that begins with no head word is skipped without a word: it is part of the broken text, and the next that does is where the loop resumes.
#[test]
fn a_line_that_begins_no_item_is_skipped_silently() {
    let items = items("pub let a : Nat = ;\nnot an item\n  neither this\nlet b : Nat = 1;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    assert_eq!(
        broken(first).text(),
        "pub let a : Nat = ;\nnot an item\n  neither this\n"
    );
    assert!(matches!(second, TopItem::Let(_)));
}

/// What each item of `text` declares, a broken one marked.
fn declared(text: &str) -> Vec<String> {
    items(text)
        .iter()
        .map(|item| match item {
            TopItem::Let(group) => group[0].label.as_str().to_string(),
            TopItem::Broken(broken) => match &broken.declares {
                Some(label) => format!("broken {}", label.as_str()),
                None => "broken".to_string(),
            },
            other => panic!("neither a `let` nor broken: {other:?}"),
        })
        .collect()
}

/// Where the parser gave up says nothing of where the item ended, which may be lines short of it or within a string: every item after the broken one is read, and no line of it is taken for another.
#[test]
fn a_broken_item_costs_itself_alone() {
    for (broken, text) in [
        (
            "a body left out",
            "let x : Nat =\nlet y : Nat = 2;\nlet z : Nat = y;\n",
        ),
        (
            "a body left out before a `pub`",
            "let x : Nat =\npub let y : Nat = 2;\nlet z : Nat = y;\n",
        ),
        (
            "a bracket left open",
            "pub let x : Nat = (1;\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a bracket opened past the failure",
            "pub let x : Nat = , (;\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a line of a block string",
            "pub let x : Str = cat(, \"\"\"\npub let inner : Nat = 1;\n\"\"\");\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a block string nothing closes",
            "pub let x : Str = \"\"\"\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a string carried over a newline",
            "pub let x : Str = cat(, \"a\\\nlet inner : Nat = 1;\");\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a malformed escape",
            "pub let x : Str = \"\\u{zz}\";\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a documented item",
            "--- A number.\npub let x : Nat = ;\nlet y : Nat = 2;\n--- Another.\nlet z : Nat = 3;\n",
        ),
        (
            "documented constructors",
            "induct x : pub Type\n--- One.\n| a(n : )\n--- Two.\n| b()\nend\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a later member of its group",
            "pub let x : Nat = ;\npub and w : Nat = 1;\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "a local binding at the margin",
            "pub let x : Nat =\nlet a = 1;\na + ;\nlet y : Nat = 2;\nlet z : Nat = 3;\n",
        ),
        (
            "an indented file",
            "  pub let x : Nat = ;\n  let y : Nat = 2;\n  let z : Nat = 3;\n",
        ),
    ] {
        assert_eq!(declared(text), ["broken x", "y", "z"], "{broken}");
    }
}

/// Nothing but items stands in a module, so text that begins none is broken where it stands, after a broken item as after a sound one, and what follows it is read.
#[test]
fn text_of_a_module_that_is_no_item_is_a_broken_item() {
    for (text, read) in [
        (
            "let x : Nat = 1;\n%%%\nlet y : Nat = 2;\n",
            ["x", "broken", "y"],
        ),
        (
            "let x : Nat = 1;\nlet y : Nat = 2;\n%%%\n",
            ["x", "y", "broken"],
        ),
        (
            "let x : Nat = ;\nlet y = 1;\nlet z : Nat = 2;\n",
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
    let by_let = items("pub let broken : Nat = ;\n");
    assert_eq!(
        broken(&by_let[0])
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

    let by_nothing = items("pub let = 1;\n");
    assert!(broken(&by_nothing[0]).declares.is_none());
}

/// A failure inside an inline module body is the module's, and the module declares no name: the name the body's item read stays out of the enclosing scope.
#[test]
fn a_broken_inline_module_is_one_broken_item_declaring_nothing() {
    let items = items("mod inner {\n    pub let x : Nat = ;\n}\npub let after : Nat = 1;\n");

    let [first, second] = items.as_slice() else {
        panic!("two items, got {items:?}");
    };
    assert!(broken(first).declares.is_none());
    assert!(matches!(second, TopItem::Let(_)));
}

#[test]
fn the_whole_or_nothing_reading_refuses_at_the_first_broken_item() {
    let error = "pub let a : Nat = ;\npub let b : Nat = 1;"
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
        "let a : Nat = (1 +;\npub let b : Nat = 2;\nlet c : Nat = );\npub let d : Nat = 4;\n",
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
        "pub let a : Nat = ;\n/std/print(\"\")\n",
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
        "let a : Nat = (1 +;\nlet b : Nat = 2;\nlet c : Nat = );\n/std/print(\"\")\n",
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
        "pub let x : Nat = ;\npub let y : Nat = 2;\n\"\"\"x\n",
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

/// A private `let` read to the end of its first member's body is a declaration and nothing else, so the `;` it owes is its own to report, and the items around it are still read.
#[test]
fn a_private_let_that_fails_at_its_semicolon_costs_one_item() {
    for failing in ["let b(n : Nat) -> Nat => n +;\n", "let b : Nat = 1\n"] {
        let items = items(&format!("let a : Nat = 1;\n{failing}let c : Nat = 3;\n"));

        let [first, second, third] = items.as_slice() else {
            panic!("three items, got {items:?}");
        };
        assert!(matches!(first, TopItem::Let(_)));
        let second = broken(second);
        assert_eq!(second.text(), failing);
        assert!(
            second.error.report().message().contains("expected: `;`"),
            "{}",
            second.error.report().message()
        );
        assert_eq!(
            second.declares.as_ref().map(|label| label.as_str()),
            Some("b")
        );
        assert!(matches!(third, TopItem::Let(_)));
    }
}

/// A `concept`'s fall-through ends at its label, as a `test`'s does: past it a broken concept is its own diagnosis, and the items around it are still read.
#[test]
fn a_private_concept_broken_past_its_label_costs_one_item() {
    let items = items("concept Shape(A : Type) { area(A) -> Nat }\nlet c : Nat = 3;\n");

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
    assert!(matches!(second, TopItem::Let(_)));
}

/// `concept` stays a contextual word: a program whose tail calls a function of that name holds no broken concept.
#[test]
fn a_tail_that_calls_a_function_named_concept_is_still_a_tail() {
    let entrypoint = "let concept(n : Nat) -> Nat => n;\nconcept(1)"
        .parse::<Entrypoint>()
        .unwrap();

    assert!(matches!(
        entrypoint.module.items.as_slice(),
        [TopItem::Let(_)]
    ));
}
