//! Modules, entrypoints, qualified paths, and the `use` forms that reach across them.

use {
    crate::{SYNTAX, *},
    curios_common::{Qualifier, Source, Span},
};

#[test]
fn a_path_admits_no_whitespace_and_division_requires_it() {
    // Paths are whitespace-free and infix operators require whitespace on both sides (language.md's lexical rule), so `a/b` is only ever the path, `a / b` only ever the division, and the asymmetric spellings satisfy neither grammar.
    assert_eq!(
        "a/b".parse::<Term>().unwrap().printed(&SYNTAX).to_string(),
        "a/b"
    );
    assert_eq!(
        "/std/Nat"
            .parse::<Term>()
            .unwrap()
            .printed(&SYNTAX)
            .to_string(),
        "/std/Nat"
    );
    assert_eq!(
        "a / b"
            .parse::<Term>()
            .unwrap()
            .printed(&SYNTAX)
            .to_string(),
        "a / b"
    );
    for (source, told) in [
        (
            "a/ b",
            "an infix operator takes whitespace on both sides, `a / b`",
        ),
        ("a /b", "expected: the end of the file"),
        ("/ std", "obtained: a blank\n│  expected: an identifier"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(report.contains(told), "{report}");
    }
}

#[test]
fn parse_module_roundtrip() {
    let m = r#"
        use Bar/{x}
        pub def x : Type = Type;
        def f : Type = Type;
    "#
    .parse::<Module>()
    .unwrap();
    assert_eq!(m.items.len(), 3);
    assert!(matches!(m.items[0], TopItem::Use(_)));
    assert!(matches!(
        m.items[1],
        TopItem::Def(ref definition) if definition.vis_pub
    ));
    assert!(matches!(m.items[2], TopItem::Def(_)));
}

#[test]
fn parse_nested_module() {
    let m = r#"
        mod Inner {
            pub def x : Type = Type;
        }
    "#
    .parse::<Module>()
    .unwrap();
    assert_eq!(
        m.items,
        vec![TopItem::Mod(TopMod {
            doc: None,
            span: None,
            vis_pub: false,
            label: "Inner".into(),
            module: Some(Module::built(vec![TopItem::Def(TopDef {
                core: (),
                doc: None,
                vis_pub: true,
                label: "x".into(),
                signature: DefSignature::Name {
                    type_: Subterm::Type.into(),
                    body: Subterm::Type.into(),
                },
            })])),
        })]
    );
}

#[test]
fn parse_entrypoint_roundtrip() {
    let entrypoint = r#"
        use Foo/{x}
        use Bar/{x}
        pub def f : Type = Type;
        def x : Type = Type;
        f
    "#
    .parse::<Entrypoint>()
    .unwrap();
    assert_eq!(entrypoint.module.items.len(), 4);
    assert!(matches!(entrypoint.module.items[0], TopItem::Use(_)));
    assert!(matches!(entrypoint.module.items[1], TopItem::Use(_)));
    assert!(matches!(entrypoint.module.items[2], TopItem::Def(_)));
    assert!(matches!(
        entrypoint.module.items[3],
        TopItem::Def(ref definition) if !definition.vis_pub
    ));
    assert_eq!(
        entrypoint.tail,
        Term::from(Subterm::Name(Name::from(["f".to_string()])))
    );
}

#[test]
fn parse_qualified_path() {
    assert_eq!(
        "Foo/bar/baz".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from([
            "Foo".to_string(),
            "bar".to_string(),
            "baz".to_string()
        ])))
    );
}

#[test]
fn type_name_as_path_segment() {
    assert_eq!(
        "Nat/double".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from([
            "Nat".to_string(),
            "double".to_string()
        ])))
    );
    assert_eq!(
        "Type/foo".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from([
            "Type".to_string(),
            "foo".to_string()
        ])))
    );
}

#[test]
fn bare_type_names_parse_as_names() {
    assert_eq!(
        "Nat".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from(["Nat".to_string()])))
    );
    assert_eq!(
        "Int".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from(["Int".to_string()])))
    );
    assert_eq!(
        "Flt".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from(["Flt".to_string()])))
    );
    assert_eq!("Type".parse::<Term>().unwrap(), Term::from(Subterm::Type));
}

#[test]
fn a_sort_left_to_a_caller_parses_as_its_word() {
    assert_eq!("Sort".parse::<Term>().unwrap(), Term::from(Subterm::Sort));
    assert_eq!("Prop".parse::<Term>().unwrap(), Term::from(Subterm::Prop));
    // A longer word that begins with it is a name.
    assert_eq!(
        "Sorted".parse::<Term>().unwrap(),
        Term::from(Subterm::Name(Name::from(["Sorted".to_string()])))
    );
}

#[test]
fn use_brace_group() {
    assert_eq!(
        "use /std/{Bin, List}".parse::<Module>().unwrap().items,
        vec![TopItem::Use(TopUse {
            span: None,
            vis_pub: false,
            name: Name::new(true, Qualifier::from(["std".to_string()])),
            group: UseGroup::Named(vec![
                GroupItem::Both("Bin".into()),
                GroupItem::Both("List".into()),
            ]),
        })]
    );
}

#[test]
fn use_brace_group_kinds() {
    assert_eq!(
        "use /std/{mod Bin, def Nat, List}"
            .parse::<Module>()
            .unwrap()
            .items,
        vec![TopItem::Use(TopUse {
            span: None,
            vis_pub: false,
            name: Name::new(true, Qualifier::from(["std".to_string()])),
            group: UseGroup::Named(vec![
                GroupItem::Mod("Bin".into()),
                GroupItem::Def("Nat".into()),
                GroupItem::Both("List".into()),
            ]),
        })]
    );
}

#[test]
fn use_brace_group_empty() {
    assert_eq!(
        "use /std/{}".parse::<Module>().unwrap().items,
        vec![TopItem::Use(TopUse {
            span: None,
            vis_pub: false,
            name: Name::new(true, Qualifier::from(["std".to_string()])),
            group: UseGroup::Named(vec![]),
        })]
    );
}

// An unclosed group is a fault of the group, not evidence that a group was the wrong reading: once `{` is read the alternative owns its tail, so the report names the brace and points at where it was owed. Left recoverable, this fell through to the arm that says there is no bare `use path;` form — a message about a form the reader did not write, aimed at the `/` before the brace they did.
#[test]
fn an_unclosed_use_group_is_reported_as_a_missing_brace() {
    let error = "use /std/{Nat;".parse::<Module>().unwrap_err().format();
    assert!(error.contains("expected: `}`"), "unexpected error: {error}");
}

#[test]
fn parse_use_glob() {
    assert_eq!(
        "use /sys/Nat/*".parse::<Module>().unwrap().items,
        vec![TopItem::Use(TopUse {
            span: None,
            vis_pub: false,
            name: Name::new(
                true,
                Qualifier::from(["sys".to_string(), "Nat".to_string()])
            ),
            group: UseGroup::Glob,
        })]
    );
}

#[test]
fn use_entries_are_struct_literal_only() {
    // A `use <term>` entry parses in a struct literal (a concept literal by intent — non-concept heads are rejected at elaboration, not parse)...
    let term = "Ordered(Nat) { use my_eql, cmp = f }"
        .parse::<Term>()
        .unwrap();
    let Subterm::StructLit(StructLit { entries, .. }) = term.as_subterm() else {
        panic!("expected a struct literal");
    };
    assert!(matches!(entries[0], StructLitEntry::Use(_)));
    assert!(matches!(entries[1], StructLitEntry::Field(_)));

    // ...but not in a tuple literal: `use` is reserved, so the tuple parser cannot take it as a field, and what is left is a function type's list of parameters, which wants its arrow.
    let report = "(use my_eql, 2)".parse::<Term>().unwrap_err().format();
    assert!(
        report.contains("obtained: the end of the file\n│  expected: `->`"),
        "{report}"
    );
}

/// A malformed item is reported by the arm its head names, not by the first arm of a choice chain.
///
/// Every top-level form is keyword-led, and `parse_keyword` rejects only after consuming the identifier, so nine ordered alternatives all failed at one offset and the earliest — `mod` — won the tie. Each case below names a head that is not `mod`.
#[test]
fn a_malformed_item_is_reported_by_the_head_it_names() {
    for (source, expected) in [
        ("pub def a : /std/Nat -> 1;", "expected: `=`"),
        ("satisfy => /std/Equal { }", "expected: an identifier"),
        // The `use` arm names the token its group begins with, where the path ends.
        ("use /std/Nat, /std/Bool;", "expected: `/`"),
    ] {
        let report = source.parse::<Module>().unwrap_err().format();
        assert!(
            report.contains(expected),
            "{source:?} reported {report}, wanted {expected:?}"
        );
        assert!(
            !report.contains("the end of the file"),
            "{source:?} fell through to the end-of-input expectation: {report}"
        );
    }
}

/// Input that begins no item names the heads that would, rather than reporting end of input against a module that has no tail to end with.
#[test]
fn a_head_that_names_no_item_lists_the_heads_that_do() {
    for source in ["pub mod util\na\n", "pub mod util\n1\n"] {
        let report = source.parse::<Module>().unwrap_err().format();
        assert!(report.contains("expected: a top-level item"), "{report}");
        assert!(report.contains("`satisfy`"), "{report}");
    }
}

/// The heads there are take two lines, each within a report's width, and the wire types as well.
#[test]
fn a_list_of_words_goes_on_over_a_second_line() {
    let heads = "pub wibble x\n".parse::<Module>().unwrap_err().format();
    assert!(
        heads.contains("│  expected: a top-level item\n│  a declaration begins with `mod`, `use`, `concept`, `satisfy`,\n│  `test`, `def`, `induct`, `struct` or `foreign`\n"),
        "{heads}"
    );

    let wire = "foreign f(Str) -> Nat;"
        .parse::<Module>()
        .unwrap_err()
        .format();
    assert!(
        wire.contains(
            "│  one of Nat, Int, Bool, Byte, Flt, Bytes, Handle,\n│  List(...) or Option(...)\n"
        ),
        "{wire}"
    );
}

/// Past a program's items stands its final term, so what begins none there is told as a term that is missing, a word that heads no item among it.
#[test]
fn what_begins_no_term_past_a_programs_items_is_told_as_a_missing_term() {
    for token in [")", ";", "end", "_"] {
        let report = format!("def a : /std/Nat = 1;\n{token}\n")
            .parse::<Entrypoint>()
            .unwrap_err()
            .format();
        assert!(
            report.contains(&format!("obtained: `{token}`\n│  expected: a term")),
            "{report}"
        );
    }
}

/// A trailing token that begins no item at all still reports as end of input: the item parser and the end-of-input expectation fail at one offset, and the tie keeps the latter.
#[test]
fn a_trailing_token_still_reports_end_of_input() {
    let report = "pub def a : /std/Nat = 1;\n%%%\n"
        .parse::<Module>()
        .unwrap_err()
        .format();
    assert!(report.contains("the end of the file"), "{report}");
}

/// The contextual heads stay ordinary names, which is why their arms may not commit: a program's tail calling `test`, `satisfy` or `concept` is not a declaration that went wrong.
#[test]
fn a_contextual_head_still_begins_a_program_tail() {
    for source in [
        "test(1)",
        "satisfy(1)",
        "concept(1)",
        "def test : Type = Type;\ntest",
    ] {
        assert!(
            source.parse::<Entrypoint>().is_ok(),
            "{source:?} stopped parsing as a program"
        );
    }
}

/// A `let` heads no item, so one outside a declaration opens the program's final term, whether or not it states its type.
#[test]
fn a_let_opens_a_programs_final_term_whatever_it_states() {
    for tail in [
        "let x = 1;\nx",
        "let x : Nat = 1;\nx",
        "let f(n : Nat) -> Nat => n;\nf(1)",
        "let (a, b) : Type = p;\na",
    ] {
        let program = format!("def p : Nat = 1;\n{tail}")
            .parse::<Entrypoint>()
            .unwrap_or_else(|error| panic!("{tail}\n{}", error.format()));

        assert_eq!(program.module.items.len(), 1, "{tail}");
        assert!(
            matches!(program.tail.as_subterm(), Subterm::Let(_)),
            "{tail}"
        );
    }
}

/// A `let` where only an item may stand is refused with the word that declares: in a module, in an inline one, and under a `pub` or a documentation comment, which no term begins with. What follows it is read.
#[test]
fn a_let_where_an_item_is_due_is_told_the_word_that_declares() {
    for text in [
        "let x : Nat = 1;\ndef y : Nat = 2;",
        "let x = 1;\ndef y : Nat = 2;",
        "pub let x : Nat = 1;\ndef y : Nat = 2;",
        "--- What it is.\nlet x : Nat = 1;\ndef y : Nat = 2;",
        "mod m {\n    let x : Nat = 1;\n    def y : Nat = 2;\n}",
    ] {
        let module = Module::parse(&Source::inline(text)).expect("a module is read past it");
        let reports = module.unread();
        let [report] = reports.as_slice() else {
            panic!("{text}: one report, got {reports:?}");
        };
        let said = report.render().to_string();

        assert!(
            said.contains("expected: a top-level item"),
            "{text}\n{said}"
        );
        assert!(
            said.contains("a value or a function is declared by `def`"),
            "{text}\n{said}"
        );
    }

    let program = "pub let x : Nat = 1;\nx"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(
        program.contains("a value or a function is declared by `def`"),
        "{program}"
    );
}

/// A group imports a value by the word that declares it, and a `let` there is told so at itself.
#[test]
fn a_let_in_a_group_is_told_the_word_that_imports() {
    assert!("use List/{def List}".parse::<Module>().is_ok());

    let report = "use List/{let List}"
        .parse::<Module>()
        .unwrap_err()
        .format();
    assert!(report.contains("by the word that declares it"), "{report}");
    assert!(report.contains("│    │           ^^^\n"), "{report}");
}

/// A `pub` removes the fall-through, so the item's own diagnosis reaches the reader in a program as it does in a module.
///
/// The recoverable arms exist so a failed item may still be a program's tail, and no term begins with `pub`.
#[test]
fn a_malformed_pub_item_is_reported_in_a_program_too() {
    for (source, expected) in [
        ("pub def a : /std/Nat = 1 +;\n()", "expected: a term"),
        (
            "pub satisfy /std/Equal(/std/Nat) { }\n()",
            "a witness is never `pub`",
        ),
        ("pub test t => 1;\n()", "a test is never `pub`"),
        ("pub wibble x = 1;\n()", "expected: a top-level item"),
    ] {
        let report = source.parse::<Entrypoint>().unwrap_err().format();
        assert!(
            report.contains(expected),
            "{source:?} reported {report}, wanted {expected:?}"
        );
        assert!(
            !report.contains("obtained: `pub`"),
            "{source:?} fell through to the tail: {report}"
        );
    }
}

/// A `let` opens the program's tail, so a declaration written below it stands where only a term may — and the term grammar says so, rather than the local `let` alternative reporting the keyword it failed to read.
///
/// Every term alternative fails at the item head, so what a term's place says there is that a term was expected: five heads, one message, none saying why an item is refused below the tail. The `pub` row is the report `a_malformed_pub_item_is_reported_in_a_program_too` removed from the item loop, returning once the loop had ended.
#[test]
fn a_declaration_below_the_tail_is_refused_as_one() {
    for head in [
        "mod Foo {\n}",
        "use /std/{Nat}",
        "pub def y : /std/Nat = 2;",
        "induct Shape : Type | none() end",
        "struct P : Type { /std/Nat }",
        "foreign f() -> /std/Nat;",
        "def y : /std/Nat = 2;",
        // Names elsewhere, and heads by the name or the path beside them.
        "satisfy Eql(Side) { eql = (_, _) => true }",
        "satisfy /std/ops/Eql(Side) { eql = (_, _) => true }",
        "concept Named(A : Type) : Type { name : A }",
        "test it_holds => x;",
    ] {
        let source = format!("let x = 1;\n{head}\nx");
        let report = source.parse::<Entrypoint>().unwrap_err().format();
        let word = head.split([' ', '\n']).next().unwrap();
        assert!(
            report.contains(&format!("`{word}` begins a declaration, not a term")),
            "{source:?} reported {report}"
        );
        assert!(
            report.contains("what stands above it still needs a term to end in")
                && report.contains("write it `def`"),
            "{source:?} reported {report}"
        );
        assert!(!report.contains("obtained"), "{source:?} reported {report}");
        assert!(report.contains("2 │"), "{source:?} reported {report}");
    }
    // A `use`-headed form is read by its own parser before the term grammar sees the word, so the refusal reaches none of them.
    for source in [
        "f(use x)",
        "P { use w, a = 1 }",
        "(use _, v) => v",
        // A word that heads an item is a name where none stands beside it, an arm's `end` being none.
        "() => let x = 1; test",
        "() => let x = 1; satisfy(x)",
        "match 1 | _ => let x = 1; test end",
    ] {
        assert!(source.parse::<Term>().is_ok(), "{source:?} stopped parsing");
    }

    // Two names side by side under no `let` are a call written without its parentheses.
    let call = "let x = 1;\nf(test x)"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(call.contains("two terms stand side by side"), "{call}");
}

/// A text that ends on a `let` is told why a term is due and by which word a declaration is written. An arm, a list or a braced form that does is told why alone, and another token where the term is due is told by itself.
#[test]
fn a_text_that_ends_on_a_let_is_told_why_a_term_is_due() {
    for source in [
        "let a = 1;",
        "let a: /std/Nat = 1;\nlet b: /std/Nat = 2;\n-- The end.\n",
        "def f() -> /std/Nat =>\n    let a = 1;",
    ] {
        let report = source.parse::<Entrypoint>().unwrap_err().format();
        assert!(
            report.contains("obtained: the end of the file\n│  expected: a term")
                && report.contains("write it `def`"),
            "{source:?} reported {report}"
        );
    }

    assert!("let a = 1;\na".parse::<Entrypoint>().is_ok());
    for (source, obtained) in [
        ("match 1 | _ => let a = 1; end", "end"),
        ("match 1 | 0 => let a = 1; | _ => 2 end", "|"),
        ("((x) => let a = 1;)", ")"),
        ("P { x = (y) => let a = 1; }", "}"),
    ] {
        let report = source.parse::<Term>().unwrap_err().format();
        assert!(
            report.contains(&format!("obtained: `{obtained}`\n│  expected: a term"))
                && report.contains("never in a `let`")
                && !report.contains("write it `def`"),
            "{source:?} reported {report}"
        );
    }

    let report = "let a = 1;\n@".parse::<Entrypoint>().unwrap_err().format();
    assert!(
        report.contains("obtained: `@`") && !report.contains("never in a `let`"),
        "{report}"
    );
}

/// A keyword expected where punctuation stands names the keyword and what stood there. The word run is empty for a `;` or a `/`, and the identifier parser's own report, that an identifier was expected, says neither — the two common shapes of a missing `end`.
#[test]
fn a_keyword_expected_at_punctuation_names_both() {
    for (source, expected) in [
        (
            "def f : Type =\n    match n\n    | 0 => 1\n    | p + 1 => p;\n()",
            "obtained: `;`\n│  expected: the keyword `end`",
        ),
        (
            "def f : Type =\n    match n\n    | 0 => 1\n    | p + 1 => p\n\n/std/print(1)",
            "obtained: `/`\n│  expected: the keyword `end`",
        ),
        (
            "def f : Type =\n    match n\n    | 0 => 1\n    | p + 1 => p\n",
            "obtained: the end of the file\n│  expected: the keyword `end`",
        ),
    ] {
        let report = source.parse::<Entrypoint>().unwrap_err().format();
        assert!(report.contains(expected), "{source:?} reported {report}");
    }
}

/// A keyword mismatch is reported against the word, not against wherever the whitespace after it ended.
///
/// `end` is habitually written line-final, so reading the word *and* its trailing whitespace before failing put the caret on the next line — the innocent declaration below, or the blank line past the end of the file.
#[test]
fn a_misspelled_keyword_is_reported_against_the_word() {
    let source = "pub def f : /std/Nat =\n    match n\n    | 0 => 0\n    | p + 1 => p\n    ends\n\npub def g : /std/Nat = 1;\n";
    let error = source.parse::<Module>().unwrap_err();
    let report = error.format();
    assert!(report.contains("obtained: `ends`"), "{report}");
    // The word sits on line 5; the declaration below it, where a caret reading past the whitespace would land, is line 7.
    assert!(report.contains("5 │"), "{report}");
    assert!(!report.contains("7 │"), "{report}");
    // And the caret underlines the word itself, all four characters of it, rather than standing after it.
    assert!(report.contains("^^^^"), "{report}");
}

/// A `use` selector is spanned over its word, and the declaration over `use` through its group — the two things a report about an import can underline.
#[test]
fn a_use_selector_spans_its_word_and_the_declaration_spans_through_its_group() {
    let module = "use /std/{ Nat , mod Bool, def List }\n\nuse /std/Nat/*\n"
        .parse::<Module>()
        .unwrap();
    let [TopItem::Use(named), TopItem::Use(glob)] = module.items.as_slice() else {
        panic!("two use items");
    };
    let UseGroup::Named(items) = &named.group else {
        panic!("a named group");
    };
    let selectors = items
        .iter()
        .map(|item| crate::parse::test_support::spelled(item.label()))
        .collect::<Vec<_>>();
    assert_eq!(selectors, ["Nat", "Bool", "List"]);

    let text = |span: &Span| span.source.text()[span.start..span.end].to_string();
    assert_eq!(
        text(named.span.as_ref().unwrap()),
        "use /std/{ Nat , mod Bool, def List }"
    );
    assert_eq!(text(glob.span.as_ref().unwrap()), "use /std/Nat/*");
}

/// What stands past a program's final term is refused as what it is, where it stands: a second term as one too many and a `;` as closing no term, each saying what a program closes with. A documentation block there documents nothing, and what begins no term at all is still the token the end of input was expected in place of.
#[test]
fn what_stands_past_a_programs_final_term_is_refused_as_what_it_is() {
    for (source, place, said) in [
        (
            "/std/print(\"one\\n\")\n/std/print(\"two\\n\")\n",
            (2, 1),
            "this is a second",
        ),
        (
            "/std/print(\"one\\n\");\n/std/print(\"two\\n\")\n",
            (1, 20),
            "no `;` follows it",
        ),
    ] {
        let error = source.parse::<Entrypoint>().unwrap_err();
        let report = error.format();
        assert!(
            report.contains("a program ends in one term") && report.contains(said),
            "{source:?} reported {report}"
        );
        assert!(
            report.contains("an action that answers `{}` runs before it as `let () = …!;`"),
            "{source:?} reported {report}"
        );
        assert_eq!(
            error.report().span().expect("located").line_column(),
            place,
            "{source:?} reported {report}"
        );
    }

    let documented = "/std/print(\"one\\n\")\n--- Documents nothing.\n"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(
        documented.contains("stands right above what it documents"),
        "{documented}"
    );

    let stray = "/std/print(\"one\\n\")\n}\n"
        .parse::<Entrypoint>()
        .unwrap_err()
        .format();
    assert!(stray.contains("expected: the end of the file"), "{stray}");
}
