//! What a run reports beside an item the parser could not read: what the item may have declared is told as missing nowhere, and what it could not have is told as it is anywhere.

use crate::test_support::*;

/// `source`, read as standard input is, reports `errors` syntax errors and nothing else.
#[track_caller]
fn told_alone(errors: usize, source: &str) {
    let report = supplied_error(source);

    assert_eq!(report.matches("syntax error").count(), errors, "{report}");
    assert_eq!(report.matches("└─").count(), errors, "{report}");
}

/// `source`, read as standard input is, reports a syntax error and `told` beside it.
#[track_caller]
fn told_beside(told: &str, source: &str) {
    let report = supplied_error(source);

    assert!(report.contains("syntax error"), "{report}");
    assert!(report.contains(told), "{report}");
}

/// A `use` line the parser could not read may have brought in any name, wherever in its module the name is read.
#[test]
fn a_name_a_use_line_may_have_brought_in_is_not_told_missing() {
    told_alone(
        1,
        r#"
use /std/{Nat, Str
def _x: Str = "a";
def _y: Str/Chars = Str/nope("a");

/std/print("")
"#,
    );
}

/// An item that shares a broken one's line, or stands deeper than its module's first, is skipped with it. A name neither could be is told: a broken item that stands alone on its line declared its own name and no other.
#[test]
fn a_declaration_skipped_with_a_broken_one_is_not_told_missing() {
    let below = |lost: &str, named: &str| {
        format!("def _x: /std/Nat = 1 1;{lost}\ndef _z: /std/Nat = {named};\n\n/std/print(\"\")\n")
    };

    told_alone(1, &below(" def y: /std/Nat = 2;", "y"));
    told_alone(1, &below("\n  pub def y: /std/Nat = 2;", "y"));
    told_beside("`y` is not in scope", &below("", "y"));
}

/// A definition with two words where its name stands may declare either, so a use of the second is no mistake of its own.
#[test]
fn a_name_written_past_another_is_not_told_missing() {
    let named = |signature: &str| {
        format!("use /std/{{Nat}}\npub def {signature};\npub def c: Nat = b;\n\n/std/print(\"\")\n")
    };

    told_alone(1, &named("mut b: Nat = 1"));
    told_alone(1, &named("b Nat = 1"));
    told_beside("`b` is not in scope", &named("a[n: Nat] -> Nat => n"));
}

/// A `let` where an item is due is told once, and a use of the name it binds is no mistake of its own, whichever of its words that is.
#[test]
fn a_name_a_let_binds_where_an_item_is_due_is_not_told_missing() {
    let module = |written: &str, named: &str| {
        format!("mod m {{\n    {written}\n    def c: /std/Nat = {named};\n}}\n\n/std/print(\"\")\n")
    };

    for written in [
        "let b: /std/Nat = 1;",
        "pub let b: /std/Nat = 1;",
        "let b = 1;",
        "let b(n: /std/Nat) -> /std/Nat => n;",
        "let mut b: /std/Nat = 1;",
        "let b /std/Nat = 1;",
        "let (a, b) = p;",
    ] {
        told_alone(1, &module(written, "b"));
    }
    told_beside("`d` is not in scope", &module("let b: /std/Nat = 1;", "d"));
}

/// The namespace of a family or a concept the parser could not read holds what nothing says, by a path, by a `use` and by a pattern.
#[test]
fn a_member_of_a_broken_family_or_concept_is_not_told_missing() {
    let inner = r#"
mod inner {
    pub induct Tree: pub Type | leaf() | node(/std/Nat end
    pub concept Size(A: Type): pub Type { size: (A) -> }
}
"#;
    for reading in [
        "def _t: inner/Tree = inner/Tree/leaf();",
        "use inner/{Tree}\ndef _t: Tree = Tree/leaf();",
        "use inner/Tree/{leaf}\ndef _t: inner/Tree = leaf();",
        "use inner/Tree/*\ndef _t: inner/Tree = leaf();",
        "def _f(t: inner/Tree) -> /std/Nat => match t | leaf() => 1 | node(n) => n end;",
        "def _n: /std/Nat = inner/Size/size(1);",
        "use inner/{Size}\ndef _n: /std/Nat = Size/size(1);",
    ] {
        told_alone(2, &format!("{inner}{reading}\n\n/std/print(\"\")\n"));
    }
    told_beside(
        "`/inner` has no `Tre`",
        &format!("{inner}def _t: inner/Tre = inner/Tre/leaf();\n\n/std/print(\"\")\n"),
    );
}

const HOLED: &str = r#"
pub mod m {
    pub struct : pub Type { a: /std/Nat }
    def hidden: /std/Nat = 1;
}
pub mod whole {
    pub def k: /std/Nat = 1;
}
"#;

/// A name of a module that holds an item whose name was not read, read from outside it by every route: a path, a `use` that selects it or globs the module, and a re-export of either, however long the chain.
#[test]
fn a_name_another_module_may_have_lost_is_not_told_missing() {
    for reading in [
        "def _u: m/U = m/U { a = 1 };",
        "def _f(u: m/U) -> /std/Nat => match u | m/U { a } => a end;",
        "def _n: /std/Nat = m/U/deep/n;",
        "use m/{U}\ndef _f(u: U) -> /std/Nat => u.a;",
        "use m/{def U}\ndef _f(u: U) -> /std/Nat => u.a;",
        "use m/{mod U}\ndef _n: /std/Nat = U/n;",
        "use m/*\ndef _f(u: U) -> /std/Nat => u.a;",
        "pub mod n { pub use /m/{U} }\nuse n/{U}\ndef _f(u: U) -> /std/Nat => u.a;",
        "pub mod n { pub use /m/* }\nuse n/{U}\ndef _f(u: U) -> /std/Nat => u.a;",
        "pub mod n { pub use /m/* }\npub mod o { pub use /n/* }\nuse o/*\ndef _f(u: U) -> /std/Nat => u.a;",
        "pub mod o { pub use /n/{U} }\npub mod n { pub use /m/{U} }\ndef _f(u: o/U) -> /std/Nat => u.a;",
        "pub mod n { pub use /m/U/{V} }\ndef _f(v: n/V) -> /std/Nat => v.a;",
    ] {
        told_alone(1, &format!("{HOLED}{reading}\n\n/std/print(\"\")\n"));
    }
}

/// What was read is told as it is beside an unread item: a name a module lacks that holds none, one that is private, and one its own module could not have lost.
#[test]
fn a_name_no_unread_item_may_have_declared_is_told_missing() {
    for (told, reading) in [
        ("`/whole` has no `kk`", "def _n: /std/Nat = whole/kk;"),
        ("`/whole` has no `kk`", "pub mod n { pub use /whole/{kk} }"),
        ("`hidden` is private", "def _n: /std/Nat = m/hidden;"),
        ("`kk` is not in scope", "def _n: /std/Nat = kk;"),
        (
            "`kk` is not in scope",
            "use whole/*\ndef _n: /std/Nat = kk;",
        ),
    ] {
        told_beside(told, &format!("{HOLED}{reading}\n\n/std/print(\"\")\n"));
    }
}

/// A module whose `mod` line was not read is a name its own module may have declared, and what a path reads of it is not known.
#[test]
fn a_module_whose_line_was_not_read_is_not_told_missing() {
    told_alone(
        1,
        "mod = area;\ndef _n: /std/Nat = area/inner/n;\n\n/std/print(\"\")\n",
    );
}

/// A binder of a declaration comes before what its module may have lost.
#[test]
fn a_binder_is_read_where_its_module_may_have_lost_its_name() {
    told_beside(
        "type mismatch",
        "use /std/{Nat, Str\ndef _f(s: /std/Nat) -> /std/Str => s;\n\n/std/print(\"\")\n",
    );
}

/// An export that was not read may be the one that shows a name to whoever reads the signature it stands in. Where every item was read, the signature is refused.
#[test]
fn a_signature_an_unread_export_may_have_shown_is_not_refused() {
    let exposing = |export: &str| {
        format!(
            "pub mod lib {{\n    mod inner {{ pub struct T: pub Type {{ a: /std/Nat }} }}\n{export}    pub def f(_: inner/T) -> /std/Nat => 1;\n}}\n\n/std/print(\"\")\n"
        )
    };

    told_alone(1, &exposing("    pub use inner/{T\n"));
    let whole = supplied_error(&exposing(""));
    assert!(whole.contains("private item exposed"), "{whole}");
}

/// A name an unread item may have declared conflicts with none that was read, whichever comes first, nor with another such name: which of the two a reader means is not known, so neither `use` line is told as unused. Two names that were read conflict beside an unread item as they do without one, a prefix a unit is mounted at among them.
#[test]
fn a_name_an_unread_item_may_have_declared_conflicts_with_none() {
    const HELD: &str = "mod held { pub struct : pub Type { a: /std/Nat } }";
    const OTHER: &str = "mod other { pub struct : pub Type { a: /std/Nat } }";
    const WHOLE: &str = "mod whole { pub mod Pair { pub def one: /std/Nat = 1; } }";
    const PAIR: &str = "mod Pair { pub def one: /std/Nat = 1; }";
    const READING: &str = "def _n: /std/Nat = Pair/one;";
    for (errors, lines) in [
        (1, vec![HELD, PAIR, "use held/{Pair}", READING]),
        (1, vec![HELD, "use held/{Pair}", PAIR, READING]),
        (1, vec![HELD, PAIR, "use held/{mod Pair}", READING]),
        (
            1,
            vec![
                HELD,
                "def pair: /std/Nat = 1;",
                "use held/{pair}",
                "def _n: /std/Nat = pair;",
            ],
        ),
        (
            1,
            vec![HELD, WHOLE, "use whole/{Pair}", "use held/{Pair}", READING],
        ),
        (
            1,
            vec![HELD, WHOLE, "use held/{Pair}", "use whole/{Pair}", READING],
        ),
        (
            2,
            vec![HELD, OTHER, "use other/{Pair}", "use held/{Pair}", READING],
        ),
    ] {
        told_alone(
            errors,
            &format!("{}\n\n/std/print(\"\")\n", lines.join("\n")),
        );
    }

    let read = "mod held { pub mod Pair { } pub struct : pub Type { a: /std/Nat } }";
    told_beside(
        "name conflict",
        &format!("{read}\n{PAIR}\nuse held/{{Pair}}\n{READING}\n\n/std/print(\"\")\n"),
    );
}

/// A definition is an item at its word, so one broken after another whose value was left out is a mistake of its own, told where it stands, and what it declares is withheld. A `let` of a body declares nothing, so a name one binds is told where nothing else does.
#[test]
fn a_definition_broken_after_a_value_left_out_is_not_told_missing() {
    for broken in ["def b", "def b: /std/Nat", "def b: /std/Nat = (1, 2;"] {
        told_alone(
            2,
            &format!("def a: /std/Nat =\n{broken}\ndef c: /std/Nat = b;\n\n/std/print(\"\")\n"),
        );
    }
    told_beside(
        "`d` is not in scope",
        "def a: /std/Nat =\n    let b: /std/Nat = 1\n    let d: /std/Nat = 2;\n    b;\ndef c: /std/Nat = d;\n\n/std/print(\"\")\n",
    );
}

const ONE: &str = r#"
use /std/{Nat, Str, Show, List}
use /std/ops/{Eql, Number, Monad}

pub struct One: pub Type { value: Nat }
pub struct Two: pub Type { value: Nat }
pub struct Back(A: Type): pub Type { a: A }
satisfy Show(Two) { show(_) => "two" }
"#;

/// A witness the parser could not read may have answered any goal its unit could declare one for, whoever asks: a method, an operator, a numeral, a `!` and a premise of another witness, wherever in the unit the goal stands.
#[test]
fn a_witness_that_was_not_read_is_not_told_missing() {
    for (broken, reading) in [
        (
            "satisfy Show(One) { show(x) => }",
            "def _s: Str = Show/show(One { value = 1 });",
        ),
        (
            "satisfy Show(One { show(x) => \"one\" }",
            "def _s: Str = Show/show(One { value = 1 });",
        ),
        (
            "satisfy Show(One) { show(x) => }",
            "def _s: Str = Show/show([One { value = 1 }]);",
        ),
        (
            "satisfy Show(One) { show(x) => }",
            "mod inner { def _s: /std/Str = /std/Show/show(/One { value = 1 }); }",
        ),
        (
            "satisfy Eql(One) { eql(a, b) => }",
            "def _b: /std/Bool = One { value = 1 } == One { value = 2 };",
        ),
        ("satisfy Number(One) { number(n) => }", "def _n: One = 3;"),
        (
            "satisfy Monad(Back) { pure(a) => Back { a = a }, bind(m, f) => }",
            "def _go(b: Back(Nat)) -> Back(Nat) => let n = b!; Back { a = n };",
        ),
        (
            "def _x: Nat = 1 1; satisfy Show(One) { show(_) => \"one\" }",
            "def _s: Str = Show/show(One { value = 1 });",
        ),
        ("mod = area;", "def _s: Str = Show/show(One { value = 1 });"),
    ] {
        told_alone(
            1,
            &format!("{ONE}{broken}\n{reading}\n\n/std/print(\"\")\n"),
        );
    }
    // And of the term that closes the program, which stands past a declaration that was read: one that was not, written last, takes the term with it.
    told_alone(
        1,
        &format!(
            "{ONE}satisfy Show(One) {{ show(x) => }}\ndef _x: Nat = 1;\n\n/std/print(Show/show(One {{ value = 1 }}))\n"
        ),
    );
}

/// A witness no unread item may have been is told as missing: beside an item that declares none, at a type a declaration leaves open, and at a key its unit may declare none for. One that stands answers its goals beside one that was not read.
#[test]
fn a_witness_no_unread_item_may_have_been_is_told_missing() {
    let satisfy = "satisfy Show(One) { show(x) => }";
    for (broken, reading) in [
        (
            "def _x: Nat = 1 1;",
            "def _s: Str = Show/show(One { value = 1 });",
        ),
        (
            "use /std/{Bool",
            "def _s: Str = Show/show(One { value = 1 });",
        ),
        (satisfy, "def _s(@A: Type, a: A) -> Str => Show/show(a);"),
        (satisfy, "def _s: Str = Show/show(/std/Io/pure(1));"),
    ] {
        told_beside(
            "no witness",
            &format!("{ONE}{broken}\n{reading}\n\n/std/print(\"\")\n"),
        );
    }
    told_alone(
        1,
        &format!(
            "{ONE}{satisfy}\ndef _s: Str = Show/show(Two {{ value = 1 }});\n\n/std/print(\"\")\n"
        ),
    );
}
