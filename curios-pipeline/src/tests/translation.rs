//! A term a report shows reads as its reader wrote it: a declaration's type and body, as elaboration left them, translated back to the surface tree where its reader stands and printed by the printer that formats source.
//!
//! A program per form. What is expected is the program's own text wherever elaboration adds nothing a reader writes, and the fuller form where it does: an argument the declaration marks `@` that the program left to inference is written, since the term holds it, except a proof elaboration fills again where the reader stands, which is left out as the program left it.

use {
    super::test_support::*,
    curios_common::Qualifier,
    curios_core::{Global, Item},
    curios_elab::{Established, Reading, test_support::*},
    curios_lower::PreparedText,
    curios_prelude::with_prelude,
    curios_surface::{ReaderPosition, SYNTAX, Spellable, build_rename, display_names},
    curios_unit::Predecessors,
    std::rc::Rc,
};

/// The type and the body `name` elaborates to in `source`, compiled as the unit `/lib`, each as a reader standing in that declaration is shown it: settled where the reader stands, as a report settles what it shows, and translated. A term the translation declines fails the test: what is held here is the translation, and the compiler's own print of a term is no reading of it.
fn shown(source: &str, name: &str) -> (String, String) {
    let unit = unit_of(source);

    with_prelude(|prelude| {
        let predecessors = Predecessors::over(prelude);
        let units = predecessors
            .placed()
            .into_iter()
            .chain([unit.preceding()])
            .collect::<Vec<_>>();
        let established = Established::placed(&units);
        let lexicons = predecessors.lexicons();
        let spellings = Rc::new(
            unit.text()
                .expect("a program's unit holds its lowering")
                .spellings(&predecessors.text()),
        );
        let reading = Reading {
            declarations: unit.core(),
            kept: None,
            scope: &lexicons,
            syntax: &SYNTAX,
            spellings: Some(&spellings),
            islands: unit.text().map(PreparedText::islands),
            minted: None,
            anchors: &[],
        };
        let owner = Global::Authored(Qualifier::from(["lib", name]));
        let definition = unit
            .core()
            .items
            .iter()
            .flat_map(Item::definitions)
            .find(|definition| definition.name == owner)
            .unwrap_or_else(|| panic!("`{name}` is declared"));

        let print = |term: &curios_core::Term| {
            let term = &written_for_reader(&established, SYNTAX, term);
            let spelling = reading.spelling().for_reader(ReaderPosition {
                owner: Some(owner),
                witnesses: Rc::default(),
                locals: Rc::default(),
            });
            let rename = build_rename(&display_names(term), &spelling);
            let spelling = Rc::new(spelling.with_pretty_names(Rc::new(rename)));
            let printed = term.spelled(&spelling).to_string();
            assert!(
                !spelling.declined(),
                "the translation declines a term of `{name}`, which prints as the compiler holds it:\n{printed}"
            );

            printed
        };

        (print(&definition.type_), print(&definition.body))
    })
}

/// The body alone.
fn body(source: &str, name: &str) -> String {
    shown(source, name).1
}

/// The type alone.
fn type_(source: &str, name: &str) -> String {
    shown(source, name).0
}

#[test]
fn a_call_is_written_with_its_name_as_the_reader_reaches_it() {
    let source = r#"
        use /std/{Nat}
        pub def subject: Nat = Nat/add(1, 2);
    "#;

    assert_eq!(
        shown(source, "subject"),
        ("Nat".into(), "Nat/add(1, 2)".into())
    );
}

#[test]
fn an_operator_is_written_as_the_operator() {
    let source = r#"
        use /std/{Nat}
        pub def subject(n: Nat) -> Nat => n * 2 + 1;
    "#;

    assert_eq!(
        shown(source, "subject"),
        ("(n: Nat) -> Nat".into(), "(n) => n * 2 + 1".into())
    );
}

#[test]
fn an_operator_that_takes_a_bound_is_written_without_its_proof() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        pub def subject(n: Nat, d: Nat, @positive: Holds(0 < d)) -> Nat => n / d + n % d;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(n, d, @positive) => n / d + n % d"
    );
}

#[test]
fn a_function_type_keeps_its_marks_and_its_names() {
    let source = r#"
        use /std/{Nat, List}
        pub def subject: (@A: Type, xs: List(A), Nat) -> List(A) = (@A, xs, _) => xs;
    "#;

    assert_eq!(
        shown(source, "subject"),
        (
            "(@A: Type, xs: List(A), Nat) -> List(A)".into(),
            "(@A, xs, _) => xs".into()
        )
    );
}

#[test]
fn a_tuple_and_its_type_are_written_with_their_labels() {
    let source = r#"
        use /std/{Nat, Bool}
        pub def subject: {count: Nat, done: Bool} = (count = 3, done = true);
    "#;

    assert_eq!(
        shown(source, "subject"),
        ("{count: Nat, done: Bool}".into(), "(3, true)".into())
    );
}

#[test]
fn a_tuples_projection_is_written_by_the_label_its_type_gives_it() {
    let source = r#"
        use /std/{Nat, Bool}
        pub def subject(pair: {count: Nat, done: Bool}) -> Bool => pair.done;
    "#;

    assert_eq!(body(source, "subject"), "(pair) => pair.done");
}

// The projection names its structure, so the field is written by the label its declaration gives it, and the one plain field that has none as `.0`: the hidden field ahead of it takes no position.
#[test]
fn a_structures_projection_is_written_by_its_label_or_its_plain_place() {
    let source = r#"
        use /std/{Nat, Str}
        use /std/Bool/{Holds}
        pub struct Wide: pub Type { a: Nat, @small: Holds(a < 10), b: Str }
        pub struct Lone: pub Type { @size: Nat, Str }
        pub def labelled(wide: Wide) -> Str => wide.b;
        pub def placed(lone: Lone) -> Str => lone.0;
        pub def hidden(wide: Wide) -> Holds(wide.a < 10) => wide.small;
    "#;

    assert_eq!(body(source, "labelled"), "(wide) => wide.b");
    assert_eq!(body(source, "placed"), "(lone) => lone.0");
    assert_eq!(body(source, "hidden"), "(wide) => wide.small");
    assert_eq!(
        type_(source, "hidden"),
        "(wide: Wide) -> Holds(wide.a < 10)"
    );
}

// The proof is the instance of a statement over every `k`, which the procedure that proves a bound from the facts in scope does not take: elaboration would not fill the field again.
#[test]
fn a_structures_literal_is_written_with_its_hidden_field_under_its_mark() {
    let source = r#"
        use /std/{Nat, Str}
        use /std/Bool/{Holds}
        pub struct Wide: pub Type { a: Nat, @small: Holds(a < 10), b: Str }
        pub def subject(n: Nat, below: (k: Nat) -> Holds(k < 10)) -> Wide =>
            Wide { a = n, @small = below(n), b = "x" };
    "#;

    assert_eq!(
        body(source, "subject"),
        "(n, below) => Wide { a = n, @small = below(n), b = \"x\" }"
    );
}

#[test]
fn a_hidden_proof_elaboration_fills_again_is_left_out() {
    let source = r#"
        use /std/{Nat, Str}
        use /std/Bool/{Holds, True}
        pub struct Wide: pub Type { a: Nat, @small: Holds(a < 10), b: Str }
        pub induct Positive: pub Type
        | at(n: Nat, @_: Holds(0 < n))
        end
        pub def below(a: Nat, b: Nat, @_: Holds(a <= b)) -> Nat => a;
        pub def called(n: Nat, @small: Holds(n < 10)) -> Nat => below(n, 10);
        pub def constructed: Positive = Positive/at(3);
        pub def literal: Wide = Wide { a = 3, @small = True/qed(), b = "x" };
    "#;

    assert_eq!(body(source, "called"), "(n, @small) => below(n, 10)");
    assert_eq!(body(source, "constructed"), "Positive/at(3)");
    assert_eq!(body(source, "literal"), "Wide { a = 3, b = \"x\" }");
}

// A hidden member written after the proof keeps the proof's place, as `@_`, so the member is read at its own slot.
#[test]
fn a_proof_left_out_ahead_of_a_written_hidden_member_holds_its_place() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}
        pub def pinned(@_: Holds(0 < 1), @A: Type, value: A) -> A => value;
        pub def subject: Nat = pinned(@_, @Nat, 3);
    "#;

    assert_eq!(body(source, "subject"), "pinned(@_, @Nat, 3)");
}

#[test]
fn a_nominal_type_and_a_constructor_are_written_with_their_marks() {
    let source = r#"
        use /std/{Nat, Option, Eq}
        pub def chosen: Option(Nat) = Option/some(3);
        pub def equal: Eq(@Nat)(3, 3) = Eq/refl(@Nat, @3);
    "#;

    assert_eq!(
        shown(source, "chosen"),
        ("Option(Nat)".into(), "Option/some(@Nat, 3)".into())
    );
    assert_eq!(
        shown(source, "equal"),
        ("Eq(@Nat)(3, 3)".into(), "Eq/refl(@Nat, @3)".into())
    );
}

// The arms stand in the order the family declares its constructors, which is the order elaboration keeps them in whatever order they were written.
#[test]
fn a_match_on_a_constructor_is_written_as_its_patterns() {
    let source = r#"
        use /std/{Nat, Option}
        pub def subject(chosen: Option(Nat)) -> Nat =>
            match chosen
            | some(n) => n + 1
            | none() => 0
            end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(chosen) => match chosen | none() => 0 | some(n) => n + 1 end"
    );
}

// The elaborator writes the match as a function of the equation's right side applied where it stands, so that the arm is typed at the goal with the left side for it. The function states no answer a reader could write, and is none of what the author wrote.
#[test]
fn a_match_on_an_equation_between_two_terms_is_written_as_the_match() {
    let source = r#"
        use /std/{Nat, Eq}
        pub def subject(f: (Nat) -> Nat, g: (Nat) -> Nat, n: Nat, same: Eq()(f(n), g(n))) -> Eq()(f(n) + 1, g(n) + 1) =>
            match same | refl() => Eq/refl() end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(f, g, n, same) => match same | refl(@_) => Eq/refl(@Nat, @f(n) + 1) end"
    );
}

// The goal holds `inside`, which the function binds again at the moved side: no word of the arm names it, so nothing of it is written.
#[test]
fn a_proof_bound_again_beside_an_equation_is_left_to_elaboration() {
    let source = r#"
        use /std/{Nat, Bytes, Eq}
        use /std/Bool/{Holds}
        pub def subject(a: () -> Bytes, b: () -> Bytes, n: Nat, same: Eq()(a(), b()), @inside: Holds(n <= Bytes/length(b()))) -> Eq()(Bytes/slice(b(), 0, n, @inside), Bytes/slice(b(), 0, n, @inside)) =>
            match same | refl() => Eq/refl() end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(a, b, n, same, @inside) => match same | refl(@_) => Eq/refl(@Bytes, @Bytes/slice(a(), 0, n)) end"
    );
}

#[test]
fn a_match_on_a_truth_value_is_written_as_its_two_arms() {
    let source = r#"
        use /std/{Nat, Bool}
        pub def subject(flag: Bool) -> Nat => match flag | true => 1 | false => 0 end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(flag) => match flag | true => 1 | false => 0 end"
    );
}

#[test]
fn a_match_over_a_number_is_written_as_its_two_shapes() {
    let source = r#"
        use /std/{Nat}
        pub def subject(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => p + 2 end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(n) => match n | 0 => 0 | p + 1 => p + 2 end"
    );
}

#[test]
fn a_match_over_a_list_is_written_as_its_two_shapes() {
    let source = r#"
        use /std/{Nat, List}
        pub def subject(xs: List(Nat)) -> Nat => match xs | [] => 0 | [x, ..rest] => x end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(xs) => match xs | [] => 0 | [x, ..rest] => x end"
    );
}

#[test]
fn a_local_binding_is_written_as_a_let() {
    let source = r#"
        use /std/{Nat}
        pub def subject(n: Nat) -> Nat =>
            let twice: Nat = n + n;
            twice * twice;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(n) => let twice: Nat = n + n;\n    twice * twice"
    );
}

#[test]
fn literals_are_written_as_the_grammar_spells_them() {
    let source = r#"
        use /std/{Nat, Str, Char, List, Bytes}
        pub def text: Str = "body";
        pub def letter: Char = 'a';
        pub def quote: Char = '\'';
        pub def line: Char = '\n';
        pub def hidden: Char = '\u{0}';
        pub def items: List(Nat) = [1, 2, 3];
        pub def bytes: Bytes = 0x[0x48, 0x69];
    "#;

    assert_eq!(body(source, "text"), "\"body\"");
    assert_eq!(body(source, "letter"), "'a'");
    assert_eq!(body(source, "quote"), r"'\''");
    assert_eq!(body(source, "line"), r"'\n'");
    assert_eq!(body(source, "hidden"), r"'\u{0}'");
    assert_eq!(body(source, "items"), "[1, 2, 3]");
    assert_eq!(body(source, "bytes"), "0x[0x48, 0x69]");
}

#[test]
fn a_dispatch_by_value_is_written_with_its_fallthrough() {
    let source = r#"
        use /std/{Nat}
        pub def subject(n: Nat) -> Nat => match n | 1 => 10 | 2 => 20 | _ => 0 end;
    "#;

    assert_eq!(
        body(source, "subject"),
        "(n) => match n | 1 => 10 | 2 => 20 | _ => 0 end"
    );
}

// The list's element type is left as `@_`, which the list restores where the call is pasted, holding its place before the result type, which only the lambda's body states and the walk reads no lambda's type to restore.
#[test]
fn a_lambda_handed_to_a_call_is_written_where_it_stands() {
    let source = r#"
        use /std/{Nat, List}
        pub def subject(xs: List(Nat)) -> List(Nat) => List/map(xs, (x) => x + 1);
    "#;

    assert_eq!(
        body(source, "subject"),
        "(xs) => List/map(@_, @Nat, xs, (x) => x + 1)"
    );
}

// A function's witness is written `use Show(A)` in its type and `use _` in its lambda, and the call its body makes leaves the witness to resolution, which finds that binder, and the concept's parameter to unification, which `x` gives it.
#[test]
fn a_witness_binder_is_written_unnamed_and_restored_where_it_is_used() {
    let source = r#"
        use /std/{Str, Show}
        pub def subject(@A: Type, use Show(A), x: A) -> Str => Str/concat(Show/show(x), "!");
    "#;

    assert_eq!(
        shown(source, "subject"),
        (
            "(@A: Type, use Show(A), x: A) -> Str".into(),
            "(@A, use _, x) => Str/concat(Show/show(x), \"!\")".into()
        )
    );
}

// A witness a program names is one resolution would not put back: the table answers `Show(Nat)` with the library's, so the argument is written where the call was handed another, and the parameter before it, which `n` restores, holds its place as `@_`.
#[test]
fn a_witness_resolution_would_not_restore_is_written() {
    let source = r#"
        use /std/{Nat, Str, Show}
        pub def loud: Show(Nat) = Show { show(n) => "n" };
        pub def subject(n: Nat) -> Str => Show/show(@Nat, use loud, n);
    "#;

    assert_eq!(body(source, "subject"), "(n) => Show/show(@_, use loud, n)");
}

// A `use` argument resolution would put back is left to it, as the program left it, and the parameter `n` determines with it.
#[test]
fn a_witness_resolution_restores_is_left_out() {
    let source = r#"
        use /std/{Nat, Str, Show}
        pub def subject(n: Nat) -> Str => Show/show(n);
    "#;

    assert_eq!(body(source, "subject"), "(n) => Show/show(n)");
}
