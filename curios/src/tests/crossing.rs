//! An equation proved from `==`: it is crossed by the laws of that equality, which are asked for by name where none resolve, are of one dictionary and no other, and are waited for where they are not yet known.

use {
    crate::test_support::*,
    curios_common::{DEFECT_LINE, fill},
};

/// The names these programs use, and a type whose `==` reads one of its two fields, so two of its values may be `==` and not one.
const NAMES: &str = r#"
use /std/{Nat, Bool, Eq, Option, print, prove}
use /std/Bool/{Holds, True}
use /std/ops/{Eql}

pub struct Task: pub Type { rank: Nat, id: Nat }
satisfy Eql(Task) { eql(a, b) => a.rank == b.rank }
"#;

/// An equation crossed under a dictionary and its laws, whatever the type.
const CROSSED: &str = "def crossed(@A: Type, use Eql(A), use Eql/Lawful(A), a: A, b: A, h: Holds(a == b)) -> Eq()(a, b) => prove();";

/// A type with an equality and no laws answers `==`, and an equation at it is refused naming the laws it wants, with the equality known to hold or with nothing known: its own, those of a container of it, which rest on them, and those of a type variable under a premise on its equality alone. A type with no equality has no laws to name.
#[test]
fn an_equality_without_laws_answers_and_proves_no_equation() {
    let compared = fill!(
        r#"${NAMES}
        print(Bool/to_str(Task { rank = 1, id = 1 } == Task { rank = 1, id = 2 }))
        "#,
        NAMES,
    );
    assert_eq!(run(&compared), b"true");

    let refused = |binders: &str, at: &str, fact: &str| {
        error(&fill!(
            r#"${NAMES}
            def _proved(${binders}a: ${at}, b: ${at}${fact}) -> Eq()(a, b) => prove();
            print("unreachable")
            "#,
            NAMES,
            binders,
            at,
            fact,
        ))
    };
    for (binders, at) in [
        ("", "Task"),
        ("", "Option(Task)"),
        ("@A: Type, use Eql(A), ", "A"),
    ] {
        for fact in [", h: Holds(a == b)", ""] {
            let report = refused(binders, at, fact);
            assert!(
                report.contains(&fill!("nothing discharged `Eq(@${at})(a, b)`", at))
                    && report.contains(&fill!("wanted: `Eql/Lawful(${at})`", at))
                    && !report.contains(DEFECT_LINE),
                "{report}"
            );
        }
    }

    let report = refused("@A: Type, ", "A", "");
    assert!(
        report.contains("nothing discharged `Eq(@A)(a, b)`") && !report.contains("Lawful"),
        "{report}"
    );
}

/// An equation is crossed by the laws of the equality it is proved through: a type's own, those of a premise beside its dictionary, and laws written of a dictionary and handed with it.
#[test]
fn an_equation_is_crossed_by_the_laws_beside_its_dictionary() {
    let source = fill!(
        r#"${NAMES}
        ${CROSSED}
        struct Point: pub Type { x: Nat, y: Nat }
        satisfy Eql(Point) { .. }
        satisfy Eql/Lawful(Point) { .. }

        def copy: Eql(Nat) = Eql { eql(a, b) => a == b };
        def copied: Eql/Lawful(Nat, use copy) =
            Eql/Lawful { eq(a, b, h) => Eql/Lawful/eq(a, b, h), refl(a) => Eql/Lawful/refl(a) };

        def _own(a: Point, b: Point, h: Holds(a == b)) -> Eq()(a, b) => prove();
        def _asked(a: Point, b: Point, h: Holds(a == b)) -> Eq()(a, b) => crossed(a, b, h);
        def _handed(a: Nat, b: Nat, h: Holds(Eql/eql(@_, use copy, a, b))) -> Eq()(a, b) =>
            crossed(@_, use copy, use copied, a, b, h);

        print("ok")
        "#,
        NAMES,
        CROSSED,
    );

    assert_eq!(run(&source), b"ok");
}

/// Laws are of one dictionary, so they prove nothing of another at its type. One that holds every two naturals equal has none to be found, whether a call leaves them out or asks for them by `use _`, so it makes `0` and `1` one by no route, and laws written of it do not check.
#[test]
fn the_laws_of_one_dictionary_prove_nothing_of_another() {
    let wanted = "wanted: `Eql/Lawful(Nat, use loose)`";
    for (declared, expected) in [
        (
            "def _one: Eq()(0, 1) = crossed(@Nat, use loose, 0, 1, True/qed());",
            wanted,
        ),
        (
            "def _one: Eq()(0, 1) = crossed(@Nat, use loose, use _, 0, 1, True/qed());",
            wanted,
        ),
        (
            "def _laws: Eql/Lawful(Nat, use loose) = Eql/Lawful { eq(a, b, h) => Eq/refl(), refl(a) => True/qed() };",
            "expected: `Eq(@Nat)(a, b)`",
        ),
    ] {
        let report = error(&fill!(
            r#"${NAMES}
            ${CROSSED}
            def loose: Eql(Nat) = Eql { eql(a, b) => true };
            ${declared}
            print("unreachable")
            "#,
            NAMES,
            CROSSED,
            declared,
        ));
        assert!(report.contains(expected), "{declared}\n{report}");
    }
}

/// Where a type's laws are refused themselves, an equation that rests on them reports nothing of its own, at the type and at a container of it, as the law applied by hand does not: it is the refusal's dependent.
#[test]
fn an_equation_over_refused_laws_leaves_the_report_to_them() {
    for (at, proof) in [
        ("Task", "prove()"),
        ("Option(Task)", "prove()"),
        ("Option(Task)", "Eql/Lawful/eq(a, b, h)"),
    ] {
        let report = error(&fill!(
            r#"${NAMES}
            satisfy Eql/Lawful(Task) { .. }
            def _proved(a: ${at}, b: ${at}, h: Holds(a == b)) -> Eq()(a, b) => ${proof};
            print("unreachable")
            "#,
            NAMES,
            at,
            proof,
        ));
        assert!(
            report.contains("`Eql/Lawful` cannot be derived for Task")
                && report.matches("[error]").count() == 1,
            "{report}"
        );
    }
}

/// Laws that are not yet known are waited for: the premise holds the laws of `pick(b)`, which is the dictionary `==` reads where `b` is true and one that holds no two values equal where it is false. Whether `b` is solved before the proof or after it, the equation is crossed where it is true, at the type and at a container of it, and refused naming the laws where it is false.
#[test]
fn an_equation_is_crossed_alike_whenever_its_laws_are_known() {
    let program = |at: &str, value: &str, before: bool| {
        let known = fill!("let _known: Eq()(b, ${value}) = Eq/refl();", value);
        let (ahead, behind) = match before {
            true => (known.as_str(), ""),
            false => ("", known.as_str()),
        };

        // `b` is bound ahead of the call and given by a line of its own, so the lambda is read where it stands: one handed a premise over an argument its call may still give waits for that argument.
        fill!(
            r#"${NAMES}
            def pick(@A: Type, use Eql(A), b: Bool) -> Eql(A) =>
                match b
                | true => Eql { eql(x, y) => x == y }
                | false => Eql { eql(x, y) => false }
                end;
            def held(@b: Bool) -> Bool => b;
            def holding(@A: Type, use Eql(A), b: Bool, body: (use Eql/Lawful(A, use pick(b))) -> Nat) -> Nat => 0;
            def _row(A: Type, use Eql(A), x: ${at}, y: ${at}, h: Holds(x == y)) -> Nat =>
                let b = held();
                ${ahead}
                let answered = holding(@A, b, (use _) => let _p: Eq()(x, y) = prove(); 1);
                ${behind}
                answered;
            print("ok")
            "#,
            NAMES,
            at,
            ahead,
            behind,
        )
    };

    for at in ["A", "Option(A)"] {
        for before in [true, false] {
            assert_eq!(run(&program(at, "true", before)), b"ok");

            let report = error(&program(at, "false", before));
            assert!(
                report.contains(&fill!("wanted: `Eql/Lawful(${at})`", at))
                    && !report.contains(DEFECT_LINE),
                "{report}"
            );
        }
    }
}

/// Laws found with a bound of their own still undecided are not known either. `Tag(k)`'s hold where `k < 10`, at a parameter `k`, so nothing in the equation waits, and the search is made while the one fact that can prove the bound, `k < n`, waits on `n`. Whether `n` is solved before the proof or after it, the equation is crossed where the fact gives the bound, and where it does not, the bound is what is reported.
#[test]
fn laws_found_with_a_bound_undecided_are_waited_for() {
    let program = |value: &str, before: bool| {
        let known = fill!("let _known: Tag(${value}) = tag;", value);
        let (ahead, behind) = match before {
            true => (known.as_str(), ""),
            false => ("", known.as_str()),
        };

        // `n` is what `tag`'s type leaves open until a line writes it, so the proof is asked for where it stands: a lambda handed the fact would wait for `n`.
        fill!(
            r#"${NAMES}
            pub struct Tag(n: Nat): pub Type { mark: Nat }
            satisfy (@n: Nat) -> Eql(Tag(n)) { eql(a, b) => a.mark == b.mark }
            satisfy (@n: Nat, @ok: Holds(n < 10)) -> Eql/Lawful(Tag(n)) {
                eq(a, b, h) =>
                    let refl() = Eql/Lawful/eq(a.mark, b.mark, h);
                    Eq/refl(),
                refl(a) => Eql/Lawful/refl(a.mark),
            }

            def tagged(@n: Nat) -> Tag(n) => Tag { mark = 0 };
            def _row(
                k: Nat,
                x: Tag(k),
                y: Tag(k),
                same: Holds(x == y),
                given: (@n: Nat, tag: Tag(n)) -> {at: Nat, ok: Holds(k < n)},
            ) -> Nat =>
                let tag = tagged();
                ${ahead}
                let h = given(tag);
                let _p: Eq()(x, y) = prove();
                ${behind}
                0;
            print("ok")
            "#,
            NAMES,
            ahead,
            behind,
        )
    };

    for before in [true, false] {
        assert_eq!(run(&program("10", before)), b"ok");

        let report = error(&program("20", before));
        assert!(
            report.contains("the bound `ok` of the witness of `Eql/Lawful` for head `Tag`")
                && report.contains("nothing discharged `Holds(k < 10)`")
                && report.contains("a proof field, `h.ok`: `k < 20`"),
            "{report}"
        );
    }
}

/// A goal written on an equation shows what the search finds of it. The premise holds the laws of `pick(b)`: where they are those of the equality the goal is of, the goal is offered `prove()`, and where they are of another, or of one that a second goal leaves open for good, it names the laws it wants. Laws still undecided are no fault of the compiler's.
#[test]
fn a_goal_on_an_equation_names_the_laws_it_wants() {
    let shown = |value: &str, known: &str| {
        let program = fill!(
            r#"${NAMES}
            def pick(@A: Type, use Eql(A), b: Bool) -> Eql(A) =>
                match b
                | true => Eql { eql(x, y) => x == y }
                | false => Eql { eql(x, y) => false }
                end;
            def holding(
                @A: Type,
                use Eql(A),
                @b: Bool,
                body: (use Eql/Lawful(A, use pick(b))) -> Nat,
                known: Eq()(b, ${value}),
            ) -> Nat => 0;
            def _row(A: Type, use Eql(A), x: A, y: A, h: Holds(x == y)) -> Nat =>
                holding(@A, (use _) => let _p: Eq()(x, y) = ?; 1, ${known});
            print("unreachable")
            "#,
            NAMES,
            value,
            known,
        );

        typecheck(&program).expect_err("a written goal never compiles")
    };

    let offered = shown("true", "Eq/refl()");
    assert!(
        offered.contains("\u{2248} prove()") && !offered.contains("wanted:"),
        "{offered}"
    );
    for (value, known) in [("false", "Eq/refl()"), ("true", "?")] {
        let report = shown(value, known);
        assert!(
            report.contains("wanted: `Eql/Lawful(A)`")
                && !report.contains("\u{2248} prove()")
                && !report.contains(DEFECT_LINE),
            "{report}"
        );
    }
}

/// An equation of a carrier's own `==` is crossed by that equality's laws, which the table holds: a dictionary of `Eql(Nat)` a premise brings into scope is another's, and the comparison the hypothesis states is not of it.
#[test]
fn an_equation_of_a_carriers_own_equality_is_crossed_under_another_dictionary() {
    let source = r#"
        use /std/{Nat, print, prove}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}

        def _alike(use Eql(Nat), i: Nat, n: Nat, h: Holds(Nat/eql(i, n))) -> Holds(Nat/le(i, n)) =>
            prove();

        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

/// A term equal to itself is proved by the laws of its equality, and by a law still being proved only where nothing else proves it. `reflexive` is that law at a tree, and two facts about its parts are the proof there, where the law would answer by itself. A law written by its own at the parts descends, and one that hands itself its own argument is no proof of a law that has none.
#[test]
fn a_law_being_proved_answers_a_term_equal_to_itself_last() {
    let source = |refl: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq, print, prove}
            use /std/Bool/{Holds, True}
            use /std/ops/{Eql}

            induct Tree: pub Type | leaf() | node(Tree, Tree) end
            def same(a: Tree, b: Tree) -> Bool =>
                match a
                | leaf() => match b | leaf() => true | node(_, _) => false end
                | node(l, r) => match b | leaf() => false | node(s, u) => same(l, s) && same(r, u) end
                end;
            satisfy Eql(Tree) { eql = same }
            def reflexive(a: Tree) -> Holds(a == a) =>
                match a
                | leaf() => True/qed()
                | node(l, r) => let p = reflexive(l); let q = reflexive(r); prove()
                end;
            def law(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) =>
                match a
                | leaf() => match b | leaf() => Eq/refl() | node(_, _) => match h end end
                | node(l, r) =>
                    match b
                    | leaf() => match h end
                    | node(s, u) =>
                        let e: Eq()(l, s) = prove();
                        let f: Eq()(r, u) = prove();
                        match e | refl() => match f | refl() => Eq/refl() end end
                    end
                end;
            satisfy Eql/Lawful(Tree) { eq = law, ${refl} }
            print("ok")
            "#,
            refl
        )
    };
    let by_parts = "refl(a) =>
        match a
        | leaf() => True/qed()
        | node(l, r) => Bool/and/both(l == l, r == r, prove(), prove())
        end";
    let by_itself = "refl(a) => match a | leaf() => True/qed() | node(_, _) => prove() end";

    for refl in ["refl = reflexive", by_parts] {
        assert_eq!(run(&source(refl)), b"ok", "{refl}");
    }
    let report = error(&source(by_itself));
    assert!(
        report.contains("no value was found of the type it answers"),
        "{report}"
    );
}

/// A term equal to itself is proved by the one `==` its own comes to: a law of a type that holds one field is proved by the field's, as one of two fields is by each, and by no law still being proved of the very same value. Where the part is not equal to itself, nothing proves it.
#[test]
fn a_law_of_a_type_of_one_field_is_proved_by_the_fields() {
    let source = |field: &str, laws: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Str, Eq, print, prove}
            use /std/Bool/{Holds}
            use /std/ops/{Eql}

            struct Odd: pub Type { n: Nat }
            satisfy Eql(Odd) { eql(_, _) => false }
            induct Held: pub Type | held(${field}) end
            satisfy Eql(Held) { eql(a, b) => match a | held(x) => match b | held(y) => x == y end end }
            def itself(x: ${field}) -> Holds(Held/held(x) == Held/held(x)) => prove();
            ${laws}
            print("ok")
            "#,
            field,
            laws
        )
    };
    let laws = r#"
        struct Wrap: pub Type { one: Str }
        satisfy Eql(Wrap) { eql(a, b) => a.one == b.one }
        satisfy Eql/Lawful(Wrap) {
            eq(a, b, h) => let refl() = Eql/Lawful/eq(a.one, b.one, h); Eq/refl(),
            refl(a) => prove(),
        }
        induct Chain: pub Type | stop() | link(Chain) end
        satisfy Eql(Chain) {
            eql(a, b) =>
                match a
                | stop() => match b | stop() => true | link(_) => false end
                | link(m) => match b | stop() => false | link(n) => m == n end
                end,
        }
        def one(a: Chain, b: Chain, h: Holds(a == b)) -> Eq()(a, b) =>
            match a
            | stop() => match b | stop() => Eq/refl() | link(_) => match h end end
            | link(m) =>
                match b
                | stop() => match h end
                | link(n) => let refl() = one(m, n, h); Eq/refl()
                end
            end;
        satisfy Eql/Lawful(Chain) {
            eq = one,
            refl(a) => match a | stop() => prove() | link(_) => prove() end,
        }"#;

    assert_eq!(run(&source("Str", laws)), b"ok");
    assert_eq!(run(&source("List(Str)", "")), b"ok");
    let report = error(&source("Odd", ""));
    assert!(report.contains("undischarged bound"), "{report}");
}
