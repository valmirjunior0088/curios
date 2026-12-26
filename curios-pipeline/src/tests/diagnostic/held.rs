//! What a report shows of a term: as it is held where its reader can write it — under the names it was written with, its redexes that unfold no name contracted, a text the compiler built as the literal it is — and evaluated where they cannot; and, where two terms part beneath what was written, the pair they part on.

use {
    crate::{
        EntryTail, Judging, Refused, test_support::examine_with_prelude, tests::test_support::*,
    },
    curios_common::fill,
    curios_module::RootSource,
};

/// The report of the one refusal `source` is refused with.
fn refused(source: &str) -> String {
    compile(source).map(|_| ()).unwrap_err()
}

/// A type is shown by the names it was written with: a region by its constant, an alias under a type former as its call.
#[test]
fn a_type_is_shown_by_the_names_it_was_written_with() {
    let region = refused(
        r#"
        use /std/{Nat, Io}

        pub struct Region: Type { at: Nat }
        pub let empty() -> Region => Region { at = 0 };
        pub induct At(r: Region, A: Type): Type
        | at(A)
        end
        pub let f() -> At(empty(), Nat) => 3;

        Io/pure(())
    "#,
    );
    assert!(
        region.contains("expected: `At(empty(), Nat)`"),
        "unexpected report: {region}"
    );

    let former = refused(
        r#"
        use /std/{Nat, Str, List, Io}

        pub let Names() -> Type => List(Str);
        pub let f() -> List(Names()) => 3;

        Io/pure(())
    "#,
    );
    assert!(
        former.contains("expected: `List(Names())`"),
        "unexpected report: {former}"
    );
}

/// Where two types part beneath what was written, a report states the pair they part on and each definition unfolded to reach it, beneath the two as written.
#[test]
fn a_mismatch_beneath_an_alias_states_the_pair_it_parts_on() {
    let report = refused(
        r#"
        use /std/{Nat, Str, List, Io}

        pub let Names() -> Type => List(Str);
        pub let Table() -> Type => List(Names());
        pub let f(t: Table()) -> List(List(Nat)) => t;

        Io/pure(())
    "#,
    );
    assert!(
        report.contains("inferred: `Table()`")
            && report.contains("expected: `List(List(Nat))`")
            && report.contains("`Str` and `Nat` differ, with `Table` and `Names` unfolded"),
        "unexpected report: {report}"
    );
}

/// A definition counts as unfolded beside the pair its unfolding reached: a local one as a declaration does, and not one a step opened only to compare beneath a pair that still calls it.
#[test]
fn a_pair_names_the_definitions_unfolded_to_reach_it() {
    let local = refused(
        r#"
        use /std/{Nat, Str, List, Io}

        pub let f() -> Nat =>
            let Local() -> Type => List(Str);
            let xs: Local() = [];
            xs;

        Io/pure(())
    "#,
    );
    assert!(
        local.contains("`List(Str)` and `Nat` differ, with `Local` unfolded"),
        "unexpected report: {local}"
    );

    let opened = refused(
        r#"
        use /std/{Nat, Eq, Io}

        pub let double(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;
        pub let c(x: Nat) -> Eq()(double(x), x + x) => Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        opened.contains("`double(x)` and `2 * x` differ\n"),
        "unexpected report: {opened}"
    );
}

/// A refusal that reads the shape of a type states the type as written and, where the head it read is a former spelled otherwise, what it reduces to: a call, a projection, a match on a tuple and on constructors, a function and a tuple checked against an alias, and a `!` in a function that answers one. A scrutinee held to a carrier is a mismatch of the type as written, with the pair it parts on.
#[test]
fn a_type_whose_shape_is_refused_is_stated_as_written_and_as_it_reduces() {
    let report = refused(
        r#"
        use /std/{Nat, Str, List, Io}

        pub let Count() -> Type => Nat;
        pub let Names() -> Type => List(Str);
        pub induct Two: pub Type
        | one()
        | two()
        end
        pub let a(n: Count()) -> Nat => n(3);
        pub let b(n: Count()) -> Nat => n.0;
        pub let c(n: Names()) -> Nat => match n | true => 1 | false => 0 end;
        pub let d(n: Names()) -> Nat => match n | (_, _) => 1 end;
        pub let e() -> Names() => (x) => x;
        pub let f() -> Names() => (1, 2);
        pub let g(n: Count()) -> Nat => match n | one() => 1 | two() => 2 end;
        pub let h() -> Count() => let n = Io/pure(1)!; n;

        Io/pure(())
    "#,
    );
    for line in [
        "applied: a term of type `Count()`, which reduces to `Nat` and takes no argument",
        "projected from: a term of type `Count()`, which reduces to `Nat`",
        "inferred: `Names()`",
        "`List(Str)` and `/std/Bool` differ, with `Names` unfolded",
        "scrutinee: `Names()`, which reduces to `List(Str)`",
        "unexpected function\n│  expected: `Names()`, which reduces to `List(Str)`",
        "unexpected tuple\n│  expected: `Names()`, which reduces to `List(Str)`",
        "scrutinee: `Count()`, which reduces to `Nat`",
        "region: `Count()`, which reduces to `Nat`",
    ] {
        assert!(report.contains(line), "no `{line}` in: {report}");
    }

    let witness = refused(
        r#"
        use /std/{Str, Show, Io}

        pub struct Opaque: pub Type { n: Str }
        pub let Hidden() -> Type => Opaque;
        pub let say(x: Hidden()) -> Str => Show/show(x);

        Io/pure(())
    "#,
    );
    assert!(
        witness.contains("wanted: `Show(Hidden())`, which reduces to `Show(Opaque)`"),
        "unexpected report: {witness}"
    );
}

/// A dictionary a `let` names is shown by its name, where it was handed to a `use` member by that name.
#[test]
fn a_dictionary_is_shown_by_the_name_it_was_handed_by() {
    let report = refused(
        r#"
        use /std/{Nat, Bool, Eq, Io}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}

        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        pub let always: Same(Nat) = Same { same(_, _) => true };
        pub let forged: Eq()(0, 1) = Lawful/eq(@Nat, use always, 0, 1, True/qed());

        Io/pure(())
    "#,
    );
    assert!(
        report.contains("wanted: `Lawful(Nat, use always)`"),
        "unexpected report: {report}"
    );
}

/// A motive applied to an arm's case is shown contracted, as the call its reader wrote at that case, and not as the body of the definition it calls.
#[test]
fn a_motive_at_a_case_is_shown_as_the_call_at_that_case() {
    let report = refused(
        r#"
        use /std/{Nat, Bool, Eq, Io}

        pub let f(b: Bool) -> Nat => match b | true => 1 | false => 2 end;
        pub let g(b: Bool) -> Eq()(f(b), 1) => match b | true => Eq/refl() | false => Eq/refl() end;

        Io/pure(())
    "#,
    );
    assert!(
        report.contains("inferred: `Eq(@Nat)(f(false), f(false))`")
            && report.contains("expected: `Eq(@Nat)(f(false), 1)`"),
        "unexpected report: {report}"
    );
}

/// A type elaboration computed is shown as held where its reader can write it, each text the computation built a character at a time shown as the literal it is: a format's type, once an argument has been given, in a goal's scope. Given none, the type reads as it was written.
#[test]
fn a_text_the_compiler_built_is_shown_as_its_literal() {
    let goal = refused(
        r#"
        use /std/{Io, Fmt}

        pub let f() -> Io({}) =>
            let g = Fmt/print("% + %\n")(1);
            ?;

        Io/pure(())
    "#,
    );
    assert!(
        goal.contains(r#"g : Fmt/format_type_with(Io({}), Fmt/Fmt/lit(" + ", Fmt/Fmt/show(Fmt/Fmt/lit("\n", Fmt/Fmt/nil()))))"#),
        "unexpected report: {goal}"
    );

    let written = refused(
        r#"
        use /std/{Nat, Fmt, Io}

        pub let f() -> Nat => Fmt/print("% + %\n");

        Io/pure(())
    "#,
    );
    assert!(
        written.contains(r#"inferred: `Fmt/format_type_with(Io({}), Fmt/parse("% + %\n"))`"#),
        "unexpected report: {written}"
    );
}

/// A type its reader cannot write as it is held is shown evaluated: the codomain of a public alias's body names a declaration private to its module, which a reader outside it writes by no name. The control makes that declaration public, and the type is held. So in a library, and in a program put whole as the soundness board puts one, each driver handing the elaborator what the unit's reader writes.
#[test]
fn a_type_its_reader_cannot_write_is_shown_evaluated() {
    let shown = |hidden: &str| {
        let (_directory, modules) = written_files(
            "unwritable-type",
            &[
                (
                    "lib.crs",
                    "mod inner\n\nuse /std/{Str}\n\npub let y: Str = inner/g(1);\n",
                ),
                (
                    "inner.crs",
                    &fill!(
                        r#"
                        use /std/{Nat}

                        ${hidden} Hidden() -> Type => Nat;
                        pub let F() -> Type => (Nat) -> Hidden();
                        pub let g: F() = (n) => n;
                        "#,
                        hidden,
                    ),
                ),
            ],
        );
        compile_modules(&modules)
            .map(|_| ())
            .expect_err("a natural is no text")
    };

    let private = shown("let");
    assert!(private.contains("inferred: `/std/Nat`"), "{private}");
    let public = shown("pub let");
    assert!(public.contains("inferred: `inner/Hidden()`"), "{public}");

    let put_whole = |hidden: &str| {
        let program = fill!(
            r#"
            mod inner {
                use /std/{Nat}

                ${hidden} Hidden() -> Type => Nat;
                pub let F() -> Type => (Nat) -> Hidden();
                pub let g: F() = (n) => n;
            }
            let y: /std/Str = inner/g(1);
            /std/Io/pure(())
            "#,
            hidden,
        );
        match examine_with_prelude(
            &Judging::default(),
            &entrypoint_of(&program),
            &RootSource::none(),
            EntryTail::Program,
        ) {
            Err(Refused { reported, .. }) => String::from(reported),
            Ok(_) => panic!("a natural is no text"),
        }
    };

    let private = put_whole("let");
    assert!(private.contains("inferred: `/std/Nat`"), "{private}");
    let public = put_whole("pub let");
    assert!(public.contains("inferred: `inner/Hidden()`"), "{public}");
}

/// The report of the mismatch between `function` and the one of its type, `parameters` the binders of both, that answers `0`.
fn against_zero(parameters: &str, body: &str) -> String {
    refused(&fill!(
        r#"
        use /std/{Nat, Bool, Eq, Io, prove}
        use /std/Bool/{Holds, False}

        pub induct Two: Type | none() | one(n: Nat) end
        pub let f() -> Nat =>
            let same: Eq()((${parameters}) => ${body}, (${parameters}) => 0) = Eq/refl();
            0;

        Io/pure(())
    "#,
        parameters = parameters,
        body = body,
    ))
}

/// `report` on one line: its gutter taken off and each run of blanks one space, so what is looked for does not turn on where the printer broke a line.
fn on_one_line(report: &str) -> String {
    report
        .lines()
        .flat_map(|line| line.trim_start_matches(['│', ' ']).split_whitespace())
        .collect::<Vec<_>>()
        .join(" ")
}

/// A case the facts in scope rule out, which the program gave no arm, is shown closed as a program closes one, by the call that asks for the contradiction, and never with the proof the procedure wrote. One the program closed by that call reads alike.
#[test]
fn a_case_the_facts_close_is_shown_by_the_call_that_closes_it() {
    for (parameters, body, shown) in [
        (
            "n: Nat, p: Holds(n < 3)",
            "match n < 5 | true => n end",
            "| false => match prove(@False) end",
        ),
        (
            "n: Nat, p: Holds(n < 2)",
            "match n | 0 => 5 | 1 => 6 end",
            "| _ => match prove(@False) end",
        ),
        (
            "n: Nat, p: Holds(n < 2)",
            "match n | 0 => 5 | 1 => 6 | _ => match prove(@False) end end",
            "| _ => match prove(@False) end",
        ),
        (
            "n: Nat, p: Holds(0 < n)",
            "match n | k + 1 => k end",
            "| 0 => match prove(@False) end",
        ),
        (
            "g: (Nat) -> Nat, n: Nat, e: Eq()(g(n), g(n) + 1)",
            "match e end",
            "| refl(@_) => match prove(@False) end",
        ),
        (
            "n: Nat, p: Holds(n < 3)",
            "match n < 5 | true => n | false => 1 end",
            "| false => 1",
        ),
    ] {
        let report = on_one_line(&against_zero(parameters, body));
        assert!(
            report.contains(shown)
                && !report.contains("linear")
                && !report.contains("as the compiler holds it"),
            "unexpected report of `{body}`: {report}"
        );
    }
}

/// A hidden argument the scrutinee's type at its case decides is left out of a call in an arm, as the program left it out, whether the family's index is a variable or a call.
#[test]
fn an_arm_leaves_out_what_its_scrutinees_case_decides() {
    for index in ["n", "f(n)"] {
        let report = on_one_line(&refused(&fill!(
            r#"
            use /std/{Nat, Eq, Io}

            pub induct Vect: (Nat) -> Type | nil(): (0) | cons(k: Nat, r: Vect(k)): (k + 1) end
            pub let size(@n: Nat, v: Vect(n)) -> Nat => n;
            pub let t(f: (Nat) -> Nat, n: Nat, v: Vect(${index})) -> Nat =>
                let same: Eq()(match v | nil() => 0 | cons(k, r) => size(v) end, 7) = Eq/refl();
                0;

            Io/pure(())
        "#,
            index = index,
        )));
        assert!(
            report.contains("=> size(v)") && !report.contains("size(@"),
            "unexpected report at `Vect({index})`: {report}"
        );
    }
}
