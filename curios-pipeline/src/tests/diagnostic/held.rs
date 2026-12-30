//! What a report shows of a term: as it is held where its reader can write it — under the names it was written with, its redexes that unfold no name contracted, a text the compiler built as the literal it is — and evaluated where they cannot; and, where two terms part beneath what was written, the pair they part on.

use {
    crate::{
        EntryTail, Judging, Refused, test_support::examine_with_prelude, tests::test_support::*,
    },
    curios_common::fill,
    curios_surface::RootSource,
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
        pub def empty() -> Region => Region { at = 0 };
        pub induct At(r: Region, A: Type): Type
        | at(A)
        end
        pub def f() -> At(empty(), Nat) => 3;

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

        pub def Names() -> Type => List(Str);
        pub def f() -> List(Names()) => 3;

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

        pub def Names() -> Type => List(Str);
        pub def Table() -> Type => List(Names());
        pub def f(t: Table()) -> List(List(Nat)) => t;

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

        pub def f() -> Nat =>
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

        pub def double(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => double(p) + 2 end;
        pub def c(x: Nat) -> Eq()(double(x), x + x) => Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        opened.contains("`double(x)` and `x + x` differ\n"),
        "unexpected report: {opened}"
    );
}

/// A refusal that reads the shape of a type states the type as written and, where the head it read is a former spelled otherwise, what it reduces to: a call, a projection, a match on a tuple and on constructors, a function and a tuple checked against an alias, and a `!` in a function that answers one. A scrutinee held to a carrier is a mismatch of the type as written, with the pair it parts on.
#[test]
fn a_type_whose_shape_is_refused_is_stated_as_written_and_as_it_reduces() {
    let report = refused(
        r#"
        use /std/{Nat, Str, List, Io}

        pub def Count() -> Type => Nat;
        pub def Names() -> Type => List(Str);
        pub induct Two: pub Type
        | one()
        | two()
        end
        pub def a(n: Count()) -> Nat => n(3);
        pub def b(n: Count()) -> Nat => n.0;
        pub def c(n: Names()) -> Nat => match n | true => 1 | false => 0 end;
        pub def d(n: Names()) -> Nat => match n | (_, _) => 1 end;
        pub def e() -> Names() => (x) => x;
        pub def f() -> Names() => (1, 2);
        pub def g(n: Count()) -> Nat => match n | one() => 1 | two() => 2 end;
        pub def h() -> Count() => let n = Io/pure(1)!; n;

        Io/pure(())
    "#,
    );
    for line in [
        "applied: a term of type `Count()`\n│  it reduces to `Nat`\n│  a value of that type takes no argument",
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
        pub def Hidden() -> Type => Opaque;
        pub def say(x: Hidden()) -> Str => Show/show(x);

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
        pub def always: Same(Nat) = Same { same(_, _) => true };
        pub def forged: Eq()(0, 1) = Lawful/eq(@Nat, use always, 0, 1, True/qed());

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

        pub def f(b: Bool) -> Nat => match b | true => 1 | false => 2 end;
        pub def g(b: Bool) -> Eq()(f(b), 1) => match b | true => Eq/refl() | false => Eq/refl() end;

        Io/pure(())
    "#,
    );
    assert!(
        report.contains("inferred: `Eq(@Nat)(f(false), f(false))`")
            && report.contains("expected: `Eq(@Nat)(f(false), 1)`"),
        "unexpected report: {report}"
    );
}

/// A redex is shown as it is held where contracting it would put an argument that holds a `match` in two places, so a nest of them says each level once, whether or not the call around each takes a hidden argument. Beneath it, one whose argument holds none is contracted, and one that uses its argument once is contracted at every level.
#[test]
fn a_redex_that_would_copy_a_match_is_shown_as_it_is_held() {
    let spaceless = |text: &str| text.split_whitespace().collect::<String>();
    for call in ["same", "w"] {
        let shown = |other: &str| {
            let chosen = |by: &str, held: String| {
                format!(
                    "{call}(((t: Nat) => match {by} | true => t | false => {other} end)({held}))"
                )
            };
            spaceless(&on_one_line(&refused(&fill!(
                r#"
                use /std/{Nat, Bool, Eq, Io}

                pub def same(@A: Type, a: A) -> A => a;
                pub def w(a: Nat) -> Nat => a;
                pub def p(b: Bool, c: Bool, n: Nat) -> Eq()(${nested}, 0) => Eq/refl();

                Io/pure(())
            "#,
                nested = chosen("b", chosen("c", format!("{call}(n)"))),
            ))))
        };

        let twice = shown("t");
        let first = format!("{call}(match c | true => {call}(n) | false => {call}(n) end)");
        let stands = format!("{call}(((t: Nat) => match b | true => t | false => t end)({first}))");
        assert!(twice.contains(&spaceless(&stands)), "{twice}");

        let once = shown("0");
        let first = format!("{call}(match c | true => {call}(n) | false => 0 end)");
        let second = format!("{call}(match b | true => {first} | false => 0 end)");
        assert!(once.contains(&spaceless(&second)), "{once}");
    }
}

/// A side of a comparison is read by what its head comes to, a redex the report leaves standing there included: the definition the redex's body calls is unfolded on the way to the pair, and is named.
#[test]
fn a_side_is_read_through_a_redex_that_stands() {
    let report = on_one_line(&refused(
        r#"
        use /std/{Nat, Bool, Eq, Io}

        pub def f(_: Nat, _: Nat) -> Nat => 7;
        pub def p(b: Bool, n: Nat) -> Eq()(((t: Nat) => f(t, t))(match b | true => n | false => 0 end), 0) =>
            Eq/refl();

        Io/pure(())
    "#,
    ));
    assert!(
        report.contains("`7` and `0` differ, with `f` unfolded"),
        "unexpected report: {report}"
    );
}

/// A type elaboration computed is shown as held where its reader can write it, each text the computation built a character at a time shown as the literal it is: a format's type, once an argument has been given, in a goal's scope. Given none, the type reads as it was written.
#[test]
fn a_text_the_compiler_built_is_shown_as_its_literal() {
    let goal = refused(
        r#"
        use /std/{Io, Fmt}

        pub def f() -> Io({}) =>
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

        pub def f() -> Nat => Fmt/print("% + %\n");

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
                    "mod inner\n\nuse /std/{Str}\n\npub def y: Str = inner/g(1);\n",
                ),
                (
                    "inner.crs",
                    &fill!(
                        r#"
                        use /std/{Nat}

                        ${hidden} Hidden() -> Type => Nat;
                        pub def F() -> Type => match 0 | 0 => (Nat) -> Hidden() | _ => Nat end;
                        pub def g: F() = (n) => n;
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

    let private = shown("def");
    assert!(private.contains("inferred: `/std/Nat`"), "{private}");
    let public = shown("pub def");
    assert!(public.contains("inferred: `inner/Hidden()`"), "{public}");

    let put_whole = |hidden: &str| {
        let program = fill!(
            r#"
            mod inner {
                use /std/{Nat}

                ${hidden} Hidden() -> Type => Nat;
                pub def F() -> Type => match 0 | 0 => (Nat) -> Hidden() | _ => Nat end;
                pub def g: F() = (n) => n;
            }
            def y: /std/Str = inner/g(1);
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

    let private = put_whole("def");
    assert!(private.contains("inferred: `/std/Nat`"), "{private}");
    let public = put_whole("pub def");
    assert!(public.contains("inferred: `inner/Hidden()`"), "{public}");
}

/// The report of what is refused over the module `spans`, whose `Span` is closed outside it: `inside` stands within the module and `outside` beyond it.
fn over_spans(inside: &str, outside: &str) -> String {
    on_one_line(&refused(&fill!(
        r#"
        mod spans {
            use /std/{Nat, List}

            pub struct Span: Type { nanos: Nat }
            pub def of(n: Nat) -> Span => Span { nanos = n };
            pub def sum(a: Span, b: Span) -> Span => Span { nanos = a.nanos + b.nanos };
            pub def total(xs: List(Nat)) -> Span => Span { nanos = List/length(xs) };
            pub def length(s: Span) -> Nat => s.nanos;

            pub induct Apart: (Span, Span) -> pub Prop end
            pub induct Long: (Nat) -> pub Prop end
            pub def Same(a: Span, b: Span) -> Prop => Apart(a, b);
            pub def Short(s: Span) -> Prop => Long(length(s) + 1);
            pub def same(a: Span, b: Span, @_: Same(a, b)) -> Nat => 0;
            pub def short(s: Span, @_: Short(s)) -> Nat => 0;

            pub induct Both: (Span, Span) -> Type
            | both(a: Span, b: Span): (a, b)
            end
            pub def make(a: Span) -> Both(a, Span { nanos = 1 }) => Both/both(a, Span { nanos = 1 });
            def Twice(s: Span) -> Type => Both(s, s);
            pub def Made() -> Type => match 0 | 0 => (s: Span) -> Twice(s) | _ => Nat end;
            pub def made: Made() = (s) => Both/both(s, s);
            ${inside}
        }

        use /std/{Nat, Io}
        ${outside}

        Io/pure(())
    "#,
        inside,
        outside,
    )))
}

/// A call stands as it is held, in what a bound comes to, where its value is not its reader's to write: a value of a representation closed to them, whether the call is closed or over a parameter, and a sum over a field read off one, each beside what the compiler holds, which alone says that three is not four. Within the module the representation is open to, the same bound is told by the value, and nothing stands beside it.
#[test]
fn a_call_stands_where_its_value_is_closed_to_the_reader() {
    for (parameters, first, sum) in [("", "1", "3"), ("n: Nat", "n", "n + 2")] {
        let call = format!("spans/sum(spans/of({first}), spans/of(2)), spans/of(4)");
        let report = over_spans(
            "",
            &format!("pub def f({parameters}) -> Nat => spans/same({call});"),
        );
        assert!(
            report.contains(&format!("which reduces to `spans/Apart({call})`"))
                && report.contains(&format!(
                    "what the compiler computes it to, which no program writes here: `spans/Apart(spans/Span {{ nanos = {sum} }}, spans/Span {{ nanos = 4 }})`"
                )),
            "{report}"
        );
    }

    let read = over_spans("", "pub def f(s: spans/Span) -> Nat => spans/short(s);");
    assert!(
        read.contains("which reduces to `spans/Long(spans/length(s) + 1)`")
            && read.contains(
                "what the compiler computes it to, which no program writes here: `spans/Long(s.nanos + 1)`"
            ),
        "{read}"
    );

    let open = over_spans("pub def f() -> Nat => same(sum(of(1), of(2)), of(4));", "");
    assert!(
        open.contains("which reduces to `Apart(Span { nanos = 3 }, Span { nanos = 4 })`")
            && !open.contains("what the compiler computes it to"),
        "{open}"
    );
}

/// A call stands where what it comes to is a call of a declaration its reader reaches by no name, whether that one is of the recursion the bound is written in, whose members elaborate under locals, or is a recursion of its own; and the report says once that no program writes what the compiler holds. The control makes the declaration public, and the bound is told by it.
#[test]
fn a_call_stands_where_what_it_comes_to_is_out_of_reach() {
    for back in ["/f(k)", "h(k)"] {
        let report = |visibility: &str| {
            on_one_line(&refused(&fill!(
                r#"
                use /std/{Nat, Io}

                pub induct Long: (Nat) -> pub Prop end
                pub def Short(n: Nat) -> Prop => Long(n);
                pub def short(n: Nat, @_: Short(n)) -> Nat => 0;
                pub mod m {
                    ${visibility}def h(n: /std/Nat) -> /std/Nat => match n | 0 => 0 | k + 1 => ${back} end;
                    pub def g(n: /std/Nat) -> /std/Nat => h(n);
                }
                pub def f(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => short(m/g(k)) end;

                Io/pure(())
            "#,
                visibility,
                back,
            )))
        };

        let private = report("");
        assert!(
            private.contains("which reduces to `Long(m/g(k))`")
                && private.contains(
                    "what the compiler computes it to, which no program writes here: `Long(/m/h(k))`"
                )
                && !private.contains("a term above is shown"),
            "{private}"
        );
        let public = report("pub ");
        assert!(
            public.contains("which reduces to `Long(m/h(k))`")
                && !public.contains("what the compiler computes it to"),
            "{public}"
        );
    }
}

/// A call that stands keeps the arguments its reader wrote, which may come to values of any size: a list of two thousand zeros is told by the call that makes it.
#[test]
fn a_call_that_stands_keeps_the_arguments_its_reader_wrote() {
    let report = over_spans(
        "",
        "pub def f() -> Nat => spans/same(spans/total(/std/List/replicate(2000, 0)), spans/of(4));",
    );
    let (_, told) = report
        .split_once("which reduces to `")
        .expect("the report says what the bound comes to");
    assert!(
        told.starts_with("spans/Apart(spans/total(/std/List/replicate(")
            && told.contains(
                "what the compiler computes it to, which no program writes here: `spans/Apart(spans/Span { nanos = 2000 }, spans/Span { nanos = 4 })`"
            )
            && !told.contains("[0, 0"),
        "{report}"
    );
}

/// What a claim comes to is told only within the width a source line is quoted within: a call of a recursion of the library's own opens to more, which its reader neither wrote nor can write, and the report goes on to what is not proved.
#[test]
fn what_a_claim_comes_to_is_told_only_where_it_is_short() {
    let report = on_one_line(&refused(
        r#"
        use /std/{Nat, Eq, Io, prove}

        concept Merge(A: Type): Type {
            merge(A, A) -> A,
            assoc(a: A, b: A, c: A) -> Eq()(merge(merge(a, b), c), merge(a, merge(b, c))),
        }
        struct Most: Type { Nat }
        satisfy Merge(Most) {
            merge(a, b) => Most { Nat/gcd(a.0, b.0) },
            assoc(a, b, c) => prove(),
        }

        Io/pure(())
    "#,
    ));

    assert!(
        report.contains("nothing discharged `Eq(@Most)(Most { Nat/gcd(Nat/gcd(a.0, b.0), c.0) }")
            && report.contains("not proved: `Eq(@Nat)(Nat/gcd(Nat/gcd(a.0, b.0), c.0)")
            && !report.contains("what the compiler computes it to")
            && !report.contains("descend"),
        "{report}"
    );
}

/// A call stands only in a term its reader then writes, in a mismatch's side as in what a bound comes to: beside a literal of a closed representation it would make no program of the side, which is shown by its values throughout, the calls being stated where the comparison parted. Where every value is a call's, the side is told by the calls.
#[test]
fn a_call_stands_only_in_a_term_its_reader_then_writes() {
    let beside_a_literal = over_spans(
        "",
        "pub def f() -> spans/Both(spans/of(4), spans/of(1)) => spans/make(spans/sum(spans/of(1), spans/of(2)));",
    );
    assert!(
        beside_a_literal
            .contains("inferred: `spans/Both(spans/Span { nanos = 3 }, spans/Span { nanos = 1 })`")
            && beside_a_literal
                .contains("`spans/sum(spans/of(1), spans/of(2))` and `spans/of(4)` differ"),
        "{beside_a_literal}"
    );

    let of_calls = over_spans("", "pub def f() -> Nat => spans/made(spans/of(1));");
    assert!(
        of_calls.contains("inferred: `spans/Both(spans/of(1), spans/of(1))`"),
        "{of_calls}"
    );
}

/// The report of the mismatch between `function` and the one of its type, `parameters` the binders of both, that answers `0`.
fn against_zero(parameters: &str, body: &str) -> String {
    refused(&fill!(
        r#"
        use /std/{Nat, Bool, Eq, Io, prove}
        use /std/Bool/{Holds, False}

        pub induct Two: Type | none() | one(n: Nat) end
        pub def f() -> Nat =>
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
                && !report.contains("in the compiler's form"),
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
            pub def size(@n: Nat, v: Vect(n)) -> Nat => n;
            pub def t(f: (Nat) -> Nat, n: Nat, v: Vect(${index})) -> Nat =>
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

/// A method's call has one group, for its concept's parameters and its own, so a method that takes nothing is written as called by that group alone.
#[test]
fn a_method_that_takes_nothing_is_written_as_called_once() {
    let report = refused(
        r#"
        use /std/{Eq, Io}

        concept Zero(A: Type): pub Type { zero() -> A }
        def _f(@A: Type, use Zero(A), x: A) -> Eq()(Zero/zero(@A), x) => Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        report.contains("Zero/zero(@A)") && !report.contains("Zero/zero(@A)()"),
        "unexpected report: {report}"
    );
}
