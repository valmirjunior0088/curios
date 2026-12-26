//! What is folded back to the operator a reader writes: an abstract witness, an intrinsic and the proof it holds, and a call that unfolds to an operation no reader writes.

use {
    crate::{
        EntryTail, Judging, Refused, test_support::examine_with_prelude, tests::test_support::*,
    },
    curios_common::fill,
    curios_module::RootSource,
};

/// The report of the one mismatch `source` is refused with.
fn refused(source: &str) -> String {
    compile(source).map(|_| ()).unwrap_err()
}

/// A statement `Flt/rounded/add` makes at its rounding: its dispatch reaches an addition `/sys` declares at a path no program writes.
const ROUNDED: &str = r#"
    use /std/{Flt}
    use /std/Flt/{Rounding}

    pub induct Odd: (Flt) -> pub Prop end
    pub let Rounded(a: Flt, b: Flt) -> Prop => Odd(Flt/rounded/add(Rounding/toward_zero(), a, b));
    pub let rounded(a: Flt, b: Flt, @_: Rounded(a, b)) -> Flt => a;
    pub let f(a: Flt, b: Flt) -> Flt => rounded(a, b);
"#;

#[test]
fn an_abstract_witness_folds_back_to_its_operator() {
    // Under a `use Add(A)` parameter the projection is stuck on a witness that is a *binder*, so no amount of reduction reaches the operator: the fold must resolve it through the concept the binder's declared type names, or the report spells `a + a` as `(#6561).0(a, a)`.
    let source = r#"
        use /std/ops/{Add}
        use /std/{Nat, Eq}
        let bad(@A : Type, use Add(A), a : A) -> Eq()(a + a, a + a) => ?;
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("└─ [goal]"), "unexpected error: {error}");
    assert!(error.contains("a + a"), "operator not folded: {error}");
    assert!(
        !error.contains(").0("),
        "witness projection leaked: {error}"
    );
}

#[test]
fn an_abstract_witness_folds_back_in_a_mismatch_too() {
    // The mismatch path denoises by normalizing, which suffices only while the operand type is concrete. The abstract case needs the same structural fold the goal path runs.
    let source = r#"
        use /std/ops/{Add}
        use /std/{Nat, Eq}
        let bad(@A : Type, use Add(A), a : A) -> Eq()(a + a, a) => Eq/refl();
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(error.contains("type mismatch"), "unexpected error: {error}");
    assert!(error.contains("a + a"), "operator not folded: {error}");
    assert!(
        !error.contains(").0("),
        "witness projection leaked: {error}"
    );
}

/// A step into a function is said by the operation its body holds, the proof of its bound left out where a hypothesis in scope proves it again: a quotient by its operator, and a read by its call.
#[test]
fn a_step_into_a_function_is_said_by_the_bounded_operation_it_holds() {
    let divided = refused(
        r#"
        use /std/{Eq, Nat, Io}

        let part(n: Nat, d: Nat, @h: Nat/NonZero(d)) -> Nat => n / d;
        let wrong(n: Nat, d: Nat, @h: Nat/NonZero(d)) -> Eq()(part(n, d), 7) => Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        divided.contains("`n / d` and `7` differ, with `part` unfolded"),
        "unexpected report: {divided}"
    );

    let read = refused(
        r#"
        use /std/{Eq, List, Nat, Io}
        use /std/Bool/{Holds}

        let head(xs: List(Nat), @h: Holds(0 < List/length(xs))) -> Nat => List/get(xs, 0);
        let wrong(xs: List(Nat), @h: Holds(0 < List/length(xs))) -> Eq()(head(xs), 7) => Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        read.contains("`List/get(@Nat, xs, 0)` and `7` differ, with `head` unfolded"),
        "unexpected report: {read}"
    );
}

/// A report writes a call that holds the proof of its bound as its reader must write it. Where nothing proves the proof again where the reader stands, the pair a comparison parts on states it, after the operands the call takes.
#[test]
fn an_intrinsic_keeps_the_proof_its_reader_cannot_prove_again() {
    let divided = refused(
        r#"
        use /std/{Nat, Eq, Io}

        pub let quot(n: Nat, d: Nat, @ok: Nat/NonZero(d)) -> Nat =>
            n / d;

        pub let claim(g: (Nat) -> Nat, h: (m: Nat) -> Nat/NonZero(g(m)), n: Nat, m: Nat) -> Eq()(quot(n, g(m), @h(m)), 7) =>
            Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        divided.contains("expected: `Eq(@Nat)(quot(n, g(m), @h(m)), 7)`")
            && divided.contains("`Nat/div(n, g(m), @h(m))` and `7` differ, with `quot` unfolded"),
        "unexpected report: {divided}"
    );

    let narrowed = refused(
        r#"
        use /std/{Nat, Byte, Bool, Eq, Io}

        pub let narrow(n: Nat, @ok: Bool/Holds(n < 256)) -> Byte =>
            Byte/of_nat(n);

        pub let claim(g: (Nat) -> Nat, h: (m: Nat) -> Bool/Holds(g(m) < 256), m: Nat) -> Eq()(narrow(g(m), @h(m)), Byte/of_nat(7)) =>
            Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        narrowed.contains("expected: `Eq(@Byte)(narrow(g(m), @h(m)), Byte/of_nat(7))`")
            && narrowed
                .contains("`Byte/of_nat(g(m), @h(m))` and `0x07` differ, with `narrow` unfolded"),
        "unexpected report: {narrowed}"
    );
}

/// One call a report holds at two places is written at each by the facts there: under a binder or a `let` that states its bound the proof is left out, and beside it, where nothing proves the bound again, it is stated, whichever place is written first.
#[test]
fn a_call_held_at_two_places_states_its_proof_where_nothing_proves_it() {
    for (pair, zeros, shown) in [
        (
            "((p: Nat/NonZero(g(m))) => t, t)",
            "((p: Nat/NonZero(g(m))) => 0, 0)",
            ["=> w(quot(n, g(m))), ", ", w(quot(n, g(m), @h(m))))"],
        ),
        (
            "(t, (p: Nat/NonZero(g(m))) => t)",
            "(0, (p: Nat/NonZero(g(m))) => 0)",
            ["(w(quot(n, g(m), @h(m))), ", "=> w(quot(n, g(m))))"],
        ),
        (
            "((q: Nat) => let p: Nat/NonZero(g(m)) = h(m); t, t)",
            "((q: Nat) => 0, 0)",
            ["w(quot(n, g(m)))", ", w(quot(n, g(m), @h(m))))"],
        ),
    ] {
        let report = refused(&fill!(
            r#"
            use /std/{Nat, Eq, Io}

            pub let quot(n: Nat, d: Nat, @ok: Nat/NonZero(d)) -> Nat =>
                n / d;

            pub let f(g: (Nat) -> Nat, h: (m: Nat) -> Nat/NonZero(g(m)), w: (Nat) -> Nat, n: Nat, m: Nat) -> Nat =>
                let same: Eq()(((t: Nat) => ${pair})(w(quot(n, g(m), @h(m)))), ${zeros}) = Eq/refl();
                0;

            Io/pure(())
        "#,
            pair,
            zeros,
        ));
        assert!(
            shown.iter().all(|shown| report.contains(shown)),
            "unexpected report of `{pair}`: {report}"
        );
    }
}

/// What a record held by a `let` states is read through its value, so two of one type that hold different values state different facts: a proof one of them gives is stated under the other.
#[test]
fn a_call_under_two_records_of_one_type_states_the_proof_their_values_do_not_give() {
    let three = "let v: {k: Nat, ok: Holds(k < g(m))} = (k = 3, ok = h(m)); ";
    let zero = "let v: {k: Nat, ok: Holds(k < g(m))} = (k = 0, ok = h0(m)); ";
    let both = "let v: {k: Nat, ok: Holds(k < g(m))} = (k = 0, ok = h0(m)); let u: {k: Nat, ok: Holds(k < g(m))} = (k = 3, ok = h(m)); ";

    for (first, second, stated) in [
        (three, zero, [false, true]),
        (zero, three, [true, false]),
        (three, three, [false, false]),
        (zero, both, [true, false]),
    ] {
        let report = refused(&fill!(
            r#"
            use /std/{Nat, Eq, Io}
            use /std/Bool/{Holds}

            pub let less(a: Nat, b: Nat, @ok: Holds(a < b)) -> Nat =>
                b - a;

            pub let f(g: (Nat) -> Nat, h: (m: Nat) -> Holds(3 < g(m)), h0: (m: Nat) -> Holds(0 < g(m)), w: (Nat) -> Nat, m: Nat) -> Nat =>
                let same: Eq()(((t: Nat) => ((q: Nat) => ${first}t, (q: Nat) => ${second}t))(w(less(3, g(m), @h(m)))), ((q: Nat) => 0, (q: Nat) => 0)) = Eq/refl();
                0;

            Io/pure(())
        "#,
            first,
            second,
        ));
        let calls = report
            .match_indices("w(less(3, g(m)")
            .take(2)
            .map(|(at, call)| report[at + call.len()..].starts_with(", @h(m)"))
            .collect::<Vec<_>>();
        assert_eq!(calls, stated, "`{first}` beside `{second}`: {report}");
    }
}

/// Where the bound is a fact in the reader's scope, elaboration proves it again there, so the report writes the division by its operator and the narrowing by its bare call, as a program does.
#[test]
fn an_intrinsic_leaves_out_the_proof_its_reader_proves_again() {
    let divided = refused(
        r#"
        use /std/{Nat, Bool, Eq, Io}

        pub let claim(n: Nat, d: Nat, @positive: Bool/Holds(0 < d)) -> Eq()(n / d, 7) =>
            Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        divided.contains("expected: `Eq(@Nat)(n / d, 7)`"),
        "unexpected report: {divided}"
    );

    let narrowed = refused(
        r#"
        use /std/{Nat, Byte, Bool, Eq, Io}

        pub let claim(n: Nat, @small: Bool/Holds(n < 256)) -> Eq()(Byte/of_nat(n), Byte/of_nat(7)) =>
            Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        narrowed.contains("expected: `Eq(@Byte)(Byte/of_nat(n), Byte/of_nat(7))`"),
        "unexpected report: {narrowed}"
    );
}

/// A proof elaboration never found is a place the program left to it, as the operator does: the report writes the division as it was written, beside the line that says what was never solved.
#[test]
fn an_intrinsic_whose_proof_was_never_found_is_written_as_its_operator() {
    let open = refused(
        r#"
        use /std/{Nat, Eq, Io}

        pub let claim(a: Nat, b: Nat) -> Eq()(a / b, 7) =>
            Eq/refl();

        Io/pure(())
    "#,
    );
    assert!(
        open.contains("and: `a / b`")
            && open.contains("never solved: the implicit argument of the `/` operator"),
        "unexpected report: {open}"
    );
}

/// Every operation that holds the proof of its bound, each in a statement whose scope proves the bound through `h` alone, over an operand `g` makes: the side its mismatch prints states the proof, and reads back as a statement over the same parameters. The division written by its operator there, as a report that drops the proof prints it, is refused.
#[test]
fn every_intrinsic_holding_a_proof_reads_back_with_it() {
    const IMPORTS: &str = "use /std/{Nat, Int, Flt, Byte, Bytes, List, Bool, Eq, Io}";
    const DIVISOR: &str =
        "g: (Nat) -> Nat, h: (m: Nat) -> Bool/Holds(g(m) != 0), n: Nat, m: Nat, z: Nat";
    const FINITE: &str = "g: (Nat) -> Flt, h: (m: Nat) -> Bool/Holds(Flt/lt(-inf.0, g(m)) && Flt/lt(g(m), +inf.0)), m: Nat";
    // A statement's parameters, and the operation as a program writes it over them.
    let cases = [
        (DIVISOR.to_string(), "Nat/div(n, g(m), @h(m))"),
        (DIVISOR.to_string(), "Nat/rem(n, g(m), @h(m))"),
        (
            "g: (Nat) -> Int, h: (m: Nat) -> Bool/Holds(g(m) != +0), n: Int, m: Nat, z: Int".to_string(),
            "Int/div(n, g(m), @h(m))",
        ),
        (
            "g: (Nat) -> Int, h: (m: Nat) -> Bool/Holds(g(m) != +0), n: Int, m: Nat, z: Nat".to_string(),
            "Int/rem(n, g(m), @h(m))",
        ),
        // The remainder widened, which `%` at `Int` is.
        (
            "g: (Nat) -> Int, h: (m: Nat) -> Bool/Holds(g(m) != +0), n: Int, m: Nat, z: Int".to_string(),
            "Int/of_nat(Int/rem(n, g(m), @h(m)))",
        ),
        (
            "g: (Nat) -> Nat, h: (m: Nat) -> Bool/Holds(g(m) < 256), m: Nat, z: Byte".to_string(),
            "Byte/of_nat(g(m), @h(m))",
        ),
        (
            "g: (Nat) -> Int, h: (m: Nat) -> Bool/Holds(+0 <= g(m)), m: Nat, z: Nat".to_string(),
            "Int/to_nat(g(m), @h(m))",
        ),
        (
            "g: (Nat) -> Flt, h: (m: Nat) -> Bool/Holds(Flt/le(+0.0, g(m)) && Flt/lt(g(m), +inf.0)), m: Nat, z: Nat".to_string(),
            "Flt/to_nat(g(m), @h(m))",
        ),
        (format!("{FINITE}, z: Int"), "Flt/to_int(g(m), @h(m))"),
        (format!("{FINITE}, z: Int"), "Flt/mantissa(g(m), @h(m))"),
        (format!("{FINITE}, z: Int"), "Flt/exponent(g(m), @h(m))"),
        (
            "g: (Nat) -> Bytes, h: (m: Nat) -> Bool/Holds(Bytes/length(g(m)) == 8), m: Nat, z: Flt".to_string(),
            "Flt/of_le_bytes(g(m), @h(m))",
        ),
        (
            "g: (Nat) -> Bytes, h: (m: Nat) -> Bool/Holds(m < Bytes/length(g(m))), m: Nat, z: Byte".to_string(),
            "Bytes/get(g(m), m, @h(m))",
        ),
        (
            "g: (Nat) -> Bytes, h: (m: Nat) -> Bool/Holds(m + m <= Bytes/length(g(m))), m: Nat, z: Bytes".to_string(),
            "Bytes/slice(g(m), m, m, @h(m))",
        ),
        (
            "g: (Nat) -> List(Nat), h: (m: Nat) -> Bool/Holds(m < List/length(g(m))), m: Nat, z: Nat".to_string(),
            "List/get(g(m), m, @h(m))",
        ),
        (
            "g: (Nat) -> List(Nat), h: (m: Nat) -> Bool/Holds(m + m <= List/length(g(m))), m: Nat, z: List(Nat)".to_string(),
            "List/slice(g(m), m, m, @h(m))",
        ),
        (
            "g: (Nat) -> List(Nat), h: (m: Nat) -> Bool/Holds(m < List/length(g(m))), m: Nat, z: List(Nat)".to_string(),
            "List/set(g(m), m, 7, @h(m))",
        ),
    ];

    let claims = cases
        .iter()
        .enumerate()
        .map(|(index, (parameters, call))| {
            format!("pub let claim{index}({parameters}) -> Eq()({call}, z) =>\n    Eq/refl();\n")
        })
        .collect::<String>();
    let report = refused(&format!("{IMPORTS}\n{claims}\nIo/pure(())\n"));
    let printed = report
        .lines()
        .filter_map(|line| line.split_once("expected: `")?.1.strip_suffix('`'))
        .collect::<Vec<_>>();
    assert_eq!(printed.len(), cases.len(), "unexpected report: {report}");
    let unstated = cases
        .iter()
        .zip(&printed)
        .filter(|(_, printed)| !printed.contains("@h(m)"))
        .map(|((_, call), printed)| format!("`{call}` as `{printed}`"))
        .collect::<Vec<_>>();
    assert!(
        unstated.is_empty(),
        "printed without their proof: {unstated:#?}"
    );

    let pasted = cases
        .iter()
        .zip(&printed)
        .enumerate()
        .map(|(index, ((parameters, _), printed))| {
            format!("pub let pasted{index}({parameters}) -> Prop =>\n    {printed};\n")
        })
        .collect::<String>();
    if let Err(error) = compile(&format!("{IMPORTS}\n{pasted}\nIo/pure(())\n")) {
        panic!("a printed statement does not read back:\n{pasted}\n{error}");
    }

    let bare = refused(&format!(
        "use /std/{{Nat, Bool, Eq, Io}}\npub let bare({DIVISOR}) -> Prop =>\n    Eq(@Nat)(n / g(m), z);\n\nIo/pure(())\n"
    ));
    assert!(
        bare.contains("the bound of the `/` operator was not discharged"),
        "unexpected report: {bare}"
    );
}

/// A call whose unfolding reaches an operation of `/sys` its reader writes by no name keeps the call as it was written where a report evaluates a term, as it does the proposition an undischarged bound comes to, and the report says nothing of a term shown as the compiler holds it: in a program, in a library unit, in a library recompiled over a baseline, and in a program put whole as the soundness board puts one, each driver handing the elaborator what the unit's reader writes.
#[test]
fn a_call_that_unfolds_to_an_operation_no_reader_writes_keeps_its_name() {
    let kept = |report: &str| {
        assert!(
            report
                .contains("which reduces to `Odd(Flt/rounded/add(Rounding/toward_zero(), a, b))`"),
            "unexpected report: {report}"
        );
        assert!(
            !report.contains("as the compiler holds it") && !report.contains("/sys"),
            "unexpected report: {report}"
        );
    };

    let program = format!("{ROUNDED}\nIo/pure(())\n").replace("{Flt}", "{Flt, Io}");
    kept(&refused(&program));
    kept(
        &compile_modules(&mounted("lib", ROUNDED))
            .map(|_| ())
            .unwrap_err(),
    );
    let baseline = compile_modules(&mounted(
        "lib",
        "use /std/{Flt}\n\npub let g(a: Flt) -> Flt => a;\n",
    ))
    .expect("the baseline compiles");
    kept(
        &recompile_modules(&mounted("lib", ROUNDED), &baseline)
            .map(|_| ())
            .unwrap_err(),
    );
    match examine_with_prelude(
        &Judging::default(),
        &entrypoint_of(&program),
        &RootSource::none(),
        EntryTail::Program,
    ) {
        Err(Refused { reported, .. }) => kept(&String::from(reported)),
        Ok(_) => panic!("the program put whole is refused"),
    }
}
