//! What stands over a recursion not shown to end: a type or a proof may name one, however it is written, and nothing computes either; and what would prove a falsehood is refused where the recursion is declared, whose answer has no value.

use {
    super::test_support::*, crate::test_support::*, curios_common::fill,
    curios_core::DEFAULT_BUDGET, curios_module::RootSource, curios_pipeline::Judging,
    curios_pipeline::test_support::*, curios_surface::Entrypoint,
};

/// A search the program writes, whose end nothing shows, and what the programs below ask of its answer.
const ROOT: &str = r#"
    use /std/{Nat, Eq, prove}
    use /std/Bool/{Holds}

    let root(n: Nat) -> Nat => match n * n < 7 | true => root(n + 1) | false => n end;
    "#;

// A proof may rest on what a search answers, whose end nothing shows: a number the program computed before the proof, a proof the compiler found by itself, in a hypothesis's type alone, and in the bound a guard over two answers discharges. Nothing computes the proof, and the search answers. Finding a value for the search's type is all the certifier asks of it.
#[test]
fn a_proof_may_rest_on_a_search_whose_end_nothing_shows() {
    for (program, prints) in [
        (
            r#"
            let outer(x: Nat, k: Nat, e: Eq()(x, root(k))) -> Nat => match e | refl() => x end;
            /std/print(Nat/to_str(outer(root(0), 0, Eq/refl())))
            "#,
            "3",
        ),
        (
            r#"
            let moved(n: Nat) -> Nat =>
                let r = root(n);
                match n | 0 => r | _k + 1 => let _p: Holds(r <= r) = Nat/le/refl(r); r end;
            /std/print(Nat/to_str(moved(9)))
            "#,
            "9",
        ),
        (
            r#"
            let _t(x: Nat, k: Nat, e: Eq()(x, root(k))) -> Eq()(x, x) => match e | refl() => Eq/refl() end;
            /std/print("ok")
            "#,
            "ok",
        ),
        (
            r#"
            let row(n: Nat) -> Nat => let _p: Holds(root(n) <= root(n) + 1) = prove(); n;
            /std/print(Nat/to_str(row(4)))
            "#,
            "4",
        ),
        (
            r#"
            let need(k: Nat, @h: Holds(k < 9)) -> Nat => k;
            let f(n: Nat, y: Nat) -> Nat =>
                let s = root(n);
                let t = root(y);
                match s + t < 10 | true => match s | 0 => 0 | k + 1 => need(k) end | false => 0 end;
            /std/print(Nat/to_str(f(4, 4)))
            "#,
            "3",
        ),
    ] {
        assert_eq!(
            run(&format!("{ROOT}{program}")),
            prints.as_bytes(),
            "{program}"
        );
    }
}

/// A program whose `forged` reaches a loop in the arm of every argument but `0`, in the way `branch` writes: `cast` crosses a proof that takes what the loop answers apart.
fn over_a_loop(branch: &str, argument: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Str, Eq, print}

        let loop(k: Nat) -> Nat => loop(k);
        let same(e: Nat) -> Eq()(Str, Str) => match e | 0 => Eq/refl() | _ => Eq/refl() end;
        let cast(@A: Type, @B: Type, p: Eq()(A, B), a: A) -> B => match p | refl() => a end;
        let lemma(n: Nat) -> Eq()(Str, Str) => let e = loop(n); same(e);
        struct Holder: Type { run: (Nat) -> Nat }

        let forged(n: Nat) -> Str =>
            match n
            | 0 => "none"
            | _ => ${branch}
            end;

        print(forged(${argument}))
        "#,
        branch,
        argument
    )
}

// A proof over a loop is accepted however the program writes the loop into it, and the program goes on where running the proof would not have ended: applied in the proof, bound inside it, in a lemma, and by a function a `let` binds, bare or held in a structure. A `let` of retained code that binds what the loop answers is accepted too, and is what loops where it runs.
#[test]
fn a_proof_over_a_loop_is_accepted_however_it_is_written() {
    for branch in [
        "cast(same(loop(n)), \"looped\")",
        "cast(match n | _ => let e = loop(n); same(e) end, \"looped\")",
        "cast(lemma(n), \"looped\")",
        "let g = (k: Nat) => loop(k); cast(same(g(n)), \"looped\")",
        "let g = Holder { run = (k: Nat) => loop(k) }; cast(same(g.run(n)), \"looped\")",
    ] {
        assert_eq!(run(&over_a_loop(branch, "1")), b"looped", "{branch}");
    }
    for branch in [
        "let e = loop(n); cast(same(e), \"looped\")",
        "let e = loop(n); let g = (_k: Nat) => e; cast(same(g(0)), \"looped\")",
    ] {
        assert_eq!(run(&over_a_loop(branch, "0")), b"none", "{branch}");
    }
}

// Where a proof stands moves nothing: at the head of a call of each kind, in an argument of what erasure drops, as a scrutinee, under a binding, by way of a witness, of a definition of the standard library not shown to end, of a proposition an arm reveals and of a sort one arm makes `Prop`, and in an arm no value takes. The loop is read by none of the programs as they run.
#[test]
fn a_proof_over_a_loop_is_accepted_wherever_it_stands() {
    for (program, prints) in [
        (
            r#"
            let ignore(@A: Type, x: A, _p: True) -> A => x;
            /std/print(Nat/to_str(ignore(0, held(()).p)))
            "#,
            "0",
        ),
        (
            r#"
            induct Holder: Type | hold(f: (True) -> Nat) end
            let leak(h: Holder) -> Nat => match h | hold(f) => f(held(()).p) end;
            /std/print(Nat/to_str(leak(Holder/hold((_p) => 1))))
            "#,
            "1",
        ),
        (
            r#"
            let apply_it(fs: List((True) -> Nat)) -> Nat =>
                match fs | [] => 0 | [head, .._] => head(held(()).p) end;
            /std/print(Nat/to_str(apply_it([(_p) => 2])))
            "#,
            "2",
        ),
        (
            r#"
            struct Api: Type { take: (True) -> Nat }
            let api: Api = Api { take = (_p) => 7 };
            /std/print(Nat/to_str(api.take(held(()).p)))
            "#,
            "7",
        ),
        (
            r#"
            concept Sink(A: Type): Type { drain(x: A, p: True) -> Nat }
            satisfy Sink(Nat) { drain(x, _p) => x }
            /std/print(Nat/to_str(Sink/drain(5, held(()).p)))
            "#,
            "5",
        ),
        (
            r#"
            let mk(_n: Nat) -> True => True/qed();
            let use_it(n: Nat) -> Nat => let _w: True = mk(spin(0)); n;
            /std/print(Nat/to_str(use_it(5)))
            "#,
            "5",
        ),
        (
            r#"
            induct Tagged: Prop | tag(n: Nat) end
            let use_it(n: Nat) -> Nat => let _w: Tagged = Tagged/tag(spin(0)); n;
            /std/print(Nat/to_str(use_it(5)))
            "#,
            "5",
        ),
        (
            r#"
            let mk(_n: Nat) -> True => True/qed();
            let use_it(n: Nat) -> Nat => match mk(spin(0)) | refl() => n end;
            /std/print(Nat/to_str(use_it(5)))
            "#,
            "5",
        ),
        (
            r#"
            let use_it(n: Nat) -> Nat =>
                let _w: True = match spin(0) | 0 => True/qed() | _ => True/qed() end;
                n;
            /std/print(Nat/to_str(use_it(5)))
            "#,
            "5",
        ),
        (
            r#"
            concept Trivial(A: Type): Prop { fact(A) -> True }
            satisfy Trivial(Nat) { fact(_n) => held(()).p }
            let needs(@A: Type, use Trivial(A), _x: A) -> Nat => 6;
            /std/print(Nat/to_str(needs(5)))
            "#,
            "6",
        ),
        (
            r#"
            let _p: True = match Json/decode("x") | success(_) => True/qed() | failure(_) => True/qed() end;
            /std/print("ok")
            "#,
            "ok",
        ),
        (
            r#"
            let P(b: Bool) -> Type => match b | true => Prop | false => Nat end;
            let f(k: (Nat) -> Bool) -> Nat =>
                match k(0)
                | true =>
                    let hold(t: P(k(0)), it: t) -> t => match spin(0) | 0 => it | _ => it end;
                    let _kept: True = hold(True, True/qed());
                    1
                | false => 0
                end;
            /std/print(Nat/to_str(f((_) => true)))
            "#,
            "1",
        ),
        (
            r#"
            let round(@P: Type, t: P) -> P => round(@P, t);
            let S(c: Bool) -> Type => match c | false => Type | true => Prop end;
            let _g(c: Bool, P: S(c)) -> Nat =>
                match c
                | false => let _at(x: P) -> Nat => let _y: P = round(@P, x); 0; 1
                | true => 2
                end;
            /std/print("ok")
            "#,
            "ok",
        ),
        (
            r#"
            let lemma(_x: Io(Nat)) -> True => True/qed();
            pub let p: True = match true | true => True/qed() | false => lemma(Io/pure(spin(0))) end;
            /std/print("ok")
            "#,
            "ok",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool, List, Io, Json}
            use /std/Bool/{True}

            let spin(n: Nat) -> Nat => spin(n);
            struct Held: Type { p: True }
            let held(u: {}) -> Held => held(u);
            ${program}
            "#,
            program
        );
        assert_eq!(run(&source), prints.as_bytes(), "{program}");
    }
}

// A type may name a loop as a proof may, whether a `let` binds what the loop answers or the type applies it, whether the author wrote the type or elaboration copied it into the term, in a component of a tuple as in a field of a structure, and as an argument handed at a type.
#[test]
fn a_type_may_name_a_loop_however_it_is_written() {
    for program in [
        "struct Held(n: Nat, p: Eq()(n, n)): pub Type { x: Nat }\nlet _T(_u: {}) -> Type => let e: Nat = spin(0); Held(e, same(e));",
        "struct Held(n: Nat, p: Eq()(n, n)): pub Type { x: Nat }\nlet _T(_u: {}) -> Type => Held(spin(0), same(spin(0)));",
        "let count(@A: Type, use Number(A), k: Nat) -> A => count(k);\nlet _kept(n: Nat) -> Nat => match n | 0 => 1 | _ => let e = count(n); let _: Eq()(e, e) = same(e); 2 end;",
        "let mk(_n: Nat) -> True => True/qed();\nlet Q(_p: True) -> Type => Nat;\nlet get(n: Nat) -> Q(mk(n)) => n;\nlet _read(_k: Nat) -> Nat => let g = get(spin(0)); g;",
        "let _d(n: Nat) -> {carrier: Type, size: Nat} => match n | 0 => (carrier = Nat, size = 0) | _ => _d(n) end;",
        "struct Held: Type { carrier: Type, size: Nat }\nlet _d(n: Nat) -> Held => match n | 0 => Held { carrier = Nat, size = 0 } | _ => _d(n) end;",
        "let Shape(n: Nat) -> Type => match n | 0 => Nat | m + 1 => Shape(m) end;\nlet ignore(@A: Type, x: Nat) -> Nat => x;\npub let inf(k: Nat) -> Nat => let _ = ignore(@Shape(inf(k)), 5); 0;",
    ] {
        assert_eq!(
            run(&fill!(
                r#"
                use /std/{Nat, Eq}
                use /std/Bool/{True}
                use /std/ops/{Number}
                let spin(n: Nat) -> Nat => spin(n);
                let same(e: Nat) -> Eq()(e, e) => match e | 0 => Eq/refl() | _ => Eq/refl() end;
                ${program}
                /std/print("ok")
                "#,
                program
            )),
            b"ok",
            "{program}"
        );
    }
}

// What a proof states of a loop holds of the answers a run meets, and of no answer the run would have gone on to give: every `forever(n)` is proved to hold `0`, which each value of `One` does, and `seek`, which does answer, hands on the bound it found it by.
#[test]
fn what_is_proved_of_a_loop_holds_of_what_the_run_meets() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct One: Type { n: Nat, @h: Holds(n == 0) }
        let forever(n: Nat) -> One => forever(n + 1);
        let _fact(n: Nat) -> Holds(forever(n).n == 0) => forever(n).h;

        struct Small: Type { n: Nat, @h: Holds(n < 9) }
        let seek(n: Nat) -> Small => match n < 9 | true => Small { n } | false => seek(n - 1) end;
        let need(k: Nat, @h: Holds(k < 9)) -> Nat => k;
        let f(n: Nat) -> Nat => let s = seek(n); need(s.n, @s.h);

        /std/print(Nat/to_str(f(12)))
        "#;
    assert_eq!(run(source), b"8");
}

// A bound over a loop is an undischarged bound as any is, told what guard would discharge it, and discharged under that guard: no checker unfolds the loop, and a guard says what it answered. The control's bound is of a number the program computed.
#[test]
fn a_bound_over_a_loop_is_told_as_any_undischarged_bound() {
    let program = |body: &str| {
        fill!(
            r#"
            use /std/{Nat}
            use /std/Bool/{Holds}
            let spin(n: Nat) -> Nat => match n | 5 => 5 | _ => spin(n + 1) end;
            let need(k: Nat, @h: Holds(k < 9)) -> Nat => k;
            let f(n: Nat) -> Nat => ${body};
            /std/print(Nat/to_str(f(3)))
            "#,
            body
        )
    };
    let report = error(&program("need(spin(n))"));
    assert!(
        report.starts_with("undischarged bound") && report.contains("spin(n) < 9"),
        "{report}"
    );
    assert!(!report.contains("terminate"), "{report}");

    assert_eq!(
        run(&program(
            "match spin(n) < 9 | true => need(spin(n)) | false => 0 end"
        )),
        b"5"
    );
}

// A closed proof read off a loop fires a match outright, as any closed proof does, so what it carries over comes back as it was, by `Eq/refl()`; and it carries nothing over to a type it does not state. `q(base, 1)` is a `Pack(Nat)` no reduction opens, whose field proves its type to be `Nat`.
#[test]
fn a_match_on_a_closed_proof_read_off_a_loop_carries_a_value_there_and_back() {
    control(
        r#"
        use /std/{Nat, Str, Eq}
        let cast(@A: Type, @B: Type, e: Eq()(A, B), a: A) -> B => match e | refl() => a end;
        let sym(@A: Type, @B: Type, e: Eq()(A, B)) -> Eq()(B, A) => match e | refl() => Eq/refl() end;
        struct Pack(A: Type): Type { T: Type, @h: Eq()(T, A) }
        let q(@A: Type, x: Pack(A), n: Nat) -> Pack(A) => match n | 0 => x | _ => q(x, n) end;
        let base: Pack(Nat) = Pack { T = Nat };
        let there: q(base, 1).T = cast(sym(q(base, 1).h), 3);
        let back: Nat = cast(q(base, 1).h, there);
        let _is: Eq()(back, 3) = Eq/refl();
        /std/print(Nat/to_str(back))
        "#,
        b"3",
    )
    .refused(&[
        (
            "let back: Nat = cast(q(base, 1).h, there);",
            "let back: Str = there;",
        ),
        ("let _is: Eq()(back, 3) = Eq/refl();", ""),
        ("Nat/to_str(back)", "back"),
    ])
    .by_elaborator_in("/back", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    });
}

// `forge` is an ordinary recursion not shown to end at a carrier of a proof: nothing about `Box` or its type says so, and the certificate escapes through an arm binder. Where the proof is one of `False`, `Box` has no value, and the program is refused at `forge`. The control's `Box` carries `True` and `forge` builds one at once.
#[test]
fn a_proof_of_a_falsehood_read_off_a_loops_carrier_is_refused_at_the_loop() {
    control(
        r#"
        induct Box : pub Type
        | box(p : /std/Bool/True)
        end

        let forge(n : /std/Nat) -> Box => Box/box(/std/Bool/True/qed());

        let boom : /std/Bool/True =
            match forge(0)
            | box(p) => p
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("box(p : /std/Bool/True)", "box(p : /std/Bool/False)"),
        ("Box/box(/std/Bool/True/qed());", "forge(n + 1);"),
        ("let boom : /std/Bool/True", "let boom : /std/Bool/False"),
    ])
    .for_no_value_alone("/forge");
}

// A call made in the body of a local function is a call of the recursion around it, however the function is reached: `g` is what a lambda applied on the spot answers, applied in its turn, so no path in `f` names it. Were the call missed, `f` would close to no call at all and be known to terminate while `f(0)` diverges through `g`. The control's `g` answers at once.
#[test]
fn a_recursion_through_a_local_function_does_not_descend() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let f(n : Nat) -> True =>
            (() => let g(m : Nat) -> True => True/qed(); g)()(n);

        let held = f;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/f",
        &[(
            "let g(m : Nat) -> True => True/qed();",
            "let g(m : Nat) -> True => f(m);",
        )],
    );
}

// The accepting side: `outer` descends by its own `outer(p)`, which it hands a local function reached the same way, and nothing in `keep` calls back, so walking `keep`'s body finds no call. Where `keep` calls `outer` at `n`, that call is found.
#[test]
fn a_local_function_that_does_not_call_back_is_no_call() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let outer(n : Nat) -> True =>
            match n
            | 0 => True/qed()
            | p + 1 => (() => let keep(t : True) -> True => t; keep)()(outer(p))
            end;

        let proved : True = outer(3);

        /std/print("kept")
        "#,
        b"kept",
    )
    .loops(
        "/outer",
        &[(
            "(t : True) -> True => t; keep",
            "(t : True) -> True => outer(n); keep",
        )],
    );
}

// A proof may name a member of its own recursion that does not descend: `zero` hands `Same/same(Tree/leaf(), Tree/leaf())`, a call of the witness `same` never descends in, to a lambda, and erasure deletes the call with the proof, so building the witness computes nothing of it.
#[test]
fn a_proof_may_name_a_member_of_its_own_recursion() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}

        induct Tree: Type | leaf() | node(Tree, Tree) end

        concept Same(A: Type): Type { same(A, A) -> Bool, n: Nat, zero: Eq()(n, 0) }

        satisfy Same(Tree) {
            same(a, b) => Same/same(a, b),
            n = 0,
            zero = ((_: Bool) => Eq/refl())(Same/same(Tree/leaf(), Tree/leaf())),
        }

        /std/print(Nat/to_str(Same/n(@Tree)))
        "#,
        b"0",
    );
}

// The bound `List/get(answers.list, 2)` owes over a vector counted by `List/length([spin(1), Io/pure(2), Io/pure(3)])` is discharged by a proof whose arguments spell that count, and the count reduces to `3` whatever `spin` does.
#[test]
fn a_bound_is_discharged_through_a_count_over_a_list_holding_a_loop() {
    let source = r#"
        use /std/{Nat, List, Io}

        let spin(n: Nat) -> Io(Nat) => Io/bind(Io/yield(), (()) => spin(n));

        let all_counted(@A: Type, actions: List(Io(A))) -> Io(List/Sized(A, List/length(actions))) =>
            match actions
            | [] => Io/pure(List/Sized/nil())
            | [a, ..more] =>
                let x = a!;
                let rest = all_counted(more)!;
                Io/pure(List/Sized/cons(x, rest))
            end;

        let first() -> Io(Nat) =>
            let answers = all_counted([spin(1), Io/pure(2), Io/pure(3)])!;
            Io/pure(List/get(answers.list, 2));

        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A call of a host row that does not return is a description, so a proof may hold one as it may hold any: at the head of what it is handed, beneath a bind, and under a lambda, and a call of a loop in the row's place.
#[test]
fn a_proof_may_hold_a_call_of_a_row_that_does_not_return() {
    let over = |proof: &str| {
        fill!(
            r#"
        use /std/{Byte, Io, Nat}
        use /std/Bool/{True}

        foreign abort(Byte) -> Never;

        pub let spin(n: Nat) -> Io(Nat) => spin(n);

        pub let of_io(_: Io(Nat)) -> True => True/qed();

        pub let of_call(_: (Byte, Byte) -> Io(Nat)) -> True => True/qed();

        pub let p: True = ${proof};

        /std/print("ok")
        "#,
            proof
        )
    };
    for proof in [
        "of_io(abort(0))",
        "of_io(Io/bind(abort(0), (n: Nat) => Io/pure(n)))",
        "of_call((code: Byte, _other: Byte) => abort(code))",
        "of_io(spin(0))",
    ] {
        assert_eq!(run(&over(proof)), b"ok", "{proof}");
    }
}

// `ex_falso` is total, and handed a loop folded at `Empty` it proves `False` by a term that never reduces to one: nothing is asked of `held`, and `loop` answers a type of which no value is found. The control takes the `Empty` as a parameter.
#[test]
fn a_proof_handed_a_loop_at_an_empty_type_is_refused_at_the_loop() {
    control(
        r#"
        use /std/Bool/{False}

        induct Empty: Type
        end

        let ex_falso(@e: Empty) -> False => match e end;

        let held(e: Empty) -> False => ex_falso(@e);

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let held(e: Empty) -> False => ex_falso(@e);",
        "let loop(u: {}) -> Empty => loop(u);\n\n        let held: False = ex_falso(@loop(()));",
    )])
    .for_no_value_alone("/loop");
}

// `match loop(()) end` at `F(1)`, an instance no case builds, has no arm to type and so types at `False`, reduction leaving it stuck on `loop`: nothing is asked of it, and `loop` answers a type of which no value is found. The control matches on a parameter.
#[test]
fn a_match_stuck_on_a_loop_at_an_instance_no_case_builds_is_refused_at_the_loop() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}

        induct F: (n: Nat) -> Type
        | c(): (0)
        end

        let held(x: F(1)) -> False => match x end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let held(x: F(1)) -> False => match x end;",
        "let loop(u: {}) -> F(1) => loop(u);\n\n        let held: False = match loop(()) end;",
    )])
    .for_no_value_alone("/loop");
}

/// A proof that only goes round at a statement that has a value is accepted within a small part of each checker's budget, alone and as a member of a group: it unfolds to nothing, where unfolding it would unfold the loop until the declaration's budget is spent.
#[test]
fn a_looping_proof_is_accepted_within_a_small_budget() {
    let alone = "use /std/{Nat}
use /std/Bool/{True}

let go(m: Nat) -> True => go(m);
pub let outer(n: Nat) -> True => go(n);

/std/print(\"ok\")
";
    let grouped = "use /std/{Nat}
use /std/Bool/{True}

let go(m: Nat) -> True => go(m);
pub let outer(n: Nat) -> True => match n | 0 => go(n) | k + 1 => inner(k) end;
let inner(n: Nat) -> True => outer(n);

/std/print(\"ok\")
";
    for source in [alone, grouped] {
        let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
        let (checked, heaviest) = heaviest_within(ELABORATOR, || {
            typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        });
        let checked = checked.expect("the program elaborates");
        assert!(
            heaviest.units() < DEFAULT_BUDGET / 100,
            "the elaborator spends {} units",
            heaviest.units()
        );

        let (verdicts, heaviest) = heaviest_within(CERTIFIER, || {
            recheck_with_prelude(&checked.program, &Judging::default())
        });
        assert!(verdicts.is_empty(), "the certifier accepts `outer`");
        assert!(
            heaviest.units() < DEFAULT_BUDGET / 100,
            "the certifier spends {} units",
            heaviest.units()
        );
    }
}

/// A proof whose arms unfold one group again is checked within a small part of each checker's budget: `Small` splits on `less(n).lt(n)`, whose unfolding reaches `order(j).less.lt(n)` beneath each arm, which a walk minting fresh binders at each arm would unfold until the declaration's budget is spent.
#[test]
fn a_proof_whose_arms_unfold_one_group_again_is_checked_within_a_small_budget() {
    let source = "use /std/{Nat, Bool}

pub struct Less: Type { lt: (Nat) -> Bool }

pub struct Order: Type { less: Less, ord: (Nat) -> Nat }

pub let less(k: Nat) -> Less =>
    Less { lt = (n) => match k | 0 => order(k).ord(n) == 0 | j + 1 => order(j).less.lt(n) end };
let order(k: Nat) -> Order => Order { less = less(k), ord = (n) => n };

pub let Small(n: Nat) -> /std/Bool/True =>
    match less(n).lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

/std/print(\"ok\")
";
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let (checked, heaviest) = heaviest_within(ELABORATOR, || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    let checked = checked.expect("the program elaborates");
    assert!(
        heaviest.units() < DEFAULT_BUDGET / 100,
        "the elaborator spends {} units",
        heaviest.units()
    );

    let (verdicts, heaviest) = heaviest_within(CERTIFIER, || {
        recheck_with_prelude(&checked.program, &Judging::default())
    });
    assert!(verdicts.is_empty(), "the certifier accepts `Small`");
    assert!(
        heaviest.units() < DEFAULT_BUDGET / 100,
        "the certifier spends {} units",
        heaviest.units()
    );
}

// A law proved by the witness that states it is a circle the prover closes, since neither declaration writes it: `law`'s `prove()` crosses its hypothesis by the laws of `==` at `Task`, which are `law` itself. Taken, two tasks of one rank would be one; it is refused for proving an equation of which no value is found. The control's laws are derived.
#[test]
fn a_law_the_prover_answers_by_the_witness_that_states_it_is_refused() {
    let law = "let law(a: Task, b: Task, h: Holds(a == b)) -> Eq()(a, b) => prove();";
    let derived = "satisfy Eql/Lawful(Task) { .. }";
    let stated = "satisfy Eql/Lawful(Task) { eq(a, b, h) => law(a, b, h), refl(a) => Eql/Lawful/refl(a.rank) }";
    for [first, second] in [[law, derived], [derived, law]] {
        control(
            &fill!(
                r#"
                use /std/{Nat, Eq, prove}
                use /std/Bool/{Holds}
                use /std/ops/{Eql}

                pub struct Task: pub Type { rank: Nat, id: Nat }
                satisfy Eql(Task) { .. }
                ${first}
                ${second}

                /std/print("ok")
                "#,
                first,
                second
            ),
            b"ok",
        )
        .refused(&[
            (
                "satisfy Eql(Task) { .. }",
                "satisfy Eql(Task) { eql(a, b) => a.rank == b.rank }",
            ),
            (derived, stated),
        ])
        .for_no_value_alone("/law");
    }
}

/// A law that goes round is told of the call that goes round. `law` descends and `reflexive` hands the witness its own argument back, both through the one witness, so the recursion they are is not shown to end and is refused at the first of it, `law`, for having no value; the calls noted are the two that go round, `reflexive`'s first, which its reader can mend.
#[test]
fn a_circle_is_told_with_the_calls_that_go_round() {
    let report = error(
        r#"
        use /std/{Bool, Eq, prove}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}

        induct Tree: pub Type | leaf() | node(Tree, Tree) end
        let same(a: Tree, b: Tree) -> Bool =>
            match a
            | leaf() => match b | leaf() => true | node(_, _) => false end
            | node(l, r) => match b | leaf() => false | node(s, u) => same(l, s) && same(r, u) end
            end;
        satisfy Eql(Tree) { eql = same }
        let reflexive(a: Tree) -> Holds(a == a) => Eql/Lawful/refl(a);
        let law(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) =>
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
        satisfy Eql/Lawful(Tree) { eq = law, refl = reflexive }

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains(
            "`law` is not shown to end, and no value of what it answers, `Eq()(a, b)`, was found"
        ) && report.contains("├─ this call hands the 1st parameter at most `a`; ")
            && report.contains("├─ this call hands `a` at most the 1st parameter; "),
        "{report}"
    );
}

/// A type and what takes an argument at it may be one recursion that does not end: `T` names `val`, whose parameter is at `T(n)`. `T` unfolds nowhere, so `T(n)` is a type nothing more is known of, or a proposition, and `val` has its own argument for a value. Naming a member in a parameter's type evaluates nothing, so neither is an evaluation cycle. The control takes `val` out of `T`, and each stands alone.
#[test]
fn a_member_may_take_an_argument_at_a_type_of_its_own_recursion() {
    for (hold, type_, held, answer, value) in [
        (
            "let hold(@A: Type, _x: A) -> Type => Nat;",
            "let T(n: Nat) -> Type",
            "hold(val)",
            "Nat",
            "let val(n: Nat, a: T(n)) -> T(n) => val(n, a);",
        ),
        (
            "let hold(@A: Type, _x: A) -> Type => Nat;",
            "let T(n: Nat) -> Type",
            "hold(val)",
            "Nat",
            "let val(n: Nat, a: T(n)) -> {T(n), Nat} => (val(n, a).0, 1);",
        ),
        (
            "let hold(@A: Prop, _x: A, P: Prop) -> Prop => P;",
            "let T(n: Nat, P: Prop) -> Prop",
            "hold(val, P)",
            "P",
            "let val(n: Nat, P: Prop, a: T(n, P)) -> T(n, P) => val(n, P, a);",
        ),
    ] {
        for body in [held, answer] {
            let source = fill!(
                r#"
                use /std/{Nat}
                ${hold}
                ${type_} => ${body};
                ${value}
                let _val = val;
                /std/print("held")
                "#,
                hold,
                type_,
                body,
                value
            );

            assert_eq!(run(&source), b"held", "{source}");
        }
    }
}

/// A type may be made of a function that takes a value at it: `val`'s parameter is at `T`, and naming `T` there evaluates nothing, so `T`, `sized` and `val` are one recursion and no evaluation cycle.
#[test]
fn a_type_may_be_made_of_a_function_that_takes_a_value_at_it() {
    let source = r#"
        use /std/{Nat}
        let sized(_f: (T) -> Nat) -> Type => Nat;
        let T: Type = sized(val);
        let val(_x: T) -> Nat => 1;
        /std/print("held")
        "#;

    assert_eq!(run(source), b"held");
}
