//! A proof read off a loop, however it is reached, and what does not count as descent.

use {super::test_support::*, curios_common::fill};

/// A proof read off a `Type`-sorted carrier `build` makes, reached four ways: directly, through a witness, through a higher-order argument and through a field. Each refusal has `build` call itself, the box at `False`: `Box` is neither a proposition nor a sort, and has no value.
const BUILT_DIRECT: &str = r#"
    use /std/{Nat}
    use /std/Bool/{True}
    struct Box : pub Type { p : True }
    def build(n : Nat) -> Box => Box { p = True/qed() };
    def bad : True = build(0).p;
    /std/print("ok")
    "#;

const BUILT_THROUGH_WITNESS: &str = r#"
    use /std/{Nat}
    use /std/Bool/{True}
    struct Box : pub Type { p : True }
    concept Make(A : Type) : pub Type { make(A) -> Box, }
    def build(n : Nat) -> Box => Box { p = True/qed() };
    satisfy Make(Nat) { make(n) => build(n), }
    def bad : True = Make/make(0).p;
    /std/print("ok")
    "#;

const BUILT_HIGHER_ORDER: &str = r#"
    use /std/{Nat}
    use /std/Bool/{True}
    struct Box : pub Type { p : True }
    def build(n : Nat) -> Box => Box { p = True/qed() };
    def apply(f : (Nat) -> Box, n : Nat) -> Box => f(n);
    def bad : True = apply(build, 0).p;
    /std/print("ok")
    "#;

const BUILT_IN_FIELD: &str = r#"
    use /std/{Nat}
    use /std/Bool/{True}
    struct Box : pub Type { p : True }
    struct Holder : pub Type { run : (Nat) -> Box }
    def build(n : Nat) -> Box => Box { p = True/qed() };
    def holder : Holder = Holder { run = build };
    def bad : True = holder.run(0).p;
    /std/print("ok")
    "#;

/// A proof in a position the judgment *infers* rather than checks — a match scrutinee — inside a definition whose own type is relevant, so the body is no proof either. In the refusal, `build` calling itself and the box at `False`, the elimination conjures a `Nat` from a proof that never terminates.
const BUILT_AT_AN_INFERRED_POSITION: &str = r#"
    use /std/{Nat}
    use /std/Bool/{True}
    struct Box : pub Type { p : True }
    def build(n : Nat) -> Box => Box { p = True/qed() };
    def conjured : Nat =
        match build(0).p | refl() => 7
        end;
    /std/print(Nat/to_str(conjured))
    "#;

/// A loop that would answer a proof of `False`, reached four ways, and at a position the judgment infers rather than checks: each program is refused at the loop, which answers a type of which no value is found, however the proof reaches it. Each control is the same proof read off a `build` that terminates.
#[test]
fn a_proof_of_a_falsehood_read_off_a_loop_is_refused_at_the_loop_however_it_is_reached() {
    let loops = ("Box { p = True/qed() }", "build(n)");
    let at_false = [("{True}", "{False}"), ("p : True }", "p : False }")];
    for (source, prints, edits) in [
        (
            BUILT_DIRECT,
            b"ok".as_slice(),
            vec![
                at_false[0],
                at_false[1],
                ("bad : True", "bad : False"),
                loops,
            ],
        ),
        (
            BUILT_THROUGH_WITNESS,
            b"ok".as_slice(),
            vec![
                at_false[0],
                at_false[1],
                ("bad : True", "bad : False"),
                loops,
            ],
        ),
        (
            BUILT_HIGHER_ORDER,
            b"ok".as_slice(),
            vec![
                at_false[0],
                at_false[1],
                ("bad : True", "bad : False"),
                loops,
            ],
        ),
        (
            BUILT_IN_FIELD,
            b"ok".as_slice(),
            vec![
                at_false[0],
                at_false[1],
                ("bad : True", "bad : False"),
                loops,
            ],
        ),
        (
            BUILT_AT_AN_INFERRED_POSITION,
            b"7".as_slice(),
            vec![at_false[0], at_false[1], loops, (" | refl() => 7", "")],
        ),
    ] {
        control(source, prints)
            .refused(&edits)
            .for_no_value("/build");
    }
}

// A type may name the recursion its own declaration writes, as it may name any other: `spin` stands for nothing while its body is judged and unfolds nowhere after, so a list counted by it is counted by a number nobody knows. The control's type holds the argument alone.
#[test]
fn a_type_may_hold_a_loop_its_own_declaration_writes() {
    control(
        r#"
        use /std/{Nat, Option, List}
        pub def spin(k : Nat) -> Nat => let _v : Option(List/Sized(Nat, k)) = Option/none(); k;
        /std/print("ok")
        "#,
        b"ok",
    )
    .edited(&[("List/Sized(Nat, k)", "List/Sized(Nat, spin(k))")], b"ok");
}

// Saturating subtraction is not a descent: `n - 1` is `0` at `0`, so `bogus(0)` calls itself for ever. An engine crediting `n - 1` as strictly smaller would take a recursion that does not terminate for one that does, which at `False` proves it. The control subtracts in the arm that rules zero out, where `n - 1` is below `n`.
#[test]
fn saturating_subtraction_is_not_descent() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def bogus(n : Nat) -> True => match n | 0 => True/qed() | _ => bogus(n - 1) end;
        def bad : True = bogus(0);
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/bogus",
        &[(
            "match n | 0 => True/qed() | _ => bogus(n - 1) end",
            "bogus(n - 1)",
        )],
    );
}

// Permuting the arguments is not a descent either: every call maps a parameter to a parameter, so each call matrix is full of `Same` entries and none is `Less`, and the swap composed with itself is the identity, so no cycle carries a strict decrease. The control swaps the arguments and decreases one, which descends across two calls.
#[test]
fn permuting_arguments_is_not_descent() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def bogus(a : Nat, b : Nat) -> True => match a | 0 => True/qed() | k + 1 => bogus(b, k) end;
        def bad : True = bogus(0, 1);
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/bogus",
        &[(
            "match a | 0 => True/qed() | k + 1 => bogus(b, k) end",
            "bogus(b, a)",
        )],
    );
}

// A structure's field is read by projection, which takes no case of the value apart, and it is below the structure all the same, so what a function field answers is too: `f` goes down `x` by what `x.next` hands back. That ends on every structure functions shown to end build, and loops on `l`'s, which hands itself back inside a family and has a value, as any structure whose `next` answers `none()` is one. The edited program goes on from a structure built again around what `x.next` handed back.
#[test]
fn a_field_applied_off_a_structure_is_descent() {
    control(
        r#"
        use /std/Bool/{True}

        induct Box(A: Type): Type | box(A) | none() end

        struct S: Type { next: () -> Box(S) }

        def l() -> S => S { next = () => Box/box(l()) };

        def f(x: S) -> True => match x.next() | box(y) => f(y) | none() => True/qed() end;

        def held: True = f(l());

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/f", &[("=> f(y)", "=> f(S { next = () => Box/box(y) })")]);
}

/// `N`, a proposition whose one case holds a function answering an `N`, and `down`, a proof that goes down what that function answers, which is no larger than the function (`curios-analysis`'s `totality`).
const DOWN: &str = r#"
        use /std/Bool/{False}

        induct N: Prop
        | s(p: () -> N)
        end

        def down(n: N) -> False => match n | s(p) => down(p()) end;

        let bad = down;

        /std/print("ok")
        "#;

// What a function in a proof answers is below the proof, which is true of a proof that is a finite tree, the premise the paradox of trees breaks: `down` descends by it and is admitted, and `x`, whose payload hands back `x` itself, is a tree with no bottom for the descent to reach. A recursion not shown to end is asked for a value of its type, and `N` has none, so the program is refused at `x`, and `down` is not blamed. The control applies `down` to nothing in particular.
#[test]
fn a_value_that_is_its_own_child_is_refused_for_having_none() {
    control(DOWN, b"ok")
        .refused(&[(
            "let bad = down;",
            "def x: N = N/s(() => x);\n\n        def bad: False = down(x);",
        )])
        .for_no_value("/x");
}

// So it is of a datum: every `N` at `Type` holds another, so there is none, and `down` is a proof of that. What would forge a `False` of it is the datum a loop builds, `def x: N = N/s(() => x)`, whose payload hands back a value no smaller, and that is refused, `N` having no value for `x` to stand for.
#[test]
fn a_walk_at_false_goes_down_a_datum_that_no_value_is() {
    control(DOWN, b"ok")
        .edited(&[("induct N: Prop", "induct N: Type")], b"ok")
        .loops(
            "/down",
            &[
                ("down(p())", "down(N/s(p))"),
                ("-> False", "-> /std/Bool/True"),
            ],
        )
        .refused(&[(
            "let bad = down;",
            "def x: N = N/s(() => x);\n\n        def bad: False = down(x);",
        )])
        .for_no_value("/x");
}

// The same walk in retained code answers a datum. It is shown to end and unfolds, so what it answers of a tree is proved by computing it, and it loops where the program runs it over a tree a loop built, `def mk(n: Nat) -> W => W/node((k) => mk(k))`, of which every proof holds of a tree that has an end. The loop rebuilds the node around what it holds.
#[test]
fn a_retained_walk_goes_down_what_a_datums_function_answers() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct W: Type
        | node(next: (Nat) -> W)
        | leaf()
        end

        def walk(w: W) -> Nat => match w | node(f) => walk(f(0)) + 1 | leaf() => 0 end;

        def mk(n: Nat) -> W => W/node((k) => mk(k));

        let two: Eq()(walk(W/node((_) => W/node((_) => W/leaf()))), 2) = Eq/refl();

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/walk",
        &[
            ("walk(f(0))", "walk(W/node(f))"),
            (
                "let two: Eq()(walk(W/node((_) => W/node((_) => W/leaf()))), 2) = Eq/refl();",
                "",
            ),
        ],
    );
}

// The size order reads an arm's case for a `Prop`-sorted scrutinee as for any other (`refined_by_arm`), so a recursion descends on an inductive proposition's constructors, and a proof irrelevance holds equal to the scrutinee is then graded below it. What stands between that reading and a closed inhabitant of `False` is coverage, and this is the shape that asks for it: `Q`'s index is a proof, so irrelevance makes `Q(v)` and `Q(Wit/s(v))` one type and the recursive call on the payload is well typed, and `Q/nil()` inhabits `Q(Wit/s(Wit/triv()))` for the same reason — a proof of `Q` at the scrutinee's own type whose payload the descent reads as smaller.
//
// `drain` has no base case, so the forgery needs `nil`'s arm absent, and a proposition's two constructors never clash (`curios-analysis`'s `invert`, whose tag test fires only at a relevant family). So the arm is mandatory and has to inhabit `False`. The refusal is coverage's, not the size order's: a change that let a `Prop`-valued index excuse an omitted arm would hand this program the descent it already has. The control writes `nil`'s arm, at `True`.
#[test]
fn a_recursion_on_a_propositions_case_still_needs_the_arm_it_omits() {
    control(
        r#"
        use /std/Bool/{True, False}

        induct Wit: Prop
        | triv()
        | s(inner: Wit)
        end

        induct Q: (Wit) -> Prop
        | nil(): (Wit/triv())
        | cons(v: Wit, inner: Q(v)): (Wit/s(v))
        end

        def drain(v: Wit, q: Q(Wit/s(v))) -> True =>
            match q | nil() => True/qed()
            | cons(w, inner) => drain(w, inner)
            end;

        def bad: True = drain(Wit/triv(), Q/nil());

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("{True, False}", "{False}"),
        ("-> True =>", "-> False =>"),
        ("match q | nil() => True/qed()", "match q"),
        ("bad: True", "bad: False"),
    ])
    .by_elaborator_in("/drain", |error| {
        matches!(
            error,
            curios_elab::Error::MatrixUncovered { indices, .. } if !indices.is_empty()
        )
    });
}

/// A recursion on a proposition's own case, every arm recursing, at an index the declarations hold a value of: `base`'s arm is excused where the index tells `base` from `step`. Each refusal holds a proof there, where `P/base()` stands at `step`'s target by irrelevance, so `_bad`, written `f(P/base())`, is a closed term at `False` were `base`'s arm excused. The holes are the declarations the index needs, the index's type, and `base`'s and `step`'s targets.
const A_RECURSION_AT_AN_INDEX_HOLDING_A_PROOF: &str = r#"
    use /std/Bool/{False}

    ${declarations}

    induct P: (${index}) -> Prop
    | base(): (${base})
    | step(p: P(${step})): (${step})
    end

    def f(p: P(${step})) -> False =>
        match p
        | step(q) => f(q)
        end;

    let _bad = f;

    /std/print("ok")
    "#;

// `a_recursion_on_a_propositions_case_still_needs_the_arm_it_omits` at every shape a program can carry the proof in: a relevant family holding one, a list and a tuple of them, a type family over a proposition, a proposition above level zero, and one declared in a group. The size order reads `step(q)` as a descent in each, and coverage keeps `base`'s arm, since no clash is concluded between two of a proposition's constructors wherever in an index they meet. `curios-cert`'s `recheck::case_tests` puts the shapes to the certifier under this name, a stated instance and a type a definition spells among them. Each control holds a value where its refusal holds a proof.
#[test]
fn no_index_holding_a_proof_excuses_the_arm_a_recursion_on_a_propositions_case_omits() {
    let wit = r#"
    induct Wit: Type
    | a()
    | b()
    end
    "#;
    let boxed = r#"
    induct Wit: Type
    | a()
    | b()
    end

    induct Box: Type
    | box(w: Wit)
    end
    "#;
    let optional = r#"
    induct Wit: Type
    | a()
    | b()
    end

    induct Opt(A: Type): Type
    | none()
    | some(x: A)
    end
    "#;
    let high = r#"
    induct High: Type
    | ha(f: (A: Prop) -> (A) -> A)
    | hb()
    end
    "#;
    let grouped = r#"
    induct G: Type
    | ga()
    | gb(x: G2)
    end
    induct G2: Type
    | c(y: G)
    | d()
    end
    "#;

    let proof = ("induct Wit: Type", "induct Wit: Prop");
    for (declarations, index, base, step, edits) in [
        (
            boxed,
            "Box",
            "Box/box(Wit/a())",
            "Box/box(Wit/b())",
            vec![proof],
        ),
        (wit, "/std/List(Wit)", "[Wit/a()]", "[Wit/b()]", vec![proof]),
        (
            wit,
            "{Wit, Wit}",
            "(Wit/a(), Wit/a())",
            "(Wit/b(), Wit/b())",
            vec![proof],
        ),
        (
            optional,
            "Opt(Wit)",
            "Opt/some(Wit/a())",
            "Opt/some(Wit/b())",
            vec![proof, ("Opt(A: Type)", "Opt(A: Prop)")],
        ),
        (
            high,
            "High",
            "High/ha((_) => (x) => x)",
            "High/hb()",
            vec![("induct High: Type", "induct High: Prop")],
        ),
        (
            grouped,
            "G",
            "G/ga()",
            "G/gb(G2/d())",
            vec![
                ("induct G: Type", "induct G: Prop"),
                ("induct G2: Type", "induct G2: Prop"),
            ],
        ),
    ] {
        let mut edits = edits;
        edits.push(("let _bad = f;", "def _bad: False = f(P/base());"));
        control(
            &fill!(
                A_RECURSION_AT_AN_INDEX_HOLDING_A_PROOF,
                declarations,
                index,
                base,
                step
            ),
            b"ok",
        )
        .refused(&edits)
        .by_elaborator_in("/f", |error| {
            matches!(
                error,
                curios_elab::Error::MatrixUncovered { indices, .. } if !indices.is_empty()
            )
        });
    }
}

// `S` is indexed by a proof of `W`, and its one payload is its index, so a match on an `S` proof fires with the proof unreduced and reads `v` off the index: `v` is `i`, no part of `s`, and the size order grades it below `s`. That reading is sound, a proof of `S(i)` ranking above `i` at its least derivation; what keeps the loop from descending is that `S/mk(w)`, built around `h`'s own case, is nothing at or below `w`, so `h(base)`, which is `h(base)` for ever, starts no descending thread. `curios-cert`'s `recheck::recursion_tests` puts the module to the certifier under this name. The control's `W` has a case below another, and its `g` hands `h` its own index rather than a payload the cast reads, so the two descend.
#[test]
fn a_payload_a_cast_reads_off_a_proofs_index_is_no_descent() {
    control(
        r#"
        use /std/Bool/{True}

        induct W: pub Prop
        | up(w: W)
        end

        induct S: (W) -> pub Prop
        | mk(v: W): (v)
        end

        def g(i: W, s: S(i)) -> True =>
            h(i);
        def h(w: W) -> True =>
            match w
            | up(u) => g(u, S/mk(u))
            end;

        let _bad = h;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/g",
        &[
            ("| up(w: W)", "| base()"),
            (
                "            h(i);\n",
                "            match s\n            | mk(v) => h(v)\n            end;\n",
            ),
            ("| up(u) => g(u, S/mk(u))", "| base() => g(w, S/mk(w))"),
            ("let _bad = h;", "def _bad: True = h(W/base());"),
        ],
    );
}

// A call is graded on what it passes as written, and an arm's index inversion concludes nothing the size order reads: in `mk(v)`, `i` is solved to `v` for typing, and `h(i)` hands `h` the `i` `g` was given, which `h` takes apart, so the two descend on it, as the elaborator reads them. Graded at the solution, `h(i)` would hand on `v`, a payload of `s` holding nothing of `i`, and the group would read as not descending. The loop hands `g` back the `w` `h` was given, which descends on nothing.
#[test]
fn a_call_passing_a_variable_an_arm_solved_is_graded_on_the_variable() {
    control(
        r#"
        use /std/Bool/{True}

        induct W: pub Prop
        | up(w: W)
        end

        induct S: (W) -> pub Prop
        | mk(v: W): (v)
        end

        def g(i: W, s: S(i)) -> True =>
            match s
            | mk(v) => h(i)
            end;
        def h(w: W) -> True =>
            match w
            | up(u) => g(u, S/mk(u))
            end;

        let _bad = h;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/g",
        &[("| up(u) => g(u, S/mk(u))", "| up(u) => g(w, S/mk(w))")],
    );
}

// The one way a proof reaches a type is the cast, and a recursion graded below the proof it casts along does not descend by it: `m` is below `p`, `S/mk(m)` is nothing below `p`, and `m` stands for `n` only by the arm's index solution, which refines for typing alone. `curios-cert`'s `recheck::recursion_tests` puts the module to the certifier under this name. The control recurses on `n` itself.
#[test]
fn a_type_recursing_through_a_cast_on_the_index_it_reads_does_not_descend() {
    control(
        r#"
        use /std/{Nat}

        induct S: (Nat) -> Prop
        | mk(n: Nat): (n)
        end

        def X(n: Nat, p: S(n)) -> Type =>
            match n
            | 0 => Nat
            | k + 1 => X(k, S/mk(k))
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/X",
        &[(
            "match n\n            | 0 => Nat\n            | k + 1 => X(k, S/mk(k))",
            "match p\n            | mk(m) => X(m, S/mk(m))",
        )],
    );
}

// The field's accessibility routes all need a proof of accessibility where none exists, and `spin` is that recursion's honest half: over a reflexive relation nothing is accessible, `spin` descends through `below(w, qed)`, an application of `intro`'s payload, and so proves accessibility empty there. The proof it is handed is built by a recursion that hands itself back, which descends on nothing and is refused where it is declared, for answering a type of which no value is found. The control's proof is honest, over the relation that relates nothing.
#[test]
fn an_accessibility_proof_built_by_self_reference_is_refused() {
    control(
        r#"
        use /std/Bool/{True, False}

        induct Acc(@A: Type, R: (A, A) -> Prop): (A) -> pub Prop
        | intro(@x: A, below: (y: A, r: R(y, x)) -> Acc(R)(y)): (x)
        end

        def spin(x: {}, a: Acc((p: {}, q: {}) => True)(x)) -> False =>
            match a
            | intro(@w, below) => spin(w, below(w, True/qed()))
            end;

        def forever(x: {}) -> Acc((p: {}, q: {}) => False)(x) =>
            Acc/intro((y, r) => match r end);

        let _bad = spin;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "Acc((p: {}, q: {}) => False)(x) =>\n            Acc/intro((y, r) => match r end);",
            "Acc((p: {}, q: {}) => True)(x) =>\n            Acc/intro((y, r) => forever(y));",
        ),
        (
            "let _bad = spin;",
            "def _bad: False = spin((), forever(()));",
        ),
    ])
    .for_no_value("/forever");
}

/// A loop at a type no value has is refused where it is declared, though what stands on it is a match with no arm. `Pin(n + 1)` is a case every constructor's target clashes with, so the elimination enumerates no arm and reduction never takes the scrutinee apart: `spin(n + 1)` is a closed term of an uninhabited type no rule reduces, and nothing but the value asked of `spin` stands in its way. The control eliminates an argument of that type instead, the ex falso it is.
#[test]
fn a_partial_inhabitant_of_an_impossible_index_proves_nothing() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}
        induct Pin : (n : Nat) -> pub Type
        | only() : (0)
        end
        def bad(n : Nat, pin : Pin(n + 1)) -> False =>
            match pin
            end;
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        (
            "def bad(n : Nat, pin : Pin(n + 1))",
            "def spin(n : Nat) -> Pin(n) => spin(n);\n        def bad(n : Nat)",
        ),
        ("match pin", "match spin(n + 1)"),
    ])
    .for_no_value("/spin");
}

/// A recursion not shown to end stands on a value of what it answers, which may apply a function it is handed where its own text never does, so it states nothing of how it applies one, and a caller that hands it itself is no descent. The value beside `wait` is `make(k)`, which is `down` again: each would stand on the other. The control's `down` has a value of its own.
#[test]
fn a_loop_handed_its_caller_is_no_value_of_the_caller() {
    for wait in [
        "wait(make, k)",
        "match k | 0 => wait(make, 0) | j + 1 => make(j) end",
    ] {
        control(
            &fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{Holds}

                struct Never: Type { n: Nat, ok: Holds(n < 0) }

                def wait(make: (Nat) -> Never, k: Nat) -> Never => ${wait};
                def down(x: Never, n: Nat) -> Never => wait((m) => down(x, m), n);

                /std/print("ok")
                "#,
                wait = wait,
            ),
            b"ok",
        )
        .refused(&[
            ("down(x: Never, n: Nat)", "down(n: Nat)"),
            ("down(x, m)", "down(m)"),
        ])
        .for_no_value("/down");
    }
}

// A call whose argument is a variable the arm's index inversion solved is graded as written: `i` is `v` in `mk(v)`'s arm only by a conversion that proof irrelevance satisfies, so reading `h(i)` as `h(v)` is a reading of `s`'s payload and no descent of `i`. What keeps the loop from descending is that `h(base)`, whose case hands `g` `S/mk(w)`, is nothing below `w`. The control's `W` has no base and `g` hands `h` its index directly.
#[test]
fn a_call_at_a_variable_an_index_inversion_solved_starts_no_descending_thread() {
    control(
        r#"
        use /std/Bool/{True}

        induct W: pub Prop
        | up(w: W)
        end

        induct S: (W) -> pub Prop
        | mk(v: W): (v)
        end

        def g(i: W, s: S(i)) -> True =>
            h(i);
        def h(w: W) -> True =>
            match w
            | up(u) => g(u, S/mk(u))
            end;

        let _bad = h;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/g",
        &[
            ("| up(w: W)", "| base()\n        | up(w: W)"),
            (
                "            h(i);\n",
                "            match s\n            | mk(v) => h(i)\n            end;\n",
            ),
            (
                "| up(u) => g(u, S/mk(u))",
                "| base() => g(w, S/mk(w))\n            | up(u) => g(u, S/mk(u))",
            ),
            ("let _bad = h;", "def _bad: True = h(W/base());"),
        ],
    );
}

// A datum indexed by a proof may be handed back at the proof its index is built on: any two proofs of `P` are one, so `step(p, u)`, a `T(s(p))`, is a `T(p)` too, and the loop that hands it on never ends. In that arm `i` is `s(p)` by the index alone, and the size order takes nothing an index solved: graded below `i`, `p` would be a descent at every turn. The control hands on what the case holds.
#[test]
fn a_datum_handed_back_at_the_proof_its_index_is_built_on_does_not_descend() {
    control(
        r#"
        use /std/Bool/{True}

        induct P: pub Prop
        | z()
        | s(p: P)
        end

        induct T: (P) -> Type
        | base(p: P): (P/s(p))
        | step(p: P, t: T(p)): (P/s(p))
        end

        def walk(i: P, t: T(i)) -> True =>
            match t
            | base(_) => True/qed()
            | step(p, u) => walk(p, u)
            end;

        let _held = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[("walk(p, u)", "walk(p, T/step(p, u))")]);
}

// An applied lambda's binder stands for the argument, so splitting it splits the argument and its predecessor is below the parameter; handing the successor back, `k + 1`, is the parameter itself and no descent. The control passes the predecessor.
#[test]
fn splitting_an_applied_lambdas_binder_grades_the_successor_as_no_descent() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        pub def below(n: Nat) -> True =>
            ((x: Nat) => match x | 0 => True/qed() | k + 1 => below(k) end)(n);
        /std/print("held")
        "#,
        b"held",
    )
    .loops("/below", &[("below(k)", "below(k + 1)")]);
}

/// A concept whose law states its method, witnessed for a family whose `same` recurses on the payloads through the witness's own key, as a lawful derived witness of a recursive family does, and whose `sound` recurses on them too. The law's binder `h` states the literal's own `same`, so its type holds a copy of the method whose calls are typed before `h` is bound.
const A_LAW_THROUGH_ITS_OWN_WITNESS: &str = r#"
    use /std/{Bool, Eq, Show, print}
    concept Same(A : Type) : Type {
        same(A, A) -> Bool,
        sound(a : A, b : A, h : Bool/Holds(same(a, b))) -> Eq()(a, b),
        itself(a : A) -> Bool/Holds(same(a, a)),
    }
    induct Tree : Type
    | leaf()
    | node(Tree, Tree)
    end
    satisfy Same(Tree) {
        same(a, b) =>
            match a
            | leaf() => match b | leaf() => true | _ => false end
            | node(l, r) => match b | node(m, s) => Same/same(l, m) && Same/same(r, s) | _ => false end
            end,
        sound(a, b, h) =>
            match a
            | leaf() => match b | leaf() => Eq/refl() end
            | node(l, r) =>
                match b
                | node(m, s) =>
                    let left : Eq()(l, m) = Same/sound(l, m, Bool/and/first(Same/same(l, m), Same/same(r, s), h));
                    let right : Eq()(r, s) = Same/sound(r, s, Bool/and/second(Same/same(l, m), Same/same(r, s), h));
                    match left | refl() => match right | refl() => Eq/refl() end end
                end
            end,
        itself(a) =>
            match a
            | leaf() => Eq/refl()
            | node(l, r) => Bool/and/both(Same/same(l, l), Same/same(r, r), Same/itself(l), Same/itself(r))
            end,
    }
    def t : Tree = Tree/node(Tree/leaf(), Tree/leaf());
    print(Show/show(Same/same(t, t)))
    "#;

/// The same law for a family that holds its children in a `List`: `sound` recurses through `List`'s witness, handed the family's own dictionary, so its descent is read through what `List`'s law applies.
const A_LAW_THROUGH_A_LISTS_WITNESS: &str = r#"
    use /std/{Bool, Eq, List, Show, print}
    concept Same(A : Type) : Type {
        same(A, A) -> Bool,
        sound(a : A, b : A, h : Bool/Holds(same(a, b))) -> Eq()(a, b),
        itself(a : A) -> Bool/Holds(same(a, a)),
    }
    def list_same(@A : Type, use Same(A), a : List(A), b : List(A)) -> Bool =>
        match (a, b)
        | ([], []) => true
        | ([x, ..xs], [y, ..ys]) => Same/same(x, y) && list_same(xs, ys)
        | _ => false
        end;
    def list_sound(@A : Type, use Same(A), a : List(A), b : List(A), h : Bool/Holds(list_same(a, b))) -> Eq()(a, b) =>
        match a
        | [] => match b | [] => Eq/refl() end
        | [x, ..xs] =>
            match b
            | [y, ..ys] =>
                let head : Eq()(x, y) = Same/sound(x, y, Bool/and/first(Same/same(x, y), list_same(xs, ys), h));
                let tail : Eq()(xs, ys) = list_sound(xs, ys, Bool/and/second(Same/same(x, y), list_same(xs, ys), h));
                match head | refl() => match tail | refl() => Eq/refl() end end
            end
        end;
    def list_itself(@A : Type, use Same(A), a : List(A)) -> Bool/Holds(list_same(a, a)) =>
        match a
        | [] => Eq/refl()
        | [x, ..xs] => Bool/and/both(Same/same(x, x), list_same(xs, xs), Same/itself(x), list_itself(xs))
        end;
    satisfy (@A : Type, use Same(A)) -> Same(List(A)) {
        same = list_same,
        sound = list_sound,
        itself = list_itself,
    }
    induct Rose : Type
    | node(List(Rose))
    end
    satisfy Same(Rose) {
        same(a, b) => match a | node(xs) => match b | node(ys) => Same/same(xs, ys) end end,
        sound(a, b, h) =>
            match a
            | node(xs) =>
                match b
                | node(ys) =>
                    let inner : Eq()(xs, ys) = Same/sound(xs, ys, h);
                    match inner | refl() => Eq/refl() end
                end
            end,
        itself(a) => match a | node(xs) => Same/itself(xs) end,
    }
    def r : Rose = Rose/node([Rose/node([])]);
    print(Show/show(Same/same(r, r)))
    "#;

/// A law beside a method that recurses through its own witness descends in both checkers, directly and through a container's witness at the family's own dictionary: each grades the calls the law's binder type makes, through its copy of the method, against every parameter of the law. Each refusal reads the method and the law through the witness at the values they were handed, so the witness does not descend, and no value of the law's equation is found for it.
///
/// The concept states a law no trivial value satisfies, that everything is the same as itself: a recursion not shown to end stands where its type has a value, and a `same` that answers `false` alone is one of the other law's.
#[test]
fn a_law_beside_a_method_recursing_through_its_own_witness_descends() {
    for (source, at, edits) in [
        (
            A_LAW_THROUGH_ITS_OWN_WITNESS,
            "/witness~/Same(/Tree)",
            vec![
                (
                    "match a\n            | leaf() => match b | leaf() => true | _ => false end\n            | node(l, r) => match b | node(m, s) => Same/same(l, m) && Same/same(r, s) | _ => false end\n            end",
                    "Same/same(a, b)",
                ),
                (
                    "match a\n            | leaf() => match b | leaf() => Eq/refl() end\n            | node(l, r) =>\n                match b\n                | node(m, s) =>\n                    let left : Eq()(l, m) = Same/sound(l, m, Bool/and/first(Same/same(l, m), Same/same(r, s), h));\n                    let right : Eq()(r, s) = Same/sound(r, s, Bool/and/second(Same/same(l, m), Same/same(r, s), h));\n                    match left | refl() => match right | refl() => Eq/refl() end end\n                end\n            end",
                    "Same/sound(a, b, h)",
                ),
                (
                    "match a\n            | leaf() => Eq/refl()\n            | node(l, r) => Bool/and/both(Same/same(l, l), Same/same(r, r), Same/itself(l), Same/itself(r))\n            end",
                    "Same/itself(a)",
                ),
            ],
        ),
        (
            A_LAW_THROUGH_A_LISTS_WITNESS,
            "/witness~/Same(/Rose)",
            vec![
                (
                    "same(a, b) => match a | node(xs) => match b | node(ys) => Same/same(xs, ys) end end,",
                    "same(a, b) => Same/same(a, b),",
                ),
                (
                    "match a | node(xs) => Same/itself(xs) end",
                    "Same/itself(a)",
                ),
                ("let inner : Eq()(xs, ys) = Same/sound(xs, ys, h);\n", ""),
                (
                    "match inner | refl() => Eq/refl() end",
                    "Same/sound(a, b, h)",
                ),
            ],
        ),
    ] {
        control(source, b"true").refused(&edits).for_no_value(at);
    }
}

/// A call written in a type is a call of the recursion, on a member's own parameter and on a field lambda's. The certifier's typing records each, so the walk both checkers share counts it too. Each control makes the same call at something smaller.
#[test]
fn a_call_in_a_type_a_body_writes_is_a_call_of_the_recursion() {
    for (source, prints, edit) in [
        (
            r#"
            use /std/{Nat}
            def T(_x: Nat) -> Type => Nat;
            def a(n: Nat) -> Nat => match n | 0 => 0 | m + 1 => b(m, 0) end;
            def b(n: Nat, p: T(a(n))) -> Nat => p;
            /std/print(Nat/to_str(a(3)))
            "#,
            b"0".as_slice(),
            ("b(m, 0)", "b(m + 1, 0)"),
        ),
        (
            r#"
            use /std/{Nat}
            def T(_x: Nat) -> Type => Nat;
            def a(n: Nat) -> Nat => (w(n)).0(0, 0);
            def w(n: Nat) -> {(Nat, T(match n | 0 => 0 | m + 1 => a(m) end)) -> Nat, Nat} => ((_, p) => p, n);
            /std/print("ok")
            "#,
            b"ok".as_slice(),
            ("T(match n | 0 => 0 | m + 1 => a(m) end)", "T(a(n))"),
        ),
    ] {
        control(source, prints).loops("/a", &[edit]);
    }
}

/// A lambda applied on the spot to `n - 1` descends where an arm in its body shows that `n` is no zero, as a `let` of it does: both checkers read the binder as the argument where the call stands.
#[test]
fn a_recursion_through_a_lambda_applied_on_the_spot_descends_as_its_argument_does() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}
        def f(n: Nat) -> True => ((x: Nat) => match n | 0 => True/qed() | _ + 1 => f(x) end)(n - 1);
        def _three: True = f(3);
        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/f", &[("(n - 1)", "(n)")]);
}

/// A `let`'s value is typed once, where the `let` stands, and a goal that names the `let` makes none of its calls again: `f(k, b)` is below `n` where it is written, and the match that proves something of `v` further in asks nothing of it.
#[test]
fn a_goal_that_names_a_recursive_result_makes_no_call_of_its_own() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}
        def f(n: Nat, b: Bool) -> Nat =>
            match n - 1
            | 0 => 0
            | k + 1 =>
                let v = f(k, b);
                match n
                | 0 => 0
                | _ + 1 =>
                    let _: Eq()(v, v) = match b | true => Eq/refl() | false => Eq/refl() end;
                    v
                end
            end;
        /std/print(Nat/to_str(f(5, true)))
        "#,
        b"0",
    )
    .loops("/f", &[("f(k, b)", "f(n, b)")]);
}

/// A member handed on in the type of a parameter is graded against the parameters before it, and claims nothing of those after: `each` applies `a` below `n`, which `b` has bound where `p`'s type stands.
#[test]
fn a_member_handed_on_in_a_parameters_type_descends_as_it_is_applied() {
    control(
        r#"
        use /std/{Nat}
        def T(_x: Nat) -> Type => Nat;
        def each(g: (Nat) -> Nat, n: Nat) -> Nat => match n | 0 => 0 | k + 1 => g(k) end;
        def a(k: Nat) -> Nat => match k | 0 => 0 | m + 1 => b(m, 0) end;
        def b(n: Nat, p: T(each(a, n))) -> Nat => p;
        /std/print(Nat/to_str(a(3)))
        "#,
        b"0",
    )
    .loops("/a", &[("each(a, n)", "a(n + 1)")]);
}

/// A datum is as large as what it holds, so a list's cell rebuilt as another family's is no larger than the cell, whatever the two constructors are called, and the tail taken out of it is below the list. Rebuilt around the whole list, it is larger, and nothing descends.
#[test]
fn a_datum_rebuilt_in_another_family_is_no_larger() {
    control(
        r#"
        use /std/{Nat}

        induct L: Type
        | nil()
        | cons(h: Nat, t: L)
        end

        induct M: Type
        | link(h: Nat, t: L)
        end

        def odd(xs: L) -> Nat => match xs | nil() => 0 | cons(h, t) => even(M/link(h, t)) end;
        def even(ys: M) -> Nat => match ys | link(_, t) => odd(t) + 1 end;

        /std/print(Nat/to_str(odd(L/cons(7, L/cons(7, L/nil())))))
        "#,
        b"2",
    )
    .loops("/odd", &[("M/link(h, t)", "M/link(h, xs)")])
    .edited(
        &[
            ("| link(h: Nat, t: L)", "| cons(h: Nat, t: L)"),
            ("M/link(h, t)", "M/cons(h, t)"),
            ("| link(_, t)", "| cons(_, t)"),
        ],
        b"2",
    )
    .loops("/odd", &[("M/cons(h, t)", "M/cons(h, xs)")]);
}

/// A datum rebuilt as another is as large as what it holds, whatever sort the payload's type is left at, so what is taken back out of it is below the datum it was built from, and so is what a function taken back out of it answers. Where the second is a proof, what is taken out of that is below nothing.
#[test]
fn what_a_datum_holds_is_below_it_through_one_rebuilt_at_a_callers_sort() {
    const PROOF: (&str, &str) = ("induct Held(A: Sort): Type", "induct Held(A: Sort): Prop");

    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        induct W: Type
        | leaf()
        | c(f: W)
        end

        induct Held(A: Sort): Type
        | held(g: A)
        end

        def walk(w: W) -> True => match w | leaf() => True/qed() | c(f) => aux(Held/held(f)) end;
        def aux(h: Held(W)) -> True => match h | held(g) => walk(g) end;

        let _walk = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[PROOF])
    .edited(
        &[
            ("| c(f: W)", "| c(f: (Nat) -> W)"),
            ("| held(g: A)", "| held(g: (Nat) -> A)"),
            ("walk(g)", "walk(g(0))"),
        ],
        b"ok",
    )
    .loops("/walk", &[PROOF]);
}

// A datum is no larger than another over the same parts, and a proof is no datum at all, so a proof built from a datum's payload is no value of the datum's size, though its constructor has the datum's name. Read as one, `walk` would descend from `w` to the payload through `Held`, whose proofs count no datum they hold. The control rebuilds the datum as a datum, where the same calls descend, whatever the constructor is called.
#[test]
fn a_proof_built_under_the_name_of_a_datums_constructor_is_not_the_datum() {
    const PROOF: (&str, &str) = ("induct Held: Type", "induct Held: Prop");

    control(
        r#"
        use /std/Bool/{True}

        induct W: Type
        | leaf()
        | c(f: W)
        end

        induct Held: Type
        | c(g: W)
        end

        def walk(w: W) -> True => match w | leaf() => True/qed() | c(f) => aux(Held/c(f)) end;
        def aux(h: Held) -> True => match h | c(g) => walk(g) end;

        let _walk = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[PROOF])
    .edited(
        &[
            ("| c(g: W)", "| d(g: W)"),
            ("Held/c(f)", "Held/d(f)"),
            ("match h | c(g)", "match h | d(g)"),
        ],
        b"ok",
    )
    .loops("/walk", &[PROOF]);
}

/// A function handed over at a match is called at what the value matched holds, which is below that value where it is a datum and below nothing where it is a proof: a datum out of a proof hands `walk` nothing smaller, whether the datum matched holds the proof or is taken apart and rebuilt as one. The controls hold and rebuild a datum in its place.
#[test]
fn a_callback_crosses_from_a_proof_to_no_datum_it_was_built_from() {
    const PROOF: (&str, &str) = ("induct Held: Type", "induct Held: Prop");

    control(
        r#"
        use /std/Bool/{True}

        induct W: Type
        | leaf()
        | node(h: Held)
        end

        induct Held: Type
        | c(g: W)
        end

        def each(h: Held, k: (W) -> True) -> True => match h | c(g) => k(g) end;
        def walk(w: W) -> True => match w | leaf() => True/qed() | node(h) => each(h, (v) => walk(v)) end;

        let _walk = walk;

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops("/walk", &[PROOF])
    .edited(
        &[
            ("node(h: Held)", "node(f: W)"),
            ("node(h) => each(h,", "node(f) => each(Held/c(f),"),
        ],
        b"ok",
    )
    .loops("/walk", &[PROOF]);
}

/// A recursion calls itself inside a type it builds, a function type or a tuple type, after a match whose case solved its parameter: both checkers read the call at the parameter, below which it stands.
#[test]
fn a_type_built_after_an_inversion_calls_itself_below_its_parameter() {
    control(
        r#"
        use /std/{Nat, Bool}

        induct Q: (i: Nat) -> Type
        | c(k: Nat): (k)
        end

        def d(t: Nat, q: Q(t)) -> Type =>
            match q
            | c(_) =>
                match t == 0
                | false => (d(t - 1, Q/c(t - 1))) -> Nat
                | true => Nat
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .edited(
        &[(
            "(d(t - 1, Q/c(t - 1))) -> Nat",
            "{d(t - 1, Q/c(t - 1)), Nat}",
        )],
        b"ok",
    );
}
