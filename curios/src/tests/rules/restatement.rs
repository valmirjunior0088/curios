//! Every equation in force is assumed again in an arm that solves a variable, whatever it names: what a guard says at the arm's types says nothing after it, and what the arm holds of a guard is asked in whatever order.
//!
//! Where what is refused is a leak out of an arm, the arm claims of two locals what holds of units alone, `h(p)` to be `h(q)` or `h(q, p)` to be the `0` that `h(p, q)` is assumed, so the control shows its locals typed again there: an arm that typed them as before would leak nothing and be refused all the same.

use {
    super::test_support::*, crate::test_support::typecheck, curios_common::fill, curios_elab::Error,
};

/// A pack whose `p` and `q` are units where its `c` is `true` and numbers where it is `false`, and `test`, a guard over the pack that is a cast of `k(0)` along the pack's proof `e`, whose ends are one, so it comes to `k(0)` wherever it is read. With `h(q)` for one end ([`ONE_END_IS_ANOTHER`]) they are one at units alone, and at numbers the cast stands.
///
/// **The cast computes with no equation in force.** A guard that read an equation of the program's to say `k(0)` would be held inside the arm by whatever holds that equation there, and a leak of the guard's own would show nowhere.
const PACK: &str = r#"
        use /std/{Bool, Nat, Eq, Option}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def same(b: Bool) -> Bool => b;

        induct Pack: Type
        | pack(c: Bool, h: (F(c)) -> Nat, p: F(c), q: F(c), e: Eq()(h(p), h(p)))
        end

        def kept(e: Pack) -> Pack => e;
        def cast(@x: Nat, @y: Nat, e: Eq()(x, y), b: Bool) -> Bool => match e | refl() => b end;
        def test(k: (Nat) -> Bool, a: Pack) -> Bool =>
            match a | pack(_, _, _, _, e) => cast(e, k(0)) end;
"#;

/// The edit that makes the pack's proof one of `h(p)` and `h(q)`, whose ends are one at units and need not be at numbers.
const ONE_END_IS_ANOTHER: (&str, &str) = ("e: Eq()(h(p), h(p))", "e: Eq()(h(p), h(q))");

/// The edit that makes a guard say `k(0)` where `h(q, p)` is `0`, which it is at units, where it is `h(p, q)`, and need not be at numbers.
const ONE_IS_THE_OTHER: (&str, &str) = ("match h(p, q) | 0 => k(0)", "match h(q, p) | 0 => k(0)");

fn mismatched(error: &Error) -> bool {
    matches!(error, Error::TypeMismatch { .. })
}

/// `program` behind [`PACK`], printing `ok` at its end.
fn over_pack(program: &str) -> String {
    format!("{PACK}{program}\n        /std/print(\"ok\")\n")
}

// The guard on `test(k, g(y))` names no variable the split solves, and reads the split's locals through the case of `g(y)`. The split's arm asks a question of `g`, which settles both. The refusal's guard is `k(0)` there and is not after the split, whether another question settled the guard before the split or none did. `curios-cert`'s `an_arm_that_solves_a_variable_restates_an_equation_that_names_nothing_of_it` holds the certifier to it.
#[test]
fn a_guard_read_through_another_equations_case_answers_nothing_after_the_split() {
    for first in ["", "let _first: Eq()(same(k(5)), k(5)) = Eq/refl();"] {
        control(
            &over_pack(&fill!(
                r#"
        def lemma(k: (Nat) -> Bool, g: (Nat) -> Pack, y: Nat) -> Nat =>
            match g(y)
            | pack(c, h, p, q, _) =>
                match test(k, g(y))
                | false => 0
                | true =>
                    ${first}
                    match k(9)
                    | false => 0
                    | true =>
                        let _split: Nat =
                            match c
                            | true => let _u: Eq()(kept(g(5)), g(5)) = Eq/refl(); let _units: Eq()(h(p), h(q)) = Eq/refl(); 1
                            | false => 3
                            end;
                        let after: Holds(k(0)) = True/qed();
                        4
                    end
                end
            end;
"#,
                first
            )),
            b"ok",
        )
        .refused(&[ONE_END_IS_ANOTHER])
        .by_elaborator_in("/lemma", mismatched);
    }
}

// The same through a second guard: `tri(k, m)` is `m(0)` where the first says `k(0)`, and the split's arm asks of `m` alone.
#[test]
fn a_guard_read_through_another_guard_answers_nothing_after_the_split() {
    control(
        &over_pack(
            r#"
        def tri(k: (Nat) -> Bool, m: (Nat) -> Bool) -> Bool =>
            match k(0) | true => m(0) | false => m(1) end;

        def lemma(k: (Nat) -> Bool, m: (Nat) -> Bool, g: (Nat) -> Pack, y: Nat) -> Nat =>
            match g(y)
            | pack(c, h, p, q, _) =>
                match test(k, g(y))
                | false => 0
                | true =>
                    let _first: Eq()(same(k(5)), k(5)) = Eq/refl();
                    match k(9)
                    | false => 0
                    | true =>
                        match tri(k, m)
                        | false => 0
                        | true =>
                            let _split: Nat =
                                match c
                                | true => let _u: Eq()(same(m(5)), m(5)) = Eq/refl(); let _units: Eq()(h(p), h(q)) = Eq/refl(); 1
                                | false => 3
                                end;
                            let after: Holds(m(0)) = True/qed();
                            4
                        end
                    end
                end
            end;
"#,
        ),
        b"ok",
    )
    .refused(&[ONE_END_IS_ANOTHER])
    .by_elaborator_in("/lemma", mismatched);
}

// The same where an arm around the guard solved its variable: `test(k, e)` names `k` and `e` alone, and `e` is typed at no `c`, so the split's locals are read through the value the outer arm gave `e`. The certifier spells the guard by that value.
#[test]
fn a_guard_read_through_a_variable_an_outer_arm_solved_answers_nothing_after_the_split() {
    for first in ["", "let _first: Eq()(same(k(5)), k(5)) = Eq/refl();"] {
        control(
            &over_pack(&fill!(
                r#"
        def lemma(k: (Nat) -> Bool, e: Pack) -> Nat =>
            match e
            | pack(c, h, p, q, _) =>
                match test(k, e)
                | false => 0
                | true =>
                    ${first}
                    match k(9)
                    | false => 0
                    | true =>
                        let _split: Nat =
                            match c
                            | true => let _u: Eq()(same(k(6)), k(6)) = Eq/refl(); let _units: Eq()(h(p), h(q)) = Eq/refl(); 1
                            | false => 3
                            end;
                        let after: Holds(k(0)) = True/qed();
                        4
                    end
                end
            end;
"#,
                first
            )),
            b"ok",
        )
        .refused(&[ONE_END_IS_ANOTHER])
        .by_elaborator_in("/lemma", mismatched);
    }
}

// The same with no pack: the guard names `p` itself, which the split types again, and `q` beside it in the refusal.
#[test]
fn a_guard_over_locals_a_split_types_again_answers_nothing_after_it() {
    control(
        r#"
        use /std/{Bool, Nat, Eq}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def same(b: Bool) -> Bool => b;

        def lemma(c: Bool, k: (Nat) -> Bool, h: (F(c), F(c)) -> Nat, p: F(c), q: F(c)) -> Nat =>
            match h(p, q)
            | _ + 1 => 0
            | 0 =>
                match match h(p, q) | 0 => k(0) | _ => k(1) end
                | false => 0
                | true =>
                    let _first: Eq()(same(k(5)), k(5)) = Eq/refl();
                    match k(9)
                    | false => 0
                    | true =>
                        let _split: Nat =
                            match c
                            | true => let _u: Eq()(same(k(6)), k(6)) = Eq/refl(); let _units: Holds(h(q, p) == 0) = True/qed(); 1
                            | false => 3
                            end;
                        let after: Holds(k(0)) = True/qed();
                        4
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[ONE_IS_THE_OTHER])
    .by_elaborator_in("/lemma", mismatched);
}

// With no guard at all: in the arm `true` `moved(e)` reduces to `0`, a cast along a proof whose two ends are one there, `p` and `q` being units, and the reduct goes with the arm. The control claims after it what holds of numbers too, the cast along a proof whose ends are one everywhere.
#[test]
fn a_reduct_taken_in_an_arm_goes_with_it() {
    control(
        r#"
        use /std/{Bool, Nat, Eq}
        use /std/Bool/{True, Holds}

        def F(c: Bool) -> Type => match c | true => {} | false => Nat end;
        def moved(@x: Nat, @y: Nat, e: Eq()(x, y)) -> Nat => match e | refl() => 0 end;
        def zero(n: Nat, _e: Holds(n == 0)) -> Nat => 1;

        def lemma(c: Bool, h: (F(c), F(c)) -> Nat, p: F(c), q: F(c), same: Eq()(h(p, q), h(p, q)), apart: Eq()(h(p, q), h(q, p))) -> Nat =>
            let _split: Nat =
                match c
                | true => zero(moved(apart), True/qed())
                | false => 2
                end;
            let _after: Holds(moved(same) == 0) = True/qed();
            3;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Holds(moved(same) == 0)", "Holds(moved(apart) == 0)")])
    .by_elaborator_in("/lemma", mismatched);
}

// The type `trio` is applied at is solved to one a metavariable of the split's arm stands in, so its solution is checked outside the arm, on what both were born under. `Tagged(z, k(5), w)` is a type by a question of `k`, which settles the guard: at units, were `p` and `q` still typed as in the arm.
#[test]
fn a_solution_checked_outside_the_arm_is_checked_at_the_types_there() {
    control(
        &over_pack(
            r#"
        induct Tagged(z: Nat, b: Bool, e: Eq()(same(b), b)): Type
        | tagged(n: Nat)
        end

        def trio(@A: Type, _a: A, _b: A, _c: A) -> Nat => 1;
        def seen(@A: Type, n: Nat, m: Nat, _e: Eq()(n, m), a: A) -> A => a;

        def lemma(k: (Nat) -> Bool, g: (Nat) -> Pack, y: Nat, z: Nat, w: Eq()(k(5), k(5)), ox: Option(Option(Tagged(z, k(5), w)))) -> Nat =>
            match g(y)
            | pack(c, h, p, q, _) =>
                match test(k, g(y))
                | false => 0
                | true =>
                    let _split: Nat =
                        trio(
                            Option/none(),
                            match c | true => seen(h(p), h(q), Eq/refl(), Option/some(Option/none())) | false => Option/none() end,
                            ox);
                    let after: Holds(k(0)) = True/qed();
                    4
                end
            end;
"#,
        ),
        b"ok",
    )
    .refused(&[ONE_END_IS_ANOTHER])
    .by_elaborator_in("/lemma", mismatched);
}

// A guard first asked in an arm that solves what it is read through is `k(0)` after the arm too, the case of `g(y)` answering again. The refusal claims what it never says.
#[test]
fn a_guard_first_asked_in_an_arm_answers_after_it() {
    control(
        r#"
        use /std/{Bool, Nat, Eq}
        use /std/Bool/{True, Holds}

        induct Wrap: Type
        | wrap(c: Bool)
        end

        def same(b: Bool) -> Bool => b;
        def test(k: (Nat) -> Bool, e: Wrap) -> Bool => match e | wrap(_c) => k(0) end;

        def late(k: (Nat) -> Bool, g: (Nat) -> Wrap, y: Nat) -> Nat =>
            match g(y)
            | wrap(c) =>
                match test(k, g(y))
                | false => 0
                | true =>
                    let _split: Nat =
                        match c
                        | true => let _u: Eq()(same(k(5)), k(5)) = Eq/refl(); 1
                        | false => 3
                        end;
                    let after: Holds(k(0)) = True/qed();
                    4
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Holds(k(0))", "Holds(k(1))")])
    .by_elaborator_in("/late", mismatched);
}

// What settling one guard remembers is for the frames that read its locals at the types it did. `pick(same(k(z)), m)` is settled through the guard on `same(k(z))`, outside an arm that types `z` again or inside it, and each arm then reads its own guard: with `z` typed again, with nothing typed again, and with the arm first. The refusal of each claims in its last arm what that arm's guard does not say.
#[test]
fn a_guard_is_read_in_an_arm_whatever_was_settled_beside_it() {
    let program = |argument: &str, at: &str, body: &str| {
        fill!(
            r#"
        use /std/{Bool, Nat}
        use /std/Bool/{True, Holds}

        induct Tag(c: Bool): Type
        | tag(n: Nat)
        end

        def same(b: Bool) -> Bool => b;
        def pick(a: Bool, m: (Nat) -> Bool) -> Bool => match a | true => m(5) | false => m(6) end;

        def warm(c: Bool, k: (${argument}) -> Bool, z: ${argument}, m: (Nat) -> Bool) -> Nat =>
            match same(k(${at}))
            | false => 0
            | true => ${body}
            end;

        /std/print("ok")
        "#,
            argument,
            at,
            body
        )
    };
    let settled_first = |at: &str| {
        fill!(
            "
                let _warm: Nat =
                    match pick(same(k(${at})), m)
                    | true => let _p: Holds(m(5)) = True/qed(); 1
                    | false => 2
                    end;
                match c | true => let _q: Holds(k(${at})) = True/qed(); 3 | false => 4 end",
            at
        )
    };
    let settled_after = "
                let _split: Nat = match c | true => let _q: Holds(k(0)) = True/qed(); 3 | false => 4 end;
                match pick(same(k(0)), m)
                | true => let _p: Holds(m(5)) = True/qed(); 1
                | false => 2
                end";

    for (source, last, unsaid) in [
        (
            program("Tag(c)", "z", &settled_first("z")),
            "_q: Holds(k(z))",
            "_q: Holds(m(5))",
        ),
        (
            program("Nat", "0", &settled_first("0")),
            "_q: Holds(k(0))",
            "_q: Holds(m(5))",
        ),
        (
            program("Nat", "0", settled_after),
            "_p: Holds(m(5))",
            "_p: Holds(m(6))",
        ),
    ] {
        control(&source, b"ok")
            .refused(&[(last, unsaid)])
            .by_elaborator_in("/warm", mismatched);
    }
}

// A guard that reads an equation an arm moves answers in that arm and after it, whatever was asked of it first. The arm on `x` or `n` moves an equation the guard over `pick` reads and does not name: the one on `g(y)`, whose case names `x`, or the one on `h(n)`, whose scrutinee names `n`; in the third, a second guard is read through the one over `pick`. Each is asked nothing first, and first a question that settles the guard. The refusal claims another number of the same guard.
#[test]
fn a_guard_that_reads_an_equation_an_arm_moves_answers_whatever_was_asked_first() {
    let program = |definitions: &str, body: &str| {
        fill!(
            r#"
        use /std/{Bool, Nat, Option, Eq}
        use /std/Bool/{True, Holds}

        def same(b: Bool) -> Bool => b;
        ${definitions}

        def f(g: (Nat) -> Option(Nat), h: (Nat) -> Bool, k: (Nat) -> Bool, s: (Nat) -> Bool, y: Nat) -> Nat =>
            ${body};

        /std/print(Nat/to_str(f((n) => Option/some(n), (_) => true, (_) => true, (_) => true, 0)))
        "#,
            definitions,
            body
        )
    };
    let after = |asked: &str| {
        program(
            "def pick(o: Option(Nat), b: Bool) -> Bool => match o | some(_) => b | none() => false end;",
            &fill!(
                "match g(y) | none() => 0 | some(x) =>
                match pick(g(y), k(0)) | false => 0 | true =>
                    let w: Nat = match x | 0 => ${asked} 1 | _ + 1 => 2 end;
                    let _: Holds(k(0)) = True/qed();
                    w
                end
            end",
                asked
            ),
        )
    };
    let inside = |asked: &str| {
        program(
            "def pick(o: Option(Nat), k: (Nat) -> Bool) -> Bool => match o | some(n) => k(n) | none() => false end;",
            &fill!(
                "match g(y) | none() => 0 | some(x) =>
                match pick(g(y), k) | false => 0 | true =>
                    ${asked}
                    match x | 0 => let _: Holds(k(0)) = True/qed(); 1 | _ + 1 => 2 end
                end
            end",
                asked
            ),
        )
    };
    let through_another = |asked: &str| {
        program(
            "def pick(o: Option(Nat), b: Bool) -> Bool => match o | some(_) => b | none() => false end;
        def both(a: Bool, b: Bool) -> Bool => match a | true => b | false => false end;",
            &fill!(
                "match pick(g(y), k(0)) | false => 0 | true =>
                match g(y) | none() => 0 | some(x) =>
                    match both(k(0), s(0)) | false => 0 | true =>
                        ${asked}
                        match x | 0 => let _: Holds(s(0)) = True/qed(); 1 | _ + 1 => 2 end
                    end
                end
            end",
                asked
            ),
        )
    };
    let on_a_scrutinee = |asked: &str| {
        program(
            "def pick(o: Option(Nat), h: (Nat) -> Bool, b: Bool) -> Bool =>
            match o | some(n) => match h(n) | true => b | false => false end | none() => false end;",
            &fill!(
                "match g(y) | none() => 0 | some(n) =>
                match h(n) | false => 0 | true =>
                    match pick(g(y), h, k(0)) | false => 0 | true =>
                        let w: Nat = match n | 0 => ${asked} 1 | _ + 1 => 2 end;
                        let _: Holds(k(0)) = True/qed();
                        w
                    end
                end
            end",
                asked
            ),
        )
    };

    let unanswered = "let _: Eq()(same(k(5)), k(5)) = Eq/refl();";
    let on_k = ("Holds(k(0))", "Holds(k(1))");
    let on_s = ("| 0 => let _: Holds(s(0))", "| 0 => let _: Holds(s(1))");
    for (source, claim) in [
        (after(""), on_k),
        (after(unanswered), on_k),
        (inside(""), on_k),
        (inside("let _: Holds(k(x)) = True/qed();"), on_k),
        (through_another(""), on_s),
        (through_another("let _: Holds(s(0)) = True/qed();"), on_s),
        (on_a_scrutinee(""), on_k),
        (on_a_scrutinee(unanswered), on_k),
    ] {
        control(&source, b"1")
            .refused(&[claim])
            .by_elaborator_in("/f", mismatched);
    }
}

// A guard proves the same bound in every arm written inside it: where the guards stand, in an arm that solves a variable none of them names, and in one that solves a variable of theirs, by a case, by an equation or by the index of a value that is no variable. An arm that solves a variable holds every guard in its own frame, so each row but the first, which reads one guard alone, is a guard that says what it says only beside the ones before it: through one, through two, bound to a name, as the function one picks, written out after ones that decide it, and between two that are one. Each refusal asks for what no guard says, and is refused at every place.
#[test]
fn a_guard_proves_the_same_bound_in_every_arm_inside_it() {
    let places = [
        ("direct", "needs(q, m)"),
        ("unrelated", "match k | 0 => needs(q, m) | _ + 1 => 1 end"),
        ("own_n", "match n | 0 => 1 | _ + 1 => needs(q, m) end"),
        ("own_m", "match m | 0 => 1 | _ + 1 => needs(q, m) end"),
        ("joined_m", "match f | refl() => needs(q, m) end"),
        ("indexed_n", "match h(m) | refl() => needs(q, m) end"),
    ];
    let below = ["Holds(m < 4)", "Holds(m < 2)"];
    let rows: [(&[&str], [&str; 2]); 7] = [
        (&["match m < 3"], below),
        (&["match small(n)", "match said(n, m)"], below),
        (
            &[
                "match small(n)",
                "match held(q, n, m)",
                "match last(q, n, m)",
            ],
            below,
        ),
        (&["match small(n)", "let t = said(n, m); match t"], below),
        (
            &["match small(n)", "match said(n, m)", "match small(n)"],
            below,
        ),
        (
            &["match small(n)", "match picked(q, n)(m)"],
            ["Holds(q(m))", "Holds(q(m + 1))"],
        ),
        (
            &[
                "match small(n)",
                "match again(n)",
                "match hidden(q, n, m)",
                "match q(m) && m < 3",
            ],
            below,
        ),
    ];

    for (guards, [bound, unsaid]) in rows {
        let lemmas = places
            .map(|(place, inside)| {
                let body = guards.iter().rev().fold(inside.to_string(), |body, guard| {
                    format!("{guard} | true => {body} | false => 0 end")
                });
                fill!(
                    "
        def ${place}(q: (Nat) -> Bool, n: Nat, m: Nat, k: Nat, j: Nat, f: Eq()(j, m), h: (Nat) -> Eq()(n, 3)) -> Nat =>
            ${body};",
                    place,
                    body
                )
            })
            .concat();
        let refusals = control(
            &fill!(
                r#"
        use /std/{Bool, Eq, Nat}
        use /std/Bool/{Holds}

        def small(n: Nat) -> Bool => n < 5;
        def again(n: Nat) -> Bool => small(n);
        def said(n: Nat, m: Nat) -> Bool => match small(n) | true => m < 3 | false => false end;
        def held(q: (Nat) -> Bool, n: Nat, m: Nat) -> Bool => match small(n) | true => q(m) | false => false end;
        def last(q: (Nat) -> Bool, n: Nat, m: Nat) -> Bool => match held(q, n, m) | true => m < 3 | false => false end;
        def hidden(q: (Nat) -> Bool, n: Nat, m: Nat) -> Bool => match small(n) | true => q(m) && m < 3 | false => false end;
        def picked(q: (Nat) -> Bool, n: Nat) -> (Nat) -> Bool =>
            match small(n) | true => (m) => q(m) && m < 3 | false => (_) => false end;
        def needs(q: (Nat) -> Bool, m: Nat, @_: ${bound}) -> Nat => m;
        ${lemmas}

        /std/print("ok")
        "#,
                bound,
                lemmas
            ),
            b"ok",
        )
        .refused(&[(bound, unsaid)]);

        for (place, _) in places {
            refusals.by_elaborator_in(&format!("/{place}"), |error| {
                matches!(error, Error::UndischargedBound { .. })
            });
        }
    }
}

// A guard written between two matches an equation makes one reads the first alone: `small(g(y))` says `x < 5` and nothing of `z`. The matches are on two terms, `g(y)` and `g(w)`, since a second one on the first's own would take its name for the part. The arm on `e`, which makes `y` and `w` one, holds both in its own frame under one key, and `_asked` settles every guard there before the claim is put to one. The elaborator refuses what the guard does not say, so the refusal is not left to the certifier.
#[test]
fn a_guard_between_two_matches_an_equation_makes_one_reads_the_first() {
    control(
        r#"
        use /std/{Nat, Bool, Option, Eq}
        use /std/Option/{some, none}
        use /std/Bool/{True, Holds}

        def small(o: Option(Nat)) -> Bool => match o | some(n) => n < 5 | none() => false end;
        def same(o: Option(Nat)) -> Option(Nat) => o;

        def f(g: (Nat) -> Option(Nat), y: Nat, w: Nat, e: Eq()(y, w)) -> Nat =>
            match g(y)
            | none() => 0
            | some(x) =>
                match small(g(y))
                | false => 0
                | true =>
                    match g(w)
                    | none() => 0
                    | some(z) =>
                        match e
                        | refl() =>
                            let _asked: Eq()(same(g(5)), g(5)) = Eq/refl();
                            let _: Holds(x < 5) = True/qed();
                            1
                        end
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Holds(x < 5)", "Holds(z < 5)")])
    .by_elaborator_in("/f", mismatched);
}

// A binder is a proof by what every guard around it says, however early it is first asked about. `F(g(u))` is a proposition only where `g(u)` is `true`, so `w(h)` is `w(h1)` there. The arm of `e` types `h` again and restates the guards in their order, `tot(v, m)` over `w(h)` among them, which is older than the one on `g(u)`: settling it asks about `h` where that one is withheld. The control states the sort outright.
#[test]
fn a_binder_asked_about_before_its_sort_is_known_is_asked_again() {
    let program = |sort: &str, claimed: &str| {
        fill!(
            r#"
            use /std/{Io, Nat, Bool, Option, Eq}
            def Kind(b: Bool) -> Type => match b | true => Prop | false => Type end;
            def tot(o: Option(Nat), m: Nat) -> Nat => match o | none() => m | some(x) => x + m end;
            def f(F: (b: Bool) -> ${sort}, g: (Nat) -> Bool, m: Nat, u: Nat, v: Option(Nat)) -> Nat =>
                match tot(v, m)
                | 9 =>
                    match g(u)
                    | false => 0
                    | true =>
                        let go(w: (F(g(u))) -> Nat, h: F(g(u)), h1: F(g(u)), e: Eq()((v, u), (Option/some(w(h)), 0))) -> Nat =>
                            match e
                            | refl() =>
                                match w(h1)
                                | 4 => let _: Eq()(w(h), ${claimed}) = Eq/refl(); 1
                                | _ => 0
                                end
                            end;
                        1
                    end
                | _ => 0
                end;
            Io/pure(())
            "#,
            sort,
            claimed
        )
    };

    for sort in ["Kind(b)", "Prop"] {
        typecheck(&program(sort, "4")).unwrap_or_else(|error| panic!("{sort}: {error}"));
        let error = typecheck(&program(sort, "5")).expect_err("the call is no other number");
        assert!(!error.contains("certifier refusal"), "{error}");
    }
}

// Two guards an equation made one, each on one of its two variables, are two equations with one spelling in an arm that solves both variables, and either answers for the other.
#[test]
fn two_guards_an_equation_made_one_answer_in_a_split_on_the_variable_it_solved() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}
        use /std/Bool/{True, Holds}

        def lemma(g: (Nat) -> Bool, x: Nat, y: Nat, e: Eq()(x, y)) -> Nat =>
            match e
            | refl() =>
                match g(y)
                | false => 0
                | true =>
                    match g(x)
                    | false => 0
                    | true =>
                        match x
                        | 0 => 0
                        | w + 1 => let _p: Holds(g(y)) = True/qed(); 1
                        end
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Holds(g(y))", "Holds(g(8))")])
    .by_elaborator_in("/lemma", mismatched);
}

// A variable matched twice stands for what the first match made it, so a guard over it says after the second what it said before, asked of the variable, of a `let` that stands for it, or of the number the second arm writes it as.
#[test]
fn a_guard_over_a_variable_matched_twice_answers_after_the_second() {
    for (bound, matched) in [("", "x"), ("let a = x;", "a")] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Eq}

        def lemma(f: (Nat) -> Nat, x: Nat) -> Nat =>
            match x
            | 0 => 0
            | _ + 1 =>
                ${bound}
                match f(${matched})
                | 0 => 0
                | v + 1 =>
                    match ${matched}
                    | 0 => 0
                    | w + 1 =>
                        let _p: Eq()(f(x), v + 1) = Eq/refl();
                        let _q: Eq()(f(w + 1), v + 1) = Eq/refl();
                        1
                    end
                end
            end;

        /std/print("ok")
        "#,
                bound,
                matched
            ),
            b"ok",
        )
        .refused(&[("Eq()(f(w + 1), v + 1)", "Eq()(f(w), v + 1)")])
        .by_elaborator_in("/lemma", mismatched);
    }
}

// The same with the guard outside both matches, which each restates. The refusal claims what the guard never says.
#[test]
fn a_guard_outside_two_matches_on_one_variable_answers_after_the_second() {
    control(
        r#"
        use /std/{Nat, Eq}

        def lemma(f: (Nat) -> Nat, x: Nat) -> Nat =>
            match f(x)
            | 0 => 0
            | v + 1 =>
                match x
                | 0 => 0
                | _ + 1 =>
                    match x
                    | 0 => 0
                    | w + 1 => let _p: Eq()(f(x), v + 1) = Eq/refl(); 1
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(f(x), v + 1)", "Eq()(f(x), v + 2)")])
    .by_elaborator_in("/lemma", mismatched);
}

// A match on either of two variables an equation made one says its case of the other. The refusal claims it in the other arm.
#[test]
fn a_match_on_one_of_two_variables_an_equation_made_one_says_its_case_of_both() {
    for (matched, claimed) in [("x", "y"), ("y", "x")] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Bool, Eq}
        use /std/Bool/{True, Holds}

        def lemma(x: Bool, y: Bool, e: Eq()(x, y)) -> Nat =>
            match e
            | refl() =>
                match ${matched}
                | true => let _p: Holds(${claimed}) = True/qed(); 1
                | false => 0
                end
            end;

        /std/print("ok")
        "#,
                matched,
                claimed
            ),
            b"ok",
        )
        .refused(&[
            ("| true => let", "| false => let"),
            ("| false => 0", "| true => 0"),
        ])
        .by_elaborator_in("/lemma", mismatched);
    }
}

// The two names two matches give one predecessor are one by an equation between the values, taken between the matches or in the second.
#[test]
fn the_names_two_matches_give_one_predecessor_are_shown_one() {
    for (between, shown) in [
        ("let e: Eq()(x, u + 1) = Eq/refl();", "e"),
        ("", "Eq/refl()"),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Eq}

        def same(a: Nat, b: Nat, e: Eq()(a + 1, b + 1)) -> Eq()(a, b) =>
            match e | refl() => Eq/refl() end;
        def lemma(x: Nat) -> Nat =>
            match x
            | 0 => 0
            | u + 1 =>
                ${between}
                match x
                | 0 => 0
                | w + 1 => let _p: Eq()(w, u) = same(w, u, ${shown}); 1
                end
            end;

        /std/print("ok")
        "#,
                between,
                shown
            ),
            b"ok",
        )
        .refused(&[("Eq()(w, u)", "Eq()(w, u + 1)")])
        .by_elaborator_in("/lemma", mismatched);
    }
}

// A `let` matched twice is matched as what it stands for both times, so a guard over it, taken before either, still answers.
#[test]
fn a_guard_over_a_let_matched_twice_answers_after_the_second() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, Holds}

        def lemma(g: (Nat) -> Bool, f: (Nat) -> Nat, x: Nat) -> Nat =>
            let a = f(x);
            match g(a)
            | false => 0
            | true =>
                match a
                | 0 => 0
                | _ + 1 =>
                    match a
                    | 0 => 0
                    | w + 1 => let _p: Holds(g(a)) = True/qed(); 1
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Holds(g(a))", "Holds(g(w + 2))")])
    .by_elaborator_in("/lemma", mismatched);
}

// The same of a `let` over a variable already matched, whose guard is met by what its definition unfolds to.
#[test]
fn a_guard_on_a_definition_over_a_let_of_a_matched_variable_answers_after_the_second() {
    control(
        r#"
        use /std/{Nat, Eq}

        def via(f: (Nat) -> Nat, n: Nat) -> Nat => f(n);
        def lemma(f: (Nat) -> Nat, x: Nat) -> Nat =>
            match x
            | 0 => 0
            | _ + 1 =>
                let a = x;
                match via(f, a)
                | 0 => 0
                | v + 1 =>
                    match a
                    | 0 => 0
                    | w + 1 => let _p: Eq()(f(x), v + 1) = Eq/refl(); 1
                    end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(f(x), v + 1)", "Eq()(f(x), v + 2)")])
    .by_elaborator_in("/lemma", mismatched);
}

// The arm types the variable both names stand for at its case, as the certifier does, and leaves each name the type it was declared at: either answers `Is(dec(k))`, and the variable, which the arm holds to be `Is(dec(m))`, does not.
#[test]
fn a_match_on_one_of_two_variables_an_equation_made_one_types_what_both_stand_for() {
    let answered = control(
        r#"
        use /std/{Nat, Eq}

        def dec(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => k end;
        induct Is: (n: Nat) -> Type | is(m: Nat): (dec(m)) end
        def read(k: Nat, i: Is(dec(k)), j: Is(dec(k)), e: Eq()(i, j)) -> Is(dec(k)) =>
            match e | refl(@z) => match i | is(_) => j end end;

        /std/print("ok")
        "#,
        b"ok",
    );

    answered.edited(&[("is(_) => j", "is(_) => i")], b"ok");
    answered
        .refused(&[("is(_) => j", "is(_) => z")])
        .by_elaborator_in("/read", mismatched);
}
