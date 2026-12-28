//! Index inversion and K: what forces a binder, and what may not excuse an omitted arm.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// The large-elimination guard again, at its *singleton* rung. A one-constructor proposition may eliminate into data only when every payload binder is *pinned* by the constructor's index targets, as `Eq`'s `refl(@z) : (z, z)` recovers `z`; a payload that is a proof is not excused.
//
// Occurring in an index target is not the same as being determined by one. `blur` is constant, so `Loose(0)` is inhabited by `mk(0)` and by `mk(7)` alike, and no index tells them apart — proof irrelevance identifies the two inhabitants while `extract` would observe them apart, and the gap is a closed inhabitant of `False`. Both checkers decide the condition by the shared `pinned_by_targets` walk: a binder counts only when matching a value against the target recovers it, which `blur(a)` never does, where a syntactic occurrence test would read `a` as forced because it *occurs* in `blur(a)` and let this program print "FORGED".
//
// The two ends of the discrimination are covered alongside: the same declaration with target `(0)` is rejected below, and `(a)` is a genuinely forced binder that must stay accepted. The control's target is the binder itself, which forces it.
#[test]
fn a_non_injective_index_target_does_not_force_its_binder() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{False}

        def blur(a : Nat) -> Nat => 0;

        induct Loose : (n : Nat) -> pub Prop
        | mk(a : Nat) : (a)
        end

        def extract(p : Loose(0)) -> Nat =>
            match p
            | mk(a) => a
            end;

        let same = Loose/mk(0);

        let boom = extract;

        /std/print(Nat/to_str(extract(Loose/mk(0))))
        "#,
        b"0",
    )
    .refused(&[
        ("mk(a : Nat) : (a)", "mk(a : Nat) : (blur(a))"),
        ("let same = Loose/mk(0);", "def same : Eq()(Loose/mk(0), Loose/mk(7)) = Eq/refl();"),
        ("let boom = extract;", "def boom : False =\n            Eq/subst((n : Nat) => match n | 0 => {} | _ => False end,\n                     Eq/cong(extract, same),\n                     ());"),
    ])
    .by_elaborator_in("/extract", |error| {
        matches!(error, Error::LargeElimOfProp { .. })
    });
}

// Proof irrelevance and index inversion disagree about a `Prop`-valued index, and the disagreement is a closed inhabitant of `False`. Conversion identifies `Two/a()` with `Two/b()` — any two inhabitants of a proposition are equal — so `Ind(Two/a())` and `Ind(Two/b())` are the same type and `coerce` is well typed. Inversion decides a case is impossible by *syntactic* constructor clash (`invert_indices` decomposes constructor forms and clashes on distinct tags, with no sort condition), so it reads `only`'s target `Two/a()` against the actual index `Two/b()` as disjoint and accepts the arm-less elimination as vacuous — at a type conversion just proved inhabited.
//
// Without the rule that refuses it, this source compiles, the compile path certifies `let /bad : False = boom(coerce(only()))`, and running it traps at the `unreachable` the vacuous elimination emits, which is the runtime witness that the impossibility claim is false. The rule: a clash may only be concluded at a position whose type distinguishes its inhabitants, and the shared walk both checkers reach decides that from the declaration's own `result_sort` (`curios-analysis/src/invert.rs`), deriving nothing at all — no clash, no equations — at a `Prop`-valued position.
//
// The refusal is the coverage rule's: with the clash retracted, `only` is an ordinary reachable constructor, and an elimination with no arm for it is missing one it cannot prove absent. The control's `Two` is relevant, so its constructors clash and the elimination is vacuous.
#[test]
fn a_proposition_valued_index_cannot_make_an_elimination_vacuous() {
    control(
        r#"
        use /std/Bool/{False}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Ind : (x : Two) -> pub Type
        | only() : (Two/a())
        end

        def boom(w : Ind(Two/b())) -> False =>
            match w
            end;

        let coerce = Ind/only;

        let bad = boom;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let coerce = Ind/only;",
            "def coerce(w : Ind(Two/a())) -> Ind(Two/b()) => w;",
        ),
        (
            "let bad = boom;",
            "def bad : False = boom(coerce(Ind/only()));",
        ),
    ])
    .by_elaborator_in(
        "/boom",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The same disagreement through coverage rather than vacuity, which is why the fix belongs in the shared walk and not at one of its callers: here the elimination has an arm, and it is the *omitted* one that inversion wrongly excuses. `Ind/right()` inhabits `Ind(Two/a())` by the same conversion, so the match falls through every arm it enumerated. The control's `Two` is relevant, so `right` clashes and its arm is excused.
#[test]
fn a_proposition_valued_index_cannot_excuse_an_omitted_arm() {
    control(
        r#"
        use /std/{Nat}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Ind : (x : Two) -> pub Type
        | left() : (Two/a())
        | right() : (Two/b())
        end

        def f(w : Ind(Two/a())) -> Nat =>
            match w
            | left() => 0
            end;

        let coerce = Ind/right;

        /std/print(Nat/to_str(f(Ind/left())))
        "#,
        b"0",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let coerce = Ind/right;",
            "def coerce(w : Ind(Two/b())) -> Ind(Two/a()) => w;",
        ),
        ("f(Ind/left())", "f(coerce(Ind/right()))"),
    ])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The same rule one decomposition step down, which is where its implementation could most plausibly have parted from its statement. `invert_indices` decides the `Prop` condition from the *family of the values being compared* rather than from the declared type of the position, and it decides it wherever the recursion reaches rather than only at the top of one: here `Pair` is relevant and the `Two` it carries is not, so the condition has to fire inside a matching constructor's payload. Read off the index domain instead — `Pair : Type`, therefore relevant — or applied only at `top`, `Two/a()` against `Two/b()` would clash at depth as it would at the surface, and both routes below would be closed inhabitants of `False`.
//
// Both are refused, and `coerce` elaborates in each: conversion identifies the two `Ind` instances through the nested proof, so the premise each exploit needs is available and inversion's refusal to clash on it is the only thing in the way. The probes are recorded so the rung is not re-attacked. The control's `Two` is relevant, so the clash at depth makes the elimination vacuous.
#[test]
fn a_nested_proposition_valued_index_cannot_make_an_elimination_vacuous() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Pair : pub Type
        | mk(n : Nat, p : Two)
        end

        induct Ind : (x : Pair) -> pub Type
        | only() : (Pair/mk(0, Two/a()))
        end

        def boom(w : Ind(Pair/mk(0, Two/b()))) -> False =>
            match w
            end;

        let coerce = Ind/only;

        let bad = boom;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let coerce = Ind/only;",
            "def coerce(w : Ind(Pair/mk(0, Two/a()))) -> Ind(Pair/mk(0, Two/b())) => w;",
        ),
        (
            "let bad = boom;",
            "def bad : False = boom(coerce(Ind/only()));",
        ),
    ])
    .by_elaborator_in(
        "/boom",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

#[test]
fn a_nested_proposition_valued_index_cannot_excuse_an_omitted_arm() {
    control(
        r#"
        use /std/{Nat}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Pair : pub Type
        | mk(n : Nat, p : Two)
        end

        induct Ind : (x : Pair) -> pub Type
        | left()  : (Pair/mk(0, Two/a()))
        | right() : (Pair/mk(0, Two/b()))
        end

        def f(w : Ind(Pair/mk(0, Two/a()))) -> Nat =>
            match w
            | left() => 0
            end;

        let coerce = Ind/right;

        /std/print(Nat/to_str(f(Ind/left())))
        "#,
        b"0",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let coerce = Ind/right;",
            "def coerce(w : Ind(Pair/mk(0, Two/b()))) -> Ind(Pair/mk(0, Two/a())) => w;",
        ),
        ("f(Ind/left())", "f(coerce(Ind/right()))"),
    ])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// Coverage's *accepting* rung: an omitted arm excused because its index target genuinely clashes with the scrutinee's. Every fixture above asserts the refusing direction, so a change that made every absent arm mandatory would break nothing else in this file. `AN_EMPTY_PROPOSITION_STILL_ELIMINATES_INTO_DATA` is not this control: a family with no constructors leaves the coverage loop with nothing to iterate, so it exercises the loop's absence rather than its verdict.
//
// It is deliberately the nested shape, which is what discriminates the two refusals above rather than merely sitting beside them: the clash is at the same depth and differs only in that `Pair/mk(0)` and `Pair/mk(1)` are values a program can tell apart.
#[test]
fn a_nested_relevant_clash_still_excuses_an_omitted_arm() {
    assert_eq!(
        run(A_NESTED_RELEVANT_CLASH_STILL_EXCUSES_AN_OMITTED_ARM),
        b"0"
    );
}

// The conflict rule through a *non-linear* target. `Eq`'s `refl(@z) : (z, z)` mentions its binder twice, so against `Eq()(false, true)` no position clashes on its own: each solves `z`, to `false` and to `true`. The deletion rule reconciles a binder forced twice, and where the two forcings definitely clash the case is unreachable — each was reached by injective steps, so the arm needs `false` to be `true`. Stated over a literal, two constructors, a closed `Nat` pair, an open successor, a parameterized family and an equality the program declares itself, since the rule is the walk's and not `Eq`'s.
#[test]
fn a_clash_between_two_forcings_of_one_binder_excuses_the_arm() {
    assert_eq!(
        run(A_CLASH_BETWEEN_TWO_FORCINGS_OF_ONE_BINDER_EXCUSES_THE_ARM),
        b"ok"
    );
}

// The control the rule above is most dangerous without, and the exploit it would be: `Two/a()` and `Two/b()` are distinct constructors, and they are proofs, so `Eq/refl()` inhabits `Eq()(Two/a(), Two/b())` by irrelevance. Reading the two forcings as a clash would make `absurd` total on an inhabited type, and `forged` a closed inhabitant of `False`. Two things stand in the way and either suffices: the forcings *convert* at `Two`, so the deletion rule keeps one before a clash is ever asked for; and the walk that would answer the clash reads the family's sort before its tags.
//
// The two are independent rather than one guard stated twice, as mutation at the unifier itself shows, in `curios-analysis`'s `tests/driven/forcing.rs`: with the sort test removed the proposition's verdict does not move, conversion answering first; with the clash asked before conversion it does not move either, the sort test answering; with both gone the case is reported unreachable and `a_binder_forced_twice_survives_only_when_its_forcings_convert` fails on it. The control's `Two` is relevant, so the two forcings clash and the arm is excused.
#[test]
fn two_proofs_forced_on_one_binder_do_not_clash() {
    control(
        r#"
        use /std/Bool/{False}

        induct Same(@P: Type): (P, P) -> pub Prop | same(@p: P): (p, p) end

        induct Two : pub Type
        | a()
        | b()
        end

        def absurd(h : Same()(Two/a(), Two/b())) -> False =>
            match h end;

        let forged = absurd;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Same(@P: Type)", "Same(@P: Prop)"),
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let forged = absurd;",
            "def forged : False = absurd(Same/same());",
        ),
    ])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The same conflict met from the scrutinee's side. `mk()` targets `(0, 1)` and the scrutinee's indices are `(n, n)`, one variable twice, so no position clashes on its own: `n` is solved to `0`, and the second position, read through that solution, is `0 ~ 1`, which clashes as two forcings of one binder do: no value of `Two(n, n)` is `mk()`, whatever `n` is. Both checkers ask an absent arm by the call a written arm is specialized by, so an arm may be left out exactly where the certifier would type none of it — a goal the case would refine among them, where a written arm has no body.
#[test]
fn a_variable_of_the_indices_forced_two_ways_excuses_the_arm() {
    assert_eq!(
        run(A_VARIABLE_OF_THE_INDICES_FORCED_TWO_WAYS_EXCUSES_THE_ARM),
        b"ok"
    );
}

// The control that direction is most dangerous without, and the exploit it would be. `Two/a()` and `Two/b()` are proofs, so `Apart/apart()` inhabits `Apart(x, x)` for every `x` by irrelevance; reading the two forcings of `x` as a clash would make `absurd` total on an inhabited type and `forged` a closed inhabitant of `False`. The forcings convert at `Two`, so the deletion rule keeps one before a clash is asked for, and the walk that would answer the clash reads the family's sort before its tags. The second fixture puts the proofs one constructor down, under a relevant `Wrap`, where the two forcings convert through their payloads. Each control's `Two` is relevant, so the two forcings clash and the arm is excused.
#[test]
fn two_proofs_forced_on_one_variable_of_the_indices_do_not_clash() {
    control(
        r#"
        use /std/Bool/{False}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Apart : (x : Two, y : Two) -> pub Type
        | apart() : (Two/a(), Two/b())
        end

        def absurd(x : Two, h : Apart(x, x)) -> False =>
            match h end;

        let forged = absurd;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let forged = absurd;",
            "def forged : False = absurd(Two/a(), Apart/apart());",
        ),
    ])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
    control(
        r#"
        use /std/Bool/{False}

        induct Two : pub Type
        | a()
        | b()
        end

        induct Wrap : pub Type
        | wrap(p : Two)
        end

        induct Apart : (x : Wrap, y : Wrap) -> pub Type
        | apart() : (Wrap/wrap(Two/a()), Wrap/wrap(Two/b()))
        end

        def absurd(w : Wrap, h : Apart(w, w)) -> False =>
            match h end;

        let forged = absurd;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("induct Two : pub Type", "induct Two : pub Prop"),
        (
            "let forged = absurd;",
            "def forged : False = absurd(Wrap/wrap(Two/a()), Apart/apart());",
        ),
    ])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// A variable forced twice to one value is forced once. `Two(m, m + 1)` against `(0, 1)` solves `m` to `0` from either position, so the case is reachable, at `m` zero, and its arm stays mandatory: excused, `absurd(0, Two/mk())` would be a closed inhabitant of `False`. The control forces `m` to `0` and to minus one, which clash.
#[test]
fn a_variable_of_the_indices_forced_to_one_value_twice_does_not_clash() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}

        induct Two : (a : Nat, b : Nat) -> Type
        | mk() : (0, 1)
        end

        def absurd(m : Nat, x : Two(m, m + 2)) -> False =>
            match x end;

        let forged = absurd;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Two(m, m + 2)", "Two(m, m + 1)"),
        (
            "let forged = absurd;",
            "def forged : False = absurd(0, Two/mk());",
        ),
    ])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// Short of a definite clash the pair is dropped and the arm stays mandatory. A variable may yet be `red()`. The control's two colours are both closed, and clash.
#[test]
fn an_open_forcing_does_not_clash() {
    control(
        r#"
        use /std/{Eq}
        use /std/Bool/{False}

        induct Color : pub Type
        | red()
        | green()
        end

        def absurd(c : Color, h : Eq()(Color/green(), Color/red())) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(Color/green(), Color/red())", "Eq()(c, Color/red())")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// An opaque function may send `0` and `1` to one value, so its two applications neither convert nor clash. The control's successor of an application clashes with zero.
#[test]
fn two_applications_of_one_opaque_function_do_not_clash() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{False}

        def absurd(f : (Nat) -> Nat, h : Eq()(f(0) + 1, 0)) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(f(0) + 1, 0)", "Eq()(f(0), f(1))")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// `x * 2 + 1` is never `y * 2`, and no index clashes to say so: a comparison of the two is stuck, and inversion reads no divisor their coefficients share. The match leaves its case to no arm because the facts in scope refute it, the equation among them, and what closes it is the proof the elaborator writes: `curios-cert`'s `an_absent_arm_apart_by_a_divisor_is_refused` holds an absent arm with no such proof to the certifier alone. The refusal's equation has a solution, `x = 1` and `y = 1`.
#[test]
fn a_parity_disagreement_is_refuted_by_the_facts_and_no_clash() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{False}

        def absurd(x : Nat, y : Nat, h : Eq()(x * 2 + 1, y * 2)) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(x * 2 + 1, y * 2)", "Eq()(x * 2 + 1, y * 3)")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// A successor's clash with nought, at the arm whose guard is the whole of its soundness. The peel both checkers read concludes impossibility only where one side is nought and the other shows a successor; a truncated difference shows none, and `a - 1` is `0` at `a` zero and at `a` one. Read as a positive floor — the summand answering where the constant is asked about — the arm would be excused and `absurd(0, Eq/refl())` would be a closed inhabitant of `False`. The control's successor clashes with zero.
#[test]
fn a_truncated_difference_does_not_clash_with_zero() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{False}

        def absurd(a : Nat, h : Eq()(a + 1, 0)) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(a + 1, 0)", "Eq()(a - 1, 0)")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The one place the two numeric carriers' clashes must part. ℕ's rests on every summand being at least zero, so a successor facing nought is impossible — which is `a_clash_between_two_forcings_of_one_binder_excuses_the_arm`'s `absurd_successor`, and must stay accepted. An `Int` summand may be negative, so `i + +1` is `+0` at `i` minus one, and two integers clash only where both are constants. ℕ's rule read at ℤ would excuse this arm and prove `False` at `absurd(-1, Eq/refl())`. The control's two `Int` constants clash.
#[test]
fn an_int_successor_does_not_clash_with_zero() {
    control(
        r#"
        use /std/{Eq, Int}
        use /std/Bool/{False}

        def absurd(i : Int, h : Eq()(+1, +0)) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(+1, +0)", "Eq()(i + +1, +0)")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The same question at a sequence carrier, where the strip decides a residual against the empty value by whether anything left in it has a positive length. A window has none to state: `Bytes/slice(b, 0, n)` is the empty value at `n` zero, so a run or a single element clashes with `0x[]` and a window does not. Counted positive, the arm would be excused and `absurd(0x[], 0, Eq/refl())` would prove `False`. The control's window follows a byte, a run opening with a generator, which clashes with `0x[]`.
#[test]
fn a_window_that_may_be_empty_does_not_clash_with_the_empty_value() {
    control(
        r#"
        use /std/{Eq, Nat, Bytes}
        use /std/Bool/{False, Holds}

        def absurd(
            b : Bytes,
            n : Nat,
            @ok : Holds(0 + n <= Bytes/length(b)),
            h : Eq()(0x[0x01, ..Bytes/slice(b, 0, n)], 0x[]),
        ) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "Eq()(0x[0x01, ..Bytes/slice(b, 0, n)], 0x[])",
        "Eq()(Bytes/slice(b, 0, n), 0x[])",
    )])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The strip where a chunk faces a run: `0x[..b, 0x01]` opens with an opaque operand and `0x[0x01, ..c]` with a byte, so the two share no certain prefix and the pair is handed on rather than clashed. They are one value wherever `b` and `c` are both empty, which is what makes a clash here a `False` rather than imprecision. The control's two values each open with a byte, and the bytes differ.
#[test]
fn a_value_extended_at_one_end_does_not_clash_with_one_extended_at_the_other() {
    control(
        r#"
        use /std/{Eq, Bytes}
        use /std/Bool/{False}

        def absurd(b : Bytes, c : Bytes, h : Eq()(0x[0x02, ..b], 0x[0x01, ..c])) -> False =>
            match h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("0x[0x02, ..b]", "0x[..b, 0x01]")])
    .by_elaborator_in(
        "/absurd",
        |error| matches!(error, Error::MatrixUncovered { indices, .. } if !indices.is_empty()),
    );
}

// The strip's accepting rung, as `an_unmentioned_payload_binder_is_not_forced` is the pinning rule's: a byte an opaque tail follows is a generator wherever that tail stands, so the run clashes with the empty value and the arm is excused. Without it a strip that read every sequence residual as undecided would satisfy the two refusals above and nothing else here would notice.
#[test]
fn a_positive_segment_still_clashes_with_the_empty_value() {
    assert_eq!(
        run(A_POSITIVE_SEGMENT_STILL_CLASHES_WITH_THE_EMPTY_VALUE),
        b"ok"
    );
}

// The lower end of that discrimination: drop `a` from the index target and the guard fires. Without this, a fix could "close" the hole above by rejecting every indexed proposition and nothing here would notice. The control's target is the binder itself, which forces it.
#[test]
fn an_unmentioned_payload_binder_is_not_forced() {
    control(
        r#"
        use /std/{Nat}

        induct Tight : (n : Nat) -> pub Prop
        | mk(a : Nat) : (a)
        end

        def extract(p : Tight(7)) -> Nat =>
            match p
            | mk(a) => a
            end;

        /std/print(Nat/to_str(extract(Tight/mk(7))))
        "#,
        b"7",
    )
    .refused(&[
        ("mk(a : Nat) : (a)", "mk(a : Nat) : (0)"),
        ("extract(p : Tight(7))", "extract(p : Tight(0))"),
    ])
    .by_elaborator_in("/extract", |error| {
        matches!(error, Error::LargeElimOfProp { .. })
    });
}

// The singleton rung's side condition at its other half: a payload that is *itself a type*. `mk(A : Type)` pins nothing, so eliminating a `Box` recovers the type it was built with while irrelevance says every `Box` is the same one — `Eq/cong` then equates any two types and `Eq/subst` transports `0` into `False`.
//
// The elaborator refuses at `unbox`, so the items after it never elaborate; they document the route rather than being checked. The certifier holds the same rule by the same walk, `wholly_pinned`: a payload no index pins is refused whatever its type is, and that erasure deletes a type excuses none, since erasure is what the runtime observes and not what conversion observes.
//
// No surface program reaches that gate. The executable guarantee therefore lives beside the rule: `curios_cert::recheck::proposition_tests::a_derivation_through_a_type_carrying_proposition_is_refused` holds the whole derivation shut, and the fixtures in `curios_cert::certifier::infer::eliminate::large_elimination_tests` hold the guard at a payload that is a type, a proposition and a proof. The control's `Box` is relevant, and the same derivation at one type stands.
#[test]
fn a_singleton_carrying_a_type_does_not_eliminate_into_a_type() {
    control(
        r#"
        use /std/{Eq, Nat}
        use /std/Bool/{False}

        induct Box : pub Type
        | mk(A : Type)
        end

        def unbox(b : Box) -> Type =>
            match b
            | mk(A) => A
            end;

        def boxes_equal(A : Type) -> Eq()(Box/mk(A), Box/mk(A)) => Eq/refl();

        def types_equal(A : Type) -> Eq()(A, A) =>
            Eq/cong(unbox, boxes_equal(A));

        def kept : Nat =
            Eq/subst((t : Type) => t, types_equal(Nat), 0);

        /std/print(Nat/to_str(kept))
        "#,
        b"0",
    )
    .refused(&[
        ("induct Box : pub Type", "induct Box : pub Prop"),
        (
            "boxes_equal(A : Type) -> Eq()(Box/mk(A), Box/mk(A))",
            "boxes_equal(A : Type, B : Type) -> Eq()(Box/mk(A), Box/mk(B))",
        ),
        (
            "types_equal(A : Type) -> Eq()(A, A)",
            "types_equal(A : Type, B : Type) -> Eq()(A, B)",
        ),
        ("boxes_equal(A))", "boxes_equal(A, B))"),
        ("def kept : Nat", "def bad : False"),
        ("types_equal(Nat)", "types_equal(Nat, False)"),
        ("Nat/to_str(kept)", "\"FORGED\""),
    ])
    .by_elaborator_in("/unbox", |error| {
        matches!(error, Error::LargeElimOfProp { .. })
    });
}

// An arm learns an outer variable from inside an index, as the certifier's arm rule does. `one()` targets `1` and the scrutinee's actual index is `n + 1`, so inside the arm `n` is `0`, and `Eq/refl()` inhabits `Eq()(n, 0)`. Both checkers solve an arm's index equations with the shared `curios_analysis::solve_indices`, which reaches the `n` inside `n + 1` where binding an index only when it is itself a variable would not. The refusal is the same arm claiming `Eq()(n, 1)`, which learning `n := 0` must refuse, its goal stated as it was written, and the pair it parts on as the arm sees it, `0` against `1`.
#[test]
fn an_arm_learns_an_outer_variable_inside_an_index() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct One : (k : Nat) -> Type
        | one() : (1)
        end

        def zero_below(n : Nat, x : One(n + 1)) -> Eq()(n, 0) =>
            match x | one() => Eq/refl() end;

        let _ = zero_below(0, One/one());
        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("def zero_below(n : Nat, x : One(n + 1)) -> Eq()(n, 0) =>", "def one_below(n : Nat, x : One(n + 1)) -> Eq()(n, 1) =>"),
        ("        let _ = zero_below(0, One/one());\n", ""),
    ])
    .by_elaborator_in(
        "/one_below",
        |error| matches!(error, Error::TypeMismatch { expected, parted: Some(parted), .. } if pinned(expected) == "/sys/Eq(Nat)(n, 1)" && parted.pair.each_ref().map(pinned) == ["0", "1"]),
    );
}

// An arm whose index equations clash re-types no local, in either checker. `mk()` targets `(0, 1)` and the scrutinee's indices are `(n, n)`, so the case is unreachable and its written arm is checked as written: its goal is the ambient `Eq()(n, 7)` taken at the case, `Eq()(0, 7)`, and `h` keeps its type `Eq()(n, 7)`. Both re-type by the shared `curios_analysis::retyped` over the solution the case actually has, which a clash leaves empty, so the refusal is the elaborator's; re-typing by the goal's own substitution would re-type `h` to `Eq()(0, 7)`, accept the arm, and hand the certifier a program it refuses.
#[test]
fn a_dead_arm_retypes_no_local() {
    control(
        r#"
        use /std/{Nat, Eq}

        induct Two : (a : Nat, b : Nat) -> Type
        | mk() : (0, 1)
        end

        def f(n : Nat, h : Eq()(n, 7), x : Two(n, n + 1)) -> Eq()(n, 7) =>
            match x | mk() => h end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Two(n, n + 1)", "Two(n, n)"),
    ])
    .by_elaborator_in(
        "/f",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/sys/Eq(Nat)(0, 7)"),
    );
}

// A scrutinee an arm holds at its case's type stays at it under an arm further in, whatever that one solves: over `V(g(h))` and the case `at(f, k) : V(f(k))`, whose equation nothing takes apart, `i` is a `V(f(k))` once `h` is solved too, and no `V(g(0))`, which is the type it was declared at.
#[test]
fn a_scrutinee_keeps_its_cases_type_under_a_further_arm() {
    control(
        r#"
        use /std/{Nat}

        induct V: (Nat) -> pub Type
        | at(f: (Nat) -> Nat, k: Nat): (f(k))
        end

        def takes(@n: Nat, _: V(n)) -> Nat => 0;

        def held(g: (Nat) -> Nat, h: Nat, i: V(g(h))) -> Nat =>
            match i
            | at(f, k) =>
                match h
                | 0 => takes(@f(k), i)
                | _ => 0
                end
            end;

        /std/print(Nat/to_str(held((n) => n, 0, V/at((n) => n, 0))))
        "#,
        b"0",
    )
    .refused(&[("takes(@f(k), i)", "takes(@g(0), i)")])
    .by_elaborator_in("/held", |error| matches!(error, Error::TypeMismatch { .. }));
}

// A second match on a variable an arm around it solved solves nothing, so its arm at the other case, which no value takes, reads each local as the arm around does: one bound outside both matches or between them, its type naming the variable or a `let` of it. A local answers for itself there, at the goal the match stands at, stated outside both matches or between them. Each refusal reads one, or answers the goal, as the case the arm is written at.
#[test]
fn an_arm_no_value_takes_is_typed_in_the_scope_it_stands_in() {
    for (bound, matched) in [("", "b"), ("let a = b;", "a")] {
        let program = control(
            &fill!(
                r#"
        use /std/{Bool, Nat, Option}
        use /std/Bool/{True, Holds}

        def At(b: Bool) -> Type => match b | true => Option(Nat) | false => {Nat, Nat} end;

        def held(x: Option(Nat)) -> Nat => match x | some(n) => n | none() => 0 end;
        def paired(x: {Nat, Nat}) -> Nat => x.0 + x.1;
        def pair: {Nat, Nat} = (0, 0);

        def itself(b: Bool, x: At(b)) -> At(b) =>
            match b
            | true => ${bound} match ${matched} | true => x | false => x end
            | false => x
            end;

        def stated(b: Bool, x: At(b)) -> At(b) =>
            match b
            | true =>
                ${bound}
                let read(z: At(${matched})) -> At(${matched}) => match ${matched} | true => z | false => z end;
                read(x)
            | false => x
            end;

        def outside(b: Bool, x: At(b)) -> Nat =>
            match b
            | true => ${bound} match ${matched} | true => 0 | false => held(x) end
            | false => paired(x)
            end;

        def between(b: Bool, x: At(b)) -> Nat =>
            match b
            | true =>
                ${bound}
                let read(y: At(${matched})) -> Nat => match ${matched} | true => 3 | false => held(y) end;
                read(x)
            | false => paired(x)
            end;

        def proved(b: Bool, p: Holds(b), x: At(b)) -> Nat =>
            match p | refl() => ${bound} match ${matched} | false => held(x) | true => 4 end end;

        /std/print(Nat/to_str(held(itself(true, Option/some(1))) + between(true, Option/some(3)) + outside(false, (1, 2)) + proved(true, True/qed(), Option/some(9))))
        "#,
                bound,
                matched
            ),
            b"11",
        );
        for (at, reads, other) in [
            ("/outside", "held(x) end", "paired(x) end"),
            ("/between", "held(y) end", "paired(y) end"),
            ("/stated", "false => z end", "false => pair end"),
            ("/proved", "held(x) | true", "paired(x) | true"),
        ] {
            program
                .refused(&[(reads, other)])
                .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
        }
    }
}

// An arm of a match that stands over a solved variable is typed at its case by both checkers, whatever name the goal was stated over. `refl()` solves `o` to `some(f(0))` by way of the equation's own side, so the goal names that side and no `o`, and the arm `some(b)` answers an `Is(some(b))`; so does each arm of a match on a number, `f(0) + 1`. Nothing in the arm says that `b` is `f(0)`, so a local of the type the match stands at is refused there, by the elaborator. It is taken where the equation names the payload, whose match is its arm, and where nothing is matched again.
#[test]
fn an_arm_over_a_solved_value_is_typed_at_its_case_however_the_goal_names_it() {
    let program = control(
        r#"
        use /std/{Eq, Nat, Option}
        use /std/Option/{some, none}

        induct Is: (o: Option(Nat)) -> Type
        | is(o: Option(Nat)): (o)
        end
        induct At: (n: Nat) -> Type
        | at(n: Nat): (n)
        end

        def called(o: Option(Nat), f: (Nat) -> Nat, e: Eq()(o, some(f(0))), z: Is(o)) -> Is(o) =>
            match e | refl() => match o | none() => z | some(b) => Is/is(some(b)) end end;

        def counted(n: Nat, f: (Nat) -> Nat, e: Eq()(n, f(0) + 1), z: At(n)) -> At(n) =>
            match e | refl() => match n | 0 => At/at(0) | k + 1 => At/at(k + 1) end end;

        def named(o: Option(Nat), m: Nat, e: Eq()(o, some(m)), z: Is(o)) -> Is(o) =>
            match e | refl() => match o | none() => z | some(b) => z end end;

        def once(o: Option(Nat), f: (Nat) -> Nat, e: Eq()(o, some(f(0))), z: Is(o)) -> Is(o) =>
            match e | refl() => z end;

        /std/print("ok")
        "#,
        b"ok",
    );

    for (at, answered, other) in [
        ("/called", "Is/is(some(b))", "z"),
        ("/counted", "At/at(k + 1)", "At/at(k)"),
    ] {
        program
            .refused(&[(answered, other)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// The goal of such an arm is told in its author's words: a `let` that holds nothing of the value keeps its name beside the case.
#[test]
fn the_goal_of_an_arm_over_a_solved_value_keeps_the_names_beside_it() {
    let report = error(
        r#"
        use /std/{Eq, Nat, Option}
        use /std/Option/{some, none}

        induct Is: (a: Option(Nat), b: Option(Nat)) -> Type
        | is(a: Option(Nat), b: Option(Nat)): (a, b)
        end

        def shown(o: Option(Nat), f: (Nat) -> Nat, e: Eq()(o, some(f(0)))) -> Nat =>
            let step: Option(Nat) = some(f(f(f(1))));
            let _r: Is(step, o) = match e | refl() => match o | none() => ? | some(b) => ? end end;
            1;

        /std/print("ok")
        "#,
    );

    assert!(report.contains("`Is(step, some(b))` expected"), "{report}");
}

// A name that holds a part of the value is read with it. The arm `som(w)` puts its case in the goal for `q`, and `refl()` makes `w` be the `f(0)` that `o` holds, so the goal holds the value of `o` twice, once with a name inside it, and the certifier puts the case of `o` for both. An answer that keeps the first as it was is the elaborator's to refuse.
#[test]
fn an_arm_over_a_solved_value_is_typed_at_its_case_where_a_name_holds_a_part_of_the_value() {
    control(
        r#"
        use /std/{Eq, Nat}

        induct May: Type | non() | som(n: Nat) end
        use /May/{non, som}

        induct Is: (a: May, b: May) -> Type | is(a: May, b: May): (a, b) end

        def parted(o: May, q: May, f: (Nat) -> Nat, e: Eq()(o, som(f(0))), d: (w: Nat) -> Eq()(w, f(0)), z: Is(q, o)) -> Is(q, o) =>
            match e
            | refl() =>
                match q
                | non() => z
                | som(w) => match d(w) | refl() => match o | non() => z | som(b) => Is/is(som(b), som(b)) end end
                end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Is/is(som(b), som(b))", "Is/is(som(f(0)), som(b))")])
    .by_elaborator_in("/parted", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// The same whatever is matched twice: an arm around the match says the case of a call, a field and a comparison as it does of a variable, so the arm of another is typed where the match stands, and a local answers for itself in it.
#[test]
fn an_arm_another_around_it_rules_out_is_typed_where_its_match_stands() {
    for (binders, matched) in [
        ("f: (Nat) -> Bool", "f(0)"),
        ("p: {Bool, Nat}", "p.0"),
        ("n: Nat, m: Nat", "n < m"),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Bool, Nat, Option}

        def At(b: Bool) -> Type => match b | true => Option(Nat) | false => {Nat, Nat} end;
        def pair: {Nat, Nat} = (0, 0);

        def itself(${binders}, x: At(${matched})) -> At(${matched}) =>
            match ${matched}
            | true => match ${matched} | true => x | false => x end
            | false => x
            end;

        /std/print("ok")
        "#,
                binders,
                matched
            ),
            b"ok",
        )
        .refused(&[("| false => x end", "| false => pair end")])
        .by_elaborator_in("/itself", |error| {
            matches!(error, Error::TypeMismatch { .. })
        });
    }
}

// A constructor alone tells it, whatever its value holds: a match on `some(f(0))` stands, since it is what computes `f(0)`, and its `none()` arm is typed where it stands, whether the value is written in the match or a `let` names it.
#[test]
fn an_arm_a_written_constructor_rules_out_is_typed_where_its_match_stands() {
    for (bound, matched) in [
        ("", "some(f(0))"),
        ("let o: Option(Nat) = some(f(0));", "o"),
    ] {
        control(
            &fill!(
                r#"
        use /std/{Nat, Option}
        use /std/Option/{some, none}

        def At(o: Option(Nat)) -> Type => match o | some(_) => Option(Nat) | none() => {Nat, Nat} end;

        def held(x: Option(Nat)) -> Nat => match x | some(n) => n | none() => 0 end;
        def paired(x: {Nat, Nat}) -> Nat => x.0 + x.1;

        def read(f: (Nat) -> Nat, x: At(some(f(0)))) -> Nat =>
            ${bound}
            match ${matched} | none() => held(x) | some(b) => b end;

        /std/print(Nat/to_str(read((n) => n + 2, none())))
        "#,
                bound,
                matched
            ),
            b"2",
        )
        .refused(&[("none() => held(x)", "none() => paired(x)")])
        .by_elaborator_in("/read", |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// What a scrutinee computes to is asked only where a case is left to no arm, so it types none: the arm `green()` answers what the result is at `green()`, whether or not the match writes `blue()`.
#[test]
fn an_arm_is_typed_alike_whether_or_not_another_is_written() {
    let program = control(
        r#"
        use /std/{Bool, Nat, Str}

        induct Three: Type | red() | green() | blue() end

        def Of(t: Three) -> Type => match t | red() => Nat | green() => Bool | blue() => Str end;
        def pick(_n: Nat) -> Three => Three/red();
        def text: Str = "";

        def every(n: Nat) -> Of(pick(n)) =>
            match pick(n) | red() => 0 | green() => true | blue() => "" end;

        def left(n: Nat) -> Of(pick(n)) =>
            match pick(n) | red() => 0 | green() => false end;

        /std/print("ok")
        "#,
        b"ok",
    );

    for (at, answered) in [("/every", "green() => true"), ("/left", "green() => false")] {
        program
            .refused(&[(answered, "green() => text")])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// A match by literals knows its scrutinee as a literal or not at all, so under `k + 1` none of its arms is ruled out: `0`'s is typed at zero, in both checkers. The second match by `0` and `j + 1` knows the `k + 1` around it, and its `0` arm is typed there.
#[test]
fn a_match_by_literals_under_a_successor_types_each_arm_at_its_literal() {
    let program = control(
        r#"
        use /std/{Nat, Bool}

        def At(n: Nat) -> Type => match n | 0 => Nat | _ + 1 => Bool end;

        def literals(n: Nat, m: Nat, x: At(n)) -> At(n) =>
            match n | 0 => x | _ + 1 => match n | 0 => m | 5 => x | _ => x end end;

        def cases(n: Nat, m: Nat, x: At(n)) -> At(n) =>
            match n | 0 => x | _ + 1 => match n | 0 => true | _ + 1 => x end end;

        /std/print("ok")
        "#,
        b"ok",
    );

    for (at, answered, other) in [
        ("/literals", "0 => m | 5", "0 => true | 5"),
        ("/cases", "0 => true |", "0 => m |"),
    ] {
        program
            .refused(&[(answered, other)])
            .by_elaborator_in(at, |error| matches!(error, Error::TypeMismatch { .. }));
    }
}

// Inversion takes an equation only where it is deduced, and a factor both indices share leaves the others' equation unknown: `x * a` against `x * b` holds at `x = 0` whatever `a` and `b` are, so reading `a = b` off it would prove `Eq()(0, 1)`. The control inverts an equation of the operands themselves, which forces it.
#[test]
fn a_factor_both_indices_share_forces_no_equation_of_the_others() {
    control(
        r#"
        use /std/{Nat, Eq}

        def cancel(x: Nat, a: Nat, b: Nat, p: Eq()(a, b)) -> Eq()(a, b) =>
            match p | refl() => Eq/refl() end;

        /std/print(Nat/to_str(0))
        "#,
        b"0",
    )
    .refused(&[("p: Eq()(a, b))", "p: Eq()(x * a, x * b))")])
    .by_elaborator_in("/cancel", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// A rounded sum cancels nothing: `1.0 + 1.0e300` and `2.0 + 1.0e300` round to one float, so a summand two float sums share leaves the others' equation unknown, and reading `a = c` off it would prove `Eq()(1.0, 2.0)`. That two sums are one where their operands are is conversion's sufficient condition, which inversion never reads; nor is a product's, which at a zero factor is zero whatever the factor beside it is. Each control inverts an equation of the operands themselves, which forces it.
#[test]
fn an_operand_two_float_operations_share_forces_no_equation_of_the_others() {
    control(
        r#"
        use /std/{Flt, Eq}

        def cancel(a: Flt, b: Flt, c: Flt, p: Eq()(a, c)) -> Eq()(a, c) =>
            match p | refl() => Eq/refl() end;

        def _forged: Eq()(1.0, 1.0) = cancel(1.0, 1.0e300, 1.0, Eq/refl());

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("p: Eq()(a, c))", "p: Eq()(a + b, c + b))"),
        ("def _forged: Eq()(1.0, 1.0) = cancel(1.0, 1.0e300, 1.0, Eq/refl());", "def _forged: Eq()(1.0, 2.0) = cancel(1.0, 1.0e300, 2.0, Eq/refl());"),
    ])
    .by_elaborator_in(
        "/cancel",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/sys/Eq(Flt)(a, c)"),
    );
    control(
        r#"
        use /std/{Flt, Eq}

        def cancel(a: Flt, b: Flt, c: Flt, p: Eq()(b, c)) -> Eq()(b, c) =>
            match p | refl() => Eq/refl() end;

        def _forged: Eq()(1.0, 1.0) = cancel(0.0, 1.0, 1.0, Eq/refl());

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("p: Eq()(b, c))", "p: Eq()(a * b, a * c))"),
        ("def _forged: Eq()(1.0, 1.0) = cancel(0.0, 1.0, 1.0, Eq/refl());", "def _forged: Eq()(1.0, 2.0) = cancel(0.0, 1.0, 2.0, Eq/refl());"),
    ])
    .by_elaborator_in(
        "/cancel",
        |error| matches!(error, Error::TypeMismatch { expected, .. } if pinned(expected) == "/sys/Eq(Flt)(b, c)"),
    );
}
