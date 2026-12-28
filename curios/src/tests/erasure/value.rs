//! What erasure keeps computes the value the checker proved: each value this program prints is one a proof in the same program states, with one row per place erasure deletes something beside the data it keeps.

use {crate::test_support::*, curios_common::fill};

/// Every row states its value twice — as a proof both checkers must accept, and as the printed result of the same expression — so a row fails exactly when the compiled program disagrees with a theorem the compiler certified.
///
/// Erasure is the one stage below Core with no semantic check, so this is the ledger for it: a deletion site that drops the wrong thing leaves the proof standing and changes the print. The first six rows are pinned payloads of a `Prop` family, whose constructor is itself deleted, so the value survives only as the scrutinee's index; binding the first two to the unit constant would print `1` and `0` where the checkers prove `42` and `21`. The remaining rows are the other deletion sites `documentation/design/soundness/a-recursion-not-shown-to-end-answers-a-type-that-has-a-value.md` names: an erased parameter, an erased field beside a kept one, and a function answering a proof, whose body is dropped.
#[test]
fn every_printed_value_is_the_one_its_proof_states() {
    let source = r#"
        use /std/{Eq, Nat, Str, Io, print}
        use /std/Nat/{le}
        use /std/Bool/{Holds}

        -- `refl(@z) : (z, z)` pins its payload twice; the payload is the index.
        def z_of(@a: Nat, @b: Nat, e: Eq()(a, b)) -> Nat => match e | refl(@z) => z + 1 end;

        -- Targets that swap their binders: each payload is read from its own position.
        induct Swap: (Nat, Nat) -> pub Prop
        | mk(@x: Nat, @y: Nat): (y, x)
        end
        def digits(@a: Nat, @b: Nat, s: Swap(a, b)) -> Nat => match s | mk(@x, @y) => x * 10 + y end;

        -- A payload pinned by a later index alone is read from the position that pins it.
        induct Later: (Nat, Nat) -> pub Prop
        | mk(@z: Nat): (z + 1, z)
        end
        def tens(@a: Nat, @b: Nat, l: Later(a, b)) -> Nat => match l | mk(@z) => z * 10 end;

        -- A pinned payload that is a tuple, one that is a function, and one stated by an index a product's step computes.
        def pair(@t: {Nat, Nat}, e: Eq()(t, (3, 4))) -> Nat => match e | refl(@z) => z.0 * 100 + z.1 end;
        def apply(@f: (Nat) -> Nat, @g: (Nat) -> Nat, e: Eq()(f, g)) -> Nat => match e | refl(@h) => h(5) end;
        def both(@x: Nat, @y: Nat, e: Eq()(x * 2, y + y)) -> Nat => match e | refl(@z) => z + 1 end;

        -- A type and a proof parameter, erased beside the data they do not affect.
        def pick(T: Type, p: Eq()(1, 1), n: Nat) -> Nat => n + 1;

        -- An erased field beside a kept one.
        struct Bounded: pub Type { n: Nat, ok: Holds(n < 100) }

        -- A proof-valued callee, applied and dropped.
        def lemma(n: Nat) -> Holds(n <= n) => le/refl(n);
        def keep(n: Nat, _p: Holds(n <= n)) -> Nat => n + 1;

        def _refl_payload: Eq()(z_of(Eq/refl(@Nat, @41)), 42) = Eq/refl();
        def _swapped_payloads: Eq()(digits(Swap/mk(@2, @1)), 21) = Eq/refl();
        def _later_payload: Eq()(tens(Later/mk(@4)), 40) = Eq/refl();
        def _tuple_payload: Eq()(pair(@(3, 4), Eq/refl()), 304) = Eq/refl();
        def _function_payload: Eq()(apply(@(n: Nat) => n + 1, @(m: Nat) => m + 1, Eq/refl()), 6) = Eq/refl();
        def _computed_index: Eq()(both(@6, @6, Eq/refl()), 13) = Eq/refl();
        def _erased_parameters: Eq()(pick(Nat, Eq/refl(), 41), 42) = Eq/refl();
        def _erased_field: Eq()(Bounded { n = 41, ok = /std/Bool/True/qed() }.n + 1, 42) = Eq/refl();
        def _proof_valued_callee: Eq()(keep(41, lemma(41)), 42) = Eq/refl();

        def show(n: Nat) -> Io({}) => print(Str/concat(Nat/to_str(n), "\n"));

        def entry() -> /std/Io({}) =>
            let _ = show(z_of(Eq/refl(@Nat, @41)))!;
            let _ = show(digits(Swap/mk(@2, @1)))!;
            let _ = show(tens(Later/mk(@4)))!;
            let _ = show(pair(@(3, 4), Eq/refl()))!;
            let _ = show(apply(@(n: Nat) => n + 1, @(m: Nat) => m + 1, Eq/refl()))!;
            let _ = show(both(@6, @6, Eq/refl()))!;
            let _ = show(pick(Nat, Eq/refl(), 41))!;
            let _ = show(Bounded { n = 41, ok = /std/Bool/True/qed() }.n + 1)!;
            show(keep(41, lemma(41)));
        entry()
        "#;

    assert_eq!(
        String::from_utf8_lossy(&run(source)),
        "42\n21\n40\n304\n6\n13\n42\n42\n42\n"
    );
}

/// An index that names a variable an arm around it solved computes to that variable's value, though no arm names the binder it was solved to.
#[test]
fn an_index_reads_a_binder_no_arm_names() {
    let source = r#"
        use /std/{Eq, Nat, Fmt}
        def same(n: Nat) -> Nat => n;
        def itself(n: Nat) -> Eq()(n, n) => Eq/refl();
        def peeled(n: Nat, m: Nat, p: Eq()(n, m)) -> Nat =>
            match n | 0 => 0 | _ + 1 => match p | refl(@z) => z end end;
        def along(n: Nat, m: Nat, j: Nat, p: Eq()(n, m), q: Eq()(n, j)) -> Nat =>
            match p | refl() => match q | refl(@w) => w end end;
        def through(n: Nat, m: Nat, j: Nat, p: Eq()(same(n), m), q: Eq()(n, j)) -> Nat =>
            match p | refl() => match q | refl(@w) => w end end;
        def applied(n: Nat) -> Nat =>
            match n | 0 => 0 | _ + 1 => match itself(n) | refl() => 7 end end;
        Fmt/print("% % % %\n")(peeled(3, 3, Eq/refl()))(along(4, 4, 4, Eq/refl(), Eq/refl()))(through(5, 5, 5, Eq/refl(), Eq/refl()))(applied(3))
        "#;

    assert_eq!(run(source), b"3 4 5 7\n");
}

/// A function that answers a proof holds the proof's stand-in, so its body reads nothing: neither a payload whose index names a binder an arm around the function solved and names nowhere, nor one it is handed.
#[test]
fn the_body_of_a_function_answering_a_proof_is_not_read() {
    let source = |kept: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq, Fmt, List, Proc}
        induct In: (Nat, Nat) -> pub Prop
        | here(@x: Nat, @l: Nat): (x, l + 1)
        end
        induct Kept: pub Prop
        | kept(n: Nat)
        end
        def f(n: Nat, m: Nat, e: Eq()(n, m), p: In(m, 4)) -> Nat =>
            match e
            | refl() =>
                let note(k: Nat) -> Kept =>
                    match p
                    | here(@x, @l) => match k | 0 => Kept/kept(${kept}) | _ + 1 => Kept/kept(0) end
                    end;
                n
            end;
        let n = List/length(Proc/args()!) + 3;
        Fmt/print("%\n")(f(n, n, Eq/refl(), In/here(@n, @3)))
        "#,
            kept
        )
    };

    for kept in ["x", "k"] {
        assert_eq!(run(&source(kept)), b"3\n", "{kept}");
    }
}

/// A payload the arm names in a proof alone is computed by nothing, so a side that never ends is not met: the program prints, where a `let` of the same side in the payload's place would run it. Where the arm's data reads the payload, the side is computed.
#[test]
fn a_payload_only_a_proof_names_is_computed_by_nothing() {
    let program = |answer: &str, handed: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        def spin(n: Nat) -> Nat => spin(n);
        def same(g: (Nat) -> Nat, x: Nat) -> Eq()(g(x), g(x)) => Eq/refl();
        def f(g: (Nat) -> Nat) -> Nat =>
            match same(g, 3) | refl(@z) => let _p: Eq()(z, z) = Eq/refl(); ${answer} end;
        /std/print(Nat/to_str(f(${handed})))
        "#,
            answer,
            handed
        )
    };

    assert_eq!(run(&program("1", "spin")), b"1");
    assert_eq!(run(&program("z + z", "(x) => x + 1")), b"8");
}
