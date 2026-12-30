//! Solving an implicit argument from what the call site already fixes.

use {crate::test_support::*, curios_common::fill};

#[test]
fn an_implicit_solves_against_a_reduction_through_a_let() {
    // `Eq/refl()`'s implicit must be solved against `through(x)`, whose weak-head form is a match stuck on `0 < x` with arms mentioning the `let`-bound `y`. The reducer substitutes a `let` as the certifier does, so the candidate names nothing the scope does not cover; binding `y` as a fresh context definition instead would leave a name the scope check refuses as out of scope.
    let source = r#"
        use /std/{Nat, Eq, Str, Io}

        def through(x : Nat) -> Nat =>
            let y = x + 1;
            match 0 < x
            | true => y
            | false => y + 1
            end;

        def probe(x : Nat) -> Eq()(through(x), through(x)) => Eq/refl();
        def entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"ok");
}

#[test]
fn implicit_inductive_type_param_executes() {
    // A `@`-marked inductive parameter is implicit at the type constructor too: `Eq2(2, 2)` infers `A` from the indices, `Eq2(@Nat, 3, 3)` pins it, and an elimination still reads every slot. Running (not just checking) also guards metavariable spines through the Π-domain close/reopen round trip: a solved implicit type-arg's solution names a sibling binder, and without the delayed substitution the two spellings of the same domain compare as distinct.
    let source = r#"
        use /std/{Nat, Bytes, Io}
        induct Eq2(@A : Type) : (x : A, y : A) -> Type
        | refl(@z : A) : (z, z)
        end
        def sym2(@A : Type, @x : A, @y : A, p : Eq2()(x, y)) -> Eq2()(y, x) =>
            match p
            | refl(@z) => Eq2/refl()
            end;
        def pinned : Eq2(@Nat)(3, 3) = Eq2/refl();
        def proof : Eq2()(2, 2) = Eq2/refl();
        def inferred : Eq2()(2, 2) = sym2(proof);
        def entry() -> /std/Io({}) =>
            match inferred
            | refl(@z) => let _ = /std/print(Nat/to_str(z))!; /std/Io/pure(())
            end;
        entry()
        "#;

    assert_eq!(run(source), b"2");
}

#[test]
fn implicit_inductive_type_param_rejects_explicit_spelling() {
    // With `@A` implicit, the explicit spelling queues `Nat` into the parameter call's explicit slots, of which there are none — an error rather than a silent reinterpretation. (`Eq2(@Nat)(2, 2)` is the pinned spelling.)
    let source = r#"
        use /std/{Nat, Io}
        induct Eq2(@A : Type) : (x : A, y : A) -> Type
        | refl(@z : A) : (z, z)
        end
        def bad : Eq2(Nat)(2, 2) = Eq2/refl();
        def entry() -> /std/Io({}) =>
            let _ = /std/print("no")!;
            /std/Io/pure(());
        entry()
        "#;

    let report = error(source);
    assert!(report.contains("argument count mismatch"), "{report}");
}

// An `Eq/subst` whose family contains `Eq()(_, _)` — whose `@A` is implicit — inserts that implicit when the family is instantiated. Dropping it would leave `Eq` (a 3-telescope `@A, x, y`) applied to 2 args, which panics `reduce_apply` with a telescope arity mismatch.
#[test]
fn subst_family_inserts_implicit_in_eq() {
    let source = r#"
        use /std/{Eq, Nat, Io}
        def g(n : Nat) -> Nat => n;
        def lemma(@a : Nat, @b : Nat, p : Eq()(a, b)) -> Eq()(g(a), g(b)) =>
            Eq/subst((x) => Eq()(g(a), g(x)), p, Eq/refl());
        let _ = lemma;
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The flex-apply imitation rule: an implicit higher-kinded binder `@M` is inferred from an argument's concrete type — `?M(?A) ≡ List(Nat)` commits `?M := (A) => List(A)` and `?A := Nat` — as the explicit `apply_m(@List, l)` spelling states it.
#[test]
fn higher_kinded_implicit_infers_by_imitation() {
    let source = r#"
        use /std/{Nat, List, Str, Io}
        pub def apply_m(@M : (Type) -> Type, @A : Type, x : M(A)) -> M(A) => x;
        def l : List(Nat) = [1, 2];
        def k : List(Nat) = apply_m(l);
        /std/print(Nat/to_str(List/length(k)))
        "#;

    assert_eq!(run(source), b"2");
}

// Two applications of one global definition are unified by their spines before the head unfolds — the first-order approximation. `trim` folds with `List/fold` and never names itself, so it is a `let` and reduction would unfold it: the left side steps to a fold over `x`, the right to a fold stuck on `?t`, and nothing pins `?t` again. Comparing the spines first states the solution outright, as it does for a `rec`-defined head, whose application stays folded.
#[test]
fn an_implicit_solves_by_spine_agreement_before_the_head_unfolds() {
    let source = r#"
        use /std/{Nat, Bool, List, Eq, Str, Io}
        def combine(head : Bool, t : List(Bool)) -> List(Bool) =>
            match t
            | [] => match head | true => [head] | false => [] end
            | [_, .._] => [head, ..t]
            end;
        def trim(bits : List(Bool)) -> List(Bool) =>
            List/fold(bits, [], (head, acc) => combine(head, acc));
        def through(@t : List(Bool), q : Eq()(trim(t), [])) -> Eq()(trim(t), []) => q;
        def probe(x : List(Bool), q : Eq()(trim([false, ..x]), [])) -> Eq()(trim([false, ..x]), []) => through(q);
        def entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"ok");
}

// Agreeing spines are sufficient, never necessary: a constant function's applications to different arguments are still equal, and the attempt's mismatch must fall through to the unfolding that decides them — with whatever the attempt committed rolled back.
#[test]
fn a_spine_mismatch_falls_through_to_unfolding() {
    let source = r#"
        use /std/{Nat, Eq, Str, Io}
        use /std/Bool/{Holds}
        def constant(n : Nat) -> Nat => 0;
        def same : Eq()(constant(2), constant(1)) = Eq/refl();
        def entry() -> /std/Io({}) =>
            let _ = /std/print("ok")!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"ok");
}

#[test]
fn an_undetermined_value_implicit_is_reported_as_undetermined_not_undischarged() {
    // `n` is a `Nat`, not a proposition: nothing about it was ever an obligation, so the report says nothing determined it and shows its type, rather than claiming nothing discharged `Nat` — which is the wording a *bound* gets, and names a fault a reader cannot find here.
    let source = r#"
        use /std/{Nat}
        def pad(@n: Nat, x: Nat) -> Nat => x;
        /std/print(Nat/to_str(pad(1)))
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "uninferred argument\n│  the implicit argument `n` of `pad` was not inferred"
        ) && report.contains("no argument or expected type determined it\n│  its type: `Nat`")
            && !report.contains("nothing discharged"),
        "the report should say nothing determined the value, got: {report}"
    );
}

/// The start of a program whose `Reads/read` takes a value of `F(s)`, for an `F` read off the value's type.
const READS: &str = r#"
    use /std/{Io, Nat, Str, Bool}
    use /std/ops/{Monad}
    struct Within(s: Io/Scope, A: Type): Type { Io(A) }
    concept Reads(F: (Io/Scope) -> Type): Type {
        read(@s: Io/Scope, f: F(s), n: Nat) -> Within(s, Nat),
    }
    struct Tagged(s: Io/Scope, A: Type): Type { value: A }
    "#;

fn refused_after_reads(probe: &str) -> String {
    error(&format!("{READS}\n{probe}\n/std/print(\"ok\")"))
}

#[test]
fn a_type_applied_to_nothing_is_told_beside_the_constructor_wanted_of_it() {
    // `F` is read off a type applied to a scope, and neither a numeral's type nor a text's is applied to anything.
    for (argument, given) in [("5", "Nat"), ("\"x\"", "Str")] {
        let report = refused_after_reads(&format!(
            "def probe(s: Io/Scope) -> Within(s, Nat) => Reads/read({argument}, 8);"
        ));
        assert!(
            report.contains(&format!(
                "uninferred argument\n│  the implicit argument `F` of `Reads/read` was not inferred\n│  given: `{given}`\n│  wanted: `F(s)`\n│  `{given}` is applied to nothing, so it gives no `F`\n│  a witness of `Reads` is wanted at `F`\n│  its type: `(Io/Scope) -> Type`"
            )),
            "{report}"
        );
    }
}

#[test]
fn a_type_applied_to_what_the_constructor_does_not_take_says_which() {
    let report = refused_after_reads(
        "def probe(s: Io/Scope, t: Tagged(s, Nat)) -> Within(s, Nat) => Reads/read(t, 8);",
    );
    assert!(
        report.contains(
            "given: `Tagged(s, Nat)`\n│  wanted: `F(s)`\n│  `Tagged(s, Nat)` is applied to `Nat`, and `F` takes `Io/Scope`"
        ),
        "{report}"
    );
}

// The two calls ask for one monad, so the two arguments come to one hole, and the report is headed by the call the type was given to: `Monad/pure` was given nothing it could be read off.
#[test]
fn a_monad_no_type_gives_is_told_by_the_type_given_for_its_action() {
    for (argument, given) in [("5", "Nat"), ("\"x\"", "Str")] {
        let report = refused_after_reads(&format!(
            "def probe() -> Nat => let _ = Monad/bind({argument}, (x) => Monad/pure(x)); 0;"
        ));
        assert!(
            report.contains("the implicit argument `M` of `Monad/bind` was not inferred")
                && report.contains(&format!(
                    "given: `{given}`\n│  wanted: `M(?)`\n│  `{given}` is applied to nothing, so it gives no `M`"
                )),
            "{report}"
        );
    }
}

// A literal's hidden field at a value is unification's, as a call's implicit argument is: headed as a field nothing inferred, with how a literal writes it, and never as a bound.
#[test]
fn an_undetermined_hidden_field_is_reported_as_an_uninferred_field() {
    let source = r#"
        use /std/{Nat}
        struct Tagged: pub Type { @tag: Nat, value: Nat }
        /std/print(Nat/to_str(Tagged { value = 1 }.value))
        "#;

    let report = error(source);
    assert!(
        report.contains(
            "uninferred field\n│  the hidden field `tag` of `Tagged` was not inferred\n│  no field or expected type determined it\n│  its type: `Nat`\n│  write it explicitly, `Tagged { @tag = ... }`"
        ) && !report.contains("nothing discharged"),
        "{report}"
    );
}

/// A solution is committed as written where its reduct does not re-check. `reach` reduces to `k` plus `hop` inlined, and `hop`'s absurd arm types only because its own arm refines the variable `b`: inlined, its scrutinee's type is `Holds(0 < Bytes/length(b) - k)`, which the arm's equation on `Bytes/slice(…)` never reaches, so the reduct is refused at re-validation and `Eq/refl`'s `@x` is solved to `reach(b, k, @within, @here)` as written.
#[test]
fn a_solution_whose_reduct_does_not_recheck_is_committed_as_written() {
    let output = run(r#"
        use /std/{Bytes, Nat, Eq, print, prove}
        use /std/Bool/{True, Holds}

        def hop(@b: Bytes, some: Holds(0 < Bytes/length(b))) -> Nat =>
            match b
            | 0x[] => match some end
            | 0x[_, .._] => 1
            end;

        def reach(b: Bytes, k: Nat, @within: Holds(k <= Bytes/length(b)), @here: Holds(k < Bytes/length(b))) -> Nat =>
            let left = Bytes/drop/length(b, k);
            k + hop(@Bytes/drop(b, k, @within), prove());

        pub def same(b: Bytes, k: Nat, @within: Holds(k <= Bytes/length(b)), @here: Holds(k < Bytes/length(b)))
            -> Eq()(reach(b, k, @within, @here), reach(b, k, @within, @here)) =>
            Eq/refl();

        print(Nat/to_str(reach(0x[1, 2], 0, @True/qed(), @True/qed())))
        "#);

    assert_eq!(output, b"1");
}

/// A solution met at an operand of a stuck intrinsic is the call the problem writes there. `pick`'s implicit meets `Holds(a != 3)` against `Holds(f(k) != 3)`, whose `==` is stuck where `f(k)` unfolds to a `match` on `k`, and is solved to `f(k)`: reduction keeps a call whose unfolding is a stuck `match` as its weak-head form, at the root and at the operand a fold forces, so the pair the comparison is taken apart into holds the call and not the `match` `f`'s body is. Both checkers accept the call as the solution.
#[test]
fn a_solution_met_at_a_stuck_operand_is_the_call_as_written() {
    let program = r#"
        use /std/{Nat, Io}
        use /std/Bool/{Holds}

        def f(k: Nat) -> Nat =>
            match k
            | 0 => 7
            | n + 1 => n
            end;

        def pick(@a: Nat, h: Holds(a != 3)) -> Nat => a;

        pub def row(k: Nat, h: Holds(f(k) != 3)) -> Nat => pick(h);

        Io/pure(())
        "#;
    typecheck(program).expect("both checkers accept the call as the solution");
    let elaborated = core_elab(program);
    let row = elaborated
        .split("def /row")
        .nth(1)
        .expect("the row is printed");

    assert!(unlaid(row).contains(&unlaid("/pick(@/f(k), h)")), "{row}");
}

/// A solution that holds a call of a recursive function names the function: `Eq/refl`'s implicit is solved to `f(n).count`, as the row states it. A candidate arrives reduced, a stuck call headed by its member's group, and committed so the solution would hold a copy of the callee, which its re-validation elaborates again and the certifier checks again.
#[test]
fn a_solution_holding_a_call_of_a_recursive_function_names_the_function() {
    let elaborated = core_elab(
        r#"
        use /std/{Nat, Eq, Io}

        struct Q(n: Nat): Type {
            count: Nat,
        }

        def f(n: Nat) -> Q(n) =>
            match 0 < n
            | true =>
                let inner = f(n / 2);
                Q { count = inner.count + 1 }
            | false => Q { count = 0 }
            end;

        pub def row(n: Nat) -> Eq()(f(n).count, f(n).count) => Eq/refl();

        Io/pure(())
        "#,
    );
    let row = elaborated
        .split("def /row")
        .nth(1)
        .expect("the row is printed");

    assert!(
        unlaid(row).contains(&unlaid(
            "/std/Eq/Eq/refl)(@#NatType, @#{field = Struct(/Q, 0)} /f(n).0)"
        )),
        "{row}"
    );
    assert!(!row.contains("rec = "), "{row}");
}

/// A solution met against a projection off a local definition is that projection: `Eq/refl`'s implicit is solved to `p.a`, as the row states it, where reducing it opens the definition into the match `make`'s body is and projects off that, which a report would print and the certifier receive.
#[test]
fn a_solution_met_against_a_projection_off_a_local_definition_is_that_projection() {
    let elaborated = core_elab(
        r#"
        use /std/{Nat, Eq, Io}

        struct P: Type {
            a: Nat,
        }

        def make(n: Nat) -> P =>
            match n
            | 0 => P { a = 0 }
            | m + 1 => P { a = m }
            end;

        pub def row(n: Nat) -> {} =>
            let p = make(n);
            let _: Eq()(p.a, p.a) = Eq/refl();
            ();

        Io/pure(())
        "#,
    );
    let row = elaborated
        .split("def /row")
        .nth(1)
        .expect("the row is printed");

    assert!(
        unlaid(row).contains(&unlaid(
            "/std/Eq/Eq/refl)(@#NatType, @#{field = Struct(/P, 0)} p.0)"
        )),
        "{row}"
    );
    assert!(!row.contains(" + 1; "), "{row}");
}

/// A solution that holds a call of a recursive function is that call, where the function's body holds a proof the elaborator wrote. `of` leaves the bound of `of(n / 2)` to the elaborator, whose proof splits on the bound's decision and eliminates a contradiction at its goal, and `Eq/refl`'s implicit is solved to `of(n, @ok).count`. The budget is one the program fits many times over.
#[test]
fn a_solution_holding_a_call_whose_body_holds_a_proof_the_elaborator_wrote_is_that_call() {
    typecheck_within(
        2_000_000,
        r#"
        use /std/{Nat, Eq, Io, prove}
        use /std/Bool/{Holds}

        def doubled(m: Nat, count: Nat) -> Nat =>
            match count | 0 => m | k + 1 => 2 * doubled(m, k) end;

        struct Scale(n: Nat): Type {
            count: Nat,
            half: Nat,
            joined: Eq()(n, doubled(2 * half + 1, count)),
        }

        def of(n: Nat, @ok: Holds(0 < n)) -> Scale(n) =>
            match 0 < n
            | true =>
                let _ = Nat/DivMod/of(n, 2);
                match 0 < n % 2
                | true =>
                    Scale {
                        count = 0,
                        half = n / 2,
                        joined = Nat/le/antisym(n, 2 * (n / 2) + 1, prove(), prove()),
                    }
                | false =>
                    let inner = of(n / 2);
                    let even: Eq()(n, 2 * (n / 2)) =
                        Nat/le/antisym(n, 2 * (n / 2), prove(), prove());
                    Scale {
                        count = inner.count + 1,
                        half = inner.half,
                        joined = Eq/subst((q: Nat) => Eq()(n, 2 * q), inner.joined, even),
                    }
                end
            | false => match ok end
            end;

        pub def same(n: Nat, ok: Holds(0 < n)) -> Eq()(of(n, @ok).count + 1, 1 + of(n, @ok).count) =>
            Eq/refl();

        pub def rebuilt(n: Nat, ok: Holds(0 < n), m: Nat, e: Eq()(m, n))
            -> Eq()(m, doubled(2 * of(n, @ok).half + 1, of(n, @ok).count)) =>
            Eq/trans(e, of(n, @ok).joined);

        Io/pure(())
        "#,
    )
    .expect("the two sides are one call");
}

/// A recursion whose arms prove what their types state is read by what reads it as itself: `Eq/refl`'s implicit names `of`, and nothing elaborates or unfolds its body again.
#[test]
fn a_recursion_a_solution_names_is_itself() {
    typecheck_within(
        2_000_000,
        r#"
        use /std/{Nat, Eq, Io, prove}
        use /std/Bool/{Holds}

        def doubled(m: Nat, count: Nat) -> Nat =>
            match count | 0 => m | k + 1 => 2 * doubled(m, k) end;

        struct Scale(n: Nat): Type {
            count: Nat,
            half: Nat,
            joined: Eq()(n, doubled(2 * half + 1, count)),
        }

        def of(n: Nat, @ok: Holds(0 < n)) -> Scale(n) =>
            match 0 < n
            | true =>
                let _ = Nat/DivMod/of(n, 2);
                match 0 < n % 2
                | true =>
                    Scale {
                        count = 0,
                        half = n / 2,
                        joined =
                            Nat/le/antisym(n, 2 * (n / 2) + 1, prove(), prove()),
                    }
                | false =>
                    let inner = of(n / 2);
                    let even: Eq()(n, 2 * (n / 2)) =
                        Nat/le/antisym(n, 2 * (n / 2), prove(), prove());
                    Scale {
                        count = inner.count + 1,
                        half = inner.half,
                        joined = Eq/subst((q: Nat) => Eq()(n, 2 * q), inner.joined, even),
                    }
                end
            | false => match ok end
            end;
        pub def same(n: Nat, ok: Holds(0 < n)) -> Nat =>
            let commuted: Eq()(of(n, @ok).count + 1, 1 + of(n, @ok).count) = Eq/refl();
            of(n, @ok).count;

        Io/pure(())
        "#,
    )
    .expect("the copy is the group");
}

/// A list's unknown tail is solved to what the other side has left once the written elements are paired: against a longer prefix, a tail that is a concatenation, and a closed literal, each of which has one solution. A constructor whose index is a cons meets all three wherever a proof builds it.
#[test]
fn a_lists_unknown_tail_is_solved_to_what_the_other_side_has_left() {
    let source = r#"
        use /std/{Nat, List, Eq, Str, Io}

        induct Swapped(@T : Type) : (List(T), List(T)) -> Prop
        | swap(@x : T, @y : T, @l : List(T)) : ([y, x, ..l], [x, y, ..l])
        end

        def tail_of(@T : Type, @h : T, @l : List(T), p : Eq()([h, ..l], [h, ..l])) -> List(T) =>
            l;

        def longer_prefix(x : Nat, y : Nat, t : List(Nat)) -> List(Nat) =>
            tail_of(Eq/refl(@_, @[y, x, ..t]));

        def two_tails(x : Nat, a : List(Nat), b : List(Nat)) -> List(Nat) =>
            tail_of(Eq/refl(@_, @[x, ..a, ..b]));

        def literal(x : Nat, y : Nat) -> List(Nat) =>
            tail_of(Eq/refl(@List(Nat), @[y, x]));

        def _past_a_concatenation(
            a : Nat,
            b : Nat,
            c : List(Nat),
            d : List(Nat),
        ) -> Swapped()([a, b, ..c, ..d], [b, a, ..c, ..d]) =>
            Swapped/swap();

        def _of_a_closed_list : Swapped()([2, 1, 3], [1, 2, 3]) =
            Swapped/swap();

        def entry() -> /std/Io({}) =>
            let lengths =
                List/map(
                    [longer_prefix(1, 2, [3]), two_tails(1, [2], [3]), literal(1, 2)],
                    (l : List(Nat)) => Nat/to_str(List/length(l)));
            let _ = /std/print(Str/join(lengths, " "))!;
            /std/Io/pure(());
        entry()
        "#;

    assert_eq!(run(source), b"2 2 1");
}

/// The split refuses what has no solution: a list of one element is no swap of two.
#[test]
fn a_list_shorter_than_its_constructors_index_is_refused() {
    let refusal = error(
        r#"
        use /std/{Nat, List, Io}

        induct Swapped(@T : Type) : (List(T), List(T)) -> Prop
        | swap(@x : T, @y : T, @l : List(T)) : ([y, x, ..l], [x, y, ..l])
        end

        def wrong : Swapped()([1], [1]) =
            Swapped/swap();

        /std/Io/pure(())
        "#,
    );

    assert!(
        refusal.contains("undecided conversion") && refusal.contains("Swapped/swap"),
        "{refusal}"
    );
}

/// A candidate rejected where its implicit was born is reported as one. The value `g`'s `Eq/refl()` leaves implicit is born outside the arm, and its candidate holds a proof of `y <= z` that checks under the arm's guard alone: the report names the implicit, shows the candidate and gives the bound that did not hold. The pair conversion was comparing, a `?` the reader did not write and the candidate, was not found apart, and read as two terms that differ. The verdict stands, and the declaration compiles with the binding inside the arm.
#[test]
fn a_candidate_rejected_where_its_implicit_was_born_is_reported_as_one() {
    let refusal = error(
        r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{Holds}

        struct Le(z: Nat): Type {
            low: Nat,
            @ok: Holds(low <= z),
        }

        def both(@A: Type, @v: A, a: Eq(@A)(v, v), b: Eq(@A)(v, v)) -> Nat => 0;

        def f(y: Nat, z: Nat) -> Nat =>
            let g = Eq/refl();
            match y <= z
            | true => let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl(); both(g, r)
            | false => 0
            end;

        print(Nat/to_str(f(1, 2)))
        "#,
    );

    assert!(
        refusal.contains(
            "the implicit argument `z` of `Eq/refl` cannot be `Le { low = y, @ok = Eq/refl(@/std/Bool, @true) }`\n│  it does not check where the argument was left out\n│  type mismatch\n│    inferred: `Eq(@/std/Bool)(true, true)`\n│    expected: `Holds(y <= z)`\n│    `true` and `y <= z` differ"
        ),
        "{refusal}"
    );

    let output = run(r#"
        use /std/{Eq, Nat, print}
        use /std/Bool/{Holds}

        struct Le(z: Nat): Type {
            low: Nat,
            @ok: Holds(low <= z),
        }

        def both(@A: Type, @v: A, a: Eq(@A)(v, v), b: Eq(@A)(v, v)) -> Nat => 0;

        def f(y: Nat, z: Nat) -> Nat =>
            match y <= z
            | true => let g = Eq/refl(); let r: Eq(@Le(z))(Le { low = y }, Le { low = y }) = Eq/refl(); both(g, r)
            | false => 0
            end;

        print(Nat/to_str(f(1, 2)))
        "#);

    assert_eq!(output, b"0");
}

/// A type that names a binder only until it is computed carries nothing out of the binder's scope: `List(K(k))` is `List(Nat)` where `K` answers `Nat` for every `k`, and is what the implicit argument comes to. One whose computation waits on the binder is refused as the name that leaves its scope.
#[test]
fn an_implicit_solves_to_what_a_type_comes_to_past_a_binder() {
    let source = |answer: &str, parameters: &str, handed: &str| {
        let (given, handing) = match parameters {
            "" => ("", ""),
            _ => ("n: Nat, ", "n, "),
        };
        fill!(
            r#"
            use /std/{Nat, Bool, List, print}

            def K(k: Nat) -> Type => Nat;
            def F(k: Nat) -> Type => match k | 0 => Nat | _ => Bool end;
            def flag: Bool = true;
            def D(k: Nat) -> Type => match flag | true => Nat | false => Bool end;
            def G(m: Nat, k: Nat) -> Type => match m | 0 => Nat | _ => Bool end;
            def give(${given}k: Nat) -> List(${answer}) => [];
            def open(@A: Type, body: (k: Nat) -> A) -> A => body(0);
            def entry(${parameters}) -> Nat => List/length(open((k) => give(${handing}k)));

            print(Nat/to_str(entry(${handed})))
            "#,
            answer,
            parameters,
            handed,
            given,
            handing
        )
    };

    for [parameters, handed] in [["", ""], ["n: Nat", "1"]] {
        for answer in ["K(k)", "D(k)", "G(0, k)", "Nat"] {
            assert_eq!(run(&source(answer, parameters, handed)), b"0", "{answer}");
        }
        let refused = error(&source("F(k)", parameters, handed));
        assert!(refused.contains("binder out of scope"), "{refused}");
    }
    // A body that stands on another value alone names the binder no more once it is opened, though it computes to no type yet.
    assert_eq!(run(&source("G(n, k)", "n: Nat", "1")), b"0");
}

/// A proof left out ahead of the argument that says what it is a proof of is sought once that is known, where its parameter is declared at `Sort` as where it is declared at `Prop`: from nothing, and from the guard of the arm the call stands in. One that is false is refused as a bound, and a value left out so is an argument nothing infers.
#[test]
fn a_proof_left_out_ahead_of_its_proposition_is_sought_at_either_sort() {
    let program = |sort: &str, body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool}
            use /std/Bool/{Holds}
            def given(@P: ${sort}, @h: P, _: (P) -> Nat) -> Nat => 1;
            def f(n: Nat) -> Nat => ${body};
            /std/print("")
            "#,
            sort,
            body
        )
    };

    for sort in ["Sort", "Prop"] {
        for body in [
            "given((_: Holds(1 < 2)) => 1)",
            "match n < 5 | true => given((_: Holds(n < 6)) => 1) | false => 0 end",
        ] {
            assert_eq!(typecheck(&program(sort, body)), Ok(()), "{sort}: `{body}`");
        }
        for body in [
            "given((_: Holds(2 < 1)) => 1)",
            "match n < 5 | true => 0 | false => given((_: Holds(n < 6)) => 1) end",
        ] {
            let refusal = error(&program(sort, body));
            assert!(
                refusal.contains("undischarged bound"),
                "{sort}: `{body}`: {refusal}"
            );
        }
    }
    let refusal = error(&program("Sort", "given((_: Nat) => 1)"));
    assert!(refusal.contains("was not inferred"), "{refusal}");
}

/// What a type comes to past a binder is told as its value, and never as the body that comes to it: `Cell(k)` is `Nat` for every `k`, by a `match` on another name.
#[test]
fn an_implicit_solved_past_a_binder_is_told_as_the_value_it_comes_to() {
    let report = typecheck(
        r#"
        use /std/{Nat, Bool, Str, List}

        def wide: Bool = true;
        def Cell(k: Nat) -> Type => match wide | true => Nat | false => Str end;
        def give(k: Nat) -> List(Cell(k)) => [];
        def open(@A: Type, body: (k: Nat) -> A) -> A => body(0);
        def r: ? = open((k) => give(k));

        /std/print("ok")
        "#,
    )
    .expect_err("a program with a written goal never compiles");

    assert!(
        report.contains("`List(Nat)`") && !report.contains("match wide"),
        "{report}"
    );
}
