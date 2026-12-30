//! A checking problem that cannot proceed yet, and what wakes it.

use {crate::test_support::*, curios_common::fill};

#[test]
fn parked_constraints_let_nested_constructor_metas_resolve() {
    // `sym2(Eq2/refl())` — the argument's fresh metas meet the domain's fresh metas as flex–flex pairs embedded under the inductive type. The pairs park in the constraint store, the output `expect` solves the domain metas against the annotation, and the wake retries the parked pairs; judged at once, the argument's `expect` would fail before the result-type unification pins everything.
    let source = r#"
        use /std/{Nat, Io}
        induct Eq2(@A : Type) : (x : A, y : A) -> Type
        | refl(@z : A) : (z, z)
        end
        def sym2(@A : Type, @x : A, @y : A, p : Eq2()(x, y)) -> Eq2()(y, x) =>
            match p
            | refl(@z) => Eq2/refl()
            end;
        def direct : Eq2()(2, 2) = sym2(Eq2/refl());
        def chained : Eq2()(3, 3) = sym2(sym2(Eq2/refl()));
        def entry() -> /std/Io({}) =>
            match chained
            | refl(@z) => let _ = /std/print(Nat/to_str(z))!; /std/Io/pure(())
            end;
        entry()
        "#;

    assert_eq!(run(source), b"3");
}

#[test]
fn a_tuple_pattern_in_a_later_parameter_waits_for_the_accumulator() {
    // `fold`'s initial accumulator is a tuple literal parked against `?A`, and the step lambda projects its *second* parameter, whose domain is that same `?A`: the lambda is postponed like one whose first domain is stuck, the call gives the tuple its shape where it completes, ahead of the lambda, and the projection meets a product.
    let source = r#"
        use /std/{Nat, List, Str}
        def counted: {Nat, Nat} =
            List/fold([3, 4, 5], (0, 0), (n, (sum, count)) => (sum + n, count + 1));
        let (sum, count) = counted;
        /std/print(Str/concat(Nat/to_str(sum), Str/concat(" ", Nat/to_str(count))))
        "#;

    assert_eq!(run(source), b"12 3");
}

#[test]
fn a_list_of_tuples_settles_before_the_lambda_that_projects_them() {
    // The literal's tuples park against the element metavariable and nothing would wake them before the lambda's body projects the element, so the lambda waits on its domain as they do, and the call shapes them where it completes, a shape being taken ahead of a lambda's check.
    let source = r#"
        use /std/{Nat, List, Str}
        def sums: List(Nat) = List/map([(1, 2), (3, 4)], ((a, b)) => a + b);
        /std/print(Str/join(List/map(sums, Nat/to_str), ", "))
        "#;

    assert_eq!(run(source), b"3, 7");
}

#[test]
fn parked_constraints_still_reject_the_unsolvable() {
    // An undecidable-at-first constraint that never resolves must still fail — at the item drain, attributed to its origin. `refl` forces both indices equal; `2` and `3` are not.
    let source = r#"
        use /std/{Nat, Io}
        induct Eq2(@A : Type) : (x : A, y : A) -> Type
        | refl(@z : A) : (z, z)
        end
        def bad : Eq2()(2, 3) = Eq2/refl();
        def entry() -> /std/Io({}) =>
            let _ = /std/print("no")!;
            /std/Io/pure(());
        entry()
        "#;

    let report = error(source);
    assert!(report.contains("type mismatch"), "{report}");
}

// A form checked against a `match` waits where the `match` is stuck: on its head, an operation on a metavariable as much as the metavariable itself, since a solution of either may fold it. `take`'s lambda is checked before `List/Sized/nil()` pins `n`, against `match ? + ? | …`, and waits for it as `bare`'s does against `match ? | …`.
#[test]
fn a_lambda_waits_on_a_match_stuck_on_an_operation_of_a_metavariable() {
    let source = r#"
        use /std/{Nat, List}
        def take(@n: Nat, _: match n + n | 0 => (Nat) -> Nat | _ => Nat end, _: List/Sized(Nat, n)) -> Nat => 0;
        def bare(@n: Nat, _: match n | 0 => (Nat) -> Nat | _ => Nat end, _: List/Sized(Nat, n)) -> Nat => 0;
        pub def taken: Nat = take((x) => x, List/Sized/nil());
        pub def bared: Nat = bare((x) => x, List/Sized/nil());
        /std/print("parked")
        "#;

    assert_eq!(run(source), b"parked");
}

#[test]
fn bare_tuple_continuation_tail_infers() {
    // A bare tuple in a monadic continuation's tail, its expected type a metavariable pinned only by the *outer* apply's result unification. The in-apply postponement defers the tuple, the constraint store parks the flex–flex codomain pair across the inner apply, and the outer pin wakes both.
    let source = r#"
        use /std/{Parse, Byte, Nat, Bytes, Io}
        def pairer : Parse(Bytes, { Byte, Byte }) =
            Parse/bind(Parse/bytes/byte(), (a) => Parse/pure((a, a)));
        def with_sugar() -> Parse(Bytes, { Byte, Byte }) =>
            let a = Parse/bytes/byte()!;
            Parse/pure((a, 0));
        match Parse/run(pairer, /std/Str/to_bytes("hi"))
        | success(pair) => /std/print(Nat/to_str(Byte/to_nat(pair.0)))
        | failure(_) => /std/print("error")
        end
        "#;

    assert_eq!(run(source), b"104");
}

#[test]
fn checking_problem_parks_until_an_outer_pin_lands() {
    // The constraint store's own window: the inner apply's output expect parks (provisional success), so the postponed tuple re-check meets a still-unsolved expected type — it parks as a *checking problem* (`ParkedWork::Checking`) behind a placeholder metavariable rather than failing as no tuple type, and the outer annotation's pin wakes it.
    let source = r#"
        use /std/{Nat, List, Io}
        def mk(@A : Type, a : A) -> List(A) => [a];
        def use_(@B : Type, l : List(B)) -> List(B) => l;
        def v : List({ Nat, Nat }) = use_(mk((1, 2)));
        def entry() -> /std/Io({}) =>
            match v
            | [] => /std/Io/pure(())
            | [p, ..rest] => let _ = /std/print(Nat/to_str(p.1))!; /std/Io/pure(())
            end;
        entry()
        "#;

    assert_eq!(run(source), b"2");
}

// A label projection in a postponed lambda's body is resolved on the checked form. The walk opens the rest of the telescope through the argument's placeholder, so no raw body reaches the call's result type, where a `head.label` would stand for what the settled argument spells `head.index`.
#[test]
fn postponed_lambda_projecting_by_label_elaborates() {
    let source = r#"
        use /std/{Nat, Eq}
        struct Boxed : pub Type {
            value : Nat
        }
        def cong_value(@s : Boxed, @t : Boxed, p : Eq()(s, t)) -> Eq()(s.value, t.value) =>
            Eq/cong((b : Boxed) => b.value, p);
        def boxed : Boxed = Boxed { value = 7 };
        def same : Eq()(boxed, boxed) = Eq/refl();
        def lifted : Eq()(boxed.value, boxed.value) = cong_value(same);
        /std/print(Nat/to_str(boxed.value))
        "#;

    assert_eq!(run(source), b"7");
}

// The settle in action, annotated: the lambda's own annotation is the type nothing else could supply, so the bare implicit pins to `(Nat) -> Nat` and the call compiles.
#[test]
fn an_annotated_lambda_settles_a_bare_implicit() {
    let source = r#"
        use /std/{Nat, Str}
        def use_it(@A : Type, a : A) -> Nat => 0;
        def z : Nat = use_it((n : Nat) => n + 1);
        /std/print(Nat/to_str(z))
        "#;
    assert_eq!(run(source), b"0");
}

// The settle in action, unannotated: the domain stands as a metavariable and the body pins it — `n + 1` defaults its operand type to `Nat` — so the bare spelling compiles too.
#[test]
fn a_lambda_body_pins_its_settled_domain() {
    let source = r#"
        use /std/{Nat, Str}
        def use_it(@A : Type, a : A) -> Nat => 0;
        def z : Nat = use_it((n) => n + 1);
        /std/print(Nat/to_str(z))
        "#;
    assert_eq!(run(source), b"0");
}

#[test]
fn a_typeless_local_let_still_infers_its_body() {
    // The positive control for `goal`' `let y : ? = e`: an absent annotation is the origin-less hole, and keeps the inference path — a lambda body needs it, since checking a lambda against an unsolved hole would park and never resolve.
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        def g(x : Nat) -> Nat =>
            let f = (n : Nat) => n + 1;
            f(x);

        match g(1) == 2
        | true => /std/print("ok\n")
        | false => /std/print("bad\n")
        end
        "#;
    assert_eq!(run(source), b"ok\n");
}

// A projection reads a type its head already has. `p`'s type is the unannotated match's, which only its tuple arms decide, and the match completes them where it has read them all: they give its type their product before the next line destructures `p`, so no projection waits for it.
#[test]
fn a_destructuring_reads_the_product_its_heads_tuple_arms_gave() {
    let source = r#"
        use /std/{Str, List, Nat}
        def joined(raw: List(Str)) -> Str =>
            let p = match raw | [] => ([], 0) | [_, .._] => ([], 1) end;
            let (xs, n) = p;
            Str/flatten([Nat/to_str(n), "|", Str/join(xs, ",")]);
        /std/print(joined(["a"]))
        "#;

    assert_eq!(run(source), b"1|");
}

// A match reads a carrier its scrutinee already has. `xs` is read off `p`, whose type the match that binds it gave where it completed its tuple arms, so the match on `xs` meets a list and nothing waits for one.
#[test]
fn a_match_reads_the_carrier_a_destructured_field_has() {
    let source = r#"
        use /std/{Str, List, Nat}
        def first(raw: List(Str)) -> Str =>
            let p = match raw | [] => ([], 0) | [_, .._] => (["x"], 1) end;
            let (xs, n) = p;
            match xs | [] => Nat/to_str(n) | [s, .._] => s end;
        /std/print(Str/flatten([first(["a"]), first([])]))
        "#;

    assert_eq!(run(source), b"x0");
}

// A candidate re-validation cannot judge yet waits, so what compiles does not follow the order parked work woke in. The claim's two lambdas park against the claim's type, and `Eq/refl()`'s own implicit `z : ?A` meets the first of them at the item's drain while `?A` is still unsolved, one retry short of the equation that solves it. Checking the lambda against a type that is not known yet judges nothing: the solution waits, the drain's next sweep solves `?A`, and the lambda checks.
//
// The refusal beside it is what says the wait is no acceptance: the same claim over two lambdas that differ is a mismatch, as it was.
#[test]
fn reflexivity_at_a_lambda_waits_for_the_type_the_drain_settles() {
    let source = r#"
        use /std/{Eq, Nat}
        def same(g : (Nat) -> Nat) -> Eq()((x : Nat) => g(0), (x : Nat) => g(0)) => Eq/refl();
        /std/print(Nat/to_str(1))
        "#;

    assert_eq!(run(source), b"1");
}

// What the wait gives: the argument is checked first, so what it says reaches the metavariables its call's type leaves open — `h` and `l` are read off the written list — and an argument that agrees with the type up to conversion is the one the program holds.
#[test]
fn a_written_argument_solves_what_its_calls_type_leaves_open() {
    let source = r#"
        use /std/{Eq, List, Nat, Str}
        induct Boxed(@A : Type) : (A) -> Type
        | box(z : A) : (z)
        end

        def tail_of(@T : Type, @h : T, @l : List(T), p : Eq()([h, ..l], [h, ..l])) -> List(T) =>
            l;
        def literal(x : Nat, y : Nat) -> List(Nat) =>
            tail_of(Eq/refl(@_, @[y, x]));

        def computed(x : Nat) -> Boxed()([x + 0, 2]) => Boxed/box([x, 1 + 1]);
        def held(@A : Type, @a : A, b : Boxed()(a)) -> A =>
            match b | box(z) => z end;

        /std/print(Str/join([
            Nat/to_str(List/length(literal(1, 2))),
            Nat/to_str(List/length(held(computed(5)))),
        ], " "))
        "#;

    assert_eq!(run(source), b"1 2");
}

// A call checked against its own statement while its witness slot is open: the expected side has unfolded the box's method to the premise's at the two items, and the call's side is the slot's method at the two boxes. Argument by argument the two are apart, `x` against `x.item`, which no solution repairs, and they are one once the slot is resolved as the box's witness, so the pair waits for it and nothing the comparison solved on its way stays.
//
// The refusal beside it is what says the wait is no acceptance: the same call against a statement at two boxes is apart once the slot is resolved, and is a mismatch.
#[test]
fn two_stuck_calls_wait_for_the_witness_one_is_stuck_on() {
    let declarations = r#"
        use /std/{Nat, Bool, prove}
        use /std/Bool/{Holds}
        concept Refl(A: Type): Type {
            same(A, A) -> Bool,
            again(a: A) -> Holds(same(a, a)),
        }
        satisfy Refl(Nat) {
            same(a, b) => a == b,
            again(_) => prove(),
        }
        struct Box(V: Type): Type { item: V }
        satisfy (@V: Type, use Refl(V)) -> Refl(Box(V)) {
            same(a, b) => Refl/same(a.item, b.item),
            again(a) => Refl/again(a.item),
        }
        "#;
    let held = fill!(
        r#"
        ${declarations}
        def law(@V: Type, use Refl(V), x: Box(V)) -> Holds(Refl/same(x, x)) => Refl/again(x);
        def _held: Holds(Refl/same(Box { item = 2 }, Box { item = 2 })) = law(Box { item = 2 });
        /std/print("ok")
        "#,
        declarations
    );
    let apart = fill!(
        r#"
        ${declarations}
        def law(@V: Type, use Refl(V), x: Box(V), y: Box(V)) -> Holds(Refl/same(x, y)) =>
            Refl/again(x);
        /std/print("ok")
        "#,
        declarations
    );

    assert_eq!(run(&held), b"ok");
    let report = error(&apart);
    assert!(report.contains("type mismatch"), "{report}");
}

// Two sums checked against each other while each is its own call's slot's method: `x1 + x0 + 2` under `add_assoc`'s `+` and `x1 + (x0 + 2)` under `add_left_comm`'s are one by the steps of `Nat`'s sum, which brings the successors out of either operand, once both slots are `Nat`'s. Argument by argument the two are apart, `x1 + x0` against `x1`, which no solution repairs, so the pair waits for the slots whole.
//
// The refusal beside it is what says the wait is no acceptance: the same call over another summand is apart once the slots are resolved, and is a mismatch of the two sums.
#[test]
fn two_calls_wait_for_the_witnesses_an_argument_is_stuck_on() {
    let held = r#"
        use /std/{Nat, Eq, prove}
        use /std/ops/{Add}
        concept Sums(A: Type, use Add(A)): Prop {
            add_assoc(x: A, y: A, z: A) -> Eq()(x + y + z, x + (y + z)),
            add_left_comm(x: A, y: A, z: A) -> Eq()(x + (y + z), y + (x + z)),
        }
        satisfy Sums(Nat) {
            add_assoc(x, y, z) => Nat/add/assoc(x, y, z),
            add_left_comm(x, y, z) => prove(),
        }
        def _held(x0: Nat, x1: Nat) -> Eq()(x0 + (x1 + 2), x1 + (x0 + 2)) =>
            Eq/trans(Sums/add_left_comm(@Nat, x0, x1, 2), Sums/add_assoc(@Nat, x1, x0, 2));
        /std/print("ok")
        "#;
    let apart = r#"
        use /std/{Nat, Eq, prove}
        use /std/ops/{Add}
        concept Sums(A: Type, use Add(A)): Prop {
            add_assoc(x: A, y: A, z: A) -> Eq()(x + y + z, x + (y + z)),
            add_left_comm(x: A, y: A, z: A) -> Eq()(x + (y + z), y + (x + z)),
        }
        satisfy Sums(Nat) {
            add_assoc(x, y, z) => Nat/add/assoc(x, y, z),
            add_left_comm(x, y, z) => prove(),
        }
        def _apart(x0: Nat, x1: Nat) -> Eq()(x0 + (x1 + 2), x1 + (x0 + 3)) =>
            Eq/trans(Sums/add_left_comm(@Nat, x0, x1, 2), Sums/add_assoc(@Nat, x1, x0, 3));
        /std/print("ok")
        "#;

    assert_eq!(run(held), b"ok");
    let report = error(apart);
    assert!(report.contains("type mismatch"), "{report}");
    assert!(report.contains("x1 + x0 + 3"), "{report}");
}

// A remainder checked against another while a witness slot is open in its operand: the call's `+` and `-` are its own slots' methods until the enclosing call has read its parts, and the remainder of `4 + (j - 4)` by four is the remainder of `j - 4` only once they are `Nat`'s. Operand by operand the two are apart, `j - 4 + 4` against `j - 4`, which no solution repairs, so the pair waits for the slots whole.
//
// The refusal beside it is what says the wait is no acceptance: the same call against the remainder of `j - 3` is apart once the slots are resolved, and is a mismatch.
#[test]
fn two_operations_wait_for_the_witness_an_operand_is_stuck_on() {
    let declarations = r#"
        use /std/{Nat, Eq}
        use /std/ops/{Add, Sub}
        def cancel(@A: Type, use Add(A), use Sub(A), a: A, b: A, e: Eq()(a + (b - a), b)) -> Eq()(a + (b - a), b) =>
            e;
        "#;
    let held = fill!(
        r#"
        ${declarations}
        def _held(j: Nat, e: Eq()(4 + (j - 4), j)) -> Eq()(j % 4, (j - 4) % 4) =>
            Eq/subst((v: Nat) => Eq()(v % 4, (j - 4) % 4), cancel(4, j, e), Eq/refl());
        /std/print("ok")
        "#,
        declarations
    );
    let apart = fill!(
        r#"
        ${declarations}
        def _apart(j: Nat, e: Eq()(4 + (j - 4), j)) -> Eq()(j % 4, (j - 3) % 4) =>
            Eq/subst((v: Nat) => Eq()(v % 4, (j - 3) % 4), cancel(4, j, e), Eq/refl());
        /std/print("ok")
        "#,
        declarations
    );

    assert_eq!(run(&held), b"ok");
    let report = error(&apart);
    assert!(report.contains("mismatch"), "{report}");
}

/// A sum's successors come off before what is left of it can be read: `f(x) + 1` against `1` leaves `f(x)` against `0`, and only the arm says that `f(3)` is `0`, once the argument after it says that `x` is `3`. So the pair waits for `x`, and the two arguments are taken in either order. The refusal is the other arm's, where `f(3)` is a successor.
#[test]
fn a_sum_waits_for_the_argument_an_arm_answers_its_operand_at() {
    let armed = |arms: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            def first(f: (Nat) -> Nat, @x: Nat, _sum: Eq()(f(x) + 1, 1), _at: Eq()(x, 3)) -> Nat => x;
            def last(f: (Nat) -> Nat, @x: Nat, _at: Eq()(x, 3), _sum: Eq()(f(x) + 1, 1)) -> Nat => x;
            def _armed(f: (Nat) -> Nat) -> Nat => match f(3) ${arms} end;
            /std/print("ok")
            "#,
            arms
        )
    };

    for call in ["first", "last"] {
        let call = fill!("${call}(f, Eq/refl(), Eq/refl())", call);
        assert_eq!(
            run(&armed(&fill!("| 0 => ${call} | _ + 1 => 0", call))),
            b"ok"
        );
        let report = error(&armed(&fill!("| 0 => 0 | _ + 1 => ${call}", call)));
        assert!(report.contains("type mismatch"), "{report}");
    }
}

/// A call of a variable stands for itself whatever its argument is, and an arm that says what `p(n)` is answers `p(@n)` once the call has read which `n` it is of. So the proof an item passed is taken ahead of the item or after it, with the number handed over, and as `prove()`.
#[test]
fn a_proof_of_what_an_arm_says_waits_for_the_argument_it_is_of() {
    for (parameters, arguments) in [
        ("_ok: Eq()(p(n), true), _it: Item(n)", "Eq/refl(), it"),
        ("_it: Item(n), _ok: Eq()(p(n), true)", "it, Eq/refl()"),
        ("_ok: Eq()(p(n), true), _it: Item(n)", "@n, Eq/refl(), it"),
        ("_ok: Eq()(p(n), true), _it: Item(n)", "prove(), it"),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Eq, Bool, prove}
            induct Item: (Nat) -> Type | item(n: Nat): (n) end
            def keep(p: (Nat) -> Bool, @n: Nat, ${parameters}) -> Nat => n;
            def offered(p: (Nat) -> Bool, n: Nat, it: Item(n)) -> Nat =>
                match p(n) | true => keep(p, ${arguments}) | false => 0 end;
            /std/print(Nat/to_str(offered((n) => n < 5, 3, Item/item(3))))
            "#,
            parameters,
            arguments
        );

        assert_eq!(run(&source), b"3", "{parameters}: {arguments}");
    }
}

/// What stands around the call is waited for with it, a field of what it answers as the call alone, and the arguments are taken in either order. An arm that says something else of the call refuses both orders. And an open call no arm speaks of is a mismatch where it is met, though nothing ever says what its argument is: it is `0` at no argument, in an arm on another function's call as outside of any.
#[test]
fn an_open_call_waits_in_an_arm_on_a_call_of_the_same_function_alone() {
    let program = |answer: &str, read: &str, parameters: &str, body: &str| {
        fill!(
            r#"
            use /std/{Nat, Eq}
            def read(f: (Nat) -> ${answer}, n: Nat) -> ${answer} => f(n);
            def take(f: (Nat) -> ${answer}, @x: Nat, ${parameters}) -> Nat => x;
            def _used(f: (Nat) -> ${answer}, g: (Nat) -> ${answer}) -> Nat => ${body};
            /std/print("ok")
            "#,
            answer,
            parameters = parameters.replace("${read}", read),
            body
        )
    };

    for (answer, read, scrutinee) in [
        ("Nat", "f(x)", "f(3)"),
        ("{Nat, Nat}", "f(x).0", "f(3).0"),
        ("Nat", "f(x)", "read(f, 3)"),
    ] {
        for parameters in [
            "_read: Eq()(${read}, 0), _at: Eq()(x, 3)",
            "_at: Eq()(x, 3), _read: Eq()(${read}, 0)",
        ] {
            let armed = |arms: &str| {
                program(
                    answer,
                    read,
                    parameters,
                    &fill!("match ${scrutinee} ${arms} end", scrutinee, arms),
                )
            };
            let call = "take(f, Eq/refl(), Eq/refl())";

            assert_eq!(
                run(&armed(&fill!("| 0 => ${call} | _ + 1 => 0", call))),
                b"ok"
            );
            let report = error(&armed(&fill!("| 0 => 0 | _ + 1 => ${call}", call)));
            assert!(report.contains("type mismatch"), "{report}");
        }
    }

    for body in [
        "take(f, Eq/refl())",
        "match g(3) | 0 => take(f, Eq/refl()) | _ + 1 => 0 end",
        "match read(g, 3) | 0 => take(f, Eq/refl()) | _ + 1 => 0 end",
    ] {
        let report = error(&program("Nat", "f(x)", "_read: Eq()(${read}, 0)", body));
        assert!(report.contains("type mismatch"), "{body}: {report}");
    }
}

/// A function waits for what the parts written beside it say of its parameter, whatever holds them: a structure's field after or before it, a tuple's, a list of functions, and a proof about what the function answers. Each prints as the call that holds the same two does.
#[test]
fn a_function_waits_for_the_parts_written_beside_it() {
    for (declarations, read) in [
        (
            "struct Held(S: Type): Type { start: S, read: (S) -> Nat } let h = Held { start = (3, 4), read = (s) => s.1 };",
            "h.read(h.start)",
        ),
        (
            "struct Held(S: Type): Type { read: (S) -> Nat, start: S } let h = Held { read = (s) => s.1, start = (3, 4) };",
            "h.read(h.start)",
        ),
        (
            "def over(@A: Type, p: {A, (A) -> Nat}) -> Nat => p.1(p.0);",
            "over(((3, 4), (q) => q.1))",
        ),
        (
            "def over(@A: Type, x: A, p: {(A) -> Nat, Nat}) -> Nat => p.0(x);",
            "over((3, 4), ((q) => q.1, 0))",
        ),
        (
            "struct Held(S: Type): Type { start: S, reads: List((S) -> Nat) } let h = Held { start = (3, 4), reads = [(s) => s.1] };",
            "List/fold(h.reads, 0, (read, sum) => read(h.start) + sum)",
        ),
        (
            "struct Held(S: Type): Type { start: S, read: (S) -> Nat, @same: Holds(read(start) == 4) } let h = Held { start = (3, 4), read = (s) => s.1 };",
            "h.read(h.start)",
        ),
        (
            "def over(@S: Type, start: S, read: (S) -> Nat) -> Nat => read(start);",
            "over((3, 4), (s) => s.1)",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, List}
            use /std/Bool/{Holds}
            ${declarations}
            /std/print(Nat/to_str(${read}))
            "#,
            declarations,
            read
        );
        assert_eq!(run(&source), b"4", "{declarations}");
    }
}

/// A function another function answers waits for the parts beside the outer one as the outer one would, whatever stands between the two: nothing, a block, one more function or an arm, and whichever part is written first. A field the pair has not is refused where it is read, and one nothing beside it speaks for is read with its parameter's type open.
#[test]
fn a_function_a_function_answers_waits_for_the_parts_beside_it() {
    let program = |declared: &str, call: &str| {
        fill!(
            r#"
            use /std/{Nat}
            ${declared}
            /std/print(Nat/to_str(${call}))
            "#,
            declared,
            call
        )
    };

    for (declared, call) in [
        (
            "def over(@S: Type, start: S, read: (Nat) -> (S) -> Nat) -> Nat => read(1)(start);",
            "over((3, 4), (k) => (s) => s.1 + k)",
        ),
        (
            "def over(@S: Type, start: S, read: (Nat) -> (S) -> Nat) -> Nat => read(1)(start);",
            "over((3, 4), (k) => let j = k; (s) => s.1 + j)",
        ),
        (
            "def over(@S: Type, read: (Nat) -> (S) -> Nat, start: S) -> Nat => read(1)(start);",
            "over((k) => (s) => s.1 + k, (3, 4))",
        ),
        (
            "def over(@S: Type, start: S, read: (Nat) -> (Nat) -> (S) -> Nat) -> Nat => read(1)(0)(start);",
            "over((3, 4), (k) => (m) => (s) => s.1 + k + m)",
        ),
        (
            "def over(@S: Type, start: S, read: (Nat) -> (S) -> Nat) -> Nat => read(1)(start);",
            "over((3, 4), (k) => match k | 0 => (s) => s.0 | _ + 1 => (s) => s.1 + k end)",
        ),
        (
            "def over(@S: Type, start: S, read: (Nat) -> (S) -> Nat) -> Nat => read(1)(start);",
            "over((3, 4), (k) => (s: {Nat, Nat}) => s.1 + k)",
        ),
    ] {
        assert_eq!(run(&program(declared, call)), b"5", "{call}");
    }
    for (declared, call, said) in [
        (
            "def over(@S: Type, start: S, read: (Nat) -> (S) -> Nat) -> Nat => read(1)(start);",
            "over((3, 4), (k) => (s) => s.2)",
            "s.2",
        ),
        (
            "def lone(@S: Type, read: (Nat) -> (S) -> Nat) -> Nat => 4;",
            "lone((k) => (s) => s.1)",
            "undetermined type",
        ),
    ] {
        let refusal = error(&program(declared, call));
        assert!(refusal.contains(said), "{call}: {refusal}");
    }
}

/// A function that waited is read as one that did not: a field its parameter has not is refused where it is read, a proof about what it answers is held to it, one nothing beside it speaks for is read with its parameter's type open, and a number beside it takes its default first, as one beside a call's function does.
#[test]
fn a_function_that_waited_in_a_field_is_refused_for_what_it_says() {
    for (declarations, said) in [
        (
            "struct Held(S: Type): Type { start: S, read: (S) -> Nat } let h = Held { start = (3, 4), read = (s) => s.2 };",
            "s.2",
        ),
        (
            "struct Held(S: Type): Type { start: S, read: (S) -> Nat, @same: Holds(read(start) == 5) } let h = Held { start = (3, 4), read = (s) => s.1 };",
            "undischarged bound",
        ),
        (
            "struct Lone(S: Type): Type { read: (S) -> Nat } let h = Lone { read = (s) => s.1 };",
            "undetermined type",
        ),
        (
            "def low(b: Byte) -> Nat => 4; struct Held(S: Type): Type { start: S, read: (S) -> Nat } let h = Held { start = 3, read = (s) => low(s) };",
            "type mismatch",
        ),
    ] {
        let refusal = error(&fill!(
            r#"
            use /std/{Nat, Byte, List}
            use /std/Bool/{Holds}
            ${declarations}
            /std/print("ok")
            "#,
            declarations
        ));
        assert!(refusal.contains(said), "{declarations}: {refusal}");
    }
}

// An arm meets its goal at its own case, so one that solved an open part of it would answer for that case alone: `s0: S(0)` gives `n` for the `n + n` both calls' results state. So a match that splits into cases waits for the arguments after it and for its call's result, and a call takes its arguments in either order. The refusal hands the second arm the proof of the case after its own.
#[test]
fn a_case_split_waits_for_what_the_rest_of_its_call_gives() {
    let program = |step: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        def first(@a: Nat, @b: Nat, R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, _: R(a), w: Q(a, b), _: S(b)) -> Q(a, b) => w;
        def last(@a: Nat, @b: Nat, R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, _: R(a), _: S(b), w: Q(a, b)) -> Q(a, b) => w;
        def equation_first(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, k: (Nat) -> Nat, g: (Nat) -> Nat, x: Nat, n: Nat, h: Eq()(k(x), g(x)), r: R(g(x)), b: Q(k(x), n + n), s0: S(0), s1: (m: Nat) -> S((m + 1) + (m + 1))) -> Q(g(x), n + n) =>
            first(R, Q, S, r, match h | refl() => b end, match n | 0 => s0 | m + 1 => s1(m) end);
        def split_first(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, k: (Nat) -> Nat, g: (Nat) -> Nat, x: Nat, n: Nat, h: Eq()(k(x), g(x)), r: R(g(x)), b: Q(k(x), n + n), s0: S(0), s1: (m: Nat) -> S((m + 1) + (m + 1))) -> Q(g(x), n + n) =>
            last(R, Q, S, r, match n | 0 => s0 | m + 1 => ${step} end, match h | refl() => b end);
        /std/print("ok")
        "#,
            step
        )
    };

    assert_eq!(run(&program("s1(m)")), b"ok");
    let report = error(&program("s1(m + 1)"));
    assert!(report.contains("type mismatch"), "{report}");
}

// A match on an equation moves its goal whole, so what its arm answers is one whether the hidden arguments its goal names are written or left to the call: the goal is `Q(g(x), f(g(x)))` in both, and the arm answers `Q(k(x), f(k(x)))`. The refusals answer what the goal moved in one place would ask, in one form and then in the other.
#[test]
fn a_hidden_argument_left_out_and_written_asks_one_thing_of_a_match() {
    let program = |left_out: &str, written: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        def after(@a: Nat, @b: Nat, R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, _: R(a), w: Q(a, b)) -> Q(a, b) => w;
        def omitted(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, k: (Nat) -> Nat, g: (Nat) -> Nat, f: (Nat) -> Nat, x: Nat, h: Eq()(k(x), g(x)), r: R(g(x)), b: Q(k(x), f(g(x))), c: Q(k(x), f(k(x)))) -> Q(g(x), f(g(x))) =>
            after(R, Q, r, match h | refl() => ${left_out} end);
        def stated(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, k: (Nat) -> Nat, g: (Nat) -> Nat, f: (Nat) -> Nat, x: Nat, h: Eq()(k(x), g(x)), r: R(g(x)), b: Q(k(x), f(g(x))), c: Q(k(x), f(k(x)))) -> Q(g(x), f(g(x))) =>
            after(@g(x), @f(g(x)), R, Q, r, match h | refl() => ${written} end);
        /std/print("ok")
        "#,
            left_out,
            written
        )
    };

    assert_eq!(run(&program("c", "c")), b"ok");
    for (left_out, written) in [("b", "c"), ("c", "b")] {
        let report = error(&program(left_out, written));
        assert!(report.contains("type mismatch"), "{report}");
    }
}

// A goal that is an open type is waited for as one that holds an open part is: `pick`'s result says `T(g(x))`, which the match then moves. Bound with no type stated, the call is complete with its goal open still, so the match is read there and its arm states it, which the refusal asks for the other side.
#[test]
fn a_match_at_an_open_type_waits_for_its_calls_result() {
    let program = |body: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        def pick(@A: Type, x: A) -> A => x;
        def picked(T: (Nat) -> Type, k: (Nat) -> Nat, g: (Nat) -> Nat, x: Nat, h: Eq()(k(x), g(x)), b: T(k(x))) -> T(g(x)) =>
            ${body};
        /std/print("ok")
        "#,
            body
        )
    };

    assert_eq!(run(&program("pick(match h | refl() => b end)")), b"ok");
    let report = error(&program(
        "let found = pick(match h | refl() => b end); found",
    ));
    assert!(report.contains("type mismatch"), "{report}");
}

// What nothing but the match's own arm gives is the arm's: the call is bound with no type stated, so it completes with its second hidden argument open, and the match is read there, its goal moved in what it shows. The refusal answers what the whole goal would ask.
#[test]
fn a_hidden_argument_only_an_arm_gives_is_the_arms() {
    let program = |arm: &str| {
        fill!(
            r#"
        use /std/{Nat, Eq}
        def after(@a: Nat, @b: Nat, R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, _: R(a), w: Q(a, b)) -> Q(a, b) => w;
        def alone(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, k: (Nat) -> Nat, g: (Nat) -> Nat, f: (Nat) -> Nat, x: Nat, h: Eq()(k(x), g(x)), r: R(g(x)), b: Q(k(x), f(g(x))), c: Q(k(x), f(k(x)))) -> Q(g(x), f(g(x))) =>
            let found = after(R, Q, r, match h | refl() => ${arm} end);
            found;
        /std/print("ok")
        "#,
            arm
        )
    };

    assert_eq!(run(&program("b")), b"ok");
    let report = error(&program("c"));
    assert!(report.contains("type mismatch"), "{report}");
}

// Two matches whose goals name the same two open arguments, which nothing else gives: the call reads the first where it completes, and the second is read at what the first gave. The refusal is the second's, at another proof.
#[test]
fn of_two_matches_that_wait_on_one_another_the_first_is_read() {
    let program = |second: &str| {
        fill!(
            r#"
        use /std/{Nat}
        def both(@a: Nat, @b: Nat, Q: (Nat, Nat) -> Prop, _: Q(a, b), _: Q(b, a)) -> Nat => 0;
        def turned(Q: (Nat, Nat) -> Prop, x: Nat, y: Nat, n: Nat, p: Q(x, y), q: Q(${second})) -> Nat =>
            both(Q, match n | 0 => p | _ => p end, match n | 0 => q | _ => q end);
        /std/print("ok")
        "#,
            second
        )
    };

    assert_eq!(run(&program("y, x")), b"ok");
    let report = error(&program("x, x"));
    assert!(report.contains("type mismatch"), "{report}");
}

/// And the first written is the first read whatever the parts after them give: `r` says what the first match's goal holds beside the part both wait on, which wakes it, and it is set aside again ahead of the second all the same. Read first, the second would answer `n` off its case `0`.
#[test]
fn a_match_woken_and_set_aside_again_keeps_its_place() {
    let program = |parameters: &str, arguments: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool}
        def three(@a: Nat, @b: Nat, R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, ${parameters}) -> Nat => 0;
        def told(R: (Nat) -> Prop, Q: (Nat, Nat) -> Prop, S: (Nat) -> Prop, flag: Bool, x: Nat, n: Nat, r: R(x), p: Q(x, n + n), s0: S(0), s1: (m: Nat) -> S((m + 1) + (m + 1))) -> Nat =>
            three(R, Q, S, ${arguments});
        /std/print("ok")
        "#,
            parameters,
            arguments
        )
    };
    let first = "match flag | true => p | false => p end";
    let second = "match n | 0 => s0 | m + 1 => s1(m) end";

    for (parameters, arguments) in [
        ("_: Q(a, b), _: S(b), _: R(a)", [first, second, "r"]),
        ("_: Q(a, b), _: R(a), _: S(b)", [first, "r", second]),
        ("_: R(a), _: Q(a, b), _: S(b)", ["r", first, second]),
    ] {
        assert_eq!(
            run(&program(parameters, &arguments.join(", "))),
            b"ok",
            "{parameters}"
        );
    }
    let report = error(&program(
        "_: Q(a, b), _: S(b), _: R(a)",
        &[first, "match n | 0 => s0 | m + 1 => s1(m + 1) end", "r"].join(", "),
    ));
    assert!(report.contains("type mismatch"), "{report}");
}

// A match is an argument its call has yet to read, so it is read before the call takes any choice: the bytes its arms answer say what `5` is, which its default would have made a `Nat`, and the slot they hold says which dictionary the call runs under, which the registered one would have answered otherwise.
#[test]
fn a_match_that_waits_is_read_before_its_call_takes_a_choice() {
    let program = |element: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool, Byte, List, Str}
        pub concept Key(K: Type): pub Type {
            same(K, K) -> Bool
        }
        satisfy Key(Nat) {
            same(a, b) => a == b
        }
        pub struct Slot(K: Type, use Key(K)): pub Type { key: K }
        def never: Key(Nat) = Key { same(a, b) => false };
        def holds(@K: Type, use Key(K), at: Slot(K), key: K) -> Bool => Key/same(at.key, key);
        def bare: Slot(Nat, use never) = Slot { key = 2 };
        def plain: Slot(Nat) = Slot { key = 2 };
        def through(n: Nat) -> Str =>
            Str/concat(
                Bool/to_str(holds(match n | 0 => bare | _ => bare end, 2)),
                Bool/to_str(holds(match n | 0 => plain | _ => plain end, 2))
            );
        def second(@A: Type, _: List(A), y: A) -> A => y;
        def chosen(n: Nat, elements: List(${element})) -> Byte =>
            let found = second(match n | 0 => elements | _ => elements end, 5);
            found;
        /std/print(through(3))
        "#,
            element
        )
    };

    assert_eq!(run(&program("Byte")), b"falsetrue");
    let report = error(&program("Nat"));
    assert!(report.contains("type mismatch"), "{report}");
}

/// A hidden argument declared at `Sort` is of no sort until its type is given, and a match waits for it as for any other: `x` is a `Str` in one arm and a `Nat` in the other, and the call's result says that both answer a `Str`. An arm that answers the other type is refused at that arm.
#[test]
fn a_match_waits_for_an_argument_whose_sort_is_still_open() {
    let program = |call: &str, answered: &str, arms: [&str; 2]| {
        fill!(
            r#"
        use /std/{Nat, Str, Bool, Option, Io}
        induct Kind: pub Type | ask() | tell() end
        struct Request: pub Type { urgent: Bool }
        induct Wide(A: Sort): pub Type | wide(a: A) end
        def kind(r: Request) -> Kind => match r.urgent | true => Kind/tell() | false => Kind/ask() end;
        def Reply(k: Kind) -> Type => match k | ask() => Str | tell() => Nat end;
        def on_a_call(r: Request, x: Reply(kind(r))) -> ${answered} => ${call}(match kind(r) | ask() => ${ask} | tell() => ${tell} end);
        def on_a_variable(k: Kind, x: Reply(k)) -> ${answered} => ${call}(match k | tell() => ${tell} | ask() => ${ask} end);
        /std/print("ok")
        "#,
            call,
            answered,
            ask = arms[0],
            tell = arms[1]
        )
    };

    for (call, answered) in [
        ("Option/some", "Option(Str)"),
        ("Io/pure", "Io(Str)"),
        ("Wide/wide", "Wide(Str)"),
    ] {
        assert_eq!(
            run(&program(call, answered, ["x", "Nat/to_str(x)"])),
            b"ok",
            "{call}"
        );
        let report = error(&program(call, answered, ["x", "x"]));
        assert!(report.contains("type mismatch"), "{call}: {report}");
    }
}

/// What an operator's operands are of and what a list holds are of no sort until one of them gives it, and a match among them waits for the others, on whichever side it is written.
#[test]
fn a_match_waits_for_what_an_operator_or_a_list_leaves_open() {
    let program = |answered: &str, [before, after]: [&str; 2], told: &str| {
        fill!(
            r#"
        use /std/{Nat, Str, Bool, Option, List}
        induct Kind: pub Type | ask() | tell() end
        def Reply(k: Kind) -> Type => match k | ask() => Str | tell() => Nat end;
        def first(k: Kind, x: Reply(k)) -> ${answered} => ${before}match k | ask() => x | tell() => ${told} end${after};
        /std/print("ok")
        "#,
            answered,
            before,
            told,
            after
        )
    };

    for (answered, around) in [
        ("Bool", ["(", ") == \"a\""]),
        ("Bool", ["\"a\" == (", ")"]),
        ("Nat", ["let held = [", ", \"a\"]; List/length(held)"]),
        ("Nat", ["let held = [\"a\", ", "]; List/length(held)"]),
        ("Option(List(Str))", ["Option/some([", "])"]),
    ] {
        assert_eq!(
            run(&program(answered, around, "Nat/to_str(x)")),
            b"ok",
            "{around:?}"
        );
        let report = error(&program(answered, around, "x"));
        assert!(report.contains("type mismatch"), "{around:?}: {report}");
    }
}

/// A hidden argument solved inside a match is checked where the call left it out, under no arm, and a type there that reads what the matched call computes to is read by computing it: `next(n)` is a successor whatever `n` is, so `size` is a `Nat` ahead of the match. A call that computes to no case stands as it is written, and its type is no `Nat` there.
#[test]
fn an_argument_left_out_of_a_call_around_a_match_is_checked_at_what_the_matched_call_computes_to() {
    let program = |next: &str| {
        fill!(
            r#"
        use /std/{Nat, Bytes}
        def bump(n: Nat, k: Nat) -> Nat => match k | 0 => n | j + 1 => bump(n, j) + 1 end;
        def next(n: Nat) -> Nat => ${next};
        def Slot(n: Nat) -> Type => match n | 0 => {} | _ + 1 => Nat end;
        def sized(@n: Nat, b: Bytes/Sized(n)) -> Nat => n;
        def f(n: Nat, size: Slot(next(n)), b: Bytes/Sized(size)) -> Nat =>
            sized(match next(n) | 0 => b | _ + 1 => b end);
        /std/print("ok")
        "#,
            next
        )
    };

    for next in ["n + 1", "bump(n, 1)"] {
        assert_eq!(run(&program(next)), b"ok", "{next}");
    }
    let report = error(&program("n"));
    assert!(report.contains("type mismatch"), "{report}");
}

/// A hidden argument left out in an arm is what the arm says of the call it is solved with, though the call names a binder the argument is outside of: `bump(n, one(k))` is `bump(n, 1)`, which the arm takes for `j + 1`, and never the sum the call opens to. The controls hand the call the number, and write the argument.
#[test]
fn an_argument_left_out_in_an_arm_is_what_the_arm_says_of_its_call() {
    for opened in [
        "open((k) => mk(bump(n, one(k))))",
        "open((k) => mk(bump(n, 1)))",
        "open(@(j + 1), (k) => mk(bump(n, one(k))))",
    ] {
        let program = fill!(
            r#"
            use /std/{Nat, Eq}
            def bump(n: Nat, k: Nat) -> Nat => match k | 0 => n | j + 1 => bump(n, j) + 1 end;
            def one(_k: Nat) -> Nat => 1;
            def mk(a: Nat) -> Eq()(a, a) => Eq/refl();
            def open(@a: Nat, body: (k: Nat) -> Eq()(a, a)) -> Nat => a;
            def f(n: Nat) -> Nat => match bump(n, 1) | 0 => 0 | j + 1 => ${opened} end;
            /std/print("ok")
            "#,
            opened
        );
        assert_eq!(run(&program), b"ok", "{opened}");
    }
}

/// What a hidden argument is solved to stands where the call left it out, so where what it is solved with names an arm's binder it is what that comes to there only if the arm says the same, and otherwise is spelled as far as it takes to lose the name and no further: by what the match is on, which the arm answers. The predecessor of `n + 1` is `n` where the call stands, and the arm's `j` is not said to be `n`. A side that loses the name only past there, or inside what a match takes apart, is solved once the refused text is written with its match at the value `n + 1` is; and where the match is on a value nothing computes, it is refused, and the elaborator says so.
#[test]
fn an_argument_solved_inside_a_match_keeps_what_the_match_is_on() {
    let program = |on: &str, solved: &str| {
        let solved = solved.replace("ON", on);
        fill!(
            r#"
        use /std/{Nat, Eq}
        def bump(n: Nat, k: Nat) -> Nat => match k | 0 => n | j + 1 => bump(n, j) + 1 end;
        def next(n: Nat) -> Nat => n + 1;
        def pred(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => p end;
        def drop(j: Nat, n: Nat) -> Nat => match n | 0 => j | p + 1 => p end;
        def left(a: Nat, _b: Nat) -> Nat => match a | 0 => 0 | p + 1 => p end;
        def both(a: Nat, b: Nat) -> {Nat, Nat} => (a, b);
        def mk(a: Nat) -> Eq()(a, a) => Eq/refl();
        def seen(@a: Nat, p: Eq()(a, a)) -> Nat => a;
        def kept(@a: Nat, p: Eq()(a, a)) -> Eq()(a, a) => p;
        def f(g: (Nat) -> Nat, n: Nat) -> Nat => seen(match ${on} | 0 => Eq/refl() | j + 1 => mk(${solved}) end);
        /std/print("ok")
        "#,
            on,
            solved
        )
    };

    for on in ["n + 1", "bump(n, 1)", "next(n)"] {
        for solved in ["both(pred(ON), j).0", "pred(ON)", "left(ON, j)"] {
            assert_eq!(run(&program(on, solved)), b"ok", "{on}: {solved}");
        }
        let report = error(&program(on, "j"));
        assert!(report.contains("binder out of scope"), "{on}: {report}");
    }
    for solved in ["drop(j, ON)", "pred(both(ON, j).0)"] {
        assert_eq!(run(&program("n + 1", solved)), b"ok", "{solved}");
    }
    let report = error(&program("g(n)", "drop(j, ON)"));
    assert!(
        report.contains("undecided conversion") && !report.contains("certifier"),
        "{report}"
    );

    let claimed = |that: &str| {
        program("n + 1", "pred(n + 1)").replace(
            "/std/print",
            &fill!(
                "def claim(n: Nat) -> Eq()(pred(n + 1), ${that}) => kept(match n + 1 | 0 => Eq/refl() | j + 1 => mk(both(pred(n + 1), j).0) end);\n        /std/print",
                that
            ),
        )
    };
    assert_eq!(run(&claimed("n")), b"ok");
    let report = error(&claimed("n + 1"));
    assert!(!report.contains("certifier"), "{report}");
}

/// A hidden argument solved from two calls of one definition is held to the calls and not to the argument: `Slot` computes from the first half of a pair, so the second, `n` where the argument was left out and `j` to the arm, is nothing the two types differ in. Where the definition reads that half, the pair is solved to a form the arm says is the one handed, `left(n + 1, j)` as the match it opens to, and where there is none the calls are apart until the refused text is written with its match at the value `n + 1` is. Over a value nothing computes they stay apart, and the elaborator says so. The controls write the argument, and hand a pair the arm says nothing of.
#[test]
fn an_argument_solved_from_two_calls_is_held_to_the_calls() {
    let program = |written: &str, second: &str| {
        fill!(
            r#"
        use /std/{Nat, Bool}
        def drop(j: Nat, n: Nat) -> Nat => match n | 0 => j | p + 1 => p end;
        def Slot(p: {Nat, Nat}) -> Type => match p.0 | 0 => Nat | _ + 1 => Bool end;
        def make(p: {Nat, Nat}, s: Slot(p)) -> Slot(p) => s;
        def take(@p: {Nat, Nat}, _s: Slot(p)) -> Nat => 0;
        def f(n: Nat) -> Nat =>
            take(${written}match n + 1 | 0 => 0 | j + 1 => make((0, ${second}), 0) end);
        /std/print("ok")
        "#,
            written,
            second
        )
    };

    for [written, second] in [
        ["", "drop(j, n + 1)"],
        ["@(0, n), ", "drop(j, n + 1)"],
        ["", "n"],
    ] {
        assert_eq!(run(&program(written, second)), b"ok", "{written}{second}");
    }

    let read = |on: &str, second: &str| {
        let second = second.replace("ON", on);
        fill!(
            r#"
        use /std/{Nat, Bool}
        def drop(j: Nat, n: Nat) -> Nat => match n | 0 => j | p + 1 => p end;
        def left(a: Nat, _b: Nat) -> Nat => match a | 0 => 0 | p + 1 => p end;
        def Read(p: {Nat, Nat}) -> Type => match p.1 | 0 => Nat | _ + 1 => Bool end;
        def made(p: {Nat, Nat}) -> Read(p) => match p.1 | 0 => 0 | _ + 1 => true end;
        def took(@p: {Nat, Nat}, _s: Read(p)) -> Nat => 0;
        def f(any: (@A: Type, n: Nat) -> A, g: (Nat) -> Nat, n: Nat) -> Nat =>
            took(match ${on} | 0 => any(0) | j + 1 => made((0, ${second})) end);
        /std/print("ok")
        "#,
            on,
            second
        )
    };

    for second in ["n", "left(ON, j)", "drop(j, ON)"] {
        assert_eq!(run(&read("n + 1", second)), b"ok", "{second}");
    }
    for second in ["n", "left(ON, j)"] {
        assert_eq!(run(&read("g(n)", second)), b"ok", "{second}");
    }
    let report = error(&read("g(n)", "drop(j, ON)"));
    assert!(!report.contains("certifier"), "{report}");
}

/// A type an implicit argument is solved to from below is a sort of its own only where the arms around its use say it is a sort: read where the argument was left out it may be one, `Fam` of a successor, where the arm has only a name for the number it is of. The controls write the argument, and read a number the arm says nothing of.
#[test]
fn an_implicit_type_solved_inside_a_match_is_no_sort_the_arm_does_not_say_it_is() {
    let program = |written: &str, number: &str, sort: &str| {
        fill!(
            r#"
        use /std/{Nat}
        def pred(n: Nat) -> Nat => match n | 0 => 0 | p + 1 => p end;
        def Fam(k: Nat) -> Type => match k | 0 => Nat | _ + 1 => ${sort} end;
        def wrap(@S: Type, x: S) -> S => x;
        def f(n: Nat, x: Fam(${number})) -> Nat =>
            let _ = wrap(${written}match n + 2 | 0 => x | _ + 1 => x end);
            0;
        /std/print("ok")
        "#,
            written,
            number,
            sort
        )
    };

    for [written, number] in [
        ["@Fam(pred(n + 2)), ", "pred(n + 2)"],
        ["", "n + 1"],
        ["", "pred(n + 2)"],
    ] {
        for sort in ["Type", "(Nat) -> Type"] {
            assert_eq!(
                run(&program(written, number, sort)),
                b"ok",
                "{written}{number}: {sort}"
            );
        }
    }
}

// The result of a match bound with no type stated is its arms' to give, and a match on a proposition reads its sort as soon as they are elaborated, so a match in an arm is read where it stands. The refusal makes that result data.
#[test]
fn a_match_in_an_arm_that_decides_a_result_is_read_where_it_stands() {
    let program = |sort: &str| {
        fill!(
            r#"
        use /std/{Nat}
        induct Either(P: Prop, Q: Prop): Prop
        | left(p: P)
        | right(q: Q)
        end
        def decided(P: Prop, Q: Prop, S: ${sort}, n: Nat, s: S, e: Either(P, Q)) -> S =>
            let found =
                match e
                | left(_) => match n | 0 => s | _ => s end
                | right(_) => s
                end;
            found;
        /std/print("ok")
        "#,
            sort
        )
    };

    assert_eq!(run(&program("Prop")), b"ok");
    let report = error(&program("Type"));
    assert!(report.contains("proof matched into data"), "{report}");
}

/// A match that waits leaves the type of what it answers open to what is written beside it, so a function that reads it waits as well: in a tuple, in a structure, and in a call where the parameter's type is open in a part alone.
#[test]
fn a_function_waits_beside_a_match_that_waits() {
    for (declarations, body) in [
        (
            "def over(@A: Type, p: {A, (A) -> Nat}) -> Nat => p.1(p.0);",
            "over((match b | true => u | false => v end, (q) => q.1))",
        ),
        (
            "struct Held(S: Type): Type { start: S, read: (S) -> Nat }",
            "let h = Held { start = match b | true => u | false => v end, read = (s) => s.1 }; h.read(h.start)",
        ),
        (
            "def over(@A: Type, x: A, k: ({A, Nat}) -> Nat) -> Nat => k((x, 1));",
            "over(match b | true => u | false => v end, (p) => p.0.1)",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool}
            def u: {Nat, Nat} = (3, 4);
            def v: {Nat, Nat} = (5, 6);
            ${declarations}
            def told(b: Bool) -> Nat => ${body};
            /std/print(Nat/to_str(told(true)))
            "#,
            declarations,
            body
        );
        assert_eq!(run(&source), b"4", "{declarations}");
    }
}

/// A function whose parameter's type is open in a part alone is read before its call takes a choice, whichever is written first: its body gives that part to a function that waits for the whole of it, and to a number that would take its default.
#[test]
fn a_function_open_in_a_part_alone_is_read_before_a_choice() {
    for (declarations, call) in [
        (
            "def over(@A: Type, j: (A) -> Nat, k: (List(A)) -> Nat) -> Nat => k([]);",
            "over((a) => a.1, (xs) => pairs(xs))",
        ),
        (
            "def over(@A: Type, k: (List(A)) -> Nat, j: (A) -> Nat) -> Nat => k([]);",
            "over((xs) => pairs(xs), (a) => a.1)",
        ),
        (
            "def over(@A: Type, x: A, k: (List(A)) -> Nat) -> Nat => k([x]);",
            "over(3, (xs) => bytes(xs))",
        ),
    ] {
        let source = fill!(
            r#"
            use /std/{Nat, Byte, List}
            def pairs(xs: List({Nat, Nat})) -> Nat => 4;
            def bytes(xs: List(Byte)) -> Nat => 4;
            ${declarations}
            /std/print(Nat/to_str(${call}))
            "#,
            declarations,
            call
        );
        assert_eq!(run(&source), b"4", "{declarations}");
    }
}
