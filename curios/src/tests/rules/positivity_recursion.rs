//! A type a recursive member computes, met again on its own path and read by the least fixpoint of its unfolding: a proposition over a tree, a mutual pair over a list of trees, a group closed over the declaration's parameter, a call wrapped left of an arrow, a predicate over a list of the family itself, a recursion rotating its parameters, a group nested in a member over the member's parameter, and a predicate handing the parameter it passes over on to another.

use {
    super::test_support::*, crate::test_support::*, curios_common::fill, curios_core::Polarity,
    curios_elab::Error,
};

// `Balanced` meets itself on its own path; read by its summary, `V` stands in its body only as the argument its recursive calls hand back, so it is no occurrence, and `U`, holding a `B` of itself, is admitted. The control's leaf arm puts `V` left of an arrow, which every unfolding holds.
#[test]
fn a_recursive_proposition_over_a_tree_is_read_by_its_unfolding() {
    control(
        r#"
        use /std/{Bool}
        use /std/Bool/{False}

        induct Tree(V: Type): pub Type
        | tip(v: V)
        | fork(l: Tree(V), r: Tree(V))
        end

        def Balanced(@V: Type, t: Tree(V)) -> Prop =>
            match t | tip(_) => Bool/True | fork(l, r) => {Balanced(l), Balanced(r)} end;

        struct B(V: Type): pub Type { t: Tree(V), @ok: Balanced(t) }

        induct U: pub Type
        | leaf()
        | hold(b: B(U))
        end

        /std/print("balanced")
        "#,
        b"balanced",
    )
    .refused(&[("tip(_) => Bool/True", "tip(_) => (V) -> False")])
    .by_elaborator_in(
        "/U",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/U")),
    );
}

// A mutual pair, `Ok` over a tree and `All` over a list of trees, each meeting the other on its path: the list's element type names `Rose(V)`, an annotation read for its declarations alone, so `Held` is strict in `V` and `T`, holding a `Held` of itself, is admitted.
#[test]
fn a_mutual_pair_over_a_list_of_trees_is_read_by_its_unfolding() {
    let source = r#"
        use /std/{List, Bool}

        induct Rose(V: Type): pub Type
        | leaf(v: V)
        | node(kids: List(Rose(V)))
        end

        def Ok(@V: Type, t: Rose(V)) -> Prop =>
            match t | leaf(_) => Bool/True | node(kids) => All(kids) end;
        def All(@V: Type, l: List(Rose(V))) -> Prop =>
            match l | [] => Bool/True | [x, ..rest] => {Ok(x), All(rest)} end;

        struct Held(V: Type): pub Type { t: Rose(V), @ok: Ok(t) }

        induct T: pub Type
        | leaf()
        | hold(h: Held(T))
        end

        /std/print("held")
        "#;
    assert_eq!(run(source), b"held");
    assert_eq!(family_polarities(source)["/Held"], vec![Polarity::Strict]);
}

// A recursion handed the declaration's parameter, met first as `Option`'s argument, so it is unfolded once before its cycle closes: `X` stands strictly in the first arm and left of an arrow one level down, where only the summary of what the recursion's body names reaches it. `S(G)` at `n = 1` holds `Option((G) -> Void)`, so `G` is refused. The control's second arm holds the call strictly.
#[test]
fn a_recursion_handed_the_declarations_parameter_is_read_by_its_unfolding() {
    control(
        r#"
        use /std/{Nat, Option}

        induct Void: pub Type
        end

        def R(X: Type, k: Nat) -> Type => match k | 0 => X | _ => {Nat, R(X, k - 1)} end;

        struct S(X: Type): pub Type {
            n: Nat,
            f: Option(R(X, n)),
        }

        induct G: pub Type
        | g(s: S(G))
        end

        /std/print("handed")
        "#,
        b"handed",
    )
    .refused(&[("{Nat, R(X, k - 1)}", "(R(X, k - 1)) -> Void")])
    .by_elaborator_in(
        "/G",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/G")),
    );
}

// A definition that wraps its own call left of an arrow: its parameter stands strictly in one arm and, through the call, negatively one level down, so the summary reads it both ways and `Bad`, holding an `R` of itself, is refused. The control's second arm holds the call strictly.
#[test]
fn a_definition_wrapping_its_own_call_left_of_an_arrow_reads_its_parameter_both_ways() {
    control(
        r#"
        use /std/{Nat}

        def R(X: Type, n: Nat) -> Type =>
            match n | 0 => X | k + 1 => {Nat, R(X, k)} end;

        induct Bad: pub Type
        | c(n: Nat, f: R(Bad, n))
        end

        /std/print("wrapped")
        "#,
        b"wrapped",
    )
    .refused(&[("{Nat, R(X, k)}", "(R(X, k)) -> Nat")])
    .by_elaborator_in("/Bad", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Mixed,
                ..
            }
        )
    });
}

// A generic predicate over a list, instantiated at the family itself: unfolded, its list's element type names the family, an annotation read at `Mixed` for the family it names, so `T` is refused. Held through a container instead, the element type is the container's parameter, which no annotation reads, and the family is admitted.
#[test]
fn a_predicate_over_a_list_of_the_family_itself_is_held_through_a_container() {
    let predicate = r#"
        use /std/{List, Bool}

        def AllSmall(@X: Type, l: List(X)) -> Prop =>
            match l | [] => Bool/True | [_, ..rest] => AllSmall(rest) end;
        "#;

    let held = fill!(
        "${predicate}\nstruct Bag(X: Type): pub Type { kids: List(X), @ok: AllSmall(kids) }\n\ninduct T: pub Type\n| leaf()\n| node(b: Bag(T))\nend\n\n/std/print(\"bag\")\n",
        predicate
    );
    control(&held, b"bag")
        .refused(&[("| node(b: Bag(T))", "| node(kids: List(T), @ok: AllSmall(kids))")])
        .by_elaborator_in(
            "/T",
            |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/T")),
        );
}

// `R` hands its parameters on rotated, the one it moves last negated, so `Bad`, entering third, stands first two unfoldings down and left of an arrow five down: the summary reads it both ways only once its fixpoint has climbed past a second step, each parameter's polarity reaching the next through the call. The control rotates without negating, which holds `Bad` strictly at every depth. `curios-cert`'s `recheck::positivity_tests` puts the same declarations to the certifier under this name.
#[test]
fn a_recursion_rotating_its_parameters_reaches_the_family_negatively_several_unfoldings_down() {
    control(
        r#"
        use /std/{Nat}

        induct Void: pub Type
        end

        def R(A: Type, B: Type, C: Type, n: Nat) -> Type =>
            match n | 0 => A | k + 1 => R(B, C, A, k) end;

        induct Bad: pub Type
        | leaf()
        | c(n: Nat, f: R(Nat, Nat, Bad, n))
        end

        /std/print("rotated")
        "#,
        b"rotated",
    )
    .refused(&[("R(B, C, A, k)", "R(B, C, (A) -> Void, k)")])
    .by_elaborator_in("/Bad", |error| {
        matches!(
            error,
            Error::NotStrictlyPositive {
                polarity: Polarity::Mixed,
                ..
            }
        )
    });
}

// `Outer`'s first arm hands its parameter `X` to `Inner`, so `Outer`'s summary reads `X` through `Inner`'s; its second arm hands `X` on to itself negated, so `Good`, holding an `Outer` of itself, stands left of an arrow one unfolding down. The control hands `X` on inside a tuple, which holds `Good` strictly.
#[test]
fn a_recursion_a_member_calls_reads_the_members_parameter_through_its_own_summary() {
    control(
        r#"
        use /std/{Nat}

        induct Void: pub Type
        end

        def Inner(X: Type, k: Nat) -> Type => match k | 0 => X | j + 1 => {Nat, Inner(X, j)} end;
        def Outer(X: Type, n: Nat) -> Type =>
            match n
            | 0 => {Nat, Inner(X, n)}
            | m + 1 => Outer({X, Nat}, m)
            end;

        induct Good: pub Type
        | leaf()
        | c(n: Nat, f: Outer(Good, n))
        end

        /std/print("nested")
        "#,
        b"nested",
    )
    .refused(&[("Outer({X, Nat}, m)", "Outer((X) -> Void, m)")])
    .by_elaborator_in(
        "/Good",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/Good")),
    );
}

// `Inner`, which `Outer`'s second arm calls, answers `Outer` again at nought, so each leads back to the other: a summary of the one is climbed inside the other's, and reads what the other holds so far. `Good`, holding an `Outer` of itself, stands in a tuple at every depth, and left of an arrow once `Outer`'s first arm negates what it is handed, which `Inner` alone reaches. `tests::runaways` states the budget they answer inside.
#[test]
fn two_recursions_that_lead_back_to_each_other_are_read_by_the_two_unfoldings() {
    control(
        r#"
        use /std/{Nat}

        induct Void: pub Type
        end

        def Outer(X: Type, n: Nat) -> Type =>
            match n
            | 0 => X
            | m + 1 => {Nat, Inner(X, m, m)}
            end;
        def Inner(X: Type, m: Nat, k: Nat) -> Type =>
            match k
            | 0 => Outer(X, m)
            | j + 1 => {Nat, Inner(X, m, j)}
            end;

        induct Good: pub Type
        | leaf()
        | c(n: Nat, f: Outer(Good, n))
        end

        /std/print("led back")
        "#,
        b"led back",
    )
    .refused(&[("| 0 => X", "| 0 => (X) -> Void")])
    .by_elaborator_in(
        "/Good",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/Good")),
    );
}

// `Twice` hands its type parameter on to `AllSmall`, which passes it over as its list's element type, so `Twice` passes it over too, one summary reading the other's: unfolded, the element type names the family, an annotation read at `Mixed` for the family it names, so `T` holding the predicate over a list of itself is refused. Held through `Bag`, whose parameter stands at both, the family is admitted, as `a_predicate_over_a_list_of_the_family_itself_is_held_through_a_container` admits it one summary deep.
#[test]
fn a_predicate_handing_the_parameter_it_passes_over_to_another_reads_its_argument_as_an_annotation()
{
    control(
        r#"
        use /std/{List, Bool, Nat}

        def AllSmall(@X: Type, l: List(X)) -> Prop =>
            match l | [] => Bool/True | [_, ..rest] => AllSmall(rest) end;

        def Twice(@Y: Type, l: List(Y), n: Nat) -> Prop =>
            match n | 0 => AllSmall(l) | k + 1 => Twice(l, k) end;

        struct Bag(X: Type): pub Type { n: Nat, kids: List(X), @ok: Twice(kids, n) }

        induct T: pub Type
        | leaf()
        | node(b: Bag(T))
        end

        /std/print("bag")
        "#,
        b"bag",
    )
    .refused(&[(
        "| node(b: Bag(T))",
        "| node(n: Nat, kids: List(T), @ok: Twice(kids, n))",
    )])
    .by_elaborator_in(
        "/T",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/T")),
    );
}

// A definition that only hands its parameter to a recursion is read by what the recursion makes of it: `Inner` puts `X` in a tuple alone, so `Good`, holding an `Outer` of itself, is admitted.
#[test]
fn a_definition_that_hands_its_parameter_to_a_recursion_is_read_through_it() {
    let source = r#"
        use /std/{Nat}

        def Inner(X: Type, k: Nat) -> Type => match k | 0 => X | j + 1 => {Nat, Inner(X, j)} end;
        def Outer(X: Type, n: Nat) -> Type =>
            Inner(X, n);

        induct Good: pub Type
        | c(n: Nat, f: Outer(Good, n))
        | z()
        end

        pub def use_it(b: Good) -> Nat => match b | c(n, _) => n | z() => 0 end;

        /std/print("inner only")
        "#;
    assert_eq!(run(source), b"inner only");
}

// A binder typed by a definition that answers a type through a recursion it calls is classified as the call it is: `f(n)` is forced to `a(n)`, which re-sticks on `n`, and its sort is read off the member's type.
#[test]
fn a_binder_typed_through_a_recursion_is_classified() {
    let source = r#"
        use /std/{Nat}
        def a(k: Nat) -> Type => match k | 0 => Nat | s + 1 => a(s) end;
        pub def f(n: Nat) -> Type =>
            a(n);
        pub def same(x: f(3)) -> f(3) => x;
        pub def g(n: Nat, x: f(n)) -> Nat => 0;
        /std/print("x")
        "#;
    assert_eq!(run(source), b"x");
}

// A type computed by a local function that hands on to a recursion is forced to the recursion's call, and is classified by it wherever it is asked for: a parameter's by the certifier, and a field's and a payload's by erasure too.
#[test]
fn a_type_computed_by_a_recursion_through_a_local_function_is_classified() {
    let source = r#"
        use /std/{Nat}
        def first(k: Nat) -> Type => match k | 0 => {} | j + 1 => {first(j)} end;
        def T(n: Nat) -> Type =>
            let second(k: Nat) -> Type => match k | 0 => Nat | j + 1 => first(j) end;
            second(n);
        def given(n: Nat, _t: T(n)) -> Nat => n;
        struct Held: Type { n: Nat, held: T(n) }
        induct Carried: Type
        | carried(n: Nat, held: T(n))
        end
        def read(c: Carried) -> Nat => match c | carried(0, held) => held | carried(n, _) => n end;
        /std/print(Nat/to_str(given(1, ()) + read(Carried/carried(0, 4)) + Held { n = 2, held = ((),) }.n))
        "#;
    assert_eq!(run(source), b"7");
}

// A kept call is forced before it is read, so a `let` before the `match` that sticks hides nothing.
#[test]
fn a_type_computed_past_a_let_and_through_a_recursion_is_classified() {
    let source = r#"
        use /std/{Nat}
        def below(j: Nat) -> Type => match j | 0 => Nat | s + 1 => below(s) end;
        pub def T(n: Nat) -> Type =>
            let m = n;
            match m | 0 => Nat | _ => below(m) end;
        pub def given(n: Nat, _t: T(n)) -> Nat => n;
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// The elaborator reads the same type's sort where a list literal's element stands at it, through the same `let`.
#[test]
fn a_list_literal_at_a_type_computed_past_a_let_is_classified() {
    let source = r#"
        use /std/{List, Nat}
        def below(j: Nat) -> Type => match j | 0 => Nat | s + 1 => below(s) end;
        def T(n: Nat) -> Type =>
            let m = n;
            match m | 0 => Nat | _ => below(m) end;
        def one(n: Nat, t: T(n)) -> List(T(n)) => [t];
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A field's type read off a parameter whose own type a recursive call comes to, a function into types applied and a record holding a type projected, is classified as where that type is written out. Erasure is the first to classify a declared field's type, so left unread it stopped the compile.
#[test]
fn a_type_read_off_a_recursive_calls_function_or_record_is_classified() {
    let source = r#"
        use /std/{Nat}
        def Fam(n: Nat) -> Type => match n | 0 => (Nat) -> Type | m + 1 => Fam(m) end;
        struct Applied(F: Fam(1)): Type { n: Nat, held: F(0) }
        def applied(h: Applied((_) => Nat)) -> Nat => let x: Nat = h.held; x + h.n;
        def Row(n: Nat) -> Type => match n | 0 => {Type, Nat} | m + 1 => Row(m) end;
        struct Projected(r: Row(1)): Type { n: Nat, held: r.0 }
        def projected(h: Projected((Nat, 0))) -> Nat => let x: Nat = h.held; x + h.n;
        def a: Applied((_) => Nat) = Applied { n = 1, held = 2 };
        def b: Projected((Nat, 0)) = Projected { n = 10, held = 20 };
        /std/print(Nat/to_str(applied(a) + projected(b)))
        "#;
    assert_eq!(run(source), b"33");
}
