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

        let Balanced(@V: Type, t: Tree(V)) -> Prop =>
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

        let Ok(@V: Type, t: Rose(V)) -> Prop =>
            match t | leaf(_) => Bool/True | node(kids) => All(kids) end
        and All(@V: Type, l: List(Rose(V))) -> Prop =>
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

// A group closed over the declaration's parameter, met first as `Option`'s argument, so it is unfolded once before its cycle closes: `X` stands strictly in the first arm and left of an arrow one level down, where only the summary of what the group's body names reaches it. `S(G)` at `n = 1` holds `Option((G) -> Void)`, so `G` is refused. The control's second arm holds the call strictly.
#[test]
fn a_group_closed_over_the_declarations_parameter_is_read_by_its_unfolding() {
    control(
        r#"
        use /std/{Nat, Option}

        induct Void: pub Type
        end

        struct S(X: Type): pub Type {
            n: Nat,
            f: (() => let R(k: Nat) -> Type => match k | 0 => X | _ => {Nat, R(k - 1)} end; Option(R(n)))(),
        }

        induct G: pub Type
        | g(s: S(G))
        end

        /std/print("inline")
        "#,
        b"inline",
    )
    .refused(&[("{Nat, R(k - 1)}", "(R(k - 1)) -> Void")])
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

        let R(X: Type, n: Nat) -> Type =>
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

        let AllSmall(@X: Type, l: List(X)) -> Prop =>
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

        let R(A: Type, B: Type, C: Type, n: Nat) -> Type =>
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

// `Inner`, nested in `Outer`'s first arm, closes over `Outer`'s parameter `X`, so `Outer`'s summary reads `X` through `Inner`'s, recorded there as an enclosing member's parameter; `Outer`'s second arm hands `X` on to itself negated, so `Good`, holding an `Outer` of itself, stands left of an arrow one unfolding down. The control hands `X` on inside a tuple, which holds `Good` strictly. The nested block's tail is a tuple type; a tail that is `Inner`'s bare call is `a_block_whose_tail_re_sticks_is_read_by_its_tail`'s.
#[test]
fn a_group_nested_in_a_member_reads_the_members_parameter_through_its_own_summary() {
    control(
        r#"
        use /std/{Nat}

        induct Void: pub Type
        end

        let Outer(X: Type, n: Nat) -> Type =>
            match n
            | 0 => (() => let Inner(k: Nat) -> Type => match k | 0 => X | j + 1 => {Nat, Inner(j)} end; {Nat, Inner(n)})()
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

// `Inner`, nested in `Outer`'s second arm, answers `Outer` again at nought, so each leads back to the other: a summary of the one is climbed inside the other's, and reads what the other holds so far. `Good`, holding an `Outer` of itself, stands in a tuple at every depth, and left of an arrow once `Outer`'s first arm negates what it is handed, which `Inner` alone reaches. `curios-cert`'s `recheck::positivity_tests` puts the same declarations to the certifier under this name, and `tests::runaways` states the budget they answer inside.
#[test]
fn a_group_nested_in_a_member_that_leads_back_to_it_is_read_by_the_two_unfoldings() {
    control(
        r#"
        use /std/{Nat}

        induct Void: pub Type
        end

        let Outer(X: Type, n: Nat) -> Type =>
            match n
            | 0 => X
            | m + 1 => (() => let Inner(k: Nat) -> Type => match k | 0 => Outer(X, m) | j + 1 => {Nat, Inner(j)} end; {Nat, Inner(m)})()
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

        let AllSmall(@X: Type, l: List(X)) -> Prop =>
            match l | [] => Bool/True | [_, ..rest] => AllSmall(rest) end;

        let Twice(@Y: Type, l: List(Y), n: Nat) -> Prop =>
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

// A block is read by its tail: by the call forcing opens it to where its tail reaches one that sticks, and by that tail opened over its members where forcing keeps it whole. `S`'s field is a local group closed over `X` whose tail is a call of its own member, which forcing hands back as that call: read whole at `Mixed`, `G`, holding an `S` of itself, would be refused though the group puts `X` in a tuple alone, where the same group under a type former or written at the top level is read by its summary. The second program's tail is a `match` stuck on `n` whose arm calls the member, and the third is a definition returning its local helper's call.
#[test]
fn a_block_whose_tail_re_sticks_is_read_by_its_tail() {
    let bare = r#"
        use /std/{Nat}

        struct S(X: Type): pub Type {
            n: Nat,
            f: (() => let R(k: Nat) -> Type => match k | 0 => X | _ => {Nat, R(k - 1)} end; R(n))(),
        }

        induct G: pub Type
        | g(s: S(G))
        | z()
        end

        pub let use_it(b: G) -> Nat => match b | g(_) => 1 | z() => 0 end;

        /std/print("bare tail")
        "#;
    assert_eq!(run(bare), b"bare tail");

    let stuck = r#"
        use /std/{Nat}

        struct S(X: Type): pub Type {
            n: Nat,
            f: (() => let R(k: Nat) -> Type => match k | 0 => X | _ => {Nat, R(k - 1)} end;
                match n | 0 => Nat | _ => {Nat, R(n)} end)(),
        }

        induct G: pub Type
        | g(s: S(G))
        | z()
        end

        pub let use_it(b: G) -> Nat => match b | g(_) => 1 | z() => 0 end;

        /std/print("stuck tail")
        "#;
    assert_eq!(run(stuck), b"stuck tail");

    let definition = r#"
        use /std/{Nat}

        let Outer(X: Type, n: Nat) -> Type =>
            let Inner(k: Nat) -> Type => match k | 0 => X | j + 1 => {Nat, Inner(j)} end;
            Inner(n);

        induct Good: pub Type
        | c(n: Nat, f: Outer(Good, n))
        | z()
        end

        pub let use_it(b: Good) -> Nat => match b | c(n, _) => n | z() => 0 end;

        /std/print("inner only")
        "#;
    assert_eq!(run(definition), b"inner only");
}

// A binder typed by a definition that answers a type through a local recursion applied in its tail is classified as the call it is: `f(n)` is forced to the block whose tail `a(n)` re-sticks on `n`, and its sort is read off the member's type, where a block read by no rule left the certifier refusing a program the elaborator admits.
#[test]
fn a_binder_typed_through_a_local_recursion_is_classified() {
    let source = r#"
        use /std/{Nat}
        pub let f(n: Nat) -> Type =>
            let a(k: Nat) -> Type => match k | 0 => Nat | s + 1 => a(s) end;
            a(n);
        pub let same(x: f(3)) -> f(3) => x;
        pub let g(n: Nat, x: f(n)) -> Nat => 0;
        /std/print("x")
        "#;
    assert_eq!(run(source), b"x");
}

// A type computed by two local recursions, the second calling the first, is forced to a block that stands in another, and is classified by the innermost tail wherever it is asked for: a parameter's by the certifier, and a field's and a payload's by erasure too.
#[test]
fn a_type_computed_by_one_local_recursion_through_another_is_classified() {
    let source = r#"
        use /std/{Nat}
        let T(n: Nat) -> Type =>
            let first(k: Nat) -> Type => match k | 0 => {} | j + 1 => {first(j)} end;
            let second(k: Nat) -> Type => match k | 0 => Nat | j + 1 => first(j) end;
            second(n);
        let given(n: Nat, _t: T(n)) -> Nat => n;
        struct Held: Type { n: Nat, held: T(n) }
        induct Carried: Type
        | carried(n: Nat, held: T(n))
        end
        let read(c: Carried) -> Nat => match c | carried(0, held) => held | carried(n, _) => n end;
        /std/print(Nat/to_str(given(1, ()) + read(Carried/carried(0, 4)) + Held { n = 2, held = ((),) }.n))
        "#;
    assert_eq!(run(source), b"7");
}

// The tail of a kept block is forced before it is read, so a `let` between the local recursion and the `match` that sticks hides nothing.
#[test]
fn a_type_computed_past_a_let_inside_a_local_recursion_is_classified() {
    let source = r#"
        use /std/{Nat}
        pub let T(n: Nat) -> Type =>
            let below(j: Nat) -> Type => match j | 0 => Nat | s + 1 => below(s) end;
            let m = n;
            match m | 0 => Nat | _ => below(m) end;
        pub let given(n: Nat, _t: T(n)) -> Nat => n;
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// The elaborator reads the same type's sort where a list literal's element stands at it, through the same `let`.
#[test]
fn a_list_literal_at_a_type_computed_past_a_let_is_classified() {
    let source = r#"
        use /std/{List, Nat}
        let T(n: Nat) -> Type =>
            let below(j: Nat) -> Type => match j | 0 => Nat | s + 1 => below(s) end;
            let m = n;
            match m | 0 => Nat | _ => below(m) end;
        let one(n: Nat, t: T(n)) -> List(T(n)) => [t];
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A field's type read off a parameter whose own type a recursive call comes to, a function into types applied and a record holding a type projected, is classified as where that type is written out. Erasure is the first to classify a declared field's type, so left unread it stopped the compile.
#[test]
fn a_type_read_off_a_recursive_calls_function_or_record_is_classified() {
    let source = r#"
        use /std/{Nat}
        let Fam(n: Nat) -> Type => match n | 0 => (Nat) -> Type | m + 1 => Fam(m) end;
        struct Applied(F: Fam(1)): Type { n: Nat, held: F(0) }
        let applied(h: Applied((_) => Nat)) -> Nat => let x: Nat = h.held; x + h.n;
        let Row(n: Nat) -> Type => match n | 0 => {Type, Nat} | m + 1 => Row(m) end;
        struct Projected(r: Row(1)): Type { n: Nat, held: r.0 }
        let projected(h: Projected((Nat, 0))) -> Nat => let x: Nat = h.held; x + h.n;
        let a: Applied((_) => Nat) = Applied { n = 1, held = 2 };
        let b: Projected((Nat, 0)) = Projected { n = 10, held = 20 };
        /std/print(Nat/to_str(applied(a) + projected(b)))
        "#;
    assert_eq!(run(source), b"33");
}
