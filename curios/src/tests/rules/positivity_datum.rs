//! A value standing where data is expected, read past the type parameters it carries: a list beside a proof of its length, a vector, a count of a family's own children, a proposition a stuck `match` computes, a callback, and what is no datum: a value a proof casts to a variable it equates with a sort, a parameter answering a type where it stands outside a datum, and a family at a sort its caller states.

use {super::test_support::*, crate::test_support::*, curios_core::Polarity, curios_elab::Error};

// `Box`'s `T` stands in its list, strictly, and as `#ListLen`'s element type inside an index of `Eq` at `Nat`, a datum: one value at every instance of `T`. So `N`, holding a `Box` of itself, is admitted. The control stores `T` left of an arrow in the list.
#[test]
fn a_list_beside_a_proof_of_its_length_is_strict_in_its_element() {
    control(
        r#"
        use /std/{Nat, List, Eq}

        struct Box(T: Type): pub Type { items: List(T), k: Nat, @ok: Eq()(List/length(items), k) }

        induct N: pub Type
        | tip()
        | node(kids: Box(N))
        end

        /std/print("box")
        "#,
        b"box",
    )
    .refused(&[("items: List(T)", "items: List((T) -> Nat)")])
    .by_elaborator_in(
        "/N",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/N")),
    );
}

// `/std/List/Sized` is `Box` with its count a parameter, so a family holds a vector of itself. The control holds a vector of its refutations.
#[test]
fn a_family_holds_a_vector_of_itself() {
    control(
        r#"
        use /std/{Nat, List}

        induct Rose: pub Type
        | tip()
        | node(k: Nat, kids: List/Sized(Rose, k))
        end

        /std/print("rose")
        "#,
        b"rose",
    )
    .refused(&[("kids: List/Sized(Rose, k)", "kids: List/Sized((Rose) -> Nat, k)")])
    .by_elaborator_in(
        "/Rose",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/Rose")),
    );
}

// `/std/List/Sized` states its count in an index of `Eq`, and an index is read both ways, so a family handing one the count of its own children reaches itself both ways. `Node` counts them at a type parameter, which a count, a number whatever the parameter is given, is read past. `curios-cert`'s `recheck::positivity_tests` puts the same declarations to the certifier under this name. Rename both or neither.
#[test]
fn a_family_counts_its_own_children_at_a_parameter_alone() {
    control(
        r#"
        use /std/{Nat, List}

        struct Node(T: Type): pub Type { kids: List(T), weights: List/Sized(Nat, List/length(kids)) }

        induct Tree: pub Type
        | node(n: Node(Tree))
        end

        /std/print("tree")
        "#,
        b"tree",
    )
    .refused(&[(
        "node(n: Node(Tree))",
        "node(kids: List(Tree), weights: List/Sized(Nat, List/length(kids)))",
    )])
    .by_elaborator_in(
        "/Tree",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/Tree")),
    );
}

// `Good` is a proposition a `match` on `M`'s field computes, no instance deciding it: read through its arms, the `some` arm's comparison stands in an index of `Eq` at `Bool`, a datum, so `V` is strict in `M` through its root alone and `T`, holding an `M` of itself, is admitted. The control's arm stores `V` left of an arrow.
#[test]
fn a_proposition_a_stuck_match_computes_over_a_list_is_read_past_its_element() {
    control(
        r#"
        use /std/{Nat, List, Option, Bool}

        let Good(@V: Type, r: Option(List(V))) -> Prop =>
            match r | none() => Bool/True | some(l) => Bool/Holds(List/length(l) < 9) end;

        struct M(V: Type): pub Type { root: Option(List(V)), @ok: Good(root) }

        induct T: pub Type
        | leaf()
        | hold(m: M(T))
        end

        /std/print("good")
        "#,
        b"good",
    )
    .refused(&[("root: Option(List(V))", "root: Option(List((V) -> Bool))")])
    .by_elaborator_in(
        "/T",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/T")),
    );
}

// A callback passed to a function a datum calls names the type parameter at its binder: the whole call is one value at every instance, the callback with it, so `N`, holding a `C` of itself, is admitted.
#[test]
fn a_predicate_written_with_a_callback_is_read_past_its_binder() {
    let source = r#"
        use /std/{List, Bool}

        struct C(T: Type): pub Type { items: List(T), @ok: Bool/Holds(List/any(items, (x) => true)) }

        induct N: pub Type
        | tip()
        | node(c: C(N))
        end

        /std/print("callback")
        "#;
    assert_eq!(run(source), b"callback");
}

// A parameter answering a type once applied is a type parameter as one declared at a sort is: a datum can apply it but never take apart what it answers. So `F`, standing only inside a datum, the count a recursive `Measure` makes of `k`, whose every call hands it on, reads `Unused`; read as a value parameter, it would read `Mixed`.
#[test]
fn a_parameter_answering_a_type_is_read_past_in_a_datum() {
    let polarities = family_polarities(
        r#"
        use /std/{Nat, Eq}

        pub let Measure(@G: (Nat) -> Type, k: Nat) -> Nat =>
            match k | 0 => 0 | m + 1 => Measure(@G, m) end;

        pub struct Fam(F: (Nat) -> Type, n: Nat): pub Type { k: Nat, @ok: Eq()(Measure(@F, k), n) }

        /std/print("")
        "#,
    );
    assert_eq!(polarities["/Fam"], vec![Polarity::Unused, Polarity::Mixed]);
}

// What is no datum keeps today's reading: an index at a type a variable stands for, which a proof could equate with a sort; an index at a family one of whose payloads is a sort; a value parameter, whose value a datum depends on; and a tuple holding a type beside a number, whose number a datum can project and compute on. Each reads `Mixed` where reading it as a datum would read `Unused`.
#[test]
fn what_is_no_datum_is_read_as_before() {
    let polarities = family_polarities(
        r#"
        use /std/{Nat, List, Eq}

        pub struct Variable(T: Type): pub Type { A: Type, f: (@X: Type) -> A, @ok: Eq()(f(@T), f(@T)) }

        pub induct Any: pub Type
        | any(@A: Type, a: A)
        end

        pub struct Sorted(T: Type): pub Type { @ok: Eq()(Any/any(@List(T), []), Any/any(@List(T), [])) }

        pub struct Counted(T: Type, n: Nat): pub Type { items: List(T), @ok: Eq()(List/length(items), n) }

        pub struct Tupled(p: {Type, Nat}): pub Type { @ok: Eq()(p.1, p.1) }

        /std/print("")
        "#,
    );
    assert_eq!(polarities["/Variable"], vec![Polarity::Mixed]);
    assert_eq!(polarities["/Sorted"], vec![Polarity::Mixed]);
    assert_eq!(
        polarities["/Counted"],
        vec![Polarity::Strict, Polarity::Mixed]
    );
    assert_eq!(polarities["/Tupled"], vec![Polarity::Mixed]);
}

// A value at a type a proof equates with a sort can be the type parameter itself: `W`'s `T` stands only inside the cast `G`'s `x` is handed, at `A`, a variable `p` equates with `Type`, and `G` puts what `x` casts back to left of an arrow. Read as a datum, `W` would be `Unused` in `T`, and a family holding a `W` of itself would hold a function out of itself; `T` reads `Neg`, while the cast's head and its instance, which only select its one arm, are read past.
#[test]
fn a_value_a_proof_casts_to_a_variable_it_equates_with_a_sort_carries_the_type_parameter() {
    let polarities = family_polarities(
        r#"
        use /std/{Eq}

        pub induct E: pub Type
        end

        pub let down(@B: Type, q: Eq()(B, Type), x: B) -> Type =>
            Eq/subst((X: Type) => X, q, x);

        pub induct G(B: Type, q: Eq()(B, Type), x: B): pub Type
        | mk(f: (down(q, x)) -> E)
        end

        pub induct W(T: Type, A: Type, p: Eq()(A, Type)): pub Type
        | mk(g: G(A, p, Eq/subst((X: Type) => X, Eq/sym(p), T)))
        end

        /std/print("")
        "#,
    );
    assert_eq!(
        polarities["/W"],
        vec![Polarity::Neg, Polarity::Unused, Polarity::Unused]
    );
}

// A proof standing as a datum may equate a variable with a sort: `IsType(A)` holds no payload, so its proof is data and is read past, but the value `G` casts by it stands at `A`, which `W` hands `Type`, a sort, so `T` there is read where it stands, left of the arrow `G` puts the cast's answer in.
#[test]
fn a_proof_datum_equating_a_variable_with_a_sort_leaves_the_value_it_casts_read() {
    let polarities = family_polarities(
        r#"
        pub induct E: pub Type
        end

        pub induct IsType: (X: Type) -> pub Prop
        | is(): (Type)
        end

        pub let castT(@A: Type, p: IsType(A), x: A) -> Type =>
            match p | is() => x end;

        pub induct G(A: Type, p: IsType(A), x: A): pub Type
        | mk(f: (castT(p, x)) -> E)
        end

        pub induct W(T: Type): pub Type
        | mk(g: G(Type, IsType/is(), T))
        end

        /std/print("")
        "#,
    );
    assert_eq!(polarities["/W"], vec![Polarity::Neg]);
}

// A parameter answering a type is read past inside a datum and nowhere else: `W`'s `F` stands in the count `Measure` makes of `m`, which alone reads `Unused`, and is handed to `G` at a parameter that answers a type, which is no datum, so it is read there at what `G` makes of its `H`, applied left of an arrow, and `W` is `Mixed` in it.
#[test]
fn a_parameter_answering_a_type_read_past_in_a_datum_is_read_where_else_it_stands() {
    let polarities = family_polarities(
        r#"
        use /std/{Nat, Eq}

        pub induct E: pub Type
        end

        pub let Measure(@G: (Nat) -> Type, k: Nat) -> Nat =>
            match k | 0 => 0 | m + 1 => Measure(@G, m) end;

        pub induct G(H: (Nat) -> Type, n: Nat): pub Type
        | mk(f: (H(n)) -> E)
        end

        pub induct W(F: (Nat) -> Type, k: Nat): pub Type
        | mk(m: Nat, @ok: Eq()(Measure(@F, m), k), g: G(F, k))
        end

        /std/print("")
        "#,
    );
    assert_eq!(polarities["/W"], vec![Polarity::Mixed, Polarity::Mixed]);
}

// A family that leaves its parameter's sort to its caller is data only where its payloads are at the sort a use states: `Maybe(Type)` holds a type, so the `some(T)` `G` is handed is no datum, and `N`, holding a `W` of itself through it, reaches itself left of the arrow `G` puts `Unwrap` in. The control hands `G` a `none()`.
#[test]
fn a_family_leaving_its_sort_to_its_caller_is_no_datum_at_a_sort() {
    control(
        r#"
        induct E: pub Type
        end

        induct Maybe(A: Sort): pub Type
        | some(x: A)
        | none()
        end

        let Unwrap(d: Maybe(Type)) -> Type =>
            match d | some(x) => x | none() => {} end;

        induct G(d: Maybe(Type)): pub Type
        | mk(f: (Unwrap(d)) -> E)
        end

        induct W(T: Type): pub Type
        | mk(g: G(Maybe/none()))
        end

        induct N: pub Type
        | tip()
        | node(w: W(N))
        end

        /std/print("maybe")
        "#,
        b"maybe",
    )
    .refused(&[("G(Maybe/none())", "G(Maybe/some(T))")])
    .by_elaborator_in(
        "/N",
        |error| matches!(error, Error::NotStrictlyPositive { name, .. } if *name == global("/N")),
    );
}
