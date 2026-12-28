//! A concept that takes the dictionary it speaks of: what it states of it, where its witness stands, and what a key reads.

use {crate::test_support::*, curios_common::fill};

// A concept may take the dictionary it speaks of, as a type does: `Lawful(A, use Same(A))` holds what is proved of `Same`'s method and no copy of it, so its laws are of the `Same` a signature names beside it. Its witness is declared at the dictionary resolution finds and keyed by the type alone, and a container's is found through the table two levels down, each premise named through the witness that builds the dictionary above it.
#[test]
fn a_concept_over_a_dictionary_states_what_holds_of_it() {
    let source = r#"
        use /std/{Nat, Bool, Eq, Option, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b),
            refl(a: A) -> Holds(Same/same(a, a))
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h),
            refl(a) => Eql/Lawful/refl(a)
        }
        satisfy (@A: Type, use Same(A)) -> Same(Option(A)) {
            same(a, b) =>
                match a
                | some(x) => match b | some(y) => Same/same(x, y) | none() => false end
                | none() => match b | some(_) => false | none() => true end
                end
        }
        satisfy (@A: Type, use Same(A), use Lawful(A)) -> Lawful(Option(A)) {
            eq(a, b, h) =>
                match a
                | some(x) =>
                    match b
                    | some(y) => Eq/cong((z: A) => Option/some(z), Lawful/eq(x, y, h))
                    | none() => match h end
                    end
                | none() => match b | some(_) => match h end | none() => Eq/refl() end
                end,
            refl(a) => match a | some(x) => Lawful/refl(x) | none() => True/qed() end
        }
        let crossed(@A: Type, use Same(A), use Lawful(A), a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b) =>
            Lawful/eq(a, b, h);
        let moved(
            a: Option(Option(Nat)),
            b: Option(Option(Nat)),
            h: Holds(Same/same(a, b)),
            F: (Option(Option(Nat))) -> Type,
            x: F(a),
        ) -> F(b) =>
            Eq/subst(F, crossed(a, b, h), x);
        let deep: Option(Option(Nat)) = Option/some(Option/some(1));
        print(Nat/to_str(moved(deep, deep, Lawful/refl(deep), (_) => Nat, 7)))
        "#;

    assert_eq!(run(source), b"7");
}

// The laws of a concept that holds another take that one's laws as a superclass, at the dictionary theirs holds: `LawfulOrder(A, use Order(A))` reads `Lawful(A)` at `Order`'s own `Same`, so a law of the order and a law of the equality meet at one dictionary, where two concepts each holding `Same` are refused as a fork.
#[test]
fn the_laws_of_a_concept_take_the_laws_beneath_it_at_its_own_dictionary() {
    let source = r#"
        use /std/{Nat, Bool, Eq, print, prove}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        pub concept Order(A: Type): pub Type {
            use Same(A),
            below(A, A) -> Bool
        }
        pub concept LawfulOrder(A: Type, use Order(A)): pub Type {
            use Lawful(A),
            tie(a: A, b: A, h: Holds(Order/below(a, b)), k: Holds(Order/below(b, a))) -> Holds(Same/same(a, b))
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        satisfy Order(Nat) {
            below(a, b) => a <= b
        }
        satisfy LawfulOrder(Nat) {
            tie(a, b, h, k) => prove()
        }
        let tied(
            @A: Type,
            use Order(A),
            use LawfulOrder(A),
            a: A,
            b: A,
            h: Holds(Order/below(a, b)),
            k: Holds(Order/below(b, a)),
        ) -> Eq()(a, b) =>
            Lawful/eq(a, b, LawfulOrder/tie(a, b, h, k));
        let moved(a: Nat, b: Nat, h: Holds(a <= b), k: Holds(b <= a), F: (Nat) -> Type, x: F(a)) -> F(b) =>
            Eq/subst(F, tied(a, b, h, k), x);
        print(Nat/to_str(moved(3, 3, True/qed(), True/qed(), (_) => Nat, 7)))
        "#;

    assert_eq!(run(source), b"7");
}

// The laws beneath are asked at the dictionary the order holds, which a pair's order holds as the pair's `Same` applied to its parts' own, read through the order's slot: the laws of the pair's `Same` are found there, their premises named through that witness where unification sees them only beneath the `Same` each part's order holds. Without them the laws of the order are refused for want of them.
#[test]
fn the_laws_beneath_are_found_at_a_pair_through_the_slot_its_order_holds() {
    let program = |laws: &str| {
        fill!(
            r#"
            use /std/{Bool, Eq, Ordering, print}
            pub concept Same(A: Type): pub Type { same(A, A) -> Bool }
            pub concept SameLaws(A: Type, use Same(A)): pub Prop {
                refl(a: A) -> Eq()(Same/same(a, a), Same/same(a, a)),
            }
            pub concept Order(A: Type): pub Type { use Same(A), rank(A, A) -> Ordering }
            pub concept OrderLaws(A: Type, use Order(A)): pub Prop {
                use SameLaws(A),
                tie(a: A) -> Eq()(Order/rank(a, a), Ordering/eq()),
            }
            pub struct Pair(A: Type, B: Type): pub Type { x: A, y: B }
            satisfy (@A: Type, @B: Type, use Same(A), use Same(B)) -> Same(Pair(A, B)) {
                same(a, b) => Same/same(a.x, b.x) && Same/same(a.y, b.y),
            }
            ${laws}
            satisfy (@A: Type, @B: Type, use Order(A), use Order(B)) -> Order(Pair(A, B)) {
                rank(_, _) => Ordering/eq(),
            }
            satisfy (@A: Type, @B: Type, use Order(A), use OrderLaws(A), use Order(B), use OrderLaws(B)) -> OrderLaws(Pair(A, B)) {
                tie(_) => Eq/refl(),
            }
            let _itself(
                @A: Type,
                @B: Type,
                use Order(A),
                use OrderLaws(A),
                use Order(B),
                use OrderLaws(B),
                p: Pair(A, B),
            ) -> Eq()(Same/same(p, p), Same/same(p, p)) =>
                SameLaws/refl(p);
            print("ok")
            "#,
            laws,
        )
    };

    assert_eq!(
        run(&program(
            "satisfy (@A: Type, @B: Type, use Same(A), use SameLaws(A), use Same(B), use SameLaws(B)) -> SameLaws(Pair(A, B)) { refl(_) => Eq/refl() }"
        )),
        b"ok"
    );
    let report = error(&program(""));
    assert!(
        report.contains("wanted: `SameLaws(Pair(A, B)")
            && report.contains("needed by `OrderLaws` for its `SameLaws` superclass"),
        "{report}"
    );
}

// A concept that bundles holds a dictionary and that dictionary's laws as superclasses, the laws' slot resolving to the superclass before it: one premise then reaches the operations and every law, two levels down, as a container's one premise does.
#[test]
fn a_concept_holds_a_dictionary_and_its_laws_as_superclasses() {
    let source = r#"
        use /std/{Nat, Bool, Bytes, Eq, print, prove}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        pub concept Order(A: Type): pub Type {
            use Same(A),
            below(A, A) -> Bool
        }
        pub concept LawfulOrder(A: Type, use Order(A)): pub Type {
            use Lawful(A),
            tie(a: A, b: A, h: Holds(Order/below(a, b)), k: Holds(Order/below(b, a))) -> Holds(Same/same(a, b))
        }
        pub concept Keyed(A: Type): pub Type {
            use Order(A),
            use LawfulOrder(A),
            code(A) -> Bytes
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        satisfy Order(Nat) {
            below(a, b) => a <= b
        }
        satisfy LawfulOrder(Nat) {
            tie(a, b, h, k) => prove()
        }
        satisfy Keyed(Nat) {
            code(a) => Bytes/of_nat(a)
        }
        let tied(@A: Type, use Keyed(A), a: A, b: A, h: Holds(Order/below(a, b)), k: Holds(Order/below(b, a))) -> Eq()(a, b) =>
            Lawful/eq(a, b, LawfulOrder/tie(a, b, h, k));
        let moved(a: Nat, b: Nat, h: Holds(a <= b), k: Holds(b <= a), F: (Nat) -> Type, x: F(a)) -> F(b) =>
            Eq/subst(F, tied(a, b, h, k), x);
        print(Nat/to_str(moved(3, 3, True/qed(), True/qed(), (_) => Nat, 7)))
        "#;

    assert_eq!(run(source), b"7");
}

// The same where the concept beneath is held twice: an embedding holds both its monads, and its laws take each monad's laws at the monad the embedding holds, so a law of the monad rewrites beneath the embedding.
#[test]
fn the_laws_of_an_embedding_take_each_monads_laws() {
    let source = r#"
        use /std/{Eq, print}
        pub concept Mon(M: (Type) -> Type): pub Type {
            pure(@A: Type, A) -> M(A),
            bind(@A: Type, @B: Type, M(A), (A) -> M(B)) -> M(B)
        }
        pub concept Embed(M: (Type) -> Type, N: (Type) -> Type): pub Type {
            use Mon(M),
            use Mon(N),
            lift(@A: Type, M(A)) -> N(A)
        }
        pub concept LawfulMon(M: (Type) -> Type, use Mon(M)): pub Type {
            r_id(@A: Type, m: M(A)) -> Eq()(Mon/bind(m, (a: A) => Mon/pure(@M, a)), m)
        }
        pub concept LawfulEmbed(M: (Type) -> Type, N: (Type) -> Type, use Embed(M, N)): pub Type {
            use LawfulMon(M),
            use LawfulMon(N),
            keeps_pure(@A: Type, a: A) -> Eq()(Embed/lift(@M, @N, Mon/pure(@M, a)), Mon/pure(@N, a))
        }
        let lifted(@M: (Type) -> Type, @N: (Type) -> Type, use Embed(M, N), use LawfulEmbed(M, N), @A: Type, m: M(A))
            -> Eq()(Embed/lift(@M, @N, Mon/bind(m, (a: A) => Mon/pure(@M, a))), Embed/lift(@M, @N, m)) =>
            Eq/cong((x: M(A)) => Embed/lift(@M, @N, x), LawfulMon/r_id(@M, m));
        print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A registered law is of the registered dictionary and of no other: asked at one written by hand, through the method and through a function's premise alike, it is no witness, where a law carried across would prove `0` and `1` one.
#[test]
fn a_law_does_not_cross_to_another_dictionary() {
    let one = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        let always: Same(Nat) = Same { same(a, b) => true };
        let forged: Eq()(0, 1) = Lawful/eq(@Nat, use always, 0, 1, True/qed());
        print("no")
        "#;

    let another = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        let always: Same(Nat) = Same { same(a, b) => true };
        let crossed(@A: Type, use Same(A), use Lawful(A), a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b) =>
            Lawful/eq(a, b, h);
        let forged: Eq()(0, 1) = crossed(@Nat, use always, 0, 1, True/qed());
        print("no")
        "#;

    let message = error(one);
    assert!(message.contains("no witness"), "got: {message}");
    assert!(
        message.contains("wanted: `Lawful(Nat, use always)`"),
        "got: {message}"
    );

    let message = error(another);
    assert!(message.contains("no witness"), "got: {message}");
    assert!(
        message.contains("wanted: `Lawful(Nat, use always)`"),
        "got: {message}"
    );
}

// A dictionary written by hand takes its laws as a value of the concept at it, supplied where the registered pair would be resolved.
#[test]
fn a_hand_written_dictionary_takes_its_laws_as_a_value() {
    let source = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        let exact: Same(Nat) = Same { same(a, b) => a == b };
        let exact_laws: Lawful(Nat, use exact) = Lawful { eq(a, b, h) => Eql/Lawful/eq(a, b, h) };
        let crossed(@A: Type, use Same(A), use Lawful(A), a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b) =>
            Lawful/eq(a, b, h);
        let moved(a: Nat, b: Nat, h: Holds(a == b), F: (Nat) -> Type, x: F(a)) -> F(b) =>
            Eq/subst(F, crossed(@Nat, use exact, use exact_laws, a, b, h), x);
        print(Nat/to_str(moved(3, 3, True/qed(), (_) => Nat, 7)))
        "#;

    assert_eq!(run(source), b"7");
}

// A dictionary is no part of a witness's key, so one witness stands at a type: a second is a duplicate, and one written at a dictionary is refused for writing it, since a witness is declared at the one resolution finds.
#[test]
fn a_witness_over_a_dictionary_is_one_at_its_key_and_writes_none() {
    let one = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        print("no")
        "#;

    let another = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        let always: Same(Nat) = Same { same(a, b) => true };
        satisfy Lawful(Nat, use always) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        print("no")
        "#;

    let message = error(one);
    assert!(message.contains("duplicate witness"), "got: {message}");
    assert!(
        message.contains("`Lawful` has two witnesses for the head `Nat`"),
        "got: {message}"
    );

    let message = error(another);
    assert!(message.contains("misplaced dictionary"), "got: {message}");
    assert!(
        message.contains("a witness's signature writes a `use` argument"),
        "got: {message}"
    );
}

// The laws hold no dictionary, so a premise of them alone names none: the signature names the concept beside its laws.
#[test]
fn the_laws_alone_name_no_dictionary() {
    let source = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds, True}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Type {
            eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            eq(a, b, h) => Eql/Lawful/eq(a, b, h)
        }
        let alone(@A: Type, use Lawful(A), a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b) =>
            Lawful/eq(a, b, h);
        print("no")
        "#;

    let message = error(source);
    assert!(message.contains("no witness"), "got: {message}");
    assert!(message.contains("wanted: `Same(A)`"), "got: {message}");
}

// A recursive type's laws recurse through their own key, over a method the type's other witness holds.
#[test]
fn the_laws_of_a_recursive_type_recurse_through_their_own_key() {
    let source = r#"
        use /std/{Nat, Bool, Eq, print}
        use /std/ops/{Eql}
        use /std/Bool/{Holds}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Reflexive(A: Type, use Same(A)): pub Type {
            refl(a: A) -> Holds(Same/same(a, a))
        }
        pub induct Tree: pub Type
        | leaf(Nat)
        | node(Tree, Tree)
        end
        satisfy Same(Tree) {
            same(a, b) =>
                match a
                | leaf(x) => match b | leaf(y) => x == y | node(_, _) => false end
                | node(l, r) =>
                    match b
                    | leaf(_) => false
                    | node(m, s) => match Same/same(l, m) | true => Same/same(r, s) | false => false end
                    end
                end
        }
        satisfy Reflexive(Tree) {
            refl(a) =>
                match a
                | leaf(x) => Eql/Lawful/refl(x)
                | node(l, r) =>
                    Eq/subst(
                        (b: Bool) => Holds(match b | true => Same/same(r, r) | false => false end),
                        Eq/sym(Reflexive/refl(l)),
                        Reflexive/refl(r))
                end
        }
        let checked(t: Tree, @same: Holds(Same/same(t, t))) -> Nat => 7;
        let held(t: Tree) -> Nat => checked(t, @Reflexive/refl(t));
        print(Nat/to_str(held(Tree/node(Tree/leaf(1), Tree/leaf(2)))))
        "#;

    assert_eq!(run(source), b"7");
}

// A premise is weighed against its witness's head by what a key reads of each, and a dictionary is weighed in neither. Counted in the premise, it would refuse an ordinary witness its part's laws; counted in the head, it would admit a premise at a larger type, under which resolution need not end.
#[test]
fn a_premise_is_weighed_by_what_a_key_reads() {
    let part = r#"
        use /std/{Nat, Bool, List, Option, print, prove}
        use /std/Bool/{Holds}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Prop {
            refl(a: A) -> Holds(Same/same(a, a))
        }
        pub concept Sized(A: Type): pub Type {
            size(A) -> Nat
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Lawful(Nat) {
            refl(_) => prove()
        }
        satisfy (@A: Type, use Same(A), use Lawful(A)) -> Sized(Option(A)) {
            size(a) =>
                match a
                | some(x) => match Same/same(x, x) | true => 1 | false => 0 end
                | none() => 0
                end
        }
        print(Nat/to_str(Sized/size(Option/some(3))))
        "#;
    let grows = r#"
        use /std/{Nat, Bool, List, Option, print, prove}
        use /std/Bool/{Holds}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Prop {
            refl(a: A) -> Holds(Same/same(a, a))
        }
        pub concept Sized(A: Type): pub Type {
            size(A) -> Nat
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy (@A: Type, use Same(A)) -> Same(Option(A)) {
            same(a, b) =>
                match a
                | some(x) => match b | some(y) => Same/same(x, y) | none() => false end
                | none() => match b | some(_) => false | none() => true end
                end
        }
        satisfy (@A: Type, use Same(A), use Sized(List(Option(A)))) -> Lawful(Option(A)) {
            refl(_) => prove()
        }
        print("no")
        "#;

    assert_eq!(run(part), b"1");

    let message = error(grows);
    assert!(message.contains("non-regular premise"), "got: {message}");
    assert!(
        message.contains("premise: `Sized(List(Option(A)))`"),
        "got: {message}"
    );
}

// A concept of dictionaries alone has no argument a key reads, so a witness of it is refused where it is declared, where none could find it.
#[test]
fn a_concept_of_dictionaries_alone_keys_no_witness() {
    let source = r#"
        use /std/{Nat, Bool, List, Option, print, prove}
        use /std/Bool/{Holds}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Lawful(A: Type, use Same(A)): pub Prop {
            refl(a: A) -> Holds(Same/same(a, a))
        }
        pub concept Sized(A: Type): pub Type {
            size(A) -> Nat
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        pub concept Fixed(use Same(Nat)): pub Type {
            fixed() -> Nat
        }
        satisfy Fixed() {
            fixed() => 3
        }
        print("no")
        "#;

    let message = error(source);
    assert!(message.contains("unkeyed witness"), "got: {message}");
    assert!(
        message.contains("the concept `Fixed` has no parameters to key on"),
        "got: {message}"
    );
}

// A missing witness is explained by its key, which a dictionary is no part of: the labels a tuple's key keeps, and the argument nothing inferred, counted among the arguments the key reads.
#[test]
fn a_missing_witness_is_explained_past_a_dictionary() {
    let labeled = r#"
        use /std/{Nat, Bool, print}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Named(use Same(Nat), A: Type): pub Type {
            name(A) -> Nat
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Named({Nat, Nat}) {
            name(a) => a.0
        }
        let point: {x: Nat, y: Nat} = (x = 1, y = 2);
        print(Nat/to_str(Named/name(point)))
        "#;
    let open = r#"
        use /std/{Nat, Bool, print}
        pub concept Same(A: Type): pub Type {
            same(A, A) -> Bool
        }
        pub concept Into(A: Type, use Same(A), B: Type): pub Type {
            into(A) -> B
        }
        satisfy Same(Nat) {
            same(a, b) => a == b
        }
        satisfy Into(Nat, Bool) {
            into(n) => n == 0
        }
        pub let discard(@A: Type, x: A) -> Nat => 0;
        print(Nat/to_str(discard(Into/into(1))))
        "#;

    let message = error(labeled);
    assert!(
        message.contains("labels are part of the type"),
        "got: {message}"
    );
    assert!(
        message.contains("the witness for `{_, _}` does not cover `{x: _, y: _}`"),
        "got: {message}"
    );

    let message = error(open);
    assert!(message.contains("uninferred argument"), "got: {message}");
    assert!(
        message.contains("a witness stands for `Into(Nat, Bool)`"),
        "got: {message}"
    );
    assert!(
        message.contains("the 2nd argument of the witness wanted"),
        "got: {message}"
    );
}

// Laws are declared at `Prop`, where one concept's take another's as a superclass and a concept at `Type` bundles a dictionary with its laws: the bundle holds the laws in a slot, and the program erases to what it does with no laws declared. Declared at `Type`, the same laws are kept, so what is compared tells the two apart.
#[test]
fn laws_at_prop_are_a_superclass_are_bundled_and_leave_nothing_at_run_time() {
    let program = |laws: &str, slot: &str, witnesses: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List, Proc, Eq, print, prove}
            use /std/ops/{Eql}
            use /std/Bool/{Holds}
            pub concept Same(A: Type): pub Type {
                same(A, A) -> Bool
            }
            pub concept Order(A: Type): pub Type {
                use Same(A),
                below(A, A) -> Bool
            }
            ${laws}
            pub concept Keyed(A: Type): pub Type {
                use Order(A),
                ${slot}
                code(A) -> Nat
            }
            satisfy Same(Nat) {
                same(a, b) => a == b
            }
            satisfy Order(Nat) {
                below(a, b) => a <= b
            }
            ${witnesses}
            satisfy Keyed(Nat) {
                code(n) => n + 1
            }
            let picked(@A: Type, use Keyed(A), a: A, b: A) -> Nat =>
                match Order/below(a, b) | true => Keyed/code(a) | false => Keyed/code(b) end;
            let entry() -> /std/Io({}) =>
                let n: Nat = List/length(Proc/args()!);
                print(Nat/to_str(picked(n, n + 1)));
            entry()
            "#,
            laws,
            slot,
            witnesses,
        )
    };
    let lawful = |sort: &str| {
        program(
            &fill!(
                r#"
                pub concept Lawful(A: Type, use Same(A)): pub ${sort} {
                    eq(a: A, b: A, h: Holds(Same/same(a, b))) -> Eq()(a, b)
                }
                pub concept LawfulOrder(A: Type, use Order(A)): pub ${sort} {
                    use Lawful(A),
                    tie(a: A, b: A, h: Holds(Order/below(a, b)), k: Holds(Order/below(b, a))) -> Holds(Same/same(a, b))
                }
                "#,
                sort,
            ),
            "use LawfulOrder(A),",
            r#"
            satisfy Lawful(Nat) {
                eq(a, b, h) => Eql/Lawful/eq(a, b, h)
            }
            satisfy LawfulOrder(Nat) {
                tie(a, b, h, k) => prove()
            }
            "#,
        )
    };
    let lawless = anf(&program("", "", "")).to_string();

    assert_eq!(run(&lawful("Prop")), b"1");
    assert_eq!(anf(&lawful("Prop")).to_string(), lawless);
    assert_ne!(anf(&lawful("Type")).to_string(), lawless);
}

// A concept is about the dictionary it takes, so it holds no other copy of it: a superclass its premise answers, itself or through a superclass of its own, would be the one its laws read, resolved to the table's whatever the type names. A concept that takes none holds a dictionary and its laws beside each other.
#[test]
fn a_concept_holds_no_superclass_its_premise_answers() {
    let program = |concept: &str| {
        fill!(
            r#"
            use /std/{Bool, print}
            use /std/Bool/{Holds}
            pub concept Same(A: Type): pub Type { same(A, A) -> Bool }
            pub concept Order(A: Type): pub Type { use Same(A), below(A, A) -> Bool }
            pub concept OrderLaws(A: Type, use Order(A)): pub Type { below(a: A) -> Holds(Order/below(a, a)) }
            ${concept}
            print("ok")
            "#,
            concept,
        )
    };

    let itself = error(&program(
        "pub concept Law(A: Type, use Same(A)): pub Type { use Same(A), refl(a: A) -> Holds(Same/same(a, a)) }",
    ));
    assert!(itself.contains("superclass already taken"), "got: {itself}");
    let through = error(&program(
        "pub concept Law(A: Type, use Order(A)): pub Type { use Same(A), refl(a: A) -> Holds(Same/same(a, a)) }",
    ));
    assert!(
        through.contains("superclass already taken"),
        "got: {through}"
    );
    assert!(through.contains("the premise `Order(A)`"), "got: {through}");

    let beside = program(
        "pub concept Law(A: Type): pub Type { use Order(A), use OrderLaws(A), refl(a: A) -> Holds(Order/below(a, a)) }",
    );
    assert_eq!(run(&beside), b"ok");
}

// A type asked whether a later premise would let it check is read as any type is, each occurrence of a name in it by itself: an equation of naturals beside one of integers, and a function over any sort at a value beside the same at a proof.
#[test]
fn a_type_asked_again_reads_each_occurrence_of_a_name_by_itself() {
    for held in [
        "Eq()(x, x), Eq()(x, x)",
        "Eq()(x, x), Eq()(i, i)",
        "same(x, x), same(x, x)",
        "same(x, x), same(p, p)",
    ] {
        let told = error(&fill!(
            r#"
            use /std/{Nat, Int, Bool, Eq, print}
            use /std/ops/{Eql}
            use /std/Bool/{Holds}
            let same(@A: Sort, _a: A, _b: A) -> Type => Nat;
            let f(
                @A: Type,
                a: A,
                b: A,
                x: Nat,
                i: Int,
                p: Holds(x == x),
                h: {${held}, Holds(a == b)},
                use Eql(A),
            ) -> Nat => 0;
            print("ok")
            "#,
            held
        ));
        assert!(
            told.contains("premise written after its use") && told.contains("the premise `Eql(A)`"),
            "{held}: {told}"
        );
    }
}

// The entries between a refused type and the premise it needs are checked to find that premise, and where one takes too long the refusal says that its report ran out, and names no premise.
#[test]
fn a_later_premise_that_was_not_reached_is_said_to_be_left_out() {
    let report = |rounds: &str| {
        let source = fill!(
            r#"
            use /std/{Nat, Eq, print}
            use /std/ops/{Eql}
            use /std/Bool/{Holds}
            let slow(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => slow(k) end;
            let Dear(n: Nat, _p: Eq()(slow(n), 0)) -> Type => Nat;
            let f(@A: Type, a: A, b: A, h: Holds(a == b), d: Dear(${rounds}, Eq/refl()), use Eql(A)) -> Nat => 0;
            print("ok")
            "#,
            rounds
        );
        typecheck_within(3_000_000, &source).expect_err("the type is refused")
    };
    let told = "premise written after its use";
    let ran_out = "this report ran out of its budget, and may leave something out";

    let reached = report("3");
    assert!(
        reached.contains(told) && !reached.contains(ran_out),
        "{reached}"
    );
    let unreached = report("100000000");
    assert!(
        unreached.contains("no witness")
            && unreached.contains(ran_out)
            && !unreached.contains(told)
            && !unreached.contains("budget spent"),
        "{unreached}"
    );
}

// A type asked whether a later premise would let it check resolves each witness where it stands: a comparison under a `use` member of its own says nothing of the same comparison beside it, whichever of the two is written first.
#[test]
fn a_type_asked_again_resolves_each_witness_in_the_scope_it_stands_in() {
    for held in [
        "(use Eql(Foo)) -> Holds(a == b), Holds(a == b)",
        "Holds(a == b), (use Eql(Foo)) -> Holds(a == b)",
    ] {
        let told = error(&fill!(
            r#"
            use /std/{Nat, print}
            use /std/ops/{Eql}
            use /std/Bool/{Holds}
            struct Foo: pub Type { it: Nat }
            let a: Foo = Foo { it = 1 };
            let b: Foo = Foo { it = 2 };
            let f(h: {${held}}, use Eql(Foo)) -> Nat => 0;
            print("ok")
            "#,
            held
        ));
        assert!(
            told.contains("premise written after its use")
                && told.contains("the premise `Eql(Foo)`"),
            "{held}: {told}"
        );
    }
}

// An entry reads what stands before it, so a type that needs a dictionary written after it is refused, and is told so where the later premise is the one it needs: a parameter's and a concept's field alike, and through the later premise's own superclass. Written in the other order each is accepted, and where no later premise answers, no witness is what it is told.
#[test]
fn a_type_that_needs_a_later_premise_is_told_where_it_stands() {
    let program = |declared: &str| {
        fill!(
            r#"
            use /std/{Bool, Nat, print}
            use /std/Bool/{Holds}
            pub concept Same(A: Type): pub Type { same(A, A) -> Bool }
            pub concept Order(A: Type): pub Type { use Same(A), below(A, A) -> Bool }
            pub concept Law(A: Type, use Same(A)): pub Type { refl(a: A) -> Holds(Same/same(a, a)) }
            ${declared}
            print("ok")
            "#,
            declared,
        )
    };

    for (declared, premise) in [
        (
            "let f(@A: Type, use Law(A), use Same(A), a: A) -> Bool => Same/same(a, a);",
            "Same(A)",
        ),
        (
            "let f(@A: Type, use Law(A), n: Nat, use Order(A), a: A) -> Bool => Same/same(a, a);",
            "Order(A)",
        ),
        (
            "pub concept Both(A: Type): pub Type { use Law(A), use Same(A) }",
            "Same(A)",
        ),
    ] {
        let told = error(&program(declared));
        assert!(
            told.contains("premise written after its use")
                && told.contains(&format!("the premise `{premise}`")),
            "got: {told}"
        );
    }

    for declared in [
        "let f(@A: Type, use Same(A), use Law(A), a: A) -> Bool => Same/same(a, a);",
        "pub concept Both(A: Type): pub Type { use Same(A), use Law(A) }",
    ] {
        assert_eq!(run(&program(declared)), b"ok");
    }

    let unanswered = error(&program(
        "let f(@A: Type, @B: Type, use Law(A), use Same(B), a: A) -> Nat => 0;",
    ));
    assert!(unanswered.contains("no witness"), "got: {unanswered}");
}
