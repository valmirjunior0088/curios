//! A type a goal reports reads back where the goal stood: a signature, a function, a tuple, a family and its applications, a proposition, a lambda, an alias and a built-in operation.

use {super::test_support::*, curios_common::fill};

#[test]
fn a_polymorphic_signature_over_imported_names_reads_back() {
    let source = r#"
        use /std/{List}
        pub def t: ? = List/map;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_local_function_type_reads_back() {
    let source = r#"
        use /std/{Nat}
        def double(n: Nat) -> Nat => n + n;
        pub def t: ? = double;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_tuple_type_reads_back() {
    let source = r#"
        use /std/{Nat, Bool}
        pub def t: ? = (1, true);
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn an_applied_family_reads_back() {
    let source = r#"
        use /std/{Nat, Option}
        pub def t: ? = Option/some(1);
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_proposition_over_an_implicit_parameter_reads_back() {
    let source = r#"
        use /std/{Nat, Eq}
        pub def t: ? = Eq/refl(@Nat, @3);
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_type_holding_a_lambda_reads_back() {
    let source = r#"
        use /std/{Nat, Eq}
        pub def t: ? = Eq/refl(@(Nat) -> Nat, @(n: Nat) => n);
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn an_indexed_family_and_its_applications_read_back() {
    let source = r#"
        use /std/{Nat}
        induct Vec(T: Type): (n: Nat) -> Type
        | nil(): (0)
        | cons(@m: Nat, x: T, xs: Vec(T)(m)): (m + 1)
        end
        pub def family: ? = Vec;
        pub def at_nat: ? = Vec(Nat);
        pub def value: ? = Vec/cons(7, Vec/nil());
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn an_operator_under_an_abstract_witness_reads_back() {
    // `a + a` elaborates to a projection off the `use Add(A)` binder, which prints as the operator.
    let source = r#"
        use /std/{Eq}
        use /std/ops/{Add}
        pub def f(@A: Type, use Add(A), a: A) -> Eq()(a + a, a + a) => Eq/refl();
        pub def t: ? = f;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_call_with_a_witness_between_two_implicits_reads_back() {
    // `pick(@K, use _, @V, key, value)`: resolution would restore the witness, so it is not spelled, but an `@` written past a slot left out would be read at that slot, so the slot holds its place.
    let source = r#"
        use /std/{Nat, Bool, Show}
        use /std/Bool/{Holds}
        pub def pick(@K: Type, use Show(K), @V: Type, key: K, value: V) -> Bool => true;
        pub def held(@K: Type, use Show(K), @V: Type, key: K, value: V) -> Holds(pick(key, value)) =>
            /std/Bool/True/qed();
        pub def t: ? = held;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_standard_alias_taking_a_witness_reads_back() {
    // `/std/Parse`'s `Parse(I, use Input(I), A)`: the `use` argument is the function type's own binder.
    let source = r#"
        use /std/{Parse}
        pub def t: ? = Parse/pure;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_type_over_names_nothing_imported_reads_back() {
    // Nothing is imported, so `List` resolves nowhere, however unambiguous a suffix it is: every name is written by a path that reaches it.
    let source = r#"
        pub def t: ? = /std/List/map;
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

#[test]
fn a_built_in_operation_reads_back() {
    // A built-in operation is spelled as the `/std` declaration that re-exports it resolves from the reader, like any other name.
    let source = r#"
        use /std/{Nat, Eq}
        pub def t: ? = (a: Nat, b: Nat) => Eq/refl(@Nat, @Nat/shl(a, b));
        /std/print("")
    "#;

    reads_back(source).unwrap();
}

/// What elaboration fills is left out of a constructor's call in a report whatever the family takes: a hidden proof is no more written for a family with parameters than for one with none.
#[test]
fn a_constructors_hidden_proof_is_left_out_whatever_its_family_takes() {
    let report = |family: &str, call: &str| {
        compile(&fill!(
            r#"
            use /std/{Nat, Eq}
            use /std/Bool/{Holds}
            ${family}
            def x: Eq()(${call}3), ${call}4)) = Eq/refl();
            /std/Io/pure(())
            "#,
            family,
            call
        ))
        .unwrap_err()
    };
    let plain = report(
        "induct Plain: Type | mk(n: Nat, @ok: Holds(n < 10)) end",
        "Plain/mk(",
    );
    assert!(plain.contains("Plain/mk(3)"), "unexpected report: {plain}");

    let boxed = report(
        "induct Box(A: Type): Type | mk(a: A, n: Nat, @ok: Holds(n < 10)) end",
        "Box/mk(1, ",
    );
    assert!(boxed.contains("Box/mk(1, 3)"), "unexpected report: {boxed}");
}

#[test]
fn a_type_that_matches_on_what_an_arm_around_it_took_is_declined() {
    // Read back, the inner match is the arm the outer one took, which is another type. Through a function of its own each match stands alone, so that one is written.
    let program = |stated: &str, value: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            pub def T(x: Nat, A: Type) -> Type => match x | 0 => (A) -> Nat | _ + 1 => List(A) end;
            pub def grow(x: Nat, @A: Type, a: A) -> ${stated} => match x | 0 => (_) => 0 | _ + 1 => [a] end;
            pub def f(x: Nat, n: Nat) -> Nat => let t: ? = ${value}; 0;
            /std/print("")
            "#,
            stated,
            value
        )
    };
    let bare = "match x | 0 => (A) -> Nat | _ + 1 => List(A) end";

    assert!(declined(&program(bare, "grow(x, grow(x, n))")));
    reads_back(&program("T(x, A)", "grow(x, grow(x, n))")).unwrap();
}

/// The right side of an operator is read as an arm of its left, so a match there on the value to the left is the arm that value takes, and the type is not written so.
#[test]
fn a_type_that_matches_again_on_the_left_of_an_operator_is_declined() {
    let program = |op: &str, value: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, Eq}
            pub def same(x: Bool, y: Bool) -> Eq()(x ${op} y, x ${op} y) => Eq/refl();
            pub def f(x: Bool, y: Bool) -> Nat => let t: ? = same(x, ${value}); 0;
            /std/print("")
            "#,
            op,
            value
        )
    };

    for op in ["&&", "||"] {
        let again = "match x | true => y | false => Bool/not(y) end";
        assert!(declined(&program(op, again)), "{op}");
        reads_back(&program(
            op,
            "match y | true => x | false => Bool/not(x) end",
        ))
        .unwrap();
    }
}
