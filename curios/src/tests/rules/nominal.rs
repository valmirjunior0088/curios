//! A nominal declaration's item as its entries make it: one cycle of what its members' entries reach, which elaboration finds, as a recursion of definitions is.
//!
//! The rule is `documentation/language.md`'s *Recursive groups*: every member is declared before anything of the group is checked, so inside the item a member is the item's binder at its signature and nothing there reads its cases or its fields.

use {super::test_support::*, curios_elab::Error};

// `A` and `B` hold each other through their payloads, so they are one item, found where neither is joined to the other; where a definition stands on the way back, there is no item to hold the two.
#[test]
fn types_that_reach_one_another_are_one_item_and_a_type_and_a_definition_are_none() {
    control(
        r#"
        induct A: pub Type
        | a(b: B)
        | none()
        end

        induct B: pub Type
        | b(a: A)
        | nothing()
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("| b(a: A)\n", "| b(a: Alias)\n"),
        ("induct B:", "def Alias: Type = A;\n\n        induct B:"),
    ])
    .by_elaborator_in("/A", |error| {
        matches!(error, Error::DeclarationCycle { .. })
    });
}

// A former's name is typed as its entry spells it: `Box`, a record of one parameter, is a function from a type to a type, which `boxing` is declared at; the refusal claims it is a type.
#[test]
fn a_former_is_typed_as_its_entry_spells_it() {
    control(
        r#"
        struct Box(A: Type): Type {
            held: A,
        }

        def boxing: (A: Type) -> Type = Box;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("def boxing: (A: Type) -> Type", "def boxing: Type")])
    .by_elaborator_in("/boxing", |error| {
        matches!(error, Error::TypeMismatch { .. })
    });
}

// `T`'s second case holds a `T` and a `Nat`; the refusal states the second field's type by a match on the first, which reads `T`'s cases inside the item that declares it.
#[test]
fn a_members_cases_are_read_by_no_payload_of_its_own_item() {
    control(
        r#"
        use /std/{Nat, Bool, print}

        pub induct T: pub Type
        | a()
        | b(x: T, y: Nat)
        end

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[("y: Nat", "y: match x | a() => Nat | b(_, _) => Bool end")])
    .by_elaborator_in("/T", |error| matches!(error, Error::NotAInductType { .. }))
    .of_a_member_being_declared();
}

// `U` is a universe of codes whose `pi` holds a family over `Nat`; the refusal indexes the family by what the code `a` decodes to, a decoding written by a match on `a` where `U` is still being declared: induction-recursion, which the item's binder has no cases to give.
#[test]
fn a_code_is_decoded_by_no_payload_of_the_universe_that_declares_it() {
    control(
        r#"
        use /std/{Nat, Bool, print}

        pub induct U: pub Type
        | nat()
        | pi(a: U, b: (Nat) -> U)
        end

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "b: (Nat) -> U",
        "b: (match a | nat() => Nat | pi(_, _) => Bool end) -> U",
    )])
    .by_elaborator_in("/U", |error| matches!(error, Error::NotAInductType { .. }))
    .of_a_member_being_declared();
}

// `A` holds a `B` and `B` an `A`, one group; the refusal states a field of `A`'s by a match on the `B` beside it, and `B` is the item's binder as `A` is, whichever of the two is written first.
#[test]
fn a_members_cases_are_read_by_no_sibling_wherever_each_is_written() {
    let read_ahead = control(
        r#"
        use /std/{Nat, Bool, print}

        pub induct A: pub Type
        | a0()
        | a1(b: B, y: Nat)
        end
        pub induct B: pub Type
        | b0()
        | b1(a: A)
        end

        print("ok")
        "#,
        b"ok",
    );
    let read_behind = control(
        r#"
        use /std/{Nat, Bool, print}

        pub induct B: pub Type
        | b0()
        | b1(a: A)
        end
        pub induct A: pub Type
        | a0()
        | a1(b: B, y: Nat)
        end

        print("ok")
        "#,
        b"ok",
    );

    // The two are one recursion, which goes by its first in the order of names.
    for written in [read_ahead, read_behind] {
        written
            .refused(&[("y: Nat", "y: match b | b0() => Nat | b1(_) => Bool end")])
            .by_elaborator_in("/A", |error| matches!(error, Error::NotAInductType { .. }))
            .of_a_member_being_declared();
    }
}

// `S` holds another `S` or none, and a proof stated by a match on which; the refusal reads a field off the `S` it holds, and `S` is the item's binder there, a record with no fields yet.
#[test]
fn a_records_fields_are_read_by_no_field_of_its_own_item() {
    control(
        r#"
        use /std/{Nat, Eq, Option, print}

        pub struct S: pub Type {
            x: Nat,
            rest: Option(S),
            p: match rest | some(_) => Eq()(x, 0) | none() => Eq()(x, x) end,
        }

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[("some(_) => Eq()(x, 0)", "some(s) => Eq()(s.x, 0)")])
    .by_elaborator_in("/S", |error| matches!(error, Error::NotATuple { .. }))
    .of_a_member_being_declared();
}

// `T`'s second case holds a `T` and a proof about it; the refusal states the proof against `T/a()`, a case of the member being declared, which is no name until the item is whole.
#[test]
fn a_members_case_is_named_by_no_payload_of_its_own_item() {
    control(
        r#"
        use /std/{Eq, print}

        pub induct T: pub Type
        | a()
        | b(x: T, p: Eq()(x, x))
        end

        print("ok")
        "#,
        b"ok",
    )
    .refused(&[("p: Eq()(x, x)", "p: Eq()(x, T/a())")])
    .by_elaborator_in("/T", |error| matches!(error, Error::UnboundVariable { .. }))
    .of_a_member_being_declared();
}
