//! What a holder's summary states of the parts a field makes by storing a member: each attack hands a callback to a holder, or has the group hand an argument to the member it stores, so that a summary or a call left out would hide a recursion through it.
//!
//! The rule is the totality decision's, *A call is read off a path* and *A call in a callback is graded where its callee applies it* (`documentation/design/soundness/totality-of-the-erased-program.md`). Each is put at `True`, whose proofs erasure deletes as it deletes `False`'s, so what both checkers refuse is a recursion a proof would run.

use {super::test_support::*, curios_common::fill};

/// The declarations the attacks are written over, and `declared`, whose last is the attack's `spin`.
fn attack(declared: &str) -> String {
    fill!(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        struct Less: Type { lt: (Nat) -> True }

        struct Order: Type { less: Less, ord: (Nat) -> Nat }

        struct Deep: Type { order: Order, size: Nat }

        struct Takes: Type { lt: ((Nat) -> True, Nat) -> True }

        struct Taken: Type { takes: Takes, ord: (Nat) -> Nat }

        struct Last: Type { lt: (Nat, (Nat) -> True) -> True }

        struct Lasts: Type { last: Last, ord: (Nat) -> Nat }

        struct Gives: Type { go: ((Nat) -> True, Nat) -> True, size: Nat }

        struct Late: Type { go: (Nat, (Nat) -> True) -> True, size: Nat }

        let plain: Order = Order { less = Less { lt = (_) => True/qed() }, ord = (n) => n };

        let drive(o: Order, n: Nat) -> True => o.less.lt(n);

        let keep(o: Order) -> {Order, Nat} => (o, 0);

        ${declared}

        let _ = spin(1);
        /std/print("ok")
        "#,
        declared,
    )
}

/// `declared` is accepted by both checkers, and with `edit` both refuse it at `at`.
fn refuses(declared: &str, at: &str, edit: (&str, &str)) {
    control(&attack(declared), b"ok")
        .refused(&[edit])
        .by_elaborator_in(at, |error| {
            matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
        })
        .by_certifier_in(at, |error| {
            matches!(error, curios_cert::Error::NotTotal { .. })
        });
}

/// `spin`, handing the holder a callback that descends, which [`LOOPS`] has call `spin` at what it is handed.
fn spin(reached: &str) -> String {
    fill!(
        "let spin(n: Nat) -> True => match n | 0 => True/qed() | k + 1 => ${reached} end;",
        reached,
    )
}

/// The callback a control's `spin` hands a holder, and what calls `spin` again at what it is handed.
const LOOPS: (&str, &str) = ("(_) => spin(k)", "(x) => spin(x)");

// A callback the holder hands the member it stores at its own place is applied where the member's field lambda runs, so the holder's summary states it there: by the path through the slot, through a definition that applies the slot, and where the record escapes. A record that stores the holder states it in turn.
//
// Mutation-checked: with a part a field makes handing nothing on, each refusal of the first holder is admitted.
#[test]
fn a_callback_handed_to_a_stored_member_is_applied_where_its_field_runs() {
    let holder = "let less(e: (Nat) -> True) -> Less =>\n            Less { lt(n) => let _ = order(e).ord(n); e(n) }\n        and order(e: (Nat) -> True) -> Order => Order { less = less(e), ord = (n) => n };";
    for reached in [
        "order((_) => spin(k)).less.lt(n)",
        "drive(order((_) => spin(k)), n)",
        "keep(order((_) => spin(k))).0.less.lt(n)",
    ] {
        let declared = fill!("${holder}\n\n        ${spin}", holder, spin = spin(reached));
        refuses(&declared, "/spin", LOOPS);
    }

    let deep = "let less(e: (Nat) -> True) -> Less =>\n            Less { lt(n) => let _ = deep(e).size; e(n) }\n        and order(e: (Nat) -> True) -> Order => Order { less = less(e), ord = (n) => n }\n        and deep(e: (Nat) -> True) -> Deep => Deep { order = order(e), size = 0 };";
    let declared = fill!(
        "${deep}\n\n        ${spin}",
        deep,
        spin = spin("deep((_) => spin(k)).order.less.lt(n)"),
    );
    refuses(&declared, "/spin", LOOPS);
}

// A callback the holder hands the member it stores any other way, at another place or wrapped in a lambda, is used otherwise wherever the record is answered, since no summary looks for it where the member's field lambda applies it.
//
// Mutation-checked: with a stored member's arguments read nowhere, each refusal is admitted.
#[test]
fn a_callback_handed_to_a_stored_member_any_other_way_is_used_otherwise() {
    for (less, given) in [
        ("less(_: Nat, e: (Nat) -> True)", "less(0, e)"),
        ("less(e: (Nat) -> True)", "less((x) => e(x))"),
    ] {
        let declared = fill!(
            "let ${less} -> Less =>\n            Less { lt(n) => let _ = order(e).ord(n); e(n) }\n        and order(e: (Nat) -> True) -> Order => Order { less = ${given}, ord = (n) => n };\n\n        ${spin}",
            less,
            given,
            spin = spin("order((_) => spin(k)).less.lt(n)"),
        );
        refuses(&declared, "/spin", LOOPS);
    }
}

// A callback a stored member's field lambda takes of its own is handed on where it stands at one place in the holder's part and in the member's, as it does where the two take as many parameters, and is used otherwise where it stands at another: past the holder's own parameter, past the member's, and last, where no other parameter of the group stands at its place.
//
// Mutation-checked: with a parameter standing at another place read as no use, the last refusal is admitted.
#[test]
fn a_callback_a_stored_field_lambda_takes_is_applied_at_its_place() {
    for (declared, reached) in [
        (
            "let takes: Takes = Takes { lt(f, n) => let _ = taken.ord(n); f(n) }\n        and taken: Taken = Taken { takes = takes, ord = (n) => n };",
            "taken.takes.lt((_) => spin(k), n)",
        ),
        (
            "let takes: Takes = Takes { lt(f, n) => let _ = taken(0).ord(n); f(n) }\n        and taken(k: Nat) -> Taken => Taken { takes = takes, ord = (n) => n + k };",
            "taken(0).takes.lt((_) => spin(k), n)",
        ),
        (
            "let takes(k: Nat) -> Takes => Takes { lt(f, n) => let _ = taken.ord(n + k); f(n) }\n        and taken: Taken = Taken { takes = takes(0), ord = (n) => n };",
            "taken.takes.lt((_) => spin(k), n)",
        ),
        (
            "let last: Last = Last { lt(n, f) => let _ = lasts(0).ord(n); f(n) }\n        and lasts(k: Nat) -> Lasts => Lasts { last = last, ord = (n) => n + k };",
            "lasts(0).last.lt(n, (_) => spin(k))",
        ),
    ] {
        let declared = fill!(
            "${declared}\n\n        ${spin}",
            declared,
            spin = spin(reached)
        );
        refuses(&declared, "/spin", LOOPS);
    }
}

// An argument a field hands the member it stores is read where the record is answered, which every call of a part the field makes reaches too: a lambda that calls the part, and the holder handed to the member, which the member applies, handing what it answers to `kept`, which obtains nothing from it, since a proof projecting out of it would obtain from what a function it was handed answers. Each control hands a lambda that calls nothing of the group.
#[test]
fn an_argument_of_a_stored_member_is_read_where_its_record_is_answered() {
    let by_path = "let spin(n: Nat) -> True => order.less.lt(n);";
    let applied = "let spin(n: Nat) -> True => order(0).less.lt(n);";
    for (declared, edit) in [
        (
            fill!(
                "let less(e: (Nat) -> True) -> Less => Less { lt(n) => let _ = order.ord(n); e(n) }\n        and order: Order = Order { less = less((_) => True/qed()), ord = (n) => n };\n\n        ${by_path}",
                by_path
            ),
            ("(_) => True/qed()), ord", "(x) => order.less.lt(x)), ord"),
        ),
        (
            fill!(
                "let less(e: (Nat) -> True) -> Less => Less { lt(n) => let _ = order(n).ord(n); e(n) }\n        and order(k: Nat) -> Order => Order { less = less((_) => True/qed()), ord = (n) => n + k };\n\n        ${applied}",
                applied
            ),
            (
                "(_) => True/qed()), ord",
                "(x) => order(k).less.lt(x)), ord",
            ),
        ),
        (
            fill!(
                "let kept(_: Order) -> True => True/qed();\n\n        let less(o: (Nat) -> Order) -> Less =>\n            Less { lt(n) => let _ = order(n).ord(n); kept(o(n)) }\n        and order(k: Nat) -> Order => Order { less = less((_) => plain), ord = (n) => n + k };\n\n        ${applied}",
                applied
            ),
            ("less((_) => plain)", "less(order)"),
        ),
    ] {
        refuses(&declared, "/spin", edit);
    }
}

// A holder that takes no parameter and hands itself to the member it stores evaluates itself as it is answered, which the elaborator refuses before its recursion is asked after; the certifier, which evaluates nothing, refuses the recursion, read where the record is answered as any other argument's is. The control hands a record that names nothing of the group.
#[test]
fn a_holder_handed_to_the_member_it_stores_is_refused_by_both() {
    let declared = "let less(o: Order) -> Less => Less { lt(n) => let _ = order.ord(n); o.less.lt(n) }\n        and order: Order = Order { less = less(plain), ord = (n) => n };\n\n        let spin(n: Nat) -> True => order.less.lt(n);";
    control(&attack(declared), b"ok")
        .refused(&[("less(plain)", "less(order)")])
        .by_elaborator_in("/spin", |error| {
            matches!(error, curios_elab::Error::EvaluatesItself { .. })
        })
        .by_certifier_in("/spin", |error| {
            matches!(error, curios_cert::Error::NotTotal { .. })
        });
}

// A field of a member is stored as the parts under it, so a recursion through one is a recursion through the field that names it: `order` stores what `deep` holds two records down, and `less` a field lambda of `order`. Each refusal has the part reach itself back.
#[test]
fn a_recursion_through_a_stored_field_of_a_member_is_refused() {
    for (declared, edit) in [
        (
            "let less: Less = Less { lt(n) => let _ = order.ord(n); True/qed() }\n        and order: Order = Order { less = deep.order.less, ord = (n) => n }\n        and deep: Deep = Deep { order = Order { less = less, ord = (n) => n }, size = 0 };\n\n        let spin(n: Nat) -> True => order.less.lt(n);",
            ("let _ = order.ord(n); True/qed() }", "order.less.lt(n) }"),
        ),
        (
            "struct Based: Type { less: Less, base: (Nat) -> True }\n\n        let less: Less = Less { lt = based.base }\n        and based: Based = Based { less = Less { lt(n) => less.lt(n) }, base = (_) => True/qed() };\n\n        let spin(n: Nat) -> True => less.lt(n);",
            ("lt = based.base }", "lt = based.less.lt }"),
        ),
    ] {
        refuses(declared, "/spin", edit);
    }
}

// A callback a stored function takes of its own is handed on or used otherwise by its place as a stored field lambda's is, the function named whole, or applied to what its holder hands it or to a constant: where the field hands it as many arguments as its holder takes, the callback stands at one place in both, and where it does not, the last at a place no other parameter of the group stands at.
//
// Mutation-checked: with a parameter standing at another place read as no use, the last refusal is admitted; with a part a field makes handing nothing on, the third is.
#[test]
fn a_callback_a_stored_function_takes_is_applied_at_its_place() {
    for (declared, reached) in [
        (
            "let gives: Gives = Gives { go = go, size = 0 }\n        and go(f: (Nat) -> True, n: Nat) -> True => let _ = gives.size; f(n);",
            "gives.go((_) => spin(k), n)",
        ),
        (
            "let gives: Gives = Gives { go = go(0), size = 0 }\n        and go(k: Nat) -> ((Nat) -> True, Nat) -> True => (f, n) => let _ = gives.size + k; f(n);",
            "gives.go((_) => spin(k), n)",
        ),
        (
            "let gives(k: Nat) -> Gives => Gives { go = go(k), size = k }\n        and go(k: Nat) -> ((Nat) -> True, Nat) -> True => (f, n) => let _ = gives(k).size; f(n);",
            "gives(0).go((_) => spin(k), n)",
        ),
        (
            "let late(j: Nat, k: Nat) -> Late => Late { go = go(k), size = j }\n        and go(k: Nat) -> (Nat, (Nat) -> True) -> True => (n, f) => let _ = late(k, k).size; f(n);",
            "late(0, 0).go(n, (_) => spin(k))",
        ),
    ] {
        let declared = fill!(
            "${declared}\n\n        ${spin}",
            declared,
            spin = spin(reached)
        );
        refuses(&declared, "/spin", LOOPS);
    }
}
