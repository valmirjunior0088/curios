//! A recursion not shown to end answers a type that has a value: the certifier builds one and types it where it checks the group, and refuses the group, as the program's own fault, where it builds none.

use {
    super::test_support::*, crate::test_support::*, curios_analysis::Erased, curios_common::fill,
};

/// A program over `Never`, of which no value is built, whose `forged` would cast `5` to a `Str` by a proof the lemmas before it make of what `forged` is handed, written as `proof` over `parameters`.
fn forging(lemmas: &str, parameters: &str, proof: &str) -> String {
    fill!(
        r#"
use /std/{Nat, Eq, List, Str}
use /std/Bool/{False, True, Holds}

struct Never : Type { n : Nat, ok : Holds(n < 0) }

let cast(@A : Type, @B : Type, p : Eq()(A, B), x : A) -> B => match p | refl() => x end;

${lemmas}

pub let forged(${parameters}) -> Str => cast(match ${proof} end, 5);

/std/print("refuted")
"#,
        lemmas,
        parameters,
        proof
    )
}

/// The certifier alone refused the program, at the recursion `at` for building no value of what it answers: the elaborator, which asks no value of a recursion, refused nothing.
fn refused_for_no_value_alone(refusals: &Refusals, at: &str) {
    refusals
        .by_certifier_in(at, |error| {
            matches!(error, curios_cert::Error::NoValue { .. })
        })
        .not_by_elaborator(|_| true);
}

// Each lemma is true of every function that returns, and proves `False` of one at `Never` that does not: the lemma is accepted, as its control shows, and handing it `never`, a recursion that does not end at a type of which no value is built, is refused at `never`. The lemmas are a proof read out of what a function answers, out of data, out of a part of what a function answers, through an index and through a law: none moves the verdict, which is asked where `never` is declared.
#[test]
fn a_recursion_at_a_type_with_no_value_is_refused_whatever_proof_it_is_handed_to() {
    for (lemmas, parameters, proof, handed) in [
        (
            "let refute(f : (Nat) -> Never) -> False => f(1).ok;",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "let apply(@V : Type, v : V, h : (V) -> False) -> False => h(v);\n\nlet refute(f : (Nat) -> Never) -> False => apply(f(1), (n) => n.ok);",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "induct Some(B : Type) : Prop | intro(v : B) end\n\nlet out(@B : Type, a : B, b : B, p : Eq(@B)(a, b)) -> Some(B) => match p | refl(@z) => Some/intro(z) end;\n\nlet refute(f : (Nat) -> Never) -> False => match out(f(1), f(1), Eq/refl()) | intro(v) => v.ok end;",
            "g : (Nat) -> Never",
            "refute(g)",
            "never",
        ),
        (
            "let mine(xs : List(Nat), g : (Nat) -> Never) -> List(Never) =>\n    match xs | [] => [] | [h, ..t] => [g(h), ..mine(t, g)] end;\n\nlet refute(xs : List(Nat), g : (Nat) -> Never, at : Holds(0 < List/length(mine(xs, g)))) -> False =>\n    match mine(xs, g) | [] => at | [h, .._] => h.ok end;",
            "g : (Nat) -> Never",
            "refute([1], g, True/qed())",
            "never",
        ),
        (
            "let refute(f : (List(Never)) -> List(Never), at : Holds(0 < List/length(f([])))) -> False =>\n    match f([]) | [] => at | [h, .._] => h.ok end;",
            "f : (List(Never)) -> List(Never), at : Holds(0 < List/length(f([])))",
            "refute(f, at)",
            "(_) => [never(0)], True/qed()",
        ),
        (
            "let only_empty(l : List(Never)) -> Prop => match l | [] => True | [_, .._] => False end;\n\nlet use_law(@A : Type, Q : (A) -> Prop, a : A, law : (a : A) -> Q(a)) -> Q(a) => law(a);\n\nlet handed(@A : Type, Q : (A) -> Prop, f : (A) -> A, law : (a : A) -> Q(a), x : A) -> Q(f(x)) => use_law(Q, f(x), law);\n\nlet each(l : List(Never)) -> only_empty(l) => match l | [] => True/qed() | [h, .._] => match h.ok end end;",
            "f : (List(Never)) -> List(Never), bad : (only_empty(f([]))) -> False",
            "bad(handed(only_empty, f, each, []))",
            "(_) => [never(0)], (p) => p",
        ),
    ] {
        let program = control(&forging(lemmas, parameters, proof), b"refuted");
        let handing = fill!(
            "let never(k : Nat) -> Never => never(k);\n\n/std/print(forged(${handed}))",
            handed
        );
        refused_for_no_value_alone(
            &program.refused(&[("/std/print(\"refuted\")", handing.as_str())]),
            "/never",
        );
    }
}

// A recursion written in a term is asked the same, under the declaration that holds it: `spin` answers `Never` beside `x`, a value the scope gives it, and refused where the scope gives none.
#[test]
fn a_recursion_written_in_a_term_takes_a_value_from_the_scope_it_is_written_in() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct Never : Type { n : Nat, ok : Holds(n < 0) }

        pub let held(n : Nat, x : Never) -> Never =>
            let spin(k : Nat) -> Never => spin(k);
            spin(n);

        /std/print("held")
        "#,
        b"held",
    )
    .refused(&[("held(n : Nat, x : Never)", "held(n : Nat)")])
    .by_certifier_in("/held", |error| {
        matches!(error, curios_cert::Error::NoValue { member: None, .. })
    });
}

// A member of a group being checked gives no value to a recursion inside it: read as a call of `down`, the value `spin` would answer makes `down(0)` call `down(0)`, and `down`, shown to descend with `spin` folded, would prove `Never` by a recursion that does not end. The control hands `down` a value of its own, which the scope gives `spin`.
#[test]
fn a_recursion_takes_no_value_from_a_group_being_checked_around_it() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{Holds}

        struct Never : Type { n : Nat, ok : Holds(n < 0) }

        pub let down(n : Nat, x : Never) -> Never =>
            match n
            | 0 =>
                let spin(m : Nat) -> Never => spin(m);
                spin(0)
            | k + 1 => down(k, x)
            end;

        /std/print("down")
        "#,
        b"down",
    )
    .refused(&[
        ("down(n : Nat, x : Never)", "down(n : Nat)"),
        ("down(k, x)", "down(k)"),
    ])
    .by_certifier_in("/down", |error| {
        matches!(error, curios_cert::Error::NoValue { member: None, .. })
    });
}

// Nor does it through a type: `h` answers `Empty` of an `Ap(Tag(m, f(m)))`, whose one constructor holds a function and what it is applied to, so read off that type the value `spin` would answer is `h(ap(f, m))`, which calls `f(m + 1)` in `f(m + 1)`. The control hands `f` another function, and has its value by the same reading.
#[test]
fn a_recursion_takes_no_value_naming_a_group_being_checked_around_it() {
    control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        let E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Tag(x : Nat, v : E(x)) : Type | tag() end
        induct Ap : (Type) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (Tag(x, g(x))) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(Tag(x, v))) -> E(x + 1)) end

        let mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        pub let f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 =>
                match mk(m, u(m))
                | packed(_h) =>
                    let spin(k : Nat) -> E(m + 1) => spin(k);
                    spin(0)
                end
            end;

        /std/print("f")
        "#,
        b"f",
    )
    .refused(&[(", u : (n : Nat) -> E(n))", ")"), ("u(m)", "f(m)")])
    .by_certifier_in("/f", |error| {
        matches!(error, curios_cert::Error::NoValue { member: None, .. })
    });
}

// Nor where the call comes back through a declaration of its own, by the name it is written under or by the witness a goal resolves to: `f` and what it calls are one recursion, found, so what the value names is still being checked.
#[test]
fn a_recursion_takes_no_value_naming_a_recursion_found_around_it() {
    let control = control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        let E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Tag(x : Nat, v : E(x)) : Type | tag() end
        induct Ap : (Type) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (Tag(x, g(x))) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(Tag(x, v))) -> E(x + 1)) end

        let mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        struct Key : Type {}
        concept Gives(K : Type) : Type { give : (n : Nat) -> E(n) }

        pub let f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 =>
                match mk(m, u(m))
                | packed(_h) =>
                    let spin(k : Nat) -> E(m + 1) => spin(k);
                    spin(0)
                end
            end;

        /std/print("f")
        "#,
        b"f",
    );

    // A recursion goes by its first member in the order of names.
    for (call, beside, first) in [
        ("back(m)", "pub let back(n : Nat) -> E(n) => f(n);", "/back"),
        (
            "Gives/give(@Key, m)",
            "satisfy Gives(Key) { give = f }",
            "/f",
        ),
    ] {
        control
            .refused(&[
                (", u : (n : Nat) -> E(n))", ")"),
                ("u(m)", call),
                (
                    "/std/print(\"f\")",
                    &format!("{beside}\n\n        /std/print(\"f\")"),
                ),
            ])
            .by_certifier_in(first, |error| {
                matches!(error, curios_cert::Error::NoValue { member: None, .. })
            });
    }
}

// Nor is it let out by being a declaration of its own, handed what it read around it: `spin`'s type names `f`, which calls it, so the two are one recursion, which does not end, and `f` itself owes a value of `E(n)`, which has none at a successor.
#[test]
fn a_function_is_one_recursion_with_a_loop_whose_type_names_it() {
    control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        let E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Tag(x : Nat, v : E(x)) : Type | tag() end
        induct Ap : (Type) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (Tag(x, g(x))) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(Tag(x, v))) -> E(x + 1)) end

        let mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        pub let f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 => match mk(m, u(m)) | packed(h) => spin(m, u, h, 0) end
            end;

        let spin(m : Nat, u : (n : Nat) -> E(n), h : (Ap(Tag(m, u(m)))) -> E(m + 1), k : Nat) -> E(m + 1) =>
            spin(m, u, h, k);

        /std/print("f")
        "#,
        b"f",
    )
    .refused(&[
        (", u : (n : Nat) -> E(n)) -> E(n)", ") -> E(n)"),
        ("mk(m, u(m))", "mk(m, f(m))"),
        ("spin(m, u, h, 0)", "spin(m, h, 0)"),
        ("spin(m : Nat, u : (n : Nat) -> E(n), h : (Ap(Tag(m, u(m)))) ", "spin(m : Nat, h : (Ap(Tag(m, f(m)))) "),
        ("spin(m, u, h, k)", "spin(m, h, k)"),
    ])
    .by_elaborator_in("/f", |error| {
        matches!(error, curios_elab::Error::PartialInErasedPosition { .. })
    })
    .by_certifier_in("/f", |error| {
        matches!(error, curios_cert::Error::NoValue { member: Some(member), .. } if *member == global("/f"))
    });
}

// The same value read off a type whose index is the call itself, which the search forces to the group's own selection: a term that names no member, and whose typing judges the group again, where the recursion inside is refused as here.
#[test]
fn a_recursion_takes_no_value_spelling_the_group_being_checked_around_it() {
    control(
        r#"
        use /std/{Nat}

        induct Empty : Type end

        let E(n : Nat) -> Type => match n | 0 => Nat | _ + 1 => Empty end;

        induct Ap : (x : Nat, v : E(x)) -> Type | ap(g : (n : Nat) -> E(n), x : Nat) : (x, g(x)) end
        induct Packed(x : Nat, v : E(x)) : Type | packed(h : (Ap(x, v)) -> E(x + 1)) end

        let mk(x : Nat, v : E(x)) -> Packed(x, v) =>
            Packed/packed((a) => match a | ap(g, _) => g(x + 1) end);

        pub let f(n : Nat, u : (n : Nat) -> E(n)) -> E(n) =>
            match n
            | 0 => 0
            | m + 1 =>
                match mk(m, u(m))
                | packed(_h) =>
                    let spin(k : Nat) -> E(m + 1) => spin(k);
                    spin(0)
                end
            end;

        /std/print("f")
        "#,
        b"f",
    )
    .refused(&[(", u : (n : Nat) -> E(n))", ")"), ("u(m)", "f(m)")])
    .by_certifier_in("/f", |error| {
        matches!(error, curios_cert::Error::NoValue { member: None, .. })
    });
}

// Past its own check a group's member is a function like any other, so a recursion in the tail has the value the member answers: no `Big` is built of literals, `5 < 0` having no proof.
#[test]
fn a_recursion_takes_a_value_of_a_group_whose_check_has_ended() {
    assert_eq!(
        run(r#"
        use /std/{Nat}
        use /std/Bool/{Holds, True}

        struct Big : Type { n : Nat, ok : Holds(5 < n) }

        pub let of(k : Nat) -> Nat =>
            let go(n : Nat) -> Big =>
                match n | 0 => Big { n = 6, ok = True/qed() } | m + 1 => go(m) end;
            let spin(j : Nat) -> Big => match j | 0 => go(k) | i => spin(i) end;
            spin(0).n;

        /std/print(Nat/to_str(of(3)))
        "#),
        b"6"
    );
}

// What a recursion answers has a value where one is built of it: a literal of a carrier, a function over its parameters, a tuple or a record of values, a family's constructor whose payload is built, what the scope gives, applied where it is a function, and an effect's carrier, which is stated. Each is the answer of a recursion that does not end, accepted. A proof's own recursion is refused whatever it answers, for reaching itself.
#[test]
fn a_recursion_answering_a_type_of_which_a_value_is_built_is_accepted() {
    control(
        r#"
        use /std/{Nat, Str, Bool, List, Option, Io}

        struct Pair : Type { left : Nat, right : Str }

        induct Tagged : (n : Nat) -> Type
        | tag(@n : Nat) : (n)
        end

        pub let number(k : Nat) -> Nat => number(k);
        pub let text(k : Nat) -> Str => text(k);
        pub let truth(k : Nat) -> Bool => truth(k);
        pub let list(k : Nat) -> List(Nat) => list(k);
        pub let maybe(@A : Type, k : Nat) -> Option(A) => maybe(k);
        pub let function(k : Nat) -> (Nat, Str) -> Bool => function(k);
        pub let tuple(k : Nat) -> {Nat, Bool} => tuple(k);
        pub let record(k : Nat) -> Pair => record(k);
        pub let indexed(k : Nat) -> Tagged(k) => indexed(k);
        pub let given(@A : Type, a : A, k : Nat) -> A => given(a, k);
        pub let applied(@A : Type, make : (Nat) -> A, k : Nat) -> A => applied(make, k);
        pub let field(@A : Type, p : {A, Nat}, k : Nat) -> A => field(p, k);
        pub let effect(@A : Type, k : Nat) -> Io(A) => effect(k);

        /std/print("built")
        "#,
        b"built",
    );
}

// The search for a value types its candidates aside, and what it typed there is typed again where the recursion's body holds it. `held` answers a list whose element's type holds the proof `mk(spin(0))`, so the search types the empty list at it, and the body's own empty list is still asked of that proof, as it is where `held` answers a `Nat` and the search types no list. The refusal makes `spin` a recursion not shown to end.
#[test]
fn a_proof_in_a_term_the_search_for_a_value_typed_first_is_asked_to_terminate() {
    for answers in ["D(spin(0))", "Nat"] {
        control(
            &fill!(
                r#"
        use /std/{Nat, List}
        use /std/Bool/{True}

        pub let spin(n : Nat) -> Nat => n;
        pub let mk(_ : Nat) -> True => True/qed();
        pub let Q(_ : True) -> Type => Nat;
        pub let D(n : Nat) -> Type => List({a : Q(mk(n)), b : Nat});

        pub let held(k : Nat) -> ${answers} =>
            let _here : D(spin(0)) = [];
            held(k);

        /std/print("ok")
        "#,
                answers
            ),
            b"ok",
        )
        .refused(&[("Nat => n;", "Nat => spin(n);")])
        .by_certifier_in("/held", |error| {
            matches!(
                error,
                curios_cert::Error::NotTotal {
                    erased: Erased::Proof,
                    reached: Some(reached),
                } if *reached == global("/spin")
            )
        });
    }
}

// What a recursion is refused for: a type that names no value, a parameter type the scope gives none of, a fold over types that stands unreduced, and a family met again inside itself. Each control spells the same recursion at a type of which a value is built.
#[test]
fn a_recursion_answering_a_type_of_which_no_value_is_built_is_refused() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat}\ninduct Empty : Type end\npub let spin(k : Nat) -> Nat => spin(k);\n/std/print(\"spin\")\n",
            "spin",
            vec![("-> Nat => spin(k)", "-> Empty => spin(k)")],
            "/spin",
        ),
        (
            "use /std/{Nat}\npub let spin(@A : Type, a : A, k : Nat) -> A => spin(a, k);\n/std/print(\"spin\")\n",
            "spin",
            vec![(
                "a : A, k : Nat) -> A => spin(a, k)",
                "k : Nat) -> A => spin(k)",
            )],
            "/spin",
        ),
        (
            "use /std/{Nat, List}\ninduct Empty : Type end\npub let handed(xs : List(Nat)) -> List/fold([1], Nat, (_, t) => t) => handed(xs);\n/std/print(\"handed\")\n",
            "handed",
            vec![(
                "List/fold([1], Nat, (_, t) => t)",
                "List/fold(xs, Empty, (_, t) => t)",
            )],
            "/handed",
        ),
        (
            "use /std/{Nat}\ninduct Stream : Type | more(head : Nat, rest : () -> Stream) | stop() end\npub let from(n : Nat) -> Stream => Stream/more(n, () => from(n + 1));\n/std/print(\"from\")\n",
            "from",
            vec![(" | stop() end", " end")],
            "/from",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .by_certifier_in(at, |error| {
                matches!(error, curios_cert::Error::NoValue { .. })
            });
    }
}

// What the rule costs, each beside the spelling that is accepted: a loop generic in what it answers is written answering an `Option`, or handed a value of what it answers; a record whose only values zero does not reach is written answering an `Option` of it; a value a proof holds is handed as a value; data that never ends is not written, a constructor that ends giving it a value.
#[test]
fn what_the_rule_costs_is_written_another_way() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Option}\ninduct Step(S : Type, R : Type) : Type | again(s : S) | done(r : R) end\npub let iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> Option(R) =>\n    match step(s) | again(t) => iterate(step, t) | done(r) => Option/some(r) end;\n/std/print(\"iterate\")\n",
            "iterate",
            vec![
                ("s : S) -> Option(R) =>", "s : S) -> R =>"),
                ("done(r) => Option/some(r)", "done(r) => r"),
            ],
            "/iterate",
        ),
        (
            "use /std/{Nat, Option}\nuse /std/Bool/{True, Holds}\nstruct Positive : Type { n : Nat, ok : Holds(0 < n) }\npub let grow(p : Nat) -> Option(Positive) =>\n    match Nat/rem(p, 3) == 0 | true => Option/some(Positive { n = 1, ok = True/qed() }) | false => grow(p + 1) end;\n/std/print(\"grow\")\n",
            "grow",
            vec![
                ("-> Option(Positive) =>", "-> Positive =>"),
                (
                    "Option/some(Positive { n = 1, ok = True/qed() })",
                    "Positive { n = 1, ok = True/qed() }",
                ),
            ],
            "/grow",
        ),
        (
            "use /std/{Nat}\ninduct Has(A : Type) : Prop | has(a : A) end\npub let spin(@A : Type, @h : Has(A), a : A, n : Nat) -> A => spin(@A, @h, a, n);\n/std/print(\"spin\")\n",
            "spin",
            vec![(
                "a : A, n : Nat) -> A => spin(@A, @h, a, n)",
                "n : Nat) -> A => spin(@A, @h, n)",
            )],
            "/spin",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .by_certifier_in(at, |error| {
                matches!(error, curios_cert::Error::NoValue { .. })
            });
    }
}

// A given function and a constructor are applied at the arguments the type asked holds where what each answers names its parameters: a monad's `pure` at `A` and `a` for `M(A)`, and at `Nat` and `0` for `F(Nat)`, a function handed in at `k` for `List/Sized(Nat, k)`, and a constructor whose payload is its index at `k`. Without the dictionary nothing gives a value of the monad, and where what is answered names the parameter under an operation the asked type does not hold, nothing is read and the loop is refused.
#[test]
fn a_value_is_applied_at_the_arguments_the_type_asked_names() {
    for (source, prints, edits, at) in [
        (
            "use /std/{Nat}\nuse /std/ops/{Monad}\npub let again(@M : (Type) -> Type, use Monad(M), @A : Type, a : A, k : Nat) -> M(A) => again(a, k);\n/std/print(\"again\")\n",
            "again",
            vec![("use Monad(M), ", "")],
            "/again",
        ),
        (
            "use /std/{Nat}\nuse /std/ops/{Monad}\npub let count(@F : (Type) -> Type, use Monad(F), k : Nat) -> F(Nat) => count(k);\n/std/print(\"count\")\n",
            "count",
            vec![("use Monad(F), ", "")],
            "/count",
        ),
        (
            "use /std/{Nat, List}\npub let fill(mk : (n : Nat) -> List/Sized(Nat, n), k : Nat) -> List/Sized(Nat, k) => fill(mk, k);\n/std/print(\"fill\")\n",
            "fill",
            vec![("-> List/Sized(Nat, n), k", "-> List/Sized(Nat, n + 1), k")],
            "/fill",
        ),
        (
            "use /std/{Nat}\ninduct Sing : (n : Nat) -> Type | at(n : Nat) : (n) end\npub let spin(k : Nat) -> Sing(k) => spin(k);\n/std/print(\"spin\")\n",
            "spin",
            vec![("at(n : Nat) : (n)", "at(n : Nat) : (n + 1)")],
            "/spin",
        ),
    ] {
        control(source, prints.as_bytes())
            .refused(&edits)
            .by_certifier_in(at, |error| {
                matches!(error, curios_cert::Error::NoValue { .. })
            });
    }
}

// A family or a structure met inside itself at a proper part of its instance is built again, and a given's parts are read the same way: `Twice(Nat)` inside `Twice(Twice(Nat))`, and `t.one.one` for an `A` out of `t : Twice(Twice(A))`. Met again at an instance that is no part of the last, `Nest(List(A))` inside `Nest(A)`, it is not built there, so the search ends and the group is refused for no value at once; its control has a constructor that ends.
#[test]
fn a_family_met_inside_itself_at_a_part_of_its_instance_is_built_again() {
    control(
        r#"
        use /std/{Nat}

        struct Twice(A : Type) : Type { one : A, two : A }

        pub let nested(k : Nat) -> Twice(Twice(Nat)) => nested(k);
        pub let read(@A : Type, t : Twice(Twice(A)), k : Nat) -> A => read(t, k);

        /std/print("built")
        "#,
        b"built",
    );
    control(
        "use /std/{Nat, List}\ninduct Nest(A : Type) : Type | leaf(x : A) | mk(x : A, rest : Nest(List(A))) end\npub let spin(k : Nat) -> Nest(Nat) => spin(k);\n/std/print(\"spin\")\n",
        b"spin",
    )
    .refused(&[("| leaf(x : A) ", "")])
    .by_certifier_in("/spin", |error| {
        matches!(error, curios_cert::Error::NoValue { .. })
    });
}

// The refusal is the program's own, told in words of its own at the declaration it is about: the recursion, what it answers past its parameters as its reader writes it, the rule, and, where what it answers names a local, a parameter of its own or one of the function it is written in, that a parameter at it would give it one. A recursion written in a term is told as one in the declaration that holds it, and one at a type that names no local is told of no parameter, since no caller chooses that type. The type is quoted as it was written, an operator in it the operator.
#[test]
fn a_recursion_with_no_value_is_told_where_it_is_declared() {
    for (source, words) in [
        (
            "use /std/{print}\ninduct Step(S : Type, R : Type) : Type | again(s : S) | done(r : R) end\npub let iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> R =>\n    match step(s) | again(t) => iterate(step, t) | done(r) => r end;\nprint(\"iterate\")\n",
            "no value\n│  `iterate` is not shown to end, and no value of what it answers, `R`, was found\n│  a recursion not shown to end answers a type that has a value, so what a proof concludes of it holds of a function that returns\n│  a parameter at `R` would give it one\n│\n│  3 │ pub let iterate(@S : Type, @R : Type, step : (S) -> Step(S, R), s : S) -> R =>\n│    │         ^^^^^^^\n│\n└─ [error] 3:9",
        ),
        (
            "use /std/{Nat, print}\npub let f(@A : Type, n : Nat) -> Nat =>\n    let spin(k : Nat) -> A => spin(k);\n    n;\nprint(\"f\")\n",
            "no value\n│  a recursion in `f` is not shown to end, and no value of what it answers, `A`, was found\n│  a recursion not shown to end answers a type that has a value, so what a proof concludes of it holds of a function that returns\n│  a parameter at `A` would give it one\n│\n│  2 │ pub let f(@A : Type, n : Nat) -> Nat =>\n│    │         ^\n│\n└─ [error] 2:9",
        ),
        (
            "use /std/{Nat, print}\ninduct Empty : Type end\npub let f(n : Nat) -> Nat =>\n    let spin(k : Nat) -> Empty => spin(k);\n    n;\nprint(\"f\")\n",
            "no value\n│  a recursion in `f` is not shown to end, and no value of what it answers, `Empty`, was found\n│  a recursion not shown to end answers a type that has a value, so what a proof concludes of it holds of a function that returns\n│\n│  3 │ pub let f(n : Nat) -> Nat =>\n│    │         ^\n│\n└─ [error] 3:9",
        ),
        (
            "use /std/{Nat, print}\nuse /std/Bool/{Holds}\nstruct Never(n : Nat) : Type { ok : Holds(n < 0) }\npub let f(n : Nat) -> Nat =>\n    match n | 0 => 0 | m + 1 => let spin(k : Nat) -> Never(m + 1) => spin(k); m end;\nprint(\"f\")\n",
            "no value\n│  a recursion in `f` is not shown to end, and no value of what it answers, `Never(m + 1)`, was found\n│  a recursion not shown to end answers a type that has a value, so what a proof concludes of it holds of a function that returns\n│  a parameter at `Never(m + 1)` would give it one\n│\n│  4 │ pub let f(n : Nat) -> Nat =>\n│    │         ^\n│\n└─ [error] 4:9",
        ),
    ] {
        assert_eq!(error(source), words);
    }
}
