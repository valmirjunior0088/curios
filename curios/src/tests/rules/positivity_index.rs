//! Where an occurrence stands in an index rather than a payload.
//!
//! An inductive is not uniform in its indices, so nothing composes through one and the walk leaves them opaque. What these pin is the boundary that leaves: which index positions still admit a recursive occurrence, and which are not reachable at all.

use {super::test_support::*, crate::test_support::*, curios_core::Polarity, curios_elab::Error};

// A family that recurses at an index computed from its own payload. Indices are walked opaquely — an inductive is not uniform in them — so what has to survive is the *payload* occurrence, not the index.
#[test]
fn an_indexed_family_recursing_at_a_computed_index_is_admitted() {
    let source = r#"
        use /std/{Nat}

        induct Run : (n : Nat) -> pub Type
        | stop() : (0)
        | more(@m : Nat, rest : Run(m)) : (m + 1)
        end

        def two : Run(2) = Run/more(Run/more(Run/stop()));

        match two
        | more(@_, _) => /std/print("indexed")
        end
        "#;
    assert_eq!(run(source), b"indexed");
}

// An inductive's *index binder types* describe the family's arity, not its carrier, so they contribute no polarity of their own — `Eq(@A : Type) : (x : A, y : A)` is `Strict` in `A` because `refl(@z : A)` has an `A` payload. Walking `x : A` on top of that costs the vector its precision and rejects this declaration, which is sound.
//
// Nothing is lost by skipping them: a declaration cannot reach itself there, by its own name or by a member of its group's (below). `induct Foo : (x : Foo) -> Type` does not elaborate, because `x : Foo` requires `Foo` to already be a type and it is a family until applied to the very index being declared.
#[test]
fn recursion_beside_a_propositional_equality_over_the_declaration_is_admitted() {
    let source = r#"
        use /std/{Eq}

        induct Wit : pub Type
        | base()
        | tied(a : Wit, b : Wit, p : Eq()(a, b))
        end

        match Wit/tied(Wit/base(), Wit/base(), Eq/refl())
        | base() => /std/print("no")
        | tied(_, _, _) => /std/print("equated")
        end
        "#;
    assert_eq!(run(source), b"equated");
}

// The skip above is a *reachability* claim, and this pins its first half. `Split::of` walks constructor payloads, the indices constructors target and struct fields, and no index binder type; if an index binder type could name the declaration being declared, a negative occurrence there would go unseen. It cannot, and the reason is not positivity: a declaration is in scope from its own signature on and never inside it, so the elaborator refuses the name before the positivity pass runs at all, and were it in scope kinding would refuse it, `x : Foo` needing `Foo` to be a type where `Foo` is a family until it is applied to the very index this declaration is introducing. That is what makes skipping the position safe rather than lucky. The control indexes `Foo` by `Nat`.
#[test]
fn a_self_reference_in_an_index_binder_type_does_not_elaborate() {
    control(
        r#"
        use /std/{Nat}

        induct Foo : (x : Nat) -> pub Type
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("(x : Nat)", "(x : Foo)")])
    .by_elaborator_in(
        "/Foo",
        |error| matches!(error, Error::UnboundVariable { term, .. } if pinned(term) == "/Foo"),
    );
}

// The reachability claim's second half, held by a rule rather than by kinding: a second declaration of the group is well-kinded in an index domain, `A` being a type already, so the position the walk skips could name the group, and a family's parameters and indices name nothing its group declares. `S`, indexed by `W` beside a `W` whose `wrap` holds an `S`, is refused, as is `Ty`, whose parameter is a `Ctx` beside a `Ctx` whose `ext` holds a `Ty`, and `B`, whose index domain `(A) -> False` carries a negative occurrence of `A` beside an `A` whose `mk` holds a `B`, the occurrence the payload walk sees only once `mk` stores its witness. A family indexed by a family that holds it is induction-induction, which no decision admits. `curios-cert`'s `recheck::positivity_tests` puts the certifier to the same rule under this name, with the pair declared apart too. Each control declares its pair apart, the holder holding nothing of the family, and the refusal is the holder taking the family into its group.
#[test]
fn a_family_is_indexed_by_nothing_that_holds_it() {
    for (source, edit, declaration, holder) in [
        (
            r#"
            induct W: pub Prop
            | base()
            | wrap(x: W)
            end

            induct S: (W) -> pub Prop
            | mk(v: W): (v)
            end

            /std/print("ok")
            "#,
            ("| wrap(x: W)", "| wrap(x: W, s: S(x))"),
            "/S",
            "/W",
        ),
        (
            r#"
            induct Ctx: pub Type
            | empty()
            | ext(g: Ctx)
            end

            induct Ty(g: Ctx): pub Type
            | unit()
            end

            /std/print("ok")
            "#,
            ("| ext(g: Ctx)", "| ext(g: Ctx, a: Ty(g))"),
            "/Ty",
            "/Ctx",
        ),
        (
            r#"
            use /std/Bool/{False}

            induct A: pub Type
            | mk()
            end

            induct B: (f: (A) -> False) -> pub Type
            | unit(@g: (A) -> False): (g)
            end

            /std/print("ok")
            "#,
            ("| mk()", "| mk(@f: (A) -> False, b: B(f))"),
            "/B",
            "/A",
        ),
    ] {
        control(source, b"ok").refused(&[edit]).by_elaborator_in(declaration, |error| {
            matches!(error, Error::IndexedByItsGroup { name, member } if *name == global(declaration) && *member == global(holder))
        });
    }
}

// The other index position: a constructor's index *targets*. A `Bad(t)` holds exactly where `t` is the target, so a target that names the family is an equation the family stands inside: admitted, `c`'s would make `Bad(True)` a proof that `True` is `(Bad(True)) -> False`, which refutes propositional extensionality. `Same` states that equation as a payload, refused already. In a group, a target names freely a member that holds nothing of the family, and is refused one that does.
#[test]
fn a_family_its_own_target_names_is_refused() {
    for (declared, name, edit) in [
        (
            "induct Bad: (t: Prop) -> pub Prop\n| c(): ((False) -> False)\nend",
            "/Bad",
            ("((False) -> False)", "((Bad(True)) -> False)"),
        ),
        (
            "induct Same(Q: Prop): (t: Prop) -> pub Prop\n| same(): (Q)\nend\n\ninduct Bad(t: Prop): pub Prop\n| c(e: Same((False) -> False)(t))\nend",
            "/Bad",
            ("Same((False) -> False)", "Same((Bad(True)) -> False)"),
        ),
        (
            "induct Bad: (t: Prop) -> pub Prop\n| c(): ((Held) -> False)\nend\n\ninduct Held: pub Prop\n| held()\nend",
            "/Bad",
            (
                "end\n\ninduct Held: pub Prop\n| held()",
                "end\n\ninduct Held: pub Prop\n| held(b: Bad(True))",
            ),
        ),
    ] {
        control(
            &format!(
                r#"
        use /std/Bool/{{True, False}}

        {declared}

        /std/print("ok")
        "#
            ),
            b"ok",
        )
        .refused(&[edit])
        .by_elaborator_in(name, |error| {
            matches!(
                error,
                Error::NotStrictlyPositive {
                    polarity: Polarity::Mixed,
                    ..
                }
            )
        });
    }
}

// An index is read one way whether a target states it or a proof beside it does. The count of its own children says nothing of what they are, so `Rose` stands at it stated either way, and any other number computed from them names `Rose` at an index and is refused: here the sum of the numbers they stand at. `curios-cert`'s `recheck::positivity_tests` puts the first declaration to the certifier under this name. Rename both or neither.
#[test]
fn a_family_is_indexed_by_how_many_children_it_has() {
    for case in [
        "node(kids: List({m: Nat, kid: Rose(m)})): (List/length(kids))",
        "node(@n: Nat, kids: List({m: Nat, kid: Rose(m)}), e: Eq()(n, List/length(kids))): (n)",
    ] {
        control(
            &format!(
                r#"
        use /std/{{Eq, List, Nat}}

        induct Rose: (n: Nat) -> pub Type
        | {case}
        end

        /std/print("rose")
        "#
            ),
            b"rose",
        )
        .refused(&[(
            "List/length(kids)",
            "List/fold(kids, 0, (k, sum) => k.m + sum)",
        )])
        .by_elaborator_in("/Rose", |error| {
            matches!(
                error,
                Error::NotStrictlyPositive {
                    polarity: Polarity::Mixed,
                    ..
                }
            )
        });
    }
}

// A parameter a case targets as an index is an index at every occurrence of the family: a match on a `Wit(D)(E)` holds `E` to be `D`. So `abs`, keeping a `Wit(Dom)(E)` beside a function from `E`, keeps a function from `Dom` under a name that is never `Dom` as written, and `odd` does the same of `Odd(T)` through its own parameter. Read as unused, the parameter left that to the universe check alone, which refuses the value because `Dom` stores `E`. What fills it is read as the index it is, at `Mixed`, as `Dom` standing at the index itself always was.
#[test]
fn what_fills_a_parameter_a_case_targets_is_read_as_an_index() {
    for (declared, name, edit) in [
        (
            "induct Dom : pub Type\n| abs(E : Type, e : Wit(Nat)(E), f : (E) -> Never)\nend",
            "/Dom",
            ("Wit(Nat)(E)", "Wit(Dom)(E)"),
        ),
        (
            "induct Dom : pub Type\n| abs(E : Type, e : Wit(Nat)(E), f : (E) -> Never)\nend",
            "/Dom",
            ("Wit(Nat)(E)", "Wit(E)(Dom)"),
        ),
        (
            "induct Odd(T : Type) : pub Type\n| odd(w : Wit(Nat)(T))\nend",
            "/Odd",
            ("Wit(Nat)(T)", "Wit((Odd(T)) -> Never)(T)"),
        ),
    ] {
        control(
            &format!(
                r#"
        use /std/{{Nat}}

        induct Never : pub Type
        end

        induct Wit(A : Type) : (B : Type) -> pub Prop
        | wit() : (A)
        end

        {declared}

        /std/print("ok")
        "#
            ),
            b"ok",
        )
        .refused(&[edit])
        .by_elaborator_in(name, |error| {
            matches!(
                error,
                Error::NotStrictlyPositive {
                    polarity: Polarity::Mixed,
                    ..
                }
            )
        });
    }
}
