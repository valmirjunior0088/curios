//! The erasure obligation: a partial value may not reach a proof, at any head a program can spell.

use {
    super::test_support::*, crate::test_support::*, curios_analysis::Erased, curios_common::fill,
    curios_core::DEFAULT_BUDGET, curios_module::RootSource, curios_pipeline::Judging,
    curios_pipeline::test_support::*, curios_surface::Entrypoint,
};

// A route type totality cannot see. `forge` is an ordinary partial *value* at a `Type`-sorted carrier — nothing about `Box` or its type mentions a partial definition — and the certificate escapes through an arm binder, so `boom`'s body reaches `forge` without naming a partial type anywhere. The control's `Box` carries `True` and `forge` builds one at once.
#[test]
fn a_proof_obtained_from_a_partial_carrier_is_rejected() {
    control(
        r#"
        induct Box : pub Type
        | box(p : /std/Bool/True)
        end

        let forge(n : /std/Nat) -> Box => Box/box(/std/Bool/True/qed());

        let boom : /std/Bool/True =
            match forge(0)
            | box(p) => p
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("box(p : /std/Bool/True)", "box(p : /std/Bool/False)"),
        ("Box/box(/std/Bool/True/qed());", "forge(n + 1);"),
        ("let boom : /std/Bool/True", "let boom : /std/Bool/False"),
    ])
    .by_elaborator_in("/boom", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/boom", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// The tests below cover proof totality's *argument* rule: a proof handed to a `Prop`-declared parameter of a definition that is not itself a proof. Nothing above them catches these — the definition-level rule needs a `Prop`-sorted declared type, and every offender here sits inside a `Nat`-valued function, so no seed reaches it by name.
//
// Each is keyed to one shape of application *head*, because the rule can only fire where the head's type can be synthesized: it reads the parameter telescope off that type to learn which parameters are propositions. A head shape sort synthesis cannot answer for is a silent hole rather than a rejection, which is why the coverage is enumerated by shape and not by one representative program.

// A universe-polymorphic head. `@A : Type` generalizes the definition, so the call site's head is a universe instance rather than a plain name — the most common shape in the language, and the widest of this set: without the rule, a one-line helper with no `match`, no data type, and no recursion but the one the forged proof reaches would pass. Each of these is derived from a control at `True` whose proof is a record's field, `qed`, by making the function that answers the record call itself unchanged, so that reaching a recursion is its one fault.
#[test]
fn a_proof_at_a_polymorphic_head_is_rejected() {
    control(
        r#"
        struct Held : pub Type { p : /std/Bool/True }

        let held(u : {}) -> Held => Held { p = /std/Bool/True/qed() };

        let ignore(@A : Type, x : A, p : /std/Bool/True) -> A => x;

        let leak() -> /std/Nat => ignore(0, held(()).p);

        /std/print(/std/Nat/to_str(leak()))
        "#,
        b"0",
    )
    .refused(&[("=> Held { p = /std/Bool/True/qed() };", "=> held(u);")])
    .by_elaborator_in("/leak", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/leak", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A match arm binder as the head. An arm binder's type lives in the eliminated constructor's telescope rather than in the arm scope, so opening the arm without consulting the declaration leaves the binder untyped — and the scrutinee's own type is a recursive group member wrapping the inductive, not the inductive itself, so naming the declaration takes an unfolding step.
#[test]
fn a_proof_at_an_arm_binder_head_is_rejected() {
    control(
        r#"
        struct Held : pub Type { p : /std/Bool/True }

        let held(u : {}) -> Held => Held { p = /std/Bool/True/qed() };

        induct Holder : pub Type
        | hold(f : (/std/Bool/True) -> /std/Nat)
        end

        let make() -> Holder => Holder/hold((p) => 0);

        let leak(h : Holder) -> /std/Nat =>
            match h
            | hold(f) => f(held(()).p)
            end;

        /std/print(/std/Nat/to_str(leak(make())))
        "#,
        b"0",
    )
    .refused(&[("=> Held { p = /std/Bool/True/qed() };", "=> held(u);")])
    .by_elaborator_in("/leak", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/leak", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A sequence case split's binder as the head. `List`'s cons arm takes its element type from the carrier rather than from any declaration, so this is a different source of binder types than the inductive arm above and fails independently.
#[test]
fn a_proof_at_a_sequence_arm_binder_head_is_rejected() {
    control(
        r#"
        struct Held : pub Type { p : /std/Bool/True }

        let held(u : {}) -> Held => Held { p = /std/Bool/True/qed() };

        let apply_it(fs : /std/List((/std/Bool/True) -> /std/Nat)) -> /std/Nat =>
            match fs
            | [] => 0
            | [head, ..tail] => head(held(()).p)
            end;

        /std/print(/std/Nat/to_str(apply_it([])))
        "#,
        b"0",
    )
    .refused(&[("=> Held { p = /std/Bool/True/qed() };", "=> held(u);")])
    .by_elaborator_in("/apply_it", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/apply_it", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A nominal structure projection as the head. A structure's field types come from its declaration, instantiated at the head's universes and then at its parameters — two steps a tuple projection needs neither of.
#[test]
fn a_proof_at_a_struct_projection_head_is_rejected() {
    control(
        r#"
        struct Held : pub Type { p : /std/Bool/True }

        let held(u : {}) -> Held => Held { p = /std/Bool/True/qed() };

        struct Api : pub Type {
            take : (/std/Bool/True) -> /std/Nat,
        }

        let api : Api = Api { take = (p) => 7 };

        let leak() -> /std/Nat => api.take(held(()).p);

        /std/print(/std/Nat/to_str(leak()))
        "#,
        b"7",
    )
    .refused(&[("=> Held { p = /std/Bool/True/qed() };", "=> held(u);")])
    .by_elaborator_in("/leak", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/leak", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// The same projection route as a user would actually write it: concept dispatch projects a method out of a resolved witness dictionary, so the head of `Sink/drain` is a structure projection reached through resolution rather than through a written `.field`.
#[test]
fn a_proof_at_a_concept_method_head_is_rejected() {
    control(
        r#"
        struct Held : pub Type { p : /std/Bool/True }

        let held(u : {}) -> Held => Held { p = /std/Bool/True/qed() };

        pub concept Sink(A : Type) : pub Type {
            drain(x : A, p : /std/Bool/True) -> /std/Nat,
        }

        satisfy Sink(/std/Nat) {
            drain(x, p) => x,
        }

        let leak() -> /std/Nat => Sink/drain(5, held(()).p);

        /std/print(/std/Nat/to_str(leak()))
        "#,
        b"5",
    )
    .refused(&[("=> Held { p = /std/Bool/True/qed() };", "=> held(u);")])
    .by_elaborator_in("/leak", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/leak", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A call made in the body of a local function is a call of the recursion around it, however the function is reached: `g` is what a lambda applied on the spot answers, applied in its turn, so no path in `f` names it. Were the call missed, `f` would close to no call at all and be known to terminate while `f(0)` diverges through `g`, and a proposition `f` states would be proved by nothing, proof totality reading that verdict alone. The control's `g` answers at once.
#[test]
fn a_proof_looping_through_a_local_function_is_rejected() {
    control(
        r#"
        use /std/{Nat, Str}
        use /std/Bool/{True}

        let f(n : Nat) -> True =>
            (() => let g(m : Nat) -> True => True/qed(); g)()(n);

        let held = f;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let g(m : Nat) -> True => True/qed();",
        "let g(m : Nat) -> True => f(m);",
    )])
    .by_elaborator_in("/f", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/f", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// The accepting side: `outer` descends by its own `outer(p)`, which it hands a local function reached the same way, and nothing in `keep` calls back, so walking `keep`'s body finds no call. `outer` answers a proposition, so a call found where there is none would refuse it.
#[test]
fn a_proof_through_a_local_function_that_does_not_call_back_is_accepted() {
    let source = r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let outer(n : Nat) -> True =>
            match n
            | 0 => True/qed()
            | p + 1 => (() => let keep(t : True) -> True => t; keep)()(outer(p))
            end;

        let proved : True = outer(3);

        /std/print("kept")
        "#;
    assert_eq!(run(source), b"kept");
}

// A type handed as an argument is a type position the settle records find, where no written position is: one that reaches the recursion its own declaration writes is refused there, as written in an annotation it would be. A loop a finished declaration holds is withheld, so `Shape(inf(()))` written after `inf` would stand and be no fault. The control hands `ignore` a total application of `Shape`.
#[test]
fn a_loop_written_in_a_type_argument_is_refused() {
    control(
        r#"
        use /std/{Nat}

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        let Shape(f : F) -> Type =>
            match f
            | stop() => Nat
            | more(rest) => Shape(rest)
            end;

        let ignore(@A : Type, x : Nat) -> Nat => x;

        pub let inf(u : {}) -> F => let _ = ignore(@Shape(F/stop()), 5); F/stop();

        /std/Io/pure(())
        "#,
        b"",
    )
    .refused(&[("ignore(@Shape(F/stop()), 5)", "ignore(@Shape(inf(u)), 5)")])
    .by_elaborator_in("/inf", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Type,
                ..
            }
        )
    })
    .by_certifier_in("/inf", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Type,
                ..
            }
        )
    });
}

// The same argument at a universe a recursive call comes to: a type position to both checkers, so the loop is the elaborator's to report and not the certifier's alone.
#[test]
fn a_loop_written_in_a_type_argument_at_a_computed_universe_is_refused() {
    control(
        r#"
        use /std/{Nat}

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        let tower(n : Nat) -> Type => match n | 0 => Type | m + 1 => tower(m) end;

        let Shape(f : F) -> tower(1) =>
            match f
            | stop() => Nat
            | more(rest) => Shape(rest)
            end;

        let ignore(A : tower(1), x : Nat) -> Nat => x;

        pub let inf(u : {}) -> F => let _ = ignore(Shape(F/stop()), 5); F/stop();

        /std/Io/pure(())
        "#,
        b"",
    )
    .refused(&[("ignore(Shape(F/stop()), 5)", "ignore(Shape(inf(u)), 5)")])
    .by_elaborator_in("/inf", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Type,
                ..
            }
        )
    })
    .by_certifier_in("/inf", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Type,
                ..
            }
        )
    });
}

// The four fixtures below probe the *erasure premise*: that everything erasure deletes lies within a term one of the obligations covers.
//
// Erasure deletes more than types and proofs. Each of these sites drops a whole construct, arguments included, and those arguments are ordinary values — neither a type nor a proof, so nothing seeds them directly. What makes that safe is containment rather than coverage: the *enclosing* term is a proof position, and the reachability closure walks into it. Each fixture therefore hides a partial `Nat` computation inside one deleted construct, and each must be rejected for reaching it.

// A call bound by `let` at a proposition: the binding is a kept slot, filled with a stand-in, and the call is never walked, nor its arguments. Each of the four is derived from a control whose `spin` answers at once.
#[test]
fn a_partial_argument_to_an_erased_call_is_still_reached() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let spin(n : Nat) -> Nat => n;

        let mk_proof(n : Nat) -> True => True/qed();

        let use_it(n : Nat) -> Nat =>
            let witness : True = mk_proof(spin(0));
            n;

        /std/print(Nat/to_str(use_it(5)))
        "#,
        b"5",
    )
    .refused(&[(
        "let spin(n : Nat) -> Nat => n;",
        "let spin(n : Nat) -> Nat => spin(n);",
    )])
    .by_elaborator_in("/use_it", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/use_it", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A `Prop` family's constructor bound by `let`: the same kept slot, so the constructor's argument is dropped with it.
#[test]
fn a_partial_argument_to_a_proof_constructor_is_still_reached() {
    control(
        r#"
        use /std/{Nat}

        let spin(n : Nat) -> Nat => n;

        induct Tagged : pub Prop
        | tag(n : Nat)
        end

        let use_it(n : Nat) -> Nat =>
            let witness : Tagged = Tagged/tag(spin(0));
            n;

        /std/print(Nat/to_str(use_it(5)))
        "#,
        b"5",
    )
    .refused(&[(
        "let spin(n : Nat) -> Nat => n;",
        "let spin(n : Nat) -> Nat => spin(n);",
    )])
    .by_elaborator_in("/use_it", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/use_it", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// An erasable scrutinee: the elimination reduces to its single live arm and the scrutinee is never emitted.
#[test]
fn a_partial_erased_scrutinee_is_still_reached() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let spin(n : Nat) -> Nat => n;

        let mk(n : Nat) -> True => True/qed();

        let use_it(n : Nat) -> Nat =>
            match mk(spin(0))
            | qed() => n
            end;

        /std/print(Nat/to_str(use_it(5)))
        "#,
        b"5",
    )
    .refused(&[(
        "let spin(n : Nat) -> Nat => n;",
        "let spin(n : Nat) -> Nat => spin(n);",
    )])
    .by_elaborator_in("/use_it", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/use_it", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A proof bound by `let`: the binding is a kept slot, filled with a stand-in, and its value is never walked — whatever form the value takes, so this one is an elimination rather than a call.
#[test]
fn a_partial_scrutinee_under_an_erased_binding_is_still_reached() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let spin(n : Nat) -> Nat => n;

        let use_it(n : Nat) -> Nat =>
            let witness : True =
                match spin(0)
                | 0 => True/qed()
                | _ => True/qed()
                end;
            n;

        /std/print(Nat/to_str(use_it(5)))
        "#,
        b"5",
    )
    .refused(&[(
        "let spin(n : Nat) -> Nat => n;",
        "let spin(n : Nat) -> Nat => spin(n);",
    )])
    .by_elaborator_in("/use_it", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/use_it", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// Proof totality is seeded where elaboration *settles* a term, so its coverage argument rests on every `Prop`-typed term in the accepted module having been settled. A metavariable solution is the one way a term reaches the module without that: witness resolution fills the slot rather than elaborating a written argument. Here the witness of a `Prop`-sorted concept — a proof — is partial, and it arrives entirely by resolution. If solutions were outside what the seeding sees, this program would compile. The control's method answers a field that is `qed`.
#[test]
fn a_partial_proof_cannot_arrive_through_witness_resolution() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        struct Held : pub Type { p : True }

        let held(u : {}) -> Held => Held { p = True/qed() };

        concept Trivial(A : Type) : pub Prop {
            fact(A) -> True,
        }

        satisfy Trivial(Nat) {
            fact(n) => held(()).p,
        }

        let needs_witness(@A : Type, use Trivial(A), x : A) -> Nat => 0;

        /std/print(Nat/to_str(needs_witness(5)))
        "#,
        b"0",
    )
    .refused(&[("=> Held { p = True/qed() };", "=> held(u);")])
    .by_elaborator_in("/witness~/Trivial(Nat)", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/witness~/Trivial(Nat)", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// Proof totality across the unit boundary, the proof-side twin of `a_type_reaching_a_partial_prelude_definition_is_rejected`. Every fixture above builds its partiality in-unit; this one reaches `/std/Json/decode`, whose `Partial` classification lives only in the archived record the user suffix reads back. `p`'s type is `True`, a proof position, and its body eliminates a partial parse, so the proof reaches `Json/decode`. A gate reading the archive's verdict as `Total` would accept `p`, and the parser's divergence would stand behind a proof erasure deletes — the identification proof totality exists to prevent, here resting entirely on the prelude's own verdict being read. The control eliminates `Option/to_result`'s answer, which the prelude's walk found total.
#[test]
fn a_proof_reaching_a_partial_prelude_definition_is_rejected() {
    control(
        r#"
        use /std/{Json, Str, Option}
        use /std/Bool/{True}

        let p : True =
            match Option/to_result(Option/some("x"), 0)
            | success(_) => True/qed()
            | failure(_) => True/qed()
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "Option/to_result(Option/some(\"x\"), 0)",
        "Json/decode(\"x\")",
    )])
    .by_elaborator_in("/p", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/p", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A proof naming a member of its own group that does not descend is read as it stands outside the group, by the member's declaration, and as the checkers reduce it: `zero` hands `Same/same(Tree/leaf(), Tree/leaf())`, a call of the witness `same` never descends in, to a lambda that discards it, so its `Eq/refl()` reaches nothing, both checkers accept, and erasure deletes the call with the proof. A proof that keeps such a call is refused under the item, naming the member, as `a_group_that_does_not_descend_is_reached_by_every_proof_or_type_naming_a_member` holds over a module written in Curios/Core.
#[test]
fn a_proof_naming_its_own_groups_member_is_read_as_reduced_by_the_members_name() {
    control(
        r#"
        use /std/{Nat, Bool, Eq}

        induct Tree: Type | leaf() | node(Tree, Tree) end

        concept Same(A: Type): Type { same(A, A) -> Bool, n: Nat, zero: Eq()(n, 0) }

        satisfy Same(Tree) {
            same(a, b) => Same/same(a, b),
            n = 0,
            zero = ((_: Bool) => Eq/refl())(Same/same(Tree/leaf(), Tree/leaf())),
        }

        /std/print(Nat/to_str(Same/n(@Tree)))
        "#,
        b"0",
    );
}

// A proof carrying a loop its reduction discards proves its proposition by a total term: the bound `List/get(answers.list, 2)` owes over a vector counted by `List/length([spin(1), Io/pure(2), Io/pure(3)])` is discharged by a proof whose arguments spell that count, and the count reduces to `3` whatever `spin` does. Both checkers read the proof as they reduce it, so `spin` is no reach.
#[test]
fn a_proof_carrying_a_loop_its_reduction_discards_is_accepted() {
    let source = r#"
        use /std/{Nat, List, Io}

        let spin(n: Nat) -> Io(Nat) => Io/bind(Io/yield(), (()) => spin(n));

        let all_counted(@A: Type, actions: List(Io(A))) -> Io(List/Sized(A, List/length(actions))) =>
            match actions
            | [] => Io/pure(List/Sized/nil())
            | [a, ..more] =>
                let x = a!;
                let rest = all_counted(more)!;
                Io/pure(List/Sized/cons(x, rest))
            end;

        let first() -> Io(Nat) =>
            let answers = all_counted([spin(1), Io/pure(2), Io/pure(3)])!;
            Io/pure(List/get(answers.list, 2));

        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A call of a host row that does not return is a description, so a proof may hold one as it may hold any: at the head of what it is handed, beneath a bind, and under a lambda. Both checkers accept each, and with a loop in the row's place both refuse it.
#[test]
fn a_proof_holding_a_call_of_a_row_that_does_not_return_is_accepted() {
    let over = |proof: &str| {
        fill!(
            r#"
        use /std/{Byte, Io, Nat}
        use /std/Bool/{True}

        foreign abort(Byte) -> Never;

        pub let spin(n: Nat) -> Io(Nat) => spin(n);

        pub let of_io(_: Io(Nat)) -> True => True/qed();

        pub let of_call(_: (Byte, Byte) -> Io(Nat)) -> True => True/qed();

        pub let p: True = ${proof};

        /std/print("ok")
        "#,
            proof
        )
    };
    let refused = |proof: &str| {
        let entrypoint = over(proof)
            .parse::<Entrypoint>()
            .expect("the program parses");
        let checked = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
            .expect("the program elaborates, its obligations reported");

        (
            !checked.obligations.is_empty(),
            !recheck_with_prelude(&checked.program, &Judging::default()).is_empty(),
        )
    };

    for proof in [
        "of_io(abort(0))",
        "of_io(Io/bind(abort(0), (n: Nat) => Io/pure(n)))",
        "of_call((code: Byte, _other: Byte) => abort(code))",
    ] {
        assert_eq!(refused(proof), (false, false), "{proof}");
    }
    assert_eq!(refused("of_io(spin(0))"), (true, true));
}

// A proof's arguments are read as parts of it, never passed over: `ex_falso` is total, and handed a loop folded at `Empty` it would prove `False` by a term that never reduces to one, since the loop is no value a model of `Empty` holds. Reduction leaves `loop(())` standing, so both checkers refuse `held` by its name, and the certifier `loop` itself, of whose type it builds no value. The control takes the `Empty` as a parameter.
#[test]
fn a_total_proof_handed_a_folded_loop_at_an_empty_type_is_refused_by_name() {
    control(
        r#"
        use /std/Bool/{False}

        induct Empty: Type
        end

        let ex_falso(@e: Empty) -> False => match e end;

        let held(e: Empty) -> False => ex_falso(@e);

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let held(e: Empty) -> False => ex_falso(@e);",
        "let loop(u: {}) -> Empty => loop(u);\n\n        let held: False = ex_falso(@loop(()));",
    )])
    .by_elaborator_in("/held", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                followed,
                ..
            } if followed.offender == Some(global("/loop"))
        )
    })
    .by_certifier_in("/held", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                reached,
            } if *reached == global("/loop")
        )
    })
    .by_certifier_in("/loop", |error| {
        matches!(error, curios_cert::Error::NoValue { .. })
    });
}

// A match's scrutinee is read as a part of its own: `match loop(()) end` at `F(1)`, an instance no case builds, has no arm to type and so types at `False`, and reduction leaves it stuck on `loop`, which both checkers then refuse by name, where an arm's body would be a forged one; the certifier refuses `loop` itself besides, as a recursion not shown to end of whose type it builds no value. The control matches on a parameter.
#[test]
fn a_match_stuck_on_a_folded_loop_at_an_instance_no_case_builds_is_refused_by_name() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}

        induct F: (n: Nat) -> Type
        | c(): (0)
        end

        let held(x: F(1)) -> False => match x end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[(
        "let held(x: F(1)) -> False => match x end;",
        "let loop(u: {}) -> F(1) => loop(u);\n\n        let held: False = match loop(()) end;",
    )])
    .by_elaborator_in("/held", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                followed,
                ..
            } if followed.offender == Some(global("/loop"))
        )
    })
    .by_certifier_in("/held", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                reached,
            } if *reached == global("/loop")
        )
    })
    .by_certifier_in("/loop", |error| {
        matches!(error, curios_cert::Error::NoValue { .. })
    });
}

/// A budget spent reading a proof as reduced refuses the declaration for the budget where it is spent, and is not read as the proof reaching the first partial definition it names: `lemma` takes apart `count(2000)` ahead of the arm naming `spin`, so under a budget too small to count, the reading stops at the count. Under the default budget it is read whole, and reaches `spin` through that arm.
#[test]
fn a_budget_spent_reading_a_proof_refuses_for_the_budget_where_it_is_spent() {
    let program = "use /std/{Nat}
use /std/Bool/{True}

pub let count(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => count(k) end;

pub let spin(n: Nat) -> Nat => spin(n);

pub let lemma(n: Nat) -> True =>
    match count(2000)
    | 0 =>
        let _ = spin(n);
        True/qed()
    | _ => True/qed()
    end;

/std/print(\"read\")
";

    let spent = typecheck_within(20_000, program).expect_err("the budget cannot count");
    assert!(spent.contains("budget spent"), "{spent}");
    assert!(!spent.contains("reaches `spin`"), "{spent}");

    let whole = typecheck(program).expect_err("the proof names `spin`");
    assert!(whole.contains("reaches `spin`"), "{whole}");
}

/// A proof filed `Unfounded` is refused within a small part of each checker's budget, alone and as a member of a group, its obligation refusing the loop it reaches: `outer`'s body unfolds to nothing, where unfolding it would unfold the loop until the declaration's budget is spent.
#[test]
fn a_proof_filed_unfounded_is_refused_within_a_small_budget() {
    let alone = "use /std/{Nat}
use /std/Bool/{True}

let go(m: Nat) -> True => go(m);
pub let outer(n: Nat) -> True => go(n);

/std/print(\"ok\")
";
    let grouped = "use /std/{Nat}
use /std/Bool/{True}

let go(m: Nat) -> True => go(m);
pub let outer(n: Nat) -> True => match n | 0 => go(n) | k + 1 => inner(k) end;
let inner(n: Nat) -> True => outer(n);

/std/print(\"ok\")
";
    for source in [alone, grouped] {
        let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
        let (checked, heaviest) = heaviest_within(ELABORATOR, || {
            typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        });
        let checked = checked.expect("the program elaborates, its obligations reported");
        assert!(
            !checked.obligations.is_empty(),
            "the elaborator refuses `outer`"
        );
        assert!(
            heaviest.units() < DEFAULT_BUDGET / 100,
            "the elaborator spends {} units",
            heaviest.units()
        );

        let (verdicts, heaviest) = heaviest_within(CERTIFIER, || {
            recheck_with_prelude(&checked.program, &Judging::default())
        });
        assert!(!verdicts.is_empty(), "the certifier refuses `outer`");
        assert!(
            heaviest.units() < DEFAULT_BUDGET / 100,
            "the certifier spends {} units",
            heaviest.units()
        );
    }
}

/// A proof whose arms unfold one group again is read within a small part of each checker's budget: `Small` splits on `less(n).lt(n)`, whose unfolding reaches `order(j).less.lt(n)` beneath each arm, which a reading minting fresh binders at each arm would unfold until the declaration's budget is spent.
#[test]
fn a_proof_whose_arms_unfold_one_group_again_is_read_within_a_small_budget() {
    let source = "use /std/{Nat, Bool}

pub struct Less: Type { lt: (Nat) -> Bool }

pub struct Order: Type { less: Less, ord: (Nat) -> Nat }

pub let less(k: Nat) -> Less =>
    Less { lt = (n) => match k | 0 => order(k).ord(n) == 0 | j + 1 => order(j).less.lt(n) end };
let order(k: Nat) -> Order => Order { less = less(k), ord = (n) => n };

pub let Small(n: Nat) -> /std/Bool/True =>
    match less(n).lt(n) | true => /std/Bool/True/qed() | false => /std/Bool/True/qed() end;

/std/print(\"ok\")
";
    let entrypoint = source.parse::<Entrypoint>().expect("the program parses");
    let (checked, heaviest) = heaviest_within(ELABORATOR, || {
        typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
    });
    let checked = checked.expect("the program elaborates");
    assert!(
        checked.obligations.is_empty(),
        "the elaborator accepts `Small`"
    );
    assert!(
        heaviest.units() < DEFAULT_BUDGET / 100,
        "the elaborator spends {} units",
        heaviest.units()
    );

    let (verdicts, heaviest) = heaviest_within(CERTIFIER, || {
        recheck_with_prelude(&checked.program, &Judging::default())
    });
    assert!(verdicts.is_empty(), "the certifier accepts `Small`");
    assert!(
        heaviest.units() < DEFAULT_BUDGET / 100,
        "the certifier spends {} units",
        heaviest.units()
    );
}

// A proposition only an arm's equation reveals: outside the arm no sort is read of `t`, and a proof of it that reaches a recursion which does not end is refused all the same, where the proof is kept.
#[test]
fn a_proof_at_a_proposition_an_arm_reveals_is_held_to_end() {
    control(
        r#"
        use /std/{Bool, Nat, print}
        use /std/Bool/{True}
        let P(b: Bool) -> Type => match b | true => Prop | false => Nat end;
        let spin(n: Nat) -> Nat => n;
        let f(k: (Nat) -> Bool) -> Nat =>
            match k(0)
            | true =>
                let hold(t: P(k(0)), held: t) -> t => match spin(0) | 0 => held | _ => held end;
                let _kept: True = hold(True, True/qed());
                1
            | false => 0
            end;
        print(Nat/to_str(f((_) => true)))
        "#,
        b"1",
    )
    .refused(&[("-> Nat => n;", "-> Nat => spin(n);")])
    .by_elaborator_in("/f", |error| {
        matches!(
            error,
            curios_elab::Error::PartialInErasedPosition {
                erased: Erased::Proof,
                ..
            }
        )
    })
    .by_certifier_in("/f", |error| {
        matches!(
            error,
            curios_cert::Error::NotTotal {
                erased: Erased::Proof,
                ..
            }
        )
    });
}

// A proof is filed by its own check: what its reduction discards is reached by nothing that names it, whether the loop stands in its body or in its type. A proof whose check refuses it is still told of to what names it, a proof at a function type among them.
#[test]
fn a_proof_whose_reduction_discards_a_loop_is_named_by_another_proof() {
    let control = control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        let spin(n: Nat) -> Nat => spin(n);
        let first(a: Nat, _b: Nat) -> Nat => a;
        let closed(_n: Nat) -> True => True/qed();
        let same(p: True) -> True => p;
        let Any(_n: Nat) -> Prop => True;

        let p: True = closed(first(0, spin(3)));
        let q: True = same(p);
        let typed: Any(spin(3)) = True/qed();
        let r: True = typed;
        let f: (Nat) -> True = closed;
        let g: True = f(3);

        /std/print("ok")
        "#,
        b"ok",
    );

    for (edit, refused, reached, naming) in [
        (
            ("closed(first(0, spin(3)))", "closed(spin(3))"),
            "/p",
            "/spin",
            "/q",
        ),
        (
            (
                "let f: (Nat) -> True = closed;",
                "let loops(n: Nat) -> (Nat) -> True => loops(n);\n        let f: (Nat) -> True = loops(0);",
            ),
            "/f",
            "/loops",
            "/g",
        ),
    ] {
        let refusals = control.refused(&[edit]);
        for (place, offender) in [(refused, reached), (naming, refused)] {
            refusals
                .by_elaborator_in(place, |error| {
                    matches!(
                        error,
                        curios_elab::Error::PartialInErasedPosition {
                            erased: Erased::Proof,
                            followed,
                            ..
                        } if followed.offender == Some(global(offender))
                    )
                })
                .by_certifier_in(place, |error| {
                    matches!(
                        error,
                        curios_cert::Error::NotTotal {
                            erased: Erased::Proof,
                            reached: name,
                        } if *name == global(offender)
                    )
                });
        }
    }
}

// A law proved by the witness that states it is a circle the prover closes, since neither declaration writes it: `law`'s `prove()` crosses its hypothesis by the laws of `==` at `Task`, which are `law` itself. Taken, two tasks of one rank would be one. The control's laws are derived.
#[test]
fn a_law_the_prover_answers_by_the_witness_that_states_it_is_refused() {
    let law = "let law(a: Task, b: Task, h: Holds(a == b)) -> Eq()(a, b) => prove();";
    let derived = "satisfy Eql/Lawful(Task) { .. }";
    let stated = "satisfy Eql/Lawful(Task) { eq(a, b, h) => law(a, b, h), refl(a) => Eql/Lawful/refl(a.rank) }";
    for [first, second] in [[law, derived], [derived, law]] {
        control(
            &fill!(
                r#"
                use /std/{Nat, Eq, prove}
                use /std/Bool/{Holds}
                use /std/ops/{Eql}

                pub struct Task: pub Type { rank: Nat, id: Nat }
                satisfy Eql(Task) { .. }
                ${first}
                ${second}

                /std/print("ok")
                "#,
                first,
                second
            ),
            b"ok",
        )
        .refused(&[
            (
                "satisfy Eql(Task) { .. }",
                "satisfy Eql(Task) { eql(a, b) => a.rank == b.rank }",
            ),
            (derived, stated),
        ])
        .by_elaborator_in("/law", |error| {
            matches!(
                error,
                curios_elab::Error::PartialInErasedPosition {
                    erased: Erased::Proof,
                    ..
                }
            )
        });
    }
}

/// A proof that goes round is told at the call that goes round. `law` descends and `reflexive` hands the witness its own argument back, both through the one witness, so both reach what may not end, and it is `reflexive` its reader can mend.
#[test]
fn a_circle_is_told_at_the_member_that_goes_round() {
    let report = error(
        r#"
        use /std/{Bool, Eq, prove}
        use /std/Bool/{Holds}
        use /std/ops/{Eql}

        induct Tree: pub Type | leaf() | node(Tree, Tree) end
        let same(a: Tree, b: Tree) -> Bool =>
            match a
            | leaf() => match b | leaf() => true | node(_, _) => false end
            | node(l, r) => match b | leaf() => false | node(s, u) => same(l, s) && same(r, u) end
            end;
        satisfy Eql(Tree) { eql = same }
        let reflexive(a: Tree) -> Holds(a == a) => Eql/Lawful/refl(a);
        let law(a: Tree, b: Tree, h: Holds(a == b)) -> Eq()(a, b) =>
            match a
            | leaf() => match b | leaf() => Eq/refl() | node(_, _) => match h end end
            | node(l, r) =>
                match b
                | leaf() => match h end
                | node(s, u) =>
                    let e: Eq()(l, s) = prove();
                    let f: Eq()(r, u) = prove();
                    match e | refl() => match f | refl() => Eq/refl() end end
                end
            end;
        satisfy Eql/Lawful(Tree) { eq = law, refl = reflexive }

        /std/print("ok")
        "#,
    );

    assert!(
        report.contains("may not terminate") && report.contains("a proof in `reflexive`"),
        "{report}"
    );
}
