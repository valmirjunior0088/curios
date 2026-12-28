//! What erasure deletes — type- and proof-valued parameters, fields, payloads and indices — and the runtime arities both sides of the seam agree on once they are gone.

use {crate::test_support::*, curios_common::fill};

#[test]
fn let_bound_unit_effect_survives_erasure() {
    // `{}` is unit, not a prop, so it is kept — a unit-typed effect must run after erasure. `/std/print` returns `{}`; binding its first call to an unused `let` must not drop the "a" write. Guards that the empty tuple stays runtime content (the `sort_of` empty-tuple-is-`Type` rule).
    let source = r#"
        use /std/{Io}
        def entry() -> /std/Io({}) =>
            let first = /std/print("a")!;
            /std/print("b");
        entry()
        "#;
    assert_eq!(run(source), b"ab");
}

#[test]
fn erased_param_unused_is_accepted() {
    // A type-valued parameter erases (sort-driven), yet at runtime the call still behaves normally — the dropped argument never affects the relevant result.
    let source = r#"
        use /std/{Str, Nat, Io}
        def f : (T : Type, m : Nat) -> Nat = (T, m) => m;
        def r : Nat = f(Nat, 3);
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"3");
}

#[test]
fn erased_param_is_dropped_at_runtime() {
    // Sort-driven erasure drops type/proof binders and their arguments. `g`'s type-valued `n` does not exist at runtime, yet `g` passes it to `h`'s type-valued `m`. This runs ONLY if both the parameter and the argument are dropped — otherwise `h(n)` would reference a variable that erase removed from `g`, a dangling runtime reference.
    let source = r#"
        use /std/{Str, Nat, Io}
        def h : (m : Type) -> Nat = (m) => 0;
        def g : (n : Type) -> Nat = (n) => h(n);
        def r : Nat = g(Nat);
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"0");
}

#[test]
fn erased_struct_field_collapses_to_bare_value() {
    // A record with a type-valued field is a newtype — the erasable field is dropped and the struct collapses to its single relevant field (bare `Nat` here). `make` fills the erasable `ghost` with its own type-valued `n`, which only works if both are dropped. Projecting `.val` off the collapsed record must still yield `val`, not `ghost`.
    let source = r#"
        use /std/{Str, Nat, Io}
        struct Wrap : pub Type { val : Nat, ghost : Type }
        def make : (n : Type) -> Wrap = (n) => Wrap { val = 5, ghost = n };
        def r : Nat = make(Nat).val;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"5");
}

#[test]
fn char_and_str_certificates_erase_to_their_existing_carriers() {
    let source = r#"
        use /std/{Char, Str}
        let certificates = (Char/to_nat('😀'), Str/to_bytes("é😀"));
        /std/Io/pure(())
        "#;
    let anf = anf(source).to_string();
    assert!(
        anf.contains("$/std/Char/to_nat(128512)"),
        "Char literal did not collapse to its Nat carrier:\n{anf}"
    );
    assert!(
        anf.contains("$/std/Str/to_bytes(x\"c3a9f09f9880\")"),
        "Str literal did not collapse to its packed Bytes carrier:\n{anf}"
    );
}

#[test]
fn a_type_in_a_tuple_is_held_beside_the_value() {
    // An anonymous tuple drops its proofs and no type, so `{ val : Nat, Type }` is two fields, the type's its stand-in, where the structure above is its one. Here `make` puts its type-valued `n` in the second field.
    let source = r#"
        use /std/{Str, Nat, Io}
        def make : (n : Type) -> { val : Nat, Type } = (n) => (5, n);
        def r : Nat = make(Nat).0;
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"5");
}

#[test]
fn erased_definition_param_is_dropped_at_runtime() {
    // The def-form sugar `let f(n : Type) -> R => body`: `g`'s type-valued `n` is dropped and passed to `h`'s type-valued `m` (runs only if both are dropped).
    let source = r#"
        use /std/{Str, Nat, Io}
        def h(m : Type) -> Nat => 0;
        def g(n : Type) -> Nat => h(n);
        def r : Nat = g(Nat);
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"0");
}

#[test]
fn erased_inductive_payload_is_dropped_at_runtime() {
    // A type-valued constructor payload field erases — dropped from the runtime variant tuple. `make` fills the erasable `ghost` with its own type-valued `n` (runs only if both are dropped); the match binds only the relevant `val`, so its projection must skip the absent field.
    let source = r#"
        use /std/{Str, Nat, Io}
        induct Boxed : Type
        | box(ghost : Type, val : Nat)
        end
        def make : (n : Type) -> Boxed = (n) => Boxed/box(n, 5);
        def get : (b : Boxed) -> Nat = (b) =>
            match b
            | box(ghost, val) => val
            end;
        def r : Nat = get(make(Nat));
        def entry() -> /std/Io({}) =>
            let _ = /std/print(Nat/to_str(r))!;
            /std/Io/pure(());
        entry()
        "#;
    assert_eq!(run(source), b"5");
}

#[test]
fn erased_void_discharges_to_relevant_result() {
    let source = r#"
        use /std/{Io}
        use /std/Bool/{False}
        def absurd(@A : Type, c : False) -> A => match c end;
        def direct(@A : Type, c : False) -> A => match c end;
        def via_absurd(@A : Type, c : False) -> A => absurd(c);
        let proofs = (direct, via_absurd);
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

#[test]
fn erased_indexed_relevant_repro() {
    // A type-indexed inductive whose payload is type-valued (sort-erased): the index binder `m : Type` is dropped, yet `Box(m)` stays a well-formed type.
    let source = r#"
        use /std/{Nat, Io}
        induct Box : (n : Type) -> Type
        | mk(x : Type) : (x)
        end
        def f(m : Type, k : Nat) -> Box(m) =>
            let go =
                match k
                | 0 => (d) => Box/mk(m)
                | kp + 1 => (d) => Box/mk(m)
                end;
            go(0);
        let g = f;
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

// A type-valued *application* (`Box(m)`, here `absurd`'s explicit `@A`) is indexed by an erased binder `m`. It must erase to a unit like any type; erasing it structurally would leave `m` in the runtime term, and codegen would demand a value for an erased binder.
#[test]
fn erased_index_in_type_valued_arg() {
    let source = r#"
        use /std/{Nat, Io}
        use /std/Bool/{False}
        induct Box : (n : Type) -> Type
        | mk(x : Type) : (x)
        end
        def absurd(@A : Type, c : False) -> A => match c end;
        def id_void(w : False) -> False => w;
        def f(m : Type) -> (False) -> Box(m) => (v) => absurd(@Box(m), id_void(v));
        let g = f;
        /std/print("ok")
        "#;
    assert_eq!(run(source), b"ok");
}

#[test]
fn a_dependent_proof_payload_leaves_its_constructor_a_bare_tag() {
    // The declaration mask and the application walk agree that a `(P: Prop, proof: P)` payload pair drops: the construction carries no arguments, and the emitted module verifies.
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq, Io}
        pub induct Box: pub Type
        | theorem(P: Prop, proof: P)
        | other(Nat)
        end
        def t: Box = Box/theorem(Eq()(1 + 1, 2), Eq/refl());
        match t
        | theorem(P, p) => /std/print("proved\n")
        | other(n) => /std/print("other\n")
        end
        "#),
        b"proved\n"
    );
}

#[test]
fn a_kept_field_survives_beside_a_dependent_proof_payload() {
    // Declaration arity one, application arity one: the proposition and its proof drop on both sides of the seam while the `Nat` rides through.
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, Io}
        use /std/Bool/{True}
        pub induct Rec: pub Type
        | mixed(n: Nat, @P: Prop, proof: P)
        end
        def r: Rec = Rec/mixed(7, True/qed());
        match r | mixed(n, @P, p) => /std/print(Str/concat(Nat/to_str(n), "\n")) end
        "#),
        b"7\n"
    );
}

#[test]
fn a_function_of_only_proofs_is_called_with_nothing() {
    // A signature every parameter of which erases has runtime arity zero, and its call sites agree.
    assert_eq!(
        run(r#"
        use /std/{Nat, Eq, Io}
        pub induct Box: pub Type
        | tag()
        end
        def prove(P: Prop, proof: P) -> Box => Box/tag();
        def b: Box = prove(Eq()(2 * 21, 42), Eq/refl());
        match b | tag() => /std/print("called\n") end
        "#),
        b"called\n"
    );
}

// A proof-valued function is a parameter of its callee's telescope like any other: `app` keeps `f`, and the call in `pf` hands it a lambda that erases as the proof it is. The program applies no stand-in at run time, since `f(n)` is a proof and the body of a function answering one is its stand-in; what a stand-in's arity holds is pinned where erasure makes it, by `curios-erase`'s `a_slot_typed_by_a_definition_of_a_function_type_holds_a_function_stand_in`.
#[test]
fn a_proof_valued_function_in_a_kept_slot_erases_and_runs() {
    assert_eq!(
        run(r#"
        use /std/{Nat, Str, prove}
        use /std/Bool/{Holds}
        def app(P: (Nat) -> Prop, f: (k: Nat) -> P(k), n: Nat) -> P(n) => f(n);
        def pf(n: Nat) -> Holds(n <= n) => app((k) => Holds(k <= k), (k) => prove(), n);
        def _proved: Holds(3 <= 3) = pf(3);
        /std/print("ok")
        "#),
        b"ok"
    );
}

/// In an arm whose facts contradict, a type accepted outside it may be none: where `n` is `0`, `g(n)` is both `true` and `false`, so the sort of `D` reads as `Nat`, `F(0)` applies what is no function, and `U`'s own sort is `5`. No run enters the arm, and a value at such a type is kept there as any other is. The control asks `g(1)`, which contradicts nothing.
#[test]
fn a_value_whose_type_an_arms_facts_contradict_is_kept() {
    for (binders, type_, value) in [
        ("", "D", "d"),
        ("", "{D, Nat}", "(d.0, d.1)"),
        ("", "Held(g(n))", "d"),
        ("", "{Held(g(n)), Nat}", "(d.0, d.1)"),
        ("", "(Nat) -> Pack(D)", "match d(0) | pack(_) => d end"),
        (
            "",
            "(Nat) -> Pack(Held(g(n)))",
            "match d(0) | pack(_) => d end",
        ),
        ("", "F(0)", "d"),
        ("", "P.0", "d"),
        ("", "W(0)", "d"),
        ("U: Up(g(n)), ", "U", "d"),
    ] {
        for asked in ["0", "1"] {
            let source = fill!(
                r#"
                use /std/{Nat, Bool}
                def Sorted(b: Bool) -> Type => match b | true => Type | false => Nat end;
                def Held(b: Bool) -> Sorted(b) => match b | true => Nat | false => 5 end;
                def Up(b: Bool) -> Sorted(b) => match b | true => Type | false => 5 end;
                def Into(b: Bool) -> Type => match b | true => (Nat) -> Type | false => Nat end;
                def Two(b: Bool) -> Type => match b | true => {Type, Type} | false => Nat end;
                def Wide(b: Bool) -> Type => match b | true => (Nat) -> Type | false => (Nat, Nat) -> Nat end;
                induct Pack(A: Type): Type | pack(a: A) end
                def read(g: (Nat) -> Bool, n: Nat, D: Sorted(g(n)), F: Into(g(n)), P: Two(g(n)), W: Wide(g(n))) -> Nat =>
                    match g(n)
                    | false => 0
                    | true =>
                        let used(${binders}d: ${type_}) -> ${type_} =>
                            match g(${asked})
                            | true => d
                            | false => match n | 0 => ${value} | _ + 1 => d end
                            end;
                        let _used = used;
                        1
                    end;
                /std/print(Nat/to_str(read((_) => true, 5, Nat, (_) => Nat, (Nat, Nat), (_) => Nat)))
                "#,
                binders,
                type_,
                asked,
                value
            );

            assert_eq!(run(&source), b"1", "{source}");
        }
    }
}

/// In an arm whose facts contradict, a proposition accepted outside it may be data: where `n` is `0`, `g(n)` is both `true` and `false`, so `D` is at `Prop` around the arm and at `Type` in it, and what is read there of a proof at `D` is read as a value. Erasure dropped the proof, a field of a structure or a member of a tuple, and one of each that is a function. No run enters the arm, and the read ends it. The control asks `g(1)`, which contradicts nothing.
#[test]
fn a_proof_an_arms_facts_contradict_into_data_is_read_by_no_run() {
    for (type_, read) in [
        ("Beside(D)", "d.proof"),
        ("Beside((x: Nat) -> Pick(D, x))", "d.proof(0)"),
        ("{D, Nat}", "d.0"),
        ("{(x: Nat) -> Pick(D, x), Nat}", "d.0(0)"),
    ] {
        for asked in ["0", "1"] {
            let source = fill!(
                r#"
                use /std/{Nat, Bool}
                use /std/Bool/{True}
                def Sorted(b: Bool) -> Type => match b | true => Prop | false => Type end;
                def Pick(P: Prop, x: Nat) -> Prop => match x | 0 => P | _ + 1 => True end;
                struct Beside(P: Prop): Type { proof: P, at: Nat }
                def read(g: (Nat) -> Bool, n: Nat, D: Sorted(g(n))) -> Nat =>
                    match g(n)
                    | false => 0
                    | true =>
                        let used(d: ${type_}) -> Nat =>
                            match g(${asked})
                            | true => 2
                            | false => match n | 0 => let held: D = ${read}; 3 | _ + 1 => 4 end
                            end;
                        let _used = used;
                        1
                    end;
                /std/print(Nat/to_str(read((_) => true, 5, True)))
                "#,
                type_,
                asked,
                read
            );

            assert_eq!(run(&source), b"1", "{source}");
        }
    }
}

/// Facts contradict through what a definition computes, and where an arm's solution leaves a fact no variable, as well as at one scrutinee: `once(g, n)` is `0` in one arm and `n + 1` where another says `g(n)` is `false`, and `n == 3` is `true` in one and computes to `false` where `n` is `0`. Each control takes the case that contradicts nothing.
#[test]
fn a_value_whose_type_facts_contradict_through_a_computation_is_kept() {
    for (assumed, case, sort, asked, cases, at) in [
        (
            "once(g, n)",
            "0",
            "AtZero(again(g, n))",
            "g(n)",
            ["false", "true"],
            "5",
        ),
        ("n == 3", "true", "AtTrue(n == 3)", "n", ["0", "3"], "3"),
    ] {
        for inner in cases {
            let source = fill!(
                r#"
                use /std/{Nat, Bool}
                def once(g: (Nat) -> Bool, x: Nat) -> Nat => match g(x) | true => 0 | false => x + 1 end;
                def again(g: (Nat) -> Bool, x: Nat) -> Nat => match g(x) | true => 0 | false => x + 1 end;
                def AtZero(x: Nat) -> Type => match x | 0 => Type | _ + 1 => Nat end;
                def AtTrue(b: Bool) -> Type => match b | true => Type | false => Nat end;
                def read(g: (Nat) -> Bool, n: Nat, D: ${sort}) -> Nat =>
                    match ${assumed}
                    | ${case} =>
                        let used(d: D) -> D => match ${asked} | ${inner} => d | _ => d end;
                        let _used = used;
                        1
                    | _ => 0
                    end;
                /std/print(Nat/to_str(read((_) => true, ${at}, Nat)))
                "#,
                sort,
                assumed,
                case,
                asked,
                inner,
                at
            );

            assert_eq!(run(&source), b"1", "{source}");
        }
    }
}

/// A tuple whose first member an arm's facts turn into data is read there at a place past the ones it was built with, in a function that is called: `{D, Nat, Nat}` has two fields where `D` is `True`, and `d.2` is read where `D` stands at `Type`. The run takes the arm beside it.
#[test]
fn a_member_past_the_tuple_is_read_where_no_run_comes() {
    // `g(0)` is false where `g(n)` is true, so no `n` is zero there; `g(1)` is `g(n)`, which contradicts nothing.
    for (matched, printed) in [("g(0)", b"4"), ("g(1)", b"2")] {
        let source = fill!(
            r#"
            use /std/{Nat, Bool, List, Proc, print}
            use /std/Bool/{True}
            def Sorted(b: Bool) -> Type => match b | true => Prop | false => Type end;
            def Of(b: Bool, D: Sorted(b)) -> Type => match b | true => {D, Nat, Nat} | false => Nat end;
            def read(g: (Nat) -> Bool, n: Nat, D: Sorted(g(n)), whole: Of(g(n), D)) -> Nat =>
                match g(n)
                | false => 0
                | true =>
                    let used(d: {D, Nat, Nat}) -> Nat =>
                        match ${matched} | true => 2 | false => match n | 0 => d.2 | _ + 1 => 4 end end;
                    used(whole)
                end;
            def entry() -> /std/Io({}) =>
                let k = List/length(Proc/args()!);
                print(Nat/to_str(read((x) => match x | 0 => k == 7 | _ + 1 => true end, k + 1, True, (True/qed(), 1, 2))));
            entry()
            "#,
            matched
        );

        assert_eq!(run(&source), printed, "{source}");
    }
}
