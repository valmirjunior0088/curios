//! Inserting, overriding and saturating implicit arguments, and the surplus that is rejected.

use {super::test_support::*, curios_common::fill};

#[test]
fn arguments_can_all_be_supplied_explicitly() {
    // Every implicit slot can be overridden positionally with a call-site `@` — including an inductive constructor's parameters, which are implicit by default — and the fully-supplied call compiles end-to-end.
    let source = r#"
        use /std/{Nat}
        induct Opt(A : Type) : Type
        | some(A)
        | none()
        end
        def id(@T : Type, x : T) -> T => x;
        def subject : /std/Nat = match Opt/some(@Nat, id(@Nat, 1))
        | some(value) => value
        | none() => 0
        end;
        /std/Io/pure(())
    "#;

    compile(source).unwrap();
}

#[test]
fn argument_is_inserted_and_inferred() {
    // An `@`-marked inductive parameter makes the constructor's type argument implicit, so the call site writes no holes at all.
    let source = r#"
        use /std/{Nat}
        induct Opt(A : Type) : Type
        | some(A)
        | none()
        end
        def subject : /std/Nat = match Opt/some(1)
        | some(value) => value
        | none() => 0
        end;
        /std/Io/pure(())
    "#;

    compile(source).unwrap();
}

#[test]
fn interleaved_implicit_with_partial_override() {
    // `T` is overridden positionally with `@`, `U` (interleaved after an explicit binder) is inferred from `y`.
    let source = r#"
        use /std/{Nat, Bytes}
        def second(@T : Type, x : T, @U : Type, y : U) -> U => y;
        def subject : /std/Nat = /std/Bytes/length(second(@Nat, 1, /std/Str/to_bytes("abc")));
        /std/Io/pure(())
    "#;

    compile(source).unwrap();
}

#[test]
fn a_hidden_argument_is_written_before_the_plain_one_it_precedes() {
    // One walk matches written arguments to slots: an `@`-argument is written in its run, before the plain argument that run precedes, so one written after the plain arguments has no slot left to fill.
    let at_first = r#"
        use /std/{Nat, Bytes}
        def second(@T : Type, x : T, @U : Type, y : U) -> U => y;
        def subject : /std/Nat = /std/Bytes/length(second(@Nat, 1, /std/Str/to_bytes("abc")));
        /std/Io/pure(())
    "#;
    let at_last = r#"
        use /std/{Nat, Bytes}
        def second(@T : Type, x : T, @U : Type, y : U) -> U => y;
        def subject : /std/Nat = /std/Bytes/length(second(1, /std/Str/to_bytes("abc"), @Nat));
        /std/Io/pure(())
    "#;

    compile(at_first).unwrap();

    let error = compile(at_last).unwrap_err();

    assert!(
        error.contains("this `@` member has no slot"),
        "unexpected error: {error}"
    );
}

#[test]
fn trailing_implicit_is_pinned_by_the_expected_type() {
    // The proof-argument shape: the implicit trails every explicit binder and is mentioned only in the result type, so nothing but the result-directed turnaround can pin it.
    let source = r#"
        use /std/{Nat}
        induct Opt(A : Type) : Type
        | some(A)
        | none()
        end
        def nothing(n : Nat, @T : Type) -> Opt(T) => Opt/none(@T);
        def r : Opt(Nat) = nothing(0);
        def subject : /std/Nat = match r
        | some(value) => value
        | none() => 9
        end;
        /std/Io/pure(())
    "#;

    compile(source).unwrap();
}

#[test]
fn an_all_implicit_parameter_list_takes_a_call_of_its_own() {
    // The curried `bind` shape: `(@A, @B) -> (Id(A), (A) -> Id(B)) -> Id(B)`. The hidden list is its own call — empty here, `bind(@A, @B)` in the witness — and the plain arguments are the next call's, both through a direct call and the `!` sugar (which sequences through the user's `Monad(Id)` witness).
    let source = r#"
        use /std/{Nat}
        use /std/ops/{Monad}
        induct Id(A : Type) : Type
        | wrap(A)
        end
        def bind : (@A : Type, @B : Type) -> (Id(A), (A) -> Id(B)) -> Id(B) =
            (@A, @B) => (m, f) =>
                match m
                | wrap(x) => f(x)
                end;
        satisfy Monad(Id) {
            pure(@A, x) => Id/wrap(x),
            bind(@A, @B, m, f) => bind(@A, @B)(m, f)
        }
        def subject : /std/Nat = let direct = bind()(Id/wrap(1), (x) => Id/wrap(Nat/succ(x)));
        -- The lambda body is its own region root: the `!` sequences inside
        -- it instead of hoisting into the entrypoint tail (which returns a
        -- bare `Nat`, not an `Id`). The annotation is what names the region's
        -- monad: a `!` reads it from the region's type and never infers it
        -- from the action, so an inference-position region is refused.
        let sugared_block : ({}) -> Id(Nat) =
            (_) =>
                let v = Id/wrap(3)!;
                Id/wrap(v);
        let sugared = sugared_block(());
        match sugared
        | wrap(value) =>
            match direct
            | wrap(other) => Nat/add(value, other)
            end
        end;
        /std/Io/pure(())
    "#;

    compile(source).unwrap();
}

#[test]
fn plain_arguments_do_not_pass_through_an_all_implicit_parameter_list() {
    // A call fills one parameter list: the hidden list's call takes no plain argument, so the pair meant for the next list arrives one call too early.
    let source = r#"
        use /std/{Nat}
        def pair : (@A : Type) -> (A, A) -> Nat = (@A) => (a, b) => 0;
        def subject : /std/Nat = pair(1, 2);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("written: 2\n│  `pair` takes 0 arguments"),
        "unexpected error: {error}"
    );
}

#[test]
fn uninferred_implicit_names_the_binder_and_function() {
    // Nothing mentions `T` outside the binder itself, so unification can never pin it; the report must name the hole, not a bare metavar id.
    let source = r#"
        use /std/{Nat}
        def cast(x : Nat, @T : Type) -> Nat => x;
        def subject : /std/Nat = cast(5);
        /std/Io/pure(())
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("implicit argument `T` of `cast` was not inferred"),
        "unexpected error: {error}"
    );
    // A type argument was never an obligation: the report says nothing determined it, not that nothing discharged `Type`.
    assert!(
        error.contains("no argument or expected type determined it\n│  its type: `Type`"),
        "unexpected error: {error}"
    );
}

#[test]
fn surplus_implicit_arguments_are_rejected() {
    let source = r#"
        use /std/{Nat}
        def id(@T : Type, x : T) -> T => x;
        id(@Nat, @Nat, 1)
    "#;

    let error = compile(source).unwrap_err();

    assert!(
        error.contains("this `@` member has no slot"),
        "unexpected error: {error}"
    );
}

/// A structure's literal leaves out its own parameters, each declared plain or under a mark, and every report of one left open names it and writes it as it is declared.
#[test]
fn a_structures_own_parameter_is_told_under_the_mark_it_is_declared_with() {
    for (mark, noun) in [("", "argument"), ("@", "implicit argument")] {
        for (declared, told, written) in [
            (
                "struct Ghost(${mark}A: Type): Type { n: Nat } let made = Ghost { n = 1 };",
                "the ${noun} `A` of `Ghost` was not inferred",
                "supply it explicitly, `Ghost(${mark}...)`",
            ),
            (
                "induct Odd: Prop | odd() end struct Kept(${mark}p: Odd): Type { n: Nat } let made = Kept { n = 1 };",
                "the bound `p` of `Kept` was not discharged",
                "supply it explicitly, `Kept(${mark}...)`",
            ),
            (
                "struct Taken(${mark}S: Type): Type { k: (S) -> Nat } let made = Taken { k = (t) => t.x };",
                "undetermined type",
                "or supply the ${noun} `S` of `Taken` explicitly, `Taken(${mark}...)`",
            ),
            (
                "struct Held(${mark}A: Type): Type { v: A } let made = Held { v = True/qed() };",
                "sort mismatch",
                "a proposition was given where the ${noun} `A` of `Held` takes a type",
            ),
        ] {
            let at = |text: &str| text.replace("${mark}", mark).replace("${noun}", noun);
            let error = compile(&fill!(
                r#"
                use /std/{Nat}
                use /std/Bool/{True}
                ${declared}
                /std/Io/pure(())
                "#,
                declared = at(declared)
            ))
            .unwrap_err();

            for line in [told, written] {
                assert!(error.contains(&at(line)), "{}: {error}", at(line));
            }
        }
    }
}

#[test]
fn bare_polymorphic_function_inserts_implicits_in_value_position() {
    // Passing a bare `cat : (@T, List T, List T) -> List T` where an explicit `(List Nat, List Nat) -> List Nat` is expected: the check turnaround (`insert_implicits_on_check`) inserts the implicit `@T` and eta-expands over the explicit binders, so no hand-written `(l, r) => cat(l, r)` wrapper is needed. Compiles end-to-end — the eta-expansion is an ordinary closure over a saturated call.
    let source = r#"
        use /std/{List}
        use /std/{Nat}
        def cat(@T : Type, a : List(T), b : List(T)) -> List(T) => [..a, ..b];
        def pairwise(f : (List(Nat), List(Nat)) -> List(Nat), a : List(Nat)) -> List(Nat) =>
            f(a, a);
        def result : List(Nat) = pairwise(cat, [1]);
        /std/print(/std/Nat/to_str(List/length(result)))
    "#;

    assert!(compile(source).is_ok());
}

#[test]
fn polymorphic_value_assignment_keeps_its_implicit() {
    // The guard arm: when the *expected* type also leads with an implicit binder, implicit-eta must not fire — the polymorphic function is assigned as-is, implicit intact, and stays applicable at a chosen instance. Without the expected-not-implicit gate this would wrongly eta-expand and fail to convert against the implicit-leading annotation.
    let source = r#"
        use /std/{List}
        use /std/{Nat}
        def cat(@T : Type, a : List(T), b : List(T)) -> List(T) => [..a, ..b];
        def g : (@T : Type, List(T), List(T)) -> List(T) = cat;
        def result : List(Nat) = g(@Nat, [1], [2]);
        /std/print(/std/Nat/to_str(List/length(result)))
    "#;

    assert!(compile(source).is_ok());
}
