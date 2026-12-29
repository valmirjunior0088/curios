//! A loop's place: usable in a program, and named in a type or a proof, where it stays folded; a type's own loops diagnosed rather than aborted.

use {super::test_support::*, crate::test_support::*, curios_common::fill, curios_elab::Error};

// The route no analysis of *value*-level partiality can see. The exploit has no value-level `rec`, no `exit`, and no negative occurrence in any declaration: a lambda, a constructor application, and one application. The knot is tied entirely by `rec Bad : Type`, which `decide_polarities` never looks at, because a `rec` is neither an `induct` nor a `struct`. The control's alias is `Sink({})`, which ties nothing, and `delta` refutes a unit with it.
#[test]
fn a_type_level_rec_cannot_tie_the_negative_knot() {
    control(
        r#"
        induct Sink(A : Type) : pub Type
        | sink(f : (A) -> /std/Bool/False)
        end

        def Bad : Type = Sink({});

        def delta(x : Bad) -> /std/Bool/False =>
            match x
            | sink(g) => g(())
            end;

        let boom = delta;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Sink({});", "Sink(Bad);"),
        ("g(())", "g(x)"),
        (
            "let boom = delta;",
            "def boom : /std/Bool/False = delta(Sink/sink(delta));",
        ),
    ])
    .by_elaborator_in("/Bad", |error| {
        matches!(error, curios_elab::Error::EvaluationCycle { .. })
    });
}

// The knot tied through a value that holds a type, `P.0` being `Sink(P.0)` as `P` would unfold: `P` does not descend, so it unfolds nowhere, and `P.0` is a type nothing is known of, which no match takes apart. The control's projection is `Sink({})`, which ties nothing.
#[test]
fn a_type_a_value_holds_of_itself_ties_no_knot() {
    control(
        r#"
        induct Sink(A : Type) : pub Type
        | sink(f : (A) -> /std/Bool/False)
        end

        def P : {Type, /std/Nat} = (Sink({}), 0);

        def delta(x : P.0) -> /std/Bool/False =>
            match x
            | sink(g) => g(())
            end;

        let boom = delta;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("(Sink({}), 0)", "(Sink(P.0), 0)"),
        ("g(())", "g(x)"),
        (
            "let boom = delta;",
            "def boom : /std/Bool/False = delta(Sink/sink(delta));",
        ),
    ])
    .by_elaborator_in("/delta", |error| {
        matches!(error, curios_elab::Error::NotAInductType { .. })
    })
    .stopping(|stopped| stopped.definition == global("/P"));
}

// A total type-level function applied to a partial value ties no knot. Nothing here is a partial type former: `Shape` is structurally recursive and total, and `inf` an ordinary partial function into an ordinary data type, `Unfounded`, which no checker unfolds. So `Shape(inf(()))` is a stuck application and never `Sink(Shape(inf(())))`, and the match `delta` would take apart finds no family to take it apart as. The control applies `Shape` to a total value.
#[test]
fn a_total_type_function_applied_to_a_partial_value_ties_no_knot() {
    control(
        r#"
        induct Sink(A : Type) : pub Type
        | sink(f : (A) -> /std/Bool/False)
        end

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        def Shape(f : F) -> Type =>
            match f
            | stop() => {}
            | more(rest) => Sink(Shape(rest))
            end;

        def inf(u : {}) -> F => F/more(inf(u));

        def delta(x : Shape(F/more(F/stop()))) -> /std/Bool/False =>
            match x
            | sink(g) => g(())
            end;

        let boom = delta;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("Shape(F/more(F/stop()))", "Shape(inf(()))"),
        ("g(())", "g(x)"),
        (
            "let boom = delta;",
            "def boom : /std/Bool/False = delta(Sink/sink(delta));",
        ),
    ])
    .by_elaborator_in("/delta", |error| {
        matches!(error, curios_elab::Error::NotAInductType { .. })
    })
    .stopping(|stopped| stopped.definition == global("/inf") && stopped.through.is_none());
}

// A shape that would abort the compiler rather than reject the program: reducing `Bad` rebuilds an arrow whose domain is `Bad`, so elaborating the first *use* would overflow the stack long before any whole-module gate could run. This is what the check made where a recursion is elaborated exists for, and the only claim it makes is that the compiler answers instead of dying. The control's arrow is out of the unit.
#[test]
fn a_type_level_rec_through_an_arrow_is_diagnosed_not_aborted() {
    control(
        r#"
        def Bad : Prop = ({}) -> /std/Bool/False;

        def delta(x : Bad) -> /std/Bool/False => x(());

        let boom = delta;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("({}) -> /std/Bool/False;", "(Bad) -> /std/Bool/False;"),
        ("x(());", "x(x);"),
        (
            "let boom = delta;",
            "def boom : /std/Bool/False = delta(delta);",
        ),
    ])
    .by_elaborator_in("/Bad", |error| {
        matches!(error, curios_elab::Error::EvaluationCycle { .. })
    });
}

// General recursion is untouched wherever erasure keeps it. `collatz` cannot pass any size-change checker — it recurses on a computed quotient, and whether it terminates at all is an open problem — and it runs anyway, because its result is a `Nat` the program actually consumes.
#[test]
fn a_partial_definition_stays_usable_in_a_program() {
    let source = r#"
        use /std/{Nat}

        def collatz(n : Nat, steps : Nat) -> Nat =>
            match
            | n <= 1 => steps
            | n % 2 == 0 => collatz(n / 2, steps + 1)
            | _ => collatz(3 * n + 1, steps + 1)
            end;

        /std/print(Nat/to_str(collatz(6, 0)))
        "#;
    assert_eq!(run(source), b"8");
}

// A type-level loop that is not productive stays folded and spends nothing. `Shape` is total, descending structurally on `F`, and `inf` an `Unfounded` function no checker unfolds, so `Shape(inf(()))` is a stuck application at once: `here`'s signature forms, and the call that hands it a `Nat` is refused as a mismatch naming `inf`, where an unfolding `inf` would spin until the budget was spent. The control applies `Shape` to a total value.
#[test]
fn a_non_productive_type_level_loop_stays_folded_not_exhausted() {
    control(
        r#"
        use /std/{Nat}

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        def Shape(f : F) -> Type =>
            match f
            | stop() => Nat
            | more(rest) => Shape(rest)
            end;

        def inf(u : {}) -> F => F/more(inf(u));

        def here(x : Shape(F/stop())) -> Nat => 0;

        /std/print(Nat/to_str(here(7)))
        "#,
        b"0",
    )
    .refused(&[("here(x : Shape(F/stop()))", "here(x : Shape(inf(())))")])
    .by_elaborator_in("entry", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    })
    .stopping(|stopped| stopped.definition == global("/inf") && stopped.through.is_none());
}

// A struct *field* is a type elaboration forces, and a type-level loop written there is no fault, the two fixtures below being its two halves. A productive field forms a structure nothing builds a value of, and the program runs, `Shape(inf(()))` with `inf` withheld being a stuck application; it runs with `inf` unfolding too, so the fold is not what this half rests on.
#[test]
fn a_productive_type_level_loop_in_a_struct_field_stays_folded() {
    let source = r#"
        induct Sink(A : Type) : pub Type
        | sink(f : (A) -> /std/Bool/False)
        end

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        def Shape(f : F) -> Type =>
            match f
            | stop() => {}
            | more(rest) => Sink(Shape(rest))
            end;

        def inf(u : {}) -> F => F/more(inf(u));

        struct Trap : pub Type { x : Shape(inf(())) }

        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The non-productive half: a field at `Shape(inf(()))` forms, and the projection that reads it where a `Nat` is wanted is refused as a mismatch naming `inf`, which an unfolding `inf` would have spent the budget on instead. The control applies `Shape` to a total value, which must keep working in a field: it runs, so the field type really did reduce to `Nat`.
#[test]
fn a_non_productive_type_level_loop_in_a_struct_field_stays_folded_too() {
    control(
        r#"
        use /std/{Nat}

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        def Shape(f : F) -> Type =>
            match f
            | stop() => Nat
            | more(rest) => Shape(rest)
            end;

        def inf(u : {}) -> F => F/more(inf(u));

        struct Holder : pub Type { x : Shape(F/more(F/stop())) }

        def take(h : Holder) -> Nat => h.x;

        /std/print(Nat/to_str(take(Holder { x = 7 })))
        "#,
        b"7",
    )
    .refused(&[("{ x : Shape(F/more(F/stop())) }", "{ x : Shape(inf(())) }")])
    .by_elaborator_in("/take", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    })
    .stopping(|stopped| stopped.definition == global("/inf") && stopped.through.is_none());
}

// A prelude shape the design is keyed to, exercised through the replay path rather than the prelude build: `Fmt/print`'s result type is `format_type_with(parse(s))`, a type-level `rec` over a parsed format. The other, recursion that descends on *either* of two lists depending on the arm — a shape only match refinement can see — is `/std/List/sort_by`'s `merge`, which the prelude's own build exercises.
#[test]
fn the_prelude_shapes_a_user_program_leans_on_still_elaborate() {
    let source = r#"
        use /std/{Nat, Fmt}

        Fmt/print("%-%")(Nat/to_str(99999999 + 1))(3)
        "#;
    assert_eq!(run(source), b"100000000-3");
}

// The size order at a type-level recursion: `Bad` recurses on `g(0)`, what the function a datum holds answers, which is below the datum, so `Bad` unfolds and `()` is a value of it at a tree of one step. General recursion may build an `F` that hands itself back, `def loop : (Nat) -> F = (n) => F/c(loop)`, and `Bad` of one stands at `Bad(loop(0))`, since `loop` unfolds for no checker. The loop rebuilds the case around the function it holds.
#[test]
fn a_type_recurses_down_what_a_datums_function_answers() {
    control(
        r#"
        use /std/{Nat}

        induct F : pub Type
        | c(g : (Nat) -> F)
        | z()
        end

        def Bad(x : F) -> Type =>
            match x
            | c(g) => Bad(g(0))
            | z() => {}
            end;

        def loop(n : Nat) -> F => F/c(loop);

        def held : Bad(F/c((_) => F/z())) = ();

        /std/print("ok")
        "#,
        b"ok",
    )
    .loops(
        "/Bad",
        &[
            ("Bad(g(0))", "Bad(F/c(g))"),
            ("def held : Bad(F/c((_) => F/z())) = ();", ""),
        ],
    )
    .refused(&[("held : Bad(F/c((_) => F/z()))", "held : Bad(F/c(loop))")])
    .by_elaborator_in("/held", |error| {
        matches!(error, Error::NotATupleType { .. })
    });
}

// The fold across the unit boundary: a definition the prelude's walk filed `Unfounded` is withheld in every unit that mounts it, read off the archived record alone. `Json/decode` reaches such a parser, `/std/Json/decode/value`, so `Bad("1")`, which would be `Nat` were the parser unfolded, since `"1"` parses, stands as written, and `0` is no value of it; a unit that read the archive's parser by its body would accept the call. The refusal names the parser through `Bad`, the name its side stands on as written. The control computes through `Option/to_result`, which the prelude's walk found total.
#[test]
fn a_partial_prelude_definition_stays_folded_in_a_user_unit() {
    control(
        r#"
        use /std/{Nat, Json, Str, Option}

        def Bad(s : Str) -> Type =>
            match Option/to_result(Option/some(s), 0)
            | success(_) => Nat
            | failure(_) => {}
            end;

        def held(s : Str, x : Bad(s)) -> Nat => 0;

        /std/print(Nat/to_str(held("1", 0)))
        "#,
        b"0",
    )
    .refused(&[("Option/to_result(Option/some(s), 0)", "Json/decode(s)")])
    .by_elaborator_in("entry", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    })
    .stopping(|stopped| {
        stopped.definition == global("/std/Json/decode/value")
            && stopped.through == Some(global("/Bad"))
    });
}

// The positions a program writes a proof at, each reading one of `False` off a loop: a `let` at a proposition, a structure's field, a case's payload, an implicit argument and a witness's method. None is refused where it stands: the loop answers a type of which no value is found, and is refused where it is declared. `curios_cert`'s `recheck::proposition_tests` puts the same positions to the certifier under this name, with the ones only Curios/Core writes. The control states each position at `True` through `Claim`, its definition answering at once.
#[test]
fn a_proof_of_a_falsehood_read_off_a_loop_is_refused_at_the_loop_wherever_it_stands() {
    control(
        r#"
        use /std/{Nat, Bool}
        use /std/Bool/{True, False, Holds}

        def Claim : Prop = True;

        struct Box: Type { p: Claim }
        induct Wit: Type | w(p: Claim) end
        concept Lawful(A: Type): Type { op(A) -> A, law(x: A) -> Claim }

        def spin(u: {}) -> Box => Box { p = True/qed() };
        def take(@_: Claim) -> Nat => 0;

        pub def in_a_let: Nat = let _: Claim = spin(()).p; 0;
        pub def in_a_field: Box = Box { p = spin(()).p };
        pub def in_a_payload: Wit = Wit/w(spin(()).p);
        pub def in_an_implicit: Nat = take(@spin(()).p);
        satisfy Lawful(Nat) { op(x) => x, law(_) => spin(()).p }

        /std/print(Nat/to_str(in_a_let + in_an_implicit))
        "#,
        b"0",
    )
    .refused(&[
        ("def Claim : Prop = True;", "def Claim : Prop = False;"),
        (
            "def spin(u: {}) -> Box => Box { p = True/qed() };",
            "def spin(u: {}) -> Box => spin(u);",
        ),
    ])
    .for_no_value("/spin");
}

// A match on data is taken by its scrutinee's value, a match reading nothing of its scrutinee being one that states the proposition it eliminates, so an arm its indices rule out, which the certifier types none of, is reached by no reduction over a call that never returns: the type and the proof that would read it are refused, while the elaborator types the arm a reader wrote. `curios_cert`'s `recheck::closed_computation_tests` puts the module to the certifier under this name. The control's call returns the case the arm names.
#[test]
fn a_ruled_out_arm_of_a_closed_match_on_data_is_reached_by_no_reduction() {
    let refusals = control(
        r#"
        use /std/{Nat}
        use /std/Bool/{True}

        induct F: (n: Nat) -> Type
        | c(): (0)
        end

        pub def loop(u: {}, x: F(0)) -> F(0) => F/c();

        pub def T(x: F(0)) -> Prop => match loop((), x) | c() => True end;
        pub def typed(x: F(0)) -> T(x) => True/qed();
        pub def forged(x: F(0)) -> True => match loop((), x) | c() => True/qed() end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[
        ("use /std/Bool/{True}", "use /std/Bool/{True, False}"),
        (
            "loop(u: {}, x: F(0)) -> F(0) => F/c();",
            "loop(u: {}, x: F(1)) -> F(1) => loop(u, x);",
        ),
        ("T(x: F(0))", "T(x: F(1))"),
        ("typed(x: F(0))", "typed(x: F(1))"),
        ("forged(x: F(0)) -> True", "forged(x: F(1)) -> False"),
    ]);

    // `T` forms, a type naming a loop its own declaration does not write; `typed` and `forged` are refused, neither type reducing past `loop`.
    for at in ["/typed", "/forged"] {
        refusals.by_elaborator_in(at, |error| {
            matches!(error, curios_elab::Error::TypeMismatch { .. })
        });
    }
}

// A family's index type naming a loop forms, the loop withheld: `F`'s index is typed `Eq()(spin(0), 0)` in the refusal, which stands as written, `spin` never descending, so `f`'s target `Eq/refl()` is no proof of it and is refused as a mismatch naming `spin`. The control types the index at `fine(0)`, which answers.
#[test]
fn a_family_whose_index_type_names_a_loop_stays_folded() {
    control(
        r#"
        use /std/{Nat, Eq}

        def fine(n: Nat) -> Nat => n;
        def spin(n: Nat) -> Nat => spin(n);

        induct F: (p: Eq()(fine(0), 0)) -> Type
        | f(): (Eq/refl())
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Eq()(fine(0), 0)", "Eq()(spin(0), 0)")])
    .by_elaborator_in("/F", |error| {
        matches!(error, curios_elab::Error::TypeMismatch { .. })
    })
    .stopping(|stopped| stopped.definition == global("/spin") && stopped.through.is_none());
}

// A proof standing as a match's scrutinee may name a loop: `spin` is `Unfounded`, so it is defined with no value, and the index unification the match asks of `Eq()(spin(0), spin(0))` reads `spin(0)` as it stands, spending no budget on it. Nothing computes the proof, so the program answers. The control's lemma stands at a value that terminates.
#[test]
fn a_proof_scrutinee_naming_a_loop_is_accepted() {
    control(
        r#"
        use /std/{Nat, Eq}

        def fine(n: Nat) -> Nat => n;
        def spin(n: Nat) -> Nat => spin(n);

        def lemma(@n: Nat) -> Eq()(n, n) => Eq/refl();

        def v() -> Nat => match lemma(@fine(0)) | refl() => 0 end;

        /std/print(Nat/to_str(v()))
        "#,
        b"0",
    )
    .edited(&[("lemma(@fine(0))", "lemma(@spin(0))")], b"0");
}

// A type may name a loop it never applies: a finished declaration whose recursion does not descend unfolds to nothing in either checker, so a type naming it reaches nothing that loops. `spin` is such a declaration, and so is the witness `Joint` resolves to for a pair of actions, whose method runs `Io/both`: a parameter type counting a list `spin` is mapped over, a pair's answers read through the witness's `Answers`, and a list of actions `spin` is mapped over counted through a function's result type, each formerly refused as a type reaching what is not shown to end, are accepted, and run.
#[test]
fn a_type_naming_a_loop_it_never_applies_is_accepted() {
    let preamble = r#"
        use /std/{Nat, List, Io}

        def spin(n: Nat) -> Io(Nat) => Io/bind(Io/yield(), (()) => spin(n));
    "#;
    for program in [
        r#"
        def take(v: List/Sized(Io(Nat), List/length(List/map([1, 2, 3], spin)))) -> Nat => List/length(v.list);

        /std/print(Nat/to_str(take(List/Sized/of(List/map([1, 2, 3], spin)))))
        "#,
        r#"
        concept Joint(T: Type): Type {
            Answers: Type,
            run(T) -> Io(Answers),
        }

        satisfy (@A: Type, @B: Type) -> Joint({Io(A), Io(B)}) {
            Answers = {A, B},
            run(t) => Io/both(t.0, t.1),
        }

        def all_of(@T: Type, use Joint(T), actions: T) -> Io(Joint/Answers(@T)) =>
            Joint/run(actions);

        def main() -> Io({}) =>
            let (a, b) = all_of((Io/pure(1), Io/pure(2)))!;
            /std/print(Nat/to_str(a + b));

        main()
        "#,
        r#"
        def all_counted(@A: Type, actions: List(Io(A))) -> Io(List/Sized(A, List/length(actions))) =>
            match actions
            | [] => Io/pure(List/Sized/nil())
            | [a, ..more] =>
                let x = a!;
                let rest = all_counted(more)!;
                Io/pure(List/Sized/cons(x, rest))
            end;

        def counted() -> Nat => List/length(List/Sized/of(List/map([1, 2, 3], spin)).list);

        def main() -> Io(Nat) =>
            let answers = all_counted(List/map([4, 5, 6], (n: Nat) => Io/pure(n)))!;
            Io/pure(List/length(answers.list) + counted());

        /std/print(Nat/to_str(main()!))
        "#,
    ] {
        let source = fill!("${preamble}${program}", preamble, program);
        assert!(!run(&source).is_empty(), "{source}");
    }
}

// A type naming a loop is no fault once the loop is withheld, so what keeps a family from holding itself negatively behind one is positivity alone: `G` matches on a value of `F(0)`, which `loop` would be, and `B` holds itself as `G`'s second argument left of an arrow. `G(loop(()), B)` unfolds to a match stuck on `loop`, and positivity reads a stuck match as every arm it could reduce to, so `B`, which the arm puts left of the arrow, is refused. `curios-cert`'s `recheck::positivity_tests` puts the same declarations to the certifier under this name. Rename both or neither. The control hands `G` a type that is not `B`.
#[test]
fn a_family_behind_a_stuck_loop_is_held_to_positivity() {
    control(
        r#"
        use /std/{Nat}
        use /std/Bool/{False}

        induct F: (n: Nat) -> Type
        | c(): (0)
        end

        def loop(u: {}) -> F(0) => loop(u);

        def G(x: F(0), A: Type) -> Type => match x | c() => A end;

        induct B: Type
        | mk(f: (G(loop(()), Nat)) -> False)
        end

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("G(loop(()), Nat)", "G(loop(()), B)")])
    .by_elaborator_in("/B", |error| {
        matches!(error, curios_elab::Error::NotStrictlyPositive { .. })
    });
}

// A type may name a loop, and so may a proof standing in it: `T`'s body is a type, and the scrutinee of its match is a proof, `lemma` instantiated at `spin(0)`, which fires as any closed proof does, `T` being `True`. The control instantiates `lemma` at a value that terminates.
#[test]
fn a_proof_standing_in_a_type_may_name_a_loop() {
    control(
        r#"
        use /std/{Nat, Eq}
        use /std/Bool/{True}

        def fine(n: Nat) -> Nat => n;
        def spin(n: Nat) -> Nat => spin(n);

        def lemma(@n: Nat) -> Eq()(n, n) => Eq/refl();

        def T: Prop = match lemma(@fine(0)) | refl() => True end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .edited(&[("lemma(@fine(0))", "lemma(@spin(0))")], b"ok");
}

// A family indexing a payload by a type-level function and instantiated at a loop ties no knot: `Trap(inf(()))`'s payload is `Shape(inf(()))`, a stuck application with `inf` withheld, so the match `delta` would take it apart by finds no family. `curios-cert`'s `recheck::elimination_tests` puts the same family to the certifier under this name, at a value that reads itself, which erasure refuses and Core text can hold. Rename both or neither. The control instantiates `Trap` at a value that terminates, whose payload is `Sink({})`.
#[test]
fn a_family_instantiated_at_a_loop_ties_no_knot() {
    control(
        r#"
        induct Sink(A : Type) : pub Type
        | sink(f : (A) -> /std/Bool/False)
        end

        induct F : pub Type
        | stop()
        | more(rest : F)
        end

        def Shape(f : F) -> Type =>
            match f
            | stop() => {}
            | more(rest) => Sink(Shape(rest))
            end;

        def inf(u : {}) -> F => F/more(inf(u));

        induct Trap(f : F) : pub Type
        | mk(x : Shape(f))
        end

        def delta(t : Trap(F/more(F/stop()))) -> /std/Bool/False =>
            match t
            | mk(x) => match x | sink(g) => g(()) end
            end;

        /std/print("ok")
        "#,
        b"ok",
    )
    .refused(&[("Trap(F/more(F/stop()))", "Trap(inf(()))")])
    .by_elaborator_in("/delta", |error| {
        matches!(error, curios_elab::Error::NotAInductType { .. })
    });
}

// A loop carried into a type stays folded there, whatever carried it: an argument, a `let` or a record's field. Each control holds the loop to itself, which needs no unfolding; each refusal holds it to its own successor, which one unfolding makes of it and which no number is.
#[test]
fn a_loop_carried_into_a_type_stays_folded() {
    let carried = control(
        r#"
        use /std/{Str, print}

        induct N: Type
        | z()
        | s(n: N)
        end

        induct Same(f: (u: N) -> N): ((u: N) -> N) -> Type
        | same(): (f)
        end

        struct Box: Type { f: (u: N) -> N }

        def handed(f: (u: N) -> N, _: Same(f)((u) => f(u))) -> Str => "a";
        def bound_to(f: (u: N) -> N, _: Same(f)((v) => f(v))) -> Str => "b";
        def held(b: Box, _: Same(b.f)((u) => (b.f)(u))) -> Str => "c";

        def grow(n: N) -> N => N/s(grow(n));

        def argument: Str = handed((u) => grow(u), Same/same());
        def bound: Str =
            let loop = (u: N) => grow(u);
            bound_to(loop, Same/same());
        def field: Str = held(Box { f = (u) => grow(u) }, Same/same());

        print(Str/concat(argument, Str/concat(bound, field)))
        "#,
        b"abc",
    );

    for (at, held, to_its_successor) in [
        ("/argument", "(u) => f(u)))", "(u) => N/s(f(u))))"),
        ("/bound", "(v) => f(v)))", "(v) => N/s(f(v))))"),
        ("/field", "(u) => (b.f)(u)))", "(u) => N/s((b.f)(u))))"),
    ] {
        carried
            .refused(&[(held, to_its_successor)])
            .by_elaborator_in(at, |error| {
                matches!(error, curios_elab::Error::TypeMismatch { .. })
            });
    }
}
