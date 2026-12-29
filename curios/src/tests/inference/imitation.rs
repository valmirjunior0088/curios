//! An application of a metavariable against a type former's node: the function it stands for is taken where the term that awaits it completes.
//!
//! `M(A)` against `Two(Nat, Bool)` holds at `M := (x) => Two(Nat, x)`, the imitation, and at `(x) => Two(x, Bool)` as well: one function among several, so conversion leaves the pair parked, and the call takes the imitation only once it has read every argument, where nothing else stated the function and every such pair gives it the same. Each program that compiles is run, so the certifier has judged what the elaborator admitted.

use {crate::test_support::*, curios_common::fill};

/// `body` over the declarations these programs share, its last line the text printed.
fn program(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, Str, Option, print}
        use /std/ops/{Monad}
        struct Two(A: Type, B: Type): pub Type { a: A, b: B }
        struct Holder(M: (Type) -> Type): pub Type { n: Nat }
        def h: Holder((X: Type) => Two(X, Bool)) = Holder { n = 7 };
        def x: Two(Nat, Bool) = Two { a = 1, b = true };
        def y: Two(Nat, Nat) = Two { a = 1, b = 2 };
        def z: Two(Bool, Bool) = Two { a = true, b = true };
        def and(s: Str, t: Str) -> Str => Str/concat(s, Str/concat(" ", t));
        ${body}
        "#,
        body
    )
}

// An argument whose type states the function gives it, whichever side of it the application is declared on, and the function it states is not the imitation: `M(A)` against `Two(Nat, Bool)` waits, and is read at `M := (X) => Two(X, Bool)`. So do two parts of one expected type, which no call stands around.
#[test]
fn a_function_an_argument_states_is_not_taken_from_an_imitation() {
    let source = program(
        r#"
        def first(@M: (Type) -> Type, @A: Type, x: M(A), w: Holder(M)) -> Nat => w.n;
        def second(@M: (Type) -> Type, @A: Type, w: Holder(M), x: M(A)) -> Nat => w.n;
        def before(@M: (Type) -> Type, p: Two(M(Nat), Holder(M))) -> Nat => p.b.n;
        def after(@M: (Type) -> Type, p: Two(Holder(M), M(Nat))) -> Nat => p.a.n;
        def one: (Two(Two(Nat, Bool), Holder((X: Type) => Two(X, Bool)))) -> Nat = before;
        def other: (Two(Holder((X: Type) => Two(X, Bool)), Two(Nat, Bool))) -> Nat = after;
        print(Str/join([
            Nat/to_str(first(x, h)),
            Nat/to_str(second(h, x)),
            Nat/to_str(one(Two { a = x, b = h })),
            Nat/to_str(other(Two { a = h, b = x })),
        ], " "))
        "#,
    );

    assert_eq!(run(&source), b"7 7 7 7");
}

// Where nothing else states the function, the call takes the imitation once it has read its arguments, ahead of a lambda with a domain left open: the imitation is what types the lambda's parameter, which its body projects.
#[test]
fn a_function_only_an_imitation_gives_is_taken_where_the_call_completes() {
    let source = program(
        r#"
        def lone(@M: (Type) -> Type, @A: Type, x: M(A), f: (M(A)) -> M(Bool)) -> M(Bool) => f(x);
        let r = lone(x, (p) => Two { a = p.a + 1, b = p.b });
        print(Nat/to_str(r.a))
        "#,
    );

    assert_eq!(run(&source), b"2");
}

// A generic value's empty call where its type is declared: the call's turnaround imitates nothing, so its application waits for the item, which completes as a term does, before its levels close, in a declaration and inside a body alike.
#[test]
fn an_empty_call_is_imitated_where_its_item_completes() {
    let source = program(
        r#"
        def five(@M: (Type) -> Type, use Monad(M)) -> M(Nat) => Monad/pure(5);
        def declared: Option(Nat) = five();
        def inside(n: Nat) -> Nat =>
            let local: Option(Nat) = five();
            Option/unwrap_or(local, n);
        print(and(Nat/to_str(Option/unwrap_or(declared, 0)), Nat/to_str(inside(0))))
        "#,
    );

    assert_eq!(run(&source), b"5 5");
}

// An imitation pairs the application's arguments with the node's, and a pair that stands between two open types waits, conversion solving neither to the other. The imitation is kept: it is the key the slot's witness is found by, which gives the type the pair waited for, and a later line gives it where no slot does.
#[test]
fn an_imitation_is_kept_where_its_arguments_still_wait() {
    let source = program(
        r#"
        struct Fn(S: Type, T: Type): pub Type { run: (S) -> T }
        def same(@S: Type) -> Fn(S, S) => Fn { run = (s) => s };
        concept Starts(M: (Type) -> Type): pub Type {
            start(@A: Type, M(A)) -> Nat,
        }
        satisfy Starts((T: Type) => Fn(Nat, T)) {
            start(f) => 3,
        }
        def keep(@M: (Type) -> Type, @A: Type, f: M(A)) -> M(A) => f;
        let kept = keep(same());
        print(and(Nat/to_str(Starts/start(same())), Nat/to_str(kept.run(4))))
        "#,
    );

    assert_eq!(run(&source), b"3 4");
}

// Two arguments whose imitations give the implicit one function agree, and the implicit written says which of two is meant where they would not.
#[test]
fn two_imitations_that_give_an_implicit_one_function_agree() {
    let source = program(
        r#"
        def both(@M: (Type) -> Type, @A: Type, @B: Type, x: M(A), y: M(B)) -> Nat => 3;
        print(Str/join([
            Nat/to_str(both(x, y)),
            Nat/to_str(both(y, x)),
            Nat/to_str(both(@(X: Type) => Two(X, Bool), x, z)),
        ], " "))
        "#,
    );

    assert_eq!(run(&source), b"3 3 3");
}

// Two that give it two functions refuse the call, in either order of the arguments, naming the implicit and both: `(X) => Two(X, Bool)` answers both arguments where neither imitation does, so taking either would be taking the order the arguments were written in.
#[test]
fn two_imitations_that_give_an_implicit_two_functions_refuse_the_call() {
    for (arguments, one, another) in [("x, z", "Nat", "Bool"), ("z, x", "Bool", "Nat")] {
        let report = error(&program(&format!(
            r#"
            def both(@M: (Type) -> Type, @A: Type, @B: Type, x: M(A), y: M(B)) -> Nat => 3;
            print(Nat/to_str(both({arguments})))
            "#
        )));

        assert!(
            report.contains("two types each give the implicit argument `M` of `both` a value, and the values differ")
                && report.contains(&format!("one: `(B) => Two({one}, B)`"))
                && report.contains(&format!("another: `(B) => Two({another}, B)`")),
            "unexpected report for `both({arguments})`:\n{report}"
        );
    }
}

/// `body` over two families that are each a monad by a witness of its own, one whose value comes first and one whose value comes last, with an action of each: whatever is written of the one reads as it does of the other.
fn families(body: &str) -> String {
    fill!(
        r#"
        use /std/{Nat, Bool, List, print}
        use /std/ops/{Monad}
        struct Back(A: Type, S: Type): pub Type { A }
        satisfy (@S: Type) -> Monad((A: Type) => Back(A, S)) {
            pure(a) => Back { a },
            bind(m, next) => Back { next(m.0).0 },
        }
        struct Fwd(S: Type, A: Type): pub Type { A }
        satisfy (@S: Type) -> Monad((A: Type) => Fwd(S, A)) {
            pure(a) => Fwd { a },
            bind(m, next) => Fwd { next(m.0).0 },
        }
        def back() -> Back(Nat, Bool) => Back { 1 };
        def fwd() -> Fwd(Bool, Nat) => Fwd { 1 };
        ${body}
        "#,
        body
    )
}

/// The type an action of each of [`families`]' two has, beside the action.
const FAMILIES: [(&str, &str); 2] = [("Back(Nat, Bool)", "back()"), ("Fwd(Bool, Nat)", "fwd()")];

// The witness a goal awaits states which argument of the family is the value, so a call generic over a type function, a method with nothing but its expected type to go by and a `!` are each accepted wherever the value stands. A premise written after the argument that mentions its function is read as one written before it is: the application waits for the call, which has read both by then.
#[test]
fn a_function_the_awaited_witness_states_is_taken_wherever_the_value_stands() {
    for (family, action) in FAMILIES {
        let source = families(&fill!(
            r#"
            def before(@M: (Type) -> Type, use Monad(M), m: M(Nat)) -> M(Nat) => m;
            def after(@M: (Type) -> Type, m: M(Nat), use Monad(M)) -> M(Nat) => m;
            def lone() -> ${family} => Monad/pure(1);
            def region() -> ${family} =>
                let one = before(${action})!;
                let two = after(${action})!;
                let three = lone()!;
                Monad/pure(one + two + three);
            print(Nat/to_str(region().0))
            "#,
            family,
            action
        ));

        assert_eq!(run(&source), b"3", "{family}");
    }
}

// With no concept asked of the function nothing states it, and it is a guess still: the last argument is taken for the value, which refuses the family whose value comes first. The call answers a number, so what is refused is the guess and no reading of its result.
#[test]
fn a_function_no_goal_asks_about_is_guessed_at_the_last_argument() {
    let source = |action: &str| {
        families(&fill!(
            r#"
            def plain(@M: (Type) -> Type, m: M(Nat)) -> Nat => 1;
            print(Nat/to_str(plain(${action})))
            "#,
            action
        ))
    };

    assert_eq!(run(&source("fwd()")), b"1");
    let report = error(&source("back()"));
    assert!(
        report.contains("the implicit argument `M` of `plain`"),
        "{report}"
    );
}

/// `body` over a conversion out of a family whose value comes first, `superclass` among the members of its concept.
fn converting(superclass: &str, body: &str) -> String {
    families(&fill!(
        r#"
        concept Held(F: (Type) -> Type): pub Type { count(@A: Type, F(A)) -> Nat }
        satisfy (@S: Type) -> Held((A: Type) => Back(A, S)) { count(@_, _b) => 1 }
        satisfy (@S: Type) -> Held((A: Type) => Fwd(S, A)) { count(@_, _f) => 1 }
        concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type {
            ${superclass}
            to(@A: Type, F(A)) -> G(A),
        }
        satisfy (@S: Type) -> Hom((A: Type) => Back(A, S), List) { to(@_, b) => [b.0] }
        satisfy (@S: Type) -> Hom((A: Type) => Fwd(S, A), /std/Option) {
            to(@_, f) => /std/Option/some(f.0),
        }
        def read() -> Nat => ${body}
        print(Nat/to_str(read()))
        "#,
        superclass,
        body
    ))
}

// A function guessed for want of anything that states it is told where the guess is what refuses the goal, with the two ways to state it, and each of them is accepted.
#[test]
fn a_guess_that_refuses_a_goal_is_told_with_what_would_state_it() {
    // Told alike where no local stands and where one does.
    for body in [
        "let r = Hom/to(back()); List/length(r);",
        "let b = back(); let r = Hom/to(b); List/length(r);",
    ] {
        let report = error(&converting("", body));
        assert!(
            report.contains(concat!(
                "│  `F` was taken as `(S) => Back(Nat, S)`\n",
                "│  nothing in this statement says which argument is the value\n",
                "│  so the last one was taken\n",
                "│  give `r` a type to say it\n",
                "│  or have `Hom` ask for a witness over `F` alone\n",
            )),
            "{body}: {report}"
        );
    }

    let typed = converting("", "let r: List(Nat) = Hom/to(back()); List/length(r);");
    assert_eq!(run(&typed), b"1");
    let asked = converting("use Held(F),", "let r = Hom/to(back()); List/length(r);");
    assert_eq!(run(&asked), b"1");
}

// Where no witness answers the goal at another function, saying the function would mend nothing, and the report tells of no guess: none stands between the two families, whether the guess is wrong, as at a `Back`, or right, as at a `Fwd`.
#[test]
fn a_guess_no_other_function_would_mend_is_not_told() {
    for body in [
        "let r = Hom/to(back()); match r | /std/Option/some(_) => 1 | /std/Option/none() => 0 end;",
        "let r = Hom/to(fwd()); List/length(r);",
    ] {
        let report = error(&converting("", body));
        assert!(!report.contains("was taken as"), "{report}");
    }
}

// A concept over two functions states both at the types the two are given, wherever the value stands in either: neither is guessed where an argument gives the other, one the concept applies beneath a binder included, and which argument is written first decides nothing. A premise that fits the one and not what the other is given is passed over.
#[test]
fn a_concept_over_two_functions_states_both_at_the_types_they_are_given() {
    let source = |body: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            satisfy (@S: Type) -> Hom((A: Type) => Back(A, S), List) { name = 1 }
            satisfy (@S: Type) -> Hom(List, (A: Type) => Back(A, S)) { name = 2 }
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Back(A, S), (A: Type) => Fwd(T, A)) {
                name = 3
            }
            def ones() -> List(Nat) => [1];
            def over(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, G),
                f: F(A),
                g: G(B),
            ) -> Nat => 5;
            def first(
                @F: (Type) -> Type,
                @G: (Type, Type) -> Type,
                @A: Type,
                use Hom(F, (X: Type) => G(Bool, X)),
                f: F(A),
                g: G(Bool, Nat),
            ) -> Nat => 5;
            def second(
                @F: (Type) -> Type,
                @G: (Type, Type) -> Type,
                @A: Type,
                use Hom(F, (X: Type) => G(Bool, X)),
                g: G(Bool, Nat),
                f: F(A),
            ) -> Nat => 5;
            ${body}
            "#,
            body
        ))
    };

    for call in [
        "over(back(), ones())",
        "over(ones(), back())",
        "over(back(), fwd())",
        "first(back(), fwd())",
        "second(fwd(), back())",
    ] {
        let program = source(&format!("print(Nat/to_str({call}))"));
        assert_eq!(run(&program), b"5", "{call}");
    }

    let under = source(
        r#"
        def under(use Hom((S: Type) => Back(Nat, S), (A: Type) => Fwd(Bool, A))) -> Nat =>
            over(back(), ones());
        def beneath(
            @H: (Type, Type) -> Type,
            use Hom((S: Type) => Back(Nat, S), (X: Type) => H(Bool, X)),
        ) -> Nat => first(back(), fwd()) + second(fwd(), back());
        print("ok")
        "#,
    );
    assert_eq!(run(&under), b"ok");
}

// Two goals of one function whose witnesses state two take neither: `Back` is a monad in its first argument and `Tag`'s in its second, so either alone is taken and the two together name nothing.
#[test]
fn two_awaited_witnesses_that_state_two_functions_name_none() {
    let source = |premises: &str| {
        families(&fill!(
            r#"
            concept Tag(F: (Type) -> Type): pub Type { tag: Nat }
            satisfy (@A: Type) -> Tag((S: Type) => Back(A, S)) { tag = 0 }
            def count(@M: (Type) -> Type, @A: Type, ${premises}, m: M(A)) -> Nat => 5;
            print(Nat/to_str(count(back())))
            "#,
            premises
        ))
    };

    assert_eq!(run(&source("use Monad(M)")), b"5");
    assert_eq!(run(&source("use Tag(M)")), b"5");
    let report = error(&source("use Monad(M), use Tag(M)"));
    assert!(report.contains("of `count`"), "{report}");
}

// A function a witness is declared at is any function over types: one that puts its value at two arguments reads a type that agrees at both and no other, and one that puts it inside an argument has the rest of that argument read off the type.
#[test]
fn a_witness_may_state_its_value_twice_or_inside_an_argument() {
    let twice = |region: &str| {
        families(&fill!(
            r#"
            struct Both(A: Type, B: Type): pub Type { A }
            satisfy Monad((A: Type) => Both(A, A)) {
                pure(a) => Both { a },
                bind(m, next) => Both { next(m.0).0 },
            }
            def start() -> ${region} => Both { 1 };
            def step() -> ${region} =>
                let n = start()!;
                Both { n + 1 };
            print(Nat/to_str(step().0))
            "#,
            region
        ))
    };
    assert_eq!(run(&twice("Both(Nat, Nat)")), b"2");
    let report = error(&twice("Both(Nat, Bool)"));
    assert!(report.contains("not a monad"), "{report}");

    let inside = families(
        r#"
        struct Log(T: Type): pub Type { T }
        satisfy (@S: Type) -> Monad((A: Type) => Log({List(S), A})) {
            pure(a) => Log { ([], a) },
            bind(m, next) => Log { ([], next(m.0.1).0.1) },
        }
        def start() -> Log({List(Bool), Nat}) => Log { ([true], 4) };
        def step() -> Log({List(Bool), Nat}) =>
            let n = start()!;
            Monad/pure(n + 1);
        print(Nat/to_str(step().0.1))
        "#,
    );
    assert_eq!(run(&inside), b"5");
}

// A premise states its function as a declared witness does, over a family that is a parameter itself: a `!` in a region of it reads the monad the premise names. The call writes the family, so its own goal is asked at one that is known.
#[test]
fn a_premise_states_the_function_of_a_family_that_is_a_parameter() {
    for (premise, region, family, action) in [
        ("F(A, Bool)", "F(Nat, Bool)", "Back", "back()"),
        ("F(Bool, A)", "F(Bool, Nat)", "Fwd", "fwd()"),
    ] {
        let source = families(&fill!(
            r#"
            def within(
                @F: (Type, Type) -> Type,
                use Monad((A: Type) => ${premise}),
                m: ${region},
            ) -> ${region} =>
                let _ = m!;
                m;
            print(Nat/to_str(within(@(A: Type, B: Type) => ${family}(A, B), ${action}).0))
            "#,
            premise,
            region,
            family,
            action
        ));

        assert_eq!(run(&source), b"1", "{premise}");
    }
}

// What stands beside the value may be a variable of the scope the call is written in, as no witness is declared at: the function is the one the witness states, over that variable, for a declared witness and for a premise alike, and whether the call's own arguments or the type expected of it hold the family.
#[test]
fn a_function_a_witness_states_is_taken_where_a_variable_of_the_scope_stands_beside_the_value() {
    for (at, family) in [
        ("Back(Nat, S)", "Back(Nat, Bool)"),
        ("Fwd(S, Nat)", "Fwd(Bool, Nat)"),
    ] {
        let declared = families(&fill!(
            r#"
            def lone(@S: Type) -> ${at} => Monad/pure(1);
            def within(@F: (Type) -> Type, @A: Type, m: F(A), use Monad(F)) -> F(A) => m;
            def by(@S: Type, m: ${at}) -> ${at} => within(m);
            def got: ${family} = by(lone());
            print(Nat/to_str(got.0))
            "#,
            at,
            family
        ));
        assert_eq!(run(&declared), b"1", "{family}");
    }

    let premise = |body: &str| {
        families(&fill!(
            r#"
            def one(
                @F: (Type, Type) -> Type,
                @S: Type,
                use Monad((A: Type) => F(S, A)),
                m: F(S, Nat),
            ) -> F(S, Nat) => ${body};
            print(Nat/to_str(one(@(S: Type, A: Type) => Fwd(S, A), @Bool, fwd()).0))
            "#,
            body
        ))
    };
    for (body, printed) in [
        ("Monad/pure(2)", b"2"),
        ("Monad/pure(@(A: Type) => F(S, A), 2)", b"2"),
        ("Monad/bind(m, (n) => Monad/pure(n + 2))", b"3"),
        ("let n = m!; Monad/pure(n + 3)", b"4"),
    ] {
        assert_eq!(run(&premise(body)), printed, "{body}");
    }
}

// A premise is matched by what the two types leave one answer for, so one over a family nothing else names gives none of a call's own, and the argument that names another gives it, wherever the `use` slot stands and whichever form the argument has.
#[test]
fn an_argument_states_the_function_past_a_premise_over_another_family() {
    for call in [
        "before(fwd())",
        "before(m)",
        "after(fwd())",
        "after(match b | true => fwd() | false => fwd() end)",
    ] {
        let source = families(&fill!(
            r#"
            def before(@F: (Type, Type) -> Type, use Monad((A: Type) => F(Bool, A)), _m: F(Bool, Nat)) -> Nat => 1;
            def after(@F: (Type, Type) -> Type, _m: F(Bool, Nat), use Monad((A: Type) => F(Bool, A))) -> Nat => 1;
            def by(
                @G: (Type, Type) -> Type,
                b: Bool,
                m: Fwd(Bool, Nat),
                use Monad((A: Type) => G(Bool, A)),
            ) -> Nat => ${call};
            print(Nat/to_str(by(@(S: Type, A: Type) => Fwd(S, A), true, fwd())))
            "#,
            call
        ));

        assert_eq!(run(&source), b"1", "{call}");
    }
}

// A goal may apply the family it is about beneath a binder, `Monad((A: Type) => F(Bool, A))`, and what `F` is may be an argument's to say: the goal waits for it as one that names its function bare does, on whichever side of the argument the premise is written.
#[test]
fn a_goal_over_a_family_open_beneath_its_binder_waits_for_the_argument_that_gives_it() {
    for (premise, region, action) in [
        ("F(A, Bool)", "F(Nat, Bool)", "back()"),
        ("F(Bool, A)", "F(Bool, Nat)", "fwd()"),
    ] {
        let source = families(&fill!(
            r#"
            def before(
                @F: (Type, Type) -> Type,
                use Monad((A: Type) => ${premise}),
                m: ${region},
            ) -> ${region} => m;
            def after(
                @F: (Type, Type) -> Type,
                m: ${region},
                use Monad((A: Type) => ${premise}),
            ) -> ${region} => m;
            print(Nat/to_str(before(${action}).0 + after(${action}).0))
            "#,
            premise,
            region,
            action
        ));

        assert_eq!(run(&source), b"2", "{premise}");
    }
}

// Where nothing gives the family the report says which argument was left out: that there is no witness is not known.
#[test]
fn a_goal_over_a_family_nothing_gives_is_told_the_argument() {
    let report = error(&families(
        r#"
        def inner(@F: (Type, Type) -> Type, use Monad((A: Type) => F(Bool, A))) -> Nat => 1;
        print(Nat/to_str(inner()))
        "#,
    ));

    assert!(
        report.contains("the 1st argument of the witness wanted")
            && report.contains("was not inferred")
            && report.contains("`inner(@...)`"),
        "{report}"
    );
    assert!(!report.contains("no witness"), "{report}");
}

// `(X: Type) => F(X)` is `F`, so a goal over either waits for the argument that gives `F`, and a premise states the function of both alike: at the first argument of a `Back`, where a guess would take the last.
#[test]
fn a_goal_over_a_function_written_through_its_binder_is_one_over_the_function() {
    for function in ["F", "(X: Type) => F(X)"] {
        let source = families(&fill!(
            r#"
            def within(@F: (Type) -> Type, @A: Type, _m: F(A), use Monad(${function})) -> Nat => 1;
            def by(@S: Type, use Monad((X: Type) => Back(X, S)), v: Back(Nat, S)) -> Nat => within(v);
            print(Nat/to_str(by(back())))
            "#,
            function
        ));

        assert_eq!(run(&source), b"1", "{function}");
    }
}

// The same goal in a scope that holds a premise for another function: it waits for the argument there too, and is not given the premise's.
#[test]
fn a_goal_written_through_its_binder_is_not_given_the_premise_in_scope() {
    for function in ["F", "(X: Type) => F(X)"] {
        let source = families(&fill!(
            r#"
            def within(@F: (Type) -> Type, @A: Type, use Monad(${function}), _m: F(A)) -> Nat => 1;
            def by(@M: (Type) -> Type, @A: Type, use Monad(M), _m: M(A), v: Fwd(Bool, Nat)) -> Nat => within(v);
            print(Nat/to_str(by(back(), fwd())))
            "#,
            function
        ));

        assert_eq!(run(&source), b"1", "{function}");
    }
}

// A function whose goal is over a family beneath a binder too waits for what gives the family, and is guessed at where nothing more can: ahead of a lambda that would be read without it, and at the end of the item, where the report then names the argument nobody gave.
#[test]
fn a_function_beside_a_family_nothing_gives_is_guessed_at_last() {
    let source = |body: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Fwd(S, A), (A: Type) => Fwd(T, A)) {
                name = 1
            }
            def one(n: Nat) -> Fwd(Bool, Nat) => Fwd { n };
            def mapped(
                @F: (Type) -> Type,
                @G: (Type, Type) -> Type,
                @A: Type,
                use Hom(F, (X: Type) => G(Bool, X)),
                f: F(A),
                k: (F(A)) -> G(Bool, A),
            ) -> Nat => 5;
            def lone(
                @F: (Type) -> Type,
                @G: (Type, Type) -> Type,
                @A: Type,
                use Hom(F, (X: Type) => G(Bool, X)),
                f: F(A),
            ) -> Nat => 5;
            print(Nat/to_str(${body}))
            "#,
            body
        ))
    };

    assert_eq!(run(&source("mapped(fwd(), (b) => one(b.0))")), b"5");
    let report = error(&source("lone(fwd())"));
    assert!(
        report.contains("the 2nd argument of the witness wanted")
            && report.contains("was not inferred")
            && report.contains("`lone(@...)`"),
        "{report}"
    );
}

// A goal may hold the function it asks about beneath a binder as well, as a concept over `F(F(X))` and `F` does, and is answered by the witness at the type's own former in both places, wherever the value stands in it. Two goals may each hold the other's function there, and neither waits for the other.
#[test]
fn a_function_waits_neither_for_itself_nor_for_one_that_waits_for_it() {
    let source = |witness: &str, body: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            satisfy ${witness} { name = 1 }
            ${body}
            "#,
            witness,
            body
        ))
    };

    for (witness, value) in [
        (
            "(@S: Type) -> Hom((A: Type) => Fwd(S, Fwd(S, A)), (A: Type) => Fwd(S, A))",
            "fwd()",
        ),
        (
            "(@S: Type) -> Hom((A: Type) => Back(Back(A, S), S), (A: Type) => Back(A, S))",
            "back()",
        ),
    ] {
        let flat = source(
            witness,
            &fill!(
                r#"
                def flat(
                    @F: (Type) -> Type,
                    @A: Type,
                    use Hom((X: Type) => F(F(X)), F),
                    m: F(A),
                ) -> F(A) => m;
                print(Nat/to_str(flat(${value}).0 + 4))
                "#,
                value
            ),
        );
        assert_eq!(run(&flat), b"5", "{value}");
    }

    let both = source(
        "(@S: Type, @T: Type) -> Hom((A: Type) => Fwd(S, A), (A: Type) => Fwd(T, List(A)))",
        r#"
        def both(
            @F: (Type) -> Type,
            @G: (Type) -> Type,
            @A: Type,
            @B: Type,
            use Hom(F, (X: Type) => G(List(X))),
            use Hom(G, (X: Type) => F(List(X))),
            f: F(A),
            g: G(B),
        ) -> Nat => 5;
        print(Nat/to_str(both(fwd(), fwd())))
        "#,
    );
    assert_eq!(run(&both), b"5");
}

// Two goals that hold each other's function beneath a binder are each asked at what the other's argument gives, by the witness declared there and by a premise alike, so which argument is written first decides nothing, where the function guessed at first would take the last argument of a `Back`. The nearest premise fits `Fwd(Bool, Nat)` and no family the other function is given, and is passed over. The call settles both, so what it answers is read where it stands.
#[test]
fn two_functions_whose_goals_hold_each_other_are_stated_in_either_order() {
    let source = |body: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            def ahead(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => G(List(X))),
                use Hom(G, (X: Type) => F(List(X))),
                f: F(A),
                g: G(B),
            ) -> F(A) => f;
            def behind(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => G(List(X))),
                use Hom(G, (X: Type) => F(List(X))),
                g: G(B),
                f: F(A),
            ) -> F(A) => f;
            ${body}
            "#,
            body
        ))
    };

    for call in ["ahead(fwd(), back())", "behind(back(), fwd())"] {
        let declared = source(&fill!(
            r#"
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Fwd(S, A), (A: Type) => Back(List(A), T)) {
                name = 1
            }
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Back(A, S), (A: Type) => Fwd(T, List(A))) {
                name = 2
            }
            print(Nat/to_str(${call}.0 + 4))
            "#,
            call
        ));
        assert_eq!(run(&declared), b"5", "{call}");

        let premised = source(&fill!(
            r#"
            def under(
                use Hom((A: Type) => Fwd(Bool, A), (A: Type) => Back(List(A), Bool)),
                use Hom((A: Type) => Back(A, Bool), (A: Type) => Fwd(Bool, List(A))),
                use Hom((A: Type) => Fwd(A, Nat), (A: Type) => List(List(A))),
            ) -> Nat => ${call}.0;
            print("ok")
            "#,
            call
        ));
        assert_eq!(run(&premised), b"ok", "{call}");
    }
}

// A premise answers a goal where all the goal's functions are given holds together, wherever the goal names them, beneath another type or not, and beside a lambda the call has yet to read. So the one that fits the function's own type and not what the other is given is passed over, however near it is written and whichever argument comes first, and alone it answers nothing.
#[test]
fn a_premise_is_held_to_what_each_function_of_its_goal_is_given() {
    for (goal, fits, other) in [
        ("G(List(X))", "Fwd(Bool, List(X))", "List(List(X))"),
        (
            "/std/Option(G(X))",
            "/std/Option(Fwd(Bool, X))",
            "/std/Option(List(X))",
        ),
    ] {
        let source = |premises: &str| {
            families(&fill!(
                r#"
                concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
                def ahead(
                    @F: (Type) -> Type,
                    @G: (Type) -> Type,
                    @A: Type,
                    @B: Type,
                    use Hom(F, (X: Type) => ${goal}),
                    f: F(A),
                    g: G(B),
                ) -> F(A) => f;
                def behind(
                    @F: (Type) -> Type,
                    @G: (Type) -> Type,
                    @A: Type,
                    @B: Type,
                    use Hom(F, (X: Type) => ${goal}),
                    g: G(B),
                    f: F(A),
                ) -> F(A) => f;
                def read_ahead(
                    @F: (Type) -> Type,
                    @G: (Type) -> Type,
                    @A: Type,
                    @B: Type,
                    use Hom(F, (X: Type) => ${goal}),
                    f: F(A),
                    g: G(B),
                    k: (F(A)) -> Nat,
                ) -> Nat => k(f);
                def read_behind(
                    @F: (Type) -> Type,
                    @G: (Type) -> Type,
                    @A: Type,
                    @B: Type,
                    use Hom(F, (X: Type) => ${goal}),
                    g: G(B),
                    f: F(A),
                    k: (F(A)) -> Nat,
                ) -> Nat => k(f);
                def under(${premises}) -> Nat =>
                    let first = ahead(back(), fwd()).0;
                    let second = behind(fwd(), back()).0;
                    let third = read_ahead(back(), fwd(), (p) => p.0);
                    let fourth = read_behind(fwd(), back(), (p) => p.0);
                    first + second + third + fourth;
                print("ok")
                "#,
                goal,
                premises
            ))
        };
        let fitting = fill!(
            "use Hom((A: Type) => Back(A, Bool), (X: Type) => ${fits})",
            fits
        );
        let near = fill!(
            "use Hom((A: Type) => Back(Nat, A), (X: Type) => ${other})",
            other
        );

        for premises in [format!("{fitting}, {near}"), format!("{near}, {fitting}")] {
            assert_eq!(run(&source(&premises)), b"ok", "{premises}");
        }
        let report = error(&source(&near));
        assert!(report.contains("no witness"), "{report}");
    }
}

// The goal is answered by the premise its call agrees with, which is the one that states the call's other function. Two premises that say one thing of `F` are told apart by what `G` is given alone, beneath a binder as it stands, in either order, whichever argument is written first, with the call's other function read off an argument or written out, and where each is a superclass of what is in scope. The one that disagrees answers nothing alone.
#[test]
fn a_goal_is_answered_by_the_premise_its_call_agrees_with_in_either_order() {
    let source = |premises: &str, given: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            concept Over(F: (Type) -> Type, G: (Type) -> Type): pub Type { use Hom(F, G), other: Nat }
            def ahead(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => /std/Option(G(X))),
                f: F(A),
                g: G(B),
            ) -> F(A) => f;
            def behind(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => /std/Option(G(X))),
                g: G(B),
                f: F(A),
            ) -> F(A) => f;
            def under(@H: (Type, Type) -> Type, ${premises}, h: H(Bool, Nat)) -> Nat =>
                ahead(back(), ${given}).0 + behind(${given}, back()).0
                    + ahead(@((A: Type) => Back(A, Bool)), back(), ${given}).0;
            print("ok")
            "#,
            premises,
            given
        ))
    };

    for (given, fits) in [("h", "H(Bool, X)"), ("fwd()", "Fwd(Bool, X)")] {
        for concept in ["Hom", "Over"] {
            let premise = |answers: &str| {
                fill!(
                    "use ${concept}((A: Type) => Back(A, Bool), (X: Type) => /std/Option(${answers}))",
                    concept,
                    answers
                )
            };
            let (fitting, other) = (premise(fits), premise("List(X)"));

            for premises in [format!("{fitting}, {other}"), format!("{other}, {fitting}")] {
                assert_eq!(run(&source(&premises, given)), b"ok", "{premises}");
            }
            error(&source(&other, given));
        }
    }
}

// A function given a variable's application is one nothing guesses at, so the premise that answers is what gives it: the function beside it is asked for without waiting, and what the call answers is read where it stands. The premise is held to that application all the same.
#[test]
fn a_premise_gives_the_function_a_variables_application_waits_for() {
    let source = |premises: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            def kept(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => /std/Option(G(X))),
                f: F(A),
                g: G(B),
            ) -> F(A) => f;
            def under(@H: (Type, Type) -> Type, ${premises}, h: H(Bool, Nat)) -> Nat =>
                kept(back(), h).0;
            print("ok")
            "#,
            premises
        ))
    };
    let fitting = "use Hom((A: Type) => Back(A, Bool), (X: Type) => /std/Option(H(Bool, X)))";
    let near = "use Hom((A: Type) => Back(Nat, A), (X: Type) => /std/Option(List(X)))";

    assert_eq!(run(&source(fitting)), b"ok");
    assert_eq!(run(&source(&format!("{fitting}, {near}"))), b"ok");
}

// A family whose value stands before an index is one nothing guesses at, so the premise that answers is what gives it, and what the family is given is held to it then: a row of four finds no premise that speaks of a row of three.
#[test]
fn a_premise_gives_the_function_a_type_with_an_index_last_waits_for() {
    let source = |given: &str| {
        families(&fill!(
            r#"
            struct Row(A: Type, n: Nat): pub Type { A }
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            def kept(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => /std/Option(G(X))),
                f: F(A),
                g: G(B),
            ) -> F(A) => f;
            def under(
                use Hom((A: Type) => Back(A, Bool), (X: Type) => /std/Option(Row(X, 3))),
                f: Back(Nat, Bool),
                g: ${given},
            ) -> Nat => kept(f, g).0;
            print("ok")
            "#,
            given
        ))
    };

    assert_eq!(run(&source("Row(Bool, 3)")), b"ok");
    let report = error(&source("Row(Bool, 4)"));
    assert!(report.contains("no witness"), "{report}");
}

// A function is guessed at for a lambda's sake only once nothing else of the call is given: `G` is given its former once `H` is, and the function whose goal holds it waits for that, whichever argument is written first.
#[test]
fn a_function_is_guessed_at_only_once_nothing_else_is_given() {
    let source = |call: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Back(A, S), (A: Type) => Fwd(T, List(A))) {
                name = 1
            }
            def held() -> /std/Option(Fwd(Bool, Nat)) => /std/Option/some(fwd());
            def ahead(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @H: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => G(List(X))),
                f: F(A),
                g: H(G(B)),
                k: (F(A)) -> Nat,
            ) -> Nat => k(f);
            def behind(
                @F: (Type) -> Type,
                @G: (Type) -> Type,
                @H: (Type) -> Type,
                @A: Type,
                @B: Type,
                use Hom(F, (X: Type) => G(List(X))),
                g: H(G(B)),
                f: F(A),
                k: (F(A)) -> Nat,
            ) -> Nat => k(f);
            print(Nat/to_str(${call}))
            "#,
            call
        ))
    };

    for call in [
        "ahead(back(), held(), (p) => p.0)",
        "behind(held(), back(), (p) => p.0)",
    ] {
        assert_eq!(run(&source(call)), b"1", "{call}");
    }
}

// A goal may name its function again beneath a binder, applied to no variable alone, `(X) => F(List(X))` beside `F`. A premise is held to it with the premise's own function in both places, so the question ends: left open there, the function would be asked for again to answer it.
#[test]
fn a_premise_answers_a_goal_that_names_its_function_twice() {
    let source = |second: &str| {
        families(&fill!(
            r#"
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            def flat(
                @F: (Type) -> Type,
                @A: Type,
                use Hom(F, (X: Type) => F(List(X))),
                m: F(A),
            ) -> Nat => 5;
            def under(use Hom((A: Type) => Back(A, Bool), (A: Type) => ${second})) -> Nat =>
                flat(back());
            print("ok")
            "#,
            second
        ))
    };

    assert_eq!(run(&source("Back(List(A), Bool)")), b"ok");
    let report = error(&source("Back(A, Bool)"));
    assert!(report.contains("no witness"), "{report}");
}

// A premise answers for a type its function is, so one over the same family that is not the region's is passed over, however near it is written: a declared witness answers past it, and so does a premise farther out. Alone, it answers nothing.
#[test]
fn a_premise_that_does_not_fit_the_region_is_passed_over() {
    let declared = families(
        r#"
        def swapped(
            use Monad((A: Type) => Fwd(A, Bool)),
            m: Fwd(Nat, List(Nat)),
        ) -> Fwd(Nat, List(Nat)) =>
            let s = m!;
            Fwd { s };
        print("ok")
        "#,
    );
    assert_eq!(run(&declared), b"ok");

    let over = |premises: &str| {
        families(&fill!(
            r#"
            def both(
                @F: (Type, Type) -> Type,
                ${premises},
                m: F(Nat, List(Nat)),
            ) -> F(Nat, List(Nat)) =>
                let _ = m!;
                m;
            print("ok")
            "#,
            premises
        ))
    };
    let fits = "use Monad((A: Type) => F(Nat, A))";
    let not = "use Monad((A: Type) => F(A, Bool))";
    assert_eq!(run(&over(&format!("{fits}, {not}"))), b"ok");
    assert_eq!(run(&over(&format!("{not}, {fits}"))), b"ok");
    let report = error(&over(not));
    assert!(report.contains("not a monad"), "{report}");
}

// Where two premises fit one region the nearer answers, as it answers every goal that both match, and the value a `!` gives is the one its function is applied to.
#[test]
fn the_nearer_of_two_premises_that_fit_says_which_argument_is_the_value() {
    let source = |farther: &str, nearer: &str, value: &str| {
        families(&fill!(
            r#"
            def near(
                @F: (Type, Type) -> Type,
                use Monad((A: Type) => ${farther}),
                use Monad((A: Type) => ${nearer}),
                m: F(Nat, Bool),
            ) -> F(Nat, Bool) =>
                let one = m!;
                let held: ${value} = one;
                m;
            print("ok")
            "#,
            farther,
            nearer,
            value
        ))
    };

    for (farther, nearer, value, other) in [
        ("F(Nat, A)", "F(A, Bool)", "Nat", "Bool"),
        ("F(A, Bool)", "F(Nat, A)", "Bool", "Nat"),
    ] {
        assert_eq!(run(&source(farther, nearer, value)), b"ok", "{nearer}");
        let report = error(&source(farther, nearer, other));
        assert!(report.contains("type mismatch"), "{nearer}: {report}");
    }
}

// A method with nothing but its expected type to go by reads the function off a premise over a family that is a parameter, wherever the value stands, as it does off a witness over a declared one. With no premise nothing states the function, and none is guessed. The call writes the family, as the one above does.
#[test]
fn a_method_at_a_family_that_is_a_parameter_takes_the_premises_function() {
    let source = |premise: &str, region: &str, family: &str, made: &str| {
        families(&fill!(
            r#"
            def made(@F: (Type, Type) -> Type${premise}) -> ${region} => Monad/pure(1);
            def one() -> ${made} => made(@(A: Type, B: Type) => ${family}(A, B));
            print(Nat/to_str(one().0))
            "#,
            premise,
            region,
            family,
            made
        ))
    };

    for (body, region, family, made) in [
        ("F(A, Bool)", "F(Nat, Bool)", "Back", "Back(Nat, Bool)"),
        ("F(Bool, A)", "F(Bool, Nat)", "Fwd", "Fwd(Bool, Nat)"),
    ] {
        let premise = format!(", use Monad((A: Type) => {body})");
        assert_eq!(run(&source(&premise, region, family, made)), b"1", "{body}");
        let report = error(&source("", region, family, made));
        assert!(report.contains("`M`"), "{body}: {report}");
    }
}
