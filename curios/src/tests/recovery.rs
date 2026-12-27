//! What a run reports when more than one declaration is refused: every independent refusal, nothing from a declaration that reaches a refused one, and both erasure obligations when both fail.

use {
    crate::test_support::*,
    curios_common::{Qualifier, RootKind, Source, SourceName, fill},
    curios_module::{RootSource, supply_entrypoint},
    curios_native::{ForeignBindings, TestEnd, test_support::*},
    curios_pipeline::{CompileError, Fold, Judging, TestProgram},
    curios_surface::Entrypoint,
};

#[test]
fn two_independent_refusals_report_both() {
    let report = error(
        r#"
        use /std/{Nat}

        let _a : Nat = true;
        let _b : Nat = 1;
        let _c : Nat = false;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("let _a : Nat = true;"), "{report}");
    assert!(report.contains("let _c : Nat = false;"), "{report}");
    assert!(!report.contains("_b"), "{report}");
}

#[test]
fn a_dependent_of_a_refused_declaration_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat}

        let _a : Nat = true;
        let _b : Nat = _a + 1;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("let _a : Nat = true;"), "{report}");
    assert!(!report.contains("_b"), "{report}");
}

/// A struct pattern's head is a mention as a literal's is: what takes a refused structure apart reads it, and is told nothing.
#[test]
fn a_dependent_through_a_struct_pattern_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat}

        struct Bad : Type { fst : Nat, snd : Missing }
        struct Good : Type { one : Nat }
        let good : Good = Good { one = 1 };
        let _read : Nat = match good | Bad { fst, snd } => fst end;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("Missing"), "{report}");
    assert!(!report.contains("_read"), "{report}");
}

/// The dependency runs through the registry: `_open` never mentions `Box` by name in a way its variables show, it matches a constructor of it.
#[test]
fn a_dependent_through_a_constructed_type_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat}

        induct Box : pub Type
        | boxed(value : true)
        end

        let _open(b : Box) -> Nat =>
            match b
            | boxed(v) => v
            end;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("| boxed(value : true)"), "{report}");
    assert!(!report.contains("_open"), "{report}");
}

/// A witness registers before its body elaborates, so a refused body leaves the key it stood under known: a goal on that key is the refusal's dependent, and says nothing where a plain miss would report `no witness`.
#[test]
fn a_user_of_a_refused_witness_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat, Str, Show}

        induct Color : pub Type
        | red()
        end

        satisfy Show(Color) {
            show(c) => 1,
        }

        let _shown : Str = Show/show(Color/red());

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("show(c) => 1,"), "{report}");
    assert!(!report.contains("_shown"), "{report}");
    assert!(!report.contains("no witness"), "{report}");
}

/// Nor does a call that waits on the function a refused witness is declared at, wherever its family puts the value: the witness is what would have said that `Back(Nat, Bool)` is `M(Nat)`, and no other function is guessed at and refused in its place.
#[test]
fn a_call_a_refused_witness_would_have_read_reports_nothing_of_its_own() {
    for (family, witnessed, of) in [
        ("Back(A: Type, S: Type)", "Back(A, S)", "Back(Nat, Bool)"),
        ("Fwd(S: Type, A: Type)", "Fwd(S, A)", "Fwd(Bool, Nat)"),
    ] {
        let source = |bind: &str| {
            let former = family.split('(').next().expect("a family is named");
            fill!(
                r#"
                use /std/{Nat, Bool, print}
                use /std/ops/{Monad}
                struct ${family}: pub Type { A }
                satisfy (@S: Type) -> Monad((A: Type) => ${witnessed}) {
                    pure(a) => ${former} { a },
                    bind(m, next) => ${bind},
                }
                let tick() -> ${of} => ${former} { 1 };
                let first(@M: (Type) -> Type, use Monad(M), _m: M(Nat)) -> Nat => 1;
                let _called: Nat = first(tick());
                let _banged() -> ${of} => let n = tick()!; ${former} { n + 1 };
                print("ok")
                "#,
                family,
                witnessed,
                of,
                former,
                bind
            )
        };

        let sound = source(&format!(
            "{} {{ next(m.0).0 }}",
            family.split('(').next().expect("a family is named")
        ));
        assert_eq!(run(&sound), b"ok", "{family}");
        let report = error(&source("1"));
        assert_eq!(report.matches("[error]").count(), 1, "{report}");
    }
}

/// A refused witness says nothing of a sound one still to come at its key: what is written between them waits for the sound one, and is told its own mismatch as it is below both.
#[test]
fn a_user_between_a_refused_witness_and_a_sound_one_is_judged() {
    let user = "let _user: Nat = let _shown: Str = Show/show(One { value = 1 }); true;";
    let sound = "satisfy Show(One) { show(x) => \"one\" }";

    for (second, third) in [(sound, user), (user, sound)] {
        let report = error(&fill!(
            r#"
            use /std/{Nat, Str, Show}

            struct One: pub Type { value: Nat }

            satisfy Show(One) { show(x) => 3 }
            ${second}
            ${third}

            /std/print("unreachable")
            "#,
            second,
            third
        ));

        assert!(report.contains("show(x) => 3"), "{report}");
        assert!(report.contains("let _user"), "{report}");
    }
}

/// Where the witness still to come is refused as well, the key has none, and what is written between them is their dependent.
#[test]
fn a_user_between_two_refused_witnesses_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat, Str, Show}

        struct One: pub Type { value: Nat }

        satisfy Show(One) { show(x) => 3 }
        let _user: Nat = let _shown: Str = Show/show(One { value = 1 }); true;
        satisfy Show(One) { show(x) => 4 }

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("show(x) => 3"), "{report}");
    assert!(report.contains("show(x) => 4"), "{report}");
    assert!(!report.contains("_user"), "{report}");
    assert!(!report.contains("no witness"), "{report}");
}

/// A witness still to come that reads what stands between it and a refused one is one recursion with it, as it is where the refused one is not written: the refused one is told, and nothing of the two.
#[test]
fn a_witness_that_reads_its_user_beside_a_refused_one_is_one_recursion_with_it() {
    let program = |refused: &str| {
        fill!(
            r#"
            use /std/{Nat, Str, Show}

            struct One: pub Type { value: Nat }

            ${refused}
            let spelled(o: One) -> Str => Show/show(o);
            satisfy Show(One) { show(x) => spelled(x) }

            /std/print("reached")
            "#,
            refused
        )
    };

    assert_eq!(run(&program("")), b"reached");

    let report = error(&program("satisfy Show(One) { show(x) => 3 }"));
    assert!(report.contains("show(x) => 3"), "{report}");
    assert_eq!(report.matches("[error]").count(), 1, "{report}");
}

/// The limit of that silence: a witness refused in its signature never reached the table, so nothing records the key it would have held, and its user reports the miss it can see.
#[test]
fn a_witness_refused_before_it_registered_leaves_its_user_reporting_no_witness() {
    let report = error(
        r#"
        use /std/{Nat, Str, Show}

        induct Color : pub Type
        | red()
        end

        satisfy Show(1) {
            show(c) => "",
        }

        let _shown : Str = Show/show(Color/red());

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("satisfy Show(1) {"), "{report}");
    assert!(report.contains("no witness"), "{report}");
}

/// A test is an item like any other: one naming a refused declaration is withheld, and the synthesized tail leaves out what the refusal poisoned rather than naming a test the module no longer holds.
#[test]
fn a_test_of_a_refused_declaration_is_left_out_of_the_synthesized_tail() {
    let report = tests_error(
        r#"
        use /std/{Nat, Test}

        let _a : Nat = true;

        test uses_a =>
            Test/equal(_a, 1);

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("let _a : Nat = true;"), "{report}");
    assert!(!report.contains("uses_a"), "{report}");
}

/// The boundary of that omission: a unit's tests are scheduled into the tail of the program compiled after it, whose own module declares none of them and refuses nothing, so every test the unit declares is in the tail and runs. A filter over the entry module's survivors would drop them all, and each test would exit without a word.
#[test]
fn a_units_tests_run_from_the_tail_of_the_program_compiled_after_it() {
    let mut unit = RootSource::supplied().tested();
    unit.insert_root(
        "lib",
        RootKind::Ordinary,
        "use /std/{Nat, Test}\n\ntest addition_passes =>\n    Test/assert(\"one and one are two\", 1 + 1 == 2);\n"
            .parse()
            .expect("the unit parses"),
    );

    let TestProgram {
        modules, compiled, ..
    } = Fold::new(&Judging::default(), &[unit], None)
        .tests(
            &Entrypoint::trivial(),
            &RootSource::none(),
            vec![Qualifier::empty()],
            &mut |_| {},
            &mut |_| {},
        )
        .expect("the unit's test program compiles");
    let (module, foreigns) = compiled.expect("a test program scheduling a test is built");
    let compiled = to_compiled(&module, foreigns).expect("the test program compiles");
    let records = modules
        .iter()
        .flat_map(|module| &module.scheduled)
        .collect::<Vec<_>>();
    assert_eq!(records.len(), 1);

    let (system, _) = MockHost::builder().args(["test", "0"]).build();
    let outcome = compiled.run_test(system, ForeignBindings::empty());

    assert_eq!(outcome, Ok(TestEnd::Returned(Vec::new())));
}

/// The two obligations are decided independently and reported together, so a reader fixing one is told about the other in the same run.
#[test]
fn both_erasure_obligations_are_reported_together() {
    let report = error(
        r#"
        use /std/{Nat}

        let Bad(n : Nat) -> Type =>
            match n < 10
            | true => Bad(n - 1)
            | false => {}
            end;

        let loop(P : Prop, n : Nat, again : (m : Nat) -> Nat) -> P =>
            loop(P, again(n), again);

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("is a type position"), "{report}");
    assert!(
        report.contains("a proof in `loop` reaches `loop`, which is not known to terminate"),
        "{report}"
    );
}

/// A declaration the parser could not read is a refusal like any other: reported once, with its dependents withheld.
#[test]
fn a_dependent_of_a_broken_declaration_reports_nothing_of_its_own() {
    let report = supplied_error(
        "use /std/{Nat}\n\nlet _a : Nat = ;\nlet _b : Nat = _a;\n\n/std/print(\"\")\n",
    );

    assert!(report.contains("expected: a term"), "{report}");
    assert!(!report.contains("_b"), "{report}");
    assert!(!report.contains("unbound"), "{report}");
}

/// A witness the parser could not read declares nothing, so a name its body bound is free for a declaration after it, and is not in scope where none declares it: a `let` that begins a line of the body stands as the body's own.
#[test]
fn a_broken_witness_declares_no_name_its_body_bound() {
    let below = |rest: &str| {
        supplied_error(&fill!(
            r#"
use /std/{Nat, Str, Show}

pub struct One: pub Type { value: Nat }

satisfy Show(One) {
    show(x) =>
        let f() -> Str => "a";
        let g() -> Str => ;
        f()
}

${rest}

/std/print("")
"#,
            rest
        ))
    };

    let declared = below("let g(n: Nat) -> Nat => n;");
    assert!(declared.contains("expected: a term"), "{declared}");
    assert!(!declared.contains("duplicate declaration"), "{declared}");

    let absent = below("let _t: Nat = g;");
    assert!(absent.contains("expected: a term"), "{absent}");
    assert!(absent.contains("`g` is not in scope"), "{absent}");
}

#[test]
fn a_broken_declaration_is_reported_beside_a_refusal_after_it() {
    let report = supplied_error(
        "use /std/{Nat}\n\nlet _a : Nat = ;\nlet _c : Nat = true;\n\n/std/print(\"\")\n",
    );

    assert!(report.contains("expected: a term"), "{report}");
    assert!(report.contains("let _c : Nat = true;"), "{report}");
    assert!(
        report.find("expected: a term") < report.find("let _c : Nat = true;"),
        "the parse failure first: {report}"
    );
}

/// The parser gives a body left out up at the declaration after it, which is read all the same, so what names it is told nothing.
#[test]
fn a_declaration_after_a_body_left_out_is_in_scope() {
    let report = supplied_error(
        "use /std/{Nat}\n\nlet _a : Nat =\npub let b : Nat = 2;\n\n/std/print(Nat/to_str(b))\n",
    );

    assert!(
        report.contains("`pub` begins a declaration, not a term"),
        "{report}"
    );
    assert!(!report.contains("is not in scope"), "{report}");
}

/// A broken declaration of an inline module is its own refusal and nobody else's: what reaches it is withheld, by its path, by a `use` that names it and by one that brings all the module holds, and its sound sibling is in scope.
#[test]
fn a_broken_declaration_of_an_inline_module_costs_it_alone() {
    for (path, opened, closed) in [
        ("/inner", "mod inner {", "}"),
        ("/outer/inner", "mod outer { pub mod inner {", "} }"),
    ] {
        for (using, broken, sound) in [
            (String::new(), format!("{path}/one"), format!("{path}/two")),
            (
                format!("use {path}/{{one, two}}"),
                "one".to_string(),
                "two".to_string(),
            ),
            (
                format!("use {path}/*"),
                "one".to_string(),
                "two".to_string(),
            ),
        ] {
            let report = supplied_error(&format!(
                "{opened}\n    pub let one: /std/Nat = ;\n    pub let two: /std/Nat = 2;\n{closed}\n{using}\nlet _a: /std/Nat = {broken};\nlet _b: /std/Nat = {sound};\n\n/std/print(\"\")\n"
            ));

            assert!(report.contains("<stdin>:2:"), "{report}");
            assert_eq!(report.matches("└─").count(), 1, "{report}");
        }
    }
}

#[test]
fn a_name_an_inline_module_does_not_hold_is_refused_beside_its_broken_declaration() {
    let report = supplied_error(
        "mod inner {\n    pub let one: /std/Nat = ;\n}\nlet _a: /std/Nat = /inner/absent;\n\n/std/print(\"\")\n",
    );

    assert!(report.contains("expected: a term"), "{report}");
    assert!(report.contains("absent"), "{report}");
}

/// A refusal of the lowering is told beside each declaration the parser could not read, the parse failure first: a `use` of a module that is not there, a name declared twice, and a broken declaration an inline module holds. The lowering refuses before the walk that would have met those declarations, so its refusal holds them.
#[test]
fn a_broken_declaration_is_reported_beside_a_refusal_of_the_lowering() {
    for (source, refusal) in [
        (
            "let _a: /std/Nat = ;\nuse /nope/{a}\n\n/std/print(\"\")\n",
            "`/nope` names no module",
        ),
        (
            "let _a: /std/Nat = ;\nlet _d: /std/Nat = 1;\nlet _d: /std/Nat = 2;\n\n/std/print(\"\")\n",
            "duplicate declaration",
        ),
        (
            "mod inner { let _a: /std/Nat = ; }\nuse /nope/{a}\n\n/std/print(\"\")\n",
            "`/nope` names no module",
        ),
    ] {
        let report = supplied_error(source);

        assert!(report.contains("expected: a term"), "{report}");
        assert!(report.contains(refusal), "{report}");
        assert!(
            report.find("expected: a term") < report.find(refusal),
            "the parse failure first: {report}"
        );
    }
}

/// A program whose final term a broken declaration took is refused, where a run reads it, by each broken declaration it read: the text never became a program, so the refusal is the reading's own, the one that took the term and each before it.
#[test]
fn a_program_that_lost_its_final_term_is_refused_by_each_broken_declaration() {
    let Err(refused) = supply_entrypoint(Source::named(
        SourceName::stdin(),
        "use /std/{Nat}\n\nlet _a : Nat = (1 +;\nlet _b : Nat = 2;\nlet _c : Nat = );\n/std/print(\"\")\n",
    ))
    .map_err(|unread| CompileError::Failure(unread.reports())) else {
        panic!("the final term was taken");
    };
    let report = refused.to_string();

    assert!(
        report.contains("<stdin>:3:") && report.contains("<stdin>:5:"),
        "{report}"
    );
}
