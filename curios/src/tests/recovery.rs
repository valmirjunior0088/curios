//! What a run reports when more than one declaration is refused: every independent refusal, and nothing from a declaration that reaches a refused one.

use {
    crate::test_support::*,
    curios_common::{Qualifier, RootKind, Source, SourceName, fill},
    curios_native::{ForeignBindings, TestEnd, test_support::*},
    curios_pipeline::{CompileError, Fold, Judging, TestProgram},
    curios_surface::{Entrypoint, RootSource, supply_entrypoint},
};

#[test]
fn two_independent_refusals_report_both() {
    let report = error(
        r#"
        use /std/{Nat}

        def _a : Nat = true;
        def _b : Nat = 1;
        def _c : Nat = false;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("def _a : Nat = true;"), "{report}");
    assert!(report.contains("def _c : Nat = false;"), "{report}");
    assert!(!report.contains("_b"), "{report}");
}

#[test]
fn a_dependent_of_a_refused_declaration_reports_nothing_of_its_own() {
    let report = error(
        r#"
        use /std/{Nat}

        def _a : Nat = true;
        def _b : Nat = _a + 1;

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("def _a : Nat = true;"), "{report}");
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
        def good : Good = Good { one = 1 };
        def _read : Nat = match good | Bad { fst, snd } => fst end;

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

        def _open(b : Box) -> Nat =>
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

        def _shown : Str = Show/show(Color/red());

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
                def tick() -> ${of} => ${former} { 1 };
                def first(@M: (Type) -> Type, use Monad(M), _m: M(Nat)) -> Nat => 1;
                def _called: Nat = first(tick());
                def _banged() -> ${of} => let n = tick()!; ${former} { n + 1 };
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

/// The key such a call waits at is read beneath the binders of what a premise is over: under an alias of the type the refused witness is declared at, the call is that witness's dependent as it is under the type's own name.
#[test]
fn a_call_waiting_under_an_alias_of_a_refused_witness_reports_nothing_of_its_own() {
    for over in ["Box", "Held", "(A: Type) => Held(A)"] {
        let source = |name: &str| {
            fill!(
                r#"
                use /std/{Nat, Bool, print}
                struct Back(A: Type, S: Type): pub Type { A }
                struct Box(A: Type): pub Type { A }
                def Held(A: Type) -> Type => Box(A);
                concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
                satisfy (@S: Type) -> Hom((A: Type) => Back(A, S), Box) { name = ${name} }
                def tick() -> Back(Nat, Bool) => Back { 1 };
                def over(@F: (Type) -> Type, use Hom(F, ${over}), _f: F(Nat)) -> Nat => 1;
                def _called: Nat = over(tick());
                print("ok")
                "#,
                name,
                over
            )
        };

        assert_eq!(run(&source("1")), b"ok", "{over}");
        let report = error(&source("true"));
        assert!(report.contains("name = true"), "{over}: {report}");
        assert_eq!(report.matches("[error]").count(), 1, "{over}: {report}");
    }
}

/// So is a call whose premise is over a function it leaves open beneath a binder, `(X: Type) => G(Bool, X)`: an argument says which type `G` makes, and the refused witness is declared at that one.
#[test]
fn a_call_open_beneath_a_binder_under_a_refused_witness_reports_nothing_of_its_own() {
    let source = |name: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, print}
            struct Back(A: Type, S: Type): pub Type { A }
            struct Fwd(S: Type, A: Type): pub Type { A }
            concept Hom(F: (Type) -> Type, G: (Type) -> Type): pub Type { name: Nat }
            satisfy (@S: Type, @T: Type) -> Hom((A: Type) => Back(A, S), (A: Type) => Fwd(T, A)) { name = ${name} }
            def tick() -> Back(Nat, Bool) => Back { 1 };
            def both(@F: (Type) -> Type, @G: (Type, Type) -> Type, use Hom(F, (X: Type) => G(Bool, X)), _f: F(Nat), _g: G(Bool, Nat)) -> Nat => 1;
            def _called: Nat = both(tick(), Fwd { 1 });
            print("ok")
            "#,
            name
        )
    };

    assert_eq!(run(&source("1")), b"ok");
    let report = error(&source("true"));
    assert!(report.contains("name = true"), "{report}");
    assert_eq!(report.matches("[error]").count(), 1, "{report}");
}

/// A witness the parser could not read withholds what it may have answered and no more: an edge into another package's type is none this module may declare, and an alias the module gives that type is no type of its own.
#[test]
fn a_call_under_an_alias_of_anothers_type_is_told_beside_an_unread_witness() {
    for over in [
        "Option",
        "Held",
        "(A: Type) => Option(A)",
        "(A: Type) => Held(A)",
    ] {
        let report = supplied_error(&fill!(
            r#"
use /std/{Nat, Bool, Option, Result, Show}
use /std/ops/{Monad}

struct One: pub Type { value: Nat }
def Held(A: Type) -> Type => Option(A);
satisfy Show(One) { show(x) => }
def through(@M: (Type) -> Type, use Monad/Lift(M, ${over}), _m: M(Nat)) -> Nat => 1;
def _called(r: Result(Nat, Bool)) -> Nat => through(r);

/std/print("")
"#,
            over
        ));

        assert!(
            report.contains("syntax error") && report.contains("`M`"),
            "{over}: {report}"
        );
        assert_eq!(report.matches("[error]").count(), 2, "{over}: {report}");
    }
}

/// A refused witness says nothing of a sound one still to come at its key: what is written between them waits for the sound one, and is told its own mismatch as it is below both.
#[test]
fn a_user_between_a_refused_witness_and_a_sound_one_is_judged() {
    let user = "def _user: Nat = let _shown: Str = Show/show(One { value = 1 }); true;";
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
        assert!(report.contains("def _user"), "{report}");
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
        def _user: Nat = let _shown: Str = Show/show(One { value = 1 }); true;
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
            def spelled(o: One) -> Str => Show/show(o);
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

        def _shown : Str = Show/show(Color/red());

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

        def _a : Nat = true;

        test uses_a =>
            Test/equal(_a, 1);

        /std/print("unreachable")
        "#,
    );

    assert!(report.contains("def _a : Nat = true;"), "{report}");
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

/// A declaration the parser could not read is a refusal like any other: reported once, with its dependents withheld.
#[test]
fn a_dependent_of_a_broken_declaration_reports_nothing_of_its_own() {
    let report = supplied_error(
        "use /std/{Nat}\n\ndef _a : Nat = ;\ndef _b : Nat = _a;\n\n/std/print(\"\")\n",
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

    let declared = below("def g(n: Nat) -> Nat => n;");
    assert!(declared.contains("expected: a term"), "{declared}");
    assert!(!declared.contains("duplicate declaration"), "{declared}");

    let absent = below("def _t: Nat = g;");
    assert!(absent.contains("expected: a term"), "{absent}");
    assert!(absent.contains("`g` is not in scope"), "{absent}");
}

/// A definition whose type was left out is refused where its value begins, and what stands below it is still declarations: `sum` calls itself, and a mistake after it is told.
#[test]
fn a_definition_with_no_type_leaves_what_is_below_it_declared() {
    let report = supplied_error(
        "use /std/{Nat, print}\ndef limit = 10;\ndef sum(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => n + sum(k) end;\ndef _wrong: Nat = true;\nprint(Nat/to_str(sum(limit)))\n",
    );

    assert!(
        report.contains("this definition states no type"),
        "{report}"
    );
    assert!(report.contains("│  2 │ def limit = 10;"), "{report}");
    assert!(report.contains("def _wrong: Nat = true;"), "{report}");
    assert_eq!(report.matches("└─ [error]").count(), 2, "{report}");

    assert_eq!(
        run(
            "use /std/{Nat, print}\ndef limit: Nat = 10;\ndef sum(n: Nat) -> Nat => match n | 0 => 0 | k + 1 => n + sum(k) end;\nprint(Nat/to_str(sum(limit)))\n"
        ),
        b"55"
    );
}

/// A `let` is the final term's whether or not it states its type: it holds a `!`, and the later of two of one name stands.
#[test]
fn a_let_that_states_its_type_is_a_step_of_the_final_term() {
    assert_eq!(
        run(
            "use /std/{Bytes, List, Nat, Proc, print}\nlet args: List(Bytes) = Proc/args()!;\nlet n: Nat = 1;\nlet n: Nat = List/length(args) + 2;\nprint(Nat/to_str(n))\n"
        ),
        b"2"
    );

    let declared =
        error("use /std/{Nat, print}\ndef n: Nat = 1;\ndef n: Nat = 2;\nprint(Nat/to_str(n))\n");
    assert!(declared.contains("duplicate declaration"), "{declared}");
}

/// A head misspelt is told once: what it may have declared is told missing nowhere, and the statements after it are the final term's, whether or not they state their types.
#[test]
fn a_misspelt_head_is_the_one_mistake_told() {
    for (item, reads) in [
        ("deff b: Nat = 1;", "Nat/to_str(b)"),
        ("usee /std/{List}", "Nat/to_str(List/length([1]))"),
        ("fun b(n: Nat) -> Nat => n;", "Nat/to_str(b(1))"),
        ("record P: pub Type { x: Nat }", "Nat/to_str(P { x = 1 }.x)"),
        (
            "data T: pub Type | t() end",
            "match T/t() | t() => \"t\" end",
        ),
        ("module M { pub def x: /std/Nat = 1; }", "Nat/to_str(M/x)"),
    ] {
        for step in [
            "let n = 2;",
            "let n: Nat = 2;",
            "let a: /std/List(/std/Bytes) = /std/Proc/args()!;",
            "def n: Nat = 2;\nlet m: Nat = n;",
        ] {
            let report = supplied_error(&format!(
                "use /std/{{Nat, print}}\n{item}\n{step}\nprint({reads})\n"
            ));

            assert!(report.contains("syntax error"), "{report}");
            assert_eq!(
                report.matches("[error]").count(),
                1,
                "{item} {step}\n{report}"
            );
        }
    }
}

#[test]
fn a_broken_declaration_is_reported_beside_a_refusal_after_it() {
    let report = supplied_error(
        "use /std/{Nat}\n\ndef _a : Nat = ;\ndef _c : Nat = true;\n\n/std/print(\"\")\n",
    );

    assert!(report.contains("expected: a term"), "{report}");
    assert!(report.contains("def _c : Nat = true;"), "{report}");
    assert!(
        report.find("expected: a term") < report.find("def _c : Nat = true;"),
        "the parse failure first: {report}"
    );
}

/// The parser gives a body left out up at the declaration after it, which is read all the same, so what names it is told nothing.
#[test]
fn a_declaration_after_a_body_left_out_is_in_scope() {
    let report = supplied_error(
        "use /std/{Nat}\n\ndef _a : Nat =\npub def b : Nat = 2;\n\n/std/print(Nat/to_str(b))\n",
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
                "{opened}\n    pub def one: /std/Nat = ;\n    pub def two: /std/Nat = 2;\n{closed}\n{using}\ndef _a: /std/Nat = {broken};\ndef _b: /std/Nat = {sound};\n\n/std/print(\"\")\n"
            ));

            assert!(report.contains("<stdin>:2:"), "{report}");
            assert_eq!(report.matches("└─").count(), 1, "{report}");
        }
    }
}

#[test]
fn a_name_an_inline_module_does_not_hold_is_refused_beside_its_broken_declaration() {
    let report = supplied_error(
        "mod inner {\n    pub def one: /std/Nat = ;\n}\ndef _a: /std/Nat = /inner/absent;\n\n/std/print(\"\")\n",
    );

    assert!(report.contains("expected: a term"), "{report}");
    assert!(report.contains("absent"), "{report}");
}

/// A refusal of the lowering is told beside each declaration the parser could not read, the parse failure first: a `use` of a module that is not there, a name declared twice, and a broken declaration an inline module holds. The lowering refuses before the walk that would have met those declarations, so its refusal holds them.
#[test]
fn a_broken_declaration_is_reported_beside_a_refusal_of_the_lowering() {
    for (source, refusal) in [
        (
            "def _a: /std/Nat = ;\nuse /nope/{a}\n\n/std/print(\"\")\n",
            "`/nope` names no module",
        ),
        (
            "def _a: /std/Nat = ;\ndef _d: /std/Nat = 1;\ndef _d: /std/Nat = 2;\n\n/std/print(\"\")\n",
            "duplicate declaration",
        ),
        (
            "mod inner { def _a: /std/Nat = ; }\nuse /nope/{a}\n\n/std/print(\"\")\n",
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
        "use /std/{Nat}\n\ndef _a : Nat = (1 +;\ndef _b : Nat = 2;\ndef _c : Nat = );\n/std/print(\"\")\n",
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
