//! What a name that resolves to nothing is told: one refusal, of the declaration that wrote it, with the nearest name where it was looked up and the ways to reach one elsewhere.

use {super::test_support::*, curios_common::fill};

fn refused(source: &str) -> String {
    compile(source).map(|_| ()).unwrap_err()
}

#[test]
fn a_misspelled_binder_is_offered_the_one_it_is_a_swap_from() {
    let error = refused(
        r#"
        use /std/{Nat}

        def f(count: Nat) -> Nat => coutn + 1;

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`coutn` is not in scope\n│  did you mean `count`?"),
        "{error}"
    );
}

/// Two functions of a block that use each other are told that the second is bound below the first, once, and with the way out.
#[test]
fn a_function_read_above_the_let_that_binds_it_is_told_so() {
    let error = refused(
        r#"
        use /std/{Nat, print}

        let a(n: Nat) -> Nat => b(n);
        let b(n: Nat) -> Nat => n;
        print(Nat/to_str(a(1)))
    "#,
    );
    assert!(
        error.contains(
            "unknown name\n│  `b` is not in scope\n│  a `let` below binds it, and only what follows that `let` can use it\n│  move it above, or write both with `def` if each uses the other\n│\n"
        ),
        "{error}"
    );
}

#[test]
fn a_misspelled_declaration_is_offered_its_sibling() {
    let error = refused(
        r#"
        use /std/{Nat}

        def total(n: Nat) -> Nat => n;

        def g(n: Nat) -> Nat => totl(n);

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`totl` is not in scope\n│  did you mean `total`?"),
        "{error}"
    );
}

#[test]
fn a_name_that_differs_in_case_alone_is_offered() {
    let error = refused(
        r#"
        use /std/{Nat}

        def Total(n: Nat) -> Nat => n;

        def g(n: Nat) -> Nat => total(n);

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`total` is not in scope\n│  did you mean `Total`?"),
        "{error}"
    );
}

// A path stops at the step that finds nothing, and says which module it had reached.
#[test]
fn a_misspelled_member_names_the_module_it_stopped_in() {
    let error = refused(
        r#"
        use /std/{Nat, Option}

        def g(n: Nat) -> Option(Nat) => Option/sme(n);

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`/std/Option` has no `sme`\n│  did you mean `some`?"),
        "{error}"
    );
}

#[test]
fn a_misspelled_module_is_offered_the_one_it_is_near_wherever_it_is_looked_up() {
    for (path, said) in [
        (
            "Nat/ordd/add(a, a)",
            "`/std/Nat` has no module `ordd`\n│  did you mean `ord`?",
        ),
        (
            "/std/Nta/add(a, a)",
            "`/std` has no module `Nta`\n│  did you mean `Nat`?",
        ),
        (
            "Nta/add(a, a)",
            "`Nta` is not in scope\n│  did you mean `Nat`?",
        ),
        // A unit is reached by its slash alone, and one the program may not name is offered to nobody.
        (
            "/stdd/Nat/add(a, a)",
            "`/stdd` names no module\n│  did you mean `/std`?",
        ),
        ("/syss/Nat/add(a, a)", "`/syss` names no module\n│\n"),
    ] {
        let error = refused(&fill!(
            r#"
            use /std/{Nat}

            def p(a: Nat) -> Nat => ${path};

            /std/print("x")
            "#,
            path
        ));
        assert!(error.contains(said), "{path}: {error}");
    }
}

// A `use` that names nothing refuses its unit, in the words a name in a declaration is refused in.
#[test]
fn a_misspelled_selector_is_offered_the_member_it_is_near() {
    let error = refused(
        r#"
        use /std/Nat/{to_srt}

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`/std/Nat` has no `to_srt`\n│  did you mean `to_str`?"),
        "{error}"
    );
}

#[test]
fn a_module_out_of_scope_is_told_how_to_reach_it() {
    let error = refused(
        r#"
        use /std/{Nat}

        def f(xs: Nat) -> Nat => List/length(xs);

        /std/print("x")
    "#,
    );
    assert!(
        error.contains(
            "`List` is not in scope\n│  `List` is `/std/List`\n│  write it absolute, or `use /std/{List}`"
        ),
        "{error}"
    );
}

/// A constructor written without its type's name is offered under it, as it is written where the name was: a family of the program's own, whatever its audience, and one imported. Where the type is not in scope either, its import is what is offered.
#[test]
fn a_constructor_written_bare_is_offered_under_its_type() {
    let written = |body: &str| {
        refused(&format!(
            "use /std/{{Nat, Option}}\ninduct Color: Type | red() | green() end\n{body}\n/std/print(\"x\")\n"
        ))
    };

    for (body, told) in [
        (
            "def _c: Color = red();",
            "`red` is not in scope\n│  did you mean `Color/red`?",
        ),
        (
            "def _o: Option(Nat) = some(1);",
            "`some` is not in scope\n│  did you mean `Option/some`?",
        ),
        (
            "def _r: Nat = success(1);",
            "`success` is `/std/Result/success`\n│  write it absolute, or `use /std/Result/{success}`",
        ),
    ] {
        let error = written(body);
        assert!(error.contains(told), "{body}: {error}");
    }
}

/// A name one module in scope holds and others elsewhere hold too is offered every way: through the module in scope as it is written there, and by its import elsewhere, since the reader may have meant either. The path that comes to what the first does is not said twice.
#[test]
fn a_name_held_in_scope_and_elsewhere_is_offered_every_way() {
    let error = refused(
        r#"
        use /std/{Nat, Option}

        def _m: Nat = map([1], (n) => n);

        /std/print("x")
    "#,
    );

    assert!(error.contains("did you mean `Option/map`?"), "{error}");
    assert!(error.contains("`use /std/List/{map}`"), "{error}");
    assert!(!error.contains("`use /std/Option/{map}`"), "{error}");
}

/// A name that a module of the program and a mounted unit both hold is offered both ways: through the program's own module, as it is written there, and by the unit's absolute path and its import. The unit is no name of the root's scope, so nothing is offered through it.
#[test]
fn a_name_the_program_and_a_unit_both_hold_is_offered_both_ways() {
    let error = refused(
        r#"
        mod Own {
            pub struct Bool: pub Type { n: /std/Nat }
        }

        def f(b: Bool) -> /std/Nat => 0;

        /std/print("x")
    "#,
    );

    assert!(
        error.contains(
            "`Bool` is not in scope\n│  did you mean `Own/Bool`?\n│  `Bool` is `/std/Bool`\n│  write it absolute, or `use /std/{Bool}`"
        ),
        "{error}"
    );
    assert!(!error.contains("/Own/{Bool}"), "{error}");
}

/// A module of the program that holds the name stands nearer the root than the library's that hold it too, and hides none of them: it is offered as it is written there, and the library's nearest beside it, as they are where the program holds none. A module beside it, where neither is in scope, is offered both by their paths.
#[test]
fn a_name_the_program_holds_nearer_hides_none_of_the_librarys() {
    let program = |own: &str| {
        refused(&fill!(
            "use /std/{Nat}\n${own}\ndef _m: Nat = map([1], (n) => n);\n/std/print(\"x\")\n",
            own
        ))
    };
    let library = "`map` is `/std/List/map`\n│  write it absolute, or `use /std/List/{map}`";

    let alone = program("");
    assert!(
        alone.contains(library) && !alone.contains("did you mean"),
        "{alone}"
    );

    let own = program("mod Own { pub def map(n: /std/Nat) -> /std/Nat => n; }");
    assert!(
        own.contains("did you mean `Own/map`?")
            && own.contains(library)
            && !own.contains("`use /Own/{map}`"),
        "{own}"
    );

    let beside = refused(
        r#"
        mod Own { pub def map(n: /std/Nat) -> /std/Nat => n; }
        mod Beside { def _m: /std/Nat = map([1], (n) => n); }
        /std/print("x")
    "#,
    );
    assert!(
        beside.contains("`use /Own/{map}`") && beside.contains(library),
        "{beside}"
    );
}

/// A name a module in scope holds is told by that module, and hides the library's deeper ones as it does where nothing is imported: a declaration and the lemmas about it share a name, and the lemmas are no way to what was meant. One as near is told beside it.
#[test]
fn a_name_held_in_scope_brings_up_none_that_lies_deeper() {
    for (module, call, others) in [
        ("Nat", "succ(1)", 0),
        ("List", "first([1])", 0),
        ("rand", "below(6)", 1),
    ] {
        let error = refused(&fill!(
            "use /std/{${module}}\nlet _m = ${call};\n/std/print(\"x\")\n",
            module,
            call
        ));
        let name = call.split('(').next().expect("a call names a function");

        assert!(error.contains(&format!("`{module}/{name}`")), "{error}");
        assert_eq!(
            error.matches("write it absolute").count(),
            others,
            "{error}"
        );
    }
}

#[test]
fn a_literals_head_that_names_nothing_is_offered_the_structure_it_is_near() {
    let error = refused(
        r#"
        use /std/{Nat}

        struct Pair: pub Type {
            fst: Nat,
            snd: Nat,
        }

        def p: Pair = Piar { 1, 2 };

        /std/print("x")
    "#,
    );
    assert!(
        error.contains("`Piar` is not in scope\n│  did you mean `Pair`?"),
        "{error}"
    );
}

#[test]
fn a_private_member_is_said_to_be_private_to_its_module() {
    let error = refused(
        r#"
        use /std/{Nat}

        mod Inner {
            use /std/{Nat}

            def hidden: Nat = 1;
            pub def shown: Nat = 2;
        }

        def a: Nat = Inner/hidden;

        /std/print("x")
    "#,
    );
    assert!(error.contains("`hidden` is private to `/Inner`"), "{error}");
}

// A name written in a declaration refuses that declaration and no other, a path as a bare name: both are reported in one run, each under its own declaration and in its own words, and a declaration that names neither stands.
#[test]
fn each_declaration_is_refused_for_the_name_it_wrote() {
    let error = refused(
        r#"
        use /std/{Nat, Option}

        def f(n: Nat) -> Nat => Nat/to_srt(n);

        def g(n: Nat) -> Option(Nat) => Option/sme(n);

        def h(n: Nat) -> Nat => n + 1;

        /std/print(Nat/to_str(h(1)))
    "#,
    );
    assert!(
        error.contains("unknown name\n│  `/std/Nat` has no `to_srt`\n│  did you mean `to_str`?"),
        "{error}"
    );
    assert!(
        error.contains("unknown name\n│  `/std/Option` has no `sme`\n│  did you mean `some`?"),
        "{error}"
    );
    assert!(!error.contains("def h(n: Nat)"), "{error}");
}

// A root the program may not write is a step that fails for a reason of its own, and the name reached for under it is offered as any unresolved name is: by the paths that carry it. The declaration that wrote it is refused alone.
#[test]
fn a_name_under_a_root_out_of_reach_refuses_its_declaration_alone() {
    let error = refused(
        r#"
        use /std/{Nat}

        def x: /sys/Nat = 1;

        def y: Nat = cuont;

        /std/print("x")
    "#,
    );
    assert!(
        error.contains(
            "internal name\n│  `sys` is internal to the standard library\n│  `Nat` is `/std/Nat`\n│  write it absolute, or `use /std/{Nat}`"
        ),
        "{error}"
    );
    assert!(
        error.contains("unknown name\n│  `cuont` is not in scope"),
        "{error}"
    );
}

// A name no declaration holds lowers to a local that elaboration reports, and a group is closed over locals of its own, so the one is never read as a member of the other: the call here would otherwise be a call of `g`, and the program would run.
#[test]
fn a_name_a_group_never_declares_is_never_read_as_its_member() {
    let error = refused(
        r#"
        use /std/{Nat}

        def f(n: Nat) -> Nat => Q(n);
        def g(m: Nat) -> Nat => match m | 0 => 100 | k + 1 => f(k) end;

        /std/print("x")
    "#,
    );
    assert!(error.contains("`Q` is not in scope"), "{error}");
}

#[test]
fn a_family_of_a_group_is_told_how_to_reach_a_name_its_parameter_reads() {
    let error = refused(
        r#"
        use /std/{Bool}

        induct A(n: Nat): Type | mkA(other: Zed(true)) end
        induct Zed(m: Bool): Type | mkB(other: A(0))
        end

        /std/print("x")
    "#,
    );
    assert!(
        error.contains(
            "`Nat` is not in scope\n│  `Nat` is `/std/Nat`\n│  write it absolute, or `use /std/{Nat}`"
        ),
        "{error}"
    );
}

/// A program's own public name is offered to a module of it whatever it is: one that stands at the path of the root the compiler keeps to itself as one named a letter away.
#[test]
fn a_programs_own_name_at_a_closed_roots_path_is_offered() {
    for name in ["sys", "syt"] {
        let error = refused(&fill!(
            r#"
            pub def ${name}(n: /std/Nat) -> /std/Nat => n;
            mod m { pub def g(n: /std/Nat) -> /std/Nat => ${name}(n); }

            /std/print("x")
        "#,
            name
        ));

        assert!(
            error.contains(&format!(
                "`{name}` is `/{name}`\n│  write it absolute, or `use /{{{name}}}`"
            )),
            "{error}"
        );
    }
}
