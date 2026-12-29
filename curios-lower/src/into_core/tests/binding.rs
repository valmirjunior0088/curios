//! Local and module bindings, and the type a let is pinned through.

use {
    crate::into_core::test_support::*,
    curios_core::Build,
    curios_surface::{Lowered, Node},
};

#[test]
fn single_let_binding() {
    assert_eq!(
        lowered(
            r#"
            def x : Type = Type;
            x
        "#
        ),
        (
            vec![(global_name("/x"), written_type(0), written_type(1))],
            Lowered::written(global_name("/x")),
        ),
    );
}

#[test]
fn nested_module_binding_reference() {
    assert_eq!(
        lowered(
            r#"
            mod Foo {
                pub def f : Type = Type;
            }
            Foo/f
        "#
        ),
        (
            vec![(global_name("/Foo/f"), written_type(0), written_type(1))],
            Lowered::written(global_name("/Foo/f")),
        ),
    );
}

#[test]
fn module_named_after_type_resolves_by_qualified_path() {
    assert_eq!(
        lowered(
            r#"
            mod Nat {
                pub def double : Type = Type;
            }
            Nat/double
        "#
        ),
        (
            vec![(global_name("/Nat/double"), written_type(0), written_type(1))],
            Lowered::written(global_name("/Nat/double")),
        ),
    );
}

#[test]
fn use_shorthand_resolves_qualifier() {
    assert_eq!(
        lowered(
            r#"
            mod Foo {
                pub mod Bar {
                    pub def f : Type = Type;
                }
            }
            use Foo/{Bar}
            Bar/f
        "#
        ),
        (
            vec![(global_name("/Foo/Bar/f"), written_type(0), written_type(1))],
            Lowered::written(global_name("/Foo/Bar/f")),
        ),
    );
}

#[test]
fn allows_pub_on_root_items() {
    run(r#"
        pub mod Foo {
            pub def f : Type = Type;
        }
        pub def g : Type = Type;
        Type
    "#);
}

// A binding is named by what follows it alone, so one whose value or type writes its name is refused where the name stands, a function's, a pattern's, an action's and one an outer binding or a declaration has too. A name of the value's own, a parameter's or an inner binding's, is that one.
#[test]
fn a_local_binding_that_writes_its_own_name_is_refused_where_it_stands() {
    for (source, name) in [
        ("let x = x; x", "x"),
        ("(y: Type) => let x: Type = x; x", "x"),
        ("(y: Type) => let go(z: Type) -> Type => go(z); go", "go"),
        ("(y: Type) => let x: x = Type; Type", "x"),
        ("let (a, b): Type = (a, b); a", "a"),
        ("(y: Type) => let x: Type = f(x)!; x", "x"),
        ("(x: Type) => let x: Type = x; x", "x"),
        ("def f: Type = Type; let g = f; let f = f; g", "f"),
    ] {
        let report = run_err(source);
        assert!(
            report.contains("binding names itself")
                && report.contains(&format!("cannot use itself, and `{name}` does")),
            "{source}\n{report}"
        );
    }

    run("(y: Type) => let x: Type = ((x: Type) => x)(Type); x");
    run("(y: Type) => let x: Type = (() => let x: Type = Type; x)(); x");
}

/// What a binding that writes its own name is told is what its scope and its value make true: that another of the name is there to read, a binder's or a declaration's, that a function which calls itself is a declaration, and that nothing else bears the name where neither holds.
#[test]
fn a_local_binding_that_writes_its_own_name_is_told_what_was_there_to_mean() {
    for (source, name, another, function) in [
        ("(x: Type) => let x: Type = x; x", "x", true, false),
        (
            "def f: Type = Type; let g = f; let f = f; g",
            "f",
            true,
            false,
        ),
        (
            "(y: Type) => let go(z: Type) -> Type => go(z); go",
            "go",
            false,
            true,
        ),
        (
            "(go: Type) => let go(z: Type) -> Type => go(z); go",
            "go",
            true,
            true,
        ),
        (
            "(y: Type) => let go = (z: Type) => go(z); go",
            "go",
            false,
            true,
        ),
        ("let x = x; x", "x", false, false),
    ] {
        let report = run_err(source);
        assert_eq!(
            [
                report.contains(&format!("another `{name}` is in scope")),
                report.contains(&format!("write it as `def {name}`, outside this block")),
                report.contains(&format!("nothing else in scope is named `{name}`")),
            ],
            [another, function, !another && !function],
            "{source}\n{report}"
        );
    }
}

/// A local function written with `=`, its parameters without types, is a constructor's pattern whose names its value writes, and is told that it is one and how a function is written. A pattern that holds another, or a name under a mark, is no head a function has.
#[test]
fn a_local_function_written_as_a_pattern_is_told_what_it_wrote() {
    for (source, written) in [
        ("(y: Type) => let twice(n) = n; y", "twice(n)"),
        ("(y: Type) => let first(a, _) = a; y", "first(a, _)"),
        ("(y: Type) => (n: Type) => let twice(n) = n; y", "twice(n)"),
        (
            "(y: Type) => (rest: Type) => let cons(head, rest) = rest; y",
            "cons(head, rest)",
        ),
    ] {
        let report = run_err(source);
        assert!(
            report.contains(&format!("this pattern takes a value apart: `{written}`"))
                && report.contains(&format!("for a local function, write `let {written} => …`"))
                && !report.contains("nothing else in scope"),
            "{source}\n{report}"
        );
    }

    for source in [
        "(y: Type) => let some((a, b)) = a; y",
        "(y: Type) => let some(@a) = a; y",
        "(y: Type) => let (a, b) = a; y",
    ] {
        let report = run_err(source);
        assert!(
            report.contains("binding names itself") && !report.contains("local function"),
            "{source}\n{report}"
        );
    }
}

/// A name read above the `let` of its block that binds it is told so, and not offered another name: a value's or a pattern's, one read in a block within, and a function's, which two that use each other are told to be declared for.
#[test]
fn a_name_a_let_further_down_its_block_binds_is_told_so() {
    for (source, function) in [
        ("let a = b; let b = Type; a", false),
        ("let a = b; let c = a; let b = Type; c", false),
        ("(p: Type) => let a = b; let (b, c): Type = p; a", false),
        ("let a = (() => let c = b; c)(); let b = Type; a", false),
        (
            "let a(n: Type) -> Type => b(n); let b(n: Type) -> Type => a(n); a",
            true,
        ),
        ("let a = b; let b = (n: Type) => n; a", true),
    ] {
        let report = run_err(source);

        assert!(
            report.contains("`b` is not in scope\n  a `let` below binds it"),
            "{source}\n{report}"
        );
        assert_eq!(
            report.contains("write both with `def`"),
            function,
            "{source}\n{report}"
        );
        assert!(!report.contains("did you mean"), "{source}\n{report}");
    }
}

/// What a `let` further down binds is another block's in these, or another name, so the one missed is told as any is; and one a declaration has already is that declaration's, whatever a `let` below it binds.
#[test]
fn a_name_no_let_further_down_its_block_binds_is_told_as_any_is() {
    for source in [
        "let a = b; a",
        "let a = b; let c = Type; a",
        "let a = (() => let b = Type; b)(); let c = b; c",
        "let a = b; let c = (() => let b = Type; b)(); a",
    ] {
        let report = run_err(source);

        assert!(
            report.contains("`b` is not in scope") && !report.contains("below"),
            "{source}\n{report}"
        );
    }

    run("def b: Type = Type; let a = b; let b = a; b");
}

/// A nominal head that resolves to a local names no structure, and is filed under a binder of its own rather than under the root-level global its spelling would name.
///
/// Capture is what the binder is for: `Qualifier::from([head])` is exactly what an entry module's `struct Box` lowers to, so a head lowered to its spelling would read that declaration wherever a binder of the name shadows it — one name meaning the parameter to resolution and the structure to the pattern. The second source below declares the structure the capture would reach and is otherwise the first, so the two differ in nothing but whether the capture has a target.
#[test]
fn a_nominal_head_that_resolves_to_a_local_names_no_structure() {
    let shadowing = r#"
        def f(Box : Type, v : Box) -> Type =>
            let Box { it } = v;
            Type;
        f
    "#;
    let declared = r#"
        struct Box(A : Type) : Type { it : A }

        def f(Box : Type, v : Box) -> Type =>
            let Box { it } = v;
            Type;
        f
    "#;

    for (label, source) in [
        ("with nothing declared under the name", shadowing),
        ("with a structure declared under the name", declared),
    ] {
        let report = run_err(source);
        assert!(
            report.contains("`Box` names no structure in scope"),
            "{label}: unexpected report: {report}"
        );
    }
}

#[test]
fn a_test_declaration_registers_by_kind_in_declaration_order() {
    // A lowered module's tests keep declaration order across module nesting — the order the synthesized tail schedules each module's in — while the definition itself is an ordinary item of kind `Test`, pinned through the registry-built `() -> /std/Test/Test({})`.
    let declarations =
        lowered_declarations("mod Inner {\ntest inner_holds => x;\n}\ntest outer_holds => y;\n()");
    assert_eq!(
        declarations.tests(),
        vec![global_name("Inner/inner_holds"), global_name("outer_holds")],
    );
    let kinds: Vec<_> = declarations
        .items
        .iter()
        .filter_map(|item| match item {
            curios_core::Item::Def(def) => Some((def.name, def.kind.clone(), def.type_.clone())),
            curios_core::Item::Rec(_)
            | curios_core::Item::Nominal(_)
            | curios_core::Item::Foreign(_) => None,
        })
        .collect();
    let expected_type = Lowered::func_type(
        [] as [(curios_core::Free, Lowered); 0],
        Lowered::apply(
            Lowered::written(global_name("std/Test/Test")),
            [Lowered::tuple_type_unit()],
        ),
    );
    for name in ["Inner/inner_holds", "outer_holds"] {
        let (_, kind, type_) = kinds
            .iter()
            .find(|(n, _, _)| *n == global_name(name))
            .expect("the test lowers to a definition");
        assert_eq!(*kind, curios_core::DefinitionKind::Test);
        assert_eq!(*type_, expected_type);
    }
}

#[test]
fn nothing_names_a_test() {
    // A test binds nothing, so a name written for one resolves as a name nothing declares does, bare or through its module.
    let bare = run_err("test t => Type;\nt");
    assert!(bare.contains("`t` is not in scope"), "{bare}");
    let qualified = run_err("mod Inner {\ntest t => Type;\n}\nInner/t");
    assert!(qualified.contains("has no `t`"), "{qualified}");
}

#[test]
fn a_test_takes_its_name_among_its_modules_declarations() {
    // A test's path is its report line and what a filter selects, so its name is as unique as a binding's, whichever of the two is written first.
    for source in [
        "test t => Type;\ndef t: Type = Type;\n()",
        "def t: Type = Type;\ntest t => Type;\n()",
        "test t => Type;\ntest t => Type;\n()",
    ] {
        let report = run_err(source);
        assert!(
            report.contains("`t` is already declared in this module"),
            "{source}: {report}"
        );
    }
}

#[test]
fn a_built_unit_holds_no_test_and_a_tested_one_holds_each() {
    // A build passes every test as if it were not written, nested ones included: none is registered and none lowers to an item. The same source tested holds each, in declaration order.
    let entrypoint = "test outer => Type;\nmod Inner {\ntest inner => Type;\n}\n()"
        .parse::<curios_surface::Entrypoint>()
        .unwrap();
    let lowered = |loader: &curios_surface::RootSource| {
        crate::into_core::into_core_unit(
            &crate::into_core::UnitSource::entry(&entrypoint, loader),
            &[],
            syntax(),
            None,
        )
        .unwrap()
        .core()
        .clone()
    };
    let is_test = |item: &curios_core::Item<Lowered>| matches!(item, curios_core::Item::Def(def) if def.kind == curios_core::DefinitionKind::Test);

    let built = lowered(&curios_surface::RootSource::none());
    assert!(built.tests().is_empty());
    assert!(!built.items.iter().any(is_test));

    let tested = lowered(&fixture_loader());
    assert_eq!(
        tested.tests(),
        vec![global_name("outer"), global_name("Inner/inner")]
    );
    assert_eq!(tested.items.iter().filter(|item| is_test(item)).count(), 2);
}

#[test]
fn a_test_lowers_to_the_thunk_its_surface_no_longer_spells() {
    // A test takes no parameters, but it is still a `() -> Test({})` in Core: the runner a test program's tail is holds the whole schedule and forces only the one it selected, so the body cannot be a bare value, and the empty telescope is the thunk.
    let declarations = lowered_declarations("test t => Type;\n()");
    let definition = declarations
        .items
        .iter()
        .find_map(|item| match item {
            curios_core::Item::Def(def) if def.name == global_name("t") => Some(def),
            curios_core::Item::Def(_)
            | curios_core::Item::Rec(_)
            | curios_core::Item::Nominal(_)
            | curios_core::Item::Foreign(_) => None,
        })
        .expect("the test lowers to a definition");
    assert_eq!(definition.kind, curios_core::DefinitionKind::Test);
    let Node::Core(curios_core::Subterm::FuncType(func_type)) = &*definition.type_ else {
        panic!("expected a function type, got {:?}", definition.type_);
    };
    assert!(func_type.plicities().is_empty());
    assert_eq!(
        *func_type.telescope.terminal(),
        Lowered::apply(
            Lowered::written(global_name("std/Test/Test")),
            [Lowered::tuple_type_unit()]
        )
    );
    let Node::Core(curios_core::Subterm::Func(func)) = &*definition.body else {
        panic!("expected a lambda, got {:?}", definition.body);
    };
    assert_eq!(func.telescope.len(), 0);
}
