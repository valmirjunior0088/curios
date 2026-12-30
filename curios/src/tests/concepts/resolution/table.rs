//! Resolving a witness through the table: a method called by its path or passed as a value, an explicit override, several parameters, a later declaration, the operator concepts, and how a witness is keyed.

use {
    crate::test_support::*,
    curios_common::{Authored, fill},
    curios_core::{Field, Global, Item, Proj, Subterm},
    curios_pipeline::{Judging, test_support::*},
    curios_surface::{Entrypoint, RootSource},
};

// The base case: a concept, a witness keyed on a rigid nominal head, and a call through the generated method wrapper. `Show/show(n)` saturates `@A` with a metavar and the `use` slot with a witness goal; solving `A := Nat` from `n` wakes the goal, which the global table resolves to the `Show(Nat)` witness.
#[test]
fn concept_witness_resolves_through_wrapper() {
    let source = r#"
        use /std/{Nat, Str}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy Show(Nat) {
            show(n) => Nat/to_str(n)
        }
        def n : Nat = 42;
        /std/print(Show/show(n))
        "#;

    assert_eq!(run(source), b"42");
}

// An explicit `use` argument overrides table resolution: a local dictionary value (an ordinary `let` of the concept's record type) is passed at the call site and used instead of the registered `Show(Nat)` witness.
#[test]
fn explicit_use_argument_overrides() {
    let source = r#"
        use /std/{Nat, Str}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy Show(Nat) {
            show(n) => Nat/to_str(n)
        }
        def parens : Show(Nat) =
            Show(Nat) { show = (n) => Str/concat("(", Str/concat(Nat/to_str(n), ")")) };
        def n : Nat = 7;
        /std/print(Show/show(@_, use parens, n))
        "#;

    assert_eq!(run(source), b"(7)");
}

// A body asks its premises ahead of the registered witnesses, the last written first: `said` shows a number by the dictionary it is handed and, handed none, by the registered one, and `near` by the second of its two.
#[test]
fn a_premise_answers_ahead_of_the_registered_witness_and_the_last_written_first() {
    let source = r#"
        use /std/{Nat, Show, Str}
        def loud: Show(Nat) = Show { show(n) => Str/concat(Nat/to_str(n), "!") };
        def quiet: Show(Nat) = Show { show(_) => "q" };
        def said(use Show(Nat), n: Nat) -> Str => Show/show(n);
        def near(use Show(Nat), use Show(Nat), n: Nat) -> Str => Show/show(n);
        /std/print(Str/join([said(use loud, 3), said(3), near(use loud, use quiet, 3), near(use quiet, use loud, 3)], " "))
        "#;

    assert_eq!(run(source), b"3! 3 q 3!");
}

// The prelude-provided `Show` concept and its witnesses resolve, proving the cached-prelude replay path registers concepts and witnesses.
#[test]
fn prelude_show_resolves() {
    let source = r#"
        use /std/{Nat, Show}
        def n : Nat = 42;
        /std/print(Show/show(n))
        "#;

    assert_eq!(run(source), b"42");
}

// The prelude `Eql` concept resolves through the value-level witnesses.
#[test]
fn prelude_eql_resolves() {
    let source = r#"
        use /std/{Nat, Bool}
        use /std/ops/{Eql}
        def a : Nat = 5;
        def b : Nat = 5;
        /std/print(Bool/to_str(Eql/eql(a, b)))
        "#;

    assert_eq!(run(source), b"true");
}

// Multi-parameter concepts key on the tuple of every parameter head: two witnesses may share a first head as long as the full parameter tuple differs, and each resolves once both parameters are pinned.
#[test]
fn multi_param_witnesses_share_a_first_head() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Into(A : Type, B : Type) : pub Type {
            into(A) -> B
        }
        satisfy Into(Nat, Str) {
            into(n) => Nat/to_str(n)
        }
        satisfy Into(Nat, Bool) {
            into(n) => Nat/eql(n, 1)
        }
        def s : Str = Into/into(2);
        def b : Bool = Into/into(2);
        /std/print(Bool/to_str(b))
        "#;

    assert_eq!(run(source), b"false");
}

// Every concept parameter participates in the witness key, so a goal whose second parameter is never pinned parks and surfaces as an error at the end of the module — no accidental inference from the witness. A witness stands where the parameter would key it, so the report names the parameter as the argument owed and closes on writing it.
#[test]
fn open_parameter_does_not_infer_from_the_witness() {
    let source = r#"
        use /std/{Nat, Str}
        pub concept Into(A : Type, B : Type) : pub Type {
            into(A) -> B
        }
        satisfy Into(Nat, Str) {
            into(n) => Nat/to_str(n)
        }
        pub def discard(@A : Type, x : A) -> Nat => 0;
        /std/print(Nat/to_str(discard(Into/into(1))))
        "#;

    let message = error(source).to_lowercase();
    assert!(
        message.contains("uninferred argument")
            && message.contains(
                "the 2nd argument of the witness wanted, `into(nat, ?)`, was not inferred"
            )
            && message.contains("a witness stands for `into(nat, str)`")
            && message.contains("supply it explicitly, `into/into(@...)`"),
        "unexpected report:\n{message}"
    );
}

// A key an open argument holds, where no witness agrees with what is known of it, misses for the ordinary reason: no witness stands for `Bool`, whatever the second argument would be.
#[test]
fn an_open_key_no_witness_agrees_with_reports_no_witness() {
    let source = r#"
        use /std/{Bool, Nat, Str}
        pub concept Into(A : Type, B : Type) : pub Type {
            into(A) -> B
        }
        satisfy Into(Nat, Str) {
            into(n) => Nat/to_str(n)
        }
        pub def discard(@A : Type, x : A) -> Nat => 0;
        /std/print(Nat/to_str(discard(Into/into(true))))
        "#;

    let message = error(source).to_lowercase();
    assert!(
        message.contains("no witness") && !message.contains("uninferred argument"),
        "unexpected report:\n{message}"
    );
}

// The operator concepts: `Add/add` resolves on an intrinsic type through the `/std` witness (also proving the cached-prelude replay path registers the operator concepts and their `/std` witnesses), on a user struct through a user witness, and in generic code through a local `use Add(A)` premise.
#[test]
fn syn_add_concept_resolves_everywhere() {
    let source = r#"
        use /std/{Nat, Str}
        use /std/ops/{Add}
        struct Point : pub Type { x : Nat, y : Nat }
        satisfy Add(Point) {
            add(a, b) => Point { x = Nat/add(a.x, b.x), y = Nat/add(a.y, b.y) }
        }
        pub def double(@A : Type, use Add(A), v : A) -> A => Add/add(v, v);
        def p : Point = double(Point { x = 3, y = 4 });
        def n : Nat = Add/add(20, 1);
        /std/print(Nat/to_str(Nat/add(p.x, n)))
        "#;

    assert_eq!(run(source), b"27");
}

// `Eql` and `Cmp` resolve across intrinsics with the witnesses homed beside each type — `Eql(Nat)`/`Cmp(Nat)` in `/std/Nat`, `Eql(Str)` in `/std/Str`, `Cmp(Int)` in `/std/Int` — rather than in the operator-concept facades, which keep only the concept re-exports.
#[test]
fn eql_and_cmp_resolve_across_intrinsics() {
    let source = r#"
        use /std/{Nat, Int, Bool, Str}
        use /std/ops/{Cmp, Eql}
        def a : Bool = Eql/eql(2, 2);
        def b : Bool = Eql/eql("abc", "abc");
        def c : Bool = Cmp/lt(+1, +2);
        def d : Bool = Cmp/le(3, 3);
        /std/print(Bool/to_str(Bool/and(Bool/and(a, b), Bool/and(c, d))))
        "#;

    assert_eq!(run(source), b"true");
}

// A witness declared *after* a value that uses it still resolves: the unit's witnesses are known by key before any of them elaborates, so the use-site goal finds the later `satisfy`, and the value is elaborated once the witness has been. This ordering freedom is what lets a `/std` witness live beside its type — a type module's own value functions may call an operator before the module's trailing witness block, the way `/std/Nat`'s `NonZero` uses `<` ahead of `Ord(Nat)`.
#[test]
fn forward_declared_witness_resolves() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Eqx(A : Type) : pub Type {
            eqx(A, A) -> Bool
        }
        pub def uses_eqx(a : Nat, b : Nat) -> Bool => Eqx/eqx(a, b);
        satisfy Eqx(Nat) {
            eqx(a, b) => Nat/eql(a, b)
        }
        /std/print(Bool/to_str(uses_eqx(3, 3)))
        "#;

    assert_eq!(run(source), b"true");
}

// A witness spelled through a name for its type registers where the type's own would: `Alias` is `Box`, so the witness is known under `Show(Box)` before it elaborates, and a goal written before it finds it.
#[test]
fn a_witness_spelled_through_a_name_for_its_type_is_keyed_at_the_type() {
    let source = r#"
        use /std/{Nat, Show, Str}
        pub struct Box: pub Type { value: Nat }
        def Alias: Type = Box;
        def shown: Str = Show/show(Box { value = 1 });
        satisfy Show(Alias) { show(b) => "boxed" }
        /std/print(shown)
        "#;

    assert_eq!(run(source), b"boxed");
}

// A goal's key is read off its parameter's weak-head form, and beneath a function's binders where the function's body names no former: one closed constructor is keyed alike whichever reduction spelled it, as a declaration's body and in an arm, and a body that reaches its former through a definition is keyed by the former. The witness below is the one each goal converts with.
#[test]
fn a_constructor_a_goal_computes_is_keyed_by_the_former_it_computes() {
    let source = r#"
        use /std/{Nat}
        induct Box(S : Type, A : Type) : Type | box(s : S, a : A) end
        concept Tag(F : (Type) -> Type) : Type {
            tag : Nat
        }
        def partial(F : (Type, Type) -> Type, S : Type) -> (Type) -> Type => (A) => F(S, A);
        def through(S : Type, A : Type) -> Type => Box(S, A);
        satisfy (@S : Type) -> Tag((A : Type) => Box(S, A)) {
            tag = 1
        }
        def outside : Nat = Tag/tag(@partial(Box, Nat));
        def inside(n : Nat) -> Nat =>
            match n
            | 0 => Tag/tag(@partial(Box, Nat))
            | k + 1 => k
            end;
        def defined : Nat = Tag/tag(@((A : Type) => through(Nat, A)));
        /std/print(Nat/to_str(outside + inside(0) + defined))
        "#;

    assert_eq!(run(source), b"3");
}

// Inside the item that declares it a type is the item's local, and a goal at it is keyed as the declaration it will be: a field that asks for the witness declared at its own type, at that type applied, at the constructor or at its group's other type is told that the two need one another, as one that asks at `List` of the type is. A type no witness is declared at and a parameter have no witness.
#[test]
fn a_type_is_keyed_inside_its_own_item_as_the_declaration_it_will_be() {
    let report = |types: &str, witness: &str| {
        error(&fill!(
            r#"
            use /std/{Nat, List, Option}
            concept Named(K: Type): Type { of: Type }
            concept Shaped(F: (Type) -> Type): Type { of: Type }
            ${types}
            ${witness}
            /std/print("unreachable")
            "#,
            types,
            witness
        ))
    };

    for (types, witness) in [
        (
            "struct Tree: Type { held: Named/of(@List(Tree)) }",
            "satisfy Named(List(Tree)) { of = Nat }",
        ),
        (
            "struct Tree: Type { held: Named/of(@Tree) }",
            "satisfy Named(Tree) { of = Nat }",
        ),
        (
            "induct Tree(A: Type): Type | leaf(A) | held(Named/of(@Tree(A))) end",
            "satisfy (@A: Type) -> Named(Tree(A)) { of = Nat }",
        ),
        (
            "struct Tree(A: Type): Type { item: A, held: Shaped/of(@Tree) }",
            "satisfy Shaped(Tree) { of = Nat }",
        ),
        (
            "struct Tree: Type { fruit: Option(Fruit), held: Named/of(@Fruit) } struct Fruit: Type { tree: Option(Tree) }",
            "satisfy Named(Fruit) { of = Nat }",
        ),
    ] {
        let report = report(types, witness);
        assert!(
            report.contains("need one another") && !report.contains("no witness"),
            "expected `{types}` told the cycle:\n{report}"
        );
    }

    for types in [
        "struct Tree: Type { held: Named/of(@Tree) }",
        "struct Tree(K: Type): Type { held: Named/of(@K) }",
    ] {
        let report = report(types, "satisfy Named(Nat) { of = Nat }");
        assert!(
            report.contains("no witness") && !report.contains("need one another"),
            "expected `{types}` told no witness is declared:\n{report}"
        );
    }
}

// A method named by its path is its concept's field: its call elaborates to the projection off the witness resolution finds, as an operator's does, and names no definition.
#[test]
fn a_method_called_by_its_path_is_the_projection_off_its_witness() {
    let source = r#"
        use /std/{Nat, Str, Show}
        def subject: Str = Show/show(5);
        /std/print(subject)
        "#;
    let entrypoint = source.parse::<Entrypoint>().expect("the fixture parses");
    let program = typecheck_with_prelude(&Judging::default(), &entrypoint, &RootSource::none())
        .expect("the fixture type-checks")
        .program;
    let subject = program
        .declarations
        .items
        .iter()
        .flat_map(Item::definitions)
        .find(|definition| definition.name == Global::Authored(Authored::from(["subject"])))
        .expect("the fixture declares `subject`");

    let Subterm::Apply(call) = &*subject.body else {
        panic!("`subject` is a call: {:?}", subject.body);
    };
    let show = Global::Authored(Authored::from(["std", "Show", "Show"]));
    assert!(
        matches!(&*call.head, Subterm::Proj(Proj { field: Field::Struct(concept, 0), .. }) if *concept == show),
        "the call's head is the projection of `show`: {:?}",
        call.head
    );
}

// A method passed where a function is expected is its field of the witness the expected type resolves, read where it stands.
#[test]
fn a_method_passed_as_a_value_is_its_field_of_the_witness_its_use_resolves() {
    let source = r#"
        use /std/{Nat, Str, Show, List}
        def shown: List(Str) = List/map([1, 2, 3], Show/show);
        /std/print(Str/join(shown, ", "))
        "#;

    assert_eq!(run(source), b"1, 2, 3");
}

/// A witness is held to a goal by what the goal's type is, never by how it is written, so one at an operation of its parameters, or at a parameter applied, would answer no goal, `Gap(x - y)` leaving the operands several answers though it is written with two of them, and is refused where it is declared. One at a bare parameter answers the same goals.
#[test]
fn a_witness_answers_no_goal_that_leaves_its_parameters_open() {
    let source = |declared: &str, goal: &str| {
        fill!(
            r#"
            use /std/{Nat, List}
            pub concept Tagged(T: Type): Type { tag: Nat }
            pub induct Gap: (Nat) -> Type | gap(n: Nat): (n) end
            pub struct Wrap(T: Type): Type { size: Nat }
            satisfy ${declared} { tag = 7 }
            pub def read(x: Nat, y: Nat, xs: List(Nat)) -> Nat => Tagged/tag(@${goal});
            /std/print(Nat/to_str(read(5, 3, [])))
            "#,
            declared,
            goal,
        )
    };

    for (declared, goal) in [
        ("(@a: Nat, @b: Nat) -> Tagged(Gap(a + b))", "Gap(x + y)"),
        ("(@a: Nat, @b: Nat) -> Tagged(Gap(a - b))", "Gap(x - y)"),
        ("(@a: Nat) -> Tagged(Gap(a - 3))", "Gap(x - 3)"),
        (
            "(@F: (Type) -> Type, @A: Type) -> Tagged(Wrap(F(A)))",
            "Wrap(List(Nat))",
        ),
    ] {
        let report = error(&source(declared, goal));
        let (_, head) = declared.rsplit_once("-> ").expect("a telescope");
        assert!(
            report.contains(&format!("unanswerable witness\n│  declared at: `{head}`")),
            "{report}"
        );
    }
    for (declared, goal) in [
        ("(@n: Nat) -> Tagged(Gap(n))", "Gap(x + y)"),
        ("(@n: Nat) -> Tagged(Gap(n))", "Gap(x - y)"),
        ("(@a: Nat) -> Tagged(Gap(a + 3))", "Gap(x + 3)"),
        ("(@T: Type) -> Tagged(Wrap(T))", "Wrap(List(Nat))"),
    ] {
        assert_eq!(run(&source(declared, goal)), b"7", "{declared}");
    }
}

// A witness that stands at the key a goal wants and does not fit it is told, with the argument the two part in: "no witness" alone sends its reader to declare one that is declared already. In one line the same conversion is accepted, its result being known where its first function is read.
#[test]
fn a_witness_that_does_not_fit_is_told_where_it_parts() {
    let source = |body: &str| {
        fill!(
            r#"
            use /std/{Nat, Bool, List}
            pub struct Tagged(A: Type, Tag: Type): pub Type { value: A }
            pub concept Into(F: (Type) -> Type, G: (Type) -> Type): pub Type {
                into(@A: Type, F(A)) -> G(A)
            }
            satisfy (@S: Type) -> Into((A: Type) => Tagged(A, S), List) {
                into(@_, v) => [v.value]
            }
            def count(v: Tagged(Nat, Bool)) -> Nat => ${body};
            /std/print(Nat/to_str(count(Tagged { value = 3 })))
            "#,
            body
        )
    };

    assert_eq!(run(&source("List/length(Into/into(v))")), b"1");
    // Guessed, the function is told by the guess, and the witness by its name and type alone.
    let report = error(&source("let xs = Into/into(v); List/length(xs)"));
    assert!(
        report.contains("`F` was taken as `(Tag) => Tagged(Nat, Tag)`")
            && report.contains("one is declared in the entry module:")
            && !report.contains("does not fit")
            && !report.contains("they part"),
        "{report}"
    );
    // Written out, nothing was guessed, and the two are told apart.
    let report = error(&source(
        "List/length(Into/into(@(X: Type) => Tagged(Nat, X), v))",
    ));
    for said in [
        "no witness",
        "one is declared in the entry module:",
        "it does not fit what is wanted here",
        "they part in the 1st argument:",
        "wanted: `(X",
    ] {
        assert!(report.contains(said), "expected {said:?}, got: {report}");
    }

    // A part nobody settled is not waited for where a settled one parts the two already.
    let both = |held: &str, chosen: &str| {
        fill!(
            r#"
            use /std/{Bool, List, Nat, Option}
            pub concept Both(A: Type, B: Type): pub Type { both(A, B) -> Nat }
            satisfy Both(List(Nat), Option(Nat)) { both(_, _) => 1 }
            /std/print(Nat/to_str(Both/both(${held}, Option/some(${chosen}))))
            "#,
            held,
            chosen
        )
    };
    assert_eq!(run(&both("[]", "3")), b"1");
    for held in ["[]", "[3]"] {
        let report = error(&both(held, "true"));
        assert!(
            report.contains("it does not fit what is wanted here")
                && report.contains("they part in the 2nd argument:")
                && !report.contains("it waits for"),
            "{held}: {report}"
        );
    }
}

/// A witness over a run that grows at its end answers a goal as one over a run that grows at its front does, for a list as for bytes. A goal's run that is written out, or that has one element past what nobody knows, has its last element and what stands ahead of it for the one answer there is. With two past it, `[..ys, 3, 4]` is `[..[..ys, 3], 4]` by `/std`'s lemma and by no step, and none answers. Neither is a run that ends in no element, or in another one, answered.
#[test]
fn a_witness_over_a_run_that_ends_in_an_element_answers_its_goal() {
    for (carrier, element, prefix) in [("Bytes", "Byte", "0x"), ("List(Nat)", "Nat", "")] {
        let source = |binders: &str, last: &str, goal: &str| {
            fill!(
                r#"
                use /std/{Nat, List, Bytes, Byte}
                pub concept Tagged(T: Type): Type { tag: Nat }
                pub induct Row: (${carrier}) -> Type | row(b: ${carrier}): (b) end
                satisfy (${binders}) -> Tagged(Row(${prefix}[..xs, ${last}])) { tag = 7 }
                pub def asked(@T: Type, use Tagged(T)) -> Nat => Tagged/tag(@T);
                pub def read(ys: ${carrier}) -> Nat => asked(@Row(${prefix}${goal}));
                /std/print(Nat/to_str(read(${prefix}[9])))
                "#,
                carrier,
                binders,
                prefix,
                last,
                goal,
            )
        };
        let front = format!("@xs: {carrier}");
        let any = format!("{front}, @x: {element}");

        for goal in ["[1, 2]", "[..ys, 3]", "[1, ..ys, 3]"] {
            assert_eq!(run(&source(&any, "x", goal)), b"7", "{carrier}: {goal}");
        }
        for (binders, last, goal) in [
            (&any, "x", "[]"),
            (&any, "x", "[..ys, 3, 4]"),
            (&front, "4", "[..ys, 3]"),
        ] {
            let report = error(&source(binders, last, goal));
            assert!(
                report.contains("no witness"),
                "{carrier}, {last}: {goal}: {report}"
            );
        }
    }
}
