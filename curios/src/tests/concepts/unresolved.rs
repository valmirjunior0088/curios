//! A goal no witness answers: what the refusal names — the concept, the key, the call, the premise and the type.

use crate::test_support::*;

// No witness registered for the goal's head: a resolution-time error.
#[test]
fn missing_witness_is_an_error() {
    let source = r#"
        use /std/{Nat, Bool, Str}
        pub concept Show(A : Type) : pub Type {
            show(A) -> Str
        }
        satisfy Show(Nat) {
            show(n) => Nat/to_str(n)
        }
        let b : Bool = true;
        /std/print(Show/show(b))
        "#;

    let report = error(source);
    assert!(
        report.contains("no witness") && report.contains("wanted: `Show(Bool)`"),
        "{report}"
    );
}

// A missing operator witness used in an inductive's constructor *index type* once surfaced as a bare `?m ≡ ?n` metavariable mismatch: the constructor is elaborated twice, and reconciling the two elaborations parks a conversion between their (unsolvable) witness holes. It is now reported as the unresolved witness it is, naming the concept, the key, and the `+` that needed it.
#[test]
fn missing_witness_in_constructor_index_names_the_concept() {
    let source = r#"
        use /std/{Nat}
        use /std/ops/{Add}
        pub struct Wrap : pub Type { n : Nat }
        pub induct Foo : (w : Wrap) -> pub Type
        | mk(@w : Wrap, prev : Foo(w)) : (w + w)
        end
        /std/print("no")
        "#;

    let message = error(source);
    assert!(message.contains("witness"), "got: {message}");
    assert!(message.contains("Add(Wrap)"), "got: {message}");
}

// Which call needs the witness. A curried application — every partial application, and `Fmt/print(fmt)(a)(b)` in particular — heads its outer apply with another apply, so reading only the outermost node named nothing for exactly the calls a reader most needs identified.
//
// The argument is a *labeled* tuple deliberately: `/std/tuple` shows every positional shape, and labels are part of a tuple type's identity, so the labeled product is what still has no `Show`.
#[test]
fn a_missing_witness_names_a_curried_head_by_its_innermost_reference() {
    let source = r#"
        use /std/{Nat, Bool, Fmt}
        let s = Fmt/print("issue % -> %")(42)((x = 1, y = true));
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("needed by `Fmt/print`"),
        "expected the head named through the spine:\n{report}"
    );
}

// A call whose head is no name, as a field's function is called, has nothing to quote: the report stands at the argument and says whose it is in words.
#[test]
fn an_argument_of_a_field_s_function_is_told_as_the_function_called_here() {
    let source = r#"
        use /std/{Nat, Str}
        struct Step: Type { run: (n: Nat) -> Str }
        let go(step: Step) -> Str => step.run("x");
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("checked as `n`, the 1st argument of the function called here"),
        "{report}"
    );
}

// Which function needs the witness where a declaration is passed as a value: its hidden members are filled where it is checked against the function type it is passed at, and the refusal names the declaration the reader wrote, as it names a local passed so.
#[test]
fn a_missing_witness_names_a_declaration_passed_as_a_value() {
    let source = r#"
        use /std/{Nat}
        pub struct Region: Type { size: Nat }
        pub concept Opened(s: Region): Type { }
        pub struct At(s: Region, A: Type): Type { value: A }
        pub let open(@s: Region, use Opened(s), n: Nat) -> At(s, Nat) => At { value = n };
        pub let run(f: (Nat) -> At(Region { size = 0 }, Nat)) -> Nat => f(0).value;
        let _ = run(open);
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("needed by `open` for its 1st `use` premise"),
        "expected the declaration named:\n{report}"
    );
}

// Which premise needs it. A `use` parameter is anonymous by design — `let` and `satisfy` sugar declare one without a name — so naming the binder reported `_` for every premise a program actually writes. A premise that is about an argument the call writes is named by that argument, and stands at it: what the reader wrote is the argument, and the wanted line says which concept it lacks.
//
// The argument is a *labeled* tuple for the reason above: the positional shapes all have a `Show`.
#[test]
fn a_missing_witness_names_the_argument_its_premise_is_about() {
    let source = r#"
        use /std/{Nat, Bool, Show, Str}
        let f(@A : Type, use Show(A), a : A) -> Str => Show/show(a);
        let s : Str = f((x = 1, y = true));
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("needed by `f` for this argument") && report.contains("[error] 4:25"),
        "expected the premise named by its argument, at it:\n{report}"
    );
}

// A premise no written argument is about is named by its position, and the position is a position, not a decoration: a head with two premises whose *second* is the unsatisfied one says so, which is the whole reason a number beats a name here.
#[test]
fn a_later_premise_is_named_by_its_own_position() {
    let source = r#"
        use /std/{Nat, Str, Show}
        use /std/ops/{Eql}
        induct T : pub Type | t() end
        satisfy Show(T) { show(x) => "t", }
        let g(@A : Type, use Show(A), use Eql(A)) -> Str => "g";
        let s : Str = g(@T);
        /std/print("unreachable")
        "#;

    let report = error(source);
    assert!(
        report.contains("needed by `g` for its 2nd `use` premise"),
        "expected the second premise named as the second:\n{report}"
    );
}

#[test]
fn a_missing_witness_over_a_nominal_type_spells_its_name() {
    // A goal is rendered as every report renders a type, so a nominal type in it is spelled by its name.
    let report = error(
        r#"
        use /std/{Str, Spell}
        induct Opaque: pub Type | o() end
        let spelled: Str = Spell/spell(Opaque/o());
        /std/print(spelled)
        "#,
    );
    assert!(report.contains("wanted: `Spell(Opaque)`"), "{report}");
}

// A premise a witness could not have discharged is named by the witness that needed it. A witness is anonymous, so its minted name is nothing a reader can find; its concept and the head it occupies are what coherence names it by.
#[test]
fn a_missing_premise_names_the_witness_that_needed_it() {
    let report = error(
        r#"
        use /std/{Nat, Str, Show, List}
        struct Foo: Type { Nat }
        let s: Str = Show/show([Foo { 1 }]);
        /std/print("unreachable")
        "#,
    );
    assert!(
        report.contains(
            "wanted: `Show(Foo)`\n│  needed by the witness of `Show` for head `List` for its 1st `use` premise"
        ) && !report.contains("witness~"),
        "{report}"
    );
}

// A `use` premise that lets a call take a written argument is named by that argument and stands at it: a format's place asks for a `Show` witness in a type the format computes, where no premise is written to name.
#[test]
fn a_premise_that_takes_an_argument_stands_at_the_argument() {
    let source = "use /std/{Nat, Fmt}\nstruct Point: Type { x: Nat, y: Nat }\nFmt/print(\"%\\n\")(Point { x = 1, y = 2 })\n";

    let report = error(source);
    assert!(
        report.contains("wanted: `/std/Show(Point)`")
            && report.contains("needed by `Fmt/print` for this argument")
            && report.contains("[error] 3:18"),
        "{report}"
    );
}
