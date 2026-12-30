//! What a representation exposes and to whom: private construction and projection, public signatures, and the plumbing user code may not reach.

use {crate::test_support::*, curios_common::fill};

// Constructing a private-representation struct from outside its declaring module is rejected (`PrivateRepresentation`).
#[test]
fn struct_private_construction_rejected() {
    let source = r#"
        use /std/{Nat}
        mod Celsius {
            use /std/{Nat}
            pub struct Celsius : Type { Nat }
        }
        def c : Celsius/Celsius = Celsius/Celsius { 42 };
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("representation"),
        "unexpected error: {error}"
    );
}

// Projecting a private-representation struct's field from outside its module is rejected (`PrivateField`), even when the value was obtained legitimately.
#[test]
fn struct_private_projection_rejected() {
    let source = r#"
        use /std/{Nat}
        mod Celsius {
            use /std/{Nat}
            pub struct Celsius : Type { Nat }
            pub def of_nat(n : Nat) -> Celsius => Celsius { n };
        }
        def c : Celsius/Celsius = Celsius/of_nat(42);
        /std/print(Nat/to_str(c.0))
        "#;

    let error = error(source);
    assert!(
        error.contains("field") && error.contains("private"),
        "unexpected error: {error}"
    );
}

// What `arm`, written outside the module that declares `Celsius` and `Temp` with their representations private, is refused with.
fn refused_outside(arm: &str) -> String {
    error(&fill!(
        "use /std/{Nat}
        mod Celsius {
            use /std/{Nat}
            pub struct Celsius : Type { Nat }
            pub def of_nat(n : Nat) -> Celsius => Celsius { n };
            pub induct Temp : Type
            | celsius(Nat)
            end
        }
        def f(c : Celsius/Celsius, t : Celsius/Temp) -> Nat =>
            match (c, t)
            | ${arm}
            end;
        /std/print(Nat/to_str(f(Celsius/of_nat(42), Celsius/Temp/celsius(42))))",
        arm,
    ))
}

// A structure pattern takes its representation apart whether or not it reads a field, so outside the declaring module's subtree it is refused as a family's pattern is, in the representation's words and before its fields are counted (`PrivateRepresentation`).
#[test]
fn a_structure_pattern_outside_its_subtree_is_refused_as_a_familys_pattern_is() {
    for (arm, closed) in [
        ("(_, celsius(_)) => 0", "Celsius/Temp"),
        ("(Celsius/Celsius { _ }, _) => 0", "Celsius/Celsius"),
        ("(Celsius/Celsius { _, _ }, _) => 0", "Celsius/Celsius"),
        ("(Celsius/Celsius { n }, _) => n", "Celsius/Celsius"),
    ] {
        let refused = refused_outside(arm);

        assert!(
            refused.contains(&format!(
                "only the module of `{closed}` and those below may see inside it"
            )),
            "`{arm}`: {refused}"
        );
    }
}

// A `pub` item's signature may not expose a private sibling: the reference resolves through lexical scope (no publicness walk), so a dedicated interface audit closes the gap.
#[test]
fn pub_signature_exposing_private_sibling_is_rejected() {
    let source = r#"
        use /std/{Nat}
        mod M {
            use /std/{Nat}
            struct Secret : Type { Nat }
            pub def f(s : Secret) -> Nat => 1;
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("names the private `Secret`"),
        "unexpected error: {error}"
    );
}

// The other privately-resolvable path: an item inside the module's own private child (the head segment resolves lexically, so resolution never checked the child's visibility). `T` reaches only `M`'s subtree while `g` reaches the whole program, so the audit names `T`, and the module that keeps it there: `T` is `pub` already, and writing `pub` on it again is no way out.
#[test]
fn pub_signature_exposing_private_child_module_is_rejected() {
    let source = r#"
        use /std/{Nat}
        mod M {
            mod Inner {
                use /std/{Nat}
                pub struct T : pub Type { n : Nat }
            }
            use Inner/{T}
            pub def g(t : T) -> T => t;
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("names `T`\n│  `T` is in the private module `/M/Inner`")
            && error.contains(
                "mark `/M/Inner` `pub`\n│  or re-export `T` beside `g`\n│  or make `g` private"
            ),
        "unexpected error: {error}"
    );
}

// An unsealed pub concept's field types are interface (its representation is public), superclass edges included.
#[test]
fn pub_concept_with_private_superclass_is_rejected() {
    let source = r#"
        use /std/{Nat, Bool}
        mod M {
            use /std/{Bool}
            concept Hidden(A : Type) : pub Type {
                h(A) -> Bool
            }
            pub concept Loud(A : Type) : pub Type {
                use Hidden(A),
                l(A) -> Bool
            }
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

// A *sealed* pub concept's fields are not interface — a private superclass is a hidden implementation obligation, discharged by resolution without the consumer ever naming it (the sealed-trait-with-private-supertrait idiom).
#[test]
fn sealed_pub_concept_with_private_superclass_is_accepted() {
    let source = r#"
        use /std/{Nat, Bool}
        mod M {
            use /std/{Bool}
            concept Hidden(A : Type) : Type {
                h(A) -> Bool
            }
            pub concept Loud(A : Type) : Type {
                use Hidden(A),
                l(A) -> Bool
            }
        }
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// A sealed pub concept's methods are called by their paths everywhere, so a private type in one's signature is rejected as an unsealed concept's is.
#[test]
fn sealed_pub_concept_with_private_method_type_is_rejected() {
    let source = r#"
        use /std/{Nat}
        mod M {
            use /std/{Nat}
            struct Secret : pub Type { Nat }
            pub concept Sealed(A : Type) : Type {
                name() -> Secret,
            }
            satisfy Sealed(Nat) { name() => Secret { 7 } }
        }
        let got = /M/Sealed/name(@Nat);
        /std/print(Nat/to_str(got.0))
        "#;

    let error = error(source);
    assert!(
        error.contains("the public `Sealed` names the private `Secret`"),
        "unexpected error: {error}"
    );
}

// A pub inductive's constructors are its interface: a private payload type is rejected.
#[test]
fn pub_inductive_with_private_payload_type_is_rejected() {
    let source = r#"
        use /std/{Nat}
        mod M {
            induct Secret : Type
            | mk()
            end
             pub induct Box : pub Type
            | wrap(Secret)
            end
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("names the private `Secret`"),
        "unexpected error: {error}"
    );
}

// An opaque struct's field types are not interface, while an inner-`pub` struct's fields are.
#[test]
fn hidden_struct_fields_are_not_interface_but_exposed_fields_are() {
    let hidden = r#"
        use /std/{Nat}
        mod M {
            use /std/{Nat}
            struct Secret : pub Type { n : Nat }
            pub struct Opaque : Type { Secret }
            pub def mk() -> Opaque => Opaque { Secret { n = 1 } };
        }
        let o = M/mk();
        /std/print("ok")
        "#;
    assert_eq!(run(hidden), b"ok");

    let exposed = r#"
        use /std/{Nat}
        mod M {
            use /std/{Nat}
            struct Secret : pub Type { n : Nat }
            pub struct Open : pub Type { s : Secret }
        }
        /std/print("no")
        "#;
    let error = error(exposed);
    assert!(
        error.contains("names the private `Secret`"),
        "unexpected error: {error}"
    );
}

// A private representation is transparent within its declaring module's subtree: a descendant may construct and project it, so an abstraction can be implemented across several files without exporting its representation.
#[test]
fn struct_private_representation_open_in_descendant() {
    let source = r#"
        use /std/{Nat}
        mod Celsius {
            use /std/{Nat}
            pub struct Celsius : Type { Nat }
            pub mod Build {
                use /std/{Nat}
                use /Celsius/{Celsius}
                pub def of_nat(n : Nat) -> Celsius => Celsius { n };
                pub def to_nat(c : Celsius) -> Nat => c.0;
            }
        }
        /std/print(Nat/to_str(Celsius/Build/to_nat(Celsius/Build/of_nat(42))))
        "#;

    assert_eq!(run(source), b"42");
}

// The relaxation is downward only. A sibling subtree is outside the declaring module, so its representation stays opaque there.
#[test]
fn struct_private_representation_closed_to_siblings() {
    let source = r#"
        use /std/{Nat}
        mod Owner {
            pub mod Celsius {
                use /std/{Nat}
                pub struct Celsius : Type { Nat }
            }
            pub mod Other {
                use /std/{Nat}
                use /Owner/Celsius/{Celsius}
                pub def of_nat(n : Nat) -> Celsius => Celsius { n };
            }
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("representation"),
        "unexpected error: {error}"
    );
}

// An opaque inductive is eliminable throughout its declaring subtree, matching the struct rule — the whole family of eliminators moves together.
#[test]
fn opaque_inductive_is_eliminable_in_a_descendant() {
    let source = r#"
        use /std/{Nat, Bool}
        mod Flag {
            use /std/{Nat, Bool}
            pub induct Flag : Type
            | on()
            | off()
            end
            pub def on : Flag = Flag/on();
            pub mod Read {
                use /std/{Nat}
                use /Flag/{Flag}
                pub def to_nat(f : Flag) -> Nat =>
                    match f
                    | on() => 42
                    | off() => 0
                    end;
            }
        }
        /std/print(Nat/to_str(Flag/Read/to_nat(Flag/on)))
        "#;

    assert_eq!(run(source), b"42");
}

// `/std/Io/Future` publishes its operations while keeping the box its value is held in private.
#[test]
fn async_future_plumbing_is_not_reachable_from_user_code() {
    let source = r#"
        use /std/{Nat, Box, Option, Io}
        def _held(f: Io/Future(Nat)) -> Box(Option(Nat)) => f.0;
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("private field") && error.contains("may read `0`"),
        "unexpected error: {error}"
    );
}

// `/std` re-exports a `/sys` carrier's type without the module it heads, and names the operations it means a program to call: the rest of the module, the driver's `Io/advance` among them, is out of a program's reach, while the facade's own names stay in it.
#[test]
fn a_sys_operation_the_library_does_not_name_is_out_of_reach() {
    let error = error("use /std/{Io}\nlet _x = Io/Io/advance;\n/std/print(\"no\")");
    assert!(
        error.contains("`/std/Io` has no module `Io`"),
        "unexpected error: {error}"
    );

    let source = r#"
        use /std/{Option, Nat, Io}
        let _x = Option/some(1);
        let _y: Io(Nat) = Io/pure(1);
        let _z = /std/Bool/True/qed();
        /std/print("held")
        "#;
    assert_eq!(run(source), b"held");
}

// A string literal's proof of validity is `True/qed()`, which `/std/Bool` shows by exporting the `True` it holds: a public signature holding a literal is audited as seeing it, as a written `True/qed()` is.
#[test]
fn a_public_signature_may_hold_a_string_literal_and_a_written_qed() {
    let source = r#"
        use /std/{Eq}
        use /std/Bool/{True}
        pub def same: Eq()("a", "a") = Eq/refl();
        pub def shown: Eq()(True/qed(), True/qed()) = Eq/refl();
        /std/print("held")
        "#;

    assert_eq!(run(source), b"held");
}

/// A program whose module `Box` declares a structure of `fields`, its representation `kept` or open, and `written` beside it.
fn beside_a_box(representation: &str, fields: &str, written: &str) -> String {
    outside_a_box(representation, fields, written, "")
}

/// [`beside_a_box`], with `outside` written outside the module.
fn outside_a_box(representation: &str, fields: &str, written: &str, outside: &str) -> String {
    fill!(
        "use /std/{Nat, Io}
        mod Box {
            use /std/{Nat, Eq, Option}
            use /std/Bool/{Holds}
            pub struct Box: ${representation} { ${fields} }
            ${written}
        }
        ${outside}
        Io/pure(())",
        representation,
        fields,
        written,
        outside,
    )
}

/// A field of a kept representation written in what a declaration states to a reader who may not read it refuses the declaration, however it is read, and is accepted where the representation is open.
#[test]
fn a_public_signature_reads_no_field_its_callers_may_not() {
    const LABELLED: &str = "port: Nat/Below(10)";
    for (fields, field, written) in [
        (
            LABELLED,
            "port",
            "pub def need(b: Box, @_: Holds(b.port.number < 10)) -> Nat => 0;",
        ),
        (
            LABELLED,
            "port",
            "pub def below(b: Box) -> Holds(b.port.number < 10) => b.port.below;",
        ),
        (
            "Nat/Below(10)",
            "0",
            "pub def below(b: Box) -> Holds(b.0.number < 10) => b.0.below;",
        ),
        (
            LABELLED,
            "port",
            "pub def need(b: Box, @_: Holds((match b | Box { port } => port.number end) < 10)) -> Nat => 0;",
        ),
        (
            LABELLED,
            "port",
            "pub struct Open: pub Type { of: Box, low: Holds(of.port.number < 10) }",
        ),
        (
            LABELLED,
            "port",
            "pub induct Low: pub Type | low(of: Box, small: Holds(of.port.number < 10)) end",
        ),
        (
            LABELLED,
            "port",
            "pub struct Shut(b: Box, low: Holds(b.port.number < 10)): Type { n: Nat }",
        ),
        (
            LABELLED,
            "port",
            "struct Open: pub Type { of: Box, low: Holds(of.port.number < 10) }
            pub def Shown: Type = Open;",
        ),
    ] {
        let refused = typecheck(&beside_a_box("Type", fields, written)).expect_err(written);
        assert!(
            refused.contains("private field exposed"),
            "{written}: {refused}"
        );
        assert!(
            refused.contains(&format!("may read `{field}`")),
            "{written}: {refused}"
        );
        // An open representation may be kept, a type's parameters are seen however it is, and what is seen through an alias is told of by the alias.
        assert_eq!(
            refused.contains("keep the representation of"),
            written.contains(": pub Type"),
            "{written}: {refused}"
        );
        assert_eq!(
            refused.contains("make `Shown` private"),
            written.contains("Shown"),
            "{written}: {refused}"
        );
        assert_eq!(
            typecheck(&beside_a_box("pub Type", fields, written)),
            Ok(()),
            "{written}"
        );
    }
}

/// A value of a kept representation built in what a declaration states, or one taken apart there, refuses the declaration as a field read there does, and says what to write instead.
#[test]
fn a_public_signature_neither_builds_nor_takes_apart_what_is_closed_to_its_callers() {
    const LIGHT: &str = "pub induct Light: KEPT | on() | off() end";
    for (declared, written, [does, instead]) in [
        (
            "",
            "pub def same(b: Box, p: Eq()(b, Box { port = Nat/Below/of(3) })) -> Nat => 0;",
            ["builds a `Box`", "build it in a function"],
        ),
        (
            "",
            "pub def same(b: Box, p: Eq()(b, Box { ..b, port = Nat/Below/of(3) })) -> Nat => 0;",
            ["builds a `Box`", "build it in a function"],
        ),
        (
            LIGHT,
            "pub def lit(l: Light, @_: Holds(match l | on() => true | off() => false end)) -> Nat => 0;",
            ["takes a `Light` apart", "take it apart in a function"],
        ),
        (
            "pub induct Never: KEPT end",
            "pub def none(n: Never, p: Eq()(0, match n end)) -> Nat => 0;",
            ["takes a `Never` apart", "take it apart in a function"],
        ),
        (
            "",
            "pub def same(b: Box, @_: Holds(match b | Box {} => true end)) -> Nat => 0;",
            ["takes a `Box` apart", "take it apart in a function"],
        ),
        // A structure that is open states its fields, and may keep them instead.
        (
            LIGHT,
            "pub struct Lit: pub Type { of: Light, lit: Holds(match of | on() => true | off() => false end) }",
            ["takes a `Light` apart", "keep the representation of"],
        ),
        // A dictionary written out builds its concept, which a sealed one keeps to its module.
        (
            "pub concept Low(A: Type): KEPT { low() -> Nat }",
            "pub def same(l: Low(Nat), p: Eq()(l, Low { low() => 1 })) -> Nat => 0;",
            ["builds a `Low`", "build it in a function"],
        ),
    ] {
        let source = |representation: &str| {
            let written = format!("{declared} {written}").replace("KEPT", representation);
            beside_a_box(representation, "port: Nat/Below(10)", &written)
        };
        let refused = typecheck(&source("Type")).expect_err(written);
        for part in ["private representation exposed", does, instead] {
            assert!(refused.contains(part), "{written}: {refused}");
        }
        assert_eq!(typecheck(&source("pub Type")), Ok(()), "{written}");
    }
}

/// A concept's method is called by its path wherever the concept is seen, so what its type reads is held to the concept's readers, whether or not the concept is sealed. A superclass is no part of what a sealed concept states.
#[test]
fn a_concepts_method_reads_no_field_its_callers_may_not() {
    const ROW: &str =
        "def row(A: Type, use /Box/Low(A), a: A, b: /Box/Box) -> Nat => /Box/Low/low(a, b);";
    for sealed in ["Type", "pub Type"] {
        let method = fill!(
            "pub concept Low(A: Type): ${sealed} { low(a: A, b: Box, @_: Holds(b.port.number < 10)) -> Nat }",
            sealed
        );
        let kept = beside_a_box("Type", "port: Nat/Below(10)", &method);
        let refused = typecheck(&kept).expect_err(sealed);
        assert!(
            refused.contains("private field exposed") && refused.contains("make `Low` private"),
            "{sealed}: {refused}"
        );
        assert!(
            !refused.contains("keep the representation of"),
            "{sealed}: {refused}"
        );
        // Where the representation is open, whoever calls the method reads the field, and its bound is found.
        let open = outside_a_box("pub Type", "port: Nat/Below(10)", &method, ROW);
        assert_eq!(typecheck(&open), Ok(()), "{sealed}");
    }

    let superclass = "concept Small(n: Nat): Type { small() -> Nat }
        pub concept Low(b: Box): Type { use Small(b.port.number), low() -> Nat }";
    let source = beside_a_box("Type", "port: Nat/Below(10)", superclass);
    assert_eq!(typecheck(&source), Ok(()));
}

/// A witness is handed to whoever sees its concept and what its head names, so a premise it states is held to them, and to nobody where one of the two is private.
#[test]
fn a_witness_states_no_private_field_to_who_resolves_it() {
    for (concept, tag, seen) in [
        ("pub ", "pub ", true),
        ("pub ", "", false),
        ("", "pub ", false),
    ] {
        let source = |representation: &str| {
            let written = fill!(
                "${concept}concept C(A: Type): pub Type { c() -> Nat }
                 ${tag}struct Tag(b: Box): pub Type { n: Nat }
                 satisfy (@b: Box, @_: Holds(b.port.number < 10)) -> C(Tag(b)) { c() => 0 }",
                concept,
                tag
            );
            beside_a_box(representation, "port: Nat/Below(10)", &written)
        };
        assert_eq!(typecheck(&source("pub Type")), Ok(()), "{concept}{tag}");
        if !seen {
            assert_eq!(typecheck(&source("Type")), Ok(()), "{concept}{tag}");
            continue;
        }
        let refused = typecheck(&source("Type")).expect_err("the premise reads a private field");
        for part in [
            "private field exposed",
            "what the witness of",
            "or make its concept private, or a type its head names",
        ] {
            assert!(refused.contains(part), "{refused}");
        }
    }
}

/// Whoever asks for a witness writes the type it is at, so one at a type that holds a private one, however deep, is asked for by nobody outside, whatever its key's outer name; and one at a type somebody outside can write, by its parts or by a public name that comes to it, is held to them.
#[test]
fn a_witness_at_a_type_that_holds_a_private_one_is_asked_for_by_nobody_outside() {
    for (at, seen) in [
        ("Tag(b)", false),
        ("Option(Tag(b))", false),
        ("/std/List(Tag(b))", false),
        ("/std/List(Option(Tag(b)))", false),
        ("{Tag(b), Nat}", false),
        ("Hidden(b)", false),
        ("Open(b)", true),
        ("/std/List(Open(b))", true),
        ("{Open(b), Nat}", true),
        // A private name for what anybody can write, a public one for a private type, and one that comes to it.
        ("Short(b)", true),
        ("Option(Named(b))", true),
        ("Pair(b)", true),
    ] {
        let source = |representation: &str| {
            let written = fill!(
                "pub concept C(A: Type): pub Type { c() -> Nat }
                 struct Tag(b: Box): pub Type { n: Nat }
                 struct Under(b: Box): pub Type { n: Nat }
                 pub struct Open(b: Box): pub Type { n: Nat }
                 def Hidden(b: Box) -> Type => /std/List(Tag(b));
                 def Short(b: Box) -> Type => /std/List(Open(b));
                 pub def Named(b: Box) -> Type => Under(b);
                 pub def Pair(b: Box) -> Type => {Under(b), Nat};
                 satisfy (@b: Box, @_: Holds(b.port.number < 10)) -> C(${at}) { c() => 0 }",
                at
            );
            beside_a_box(representation, "port: Nat/Below(10)", &written)
        };
        assert_eq!(typecheck(&source("pub Type")), Ok(()), "{at}");
        match seen {
            true => {
                let refused = typecheck(&source("Type")).expect_err(at);
                assert!(refused.contains("private field exposed"), "{at}: {refused}");
            }
            false => assert_eq!(typecheck(&source("Type")), Ok(()), "{at}"),
        }
    }

    // One at a type of nobody's in the module is asked for by whoever sees the concept.
    let source = |representation: &str| {
        beside_a_box(
            representation,
            "port: Nat/Below(10)",
            "pub concept C(A: Type): pub Type { c() -> Nat }
             def one() -> Box => Box { port = Nat/Below/of(3) };
             satisfy (@_: Holds(one().port.number < 10)) -> C(/std/List(Nat)) { c() => 0 }",
        )
    };
    assert_eq!(typecheck(&source("pub Type")), Ok(()));
    let refused = typecheck(&source("Type")).expect_err("the premise reads a private field");
    assert!(refused.contains("private field exposed"), "{refused}");
}

/// A public definition that is a type states the type it writes, whatever heads that: a declaration, a type of the language's own, or nothing, as a tuple type and a function's have none, and in a `let` as past it. What else it names is its module's: a function a proposition is computed by, and a proof that an argument of a computed type takes.
#[test]
fn a_public_type_states_every_type_it_writes() {
    let source = |tag: &str, written: &str| {
        beside_a_box(
            "pub Type",
            "port: Nat/Below(10)",
            &fill!(
                "${tag} Tag(b: Box): pub Type { n: Nat }
                 def tag(b: Box) -> Tag(b) => Tag { n = 3 };
                 def fits(b: Box) -> /std/Bool => b.port.number < 3;
                 def count(b: Box) -> Nat => b.port.number;
                 def fitted(b: Box) -> Holds(b.port.number < 10) => b.port.below;
                 def Chosen(b: Box, @_: Holds(b.port.number < 10)) -> Type => match b.port.number | 0 => Nat | _ => {} end;
                 pub def Stated(b: Box) -> ${written};",
                tag,
                written
            ),
        )
    };
    for written in [
        "Type => Option(Tag(b))",
        "Type => /std/List(Tag(b))",
        "Type => {Tag(b), Nat}",
        "Type => (Tag(b)) -> Nat",
        "Type => let T: Type = Tag(b); Option(T)",
        "Type => match fits(b) | true => Tag(b) | false => Nat end",
        "Prop => /std/Eq(@Tag(b))(tag(b), tag(b))",
    ] {
        let refused = typecheck(&source("struct", written)).expect_err(written);
        assert!(
            refused.contains("private item exposed") && refused.contains("names the private `Tag`"),
            "{written}: {refused}"
        );
        assert_eq!(
            typecheck(&source("pub struct", written)),
            Ok(()),
            "{written}"
        );
    }

    for written in [
        "Prop => Holds(fits(b))",
        "Type => Chosen(b, @fitted(b))",
        "Type => /std/List/Sized(Nat, count(b))",
        "Type => /std/List/Sized(Nat, b.port.number)",
        "Type => match fits(b) | true => Nat | false => {} end",
        "Type => let (c, _) = (b, b); Tag(c)",
        "Type => match ((t: Tag(b)) => t.n)(tag(b)) | 0 => Nat | _ => {} end",
        "Type => match fits(b) | true => let t: Tag(b) = tag(b); /std/List/Sized(Nat, t.n) | false => Nat end",
    ] {
        assert_eq!(typecheck(&source("struct", written)), Ok(()), "{written}");
    }

    let refused = typecheck(&source("struct", "Type => Option(Chosen(b, @fitted(b)))"))
        .expect_err("`Chosen` is a type, computed as it is");
    assert!(
        refused.contains("private item exposed") && refused.contains("names the private `Chosen`"),
        "{refused}"
    );
}

/// What a definition's body reads is not what it states: a proposition over a private field is stated by its name, proved in the module and carried by whoever may not read the field.
#[test]
fn a_proposition_over_a_private_field_is_carried_by_who_may_not_read_it() {
    let source = outside_a_box(
        "Type",
        "port: Nat/Below(10)",
        "pub def Small(b: Box) -> Prop => Holds(b.port.number < 10);
         pub def small(b: Box) -> Small(b) => b.port.below;
         pub def at(b: Box, @_: Small(b)) -> Nat => b.port.number;",
        "def row(b: /Box/Box) -> Nat => /Box/at(b, @/Box/small(b));",
    );
    assert_eq!(typecheck(&source), Ok(()));
}

/// What reads the field where only its readers see it, or reads it through a function, is accepted, and so is a read nobody wrote: a proof the elaborator found, and an implicit solved through a function's body.
#[test]
fn a_signature_that_states_no_private_field_is_accepted() {
    for written in [
        "mod Pick {
            use /std/{Nat}
            use /std/Bool/{Holds}
            pub concept Pick(A: Type): Type { pick(A) -> Nat/Below(10) }
            pub def need(A: Type, use /Box/Pick/Pick(A), a: A, @_: Holds(/Box/Pick/Pick/pick(a).number < 10)) -> Nat => 0;
         }",
        "mod Pick {
            use /std/{Nat}
            use /std/Bool/{Holds}
            pub concept Pick(A: Type): Type { pick(A) -> Nat/Below(10) }
            pub def need(A: Type, held: /Box/Pick/Pick(A), a: A, @_: Holds(held.pick(a).number < 10)) -> Nat => 0;
         }",
        "def need(b: Box, @_: Holds(b.port.number < 10)) -> Nat => 0;",
        "mod Beneath { use /std/{Nat} use /std/Bool/{Holds} def need(b: /Box/Box, @_: Holds(b.port.number < 10)) -> Nat => 0; }",
        "pub struct Shut: Type { of: Box, low: Holds(of.port.number < 10) }",
        "struct Open: pub Type { of: Box, low: Holds(of.port.number < 10) }",
        "pub def port(b: Box) -> Nat => b.port.number;
         pub def need(b: Box, @_: Holds(port(b) < 10)) -> Nat => 0;
         pub def below(b: Box) -> Holds(port(b) < 10) => b.port.below;",
        "pub def number(b: Box) -> Nat => b.port.number;
         pub def ten(n: Nat, @_: Holds(n < 10)) -> Nat => n;
         pub def same(b: Box) -> Eq()(ten(number(b)), ten(number(b))) => Eq/refl();",
        "pub def shown(b: Box) -> Option(Nat) => Option/some(b.port.number);
         pub def inner(@n: Nat, p: Eq()(Option/some(n), Option/some(n))) -> Nat => 0;
         pub def read(b: Box, p: Eq()(shown(b), shown(b))) -> Eq()(inner(p), 0) => Eq/refl();",
    ] {
        let source = beside_a_box("Type", "port: Nat/Below(10)", written);
        assert_eq!(typecheck(&source), Ok(()), "{written}");
    }
}

/// A field read off a declaration is one term wherever it is written, and each signature of a recursion that writes it answers for it: the public member is refused where a private one, elaborated ahead of it, wrote the same read.
#[test]
fn a_field_read_off_a_declaration_is_answered_for_by_each_signature_that_writes_it() {
    const RECURSION: &str = "pub def config: Box = Box { port = Nat/Below/of(3) };
            def first(n: Nat, low: Holds(config.port.number < 10)) -> Nat =>
                match n | 0 => 0 | p + 1 => second(p, low) end;
            pub def second(n: Nat, low: Holds(config.port.number < 10)) -> Nat =>
                match n | 0 => 0 | p + 1 => first(p, low) end;";
    let within = |representation| beside_a_box(representation, "port: Nat/Below(10)", RECURSION);

    let refused = typecheck(&within("Type")).expect_err("`second` states a private field");
    assert!(refused.contains("private field exposed"), "{refused}");
    assert!(refused.contains("second"), "{refused}");
    assert_eq!(typecheck(&within("pub Type")), Ok(()));
}

/// A re-export's refusal spells what it names as a module that re-exports it writes it, and not by an import of the program's own body, which that module does not have.
#[test]
fn a_re_exports_refusal_spells_by_no_import_of_the_programs_body() {
    let source = r#"
        use outer/{a}
        mod outer {
            pub mod a {
                mod kept {
                    pub struct Tag: pub Type { n: /std/Nat }
                    pub def Open: Type = /std/Option(Tag);
                }
                pub mod shown { pub use /outer/a/kept/{Open} }
            }
        }
        /std/Io/pure(())
    "#;

    let error = error(source);

    assert!(
        error.contains("the public `/outer/a/shown/Open` names `/outer/a/kept/Tag`"),
        "{error}"
    );
}
