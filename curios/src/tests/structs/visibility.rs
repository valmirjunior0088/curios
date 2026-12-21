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
        let c : Celsius/Celsius = Celsius/Celsius { 42 };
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
            pub let of_nat(n : Nat) -> Celsius => Celsius { n };
        }
        let c : Celsius/Celsius = Celsius/of_nat(42);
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
            pub let of_nat(n : Nat) -> Celsius => Celsius { n };
            pub induct Temp : Type
            | celsius(Nat)
            end
        }
        let f(c : Celsius/Celsius, t : Celsius/Temp) -> Nat =>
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
            refused.contains(&format!("the representation of `{closed}` is private")),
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
            pub let f(s : Secret) -> Nat => 1;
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
            pub let g(t : T) -> T => t;
        }
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("names `T` in its signature\n│  `T` is in the private module `/M/Inner`")
            && error
                .contains("mark `/M/Inner` `pub`, re-export `T` beside `g`, or make `g` private"),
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
            pub let mk() -> Opaque => Opaque { Secret { n = 1 } };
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
                pub let of_nat(n : Nat) -> Celsius => Celsius { n };
                pub let to_nat(c : Celsius) -> Nat => c.0;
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
                pub let of_nat(n : Nat) -> Celsius => Celsius { n };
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
            pub let on : Flag = Flag/on();
            pub mod Read {
                use /std/{Nat}
                use /Flag/{Flag}
                pub let to_nat(f : Flag) -> Nat =>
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
        use /std/{Nat, Box, Option}
        use /std/Io/{Future}
        let _held(f: Future(Nat)) -> Box(Option(Nat)) => f.0;
        /std/print("no")
        "#;

    let error = error(source);
    assert!(
        error.contains("`0` of") && error.contains("private"),
        "unexpected error: {error}"
    );
}

// `/std` re-exports a `/sys` carrier's type without the module it heads, and names the operations it means a program to call: the rest of the module, the driver's `Io/advance` and `Flt`'s rounding modes among them, is out of a program's reach, while the facade's own names stay in it.
#[test]
fn a_sys_operation_the_library_does_not_name_is_out_of_reach() {
    for (source, module) in [
        (
            "use /std/{Io}\nlet _x = Io/Io/advance;\n/std/print(\"no\")",
            "Io",
        ),
        (
            "use /std/{Flt}\nlet _x = Flt/Flt/ties_to_away/add;\n/std/print(\"no\")",
            "Flt",
        ),
    ] {
        let error = error(source);
        assert!(
            error.contains(&format!("`/std/{module}` has no module `{module}`")),
            "unexpected error: {error}"
        );
    }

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
        pub let same: Eq()("a", "a") = Eq/refl();
        pub let shown: Eq()(True/qed(), True/qed()) = Eq/refl();
        /std/print("held")
        "#;

    assert_eq!(run(source), b"held");
}
