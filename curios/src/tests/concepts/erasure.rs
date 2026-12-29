//! A `Prop`-sorted concept resolves and then erases, and a witness must prove its concept's law.

use crate::test_support::*;

// A `Prop`-sorted concept: the witness is proof content and erases completely, and the method result is consumed in an erased argument slot. The runtime path never sees the concept apparatus.
#[test]
fn prop_concept_resolves_and_erases() {
    let source = r#"
        use /std/{Nat, Str, Eq}
        pub concept Refl(A : Type) : pub Prop {
            proof(x : A) -> Eq()(x, x)
        }
        satisfy Refl(Nat) {
            proof(x) => Eq/refl()
        }
        def ignore_proof(p : Eq()(2, 2), n : Nat) -> Nat => n;
        /std/print(Nat/to_str(ignore_proof(Refl/proof(2), 3)))
        "#;

    assert_eq!(run(source), b"3");
}

// A proof-returning method called by its path, demanded by a top-level binding. Each binding, and `probe`'s body, is a slot at a proof, so it holds the stand-in and the method's application is not walked.
#[test]
fn prop_method_in_top_level_binding_collapses() {
    let source = r#"
        use /std/{Nat, Eq}
        pub concept Refl(A : Type) : pub Prop {
            proof(x : A) -> Eq()(x, x)
        }
        satisfy Refl(Nat) {
            proof(x) => Eq/refl()
        }
        def probe(@A : Type, x : A, use Refl(A)) -> Eq()(x, x) => Refl/proof(x);
        def direct : Eq()(2, 2) = Refl/proof(2);
        def routed : Eq()(3, 3) = probe(3);
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The `Type`-sorted twin: the concept record is kept, but the method's result is still a proposition, so the binding holds the stand-in all the same.
#[test]
fn type_concept_prop_method_binding_collapses() {
    let source = r#"
        use /std/{Nat, Eq}
        pub concept Refl(A : Type) : pub Type {
            proof(x : A) -> Eq()(x, x)
        }
        satisfy Refl(Nat) {
            proof(x) => Eq/refl()
        }
        def evidence : Eq()(2, 2) = Refl/proof(2);
        /std/print("ok")
        "#;

    assert_eq!(run(source), b"ok");
}

// The laws pattern: a `Prop` concept whose field quantifies over another concept with a `use` parameter (a verified interface). The witness supplies a proof (binding the `use` slot positionally), resolution supplies both witnesses at the call, and everything erases.
#[test]
fn prop_laws_concept_resolves() {
    let source = r#"
        use /std/{Nat, Str, Show, Eq}
        pub concept ShowLaws(A : Type) : pub Prop {
            stable(use Show(A), x : A) -> Eq()(Show/show(x), Show/show(x))
        }
        satisfy ShowLaws(Nat) {
            stable(use _, x) => Eq/refl()
        }
        def take(q : Eq()(Show/show(7), Show/show(7)), n : Nat) -> Nat => n;
        /std/print(Nat/to_str(take(ShowLaws/stable(7), 42)))
        "#;

    assert_eq!(run(source), b"42");
}

// A concept's field telescope is dependent, so a field may constrain the fields declared before it. `law` is a proposition about `op`, which makes registering a witness an obligation to *prove* the law of that witness's own implementation. Identity is idempotent by reduction, so `Eq/refl` discharges it.
#[test]
fn a_witness_must_prove_its_concepts_law() {
    let source = r#"
        use /std/{Nat, Eq, Str}
        pub concept Idem(A : Type) : pub Type {
            op(A) -> A,
            law(x : A) -> Eq()(op(op(x)), op(x)),
        }
        satisfy Idem(Nat) {
            op(x) => x,
            law(x) => Eq/refl(),
        }
        def n : Nat = 42;
        /std/print(Nat/to_str(Idem/op(n)))
        "#;

    assert_eq!(run(source), b"42");
}

// The same law against an implementation that breaks it: `op(x) => x + 1` reduces `op(op(x))` to `x + 2` where the law demands `x + 1`, so the witness must be refused. The assertion names `type mismatch` rather than merely requiring some error, because an `unbound variable` — a method's field type read in a scope binding no sibling — would arrive before the law is ever checked, and pass for the wrong reason.
#[test]
fn a_witness_violating_its_concepts_law_is_rejected() {
    let source = r#"
        use /std/{Nat, Eq, Str}
        pub concept Idem(A : Type) : pub Type {
            op(A) -> A,
            law(x : A) -> Eq()(op(op(x)), op(x)),
        }
        satisfy Idem(Nat) {
            op(x) => x + 1,
            law(x) => Eq/refl(),
        }
        def n : Nat = 1;
        /std/print(Nat/to_str(Idem/op(n)))
        "#;

    let message = error(source);
    assert!(message.contains("type mismatch"), "{message}");
}

// A law nothing proves is shown as its author reads it, each method the witness gives at what the law hands it, and not as a function applied where it stands.
#[test]
fn a_law_nothing_proves_is_shown_with_its_methods_applied() {
    let message = error(
        r#"
        use /std/{Nat, Eq, prove}
        concept Merge(A: Type): Type {
            merge(A, A) -> A,
            assoc(a: A, b: A, c: A) -> Eq()(merge(merge(a, b), c), merge(a, merge(b, c))),
        }
        struct Most: Type { Nat }
        satisfy Merge(Most) {
            merge(a, b) => Most { Nat/gcd(a.0, b.0) },
            assoc(a, b, c) => prove(),
        }
        /std/print("")
        "#,
    );

    assert!(
        message.contains(
            "nothing discharged `Eq(@Most)(Most { Nat/gcd(Nat/gcd(a.0, b.0), c.0) }, Most { Nat/gcd(a.0, Nat/gcd(b.0, c.0)) })`"
        ),
        "{message}"
    );
}
