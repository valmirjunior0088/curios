//! Direct type aliases: the nominal each leads the exposure audit to, and the heads that are no direct alias.

use {crate::into_core::test_support::*, curios_common::fill};

#[test]
fn transparent_alias_exposure_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open : pub Type { Hidden }
            pub def Alias : Type = Open;
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn parameterized_transparent_alias_exposure_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { hidden : Hidden, value : A }
            pub def Alias(A : Type) -> Type => Open(A);
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn specialized_direct_type_alias_exposure_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { hidden : Hidden, value : A }
            pub def Alias : Type = Open(Type);
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn reordered_direct_type_alias_exposure_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type, B : Type) : pub Type { hidden : Hidden, a : A, b : B }
            pub def Alias(A : Type, B : Type) -> Type => Open(B, A);
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn chained_direct_type_aliases_expose_the_complete_representation_to_the_audit() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { hidden : Hidden, value : A }
            def Middle(A : Type) -> Type => Open(A);
            pub def Alias(A : Type) -> Type => Middle(A);
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

/// Three thousand aliases, each of the one before it, are lowered: the aliases of a name are walked where an audit asks of it, where the closure of every name took the cube of a chain to make, most of an hour at this length.
#[test]
fn a_chain_of_aliases_is_lowered_in_its_length() {
    let chain = (1..3_000)
        .map(|link| {
            fill!(
                "def F${link}(A : Type) -> Type => F${before}(A);\n",
                link,
                before = link - 1,
            )
        })
        .collect::<String>();

    run(&fill!(
        "def F0(A : Type) -> Type => A;\n${chain}pub def Last(A : Type) -> Type => F2999(A);\nType\n",
        chain,
    ));
}

#[test]
fn constant_direct_type_family_alias_exposure_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open : pub Type { hidden : Hidden }
            pub def Alias(_A : Type) -> Type => Open;
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn direct_type_alias_audits_private_body_dependencies() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { value : A }
            pub def Alias : Type = Open(Hidden);
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}

#[test]
fn direct_type_alias_accepts_separately_exposed_body_dependencies() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            pub def PublicHidden : Type = Hidden;
            struct Open(A : Type) : pub Type { value : A }
            pub def Alias : Type = Open(Hidden);
        }
        Type
    "#);
}

#[test]
fn direct_type_alias_does_not_expose_an_opaque_nominals_fields() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            struct Opaque(A : Type) : Type { hidden : Hidden, value : A }
            pub def Alias : Type = Opaque(Type);
        }
        Type
    "#);
}

#[test]
fn local_head_is_not_a_direct_type_alias() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { value : A }
            pub def Alias(F : (Type) -> Type) -> Type => F(Hidden);
        }
        Type
    "#);
}

#[test]
fn computed_heads_are_not_direct_type_aliases() {
    run(r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { value : A }
            pub def LetHead : Type =
                let F : (Type) -> Type = Open;
                F(Hidden);
            pub def BetaHead : Type = ((A : Type) => Open(A))(Hidden);
            pub def ProjectionHead : Type = (Open, Open).0(Hidden);
            pub def MatchHead : Type =
                match true
                | true => Open(Hidden)
                | false => Open(Hidden)
                end;
        }
        Type
    "#);
}

#[test]
fn aliased_universe_annotation_is_not_a_direct_type_alias() {
    run(r#"
        mod M {
            pub def Universe : Type = Type;
            struct Hidden : Type { Type }
            struct Open(A : Type) : pub Type { value : A }
            pub def Alias : Universe = Open(Hidden);
        }
        Type
    "#);
}

#[test]
fn cyclic_direct_type_aliases_terminate_without_nominal_exposure() {
    run(r#"
        mod M {
            pub def A(T : Type) -> Type => B(T);
            pub def B(T : Type) -> Type => A(T);
        }
        Type
    "#);
}

#[test]
fn non_type_identity_alias_exposure_still_audits_the_complete_representation() {
    let error = run_err(
        r#"
        mod M {
            struct Hidden : Type { Type }
            struct Open : pub Type { hidden : Hidden }
            pub def Alias : {} = Open;
        }
        Type
    "#,
    );

    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
}
