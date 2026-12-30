//! Direct type aliases: the nominal each leads the exposure audit to, and what a type states of the names it writes.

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

/// A type no declaration heads states what it names as one a declaration heads does: a tuple type, a function type, and one a parameter, a `let`, a function applied on the spot or a tuple's slot heads, or a `match` answers, each accepted where the type it names is public.
#[test]
fn a_type_no_declaration_heads_states_what_it_names() {
    for written in [
        "{Hidden, Type}",
        "(Hidden) -> Type",
        "(Type) -> {Type, Hidden}",
        "F(Hidden)",
        "let G : (Type) -> Type = F; G(Hidden)",
        "let A : Type = Hidden; F(A)",
        "((A : Type) => F(A))(Hidden)",
        "(F, F).0(Hidden)",
        "match true | true => F(Hidden) | false => Type end",
        "match true | true => Hidden | false => Type end",
        "match true | true => Hidden | false => Hidden end",
        "let A : Type = Hidden; match true | true => F(A) | false => Type end",
    ] {
        let source = |hidden: &str| {
            fill!(
                r#"
                mod M {
                    ${hidden} Hidden : Type { Type }
                    pub def Alias(F : (Type) -> Type) -> Type => ${written};
                }
                Type
                "#,
                hidden,
                written
            )
        };
        let error = run_err(&source("struct"));
        assert!(
            error.contains("names the private `Hidden`"),
            "{written}: {error}"
        );
        run(&source("pub struct"));
    }
}

/// A public name of a private type states what that type answers, and no type its parameter is annotated with, nor one a `let` on the way is: who reads the public name meets neither.
#[test]
fn an_alias_states_no_type_an_annotation_names() {
    let program = |answered: &str, beside: &str| {
        fill!(
            r#"
            mod M {
                struct Hidden : Type { Type }
                def hidden : Hidden = Hidden(Type);
                struct Open(A : Type) : pub Type { value : A }
                pub struct Shown(A : Type) : pub Type { value : A }
                def Within(_ : Hidden) -> Type => Open(${answered});
                pub def Alias : Type = Within(hidden);
                pub def Beside : Type = let within(_ : Hidden) -> Type => ${beside}; within(hidden);
                pub def Held : Type = let held : Hidden = hidden; Open(Type);
            }
            Type
            "#,
            answered,
            beside
        )
    };

    run(&program("Type", "Shown(Type)"));
    for (answered, beside, private) in [
        ("Hidden", "Shown(Type)", "Hidden"),
        ("Type", "Shown(Hidden)", "Hidden"),
        ("Type", "Open(Type)", "Open"),
    ] {
        let error = run_err(&program(answered, beside));
        assert!(
            error.contains(&format!("names the private `{private}`")),
            "{answered}, {beside}: {error}"
        );
    }
}

/// A public name of a private type that names itself is a second name for it, and states nothing by that. What else the type holds is stated.
#[test]
fn an_alias_of_a_type_that_names_itself_states_what_else_it_holds() {
    let program = |held: &str| {
        fill!(
            r#"
            mod M {
                struct Hidden : Type { Type }
                def Within(A : Type) -> Type => match true | true => Within(A) | false => ${held} end;
                pub def Alias(A : Type) -> Type => Within(A);
            }
            Type
            "#,
            held
        )
    };

    run(&program("Type"));
    let error = run_err(&program("Hidden"));
    assert!(error.contains("names the private `Hidden`"), "{error}");
}

/// A private type that heads a public one is what that stands for, and the same type among its arguments is one it states.
#[test]
fn a_type_that_heads_an_alias_is_stated_where_it_is_an_argument_too() {
    let program = |written: &str| {
        fill!(
            r#"
            mod M {
                struct Hidden(A : Type) : pub Type { value : A }
                pub def Alias : Type = Hidden(${written});
            }
            Type
            "#,
            written
        )
    };

    run(&program("Type"));
    let error = run_err(&program("Hidden(Type)"));
    assert!(error.contains("names the private `Hidden`"), "{error}");
}

/// A `let` ahead of what a type answers leaves it the alias it is: the representation it exposes is audited.
#[test]
fn a_type_past_a_let_is_an_alias_of_what_heads_it() {
    let source = |hidden: &str| {
        fill!(
            r#"
            mod M {
                ${hidden} Hidden : Type { Type }
                struct Open(A : Type) : pub Type { hidden : Hidden, value : A }
                pub def Alias : Type = let A : Type = Type; Open(A);
            }
            Type
            "#,
            hidden
        )
    };
    let error = run_err(&source("struct"));
    assert!(
        error.contains("names the private `Hidden`"),
        "unexpected error: {error}"
    );
    run(&source("pub struct"));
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

/// A public type shows the private family that heads it to the readers of other signatures only where it writes all of it: a reader who has the family at one argument cannot write it at another.
#[test]
fn an_alias_shows_its_family_where_it_writes_every_argument_of_it() {
    let program = |alias: &str| {
        fill!(
            r#"
            mod M {
                struct Tag(A : Type, B : Type) : Type { Type }
                pub def ${alias};
                pub def made(A : Type, B : Type, t : Tag(A, B)) -> Type => A;
            }
            Type
            "#,
            alias
        )
    };

    run(&program("Alias(A : Type, B : Type) -> Type => Tag(B, A)"));
    run(&program(
        "Alias(A : Type) -> (Type) -> Type => (B : Type) => Tag(A, B)",
    ));
    for alias in [
        "Alias : Type = Tag(Type, Type)",
        "Alias(A : Type) -> Type => Tag(A, A)",
    ] {
        let error = run_err(&program(alias));

        assert!(
            error.contains("the public `made` names the private `Tag`"),
            "`{alias}`: {error}"
        );
    }
}
