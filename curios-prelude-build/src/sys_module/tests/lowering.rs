//! The internal root `/sys` is reachable only through the standard library, a unit reaches only the prefixes it declared, and a user module may not collide with the prelude's.

use {
    super::*,
    curios_module::SYNTAX,
    curios_surface::{DefSignature, FuncSignature, Intrinsic, Subterm, Term, TopItem},
};

// `sys` is the trusted intrinsic substrate, reachable only from the standard library. A user entrypoint that names it — through a `use` or a bare term reference — is rejected at resolution; the `/std` wrappers are the door.
#[test]
fn rejects_sys_use_from_user_code() {
    let error = lower_with_prelude("use /sys/{Nat} Nat/add(1, 2)").unwrap_err();
    assert!(
        error.contains("internal to the standard library"),
        "unexpected error: {error}"
    );
}

#[test]
fn rejects_sys_reference_in_term_from_user_code() {
    let error = lower_with_prelude("/sys/Nat/add(1, 2)").unwrap_err();
    assert!(
        error.contains("internal to the standard library"),
        "unexpected error: {error}"
    );
}

// An absolute path is guarded at the root it names, and a walk on through the standard library's facade reaches what the facade shows: `/std/Bool/True` is `/sys`'s, re-exported, and the proof beside it is walked into through the facade rather than past it.
#[test]
fn an_absolute_path_reaches_a_name_the_facade_shows() {
    lower_with_prelude("/std/Bool/True/qed()").unwrap();
}

// Another unit is no name of a program's top level, so a path to `/sys` with no slash is refused as any name that is not in scope, and offered no way into the root it may not name.
#[test]
fn a_relative_path_to_the_closed_root_names_nothing_in_scope() {
    for written in [
        "sys/Nat/add(1, 2)",
        "use sys/{Nat} Nat/add(1, 2)",
        "use sys/* Nat/add(1, 2)",
    ] {
        let error = lower_with_prelude(written).unwrap_err();
        assert!(
            error.contains("`sys` is not in scope") && !error.contains("/sys"),
            "{written}: {error}"
        );
    }
}

// A unit is a name of no module, and the root lists each beside its own: a `use` that selects one there reaches the root it names, which no segment before the selector shows, so it is refused as the path written out is, in a module as at the top level, exported as well as kept. The same name selected as a binding is the program's own.
#[test]
fn a_use_that_selects_the_closed_root_is_refused_as_a_path_into_it_is() {
    for line in [
        "use /{sys}",
        "use /{mod sys}",
        "pub use /{sys}",
        "pub use /{mod sys}",
    ] {
        for written in [
            format!("{line} Type"),
            format!("mod own {{\n    {line}\n}}\nType"),
        ] {
            let error = lower_with_prelude(&written).unwrap_err();
            assert!(
                error.contains("`sys` is internal to the standard library"),
                "{written}: {error}"
            );
        }
    }

    for line in ["use /{sys}", "use /{def sys}", "pub use /{sys}"] {
        lower_with_prelude(&format!(
            "pub def sys : Type = Type;\nmod own {{\n    {line}\n    pub def mine : Type = sys;\n}}\nType"
        ))
        .unwrap_or_else(|error| panic!("{line}: {error}"));
    }
    lower_with_prelude("mod own {\n    use /{std}\n    pub def mine : Type = std/Nat;\n}\nType")
        .unwrap();
}

// A glob of the root brings in what the program declares there and no unit, the ones it may name among them, since another unit is no declaration of the module that stands there.
#[test]
fn a_glob_of_the_root_brings_in_no_unit() {
    for line in ["use /*", "pub use /*"] {
        let own = |body: &str| {
            format!(
                "pub def mine : Type = Type;\npub mod own {{\n    {line}\n    pub def read : Type = {body};\n}}\nType"
            )
        };

        lower_with_prelude(&own("mine")).unwrap_or_else(|error| panic!("{line}: {error}"));
        for unit in ["sys", "std"] {
            let error = lower_with_prelude(&own(&format!("{unit}/Nat"))).unwrap_err();
            assert!(
                error.contains(&format!("`{unit}` is not in scope")),
                "{line}, {unit}: {error}"
            );
        }
    }
}

// The interface (`pub use`) phase guards too: a user module cannot launder `sys` into its own public surface.
#[test]
fn rejects_sys_pub_use_reexport_from_user_code() {
    let error = lower_with_prelude("pub mod Foo {\n    pub use /sys/{Nat}\n}\nType").unwrap_err();
    assert!(
        error.contains("internal to the standard library"),
        "unexpected error: {error}"
    );
}

// **A report never spells a route it would refuse.** `/sys/Nat` and `/std/Nat` both carry the name at the same depth, so a candidate list keyed on depth alone offers the closed one beside the open one — and the reader who takes it meets the refusal above, carrying the `/std` redirect that belonged in the first message.
#[test]
fn does_not_offer_a_closed_root_as_a_way_out_of_an_unresolved_name() {
    let error = lower_with_prelude("Nat/add(1, 2)").unwrap_err();
    assert!(
        error.contains("`Nat` is not in scope")
            && error.contains("`Nat` is `/std/Nat`")
            && !error.contains("/sys/Nat"),
        "unexpected error: {error}"
    );
}

// **A reach into the closed root is refused as a name that does not resolve, and offered what any is.** The root is the step that failed; what the reader reached for under it is found by its name among the paths the unit may write, in the namespace it was sought in. Nothing pairs `/sys/Nat` with a path that exports the same declaration: `/std/Nat` is offered because it carries a `Nat`.
#[test]
fn a_name_under_the_closed_root_is_offered_the_paths_that_carry_it() {
    let error = lower_with_prelude("def n: /sys/Nat = Type; Type").unwrap_err();
    assert!(
        error.contains(
            "`sys` is internal to the standard library\n  `Nat` is `/std/Nat`\n  write it absolute, or `use /std/{Nat}`"
        ),
        "unexpected error: {error}"
    );

    // A step further in is a module the path walks through, and is offered as one.
    let error = lower_with_prelude("def n: Type = /sys/Nat/add; Type").unwrap_err();
    assert!(
        error.contains(
            "`sys` is internal to the standard library\n  `Nat` is `/std/Nat`\n  write it absolute, or `use /std/{Nat}`"
        ),
        "unexpected error: {error}"
    );
}

// **A report never offers a path through a module the reader cannot see.** The fixture's `/std` holds `Handle` only in a private module, so a reach for it under the closed root is told the root is internal and offered nothing: `/std/Hidden/Handle` would be a way out the next compile refuses.
#[test]
fn does_not_offer_a_path_through_a_private_module() {
    let error = lower_with_prelude("def h: /sys/Handle = Type; Type").unwrap_err();
    assert!(
        error.contains("`sys` is internal to the standard library") && !error.contains("Hidden"),
        "unexpected error: {error}"
    );
}

// **A type re-exported out of a closed root carries its constructors with it.** The `use` naming it was vetted against the facade where it was written, so walking into what it holds is reaching through that facade rather than past it: the guard answers for the reach an author spelled, not for where the library keeps the declaration. Without it no spelling would write `True/qed` outside the library.
#[test]
fn allows_a_constructor_of_a_type_re_exported_out_of_a_closed_root() {
    assert!(lower_with_prelude("use /std/{Bool} Bool/True/qed()").is_ok());
}

// The same declaration reached through its `/std` facade resolves, which is the door every consumer goes through.
#[test]
fn allows_a_closed_root_declaration_through_its_std_facade() {
    assert!(lower_with_prelude("use /std/Bool/{True} Type").is_ok());
}

// **The desugaring never spells the concept it reaches.** An operator lowers to a projection of a witness of an identity the registry holds, so a program writes one with nothing of `/std/ops` in scope, and this fixture's `/std` holds no such module.
#[test]
fn allows_an_operator_whose_concept_nothing_in_scope_declares() {
    assert!(lower_with_prelude("use /std/{Nat} def n: Nat = 1 + 1; Type").is_ok());
}

// The same intrinsic reached through its `/std` wrapper resolves: `std` is privileged to reference `sys`, and re-exports it.
#[test]
fn allows_sys_reference_through_std_wrapper() {
    assert!(lower_with_prelude("use /std/{Nat} Nat/add(1, 2)").is_ok());
}

// A user program cannot declare its own top-level `std`, `pub` or not — it would collide with the embedded standard library mounted at the same name.
#[test]
fn rejects_user_pub_mod_std_colliding_with_prelude_std() {
    let error =
        lower_with_prelude("pub mod std {\n    pub def x : Type = Type;\n}\nType").unwrap_err();
    assert!(error.contains("std"), "unexpected error: {error}");
}

// The private case is the one a pub-only guard would miss: `ModuleInfo::insert_child`'s collision check is unconditional, so a private redeclaration of a reserved name errors rather than silently overwriting the prelude's `std` registration.
#[test]
fn rejects_user_private_mod_std_colliding_with_prelude_std() {
    let error = lower_with_prelude("mod std {\n    def x : Type = Type;\n}\nType").unwrap_err();
    assert!(error.contains("std"), "unexpected error: {error}");
}

/// `/sys` offers no way out of `Io`: the effect module exports its carrier, its two monad operations, the two that suspend a description and advance one, and the latch a suspension waits on with the three operations that make, trip and ask one, each operation answering an `Io`, and no `/sys` function anywhere takes an `Io` to something that is not one.
///
/// This *narrows* `documentation/design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md`; it does not discharge it. That decision rests on there being no operation from `Io(T)` to `T`, and the surface an eliminator could enter through is two Rust tables rather than the whole library: a `foreign` cannot introduce one, because a declaration states what a call takes and what it answers and never its type, which `curios_core::foreign_type` puts at an `Io`; and no `.crs` can define one without already having one. So what is checkable is the roster below, and that is what is checked — the general property remains argued.
#[test]
fn the_sys_io_roster_offers_no_eliminator() {
    /// Whether a signature's type is headed by `Io`, which is the only shape that matters here: `/sys` states its effect types directly rather than behind an alias, so a domain that is an `Io` is written as one.
    fn is_io(term: &Term) -> bool {
        matches!(&**term, Subterm::Intrinsic(Intrinsic::IoType(_)))
    }

    /// Every `def` in the module tree, flattened — a nested module is walked rather than skipped, so a later `/sys` submodule cannot host an eliminator out of view.
    fn defs<'a>(items: &'a [TopItem], out: &mut Vec<(&'a str, &'a DefSignature)>) {
        for item in items {
            match item {
                TopItem::Def(definition) => {
                    out.push((definition.label.as_str(), &definition.signature))
                }
                TopItem::Mod(module) => {
                    if let Some(module) = &module.module {
                        defs(&module.items, out);
                    }
                }
                _ => {}
            }
        }
    }

    let sys = sys_module(&SYNTAX);

    let io = sys
        .items
        .iter()
        .find_map(|item| match item {
            TopItem::Mod(module) if module.label == "Io" => module.module.as_ref(),
            _ => None,
        })
        .expect("/sys declares an Io module");

    let mut exported = Vec::new();
    defs(&io.items, &mut exported);
    let names = exported.iter().map(|(label, _)| *label).collect::<Vec<_>>();
    assert_eq!(
        names,
        [
            "Io", "pure", "bind", "suspend", "advance", "Latch", "new", "trip", "tripped"
        ],
        "/sys/Io's roster changed; an entry here is a new way into or out of the effect type"
    );

    let mut all = Vec::new();
    defs(&sys.items, &mut all);
    for (label, signature) in all {
        let DefSignature::Func(FuncSignature { params, output, .. }) = signature else {
            continue;
        };

        let consumes_io = params.iter().any(|param| is_io(param.type_()));
        assert!(
            !consumes_io || is_io(output),
            "/sys/{label} takes an Io to a non-Io result, which is an eliminator for the effect type"
        );
    }
}

// The pair the undeclared-dependency refusal needs. A prefix a unit did not declare is *mounted* — discoverable, resolvable, owning real names — and the reference to it is what fails, naming the prefix; the same reference succeeds once the unit declares it. Either half alone proves nothing: the first could pass because the fixture is broken, the second because the rule never ran.
#[test]
fn refuses_a_prefix_the_unit_did_not_declare() {
    let error = lower_declaring(&[], "use /std/Nat/{Nat} Nat").unwrap_err();
    assert!(
        error.contains("`std` is mounted by this compilation")
            && error.contains("it is no declared dependency of this unit"),
        "{error}"
    );
}

#[test]
fn reaches_a_prefix_the_unit_declared() {
    assert!(lower_declaring(&["std"], "use /std/Nat/{Nat} Nat").is_ok());
}
