//! Foreign declarations: the type each makes of the words it is written in, and the names they take across modules.

use {
    crate::into_core::test_support::*,
    crate::*,
    curios_core::{Build, Foreign, Free, Intrinsic, Item, Term},
    curios_surface::{Entrypoint, Lowered, embed},
};

/// The `foreign` declarations of `source`, lowered with nothing in scope: a signature is read into the wire's own words, not resolved as ordinary names.
fn foreigns(source: &str) -> Vec<Foreign<Lowered>> {
    let (program, _, _) = into_core(
        &source.parse::<Entrypoint>().unwrap(),
        &RootSource::none(),
        syntax(),
    )
    .unwrap();

    program
        .definitions
        .items
        .iter()
        .filter_map(Item::foreign)
        .cloned()
        .collect()
}

/// A declaration's type is the function of its operands, none included, answering an `Io` of its result.
#[test]
fn a_declaration_has_the_type_its_words_write() {
    let written = |type_: Intrinsic| embed(&Term::intrinsic(type_));
    let answered = |type_: Intrinsic| written(Intrinsic::io_type(Term::intrinsic(type_)));
    let declared = foreigns("foreign frobnicate(Nat, Bytes) -> Nat; foreign clock() -> Nat; 0");
    let [frobnicate, clock] = &declared[..] else {
        panic!("two declarations: {declared:?}");
    };

    assert_eq!(frobnicate.name, global_name("frobnicate"));
    assert_eq!(
        frobnicate.type_(),
        Lowered::func_type(
            [
                (Free::local(0, None), written(Intrinsic::NatType)),
                (Free::local(1, None), written(Intrinsic::BytesType)),
            ],
            answered(Intrinsic::NatType),
        )
    );
    assert_eq!(clock.name, global_name("clock"));
    assert_eq!(
        clock.type_(),
        Lowered::func_type([] as [(Free, Lowered); 0], answered(Intrinsic::NatType))
    );
}

#[test]
fn declaration_call_lowers() {
    // Declaring and calling a foreign function lowers end to end (`run` panics on failure) — the declaration is a name with a type, which the call site is typed by as any other name's is checked against.
    let _ = run(r#"
        foreign frobnicate(Nat, Bytes) -> Nat;
        frobnicate(5, 0x[0x00, 0x01])
    "#);
}

// Caught during discovery (`ModuleInfo::insert_binding`'s collision guard is unconditional, not pub-only), before `Context::insert_binding`'s later scope-conflict check would otherwise see it.
#[test]
fn duplicate_foreign_declaration_in_one_scope_is_rejected() {
    assert!(
        run_err("foreign frobnicate() -> Nat; foreign frobnicate() -> Nat; 0")
            .contains("`frobnicate` is already declared in this module")
    );
}

/// Two declarations in different modules coexist: each is asked for by its fully qualified name, so a shared label never collides on the wire.
#[test]
fn declarations_across_modules_get_distinct_names() {
    let names = foreigns(
        r#"
        mod A {
            foreign frobnicate() -> Nat;
        }
        mod B {
            foreign frobnicate() -> Nat;
        }
        0
    "#,
    )
    .into_iter()
    .map(|foreign| foreign.name)
    .collect::<Vec<_>>();

    assert_eq!(
        names,
        [global_name("A/frobnicate"), global_name("B/frobnicate")]
    );
}
