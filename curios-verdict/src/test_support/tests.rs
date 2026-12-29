//! What a history's builds file and mount.

use {
    super::*,
    curios_common::{Authored, Qualifier},
    curios_core::{Global, Totality},
};

/// The name `/lib/<label>`.
fn lib(label: &str) -> Global {
    Global::Authored(Authored::from(["lib", label]))
}

/// What the last unit a build mounts states of `name`, as its record classifies it.
fn mounted(history: &History, name: &Global) -> Option<Totality> {
    history
        .built(|scope| {
            let unit = scope.units().last().expect("a unit is mounted");
            unit.certification().totality(name)
        })
        .expect("the history builds")
}

#[test]
fn a_step_files_its_unit_and_a_later_build_mounts_it_from_the_cabinet() {
    let mut history = History::new();
    history
        .step("lib", WrittenIn::Program, "pub def one: /std/Nat = 1;\n")
        .expect("the step builds");

    let (mounts, lowered) = history
        .built(|scope| {
            let unit = scope.units().last().expect("a unit is mounted");
            (
                unit.mounts()
                    .iter()
                    .map(|mount| mount.prefix)
                    .collect::<Vec<_>>(),
                unit.text().is_some(),
            )
        })
        .expect("the history builds");

    assert_eq!(mounts, [Qualifier::from(["lib"])]);
    assert!(lowered, "a program's unit holds its lowering");
    assert!(mounted(&history, &lib("one")).is_some());
}

#[test]
fn a_core_text_unit_stepped_twice_is_the_unit_its_last_text_is() {
    let first = "def /lib/one : #NatType = 1;\n";
    let last = "def /lib/one : #NatType = 2;\n";
    let core = |history: &History| {
        history
            .built(|scope| {
                let unit = scope.units().last().expect("a unit is mounted");
                assert!(
                    unit.text().is_none(),
                    "a unit read from Curios/Core holds no lowering"
                );
                curios_archive::to_bytes(unit.core())
                    .expect("a module serializes")
                    .to_vec()
            })
            .expect("the history builds")
    };

    let mut stepped = History::new();
    stepped
        .step("lib", WrittenIn::CoreText, first)
        .expect("the first step builds");
    stepped
        .step("lib", WrittenIn::CoreText, last)
        .expect("the last step builds over the first");
    let mut whole = History::new();
    whole
        .step("lib", WrittenIn::CoreText, last)
        .expect("the step builds");

    assert_eq!(core(&stepped), core(&whole));
}

/// A step that rewrites a program's unit as Curios/Core is read from its Curios/Core: the record the program's step filed names the program's file, whose text still stands, and not the one the unit is now written in.
#[test]
fn a_unit_stepped_from_a_program_to_core_text_is_read_from_its_core_text() {
    let mut history = History::new();
    history
        .step("lib", WrittenIn::Program, "pub def one: /std/Nat = 1;\n")
        .expect("the program step builds");
    history
        .step("lib", WrittenIn::CoreText, "def /lib/one : #NatType = 2;\n")
        .expect("the Curios/Core step builds");

    let lowered = history
        .built(|scope| {
            scope
                .units()
                .last()
                .expect("a unit is mounted")
                .text()
                .is_some()
        })
        .expect("the history builds");

    assert!(
        !lowered,
        "the program's unit was mounted for the Curios/Core step"
    );
}

/// A dependency taken out of scope is missed by the unit that names it: `/b` is lowered over what it filed while `/a` was mounted, every unit left in scope is one it was compiled after, and its import is resolved again all the same.
#[test]
fn a_unit_naming_one_that_was_unmounted_is_refused_for_the_name() {
    let one = "pub def one: /std/Nat = 1;\n";
    let two = "use /a/{one}\n\npub def two: /std/Nat = one;\n";
    let mut history = History::new();
    history
        .step("a", WrittenIn::Program, one)
        .expect("the dependency builds");
    history
        .step("b", WrittenIn::Program, two)
        .expect("its reader builds");

    let alone = history.unmounted("a");

    assert!(
        matches!(
            &alone,
            Err(Stopped { mount, why: Unbuilt::Compiled(CompileError::Failure(reports)) })
                if mount == "b"
                    && reports
                        .iter()
                        .any(|report| report.message().contains("`/a` names no module"))
        ),
        "{alone:?}"
    );

    // A unit mounted again stands after those still mounted, so the reader is stepped after it.
    history.unmounted("b").expect("nothing is left to build");
    history
        .step("a", WrittenIn::Program, one)
        .expect("the dependency builds again");
    history
        .step("b", WrittenIn::Program, two)
        .expect("its reader builds over it");
}
