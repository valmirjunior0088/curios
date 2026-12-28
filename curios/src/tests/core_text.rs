//! What a dump of Core writes a program's declarations as: a `foreign` as what a call of it takes and answers, and a test in its form, which implies its definition, where the dump is handed what that is made against.

use {
    crate::test_support::*,
    curios_module::{RootSource, SYNTAX},
    curios_pipeline::{Judging, test_support::*},
    curios_prelude::with_prelude,
    curios_surface::{Entrypoint, FormScope, Spellable, Spelling},
    std::rc::Rc,
};

/// A `foreign` is written as what a call of it takes and answers, each word of the wire the type it stands for, and as no definition.
#[test]
fn a_foreign_is_written_as_what_its_call_takes_and_answers() {
    let printed = core_elab(
        "foreign host_echo(Bytes) -> Bytes;
        /std/print(\"\")",
    );

    assert!(
        printed.contains("foreign /host_echo(#BytesType) -> #BytesType;"),
        "{printed}"
    );
    assert!(!printed.contains("def /host_echo"), "{printed}");
}

/// A test is written as its declaration states it, its value under its name, the thunk and the type its form makes left to it.
#[test]
fn a_test_is_written_in_its_form() {
    let source = "test held => /std/Test/assert(\"it holds\", true);
        /std/print(\"\")";
    let entrypoint = source.parse::<Entrypoint>().expect("fixture parses");
    let program = typecheck_with_prelude(
        &Judging::default(),
        &entrypoint,
        &RootSource::none().tested(),
    )
    .expect("the fixture type-checks")
    .program;
    let printed = with_prelude(|prelude| {
        let scope = FormScope::over(SYNTAX, prelude.iter().map(|root| root.core()));
        let spelling = Spelling::core_text(&SYNTAX).with_form_scope(Rc::new(scope));

        program.spelled(&Rc::new(spelling)).to_string()
    });

    assert!(printed.contains("test /held =>\n    "), "{printed}");
    assert!(!printed.contains("kind = Test"), "{printed}");
}
