use {
    super::*,
    crate::{Kind, Style},
    std::panic,
};

/// A panic is told under `compiler fault` in a line each: what it said, where it stopped, and whose it is.
#[test]
fn a_panic_is_told_with_what_it_said_where_it_stopped_and_whose_it_is() {
    let fault = CompilerFault {
        said: Some("an id is read after its deletion".to_owned()),
        at: Some("curios-cps/src/module.rs:12:5".to_owned()),
    };

    assert_eq!(
        fault.report().rendered(Kind::Error, &Style::plain()),
        format!(
            "compiler fault\n│  the compiler stopped on a defect of its own: an id is read after its deletion\n│  it stopped at curios-cps/src/module.rs:12:5\n│  {DEFECT_LINE}\n└─ [error]"
        )
    );
}

/// What a panic did not hand over is told as missing: a payload that is no text says it carried no message, and a place nobody knows is named nowhere.
#[test]
fn what_a_panic_did_not_hand_over_is_told_as_missing() {
    let fault = CompilerFault {
        said: None,
        at: None,
    };

    assert_eq!(
        fault.report().rendered(Kind::Error, &Style::plain()),
        format!(
            "compiler fault\n│  the compiler stopped on a defect of its own, and its panic carried no message\n│  {DEFECT_LINE}\n└─ [error]"
        )
    );
}

/// A catch on the thread the hook ran on learns what the panic said, as a `&str` or as a `String`, and where it stopped, which the catch takes: a second catch is told no place the first was told.
#[test]
fn a_catch_learns_where_the_hook_saw_the_panic_stop() {
    let previous = panic::take_hook();
    panic::set_hook(Box::new(|panicked| {
        CompilerFault::hooked(panicked);
    }));
    let literal = panic::catch_unwind(|| panic!("a literal")).expect_err("the closure panics");
    let literal = CompilerFault::caught(&*literal);
    let formatted = panic::catch_unwind(|| panic!("{} formatted", "a message"))
        .expect_err("the closure panics");
    let formatted = CompilerFault::caught(&*formatted);
    let again = CompilerFault::caught(&"no hook saw this");
    panic::set_hook(previous);

    assert_eq!(literal.said.as_deref(), Some("a literal"));
    assert_eq!(formatted.said.as_deref(), Some("a message formatted"));
    for fault in [&literal, &formatted] {
        assert!(
            fault
                .at
                .as_deref()
                .is_some_and(|at| at.starts_with(&format!("{}:", file!()))),
            "the panic stopped in this file: {fault:?}"
        );
    }
    assert_eq!(
        again,
        CompilerFault {
            said: Some("no hook saw this".to_owned()),
            at: None
        }
    );
}
