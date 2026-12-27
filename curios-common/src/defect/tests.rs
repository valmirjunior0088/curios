use {
    super::*,
    crate::{Kind, Style},
    std::{panic, slice, sync::mpsc, thread},
};

/// A panic is told under `compiler fault` in a line each: what it said, where it stopped, what it was compiling, and whose it is.
#[test]
fn a_panic_is_told_with_what_it_said_where_it_stopped_and_whose_it_is() {
    let fault = CompilerFault {
        said: Some("an id is read after its deletion".to_owned()),
        at: Some("curios-cps/src/module.rs:12:5".to_owned()),
        compiling: Some("`/app/read`".to_owned()),
        frames: None,
    };

    assert_eq!(
        fault.report().rendered(Kind::Error, &Style::plain()),
        format!(
            "compiler fault\n│  the compiler stopped on a defect of its own: an id is read after its deletion\n│  it stopped at curios-cps/src/module.rs:12:5\n│  it was compiling `/app/read`\n│  {DEFECT_LINE}\n└─ [error]"
        )
    );
}

/// What a panic did not hand over is told as missing: a payload that is no text says it carried no message, and a place nobody knows is named nowhere.
#[test]
fn what_a_panic_did_not_hand_over_is_told_as_missing() {
    let fault = CompilerFault {
        said: None,
        at: None,
        compiling: None,
        frames: None,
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
            at: None,
            compiling: None,
            frames: None,
        }
    );
}

/// A panic is told as met while compiling what its thread had in hand: the innermost of works one within another, the one around it again once that one has ended, by a panic too, and nothing outside any.
#[test]
fn a_panic_is_told_with_what_was_being_compiled() {
    let previous = panic::take_hook();
    panic::set_hook(Box::new(|panicked| {
        CompilerFault::hooked(panicked);
    }));
    let stopped = |work: fn()| {
        let payload = panic::catch_unwind(work).expect_err("the work panics");
        CompilerFault::caught(&*payload).compiling
    };
    let told = CompilerFault::during("`/outer`", || {
        [
            stopped(|| CompilerFault::during("`/inner`", || panic!("within"))),
            stopped(|| panic!("after the one within it")),
        ]
    });
    let outside = stopped(|| panic!("outside any"));
    panic::set_hook(previous);

    assert_eq!(
        told.each_ref().map(Option::as_deref),
        [Some("`/inner`"), Some("`/outer`")]
    );
    assert_eq!(outside, None);
}

/// A panic a thread keeps is told by no hook there, and raised by whoever it is handed to it is told once, as it was met: what it said and where it stopped, and nothing of where it was raised.
#[test]
fn a_panic_a_thread_keeps_is_told_once_where_it_is_raised() {
    let previous = panic::take_hook();
    let (told, hear) = mpsc::channel();
    panic::set_hook(Box::new(move |panicked| {
        if let Some(fault) = CompilerFault::hooked(panicked) {
            told.send(fault).expect("the test listens");
        }
    }));
    let kept = thread::spawn(|| CompilerFault::kept(|| panic!("the other thread's words")))
        .join()
        .expect("a kept panic ends no thread");
    let quiet = hear.try_recv().is_err();
    let Err(fault) = kept;
    let raised = fault.clone();
    let caught = panic::catch_unwind(|| raised.raise()).expect_err("a raised fault stops");
    panic::set_hook(previous);

    assert!(quiet, "nobody is told on the thread that kept it");
    assert_eq!(fault.said.as_deref(), Some("the other thread's words"));
    assert!(fault.at.is_some(), "where it stopped is known: {fault:?}");
    assert_eq!(hear.try_iter().collect::<Vec<_>>(), slice::from_ref(&fault));
    assert_eq!(CompilerFault::caught(&*caught), fault);
    assert_eq!(CompilerFault::kept(|| 3), Ok(3));
    assert!(!CompilerFault::is_kept(), "a thread keeps while it works");
}

/// Under a hook that is none of these, Rust's own among them, a thread cannot keep its panic from being told, so raising it tells it no second time.
#[test]
fn a_panic_another_hook_told_is_not_told_again_where_it_is_raised() {
    let previous = panic::take_hook();
    let (told, hear) = mpsc::channel();
    panic::set_hook(Box::new(move |panicked| {
        told.send(panicked.payload_as_str().map(str::to_owned))
            .expect("the test listens");
    }));
    let Err(fault) = CompilerFault::kept(|| panic!("the other thread's words"));
    let raised = fault.clone();
    let caught = panic::catch_unwind(|| raised.raise()).expect_err("a raised fault stops");
    panic::set_hook(previous);

    assert_eq!(
        hear.try_iter().collect::<Vec<_>>(),
        [Some("the other thread's words".to_owned())]
    );
    assert_eq!(CompilerFault::caught(&*caught), fault);
}
