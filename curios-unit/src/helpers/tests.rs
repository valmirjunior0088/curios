use {
    super::*,
    std::{
        panic::{self, AssertUnwindSafe},
        sync::{
            atomic::{AtomicUsize, Ordering},
            mpsc,
        },
    },
};

/// A walk has helpers where it has gone on for what they cost and has twice that to go, whether by many declarations or by a few long ones, and none where it is done or nearly. They cost a walk more the more declarations its unit holds, however few of them it is to make.
#[test]
fn helpers_join_a_walk_with_enough_left_to_share() {
    let after = Duration::from_millis;

    // A unit of a thousand declarations is a tenth of a second to share.
    for (holds, elapsed, done, of, joined) in [
        // Just begun, however much there is.
        (1000, after(1), 0, 1000, false),
        (1000, after(99), 100, 1000, false),
        // Many short declarations.
        (1000, after(100), 100, 1000, true),
        (1000, after(100), 100, 300, true),
        (1000, after(100), 100, 299, false),
        // A few long ones.
        (1000, after(400), 1, 5, true),
        // One, before anything is finished.
        (1000, after(400), 0, 5, true),
        // One declaration left is the walk's, however long the others took.
        (1000, after(9000), 4, 5, false),
        (1000, after(9000), 5, 5, false),
        // The same few, of a unit that costs four times as much to share.
        (7000, after(100), 100, 300, false),
        (7000, after(400), 1, 3, true),
        (7000, after(400), 1, 2, false),
    ] {
        assert_eq!(
            is_worth_joining(holds, elapsed, done, of),
            joined,
            "{done} of {of} in {elapsed:?}, of a unit of {holds}"
        );
    }
}

/// As many helpers begin as the walk was handed, and never more than the declarations left beside the one it makes next.
#[test]
fn no_more_helpers_begin_than_there_are_declarations_for() {
    for (left, begin) in [(2, 1), (4, 3), (8, 7), (1000, 7)] {
        let begun = OnceCell::new();
        let ran = AtomicUsize::new(0);
        joined(
            (7, 0),
            &begun,
            |()| {
                ran.fetch_add(1, Ordering::Relaxed);
                Ok(())
            },
            |()| {},
            |joining| {
                while !joining(1, 1 + left, &|| Ok(())) {
                    thread::sleep(JOINING);
                }
            },
        );

        assert_eq!(ran.into_inner(), begin, "{left} left");
    }
}

/// What a walk answers beside one helper that runs `help`, or the fault it stopped on, with every panic a hook told meanwhile. The walk goes on until the helper is beside it, and then for as long as `help` takes.
fn beside(help: impl Fn() + Sync) -> (Result<usize, CompilerFault>, Vec<CompilerFault>) {
    let previous = panic::take_hook();
    let (told, hear) = mpsc::channel();
    panic::set_hook(Box::new(move |panicked| {
        if let Some(fault) = CompilerFault::hooked(panicked) {
            told.send(fault).expect("the test listens");
        }
    }));
    let begun = OnceCell::new();
    let answered = panic::catch_unwind(AssertUnwindSafe(|| {
        joined(
            (1, 0),
            &begun,
            |()| {
                help();
                Ok(())
            },
            |()| {},
            |joining| {
                while !joining(1, 1000, &|| Ok(())) {
                    thread::sleep(JOINING);
                }
                7
            },
        )
    }));
    panic::set_hook(previous);

    (
        answered.map_err(|panicked| CompilerFault::caught(&*panicked)),
        hear.try_iter().collect(),
    )
}

/// A helper's panic stops the compile once the walk has ended, told once and in the helper's own words, where it was met and not where the threads were joined. A helper that ends well stops nothing.
#[test]
fn a_helper_s_panic_is_told_once_in_its_own_words() {
    let (stopped, told) = beside(|| panic!("the helper's own words"));

    let fault = stopped.expect_err("the compile stops");
    assert_eq!(fault.said.as_deref(), Some("the helper's own words"));
    assert!(
        fault
            .at
            .as_deref()
            .is_some_and(|at| at.contains("tests.rs")),
        "where the helper stopped: {fault:?}"
    );
    assert_eq!(told, [fault]);

    assert_eq!(beside(|| {}), (Ok(7), Vec::new()));
}
