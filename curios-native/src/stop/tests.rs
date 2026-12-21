use {super::*, std::panic::Location};

/// A panic of the runtime's is said on one line under `compiler fault`: where it stopped, what it said, and where it is reported.
#[test]
fn a_runtime_panic_is_said_on_one_line_with_where_it_stopped_and_what_it_said() {
    let at = Location::caller();

    assert_eq!(
        fault_line(Some("a table is read past its end"), Some(at)),
        format!(
            "compiler fault: the runtime stopped on a defect of its own at {at}: a table is read past its end; report it at {}/issues",
            env!("CARGO_PKG_REPOSITORY")
        )
    );
}

/// What a panic did not hand over is said as missing: no place is named where none is known, and a payload that is no text is said to carry no message.
#[test]
fn what_a_runtime_panic_did_not_hand_over_is_said_as_missing() {
    assert_eq!(
        fault_line(None, None),
        format!(
            "compiler fault: the runtime stopped on a defect of its own, and its panic carried no message; report it at {}/issues",
            env!("CARGO_PKG_REPOSITORY")
        )
    );
}
