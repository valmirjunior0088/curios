//! What the server answers of a check the compiler panics in: the panic caught with its message, the progress the check began ended, and the error the document is shown.

use {
    super::test_support::*,
    crate::{server::*, *},
};

/// A check runs to its answer where nothing panics, and a panic inside it is caught with its message, whether the panic wrote it as a literal or formatted it; a panic carrying no text is caught as one that said nothing.
#[test]
fn a_panic_inside_a_check_is_caught_with_its_message() {
    let said = |stopped: Result<(), Stopped>| stopped.err().map(|Stopped(said)| said);

    assert_eq!(caught(|| 1).ok(), Some(1));
    assert_eq!(
        said(caught(|| panic!("a defect of the compiler's"))),
        Some(Some("a defect of the compiler's".to_string()))
    );
    let line = 7;
    assert_eq!(
        said(caught(|| panic!("a defect at {line}"))),
        Some(Some("a defect at 7".to_string()))
    );
    assert_eq!(said(caught(|| std::panic::panic_any(7))), Some(None));
}

/// The progress a check began is ended where the compiler panics inside it, though the panic unwinds past the end its check would have told.
#[test]
fn a_progress_is_ended_where_its_check_stops_on_a_panic() {
    let keeping = keeping();
    let mut told = 0;

    let stopped = caught(|| {
        let mut reporting = Reporting {
            sender: &*keeping.sender,
            told: &mut told,
            open: false,
        };
        reporting.asked(&curios_package::Named::Stdin, None);
        panic!("a defect of the compiler's");
    });

    assert!(stopped.is_err());
    assert_eq!(
        keeping.heard(),
        ["window/workDoneProgress/create", "begin <stdin>", "end"]
    );
}

/// The document is told the compiler stopped on a defect of its own, with the panic's message or that it carried none, as an error about no place in the text.
#[test]
fn a_stopped_check_is_shown_as_the_compiler_s_defect_with_its_message() {
    let said = Stopped(Some("a defect of the compiler's".to_string())).diagnostic();
    let mute = Stopped(None).diagnostic();

    assert_eq!(said.severity, Some(DiagnosticSeverity::ERROR));
    assert_eq!(said.range, Range::default());
    assert_eq!(
        said.message.lines().collect::<Vec<_>>(),
        [
            "the compiler stopped on a defect of its own while checking this file",
            "its panic: a defect of the compiler's",
            "where it stopped is in the server's log, a bug of the compiler's to report",
        ]
    );
    assert_eq!(
        mute.message.lines().nth(1),
        Some("its panic carried no message")
    );
}
