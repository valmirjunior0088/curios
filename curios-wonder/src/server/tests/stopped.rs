//! What the server answers of a check the compiler panics in: the panic caught with its message, the progress the check began ended, and the error the document is shown.

use {
    super::test_support::*,
    crate::{server::*, *},
    curios_common::{CompilerFault, DEFECT_LINE},
};

/// A check runs to its answer where nothing panics, and a panic inside it is caught with its message, whether the panic wrote it as a literal or formatted it; a panic carrying no text is caught as one that said nothing.
#[test]
fn a_panic_inside_a_check_is_caught_with_its_message() {
    let said = |stopped: Result<(), Stopped>| stopped.err().map(|Stopped(fault)| fault.said);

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
            open: None,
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

/// The document is shown the panic's report as an error about no place in the text, listed by what happened: what the panic said, or that it said nothing, where it stopped, what it was compiling, and whose it is.
#[test]
fn a_stopped_check_is_shown_as_the_panic_s_report() {
    let said = Stopped(CompilerFault {
        said: Some("a defect of the compiler's".to_string()),
        at: Some("curios-elab/src/check.rs:12:5".to_string()),
        compiling: Some("`/app/read`".to_string()),
        frames: None,
    })
    .diagnostic();
    let mute = Stopped(CompilerFault {
        said: None,
        at: None,
        compiling: None,
        frames: None,
    })
    .diagnostic();

    assert_eq!(said.severity, Some(DiagnosticSeverity::ERROR));
    assert_eq!(said.range, Range::default());
    assert_eq!(
        said.message.lines().collect::<Vec<_>>(),
        [
            "compiler fault: the compiler stopped on a defect of its own: a defect of the compiler's",
            "  it stopped at curios-elab/src/check.rs:12:5",
            "  it was compiling `/app/read`",
            &format!("  {DEFECT_LINE}"),
        ]
    );
    assert_eq!(
        mute.message.lines().collect::<Vec<_>>(),
        [
            "compiler fault: the compiler stopped on a defect of its own, and its panic carried no message",
            &format!("  {DEFECT_LINE}"),
        ]
    );
}
