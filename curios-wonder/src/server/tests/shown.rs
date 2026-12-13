//! What the editor is shown of the files several subjects' checks speak of: whose list stands, and when one goes.

use {
    crate::server::*,
    lsp_types::Diagnostic,
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
    },
};

/// The subject the file `name` is by itself.
fn subject(name: &str) -> SubjectName {
    SubjectName::alone(Path::new(name))
}

/// What a check said: of each file, the subject it is of and one message, or none where it is written empty.
fn said(files: &[(&str, &str, &str)]) -> BTreeMap<PathBuf, Spoken> {
    files
        .iter()
        .map(|(file, of, message)| {
            let diagnostics = match message.is_empty() {
                true => Vec::new(),
                false => vec![Diagnostic {
                    message: message.to_string(),
                    ..Diagnostic::default()
                }],
            };

            let of = subject(of);

            (PathBuf::from(file), Spoken { of, diagnostics })
        })
        .collect()
}

/// The lists sent, each file with its messages.
fn sent(lists: Vec<(PathBuf, Vec<Diagnostic>)>) -> Vec<(String, Vec<String>)> {
    lists
        .into_iter()
        .map(|(file, diagnostics)| {
            (
                file.display().to_string(),
                diagnostics
                    .into_iter()
                    .map(|diagnostic| diagnostic.message)
                    .collect(),
            )
        })
        .collect()
}

/// One file sent one message, or an empty list where the message is empty.
fn list(file: &str, message: &str) -> (String, Vec<String>) {
    let messages = match message.is_empty() {
        true => Vec::new(),
        false => vec![message.to_string()],
    };

    (file.to_string(), messages)
}

/// What the editor holds, by the names of the documents.
fn holding(documents: &[&str]) -> BTreeMap<PathBuf, String> {
    documents
        .iter()
        .map(|document| (PathBuf::from(document), String::new()))
        .collect()
}

/// A program's check speaks of its library's file while nothing else has, and is passed over once a document of the library is open, the library's own check having said more.
#[test]
fn a_library_speaks_of_its_files_over_a_program_that_stopped_at_it() {
    let mut shown = Shown::default();
    let stopped = &[("app", "app", ""), ("util", "lib", "word")];

    assert_eq!(
        sent(shown.check(Path::new("app"), subject("app"), said(stopped))),
        [list("app", ""), list("util", "word")]
    );
    assert_eq!(
        sent(shown.check(
            Path::new("util"),
            subject("lib"),
            said(&[("util", "lib", "word and test")])
        )),
        [list("util", "word and test")]
    );
    assert_eq!(
        sent(shown.check(Path::new("app"), subject("app"), said(stopped))),
        [list("app", "")]
    );
    assert_eq!(
        sent(shown.check(
            Path::new("app"),
            subject("app"),
            said(&[("app", "app", "")])
        )),
        [list("app", "")]
    );
}

/// A library's check replaces what a program said of another of its files: what it says nothing of has nothing wrong.
#[test]
fn a_check_clears_what_another_subject_said_of_its_files() {
    let mut shown = Shown::default();
    shown.check(
        Path::new("app"),
        subject("app"),
        said(&[("app", "app", ""), ("util", "lib", "word")]),
    );

    assert_eq!(
        sent(shown.check(Path::new("other"), subject("lib"), said(&[("other", "lib", "")]))),
        [list("util", ""), list("other", "")]
    );
}

/// What a subject said goes with the last document of it, and a program still open answers for the library from then on.
#[test]
fn a_subject_with_no_open_document_is_shown_no_longer() {
    let mut shown = Shown::default();
    let stopped = &[("app", "app", ""), ("util", "lib", "word")];
    shown.check(
        Path::new("util"),
        subject("lib"),
        said(&[("util", "lib", "word"), ("other", "lib", "a lint")]),
    );
    shown.check(Path::new("app"), subject("app"), said(stopped));
    assert!(shown.forget().is_empty());

    shown.hold(&holding(&["app"]));
    assert_eq!(
        sent(shown.check(Path::new("app"), subject("app"), said(stopped))),
        [list("app", ""), list("util", "word")]
    );
    assert_eq!(shown.forget(), [PathBuf::from("other")]);

    shown.hold(&holding(&[]));
    assert_eq!(shown.forget(), [PathBuf::from("app"), PathBuf::from("util")]);
}
