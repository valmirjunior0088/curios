//! What the editor is shown of the files several subjects' checks speak of: whose list stands, and when one goes.

use {
    crate::server::*,
    lsp_types::{Diagnostic, Uri},
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
        str::FromStr,
    },
};

/// The address `file` goes out at.
fn at(file: &str) -> Uri {
    Uri::from_str(&format!("file:///{file}")).expect("a plain address")
}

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

            (
                PathBuf::from(file),
                Spoken {
                    of,
                    at: vec![at(file)],
                    diagnostics,
                },
            )
        })
        .collect()
}

/// The lists sent, each address with its messages.
fn sent(lists: Vec<(Uri, Vec<Diagnostic>)>) -> Vec<(Uri, Vec<String>)> {
    lists
        .into_iter()
        .map(|(at, diagnostics)| {
            (
                at,
                diagnostics
                    .into_iter()
                    .map(|diagnostic| diagnostic.message)
                    .collect(),
            )
        })
        .collect()
}

/// The address of `file` sent one message, or an empty list where the message is empty.
fn list(file: &str, message: &str) -> (Uri, Vec<String>) {
    let messages = match message.is_empty() {
        true => Vec::new(),
        false => vec![message.to_string()],
    };

    (at(file), messages)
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
        sent(shown.check(
            Path::new("other"),
            subject("lib"),
            said(&[("other", "lib", "")])
        )),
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
    assert_eq!(shown.forget(), [at("other")]);

    shown.hold(&holding(&[]));
    assert_eq!(shown.forget(), [at("app"), at("util")]);
}

/// A file opened at another address than its list was sent to is cleared where it was sent.
#[test]
fn a_list_is_cleared_at_the_address_it_was_sent_to() {
    let mut shown = Shown::default();
    shown.check(
        Path::new("util"),
        subject("lib"),
        said(&[("util", "lib", "word")]),
    );

    let mut moved = said(&[("util", "lib", "word")]);
    for spoken in moved.values_mut() {
        spoken.at = vec![at("link/util")];
    }
    assert_eq!(
        sent(shown.check(Path::new("util"), subject("lib"), moved)),
        [list("util", ""), list("link/util", "word")]
    );
}

/// A check that stopped takes back all its subject said, the subject the document was last checked as, and tells the document alone that it stopped; a document no check has finished on is told so by itself.
#[test]
fn a_stopped_check_takes_back_what_its_subject_said() {
    let mut shown = Shown::default();
    let stop = || Diagnostic {
        message: "stopped".to_string(),
        ..Diagnostic::default()
    };
    shown.check(
        Path::new("util"),
        subject("lib"),
        said(&[("util", "lib", "word"), ("other", "lib", "a lint")]),
    );

    assert_eq!(
        sent(shown.stopped(Path::new("util"), vec![at("util")], stop())),
        [list("other", ""), list("util", "stopped")]
    );
    assert_eq!(
        sent(shown.stopped(Path::new("new"), vec![at("new")], stop())),
        [list("new", "stopped")]
    );
}

/// A list goes to every address its file is open at, and an address closed since is cleared while the other keeps its list.
#[test]
fn a_list_goes_to_every_address_its_file_is_open_at() {
    let mut shown = Shown::default();
    let open = |addresses: &[&str]| {
        let mut spoken = said(&[("util", "lib", "word")]);
        for spoken in spoken.values_mut() {
            spoken.at = addresses.iter().map(|address| at(address)).collect();
        }
        spoken
    };

    assert_eq!(
        sent(shown.check(
            Path::new("util"),
            subject("lib"),
            open(&["util", "link/util"])
        )),
        [list("util", "word"), list("link/util", "word")]
    );
    assert_eq!(
        sent(shown.check(Path::new("util"), subject("lib"), open(&["util"]))),
        [list("link/util", ""), list("util", "word")]
    );
}

/// An address that comes to another file keeps the list of the file it comes to: what was said of the one it came to before is let go and clears nothing there.
#[test]
fn an_address_that_comes_to_another_file_keeps_its_list() {
    let mut shown = Shown::default();
    let at_link = |file: &str| {
        let mut spoken = said(&[(file, file, "word")]);
        for spoken in spoken.values_mut() {
            spoken.at = vec![at("link")];
        }
        spoken
    };
    shown.check(Path::new("before"), subject("before"), at_link("before"));

    shown.hold(&holding(&["after"]));
    assert_eq!(
        sent(shown.check(Path::new("after"), subject("after"), at_link("after"))),
        [list("link", "word")]
    );
    assert!(shown.forget().is_empty());
}
