//! What the suites of `server` share: a server spoken to as an editor speaks to it, and the documents it holds.

use {
    crate::{server::*, *},
    curios_common::{Source, SourceName},
    curios_module::Overlay,
    curios_pipeline::Judging,
    lsp_types::Uri,
    std::{
        collections::BTreeMap,
        path::{Path, PathBuf},
        str::FromStr,
        sync::{Arc, Mutex},
    },
};

/// Where the server sends what it tells the editor, the analyst's own kind, beside what it keeps of each message.
pub struct Keeping {
    pub sent: Arc<Mutex<Vec<Message>>>,
    pub sender: Box<dyn Fn(Message) -> Result<(), String> + Send>,
}

impl Keeping {
    /// What the messages kept tell, a line each: a request by its method, and a progress by its kind and message.
    pub fn heard(&self) -> Vec<String> {
        self.sent
            .lock()
            .expect("the test holds the lock alone")
            .iter()
            .map(|message| match message {
                Message::Request(request) => request.method.clone(),
                Message::Notification(notification) => {
                    match serde_json::from_value::<ProgressParams>(notification.params.clone())
                        .expect("a progress")
                        .value
                    {
                        ProgressParamsValue::WorkDone(WorkDoneProgress::Begin(begun)) => {
                            format!("begin {}", begun.message.unwrap_or_default())
                        }
                        ProgressParamsValue::WorkDone(WorkDoneProgress::Report(report)) => {
                            format!("report {}", report.message.unwrap_or_default())
                        }
                        ProgressParamsValue::WorkDone(WorkDoneProgress::End(_)) => {
                            "end".to_string()
                        }
                    }
                }
                Message::Response(_) => "response".to_string(),
            })
            .collect()
    }
}

/// A sender that keeps every message it is handed.
pub fn keeping() -> Keeping {
    let sent = Arc::new(Mutex::new(Vec::new()));
    let sender: Box<dyn Fn(Message) -> Result<(), String> + Send> = {
        let sent = Arc::clone(&sent);
        Box::new(move |message| {
            sent.lock()
                .expect("the test holds the lock alone")
                .push(message);
            Ok(())
        })
    };

    Keeping { sent, sender }
}

/// The document every job here is raised for.
pub fn scratch() -> PathBuf {
    PathBuf::from("/scratch.crs")
}

/// What the editor holds once `scratch` reads `text`.
pub fn overlay(text: &str) -> BTreeMap<PathBuf, Document> {
    let address = Uri::from_str("file:///scratch.crs").expect("a plain address");
    let text = text.to_string();

    BTreeMap::from([(scratch(), Document { address, text })])
}

/// The server's diagnosis of `program`, the program standing for a document: what the server's check answers and leaves behind it.
pub fn diagnosed(program: &str) -> Diagnosed {
    crate::checked(
        &Judging::default(),
        Subject::Entry {
            units: Vec::new(),
            origin: Origin::Text {
                source: Source::named(SourceName::stdin(), program),
                written: WrittenIn::Program,
            },
            declares: None,
            package: None,
        },
        &Overlay::default(),
        None,
        Path::new("<stdin>"),
        &mut |_| {},
    )
}

/// What a check of `program` leaves for a place to be answered from.
pub fn checked_program(program: &str) -> Placed {
    diagnosed(program).placed.expect("the program lowers")
}

/// The declaration named at the `nth` occurrence of `written` in `buffer`, by what a check of `program` left: by the path it is answered by.
pub fn named(program: &str, buffer: &str, written: &str, nth: usize) -> Option<String> {
    let (offset, _) = buffer
        .match_indices(written)
        .nth(nth)
        .expect("the buffer writes it");

    match answered_at(buffer, &checked_program(program), offset)?
        .0
        .stands
    {
        Stands::Declaration { described, .. } => Some(described.asked),
        Stands::Local { .. }
        | Stands::Field { .. }
        | Stands::Module { .. }
        | Stands::Term { .. } => None,
    }
}

pub const CHECKED: &str = "\
let one: /std/Nat = 1;
let two: /std/Nat = one;
let three: /std/Nat = two;
/std/print(\"\")
";
