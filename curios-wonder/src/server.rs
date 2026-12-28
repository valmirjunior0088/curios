//! The server transport: the same questions, asked by an editor over the language server protocol.
//!
//! **Two threads, and the compiler is on the one that never reads the protocol.** What the compiler holds is one thread's by construction — `Rc`-shared terms, a thread-local prelude, a `RootSource` that is deliberately not `Send`, and the helpers of a compile are handed bytes and hold nothing of it — so exactly one thread, the *analyst*, owns it; the protocol thread reads messages, keeps the overlay, answers what needs no compilation, and hands the analyst check jobs over a channel. What this buys is that a request is never behind a compile: a formatting request arriving during a two-second check is answered by the protocol thread at once, where one thread doing both would have answered it after the check, past the editor's timeout. Beyond two the channel is indifferent — more analysts would be a loop around `thread::spawn`, each with its own prelude — but a second compile of the same document is what coalescing makes unnecessary, and edits to two documents at once are rare enough that the second waits one check.
//!
//! **The editor's documents are the overlay.** Every open document's text is consulted before the disk by every unit the check assembles (`RootSource::with_overlay`), so a diagnostic reflects the buffer rather than the file, and an unsaved new module is still found by the `mod` that declares it. Placement is `curios_package::Selection`'s, exactly as the one-shot query's, and it walks the overlay too — the unit whose `mod` chain declares the document, so an unsaved `mod` line counts, or no unit at all.
//!
//! **Edits coalesce on the analyst, and a burst settles before it is compiled.** A job carries the whole overlay as it stood when the edit arrived; before compiling, the analyst drains every job queued behind it and keeps the latest overlay and the union of the documents to check, so a burst of keystrokes during one check costs one more check from the newest text rather than one per keystroke. Draining what is already queued is not enough on its own, because the analyst is *idle* when the first keystroke of a burst arrives: it would start a check on text the next keystroke replaces, and then publish an answer about a buffer nobody is looking at any more. So the drain waits for each further job — `SETTLE_SHARE` of what the last check cost, capped at `SETTLE` — which is the one figure this cadence needs and the reason it needs no second one per project. Incrementality inside a unit is not here, because it is the fold's: a unit the cabinet holds from an earlier text is a baseline the edited unit is compiled over (`curios-pipeline`), so a check after a keystroke re-elaborates the closure of the edit rather than the unit, and this module hands the fold the overlay and one thing more: the analyst's `Session`, which keeps the last unit it compiled for each unit it reached, so the baseline is the last keystroke's rather than the last build's and the closure is this edit's rather than every edit's since.
//!
//! **Every notification is answered by a check, and a save asks about every open document.** A check reads more than the overlay — the disk under every file no editor holds, a file looked for and missing, the manifests a document's placement walks — so an overlay equal to the last check's says nothing of whether that check's answer stands, and a skip keyed on it would answer a save from a check the disk has since moved under. Whether anything moved is the fold's to decide (`curios-verdict`): a unit the cabinet holds is handed back where the disk still holds what its record says it read, and any other is compiled over the last unit the session kept for it, redoing what moved, so a check under which nothing moved costs little, and a save's check files the text the save put on disk, and a check that filed collects the project's own cabinet to what the project reaches (`curios-verdict`'s `collect_project`). A keystroke asks about the document it edits, which is where the editor is looking. A save is the editor's gesture for the disk having moved, under the files no editor holds and under the readers of the document saved, so it asks about every document the editor holds. A close is answered as a save is: the text the editor held is gone from under every document that read it, and the disk's stands in its place, or the one held at another address open on the file.
//!
//! **A document is known by the address it was opened at, and a file goes out at the address the client gave it** ([`Documents`], [`Folders::address`]): an address is followed through its links where a check of its document is asked for, to be one key within, and an editor, which follows none, reads what is published of a document only at the address it opened it at. So a list goes to every address open on its file.
//!
//! **What is shown is kept by the subject whose check said it** ([`Shown`]): the library, the program or the loose file a document is placed in, each of which answers for its own files. So a check replaces what its subject last said and nothing another did, and what a subject said goes when no document of it is open.
//!
//! **A check the compiler panics in costs that check alone.** A panic is the compiler's own defect and not the program's, so the analyst catches it at the document it was checking ([`caught`]) and answers it there: the document is shown one error saying the compiler stopped, with the panic's message, in place of all its subject said, which no longer answers for the text; the progress the check began is ended as its narration unwinds; and the session is made anew, a unit kept mid-check being one that may be half-written. Then the next document is checked. `curios-wonder`'s README says why the catch is the thread's and not a process's.
//!
//! **A change on disk the editor watched is answered as a save.** A checkout, a rebase, another editor or a formatter run from a terminal moves the disk with no save, so where the client watches files on request the server registers, before it reads a notification, for every module and every manifest under the workspace, and a change the client reports is answered as a save is: one check of every open document against the overlay as it stands. A client that does not watch on request is asked for nothing, and the save stays its gesture. `curios-wonder`'s README says why the watching is the client's and why every open document is checked rather than the readers of the paths that changed.
//!
//! **The analyst warms when it has nothing else to do.** On `initialize` it is handed a check of the package governing the workspace root, whose answer is thrown away: nothing is open yet, so there is no document to publish about, and what the check leaves behind is the point — on this thread the restored archive, the compiler's identity settled against the cabinet, and every module the package declares in the parse memo; and in the cabinet every unit it compiled from the disk, a dependency above all, which the first document's check and the next session's then start from. It is an ordinary check rather than a list of steps so that it cannot drift from what a real one warms.
//!
//! **And it is dropped the moment a document is waiting.** The compiler is on one thread, so a document that arrived while the warming check was queued would wait the whole of it: the warming *and* the document rather than either. Its own check warms this thread for everything after it, so the work is not lost, only unqueued. What this leaves standing is the case warming was for: an editor that opens a folder and no file, where the first document opened later finds the thread warm.
//!
//! **Formatting is `curios format` over the overlay, on the protocol thread.** The same `Formatted` the CLI runs, on the text the editor holds, within the width the document's package states, answered as one whole-document edit — the formatter is pure and cheap, parse and print with no prelude, and its output is verified by reparse before it is handed back, so nothing here can hand an editor text the compiler would read differently.
//!
//! **A hover renders what stands at a place whole, as `wonder --at` does** (`Placed::answer`): a name by its declaration's head, or its path where it states none, then each fact a block states of it, then its prose; a term by its text; each over the range it covers. A declaration's head and prose are parsed where they are asked for, off the text a check left it written in (`Declaration::heading`): a parse of one declaration, on the protocol thread as formatting's parse of a document is, and of nothing where no hover is asked.
//!
//! **A place is answered from what the last check left, by the protocol thread.** The check reads what each text of the document writes off the subject's lowering in its own fold, as the `at` query reads it (`checked`, `Fold::reading`), and completes it with what elaboration established of the subject's own declarations (`Fold::elaborating`), so a check is one fold and a refused subject answers as one that elaborates, each declaration that elaborated with its type; once the check has published, the analyst leaves the records where the protocol thread finds them ([`Answers`]): plain data, each type already spelled, which is what lets them cross where a unit cannot. A request is answered from them and from the buffer as it is, with no parse and no wait. The buffer is held against the text that was checked by what the two share before their first difference and after their last ([`Standing`]): a declaration lying wholly in what they share stands where it stood, or moved by the difference in length, and one a difference reaches is the one being edited, which is answered after the next check. A document's first check is the one wait: before it nothing is held to answer from.
//!
//! **A document's semantic tokens are the classes its last check left** (`Placed::classes`), encoded over one legend mapped from the class set ([`encoded`]) and answered as a place is, from the records and the buffer with no wait: a declaration edited since its check answers no token and keeps the grammar's colours. A check answers what the one before it left, so once a batch of checks is in, a client that takes one is asked to refresh its tokens, once a batch and never on a timer, as Lean's server refreshes while its elaboration catches up. Its type hints are answered from the same records, and refreshed with them.
//!
//! **UTF-16 exists only here.** The engine's coordinates are bytes; a `Position` is derived from the span's own text at the boundary, in both directions, and nothing below this file knows the protocol's unit.

use {
    crate::{
        Answer, Asked, Declaration, Diagnosed, Diagnosis, Ended, Origin, Placed, Severity, Silent,
        Stands, Telling,
    },
    curios_common::{
        Class, CompilerFault, Report, Source, Span, Style, Unstarted, grown, is_identifier_char,
    },
    curios_core::Declared,
    curios_module::{Overlay, SYNTAX},
    curios_package::{EXTENSION, FormatSettings, MANIFEST, Named, Selection, Sought},
    curios_pipeline::Judging,
    curios_surface::{Formatted, WrittenIn},
    curios_verdict::{Session, Verdicts, collect_project},
    lsp_server::{Connection, Message, RequestId, Response},
    lsp_types::{
        Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, DidChangeTextDocumentParams,
        DidChangeWatchedFilesParams, DidChangeWatchedFilesRegistrationOptions,
        DidCloseTextDocumentParams, DidOpenTextDocumentParams, DidSaveTextDocumentParams,
        DocumentFormattingParams, DocumentLink, DocumentLinkOptions, DocumentLinkParams,
        DocumentSymbol, DocumentSymbolParams, DocumentSymbolResponse, FileSystemWatcher,
        FoldingRange, FoldingRangeParams, FoldingRangeProviderCapability, GlobPattern,
        GotoDefinitionParams, GotoDefinitionResponse, Hover, HoverContents, HoverParams,
        HoverProviderCapability, ImplementationProviderCapability, InitializeParams, InlayHint,
        InlayHintKind, InlayHintLabel, InlayHintParams, Location, MarkupContent, MarkupKind,
        NumberOrString, OneOf, Position, ProgressParams, ProgressParamsValue,
        PublishDiagnosticsParams, Range, Registration, RegistrationParams, SelectionRange,
        SelectionRangeParams, SelectionRangeProviderCapability, SemanticToken,
        SemanticTokenModifier, SemanticTokenType, SemanticTokens, SemanticTokensFullOptions,
        SemanticTokensLegend, SemanticTokensOptions, SemanticTokensParams, SemanticTokensResult,
        ServerCapabilities, SymbolKind, TextDocumentItem, TextDocumentSyncCapability,
        TextDocumentSyncKind, TextDocumentSyncOptions, TextDocumentSyncSaveOptions, TextEdit, Uri,
        WorkDoneProgress, WorkDoneProgressBegin, WorkDoneProgressCreateParams, WorkDoneProgressEnd,
        WorkDoneProgressReport,
        notification::{
            DidChangeTextDocument, DidChangeWatchedFiles, DidCloseTextDocument,
            DidOpenTextDocument, DidSaveTextDocument, Exit, Notification, PublishDiagnostics,
        },
        request::{
            DocumentLinkRequest, DocumentSymbolRequest, FoldingRangeRequest, Formatting,
            GotoDefinition, GotoImplementation, GotoImplementationParams, HoverRequest,
            InlayHintRefreshRequest, InlayHintRequest, RegisterCapability, Request,
            SelectionRangeRequest, SemanticTokensFullRequest, SemanticTokensRefresh, Shutdown,
            WorkDoneProgressCreate,
        },
    },
    std::{
        collections::BTreeMap,
        io::{self, BufReader, Read, Write},
        iter,
        panic::{AssertUnwindSafe, catch_unwind},
        path::{Path, PathBuf},
        str::FromStr,
        sync::{Arc, Mutex, PoisonError, mpsc},
        thread,
        time::{Duration, Instant, SystemTime},
    },
};

/// The longest the analyst will wait for another job before compiling the ones it has.
///
/// A cap, and the wait under it is `SETTLE_SHARE` of what the last check cost. A fixed wait is the wrong shape: it buys a package whose check costs two seconds a great deal and charges a package whose check costs a quarter of one the same, where there is almost nothing to save.
///
/// **Public because outwaiting it is the only way to send two notifications as two checks.** A driver that means to observe what the analyst did with the second — a test telling a save's answer from the edit behind it above all — has to leave a gap wider than this, and a gap written as its own figure somewhere else is one that stops being wider the day this one moves.
pub const SETTLE: Duration = Duration::from_millis(150);

/// What fraction of the last check's cost the analyst will spend waiting to avoid repeating it.
///
/// The invariant this states is the whole design: **never wait more than a tenth of what the work it might save would cost.** A burst then costs at most a tenth of a check to coalesce, and an isolated edit is delayed by at most that — so the wait is worth having where a check is expensive and disappears where it is not, with no figure to tune per project.
const SETTLE_SHARE: u32 = 10;

/// Serve until the editor ends the session, by `exit` or by closing its stream, filing into the cabinet `cabinet` names or each project's own, over the streams the editor speaks the protocol on, handed in: the process's standard input and output, which the command line hands it, or a caller's own, as the bench runs a server in its process.
///
/// A check in hand at an `exit` is left to end with the process the editor asked to end, so a caller that goes on after the session closes the stream instead, which is answered to its end.
pub fn serve(
    judging: &Judging,
    manifest: Option<&Path>,
    cabinet: Option<&Path>,
    input: impl Read + Send + 'static,
    output: impl Write + Send + 'static,
) -> Result<(), String> {
    let (connection, io) = carried(input, output)?;

    let capabilities = ServerCapabilities {
        // In full rather than by the bare kind, which says nothing of a save: Zed's client then sends none.
        text_document_sync: Some(TextDocumentSyncCapability::Options(
            TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(TextDocumentSyncKind::FULL),
                save: Some(TextDocumentSyncSaveOptions::Supported(true)),
                ..TextDocumentSyncOptions::default()
            },
        )),
        document_formatting_provider: Some(OneOf::Left(true)),
        definition_provider: Some(OneOf::Left(true)),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        document_symbol_provider: Some(OneOf::Left(true)),
        selection_range_provider: Some(SelectionRangeProviderCapability::Simple(true)),
        folding_range_provider: Some(FoldingRangeProviderCapability::Simple(true)),
        implementation_provider: Some(ImplementationProviderCapability::Simple(true)),
        inlay_hint_provider: Some(OneOf::Left(true)),
        document_link_provider: Some(DocumentLinkOptions {
            resolve_provider: Some(false),
            work_done_progress_options: Default::default(),
        }),
        semantic_tokens_provider: Some(
            SemanticTokensOptions {
                legend: legend(),
                full: Some(SemanticTokensFullOptions::Bool(true)),
                ..SemanticTokensOptions::default()
            }
            .into(),
        ),
        ..ServerCapabilities::default()
    };
    let initialization = connection
        .initialize(serde_json::to_value(capabilities).expect("capabilities serialize"))
        .map_err(|error| error.to_string())?;
    let params: InitializeParams =
        serde_json::from_value(initialization).map_err(|error| error.to_string())?;
    let progress = reports_progress(&params);
    let folders = Folders::of(&params);
    // Asked once the session is initialized and before any notification is read, so no change on disk falls between the two.
    if watches_on_request(&params) {
        register_watchers(&connection)?;
    }

    let (jobs, inbox) = mpsc::channel();
    let answers = Answers::default();
    // Held here and lent to the analyst, so the end of the session takes it back whatever the analyst is doing.
    let sending = Arc::new(connection.sender.clone());
    let analyst = {
        let mut analyst = Analyst {
            answers: Arc::clone(&answers),
            judging: judging.clone(),
            manifest: manifest.map(Path::to_path_buf),
            cabinet: cabinet.map(Path::to_path_buf),
            folders: folders.clone(),
            opened: Documents::default(),
            shown: Shown::default(),
            spent: None,
            progress: progress.then_some(0),
            refreshes: refreshes(&params),
            refreshed: 0,
            // A closure rather than the channel's own type, so this file names no channel crate: `lsp-server` re-exports none, and what the analyst needs is only a way to send.
            sender: {
                let sending = Arc::downgrade(&sending);
                Box::new(move |message| {
                    let sender = sending
                        .upgrade()
                        .ok_or_else(|| "the session has ended".to_string())?;

                    sender.send(message).map_err(|error| error.to_string())
                })
            },
        };
        // On one segment of its own: a spawned thread's stack is smaller than the reserve a guarded walk keeps, so each would map a segment for itself.
        thread::Builder::new()
            .spawn(curios_tracing::heard(move || grown(|| analyst.run(&inbox))))
            .map_err(unstarted)?
    };

    let mut server = Server {
        documents: Documents::default(),
        folders,
        answers,
        jobs,
        manifest: manifest.map(Path::to_path_buf),
        cabinet: cabinet.map(Path::to_path_buf),
    };

    // Before the loop, so the warming check is under way while the editor is still sending what it opened. A workspace the editor did not name is one nothing can be warmed for, and the first document is checked cold.
    if let Some(root) = workspace_root(&params) {
        server.check(vec![root], Raised::Warming)?;
    }

    let ended = conversed(&connection, &mut server);

    // The analyst's channel closes, so it ends once it has answered what it was handed.
    drop(server);
    let analysed = match &ended {
        // Nothing waits for a check the editor asked to end with the process: what it files is staged and renamed. An analyst that has ended is still heard, since one that failed left what came after it unanswered.
        Ok(Ending::Exit) | Err(_) if !analyst.is_finished() => Ok(()),
        _ => analyst
            .join()
            .unwrap_or_else(|_| Err("the thread that checks the documents panicked".to_string())),
    };
    // The analyst's way back to the editor goes with the connection's own sender, so the writer thread ends once it has written what was sent: every sender is dropped before it is joined, or the join waits forever.
    drop(sending);
    drop(connection);
    // The session's own error first: dropping the connection closes the reader's channel, so the reader fails on whatever the editor had already written, and reporting that would name a channel where the session ended on something else.
    let joined = io.join();

    ended.and(analysed).and(joined)
}

/// How the editor ended the session.
enum Ending {
    /// By `exit`, which asks the process to end.
    Exit,
    /// By closing its stream, which asks nothing of the process.
    Closed,
}

/// Answer the editor until it ends the session. An `exit` with no `shutdown` before it is a failure, as the protocol has it.
///
/// Between the two a request is refused as invalid, and anything else is passed over: an answer to a request of the server's was on its way when the editor asked for the shutdown.
fn conversed(connection: &Connection, server: &mut Server) -> Result<Ending, String> {
    let mut shut = false;
    for message in &connection.receiver {
        match message {
            Message::Notification(notification) if notification.method == Exit::METHOD => {
                return match shut {
                    true => Ok(Ending::Exit),
                    false => Err("the editor sent `exit` with no `shutdown` before it".to_string()),
                };
            }
            Message::Request(request) if shut => reply(
                connection,
                Response::new_err(
                    request.id,
                    lsp_server::ErrorCode::InvalidRequest as i32,
                    format!("{} is asked after `shutdown`", request.method),
                ),
            )?,
            Message::Request(request) if request.method == Shutdown::METHOD => {
                shut = true;
                reply(connection, Response::new_ok(request.id, ()))?;
            }
            _ if shut => {}
            message => server.handle(connection, message)?,
        }
    }

    Ok(Ending::Closed)
}

/// The two threads carrying the protocol between the streams a session is handed and its connection.
struct Carriers {
    reader: thread::JoinHandle<io::Result<()>>,
    writer: thread::JoinHandle<io::Result<()>>,
}

impl Carriers {
    /// Wait for both carriers to end, the reader's failure named first.
    fn join(self) -> Result<(), String> {
        let read = self
            .reader
            .join()
            .map_err(|_| "the thread that reads the editor's messages panicked".to_string())?;
        let written = self
            .writer
            .join()
            .map_err(|_| "the thread that writes to the editor panicked".to_string())?;

        read.and(written).map_err(|error| error.to_string())
    }
}

/// What a session ends with where the system starts it no thread, `error` being what the system said.
fn unstarted(error: io::Error) -> String {
    format!(
        "no thread could be started for the session: {}",
        Unstarted(&error)
    )
}

/// The session's connection over `input` and `output`, as `lsp-server`'s own transport carries one over the process's standard streams: a thread reading each message off `input` up to the end of the stream or the `exit` that ends the session, and one writing each message the session sends to `output`, each flushed as it is written, until every sender is dropped. The writer is started first: where the system starts no other, it ends with the channel it reads, and a reader would wait on the editor.
fn carried(
    input: impl Read + Send + 'static,
    output: impl Write + Send + 'static,
) -> Result<(Connection, Carriers), String> {
    let (session, editor) = Connection::memory();
    let Connection { sender, receiver } = editor;
    let writer = thread::Builder::new()
        .spawn(move || {
            let mut output = output;
            receiver
                .into_iter()
                .try_for_each(|message| message.write(&mut output))
        })
        .map_err(unstarted)?;
    let reader = thread::Builder::new()
        .spawn(move || {
            let mut input = BufReader::new(input);
            while let Some(message) = Message::read(&mut input)? {
                let exit = match &message {
                    Message::Notification(notification) => notification.method == Exit::METHOD,
                    _ => false,
                };
                sender.send(message).map_err(io::Error::other)?;
                if exit {
                    break;
                }
            }

            Ok(())
        })
        .map_err(unstarted)?;

    Ok((session, Carriers { reader, writer }))
}

/// Whether the client takes progress the server begins, which is what a check's narration is sent as.
fn reports_progress(params: &InitializeParams) -> bool {
    params
        .capabilities
        .window
        .as_ref()
        .and_then(|window| window.work_done_progress)
        .unwrap_or(false)
}

/// A document's check told the editor as it goes, as `wonder` narrates a question's: a progress begun as each subject is taken on, under a token the client is asked to create, a report for each unit the fold compiles, named by the prefix it claims, or by the subject's own name where it stands at the compilation root, and an end once its compile is over. What the client answers to the creation is a response the loop drops, and a progress is told under the token at once, as servers commonly do.
struct Reporting<'a> {
    sender: &'a (dyn Fn(Message) -> Result<(), String> + Send),
    /// How many progresses the session has told, the last one's token among them.
    told: &'a mut u64,
    /// The subject of the last progress this told, by its own name, while that progress is begun and not yet ended.
    open: Option<String>,
}

impl Reporting<'_> {
    fn token(&self) -> NumberOrString {
        NumberOrString::String(format!("curios/check/{}", self.told))
    }

    fn end(&mut self) {
        self.open = None;
        self.tell(WorkDoneProgress::End(WorkDoneProgressEnd { message: None }));
    }

    fn tell(&self, value: WorkDoneProgress) {
        // A client gone is the protocol thread's to notice: a progress lost on the way out says nothing a reader still waits for.
        let _ = (self.sender)(Message::Notification(lsp_server::Notification::new(
            lsp_types::notification::Progress::METHOD.to_string(),
            ProgressParams {
                token: self.token(),
                value: ProgressParamsValue::WorkDone(value),
            },
        )));
    }
}

impl Telling for Reporting<'_> {
    fn asked(&mut self, named: &Named, _: Option<&Path>) {
        *self.told += 1;
        let _ = (self.sender)(Message::Request(lsp_server::Request::new(
            RequestId::from(format!("curios/check/{}", self.told)),
            WorkDoneProgressCreate::METHOD.to_string(),
            WorkDoneProgressCreateParams {
                token: self.token(),
            },
        )));
        let subject = match named {
            Named::Library(name) | Named::Executable(name) => name.clone(),
            Named::File(path) => path.display().to_string(),
            Named::Stdin => "<stdin>".to_string(),
        };
        self.open = Some(subject.clone());
        self.tell(WorkDoneProgress::Begin(WorkDoneProgressBegin {
            title: "Checking".to_string(),
            message: Some(subject),
            cancellable: Some(false),
            percentage: None,
        }));
    }

    fn step(&mut self, progress: curios_pipeline::Progress<'_>, _: Option<&Verdicts>) {
        let (curios_pipeline::Progress::Compiling { unit: prefix, .. }
        | curios_pipeline::Progress::Recompiling { unit: prefix, .. }) = progress
        else {
            return;
        };
        // The compilation root is claimed by the subject alone, so a step there is told of it by its own name.
        let unit = match prefix.is_root() {
            true => self
                .open
                .clone()
                .expect("a step is told between the subject taken on and its end"),
            false => prefix.join(),
        };
        self.tell(WorkDoneProgress::Report(WorkDoneProgressReport {
            message: Some(format!("compiling {unit}")),
            cancellable: Some(false),
            percentage: None,
        }));
    }

    fn ended(&mut self, _: Ended) {
        self.end();
    }
}

// A check the compiler panics in unwinds past `ended`, so the progress it began is ended as its narration is dropped: no editor is left showing a check that nothing runs.
impl Drop for Reporting<'_> {
    fn drop(&mut self) {
        if self.open.is_some() {
            self.end();
        }
    }
}

/// Whether the client watches the disk for a server that asks it to, at a registration made while the session runs.
fn watches_on_request(params: &InitializeParams) -> bool {
    params
        .capabilities
        .workspace
        .as_ref()
        .and_then(|workspace| workspace.did_change_watched_files.as_ref())
        .and_then(|watched| watched.dynamic_registration)
        .unwrap_or(false)
}

/// Ask the client to report each change to a module or a manifest under the workspace. Nothing a check writes matches either glob, and a dependency's text a fetch writes is one a check should answer. The client's answer is a response the loop drops.
fn register_watchers(connection: &Connection) -> Result<(), String> {
    let watchers = [format!("**/*.{EXTENSION}"), format!("**/{MANIFEST}")]
        .into_iter()
        .map(|glob| FileSystemWatcher {
            glob_pattern: GlobPattern::String(glob),
            kind: None,
        })
        .collect();
    let registration = Registration {
        id: DidChangeWatchedFiles::METHOD.to_string(),
        method: DidChangeWatchedFiles::METHOD.to_string(),
        register_options: Some(
            serde_json::to_value(DidChangeWatchedFilesRegistrationOptions { watchers })
                .expect("watchers serialize"),
        ),
    };
    let request = lsp_server::Request::new(
        RequestId::from(RegisterCapability::METHOD.to_string()),
        RegisterCapability::METHOD.to_string(),
        RegistrationParams {
            registrations: vec![registration],
        },
    );

    connection
        .sender
        .send(Message::Request(request))
        .map_err(|error| error.to_string())
}

/// What the protocol thread asks of the analyst: check each of `paths` against the overlay as it stood.
struct Job {
    /// What the notification asks about: the document opened or edited, every open document for a save, a close or a change on disk, or the workspace root for warming.
    paths: Vec<PathBuf>,
    raised: Raised,
    /// Every open document at the moment of the notification — `Overlay` itself holds an `Rc`, so it is built on the analyst's side.
    documents: Documents,
}

/// Why a job was raised, which is what decides whether its records reach the editor.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Raised {
    /// A document was opened, edited, saved or closed, or the client reported a change on disk.
    Document,
    /// The workspace root, checked once at `initialize`. The job's path is a directory rather than a file, and the records go nowhere — see the module documentation.
    Warming,
}

/// What the last check of each document left to answer a place from: every text of the document, with the names and terms written in it, and what each declaration they name is answered with ([`Placed`]).
///
/// Written by the analyst once a check has published and read by the protocol thread, each holding the lock for an insertion or a pointer's copy, so a panic leaves it whole and its poison is passed over: the server answers a check that panicked and goes on. Bounded by the documents a session has open: an entry is replaced by the next check of its file and dropped at the next check asked for once no open document is of it.
type Answers = Arc<Mutex<BTreeMap<PathBuf, Arc<Placed>>>>;

/// The protocol thread's state: the overlay, what the last checks left, and the channel to the analyst.
struct Server {
    /// Every open document as it stands: the overlay.
    documents: Documents,
    folders: Folders,
    answers: Answers,
    jobs: mpsc::Sender<Job>,
    /// The manifest `--manifest` named, which governs what a document is formatted within as it governs what is checked.
    manifest: Option<PathBuf>,
    /// The cabinet the command line was handed, which a governing package is opened with.
    cabinet: Option<PathBuf>,
}

impl Server {
    fn handle(&mut self, connection: &Connection, message: Message) -> Result<(), String> {
        match message {
            Message::Notification(notification) => self.notified(notification),
            Message::Request(request) => {
                let lsp_server::Request { id, method, params } = request;
                match method.as_str() {
                    Formatting::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<DocumentFormattingParams>(params).map(|params| {
                            self.format(&params.text_document.uri)
                                .and_then(|edits| valued(serde_json::to_value(edits)))
                        }),
                    ),
                    GotoDefinition::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<GotoDefinitionParams>(params)
                            .map(|params| valued(serde_json::to_value(self.definition(&params)))),
                    ),
                    HoverRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<HoverParams>(params)
                            .map(|params| valued(serde_json::to_value(self.hover(&params)))),
                    ),
                    DocumentSymbolRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<DocumentSymbolParams>(params)
                            .map(|params| valued(serde_json::to_value(self.symbols(&params)))),
                    ),
                    SelectionRangeRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<SelectionRangeParams>(params)
                            .map(|params| valued(serde_json::to_value(self.selections(&params)))),
                    ),
                    FoldingRangeRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<FoldingRangeParams>(params)
                            .map(|params| valued(serde_json::to_value(self.folds(&params)))),
                    ),
                    GotoImplementation::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<GotoImplementationParams>(params).map(|params| {
                            valued(serde_json::to_value(self.implementations(&params)))
                        }),
                    ),
                    DocumentLinkRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<DocumentLinkParams>(params)
                            .map(|params| valued(serde_json::to_value(self.links(&params)))),
                    ),
                    InlayHintRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<InlayHintParams>(params)
                            .map(|params| valued(serde_json::to_value(self.hints(&params)))),
                    ),
                    SemanticTokensFullRequest::METHOD => respond(
                        connection,
                        id,
                        serde_json::from_value::<SemanticTokensParams>(params).map(|params| {
                            valued(serde_json::to_value(self.semantic_tokens(&params)))
                        }),
                    ),
                    // Every other request is declined in the capabilities, so one that arrives anyway gets the protocol's "not found" rather than silence.
                    _ => reply_unhandled(connection, id, &method),
                }
            }
            Message::Response(_) => Ok(()),
        }
    }

    /// Hand the analyst a check of each of `paths` against the overlay as it stands now.
    fn check(&self, paths: Vec<PathBuf>, raised: Raised) -> Result<(), String> {
        // What a check left of a file no open document is of answers nothing.
        self.answers
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .retain(|path, _| self.documents.read_at(path).is_some());
        self.jobs
            .send(Job {
                paths,
                raised,
                documents: self.documents.clone(),
            })
            .map_err(|_| "the thread that checks the documents has ended".to_string())
    }

    /// A notification whose params do not deserialize is dropped, with a line on stderr for the editor's log: it has no reply to fail, and the session is not what is wrong.
    fn notified(&mut self, notification: lsp_server::Notification) -> Result<(), String> {
        let lsp_server::Notification { method, params } = notification;
        let dropped = |error: &serde_json::Error| {
            // A log nobody reads any more is no reason to end the session.
            let _ = writeln!(io::stderr(), "{method}: {error}; ignored");
        };
        match method.as_str() {
            DidOpenTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidOpenTextDocumentParams>(params)
                    .inspect_err(dropped)
                else {
                    return Ok(());
                };
                let TextDocumentItem {
                    uri: address,
                    version,
                    text,
                    ..
                } = params.text_document;
                if let Some(path) = self.documents.open(address, version, text) {
                    self.check(vec![path], Raised::Document)?;
                }
            }
            DidChangeTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidChangeTextDocumentParams>(params)
                    .inspect_err(dropped)
                else {
                    return Ok(());
                };
                // Nothing is open at the address of a document no local file holds, an unsaved buffer's for one.
                if let Some(change) = params.content_changes.into_iter().last()
                    && let Some(path) = self.documents.edit(
                        &params.text_document.uri,
                        params.text_document.version,
                        change.text,
                    )
                {
                    self.check(vec![path], Raised::Document)?;
                }
            }
            // Every open document, the saved one among them: see the module documentation. The text saved is the one the last edit left here.
            DidSaveTextDocument::METHOD => {
                if serde_json::from_value::<DidSaveTextDocumentParams>(params)
                    .inspect_err(dropped)
                    .is_ok()
                {
                    let paths = self.documents.settled();
                    self.check(paths, Raised::Document)?;
                }
            }
            // The disk moved under the files a client watched, as a save says it did: answered as a save is.
            DidChangeWatchedFiles::METHOD => {
                if serde_json::from_value::<DidChangeWatchedFilesParams>(params)
                    .inspect_err(dropped)
                    .is_ok()
                {
                    let paths = self.documents.settled();
                    self.check(paths, Raised::Document)?;
                }
            }
            DidCloseTextDocument::METHOD => {
                let Ok(params) = serde_json::from_value::<DidCloseTextDocumentParams>(params)
                    .inspect_err(dropped)
                else {
                    return Ok(());
                };
                if self.documents.close(&params.text_document.uri).is_some() {
                    // The disk's text, or the other address's, stands where the buffer's did, under every document that read it.
                    let paths = self.documents.settled();
                    self.check(paths, Raised::Document)?;
                }
            }
            _ => {}
        }

        Ok(())
    }

    /// `curios format`'s machinery over the document the editor holds at `uri`, or the file on disk where it holds none there: one edit replacing the whole text when the canonical form differs, none when it does not. A document that cannot be formatted is the request failing with the report's message and what it is about ([`refusal`]), since silently editing nothing would read as "already canonical".
    ///
    /// **An open document that does not parse is answered no edit.** Its check publishes the syntax error where it stands, and a client shows a request that fails as a notification over it, at every save where it formats on save.
    fn format(&self, uri: &Uri) -> Result<Vec<TextEdit>, String> {
        let (path, source, open) = match self.documents.at(uri) {
            Some(Document { path, source, .. }) => {
                (path.clone(), Source::held(path, source.text()), true)
            }
            None => {
                let path = path_of(uri)
                    .ok_or_else(|| format!("`{}` names no file on this machine", uri.as_str()))?;
                let source = Origin::File(path.clone())
                    .read(&Overlay::default())
                    .map_err(|unread| refusal(&unread.report))?;

                (path, source, false)
            }
        };
        // An editor states no width the protocol carries, so the document's format is its package's, as `curios format` reads it.
        let format = FormatSettings::default()
            .format_of_file(&path, self.manifest.as_deref(), self.cabinet.as_deref())
            .map_err(|report| refusal(&report))?;

        let written = WrittenIn::of(&path);
        let formatted = match Formatted::from_source(&source, written, format, &SYNTAX) {
            Err(_) if open && !Formatted::reads(&source, written) => return Ok(Vec::new()),
            answered => answered.map_err(|report| refusal(&report))?,
        };

        match formatted {
            Formatted::Unchanged(_) => Ok(Vec::new()),
            Formatted::Changed(formatted) => Ok(vec![TextEdit {
                range: Range {
                    start: Position::default(),
                    end: position_of(&source, source.text().len()),
                },
                new_text: formatted,
            }]),
        }
    }

    /// The document `uri` names as the editor holds it, beside what its last check left. `None` for a document that is not open, and for one nothing has checked yet.
    fn held(&self, uri: &Uri) -> Option<(&Source, Arc<Placed>)> {
        let Document { path, source, .. } = self.documents.at(uri)?;
        let checked = self
            .answers
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(path)
            .cloned()?;

        Some((source.as_ref(), checked))
    }

    /// Where the name at a position of a document is declared. Nothing where no name stands there, where the declaration it stands in was edited since the document's last check, and where no file holds the declaration it names.
    fn definition(&self, params: &GotoDefinitionParams) -> Option<GotoDefinitionResponse> {
        let asked = &params.text_document_position_params;
        let (buffer, checked) = self.held(&asked.text_document.uri)?;
        let (answer, _) = answered_at(
            buffer.text(),
            &checked,
            offset_of(buffer.text(), asked.position),
        )?;
        let place = match &answer.stands {
            Stands::Declaration { described, .. } => described.declaration.as_ref()?.place()?,
            Stands::Local { bound, .. } | Stands::Field { bound, .. } => bound.as_ref()?,
            Stands::Module { place, .. } => place.as_ref()?,
            Stands::Term { .. } => return None,
        };

        self.located(place, &asked.text_document.uri)
            .map(GotoDefinitionResponse::Scalar)
    }

    /// Where each witness of the concept or the type named at a position of a document is written ([`witnessed_at`]). Nothing where no name stands there, for a declaration that is neither, and where the declaration it stands in was edited since the document's last check.
    fn implementations(&self, params: &GotoImplementationParams) -> Option<GotoDefinitionResponse> {
        let asked = &params.text_document_position_params;
        let (buffer, checked) = self.held(&asked.text_document.uri)?;
        let places = witnessed_at(
            buffer.text(),
            &checked,
            offset_of(buffer.text(), asked.position),
        )?;

        Some(GotoDefinitionResponse::Array(
            places
                .iter()
                .filter_map(|place| self.located(place, &asked.text_document.uri))
                .collect(),
        ))
    }

    /// What stands at a position of a document, as `wonder --at` answers it ([`markup`]), over the range it covers in the buffer. Nothing where nothing stands there, and where the declaration it stands in was edited since the document's last check.
    ///
    /// **A declaration's text is parsed here, where its head is asked for.** A check leaves where each declaration is written and no head, since a head for every name of a document is a parse for each and a reader asks for few: what a request pays is one declaration's, which is no document's.
    fn hover(&self, params: &HoverParams) -> Option<Hover> {
        let asked = &params.text_document_position_params;
        let (buffer, checked) = self.held(&asked.text_document.uri)?;
        let (answer, moved) = answered_at(
            buffer.text(),
            &checked,
            offset_of(buffer.text(), asked.position),
        )?;
        let answer = answer.shown();
        let range = &answer.range;

        Some(Hover {
            contents: HoverContents::Markup(MarkupContent {
                kind: MarkupKind::Markdown,
                value: markup(&answer),
            }),
            range: Some(Range {
                start: position_of(buffer, range.start.checked_add_signed(moved)?),
                end: position_of(buffer, range.end.checked_add_signed(moved)?),
            }),
        })
    }

    /// `span` as a place an editor opens, asked from the document at `asked`, which answers for its own file where that is open at another address too. In a document the editor holds it is where the span stands in the buffer, and nothing where the buffer was edited there since the span was taken; in any other file it is the span's own range.
    fn located(&self, span: &Span, asked: &Uri) -> Option<Location> {
        let path = span.source.identity()?;
        let opened = self
            .documents
            .at(asked)
            .filter(|document| document.path == path)
            .or_else(|| self.documents.read_at(path));
        let range = match opened {
            Some(Document { source: buffer, .. }) => {
                let moved = Standing::of(span.source.text(), buffer.text()).moved(span)?;

                Range {
                    start: position_of(buffer, span.start.checked_add_signed(moved)?),
                    end: position_of(buffer, span.end.checked_add_signed(moved)?),
                }
            }
            None => range_of(span),
        };

        Some(Location {
            uri: self
                .folders
                .address(path, opened.map(|document| &document.address))?,
            range,
        })
    }

    /// The ranges a selection grows through at each position asked, innermost first ([`selected`]). A position no checked text holds answers the empty range at it, since the protocol answers each position asked.
    fn selections(&self, params: &SelectionRangeParams) -> Vec<SelectionRange> {
        let held = self.held(&params.text_document.uri);

        params
            .positions
            .iter()
            .map(|position| {
                held.as_ref()
                    .and_then(|(buffer, checked)| {
                        selected(buffer, checked, offset_of(buffer.text(), *position))
                    })
                    .unwrap_or(SelectionRange {
                        range: Range {
                            start: *position,
                            end: *position,
                        },
                        parent: None,
                    })
            })
            .collect()
    }

    /// Where a document folds ([`folded`]): none for a document nothing has checked yet.
    fn folds(&self, params: &FoldingRangeParams) -> Vec<FoldingRange> {
        self.held(&params.text_document.uri)
            .map(|(buffer, checked)| folded(buffer, &checked))
            .unwrap_or_default()
    }

    /// The type beside each binder over the range asked that states none where it could ([`hinted`]): none for a document nothing has checked yet.
    fn hints(&self, params: &InlayHintParams) -> Vec<InlayHint> {
        self.held(&params.text_document.uri)
            .map(|(buffer, checked)| hinted(buffer, &checked, params.range))
            .unwrap_or_default()
    }

    /// Each segment of a document's paths that reaches a module, linked to the line of its `mod` line that names it ([`linked`]), the line written into the link as `#L` and its number, which an editor opens a file at: none for a document nothing has checked yet.
    fn links(&self, params: &DocumentLinkParams) -> Vec<DocumentLink> {
        let Some((buffer, checked)) = self.held(&params.text_document.uri) else {
            return Vec::new();
        };

        linked(buffer, &checked)
            .into_iter()
            .filter_map(|(range, declared)| {
                let location = self.located(declared, &params.text_document.uri)?;
                let target = Uri::from_str(&format!(
                    "{}#L{}",
                    location.uri.as_str(),
                    location.range.start.line + 1
                ))
                .ok()?;

                Some(DocumentLink {
                    range,
                    target: Some(target),
                    tooltip: None,
                    data: None,
                })
            })
            .collect()
    }

    /// What a document declares, as an outline: none for a document nothing has checked yet.
    fn symbols(&self, params: &DocumentSymbolParams) -> DocumentSymbolResponse {
        DocumentSymbolResponse::Nested(
            self.held(&params.text_document.uri)
                .map(|(buffer, checked)| outline(buffer, &checked))
                .unwrap_or_default(),
        )
    }

    /// The classes of a whole document as semantic tokens ([`tokens`]): none for a document nothing has checked yet.
    fn semantic_tokens(&self, params: &SemanticTokensParams) -> SemanticTokensResult {
        SemanticTokensResult::Tokens(SemanticTokens {
            result_id: None,
            data: self
                .held(&params.text_document.uri)
                .map(|(buffer, checked)| tokens(buffer, &checked))
                .unwrap_or_default(),
        })
    }
}

/// A request's answer as the value its response carries, or why it could not be written as one.
fn valued(value: serde_json::Result<serde_json::Value>) -> Result<serde_json::Value, String> {
    value.map_err(|error| error.to_string())
}

/// Answer the request `id` with `answered`: the value, or what refused it. One request the editor got wrong is that request failing, with the protocol's own code for it — never the session ending, which costs every open document its diagnostics until the editor restarts the server.
fn respond(
    connection: &Connection,
    id: RequestId,
    answered: Result<Result<serde_json::Value, String>, serde_json::Error>,
) -> Result<(), String> {
    let response = match answered {
        Err(error) => Response::new_err(
            id,
            lsp_server::ErrorCode::InvalidParams as i32,
            error.to_string(),
        ),
        Ok(Ok(value)) => Response::new_ok(id, value),
        Ok(Err(message)) => {
            Response::new_err(id, lsp_server::ErrorCode::RequestFailed as i32, message)
        }
    };

    reply(connection, response)
}

/// Send the editor `response`.
fn reply(connection: &Connection, response: Response) -> Result<(), String> {
    connection
        .sender
        .send(Message::Response(response))
        .map_err(|error| error.to_string())
}

/// How a buffer stands against the text it was last checked as: what the two share at their starts and what they share at their ends, in bytes.
///
/// **Each is taken whole, so the two may overlap.** Text typed above a declaration that opens as the declaration does — a `let` above a `let` — reads from the start as an insertion inside it, a few bytes in, and from the end as the insertion above it that it is. A span standing under either reading stands.
struct Standing<'a> {
    checked: &'a str,
    held: &'a str,
    before: usize,
    after: usize,
}

impl<'a> Standing<'a> {
    fn of(checked: &'a str, held: &'a str) -> Self {
        let same = |(one, other): &(u8, u8)| one == other;

        Self {
            checked,
            held,
            before: checked.bytes().zip(held.bytes()).take_while(same).count(),
            after: checked
                .bytes()
                .rev()
                .zip(held.bytes().rev())
                .take_while(same)
                .count(),
        }
    }

    /// How far `span`, taken in the checked text, has moved in the buffer, where it stands there: not at all in what the two share at their starts, and by the difference in length in what they share at their ends. `None` for a span a difference reaches, which is text being edited, and for one a difference touches with a character that reads on as part of a path: a name a keystroke is extending is no longer the name that was checked.
    fn moved(&self, span: &Span) -> Option<isize> {
        let grown = self.held.len().cast_signed() - self.checked.len().cast_signed();
        let joins = |character: Option<char>| {
            character.is_some_and(|character| is_identifier_char(character) || character == '/')
        };

        // What follows the span in each text is the same character, or in neither one that joins it.
        let follows = |text: &str| text[span.end..].chars().next();
        if span.end < self.before
            || (span.end == self.before
                && !joins(follows(self.checked))
                && !joins(follows(self.held)))
        {
            return Some(0);
        }

        // And what precedes it, where it stands by the texts' ends.
        let shared = self.checked.len() - self.after;
        let precedes = |text: &str, start: usize| text[..start].chars().next_back();
        let stands = span.start > shared
            || (span.start == shared
                && !joins(precedes(self.checked, span.start))
                && !joins(precedes(self.held, span.start.checked_add_signed(grown)?)));

        stands.then_some(grown)
    }
}

/// What stands at `offset` of `buffer`, by what the buffer's last check left, beside how far the text it stands in has moved since: what [`Placed::answer`] finds in the text that holds the offset, where that text stands in the buffer as it was checked.
fn answered_at(buffer: &str, checked: &Placed, offset: usize) -> Option<(Answer, isize)> {
    let standing = Standing::of(checked.texts.first()?.text.source.text(), buffer);

    checked.texts.iter().find_map(|written| {
        let moved = standing.moved(&written.text)?;
        let answer = checked.answer(written, offset.checked_add_signed(-moved)?)?;

        Some((answer, moved))
    })
}

/// How many levels deep a message may nest for a reader held to the smallest limit any we know of states: `serde_json`'s, which refuses the 128th unless its caller lifts that. Neovim's reader stops at a thousand, and VS Code's client converts a level a call.
const READ_LEVELS: usize = 127;

/// The most ranges a position's selection is answered with, the declaration's among them.
///
/// The answer nests each range in the one before it, so whoever writes it, reads it or lets it go goes as deep as the chain is long, the client included, and one that reads no deeper than it is refuses the whole of it. Beside the chain a message nests four levels: itself and the list of its answers around it, and in the innermost its range and that one's ends.
const SELECTIONS: usize = READ_LEVELS - 4;

/// The selection at `offset` of `buffer` and each one it grows to, by what the buffer's last check left: the terms of the text that holds the offset, innermost first and no more than [`SELECTIONS`] with it, then the text itself. Nothing where no text stands there as it was checked.
///
/// The terms come a term before the ones it holds (`Written::terms`), so the ones holding the offset run from the outermost in; a term beside the last one kept, as one starting where its sibling ends does at the offset they share, is passed over, so each range holds the next.
fn selected(buffer: &Source, checked: &Placed, offset: usize) -> Option<SelectionRange> {
    let standing = Standing::of(checked.texts.first()?.text.source.text(), buffer.text());

    checked.texts.iter().find_map(|written| {
        let moved = standing.moved(&written.text)?;
        let at = offset.checked_add_signed(-moved)?;
        let holds =
            |outer: &Span, start: usize, end: usize| outer.start <= start && end <= outer.end;
        if !holds(&written.text, at, at) {
            return None;
        }

        let mut terms = Vec::<&Span>::new();
        for term in &written.terms {
            let innermost = terms.last().copied().unwrap_or(&written.text);
            if holds(term, at, at) && holds(innermost, term.start, term.end) {
                terms.push(term);
            }
        }
        // The outermost terms are the ones left out, and the text stays.
        let left_out = terms.len().saturating_sub(SELECTIONS - 1);

        iter::once(&written.text)
            .chain(terms.into_iter().skip(left_out))
            .try_fold(None::<SelectionRange>, |parent, span| {
                let range = Range {
                    start: position_of(buffer, span.start.checked_add_signed(moved)?),
                    end: position_of(buffer, span.end.checked_add_signed(moved)?),
                };

                Some(match parent {
                    Some(outer) if outer.range == range => Some(outer),
                    parent => Some(SelectionRange {
                        range,
                        parent: parent.map(Box::new),
                    }),
                })
            })?
    })
}

/// One fold for each text of `buffer` that spans more than one line, by what its last check left: a declaration's, or the term a program closes with, where it stands in the buffer as it was checked.
fn folded(buffer: &Source, checked: &Placed) -> Vec<FoldingRange> {
    let Some(first) = checked.texts.first() else {
        return Vec::new();
    };
    let standing = Standing::of(first.text.source.text(), buffer.text());

    checked
        .texts
        .iter()
        .filter_map(|written| {
            let moved = standing.moved(&written.text)?;
            let start = position_of(buffer, written.text.start.checked_add_signed(moved)?);
            let end = position_of(buffer, written.text.end.checked_add_signed(moved)?);

            (start.line < end.line).then_some(FoldingRange {
                start_line: start.line,
                start_character: Some(start.character),
                end_line: end.line,
                end_character: Some(end.character),
                kind: None,
                collapsed_text: None,
            })
        })
        .collect()
}

/// A hint after each written binder of `buffer` within `range` that states no type where its form takes one ([`crate::Written::untyped`]): `: ` and the type it was opened at, as a reader standing there writes it ([`crate::Written::binders`]), read off `checked`, the document's last check. Nothing for a declaration edited since, whose binders that check holds at other places, and for a binder no type was settled for.
fn hinted(buffer: &Source, checked: &Placed, range: Range) -> Vec<InlayHint> {
    let Some(first) = checked.texts.first() else {
        return Vec::new();
    };
    let standing = Standing::of(first.text.source.text(), buffer.text());
    let (start, end) = (
        offset_of(buffer.text(), range.start),
        offset_of(buffer.text(), range.end),
    );

    checked
        .texts
        .iter()
        .filter_map(|written| Some((written, standing.moved(&written.text)?)))
        .flat_map(|(written, moved)| {
            written.untyped.iter().filter_map(move |binder| {
                let (at, _) = written.bound.get(binder)?;
                let type_ = written.binders.get(binder)?;
                let after = at.end.checked_add_signed(moved)?;

                (start <= after && after <= end).then(|| InlayHint {
                    position: position_of(buffer, after),
                    label: InlayHintLabel::String(format!(": {type_}")),
                    kind: Some(InlayHintKind::TYPE),
                    text_edits: None,
                    tooltip: None,
                    padding_left: None,
                    padding_right: None,
                    data: None,
                })
            })
        })
        .collect()
}

/// Each segment of `buffer`'s paths that reaches a module, where it stands in the buffer, beside where the module's `mod` line names it, by what the buffer's last check left: none for a module no such line declares, a mount's root among them, nor for a segment the buffer was edited at since.
fn linked<'a>(buffer: &Source, checked: &'a Placed) -> Vec<(Range, &'a Span)> {
    let Some(first) = checked.texts.first() else {
        return Vec::new();
    };
    let standing = Standing::of(first.text.source.text(), buffer.text());

    checked
        .texts
        .iter()
        .flat_map(|written| &written.modules)
        .filter_map(|(segment, module)| {
            let moved = standing.moved(segment)?;
            let declared = checked.modules.get(module)?.as_ref()?;
            let range = Range {
                start: position_of(buffer, segment.start.checked_add_signed(moved)?),
                end: position_of(buffer, segment.end.checked_add_signed(moved)?),
            };

            Some((range, declared))
        })
        .collect()
}

/// Where each witness of the concept or the type named at `offset` of `buffer` is written, its head, by what the buffer's last check left ([`Described::witnesses`](crate::Described::witnesses)): nothing where no name stands there, and nothing for a declaration that is neither a concept nor a type.
fn witnessed_at(buffer: &str, checked: &Placed, offset: usize) -> Option<Vec<Span>> {
    let (answer, _) = answered_at(buffer, checked, offset)?;
    let Stands::Declaration { described, .. } = answer.stands else {
        return None;
    };

    Some(
        described
            .witnesses?
            .into_iter()
            .filter_map(|witness| witness.place().cloned())
            .collect(),
    )
}

/// What stands at a place as an editor shows it, in Markdown: a declaration by its head as source, or the path it is exposed at where its text states none, a structure's field within its structure's head, a local and a tuple type's field by its name, a module by its path and a term by its text; then each fact a block states of it a line ([`Answer::facts`]); then the prose above a declaration or a field; and last the `use` line a bare name came in through, as it is written.
fn markup(answer: &Answer) -> String {
    let fenced = |source: &str| format!("```curios\n{source}\n```");
    let facts = answer
        .facts()
        .into_iter()
        .map(|fact| match fact.values.as_slice() {
            [] => fact.lead,
            values => format!("{} {}", fact.lead, values.join(", ")),
        })
        .collect::<Vec<_>>();
    let (shown, prose) = match &answer.stands {
        Stands::Term { written, .. } => (written.clone(), Vec::new()),
        Stands::Local { name, .. } => (name.clone(), Vec::new()),
        Stands::Field {
            label, declaration, ..
        } => match declaration.as_ref().and_then(Declaration::heading) {
            Some(heading) => (heading.written(), heading.prose),
            None => (label.clone(), Vec::new()),
        },
        Stands::Module { path, .. } => (path.clone(), Vec::new()),
        Stands::Declaration { described, .. } => match described
            .declaration
            .as_ref()
            .and_then(|declaration| declaration.heading())
        {
            // A member is shown within its owner's head, and any other by its head alone.
            Some(heading) if heading.member.is_some() => (heading.written(), heading.prose),
            Some(heading) => (heading.head, heading.prose),
            None => (described.asked.clone(), Vec::new()),
        },
    };

    let mut parts = vec![fenced(&shown)];
    if !facts.is_empty() {
        parts.push(facts.join("  \n"));
    }
    if !prose.is_empty() {
        parts.push(prose.join("\n"));
    }
    // The `use` line a bare name came in through, as it is written.
    if let Stands::Declaration {
        brought: Some(brought),
        ..
    } = &answer.stands
    {
        parts.push(fenced(
            &brought.line.source.text()[brought.line.start..brought.line.end],
        ));
    }

    parts.join("\n\n")
}

/// What `buffer` declares, by what its last check left: each definition of each text that stands in the buffer as it was checked, a constructor under its type and a method under its concept.
fn outline(buffer: &Source, checked: &Placed) -> Vec<DocumentSymbol> {
    let Some(first) = checked.texts.first() else {
        return Vec::new();
    };
    let standing = Standing::of(first.text.source.text(), buffer.text());

    let mut symbols = Vec::<DocumentSymbol>::new();
    for written in &checked.texts {
        let Some(moved) = standing.moved(&written.text) else {
            continue;
        };
        let range = |span: &Span| Range {
            start: position_of(buffer, span.start.saturating_add_signed(moved)),
            end: position_of(buffer, span.end.saturating_add_signed(moved)),
        };

        // The definition of this text the members after it are shown under.
        let mut owner = None;
        for (named, described) in written
            .names
            .iter()
            .filter(|named| named.declares)
            .filter_map(|named| Some((named, checked.declarations.get(&named.named)?)))
        {
            let (kind, member) = match described.declared {
                Declared::Function | Declared::Foreign | Declared::Test => {
                    (SymbolKind::FUNCTION, false)
                }
                Declared::Value => (SymbolKind::CONSTANT, false),
                Declared::Type => (SymbolKind::TYPE_PARAMETER, false),
                Declared::Inductive => (SymbolKind::ENUM, false),
                Declared::Struct => (SymbolKind::STRUCT, false),
                Declared::Concept => (SymbolKind::INTERFACE, false),
                Declared::Witness => (SymbolKind::OBJECT, false),
                Declared::Constructor => (SymbolKind::ENUM_MEMBER, true),
                Declared::Method => (SymbolKind::METHOD, true),
            };
            // A witness is known by its head as written, and every other definition by the last segment of its path.
            let name = match described.declared {
                Declared::Witness => described.asked.as_str(),
                _ => described.path.rsplit('/').next().unwrap_or_default(),
            };
            let label = range(&named.written);

            match owner.filter(|_| member) {
                Some(owner) => {
                    let owner: &mut DocumentSymbol = &mut symbols[owner];
                    owner
                        .children
                        .get_or_insert_default()
                        .push(symbol(name, kind, label, label));
                }
                None => {
                    owner = Some(symbols.len());
                    symbols.push(symbol(name, kind, range(&written.text), label));
                }
            }
        }
    }

    symbols
}

/// One entry of an outline: `name`, over `range`, selected at `label`.
#[expect(
    deprecated,
    reason = "the protocol's symbol still declares the `deprecated` field its `tags` replaced, and a struct with no default is built by naming every field"
)]
fn symbol(name: &str, kind: SymbolKind, range: Range, label: Range) -> DocumentSymbol {
    DocumentSymbol {
        name: name.to_string(),
        detail: None,
        kind,
        tags: None,
        deprecated: None,
        range,
        selection_range: label,
        children: None,
    }
}

/// The protocol's token type a class is encoded as, and whether it carries `readonly`: the class set's legend, mapped once over every class, so a class added is given its type before anything compiles (`documentation/design/tooling/curios-is-coloured-from-one-class-set.md`). `None` for a lexical class, which no record answers and a grammar paints by itself.
fn encoded(class: Class) -> Option<(SemanticTokenType, bool)> {
    Some(match class {
        Class::Module => (SemanticTokenType::NAMESPACE, false),
        Class::Type => (SemanticTokenType::TYPE, false),
        Class::Constructor => (SemanticTokenType::ENUM_MEMBER, false),
        Class::Concept => (SemanticTokenType::INTERFACE, false),
        Class::Method => (SemanticTokenType::METHOD, false),
        Class::Function => (SemanticTokenType::FUNCTION, false),
        Class::Value => (SemanticTokenType::VARIABLE, true),
        Class::Field => (SemanticTokenType::PROPERTY, false),
        Class::Parameter => (SemanticTokenType::PARAMETER, false),
        Class::TypeParameter => (SemanticTokenType::TYPE_PARAMETER, false),
        Class::Local => (SemanticTokenType::VARIABLE, false),
        Class::Keyword => (SemanticTokenType::KEYWORD, false),
        Class::Boolean
        | Class::Sort
        | Class::Number
        | Class::String
        | Class::Character
        | Class::Escape
        | Class::Comment
        | Class::DocumentationComment
        | Class::Operator
        | Class::Punctuation
        | Class::Goal
        | Class::Decorator => return None,
    })
}

/// The modifiers a token carries, each a bit at its place here: where what a span names is declared, where it lies in the library the compiler was built with, and a value's.
const MODIFIERS: [SemanticTokenModifier; 3] = [
    SemanticTokenModifier::DECLARATION,
    SemanticTokenModifier::DEFAULT_LIBRARY,
    SemanticTokenModifier::READONLY,
];

/// The legend tokens are encoded over: each type a class is encoded as, once, in the order the class set names them ([`encoded`]), and the [`MODIFIERS`].
fn legend() -> SemanticTokensLegend {
    let mut token_types = Vec::new();
    for (type_, _) in Class::ALL.into_iter().filter_map(encoded) {
        if !token_types.contains(&type_) {
            token_types.push(type_);
        }
    }

    SemanticTokensLegend {
        token_types,
        token_modifiers: MODIFIERS.to_vec(),
    }
}

/// The classes `checked`, `buffer`'s last check, leaves of it ([`Placed::classes`]), as the protocol encodes semantic tokens over [`legend`]: each where it stands in the buffer, a text a difference reaches answering none as it answers no place ([`Standing`]), its line and its start in UTF-16 and each relative to the token before it, as every position here is converted at the boundary.
fn tokens(buffer: &Source, checked: &Placed) -> Vec<SemanticToken> {
    let Some(first) = checked.texts.first() else {
        return Vec::new();
    };
    let standing = Standing::of(first.text.source.text(), buffer.text());
    let legend = legend();
    let bit = |modifier: &SemanticTokenModifier| {
        MODIFIERS
            .iter()
            .position(|known| known == modifier)
            .map_or(0, |place| 1 << place)
    };

    let mut placed = Vec::new();
    for classed in checked.classes() {
        let Some((type_, readonly)) = encoded(classed.class) else {
            continue;
        };
        let span = &classed.span;
        let Some(moved) = standing.moved(&classed.text) else {
            continue;
        };
        let (Some(start), Some(end)) = (
            span.start.checked_add_signed(moved),
            span.end.checked_add_signed(moved),
        ) else {
            continue;
        };
        let Position { line, character } = position_of(buffer, start);
        let length = u32::try_from(buffer.text()[start..end].encode_utf16().count())
            .expect("a token is shorter than a document");
        let token_type = legend
            .token_types
            .iter()
            .position(|known| *known == type_)
            .and_then(|place| u32::try_from(place).ok())
            .expect("the legend holds every type a class is encoded as");
        let modifiers = [
            (classed.declaration, SemanticTokenModifier::DECLARATION),
            (
                classed.default_library,
                SemanticTokenModifier::DEFAULT_LIBRARY,
            ),
            (readonly, SemanticTokenModifier::READONLY),
        ]
        .iter()
        .filter(|(holds, _)| *holds)
        .fold(0, |bits, (_, modifier)| bits | bit(modifier));
        placed.push((line, character, length, token_type, modifiers));
    }
    placed.sort_unstable();

    let mut before = (0, 0);
    placed
        .into_iter()
        .map(
            |(line, character, length, token_type, token_modifiers_bitset)| {
                let delta_start = match line == before.0 {
                    true => character - before.1,
                    false => character,
                };
                let delta_line = line - before.0;
                before = (line, character);

                SemanticToken {
                    delta_line,
                    delta_start,
                    length,
                    token_type,
                    token_modifiers_bitset,
                }
            },
        )
        .collect()
}

/// The requests the client takes to ask again for what a check leaves, by their methods, sent from the server once a check has answered what an earlier one left: for its semantic tokens, and for its type hints.
fn refreshes(params: &InitializeParams) -> Vec<&'static str> {
    let workspace = params.capabilities.workspace.as_ref();
    let tokens = workspace
        .and_then(|workspace| workspace.semantic_tokens.as_ref())
        .and_then(|tokens| tokens.refresh_support);
    let hints = workspace
        .and_then(|workspace| workspace.inlay_hint.as_ref())
        .and_then(|hints| hints.refresh_support);

    [
        (tokens, SemanticTokensRefresh::METHOD),
        (hints, InlayHintRefreshRequest::METHOD),
    ]
    .into_iter()
    .filter_map(|(taken, method)| (taken == Some(true)).then_some(method))
    .collect()
}

/// A check the compiler panicked in, as the panic's report tells it.
struct Stopped(CompilerFault);

impl Stopped {
    /// What the editor is shown of the document whose check stopped: one error, at its start, since it is about no place in the text, saying the panic's report as an editor lists a diagnostic, by a first line that says what happened.
    fn diagnostic(&self) -> Diagnostic {
        Diagnostic {
            range: Range::default(),
            severity: Some(DiagnosticSeverity::ERROR),
            message: self.0.report().listed(),
            ..Diagnostic::default()
        }
    }
}

/// `check` run to its end, or how it stopped where the compiler panicked in it.
///
/// Unwind safety is the caller's to restore, and the analyst restores it: it makes anew the session a unit kept mid-check may be half-written in, and the rest of what the thread holds was whole when the panic struck: the restored prelude is never written, a cache of the compiler's holds only entries finished before it, and every lock passes over a poison.
fn caught<T>(check: impl FnOnce() -> T) -> Result<T, Stopped> {
    catch_unwind(AssertUnwindSafe(check))
        .map_err(|panicked| Stopped(CompilerFault::caught(&*panicked)))
}

/// The analysis thread's state: the compiler's inputs, what it last published, what it leaves for a place to be answered from, and the way back to the editor.
struct Analyst {
    answers: Answers,
    judging: Judging,
    manifest: Option<PathBuf>,
    /// The cabinet the command line was handed, which a governing package is opened with.
    cabinet: Option<PathBuf>,
    folders: Folders,
    /// The documents of the batch in hand, which say where a list goes.
    opened: Documents,
    /// What the editor is shown, so a diagnostic that moved or vanished is cleared where it was.
    shown: Shown,
    /// How long the last batch of checks took — what the settle before the next burst is a fraction of. `None` until one has run.
    spent: Option<Duration>,
    /// The requests the client takes to ask again for what a check leaves ([`refreshes`]).
    refreshes: Vec<&'static str>,
    /// How many refreshes were asked for: what keeps each request's id apart from the last's.
    refreshed: u64,
    sender: Box<dyn Fn(Message) -> Result<(), String> + Send>,
    /// How many progresses this session has told, where the client takes them: what each next token is numbered by. `None` where the client advertises no work-done progress, which then hears none.
    progress: Option<u64>,
}

impl Analyst {
    /// Check until the channel closes, which is the protocol thread finishing.
    fn run(&mut self, inbox: &mpsc::Receiver<Job>) -> Result<(), String> {
        // Made here rather than held on the analyst, because a kept unit holds the compiler's `Rc` spans: it can neither be made before the spawn nor handed across it, and this thread is the only one that ever reads it.
        let mut session = Session::default();

        while let Ok(first) = inbox.recv() {
            // A closed channel ends the batch exactly as a timeout does, and the outer `recv` is what reports it.
            let (documents, mut dirty) =
                batch(self.spent, first, |wait| inbox.recv_timeout(wait).ok());

            // Warming is worth running on an idle analyst and never in front of a document, so it is dropped rather than reordered — the module documentation says why.
            if dirty.values().any(|raised| *raised != Raised::Warming) {
                dirty.retain(|_, raised| *raised != Raised::Warming);
            }

            let texts = documents.texts();
            self.opened = documents;

            // A document closed since its check was asked for is on disk alone, and its subject answers for it where another document of it is open.
            dirty.retain(|path, raised| *raised == Raised::Warming || texts.contains_key(path));
            self.shown.hold(&texts);

            let overlay = Overlay::of(texts);
            let started = Instant::now();
            for (document, raised) in &dirty {
                match caught(|| self.check(document, *raised, &overlay, &session)) {
                    Ok(checked) => checked?,
                    Err(stopped) => {
                        session = Session::default();
                        self.stopped(document, *raised, &stopped)?;
                    }
                }
            }

            for at in self.shown.forget() {
                self.publish(at, Vec::new())?;
            }

            // What the next burst is weighed against. A batch that checked nothing measures nothing: a save with no document open names none.
            if !dirty.is_empty() {
                self.spent = Some(started.elapsed());
            }

            // A document's tokens and hints were last answered from the check before this one, so the client is asked to ask again, once a batch, and only where a document was checked.
            if dirty.values().any(|raised| *raised != Raised::Warming) {
                self.refresh()?;
            }
        }

        Ok(())
    }

    /// Ask the client to request again what it takes a refresh of, for every document, each under an id no earlier request holds. The client's answer is a response the loop drops.
    fn refresh(&mut self) -> Result<(), String> {
        self.refreshed += 1;
        for method in &self.refreshes {
            let request = lsp_server::Request::new(
                RequestId::from(format!("{method}/{}", self.refreshed)),
                method.to_string(),
                serde_json::Value::Null,
            );
            (self.sender)(Message::Request(request))?;
        }

        Ok(())
    }

    /// Check `document` from `overlay`, and publish what it reported.
    fn check(
        &mut self,
        document: &Path,
        raised: Raised,
        overlay: &Overlay,
        session: &Session,
    ) -> Result<(), String> {
        // The document's own directory stands in for a working directory, which a file's placement never reads — so a server started somewhere since deleted still answers. A warming job names the workspace root rather than a file, and asks about the package governing it, which is the same question with no subject.
        let (sought, directory) = match raised {
            Raised::Warming => (Sought::Nothing, document),
            Raised::Document => (
                Sought::File(document.to_path_buf()),
                document.parent().unwrap_or(document),
            ),
        };
        let selection = Selection::of(
            sought,
            self.manifest.as_deref(),
            directory,
            overlay,
            self.cabinet.as_deref(),
        );
        // The project a check that filed collects, where it files into the project's own cabinet: one the command line named for every project is collected within each address alone.
        let collected = match (&selection, &self.cabinet) {
            (Ok(selection), None) => selection.root().map(Path::to_path_buf),
            _ => None,
        };
        let asked = selection.and_then(Asked::every);
        // What the editor is shown of this check is kept by its subject, and by the document alone where nothing that governs it can be read.
        let subject = asked
            .as_ref()
            .ok()
            .and_then(|asked| SubjectName::of(asked))
            .unwrap_or_else(|| SubjectName::alone(document));
        let judging = &self.judging;
        // What the document writes, read off the subject's lowering in this check's own fold: a file selects one subject, the unit that declares it or itself.
        let mut written = None;
        let records = match asked {
            Ok(asked) => asked
                .into_iter()
                .flat_map(|asked| {
                    let asked = asked.reusing(session);
                    let Diagnosed {
                        diagnostics,
                        placed: texts,
                        ..
                    } = match raised {
                        Raised::Warming => asked.diagnosed(judging, overlay, &mut Silent),
                        Raised::Document => match &mut self.progress {
                            Some(told) => asked.checked(
                                judging,
                                overlay,
                                document,
                                &mut Reporting {
                                    sender: &*self.sender,
                                    told,
                                    open: None,
                                },
                            ),
                            None => asked.checked(judging, overlay, document, &mut Silent),
                        },
                    };
                    written.get_or_insert(texts);

                    diagnostics
                })
                .collect(),
            // A scope that cannot be assembled is an answer about the document, not a server failure: the manifest is what is wrong, and the document is where the editor is looking.
            Err(report) => vec![Diagnosis {
                severity: Severity::Error,
                report: *report,
            }],
        };

        if session.take_filed()
            && let Some(root) = &collected
        {
            collect_project(root, SystemTime::now());
        }

        // A warming check is run for what it leaves on this thread and in the cabinet, never for what it says: it names a directory, so every record it holds is about a file no editor has opened, and a manifest it cannot find is not a fault to report to anybody.
        if raised == Raised::Warming {
            return Ok(());
        }

        let mut by_path: BTreeMap<PathBuf, Vec<Diagnostic>> = BTreeMap::new();
        by_path.entry(document.to_path_buf()).or_default();
        for record in records {
            let (path, diagnostic) = adapt(document, &record, |path| self.address(path));
            by_path.entry(path).or_default().push(diagnostic);
        }

        let said = by_path
            .into_iter()
            .map(|(path, diagnostics)| {
                let of = match path == document {
                    true => subject.clone(),
                    false => self
                        .declaring(&path, overlay)
                        .unwrap_or_else(|| subject.clone()),
                };
                let at = self.addresses(&path);

                (
                    path,
                    Spoken {
                        of,
                        at,
                        diagnostics,
                    },
                )
            })
            .collect();
        for (at, diagnostics) in self.shown.check(document, subject, said) {
            self.publish(at, diagnostics)?;
        }

        // Left for the protocol thread to answer a place from (see [`Answers`]), after the publish, so what a check says waits on nothing a request may ask later. A document whose subject has nothing to read leaves none, which answers every place of it with nothing.
        self.answers
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(
                document.to_path_buf(),
                Arc::new(written.flatten().unwrap_or_default()),
            );

        Ok(())
    }

    /// Answer the check of `document` that `stopped`: a document's is shown at the document as [`Stopped::diagnostic`] says, in place of all its subject last said, and a warming check's is the log's alone, since a warming check publishes nothing.
    fn stopped(
        &mut self,
        document: &Path,
        raised: Raised,
        stopped: &Stopped,
    ) -> Result<(), String> {
        if raised == Raised::Warming {
            return Ok(());
        }

        let at = self.addresses(document);
        for (at, diagnostics) in self.shown.stopped(document, at, stopped.diagnostic()) {
            self.publish(at, diagnostics)?;
        }

        Ok(())
    }

    /// Send the editor what is said of the file at `uri`, by the version of it that was checked, which is how an editor that has moved on since places the list.
    fn publish(&self, uri: Uri, diagnostics: Vec<Diagnostic>) -> Result<(), String> {
        let version = self.opened.version(&uri);

        (self.sender)(Message::Notification(lsp_server::Notification::new(
            PublishDiagnostics::METHOD.to_string(),
            PublishDiagnosticsParams {
                uri,
                diagnostics,
                version,
            },
        )))
    }

    /// Every address the editor is sent what is said of the file at `path`: each it is open at, or the one its folder leads to where it is open at none.
    fn addresses(&self, path: &Path) -> Vec<Uri> {
        let opened = self.opened.addresses(path);

        match opened.is_empty() {
            true => self.folders.address(path, None).into_iter().collect(),
            false => opened,
        }
    }

    /// The one address a place in the file at `path` is named by, beside what is said of another.
    fn address(&self, path: &Path) -> Option<Uri> {
        let opened = self.opened.read_at(path);

        self.folders
            .address(path, opened.map(|document| &document.address))
    }

    /// The subject `file` belongs to, placed as a document at it would be. `None` where what governs it cannot be read.
    fn declaring(&self, file: &Path, overlay: &Overlay) -> Option<SubjectName> {
        let selection = Selection::of(
            Sought::File(file.to_path_buf()),
            self.manifest.as_deref(),
            file.parent().unwrap_or(file),
            overlay,
            self.cabinet.as_deref(),
        );

        SubjectName::of(&selection.and_then(Asked::every).ok()?)
    }
}

/// The batch `first` opens: the last overlay among it and every job `next` hands over within the wait it is asked for, and each document they named with why.
///
/// Coalesce and settle: everything behind the first job is newer, so the last overlay wins and every document any of them named is checked once against it, and the wait is what makes a burst arriving at an idle analyst one check rather than two.
///
/// `next` is the one place a clock enters, and an argument so that what a batch asks of it is a value: a burst sent from outside the process is one only where the scheduler delivers it inside the wait, which no test can hold it to.
fn batch(
    spent: Option<Duration>,
    first: Job,
    mut next: impl FnMut(Duration) -> Option<Job>,
) -> (Documents, BTreeMap<PathBuf, Raised>) {
    let mut documents = first.documents;
    let mut dirty = BTreeMap::new();
    dirty.extend(first.paths.into_iter().map(|path| (path, first.raised)));
    while let Some(job) = next(settle(spent, &dirty)) {
        documents = job.documents;
        dirty.extend(job.paths.into_iter().map(|path| (path, job.raised)));
    }

    (documents, dirty)
}

/// How long to wait for another job before compiling what is in hand, `spent` being what the last batch of checks cost.
///
/// A fraction of what the last check cost, capped — so the wait is worth having where a check is expensive and vanishes where it is not, and the first check of a session, with nothing to weigh against, is never delayed at all. The exception is a batch holding nothing but a warming check: that one is worth the whole cap, because it exists to use an idle analyst and a document arriving is precisely the reason to drop it.
///
/// Recomputed as the batch grows rather than taken once, since a warming batch stops being one the moment a document joins it.
fn settle(spent: Option<Duration>, dirty: &BTreeMap<PathBuf, Raised>) -> Duration {
    if dirty.values().all(|raised| *raised == Raised::Warming) {
        return SETTLE;
    }

    spent.map_or(Duration::ZERO, |spent| (spent / SETTLE_SHARE).min(SETTLE))
}

/// The directory the editor opened, for the warming check: its first workspace folder.
///
/// **`rootUri` is deliberately not read.** The protocol deprecated it in favour of workspace folders in 3.6, and a client old enough to send only that one predates every editor this language is served in. Reading it anyway would cost a `deprecated` suppression for a client nobody has, and warming is an optimization that degrades into none: a session with no folder named here checks its first document cold.
fn workspace_root(params: &InitializeParams) -> Option<PathBuf> {
    let folder = params.workspace_folders.as_ref()?.first()?;

    path_of(&folder.uri)
}

/// One record as the protocol's diagnostic, and the file it belongs to — the one its span's text lies in, and the checked document itself, at its first position, where it has no place or a place no file on the machine holds. Each note of its report placed in a file is a place related to it, which an editor shows beside the message and jumps to; one placed where no file holds the text closes the message instead, spelled as a report spells it, so an editor is handed no place it cannot open. A report with no place in a file says what it is about in its message ([`closing`]), which the document's first position does not.
fn adapt(
    document: &Path,
    record: &Diagnosis,
    address: impl Fn(&Path) -> Option<Uri>,
) -> (PathBuf, Diagnostic) {
    let severity = match record.severity {
        Severity::Error => DiagnosticSeverity::ERROR,
        Severity::Goal => DiagnosticSeverity::INFORMATION,
        Severity::Lint => DiagnosticSeverity::WARNING,
    };

    let filed = |span: &Span| span.source.identity().map(Path::to_path_buf);
    let placed = record
        .report
        .span()
        .and_then(|span| Some((filed(span)?, range_of(span))));
    let unplaced = placed.is_none();
    let (path, range) = placed.unwrap_or_else(|| (document.to_path_buf(), Range::default()));
    let related = record
        .report
        .notes
        .iter()
        .filter_map(|note| {
            Some(DiagnosticRelatedInformation {
                location: Location {
                    uri: address(&filed(&note.span)?)?,
                    range: range_of(&note.span),
                },
                message: note.message.clone(),
            })
        })
        .collect::<Vec<_>>();
    // An editor lists a diagnostic by its first line, where a tag alone names nothing of the program. A goal's first line is its answer already.
    let mut message = match record.severity {
        Severity::Goal => record.report.message(),
        Severity::Error | Severity::Lint => record.report.listed(),
    };
    if unplaced {
        message.push_str(&closing(&record.report));
    }
    for note in &record.report.notes {
        if note.span.source.file().is_none() {
            message.push_str(&format!(
                "\n{}; {}",
                note.message,
                note.span.place(&Style::plain())
            ));
        }
    }

    (
        path,
        Diagnostic {
            range,
            severity: Some(severity),
            // No `source`: an editor appends it to the message's last line (Zed writes `expected: Str (curios)`, which reads as one clause), it trims a trailing newline that would have moved it, and with one server for the language it identifies nothing.
            message,
            related_information: (!related.is_empty()).then_some(related),
            ..Diagnostic::default()
        },
    )
}

/// The line that says what `report` is about, as its block closes on it, beneath a message no range stands beside. Empty for a report about nothing in particular.
fn closing(report: &Report) -> String {
    report
        .closes_on(&Style::plain())
        .map(|about| format!("\n  about: {about}"))
        .unwrap_or_default()
}

/// What a request that failed is answered with: `report` as an editor lists one, and what it is about, since a response carries no place.
fn refusal(report: &Report) -> String {
    format!("{}{}", report.listed(), closing(report))
}

/// The span's byte range as protocol positions: line, and the UTF-16 unit count from the line's start — the one place the protocol's unit is spoken.
fn range_of(span: &Span) -> Range {
    let text = span.source.text();
    // An empty span still has to be visible, so it covers the character it points at.
    let end = match span.end > span.start {
        true => span.end,
        false => text[span.start..]
            .chars()
            .next()
            .map_or(span.start, |c| span.start + c.len_utf8()),
    };

    Range {
        start: position_of(&span.source, span.start),
        end: position_of(&span.source, end),
    }
}

/// `offset` of `source` as a protocol position: its line, which the source finds by its line starts, so a document's places cost what they name and not the lines before each, and the UTF-16 units from the line's start to it.
fn position_of(source: &Source, offset: usize) -> Position {
    let text = source.text();
    let offset = offset.min(text.len());
    let (line, line_start) = source.line_of(offset);
    let character = text[line_start..offset]
        .chars()
        .map(char::len_utf16)
        .sum::<usize>();

    Position {
        line: line as u32,
        character: character as u32,
    }
}

/// The byte offset of a protocol position in `text`, the inverse of [`position_of`]: a position past a line's end is the line's end, and one past the last line the text's.
fn offset_of(text: &str, position: Position) -> usize {
    let start = text
        .split_inclusive('\n')
        .take(position.line as usize)
        .map(str::len)
        .sum::<usize>();
    let line = text[start..].split('\n').next().unwrap_or_default();

    let mut units = 0;
    let mut within = line.len();
    for (offset, character) in line.char_indices() {
        if units >= position.character as usize {
            within = offset;
            break;
        }
        units += character.len_utf16();
    }

    start + within
}

fn reply_unhandled(connection: &Connection, id: RequestId, method: &str) -> Result<(), String> {
    reply(
        connection,
        Response::new_err(
            id,
            lsp_server::ErrorCode::MethodNotFound as i32,
            format!("{method} is not served"),
        ),
    )
}

mod address;
use address::*;

mod documents;
use documents::*;

mod shown;
use shown::*;

#[cfg(test)]
mod tests;
