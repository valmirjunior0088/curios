//! `curios wonder` spoken to in the language server protocol: what it publishes from the buffer and the disk, what a save asks again, what it answers while a check runs, and what it files in the cabinet.

use {
    super::test_support::*,
    curios::CABINET,
    curios_common::fill,
    curios_package::Cabinet,
    curios_prelude_build::std_directory,
    curios_surface::MIN_LINE_WIDTH,
    curios_wonder::SETTLE,
    std::{
        fs,
        io::{BufRead, BufReader, Read, Write},
        os::unix::fs::symlink,
        path::Path,
        process::{Child, ChildStdout, Command, Output, Stdio},
        thread,
        time::Duration,
    },
};

/// Long enough that two notifications sent around one of these reach the analyst as two checks rather than one coalesced pair — which is what a test telling a save's answer from the edit behind it needs, since a coalesced pair is answered once.
///
/// Derived from the analyst's own settle rather than restated, so raising that figure cannot leave this one quietly too short. The multiple is slack for a loaded machine, not a second opinion about the cadence.
const QUIET: Duration = SETTLE.saturating_mul(4);

/// One side of the wire: frame a JSON-RPC message, and read one back.
struct Editor {
    child: Child,
    reader: BufReader<ChildStdout>,
}

/// What a server that ended left: what it wrote after the last message read, and how it ended.
struct Left {
    after: String,
    output: Output,
}

impl Editor {
    fn launch(root: &Path) -> Self {
        let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
            .env_remove(CABINET)
            .current_dir(root)
            .args(["wonder", "--server"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .expect("launch the server");
        let reader = BufReader::new(child.stdout.take().expect("the command's stream is piped"));

        Self { child, reader }
    }

    fn send(&mut self, body: &str) {
        let stdin = self
            .child
            .stdin
            .as_mut()
            .expect("the command's input is piped");
        write!(stdin, "Content-Length: {}\r\n\r\n{body}", body.len())
            .expect("the stream is written");
        stdin.flush().expect("the stream is flushed");
    }

    fn receive(&mut self) -> String {
        let mut length = None;
        loop {
            let mut line = String::new();
            self.reader
                .read_line(&mut line)
                .expect("the stream is read");
            let line = line.trim_end();
            if line.is_empty() {
                break;
            }
            if let Some(value) = line.strip_prefix("Content-Length:") {
                length = Some(
                    value
                        .trim()
                        .parse::<usize>()
                        .expect("the length is a number"),
                );
            }
        }
        let mut body = vec![0; length.expect("a Content-Length header")];
        self.reader
            .read_exact(&mut body)
            .expect("the stream is read");

        String::from_utf8(body).expect("the text is UTF-8")
    }

    /// The response to the request `id`, whatever the server sent ahead of it.
    fn response(&mut self, id: u32) -> String {
        loop {
            let message = self.receive();
            if message.contains(&format!(r#""id":{id},"#)) {
                return message;
            }
        }
    }

    /// Every message the server sends ahead of the first one holding `marker`, which is read and left out: what the notifications before the marked one were answered with, whatever order one check publishes its paths in.
    fn ahead_of(&mut self, marker: &str) -> Vec<String> {
        let mut ahead = Vec::new();
        loop {
            let message = self.receive();
            if message.contains(marker) {
                return ahead;
            }
            ahead.push(message);
        }
    }

    /// The answer to `method` asked of `params`, asked again while it is nothing: what a document's check leaves for a place to be answered from is left once its diagnostics are published, so a request sent on the publish may find nothing held yet.
    fn asked(&mut self, method: &str, params: &str) -> String {
        for id in 100..300 {
            self.send(&fill!(
                r#"{"jsonrpc":"2.0","id":${id},"method":"${method}","params":${params}}"#,
                id,
                method,
                params
            ));
            let answer = self.response(id);
            if !answer.contains(r#""result":null"#) && !answer.contains(r#""result":[]"#) {
                return answer;
            }
            thread::sleep(Duration::from_millis(25));
        }

        panic!("{method} was never answered from a check")
    }

    fn finish(mut self) -> Output {
        self.send(r#"{"jsonrpc":"2.0","id":9,"method":"shutdown","params":null}"#);
        // Looked for rather than assumed to be next: the analyst answers on its own thread, so a publish a test had no reason to read can still be ahead of the response.
        self.response(9);

        self.exit().output
    }

    /// Send `exit`, and read on to the server's end.
    fn exit(mut self) -> Left {
        self.send(r#"{"jsonrpc":"2.0","method":"exit","params":null}"#);
        // Read to the end rather than closing the pipe under the writer. A publish arriving after the read end is gone is a broken pipe, which the server reports as the session having failed — so dropping the reader here would make every test that left one in flight fail on the way out, for a reason that is the test's and not the server's.
        let mut after = String::new();
        self.reader.read_to_string(&mut after).ok();
        let output = self
            .child
            .wait_with_output()
            .expect("the command is waited on");

        Left { after, output }
    }
}

/// `text` as a JSON string holds it between its quotes.
fn quoted(text: &str) -> String {
    text.replace('"', "\\\"").replace('\n', "\\n")
}

/// The notification that opens `uri` holding `text`.
fn opened(uri: &str, text: &str) -> String {
    let text = quoted(text);

    fill!(
        r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"${text}"}}}"#,
        uri,
        text
    )
}

/// The notification that leaves the document at `uri` reading `text`.
fn edited(uri: &str, text: &str) -> String {
    let text = quoted(text);

    fill!(
        r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"${text}"}]}}"#,
        uri,
        text
    )
}

/// The notification that closes `uri`.
fn closed(uri: &str) -> String {
    fill!(
        r#"{"jsonrpc":"2.0","method":"textDocument/didClose","params":{"textDocument":{"uri":"${uri}"}}}"#,
        uri
    )
}

/// The server publishes the record the query would have rendered — the goal at its own occurrence, as information — from the buffer the editor holds, and clears it once the edit removes it, each list by the version it was checked from.
#[test]
fn the_server_publishes_from_the_buffer_and_clears() {
    let root = temporary("server");
    fs::create_dir_all(&root).unwrap();
    let path = root.join("scratch.crs");
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", path.display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    let initialized = editor.receive();
    assert!(
        initialized.contains(r#""textDocumentSync":{"change":1,"openClose":true,"save":true}"#),
        "{initialized}"
    );
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    // What the editor holds, not what the disk does: the file on disk compiles, the buffer has a goal.
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"let m : /std/Nat = ?;\n/std/print(\"\")\n"}}}"#, uri));
    let published = editor.receive();
    assert!(
        published.contains("textDocument/publishDiagnostics"),
        "{published}"
    );
    assert!(
        published.contains(r#""message":"`/std/Nat` expected""#),
        "{published}"
    );
    assert!(published.contains(r#""severity":3"#), "{published}");
    assert!(published.contains(r#""version":1"#), "{published}");
    assert!(
        published.contains(r#""start":{"character":19,"line":0}"#),
        "{published}"
    );

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"/std/print(\"\")\n"}]}}"#, uri));
    let cleared = editor.receive();
    assert!(cleared.contains(r#""diagnostics":[]"#), "{cleared}");
    assert!(cleared.contains(r#""version":2"#), "{cleared}");

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A save is answered from the disk as it stands, which may have moved under a file no editor holds since the last check read it: `helper.crs` is rewritten to a declaration that does not check while `scratch.crs`, which reads it, stays as it was, and the save that follows publishes the refusal. What proves it is what arrives ahead of the edit behind the save, which reads no helper: the refusal, where a save answered from the check before the disk moved leaves the edit's answer to arrive first.
#[test]
fn a_save_after_the_disk_moved_under_a_closed_file_is_answered_again() {
    let root = temporary("moved-under");
    write(&root, "helper.crs", "pub let word : /std/Str = \"fine\";\n");
    write(
        &root,
        "scratch.crs",
        "mod helper\n\n/std/print(/helper/word)\n",
    );
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"mod helper\n\n/std/print(/helper/word)\n"}}}"#, uri));
    let opened = editor.receive();
    assert!(opened.contains(r#""diagnostics":[]"#), "{opened}");

    write(&root, "helper.crs", "pub let word : /std/Str = 1;\n");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didSave","params":{"textDocument":{"uri":"${uri}"}}}"#, uri));
    thread::sleep(QUIET);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"let m : /std/Nat = ?;\n/std/print(\"\")\n"}]}}"#, uri));
    let ahead = editor.ahead_of("` expected");
    assert!(
        ahead.iter().any(
            |published| published.contains("helper.crs") && published.contains("type mismatch")
        ),
        "the save was answered from the check before the disk moved: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A client that watches files on request is asked to watch every module and manifest, and a change it reports is answered as a save is: `helper.crs` is rewritten to a declaration that does not check, with no save, and the watched change publishes the refusal. What proves it is what arrives ahead of the edit behind the change, which reads no helper: the refusal, where a change left unanswered leaves the edit's answer to arrive first. A client that states no such capability is asked for nothing, which every other test here holds, reading a publish where a registration would arrive.
#[test]
fn a_change_the_client_watched_on_disk_is_answered_as_a_save() {
    let root = temporary("watched");
    write(&root, "helper.crs", "pub let word : /std/Str = \"fine\";\n");
    write(
        &root,
        "scratch.crs",
        "mod helper\n\n/std/print(/helper/word)\n",
    );
    let helper = format!("file://{}", root.join("helper.crs").display());
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{"workspace":{"didChangeWatchedFiles":{"dynamicRegistration":true}}}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    let registration = editor.receive();
    for asked in [
        r#""method":"client/registerCapability""#,
        r#""method":"workspace/didChangeWatchedFiles""#,
        r#""globPattern":"**/*.crs""#,
        r#""globPattern":"**/curios.toml""#,
    ] {
        assert!(registration.contains(asked), "{registration}");
    }
    let id = registration
        .split_once(r#""id":"#)
        .and_then(|(_, rest)| rest.split_once(','))
        .map(|(id, _)| id)
        .expect("the registration is a request");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":${id},"result":null}"#, id));

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"mod helper\n\n/std/print(/helper/word)\n"}}}"#, uri));
    let opened = editor.receive();
    assert!(opened.contains(r#""diagnostics":[]"#), "{opened}");

    write(&root, "helper.crs", "pub let word : /std/Str = 1;\n");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"workspace/didChangeWatchedFiles","params":{"changes":[{"uri":"${helper}","type":2}]}}"#, helper));
    thread::sleep(QUIET);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"let m : /std/Nat = ?;\n/std/print(\"\")\n"}]}}"#, uri));
    let ahead = editor.ahead_of("` expected");
    assert!(
        ahead.iter().any(
            |published| published.contains("helper.crs") && published.contains("type mismatch")
        ),
        "the watched change was left unanswered: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A refusal the last check published on a file no editor holds is cleared by the save after the file is fixed on disk, though the open document reads as it did — the case a skip asking whether the last check's reads still stand would miss, since a refused unit leaves no record of what it read. What proves it is what arrives ahead of the edit behind the save, which still reads the helper: the save clearing `helper.crs` and then answering for `scratch.crs`, where a save left unanswered leaves the edit to clear `helper.crs` alone.
#[test]
fn a_refusal_on_a_closed_file_fixed_on_disk_is_cleared_by_a_save() {
    let root = temporary("fixed-under");
    write(&root, "helper.crs", "pub let word : /std/Str = 1;\n");
    write(
        &root,
        "scratch.crs",
        "mod helper\n\n/std/print(/helper/word)\n",
    );
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"mod helper\n\n/std/print(/helper/word)\n"}}}"#, uri));
    let opened = editor.ahead_of(&uri);
    assert!(
        opened.iter().any(
            |published| published.contains("helper.crs") && published.contains("type mismatch")
        ),
        "{opened:?}"
    );

    write(&root, "helper.crs", "pub let word : /std/Str = \"fine\";\n");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didSave","params":{"textDocument":{"uri":"${uri}"}}}"#, uri));
    thread::sleep(QUIET);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"mod helper\n\nlet m : /std/Nat = ?;\n/std/print(/helper/word)\n"}]}}"#, uri));
    let ahead = editor.ahead_of("` expected");
    let cleared = ahead.iter().position(|published| {
        published.contains("helper.crs") && published.contains(r#""diagnostics":[]"#)
    });
    let answered = ahead.iter().position(|published| published.contains(&uri));
    assert!(
        matches!((cleared, answered), (Some(cleared), Some(answered)) if cleared < answered),
        "the save left the refusal standing on a file fixed on disk: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A save asks about every document the editor holds, not only the one saved: an edit to the library's `util.crs` takes away the name the open `app.crs` reads, which a check of `util.crs` alone does not say, and the save of `util.crs` publishes the refusal on `app.crs`. What proves it is what arrives ahead of the edit behind the save: the refusal, where a save that asked about `util.crs` alone leaves the edit's answer to arrive first.
#[test]
fn a_save_asks_about_every_open_document() {
    let root = project("every-open");
    let app = format!("file://{}", root.join("app.crs").display());
    let util = format!("file://{}", root.join("util.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${app}","languageId":"curios","version":1,"text":"/std/print(/app/util/word)\n"}}}"#, app));
    let opened = editor.receive();
    assert!(opened.contains(r#""diagnostics":[]"#), "{opened}");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${util}","languageId":"curios","version":1,"text":"pub let word : /std/Str = \"placed\";\n"}}}"#, util));
    let opened = editor.receive();
    assert!(opened.contains(r#""diagnostics":[]"#), "{opened}");

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${util}","version":2},"contentChanges":[{"text":"pub let other : /std/Str = \"placed\";\n"}]}}"#, util));
    let edited = editor.receive();
    assert!(
        edited.contains(&util) && edited.contains(r#""diagnostics":[]"#),
        "{edited}"
    );

    write(
        &root,
        "util.crs",
        "pub let other : /std/Str = \"placed\";\n",
    );
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didSave","params":{"textDocument":{"uri":"${util}"}}}"#, util));
    thread::sleep(QUIET);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${util}","version":3},"contentChanges":[{"text":"pub let other : /std/Str = ?;\n"}]}}"#, util));
    let ahead = editor.ahead_of("` expected");
    assert!(
        ahead
            .iter()
            .any(|published| published.contains(&app) && published.contains("has no `word`")),
        "the save left the open program answered from before its library moved: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A close is answered from the disk: what the editor showed of the text it discards goes, and a document that read that text is checked against the file. `util.crs` is closed once holding a type error and once holding another name for what `app.crs` reads, neither saved. What proves it is what arrives ahead of the edit behind each close, an empty list last for the document it asks about.
#[test]
fn a_close_is_answered_from_the_disk() {
    let root = project("closed");
    let app = format!("file://{}", root.join("app.crs").display());
    let util = format!("file://{}", root.join("util.crs").display());
    let program = "/std/print(/app/util/word)\n";
    let goal = "let m : /std/Nat = ?;\n/std/print(/app/util/word)\n";
    let cleared = |ahead: &[String], uri: &str| {
        ahead
            .iter()
            .rfind(|published| published.contains(uri))
            .is_some_and(|published| published.contains(r#""diagnostics":[]"#))
    };

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&opened(&app, program));
    let accepted = editor.receive();
    assert!(accepted.contains(r#""diagnostics":[]"#), "{accepted}");

    editor.send(&opened(&util, "pub let word : /std/Str = 1;\n"));
    let refused = editor.receive();
    assert!(
        refused.contains(&util) && refused.contains("type mismatch"),
        "{refused}"
    );
    editor.send(&closed(&util));
    thread::sleep(QUIET);
    editor.send(&edited(&app, goal));
    let ahead = editor.ahead_of("` expected");
    assert!(
        cleared(&ahead, &util),
        "the close left the discarded text's refusal standing: {ahead:?}"
    );

    editor.send(&opened(&util, "pub let other : /std/Str = \"placed\";\n"));
    editor.receive();
    editor.send(&edited(&app, program));
    let unnamed = editor.receive();
    assert!(
        unnamed.contains(&app) && unnamed.contains("has no `word`"),
        "{unnamed}"
    );
    editor.send(&closed(&util));
    thread::sleep(QUIET);
    editor.send(&edited(&app, goal));
    let ahead = editor.ahead_of("` expected");
    assert!(
        cleared(&ahead, &app),
        "the close left the program answered from the discarded text: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A program's check says nothing of a library an open document is of. `util.crs` holds a declaration and a test that do not check: the program, which compiles its library without its tests, says the first while nothing else is open, the library's own check says both, and once the declaration is mended the test's refusal stands through an edit of the program.
#[test]
fn a_program_says_nothing_of_a_library_that_is_open() {
    let root = project("stopped-beneath");
    let broken =
        "use /std/{Test}\npub let word : /std/Str = 1;\ntest wrong => Test/equal(1, word);\n";
    write(&root, "util.crs", broken);
    let app = format!("file://{}", root.join("app.crs").display());
    let util = format!("file://{}", root.join("util.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&opened(&app, "/std/print(/app/util/word)\n"));
    let stopped = [editor.receive(), editor.receive()].concat();
    assert!(
        stopped.contains(&util) && stopped.contains("type mismatch"),
        "{stopped}"
    );
    editor.send(&opened(&util, broken));
    editor.receive();
    editor.send(&edited(&util, &broken.replace("= 1;", "= \"placed\";")));
    let tested = editor.receive();
    assert!(
        tested.contains(&util) && !tested.contains(r#""diagnostics":[]"#),
        "{tested}"
    );

    editor.send(&edited(
        &app,
        "let m : /std/Nat = ?;\n/std/print(/app/util/word)\n",
    ));
    let ahead = editor.ahead_of("` expected");
    assert!(
        !ahead.iter().any(|published| published.contains(&util)),
        "the program's check spoke of the library that is open: {ahead:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A file goes out at the address the editor gives it, a project opened through a link among them: the definition in a file that is not open under the workspace folder's address, and what is said of a document at the one it was opened at, where the path both come to is the link's target.
#[test]
fn a_project_opened_through_a_link_is_answered_at_the_links_address() {
    let root = project("link-target");
    let beside = temporary("link");
    fs::create_dir_all(&beside).unwrap();
    let link = beside.join("linked");
    symlink(&root, &link).unwrap();
    let folder = format!("file://{}", link.display());
    let app = format!("{folder}/app.crs");
    let util = format!("{folder}/util.crs");

    let mut editor = Editor::launch(&root);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{},"workspaceFolders":[{"uri":"${folder}","name":"app"}]}}"#, folder));
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&opened(&app, "/std/print(/app/util/word)\n"));
    let published = editor.receive();
    assert!(
        published.contains(&app) && published.contains(r#""diagnostics":[]"#),
        "{published}"
    );
    let defined = editor.asked(
        "textDocument/definition",
        &fill!(
            r#"{"textDocument":{"uri":"${app}"},"position":{"line":0,"character":22}}"#,
            app
        ),
    );
    assert!(defined.contains(&util), "{defined}");

    editor.send(&opened(&util, "pub let word : /std/Str = 1;\n"));
    let refused = editor.receive();
    assert!(
        refused.contains(&util) && refused.contains("type mismatch"),
        "{refused}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The `initialize` of a client that takes a refresh of its tokens, which it is asked once a batch of checks is in.
const REFRESHED: &str = r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{"workspace":{"semanticTokens":{"refreshSupport":true}}}}}"#;

/// What closes the messages of one batch of checks to a client that says [`REFRESHED`].
const REFRESH: &str = "workspace/semanticTokens/refresh";

/// A document is known by its address: one closed while its directory is gone, as a switch of branches leaves it, is forgotten, and the file is read from the disk once it is back.
#[test]
fn a_document_closed_while_its_directory_is_gone_is_forgotten() {
    let root = project("gone");
    let beside = temporary("gone-link");
    fs::create_dir_all(&beside).unwrap();
    let link = beside.join("linked");
    symlink(&root, &link).unwrap();
    let app = format!("file://{}", link.join("app.crs").display());
    let util = format!("file://{}", link.join("util.crs").display());

    let mut editor = Editor::launch(&beside);
    editor.send(REFRESHED);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&opened(&util, "pub let word : /std/Str = 1;\n"));
    let refused = editor.ahead_of(REFRESH);
    assert!(
        refused.iter().any(|told| told.contains("type mismatch")),
        "{refused:?}"
    );

    let away = beside.join("away");
    fs::rename(&root, &away).unwrap();
    editor.send(&closed(&util));
    let cleared = editor.receive();
    assert!(
        cleared.contains(&util) && cleared.contains(r#""diagnostics":[]"#),
        "{cleared}"
    );
    fs::rename(&away, &root).unwrap();

    editor.send(&opened(&app, "/std/print(/app/util/word)\n"));
    let read = editor.ahead_of(REFRESH);
    assert!(read.iter().any(|told| told.contains(&app)), "{read:?}");
    assert!(
        !read.iter().any(|told| told.contains("type mismatch")),
        "the closed document's text stands for the file: {read:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A file open at two addresses is shown at both, and closing one leaves the other its list and its answers.
#[test]
fn a_file_open_at_two_addresses_is_shown_at_both() {
    let root = project("twice");
    let beside = temporary("twice-link");
    fs::create_dir_all(&beside).unwrap();
    let link = beside.join("linked");
    symlink(&root, &link).unwrap();
    let own = format!("file://{}", root.join("util.crs").display());
    let linked = format!("file://{}", link.join("util.crs").display());
    let text = "pub let word : /std/Str = 1;\n";
    let told = |lists: &[String], address: &str, words: &str| {
        lists
            .iter()
            .any(|list| list.contains(address) && list.contains(words))
    };

    let mut editor = Editor::launch(&root);
    editor.send(REFRESHED);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&opened(&own, text));
    let once = editor.ahead_of(REFRESH);
    assert!(told(&once, &own, "type mismatch"), "{once:?}");

    editor.send(&opened(&linked, text));
    let twice = editor.ahead_of(REFRESH);
    assert!(told(&twice, &own, "type mismatch"), "{twice:?}");
    assert!(told(&twice, &linked, "type mismatch"), "{twice:?}");

    editor.send(&closed(&linked));
    let after = editor.ahead_of(REFRESH);
    assert!(told(&after, &linked, r#""diagnostics":[]"#), "{after:?}");
    assert!(told(&after, &own, "type mismatch"), "{after:?}");
    editor.asked(
        "textDocument/hover",
        &fill!(
            r#"{"textDocument":{"uri":"${own}"},"position":{"line":0,"character":9}}"#,
            own
        ),
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A document opened before its directory exists is of the file its address comes to once it does: its errors are shown at the address it was opened at.
#[test]
fn a_document_opened_before_its_directory_is_shown_where_it_was_opened() {
    let root = project("early");
    let beside = temporary("early-link");
    fs::create_dir_all(&beside).unwrap();
    let link = beside.join("linked");
    symlink(&root, &link).unwrap();
    let address = format!("file://{}", link.join("new/scratch.crs").display());

    let mut editor = Editor::launch(&beside);
    editor.send(REFRESHED);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&opened(&address, "/std/print(\"\")\n"));
    editor.ahead_of(REFRESH);

    fs::create_dir_all(root.join("new")).unwrap();
    editor.send(&edited(
        &address,
        "let m: /std/Str = 1;\n/std/print(\"\")\n",
    ));
    let told = editor.ahead_of(REFRESH);
    assert!(
        told.iter()
            .any(|list| list.contains(&address) && list.contains("type mismatch")),
        "{told:?}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// An editor discards what it held for a document it closed, so a reopen is answered even though the overlay it arrives with is exactly the one the last check read.
#[test]
fn a_reopened_document_is_published_again() {
    let root = temporary("reopened");
    fs::create_dir_all(&root).unwrap();
    let path = root.join("scratch.crs");
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", path.display());
    let opening = fill!(
        r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"let m : /std/Nat = ?;\n/std/print(\"\")\n"}}}"#,
        uri
    );

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&opening);
    assert!(editor.receive().contains(r#""severity":3"#));

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didClose","params":{"textDocument":{"uri":"${uri}"}}}"#, uri));
    // Nothing open is of the closed file's subject, so what was said of it is taken back.
    let closed = editor.receive();
    assert!(closed.contains(r#""diagnostics":[]"#), "{closed}");

    editor.send(&opening);
    thread::sleep(QUIET);

    // An edit behind the reopen, so a reopen that was wrongly skipped is this edit's answer arriving first rather than silence — a test whose failure is nothing published is one that hangs instead of failing.
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"let mm : /std/Nat = ?;\n/std/print(\"\")\n"}]}}"#, uri));

    let republished = editor.receive();
    assert!(
        republished.contains(r#""start":{"character":19,"line":0}"#),
        "{republished}"
    );

    // And the edit behind it is answered in its turn, which is what says the reopen's publish was the reopen's.
    let edited = editor.receive();
    assert!(
        edited.contains(r#""start":{"character":20,"line":0}"#),
        "{edited}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The warming check is run for what it leaves on the analyst's thread and never for what it says. The workspace's library has a goal in it and the editor is never told: the first thing it hears about is the document it opened.
///
/// The wait before the document is what makes this a test of warming at all. A document sent straight after `initialize` is a document waiting, and the analyst drops the warming check rather than making it queue — so without the wait this would pass on a server that never warms.
#[test]
fn a_warming_check_never_publishes() {
    let root = temporary("warmed");
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n"
        ),
    );
    write(&root, "lib.crs", "pub mod util\n");
    write(&root, "util.crs", "pub let word : /std/Str = ?;\n");
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let path = root.join("scratch.crs");
    let uri = format!("file://{}", path.display());
    let folder = format!("file://{}", root.display());

    let mut editor = Editor::launch(&root);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{},"workspaceFolders":[{"uri":"${folder}","name":"app"}]}}"#, folder));
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    thread::sleep(QUIET);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"/std/print(\"\")\n"}}}"#, uri));

    let published = editor.receive();
    assert!(published.contains("scratch.crs"), "{published}");
    assert!(!published.contains("util.crs"), "{published}");

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A lint reaches the editor as a warning, at the word it is about: the severity the protocol has for a finding that stops nothing.
#[test]
fn a_lint_is_published_as_a_warning() {
    let root = temporary("lint");
    fs::create_dir_all(&root).unwrap();
    let path = root.join("scratch.crs");
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", path.display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"use /std/{Bool}\n/std/print(\"\")\n"}}}"#, uri));
    let published = editor.receive();
    assert!(
        published.contains(r#""message":"unused import: `Bool` is never used\n  delete it""#),
        "{published}"
    );
    assert!(published.contains(r#""severity":2"#), "{published}");
    assert!(
        published.contains(r#""start":{"character":10,"line":0}"#),
        "{published}"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A cabinet a build already filled answers about the disk, so it does not answer here: the library's unit is in the cabinet, the editor holds a module of it that does not type-check, and the record is published anyway. A stored unit is believed on a re-read of the files it was compiled from, which still hold what was built — so a hit taken here would report on the file rather than on the document that was asked about.
///
/// The second half is that the record goes when the buffer stops disagreeing, with the cabinet warm throughout. It does not witness a surviving hit: the document is still open, so the overlay still reaches its unit either way, and no progress event reaches this transport to say which happened.
#[test]
fn a_warm_cabinet_does_not_answer_for_the_buffer() {
    let root = project("warm");

    // Filled by a build, so the cabinet is warm before any document is open.
    let built = curios(&root, &["run", "app"], "");
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    assert!(
        Cabinet::of(&root, None).objects().is_dir(),
        "a build files the library's unit"
    );

    let uri = format!("file://{}", root.join("util.crs").display());
    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"pub let word : /std/Str = 1;\n"}}}"#, uri));
    let published = editor.receive();
    assert!(published.contains("type mismatch"), "{published}");

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"pub let word : /std/Str = \"placed\";\n"}]}}"#, uri));
    let cleared = editor.receive();
    assert!(cleared.contains(r#""diagnostics":[]"#), "{cleared}");

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A library header that does not parse is a located record like any other: published on the header, underlining the item head the parser refused, with a message that holds no snippet — the editor draws the location, and a caret drawn in text cannot line up in a proportional font.
#[test]
fn a_header_that_does_not_parse_is_located_without_a_snippet() {
    let root = project("header");
    write(&root, "lib.crs", "pub mod util\na\n");
    let uri = format!("file://{}", root.join("lib.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"pub mod util\na\n"}}}"#, uri));

    let published = editor.receive();
    assert!(
        published.contains(&format!(r#""uri":"{uri}""#)),
        "{published}"
    );
    assert!(
        published.contains(
            r#""range":{"end":{"character":1,"line":1},"start":{"character":0,"line":1}}"#
        ),
        "{published}"
    );
    assert!(
        published.contains("syntax error: expected: a top-level item"),
        "{published}"
    );
    assert!(
        !published.contains("-->"),
        "no snippet in a message: {published}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// Formatting is `curios format` over what the editor holds: one whole-document edit to the canonical form, and none once it is canonical.
#[test]
fn formatting_answers_with_the_canonical_text() {
    let root = temporary("format");
    fs::create_dir_all(&root).unwrap();
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    assert!(
        editor
            .receive()
            .contains(r#""documentFormattingProvider":true"#)
    );
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"let   x : /std/Nat =   1;\n/std/print(\"\")\n"}}}"#, uri));
    editor.receive();

    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":2,"method":"textDocument/formatting","params":{"textDocument":{"uri":"${uri}"},"options":{"tabSize":4,"insertSpaces":true}}}"#, uri));
    let formatted = editor.receive();
    assert!(
        formatted.contains(r#""newText":"let x: /std/Nat =\n    1;\n\n/std/print(\"\")\n""#),
        "{formatted}"
    );
    assert!(
        formatted.contains(r#""start":{"character":0,"line":0}"#),
        "{formatted}"
    );
    assert!(
        formatted.contains(r#""end":{"character":0,"line":2}"#),
        "{formatted}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// A formatting request that fails says which file and why, in a report's words: a response carries no place, and an editor shows the message alone. A file that is not there, and one that does not parse.
#[test]
fn a_formatting_request_that_fails_says_which_file_and_why() {
    let root = temporary("format-refused");
    fs::create_dir_all(&root).unwrap();
    write(&root, "broken.crs", "let x: = 1;\n/std/print(\"\")\n");
    let asked = |id: u32, file: &str| {
        let uri = format!("file://{}", root.join(file).display());

        fill!(
            r#"{"jsonrpc":"2.0","id":${id},"method":"textDocument/formatting","params":{"textDocument":{"uri":"${uri}"},"options":{"tabSize":4,"insertSpaces":true}}}"#,
            id,
            uri
        )
    };

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&asked(2, "missing.crs"));
    let missing = editor.response(2);
    assert!(
        missing.contains("unreadable file: no such file or directory")
            && missing.contains("missing.crs"),
        "{missing}"
    );

    editor.send(&asked(3, "broken.crs"));
    let broken = editor.response(3);
    assert!(
        broken.contains("syntax error: ") && broken.contains("broken.crs:1:"),
        "{broken}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// A dependency nobody has fetched, as in a project just cloned, is told at its row with the command that fetches it, which an editor's user meets nowhere else.
#[test]
fn a_dependency_not_fetched_is_told_with_the_command_that_fetches_it() {
    let root = temporary("not-fetched");
    fs::create_dir_all(&root).unwrap();
    write(&root, "lib.crs", "pub let one: /std/Nat = 1;\n");
    write(
        &root,
        "curios.toml",
        &format!(
            "compiler = \"{}\"\nname = \"app\"\n\n[dependencies]\ndep = {{ git = \"https://example.org/dep\", rev = \"v1\", hash = \"c1:{}:3bfc269594ef6492\" }}\n",
            env!("CARGO_PKG_VERSION"),
            "a".repeat(64)
        ),
    );
    let uri = format!("file://{}", root.join("lib.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&opened(&uri, "pub let one: /std/Nat = 1;\n"));

    // The document's own list, which is empty, and the manifest's.
    let told = [editor.receive(), editor.receive()];
    assert!(
        told.iter()
            .any(|list| list.contains("curios.toml") && list.contains("try `curios curate`")),
        "{told:?}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// An open document that does not parse is answered no edit: its check has said the syntax error, and a client shows a request that fails as a notification, which one that formats on save would raise at every save of a half-written file.
#[test]
fn an_open_document_that_does_not_parse_is_answered_no_edit() {
    let root = temporary("format-half-written");
    fs::create_dir_all(&root).unwrap();
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"let x: = 1;\n/std/print(\"\")\n"}}}"#, uri));
    let published = editor.receive();
    assert!(
        published.contains("publishDiagnostics") && published.contains("syntax error"),
        "{published}"
    );

    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":2,"method":"textDocument/formatting","params":{"textDocument":{"uri":"${uri}"},"options":{"tabSize":4,"insertSpaces":true}}}"#, uri));
    let formatted = editor.response(2);
    assert!(formatted.contains(r#""result":[]"#), "{formatted}");

    let output = editor.finish();
    assert!(output.status.success());
}

/// Formatting answers within the width the document's package states, as `curios format` reads it: the protocol carries no width, so the manifest is the one place an editor's format and the command line's agree on.
#[test]
fn formatting_answers_within_the_width_the_documents_package_states() {
    let root = temporary("format-width");
    write(
        &root,
        "curios.toml",
        &format!(
            "compiler = \"{compiler}\"\nname = \"app\"\n\n[format]\nline-width = {MIN_LINE_WIDTH}\n",
            compiler = env!("CARGO_PKG_VERSION")
        ),
    );
    let text =
        "pub let total: Nat =\n    combine(first_argument, second_argument, third_argument);\n";
    write(&root, "lib.crs", text);
    let uri = format!("file://{}", root.join("lib.crs").display());

    // What `curios format` writes within the same width, read off standard input, which no manifest governs.
    let width = MIN_LINE_WIDTH.to_string();
    let expected = stdout(&curios(
        &root,
        &["format", "--line-width", &width, "-"],
        text,
    ));
    assert_ne!(expected, text);

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":2,"method":"textDocument/formatting","params":{"textDocument":{"uri":"${uri}"},"options":{"tabSize":4,"insertSpaces":true}}}"#, uri));
    let formatted = loop {
        let message = editor.receive();
        if message.contains(r#""id":2"#) {
            break message;
        }
    };
    assert!(
        formatted.contains(&format!(r#""newText":"{}""#, expected.replace('\n', "\\n"))),
        "{formatted}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// A place is answered from what the document's last check left: where the name there is declared, in the document itself and in another file of its package, and what the document declares, as an outline.
#[test]
fn the_server_answers_where_a_name_is_declared_and_what_a_document_declares() {
    let root = project("places");
    let path = root.join("app.crs");
    let uri = format!("file://{}", path.display());
    let text =
        r#"let one: /std/Str = /app/util/word;\nlet two: /std/Str = one;\n/std/print(two)\n"#;

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    let capabilities = editor.receive();
    assert!(
        capabilities.contains(r#""definitionProvider":true"#)
            && capabilities.contains(r#""documentSymbolProvider":true"#)
            && capabilities.contains(r#""hoverProvider":true"#),
        "{capabilities}"
    );
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"${text}"}}}"#, uri, text));

    // `one`, used on the second line: declared on the first, in this document.
    let own = editor.asked(
        "textDocument/definition",
        &fill!(
            r#"{"textDocument":{"uri":"${uri}"},"position":{"line":1,"character":21}}"#,
            uri
        ),
    );
    assert!(own.contains(&format!(r#""uri":"{uri}""#)), "{own}");
    assert!(
        own.contains(
            r#""range":{"end":{"character":7,"line":0},"start":{"character":4,"line":0}}"#
        ),
        "{own}"
    );

    // `/app/util/word`, on the first line: declared in the library's module.
    let library = editor.asked(
        "textDocument/definition",
        &fill!(
            r#"{"textDocument":{"uri":"${uri}"},"position":{"line":0,"character":30}}"#,
            uri
        ),
    );
    assert!(
        library.contains(&format!(
            r#""uri":"file://{}""#,
            root.join("util.crs").display()
        )),
        "{library}"
    );
    assert!(
        library.contains(
            r#""range":{"end":{"character":12,"line":0},"start":{"character":8,"line":0}}"#
        ),
        "{library}"
    );

    // What stands at each, as `--at` answers it: the declaration's head as source, then each fact stated of it, then the prose above it where there is any, over the range the name covers.
    let stated = editor.asked(
        "textDocument/hover",
        &fill!(
            r#"{"textDocument":{"uri":"${uri}"},"position":{"line":1,"character":21}}"#,
            uri
        ),
    );
    assert!(
        stated.contains(r#""value":"```curios\nlet one: /std/Str\n```\n\ntotal""#),
        "{stated}"
    );
    assert!(stated.contains(r#""kind":"markdown""#), "{stated}");
    assert!(
        stated.contains(
            r#""range":{"end":{"character":23,"line":1},"start":{"character":20,"line":1}}"#
        ),
        "{stated}"
    );

    // A declaration of the library the document is compiled against answers what the library's check established of it, its type and its totality.
    let typed = editor.asked(
        "textDocument/hover",
        &fill!(
            r#"{"textDocument":{"uri":"${uri}"},"position":{"line":0,"character":30}}"#,
            uri
        ),
    );
    assert!(
        typed.contains(r#""value":"```curios\npub let word: /std/Str\n```\n\ntotal""#),
        "{typed}"
    );

    let outline = editor.asked(
        "textDocument/documentSymbol",
        &fill!(r#"{"textDocument":{"uri":"${uri}"}}"#, uri),
    );
    assert!(
        outline.contains(r#""name":"one""#) && outline.contains(r#""name":"two""#),
        "{outline}"
    );

    let output = editor.finish();
    assert!(output.status.success());
}

/// A place is never behind a compile: asked right after an edit of another declaration, it is answered from what the last check left, where the declaration it stands in now stands, before that edit's diagnostics are published.
#[test]
fn a_place_is_answered_while_a_check_is_running() {
    let root = temporary("placed-at-once");
    fs::create_dir_all(&root).unwrap();
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", root.join("scratch.crs").display());
    let opened = r#"let one: /std/Nat = 1;\nlet two: /std/Nat = one;\n/std/print(\"\")\n"#;
    let edited = r#"let zero: /std/Nat = ?;\n\nlet one: /std/Nat = 1;\nlet two: /std/Nat = one;\n/std/print(\"\")\n"#;

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"${opened}"}}}"#, uri, opened));
    // Asked until the open's check has left something, which also reads past its publish.
    editor.asked(
        "textDocument/definition",
        &fill!(
            r#"{"textDocument":{"uri":"${uri}"},"position":{"line":1,"character":21}}"#,
            uri
        ),
    );

    // The edit starts a check, two lines above what is asked about; the request follows it immediately.
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"${edited}"}]}}"#, uri, edited));
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":2,"method":"textDocument/definition","params":{"textDocument":{"uri":"${uri}"},"position":{"line":3,"character":21}}}"#, uri));

    let first = editor.receive();
    let second = editor.receive();
    assert!(
        first.contains(r#""id":2,"#),
        "the answer comes first: {first}"
    );
    assert!(
        first.contains(
            r#""range":{"end":{"character":7,"line":2},"start":{"character":4,"line":2}}"#
        ),
        "where the declaration now stands: {first}"
    );
    assert!(
        second.contains("publishDiagnostics"),
        "then the check: {second}"
    );
    assert!(second.contains("` expected"), "{second}");

    let output = editor.finish();
    assert!(output.status.success());
}

/// A request is never behind a compile: a formatting request sent right after an edit is answered before the edit's diagnostics are published, because the protocol thread answers it while the analyst is still checking.
#[test]
fn formatting_is_answered_while_a_check_is_running() {
    let root = temporary("interleaved");
    fs::create_dir_all(&root).unwrap();
    write(&root, "scratch.crs", "/std/print(\"\")\n");
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    // The edit starts a check; the request follows it immediately.
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"let   m : /std/Nat = ?;\n/std/print(\"\")\n"}}}"#, uri));
    editor.send(&fill!(r#"{"jsonrpc":"2.0","id":2,"method":"textDocument/formatting","params":{"textDocument":{"uri":"${uri}"},"options":{"tabSize":4,"insertSpaces":true}}}"#, uri));

    let first = editor.receive();
    let second = editor.receive();
    assert!(
        first.contains(r#""id":2"#),
        "the answer comes first: {first}"
    );
    assert!(first.contains(r#""newText""#), "{first}");
    assert!(
        second.contains("publishDiagnostics"),
        "then the check: {second}"
    );
    assert!(second.contains("` expected"), "{second}");

    let output = editor.finish();
    assert!(output.status.success());
}

/// A package named `std` is the standard library, so a question about one of its modules is answered rather than refused as a collision: the fold withholds the archived root and compiles the package over the archived unit as a baseline. This checkout's tree is the archive's own, so the diff is empty and everything is reused.
///
/// The costliest test in this file: it lowers the whole standard library once and erases it whole.
#[test]
fn a_module_of_the_standard_library_is_answered_against_the_prelude_it_is_part_of() {
    let module = std_directory()
        .join("List.crs")
        .canonicalize()
        .expect("the standard library's tree");

    let answered = curios(
        module.parent().unwrap(),
        &["check", module.to_str().unwrap()],
        "",
    );

    let stderr = String::from_utf8_lossy(&answered.stderr);
    assert!(answered.status.success(), "{stderr}");
    assert_eq!(stdout(&answered), "", "the standard library is clean");
    assert!(!stderr.contains("collid"), "{stderr}");
}

/// A file with two refusals answers with both: the compiler recovers past the first and reports the second beside it, and a declaration reaching a refused one is not in the answer.
#[test]
fn diagnostics_on_a_broken_file_lists_every_refusal() {
    let root = temporary("broken");
    fs::create_dir_all(&root).unwrap();

    let answered = curios(
        &root,
        &["check", "-"],
        "let _a : /std/Nat = true;\nlet _b : /std/Nat = _a;\nlet _c : /std/Nat = false;\n/std/print(\"\")\n",
    );

    assert_eq!(
        answered.status.code(),
        Some(1),
        "{}",
        String::from_utf8_lossy(&answered.stderr)
    );
    let text = stdout(&answered);
    assert!(text.contains("└─ [error] <stdin>:1:21"), "{text}");
    assert!(text.contains("└─ [error] <stdin>:3:21"), "{text}");
    assert!(!text.contains("_b"), "{text}");
}

/// A server over a cabinet it cannot write publishes what it would have, and says nothing of the cabinet: the first message after a document opens is its check, and so is the one after an edit.
#[test]
fn the_server_says_nothing_of_a_cabinet_that_takes_nothing() {
    let root = project("unstored");
    // A file where the objects would go.
    let objects = Cabinet::of(&root, None).objects();
    fs::create_dir_all(objects.parent().unwrap()).unwrap();
    fs::write(&objects, "").unwrap();

    let uri = format!("file://{}", root.join("util.crs").display());
    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"pub let word : /std/Str = \"placed\";\n"}}}"#, uri));
    let published = editor.receive();
    assert!(published.contains(r#""diagnostics":[]"#), "{published}");

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"pub let word : /std/Str = \"placed again\";\n"}]}}"#, uri));
    let again = editor.receive();
    assert!(again.contains("textDocument/publishDiagnostics"), "{again}");

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// The server files what it compiled whole from the disk, and nothing for a keystroke: an opened document holding its file's text leaves its library in the cabinet, an edit leaves the cabinet as it was, and a test run afterwards, which compiles the library tested as the server does, starts from what the server filed.
#[test]
fn the_server_files_a_unit_from_the_disk_and_nothing_for_a_keystroke() {
    let root = project("server-files");
    let filed = |root: &Path| {
        let mut units = Cabinet::of(root, None)
            .unit_files()
            .into_iter()
            .map(|unit| fs::read(unit).unwrap())
            .collect::<Vec<_>>();
        units.sort();
        units
    };

    let uri = format!("file://{}", root.join("util.crs").display());
    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"pub let word: /std/Str =\n    \"placed\";\n"}}}"#, uri));
    let published = editor.receive();
    assert!(published.contains(r#""diagnostics":[]"#), "{published}");
    let before = filed(&root);
    assert_eq!(
        before.len(),
        1,
        "the library, compiled whole from the text on disk"
    );

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"pub let word : /std/Str = \"typed\";\n"}]}}"#, uri));
    let republished = editor.receive();
    assert!(republished.contains(r#""diagnostics":[]"#), "{republished}");
    assert!(filed(&root) == before, "a keystroke moved the cabinet");

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let tested = curios(&root, &["test"], "");
    let narrated = String::from_utf8_lossy(&tested.stderr);
    assert_eq!(
        [
            narrated.matches("Storing `/app` · tests\n").count(),
            narrated.matches("Storing `/app`\n").count(),
        ],
        [1, 1],
        "the library compiled with its tests is the unit the server filed, so the test run files the program that runs them and, of the library, only the one its executable stands on: {narrated}"
    );
}

/// A check that filed collects its project, and one that filed nothing takes nothing: what no family of the cabinet holds is gone once a document holding its file's text has been checked, and what is left after it outlives a keystroke.
#[test]
fn a_check_that_filed_collects_its_project() {
    let root = project("server-collects");
    let cabinet = Cabinet::of(&root, None);
    let left = |family: &str| {
        let path = cabinet.directory().join(family).join("left");
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(&path, "left behind").unwrap();
        path
    };
    let before = left("verdicts");

    let uri = format!("file://{}", root.join("util.crs").display());
    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);

    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":"${uri}","languageId":"curios","version":1,"text":"pub let word: /std/Str =\n    \"placed\";\n"}}}"#, uri));
    let published = editor.receive();
    assert!(published.contains(r#""diagnostics":[]"#), "{published}");
    assert!(!before.exists(), "the check that filed took it");

    let after = left("slots");
    editor.send(&fill!(r#"{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":"${uri}","version":2},"contentChanges":[{"text":"pub let word : /std/Str = \"typed\";\n"}]}}"#, uri));
    let republished = editor.receive();
    assert!(republished.contains(r#""diagnostics":[]"#), "{republished}");
    assert!(
        after.exists(),
        "a keystroke filed nothing, and took nothing"
    );

    let output = editor.finish();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

/// A question about a file no package governs, or about standard input, opens no cabinet: nothing is written beside it.
#[test]
fn a_loose_file_and_standard_input_leave_nothing_generated() {
    let root = temporary("loose-question");
    let program = "/std/print(\"loose\")\n";
    write(&root, "scratch.crs", program);

    for arguments in [
        &["check", "scratch.crs"][..],
        &["check", "-"],
        &[
            "wonder",
            "--name",
            "/std/print",
            "--footprint",
            "scratch.crs",
        ],
    ] {
        let asked = curios(&root, arguments, program);
        assert_eq!(
            asked.status.code(),
            Some(0),
            "{arguments:?}: {}",
            String::from_utf8_lossy(&asked.stderr)
        );
    }
    assert!(
        !root.join(".curios").exists(),
        "a question with no project wrote beside its file"
    );
}

/// A session ends as the protocol has it: with 1 where `exit` comes with no `shutdown`, and with 0 behind one, though an answer to a request of the server's and a request come between the two, the request refused as invalid.
#[test]
fn a_session_ends_by_whether_it_was_asked_to_shut_down() {
    let root = temporary("ended");
    fs::create_dir_all(&root).unwrap();
    let launched = || {
        let mut editor = Editor::launch(&root);
        editor
            .send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
        editor.receive();
        editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
        editor
    };

    assert_eq!(launched().exit().output.status.code(), Some(1));

    let mut editor = launched();
    editor.send(r#"{"jsonrpc":"2.0","id":2,"method":"shutdown","params":null}"#);
    editor.response(2);
    editor.send(r#"{"jsonrpc":"2.0","id":"client/registerCapability","result":null}"#);
    editor.send(r#"{"jsonrpc":"2.0","id":3,"method":"textDocument/hover","params":{}}"#);
    let refused = editor.response(3);
    assert!(refused.contains("-32600"), "{refused}");
    assert_eq!(editor.exit().output.status.code(), Some(0));
}

/// An `exit` waits for no check: a document whose check outlasts the goodbye is never answered.
#[test]
fn an_exit_leaves_the_check_in_hand() {
    let root = temporary("left");
    fs::create_dir_all(&root).unwrap();
    let uri = format!("file://{}", root.join("scratch.crs").display());
    let text = (0..1_000)
        .map(|index| format!("let v{index}: /std/Nat = {index};\n"))
        .collect::<String>()
        + "/std/print(\"\")\n";

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&opened(&uri, &text));
    editor.send(r#"{"jsonrpc":"2.0","id":2,"method":"shutdown","params":null}"#);
    let left = editor.exit();

    assert_eq!(left.output.status.code(), Some(0));
    assert!(left.after.contains(r#""id":2"#), "{}", left.after);
    assert!(!left.after.contains("publishDiagnostics"), "{}", left.after);
}

/// A stream closed with no `exit` is answered to its end: a document opened before it closed is still checked, and told.
#[test]
fn a_closed_stream_is_answered_to_its_end() {
    let root = temporary("closed-stream");
    fs::create_dir_all(&root).unwrap();
    let uri = format!("file://{}", root.join("scratch.crs").display());

    let mut editor = Editor::launch(&root);
    editor.send(r#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"#);
    editor.receive();
    editor.send(r#"{"jsonrpc":"2.0","method":"initialized","params":{}}"#);
    editor.send(&opened(&uri, "let m: /std/Str = 1;\n/std/print(\"\")\n"));
    drop(editor.child.stdin.take());

    let mut told = String::new();
    editor
        .reader
        .read_to_string(&mut told)
        .expect("the stream is read");
    let output = editor
        .child
        .wait_with_output()
        .expect("the command is waited on");
    assert!(told.contains("type mismatch"), "{told}");
    assert!(output.status.success());
}
