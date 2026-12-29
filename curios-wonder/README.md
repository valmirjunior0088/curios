# curios-wonder

What the compiler knows about a program, handed out as records: the `wonder` engine, which runs the compiler as far as a question needs and reads the answer off what it already decided, and the two transports that ask it — the command line (`ask`) and the language server (`server`) — with `check`, the command that turns what they report into an exit code. What each query means at the command line belongs to [usage.md](../documentation/usage.md)'s `wonder` and `check` sections; what a record carries, and how a transport converts it, belongs to the crate rustdoc.

## Design

### Under the native compiler, and free of what it links

**Decision.** This crate depends on the pipeline, the package crate and `curios-verdict`, and on nothing that links a back end: `cargo tree -p curios-wonder --edges normal` contains neither `curios-binaryen` nor `curios-native`.

**Rationale.** A question costs the compiler and nothing after it, so answering one needs no optimizer, code generator or launcher, and paying for all three on every build and test of the engine is what a module inside `curios` cost.

### The engine names no transport's types, and no product's

**Decision.** Nothing in the engine reads a file by a name it was not handed, encodes JSON, or spells an LSP type; a record is plain data over the compiler's coordinates — a `Span` of source identity and UTF-8 byte range — and a transport converts at its own edge. UTF-16 exists only in the server's adapter.

**Rationale.** Every rendering is computed from the record, which keeps the transports honest with each other: the command line reads `wonder` exactly as `curios run` would report the same program, because it is the same `Report` rendered.

### The server is handed the streams it speaks over

**Decision.** `serve` takes the reader and the writer an editor speaks the protocol over and carries messages between them and its session itself, a thread each way: the command line hands it the process's standard input and output, and the bench a pipe each way to a server on a thread of its own.

**Rationale.** A session whose caller chooses its streams runs wherever its caller does, a measurement's process among them, so the bench reads a server's figures off the code it built rather than off a binary beside it. Bytes are what a caller holds, so the protocol library stays this crate's alone.

**Rejected.** `serve` taking `lsp-server`'s `Connection`, which puts the protocol library's types in every caller, the command line and the bench, where each only hands over bytes. A server always over the process's standard streams, which a measurement reaches only as a process of a binary it did not build.

### A question files the units it compiled from disk

**Decision.** Dependencies come from the cabinet; one that is not is compiled and filed, as every unit is where the disk holds every text its fold has read ([A command compiles only as far as its answer needs, and a project keeps what it compiled](../documentation/design/tooling/a-command-compiles-only-as-far-as-its-answer-needs-and-a-project-keeps-what-it-compiled.md)): each unit so far restored on a record the disk confirms, or compiled from text the disk holds, whole or over a baseline (`Overlaid`, `Verdicts::taken_on_disk`). A unit compiled from text an editor holds unsaved is not filed, nor any unit after it. Every unit is kept for the session as the baseline its next compile starts from (`Verdicts::keep`, `Verdicts::kept`), filed or not, and so is every unit the cabinet restored; a later hit on the bytes a kept unit was restored from or filed as is answered with it, in place of reading and decoding the object again. A unit that is not filed has no place in the cabinet: no object is addressed after another, so a unit that cannot read it is restored as though it were not there, and one that can is compiled over its baseline. Where the cabinet cannot be written the answer is what it would have been, and what a command says of it is [the reference's](../documentation/usage.md#reusing-what-was-already-built) to state.

**Rationale.** Keeping every unit is what gives a kept unit the units it was compiled after: the ones the fold held before it. Keeping apart from filing is why the engine holds `curios-verdict`'s cabinet rather than a `dyn Cache`, whose trait cannot say the first without the second.

### A query reads the compiler's answer and computes none of its own

**Decision.** A query runs the compiler as far as its question needs and reads the answer off what the compiler decided: a diagnostic is the `Report` the compile path would have printed, a goal is the entry of the batch elaboration already builds. The engine resolves no name and types no term of its own.

**Rationale.** One source of truth that consumers walk, on the `Intrinsic::signature` principle, so what this crate says and what the compiler did cannot disagree.

### Whether the checkers admit a proof of `False` is answered as any question is

**Decision.** `--false` asks of a subject the question the soundness board asks of every witness, through the pipeline's put ([`curios-pipeline`](../curios-pipeline/README.md#a-term-put-at-false-is-answered-here)), and exits as every query does: 0 once the question is answered, whichever way the checkers went, the verdict the answer's first word.

**Rationale.** A query's exit says whether it was answered, and its answer is on standard output ([`wonder`](../documentation/usage.md#wonder)); a script reads `refused` or `admitted` there as it reads any answer.

**Rejected.** A search's exit, 0 where a proof was admitted, and a check's, 0 where both checkers refused, as `coqchk` exits: either makes `--false` the one query whose exit reports its answer.

### A change on disk is the editor's to watch, and it asks again about every open document

**Decision.** Where the client states `workspace.didChangeWatchedFiles.dynamicRegistration`, the server registers, once the session is initialized and before it reads a notification, one watcher over every module under the workspace, `**/*.crs`, and one over every manifest, `**/curios.toml`, and answers `workspace/didChangeWatchedFiles` as it answers a save: one check of every open document against the overlay as it stands. A client that does not watch on request is asked for nothing, and a save stays the gesture for the disk having moved. A `path` dependency outside the workspace folder, which neither glob reaches, is answered by the next save. The server states in its synchronization options that it takes a save, since the protocol lets a client send none to a server that states nothing of it, and Zed's sends none to one that answers a bare kind.

**Rationale.** A checkout, a rebase, another editor or a formatter run from a terminal moves the disk under the files no editor holds with no save, and what the editor shows is then what a check the disk has since moved under said, and a refusal published on a file no editor holds stays where it was published — the failure gopls's [#31553](https://github.com/golang/go/issues/31553) reports of version control. Both shipped clients watch on request, VS Code's language client (`FileSystemWatcherFeature`) and Zed ([#49778](https://github.com/zed-industries/zed/pull/49778)). Nothing a check writes matches either glob: a question files below the cabinet's `objects` family and beside its `compiler` memo, and the `sources` family, which only `curios pin` and a fetch write, holds dependency texts whose change a check should answer. What a check that filed takes away matches them where it is a tree no manifest pins any longer (`curios-verdict`'s `collect_project`), which costs one more check of the open documents, and that check finds nothing more to take. Asking again about a document nothing moved under costs what its reuse costs, the second reopen `reopen_measurements` reads (`xbench/records/reopen_measurements/00.toml`): 5.1 ms [5.0–5.3] for a loose program reading one module, 6.9 ms [6.8–7.2] for the twelve-module package below, opened on `M0.crs`, and 108 ms [105–111] for a copy of `curios-prelude-build/std` opened on `Nat.crs`. The measurement is the bench's `reopen_measurements` (`xbench/src/measurements/reopen.rs`), the figure its second reopen's.

**Rejected.** A watcher of the server's own, which [LSP 3.17](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#workspace_didChangeWatchedFiles) recommends against ("getting file system watching on disk right is challenging", and a client usually starts more than one server), and which rust-analyzer keeps behind a setting whose default is the client's. Asking only about the open documents the changed paths reach, which needs reads no log holds: a refused unit is taken into no fold (`compile_units`, `curios-pipeline/src/compile.rs`), a file looked for and missing is no read (`RootSource::reads`), and the manifests and `mod` chains a placement walks are read by `Selection` into no log — where asking again about every open document costs what its reuse costs, as clangd revalidates every open file rather than the readers of the one changed ([D77847](https://github.com/llvm/llvm-project/commit/596b63ad4019e61030803789a1844a0f1aeb34db)). Registering each path dependency outside the workspace folder as a `RelativePattern` at its root, where the client states `relativePatternSupport`: the roots are the manifests' to state, so every manifest edit that adds or moves one would unregister and register again, for a directory the workspace does not hold and whose change the next save answers.

### What the editor is shown is kept by the subject whose check said it

**Decision.** A list of diagnostics the server publishes for a file belongs to the subject whose check said it: the library, the program or the loose file a document is placed in (`Shown`, `src/server/shown.rs`). A check replaces all that was said of its subject's files, whoever said it. One that stopped beneath its subject, as a program's does at a library that does not check, speaks of that library's files only while no document of the library is open. What a subject said goes when no document of it is open, and a close is answered as a save is, so that another subject still open says what it knows.

**Rationale.** A library's own check reads the most there is to say of it: its tests, which a program's does not compile, and its lints. A list kept by the document whose check said it is replaced by one that knows less, and outlives the document.

**Rejected.** The union of what every open document says of a file: an error that is mended stays until the last document that said it is checked again, and one said by two is shown twice.

### A check the compiler panics in costs that check alone

**Decision.** A panic inside a check is caught on the analyst's thread, at the document it was checking (`caught`, `src/server.rs`). The document is shown one error, the panic's report as the command line writes it (`curios_common::CompilerFault`): what the panic said, where it stopped and what it was compiling, which the hook keeps for the catch on its thread, and whose it is, in place of all its subject said; the progress the check began is ended; the session's kept units are made anew; and the next document is checked. The server's log holds the same report, which the hook writes there, and the frames the check stopped in where `RUST_BACKTRACE` asks for them. A stack overflow or an exhausted memory still ends the process.

**Rationale.** A panic is the compiler's defect and not the program's, so it costs the one check it struck: the session goes on, and the editor is told that the reports it held no longer stand, rather than shown them as the current text's. What the thread keeps across the unwind is whole: the restored prelude is never written, a cache of the compiler's holds only entries finished before the panic, every lock passes over a poison, and the session, whose units a check writes as it goes, is made anew.

**Rejected.** A process per check, as Lean's server runs a worker per file, which also outlives a stack overflow and an exhausted memory: a place is answered from memory the analyst shares with the protocol thread, and a process apart would need a protocol between the two. Publishing nothing for a check that stopped, as rust-analyzer does for a file whose analysis panicked: the editor then shows the file clean.

### An `exit` ends the process, whatever check is in hand

**Decision.** At `exit` the server writes what it had answered and returns, and a check still running ends with the process (`serve`, `src/server.rs`). A stream closed with no `exit` is answered to its end.

**Rationale.** Nobody reads the answer of a check the editor has left, and one check may take many seconds. A process may be ended at any moment, so whatever a check files is staged and renamed already, and what the check in hand had not filed is compiled again by the next session. An editor's client ends a server that stays in any case. A caller that closes the stream still reads what it asked, and one that goes on after it, as the bench does, is left no thread running.

**Rejected.** Stopping between two documents alone, which leaves the longest wait, one document's check, as it was. A stop asked inside a unit, which puts a question about the editor in the loops of both checkers.

## Measuring a question's latency

The bench takes the figures its records hold, `reopen_measurements` and `keystroke_measurements` (`xbench/src/measurements/reopen.rs`), each session a server in the bench's process over a pipe each way. A session by hand speaks the same protocol to the binary:

**The binary.** `cargo xtask compiler binaryen`, `cargo xtask compiler launcher` and `cargo xtask compiler prelude`, then `cargo build --release -p curios`: without `--profile` it measures wall clock, with `--profile <PATH>` it files a trace of every span. A rebuilt binary has a new digest, which no record in the cabinet names, so refile a package measured as built with the same binary first — `target/release/curios test <lib.crs>`.

**A session.** Start `target/release/curios [--profile <PATH>] wonder --server` and speak the protocol over its standard streams, each message JSON behind a `Content-Length` header. Send `initialize` with `workspaceFolders` naming the package root — a folder no manifest governs warms nothing — wait for its response, and send `initialized`. One fresh server per scenario, so the first check carries the one-time costs.

**The events.** `didOpen` with the full text, then `didChange` with the full text, every one distinct, since a change carrying the overlay the last check read measures what reusing that check costs rather than an edit. Time each notification from its write to the `publishDiagnostics` whose `uri` is that document, by the wall clock. The analyst waits a tenth of its last check's cost, capped at `SETTLE`, before compiling, so wall clock includes that wait.

**The scenarios.** `curios-prelude-build/std/Nat.crs` opened, then keystrokes each appending `pub def _probe_N(a: Nat) -> Nat =>` and `    a;` for a fresh `N`. A hub: `curios-prelude-build/std/Bool.crs` with the body of `not` respelled as `((c: Bool) => match c | true => false | false => true end)(b)`, which the elaborator keeps as it is written, followed by keystrokes to `Nat.crs`, which the hub edit must stop costing. A package of a chosen size — a manifest and a `lib.crs` of `pub mod M0` through `pub mod M11`, declarations spread evenly and cycling a `Nat` sum, a `Nat` induction and a proof of `Eq()(n + 0, n)` by `Eq/refl()` — measured over a cabinet that holds it, over one that holds nothing, which the session's first check then files, and over one that cannot be written, a file where `.curios/cabinet/objects` would be. A burst: changes written a set interval apart, each placing a private unused declaration after a different number of blank lines, so the line its lint names says which text a publish answered. An edit that fails elaboration stops before the certifier and erasure, so its wall time is where elaboration decided.

**Flushing.** The recorder flushes every packet as it is written, so a session's last edit is on disk when the edit is answered.

**Reading a stream by check.** The bench reads a scenario's checks as what its session recorded past the point they began, which it sums as it is recorded. A stream filed by hand is read in Perfetto's UI or by `trace_processor`, a check's spans being the analyst thread's slices between its notification and its publish, and self time by span name `cargo xtask profile query`'s default question.
