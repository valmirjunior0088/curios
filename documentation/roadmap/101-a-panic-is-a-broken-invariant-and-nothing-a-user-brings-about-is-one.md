# A panic is a broken invariant, and nothing a user brings about is one

**A wart on a critical path.** Every compilation, run and editor session crosses it: what goes wrong reaches the user as a panic that does not say whose it is or as an error tagged `compiler fault`, whether a defect of ours or their own program, file, machine or editor brought it about, and a panic on the command line exits with a code no document states. An executable whose payload was damaged runs machine code nobody compiled. The fix: a panic catches an invariant the code itself established, and a user meets one only where something is truly wrong in the compiler. What it buys: a panic a user sees is always the compiler's own defect and says so, and everything a program, a file, the machine or an editor brings about is answered where it is met, as an error its reader can act on. The rule is [A panic is a broken invariant, and nothing a user brings about is one](../design/a-panic-is-a-broken-invariant-and-nothing-a-user-brings-about-is-one.md)'s, and every panic names what it holds; what is left is the code that reports a defect of ours as an error, the errors that are no defect and are tagged as one, and a panic that does not say whose it is.

**Restated on 2026-12-20**, when the user settled every point that was open: the lint, a read by an id, the locks, a panic's words and code, the word of the engines' limit, `curios serve`, and the refusals of the certifier and of Cranelift. What a damaged payload meets was read, and the search of the implicit panics went to a findings entry of its own. Stage 1 has landed: every panic names what it holds, each lock follows the rule, and the decision states it. **Its next step is stage 2.**

## What is wrong today

Read at `a4bd5029f`.

- **A broken invariant is reported as an error, under the tag `compiler fault`.** Beside the panics, about forty sites answer what only a defect of ours brings about with an error a user reads as "compiler fault": a scope that holds no unit (`CompileError::fault`, `curios-pipeline/src/standard.rs`), a prelude that holds no record of `/std` (`curios-wonder/src/document.rs`), a universe state the solver left invalid and a refusal whose report was not built (`curios-elab/src/error/display.rs`), a declaration the certifier accepted that erasure cannot read (`curios-erase/src/error.rs`), a formatter's output that does not read back (`curios-surface/src/format.rs`), a manifest write that would change what it was not asked to (`curios-package/src/pin.rs`), a bundle that cannot be archived (`curios/src/bundle.rs`), a plugin's bookkeeping lost between its types and its instance (`curios-native/src/plugin.rs`), a value of the wrong kind the compiled program hands the host (`curios-native/src/raw.rs`, `lift.rs`, `lower.rs`, `engine/turns.rs`), a trap the runtime names no kind for, which only a miscompile reaches (`stopped`, `curios-native/src/engine.rs`), a test that reports no failed check (`curios/src/test_runner.rs`), machine code the cabinet handed back that the engine refuses (`curios/src/main.rs`, `curios/src/testing.rs`), and Cranelift refusing a module the engines' envelope admitted (`to_cwasm`, `curios/src/compile.rs`). One event is said two ways, a panic and an error. The ANF verifier already panics on a malformed module (`curios-anf/src/verify.rs`), as erasure states of it, and so does `to_cwasm` on a module that does not validate.
- **One error under the same tag is no defect, and a user meets it.** A module past a limit of the engines (`Exceeded::report`, `curios-wasm/src/envelope.rs`), which a program large enough reaches, though no program is refused for its size.
- **A damaged executable runs machine code nobody compiled.** The launcher's bundle is checked for its structure by bytecheck (`extract_bundle`, `curios-native/src/bundle.rs`), and each payload's header by Wasmtime, and nothing checks the code: with 64 bytes of `hello`'s program flipped past its header, the executable printed its line and then stopped on a segmentation fault, exit 139. `Compiled::deserialize` and `MachineCode::deserialize` are `unsafe` on the bytes being the ones the compiler wrote. The cabinet has no such gap: a byte flipped in a filed payload is a miss, recompiled and run.
- **A plugin's trap is the plugin's, and no test holds it.** A failed call into a plugin is raised as "module failure", naming the plugin and its export (`failed`, `curios-native/src/plugin.rs`), which `stopped` reads before any trap; no test makes a plugin trap, so nothing fails if its trap comes to be told as the compiler's.
- **What the machine refuses is answered by a panic.** `shared_engine` (`curios-native/src/engine.rs`) builds Wasmtime's engine with `.expect("failed to create wasm engine")`, and Wasmtime refuses an engine for a host it cannot run on, which no invariant of ours rules out. No host that refuses it was found.
- **A panic a user meets does not say whose it is.** The command line prints Rust's own `thread 'main' panicked at <file>:<line>` and exits 101, which [the exit codes](../usage.md#exit-codes) do not state, and the executable `compile` writes says it as the command line does; the language server answers one at the document as "the compiler stopped on a defect of its own" ([`curios-wonder`'s README](../../curios-wonder/README.md)); the browser build throws `{ panicked }` to the page (`curios-js/src/lib.rs`). One event has three wordings, and the command line's names no defect.

## What was read

At `475a52c40`, on 2026-12-16:

- **The explicit sites a user reaches guard invariants, the engine's aside.** A stored item that fails to restore comes from a pack whose bytes were checked against its name when it was read, and a damaged pack is deleted and missed (`curios-verdict/src/packs.rs`), as [Reusing what was already built](../usage.md#reusing-what-was-already-built) promises of a damaged entry; the packed reach of a term (28 bits, `curios-core/src/term/scalars.rs`) and every count held in a `u32` pass their width only for a term memory cannot hold; the language server decodes whatever the editor sends into errors; the command line and the package manager panic only on what clap, a parse or an earlier check guaranteed.
- **The panics users have met were broken invariants**, each filed and fixed at its cause: a wrong index in a `let` that stopped the checker, a row read as another kind in the optimizer.
- **The language server catches a check's panic** (`caught`, `curios-wonder/src/server.rs`) and answers it at the document, which the user keeps as it is: it solves a problem now.

At `a4bd5029f`, on 2026-12-20:

- **A damaged payload in the cabinet is a miss.** The cabinet compares a payload with the digest its record holds before it hands it back (`payload_get`, `curios-verdict/src/verdicts/payload.rs`), so machine code the engine refuses after that is one this compiler filed under an engine the record does not tell apart from the one reading it, a defect of ours.
- **`curios serve` answers each connection on a thread of its own**, under one `thread::scope` (`curios/src/serve.rs`): a panic costs the connection it struck, the others are answered, and the scope raises the panic again as serving ends. The command line catches none.
- **A plugin's answer is read within its memory** (`Instantiated::read`, `curios-native/src/plugin.rs`), refused as an invalid answer where it is not.

## Settled

By the user on 2026-12-16.

- **A panic catches an invariant, and a user should ideally never see one unless something is truly wrong.** Whatever a program, a file, the machine or an editor brings about is an error.
- **The codebase is brought to the rule**, which [the decision](../design/a-panic-is-a-broken-invariant-and-nothing-a-user-brings-about-is-one.md) states.

By the user on 2026-12-20.

- **A panic's report is one**, built in `curios-common`, and said by the command line's panic hook, the language server's diagnostic and the browser build's `faulted`:

  ```text
  compiler fault
  │  the compiler stopped on a defect of its own: <what the panic said>
  │  it stopped at <file>:<line>:<column>
  │  a bug of the compiler's: report it at https://github.com/valmirjunior0088/curios/issues
  ```

  A backtrace follows only where `RUST_BACKTRACE` asks for one. The command ends with 101, which the exit codes state. The executable `compile` writes says it on its one line, in the runtime's own words, since the launcher takes nothing of the compiler's, `compiler fault: the runtime stopped on a defect of its own at <file>:<line>:<column>: <what the panic said>; report it at <the same address>`, and ends with 101. `compiler fault` is a panic's tag alone.

- **The engines' limit is an error tagged `engine limit`**, its lines as they are.

- **Machine code the cabinet handed back past its digest that the engine refuses is a panic.**

- **Cranelift refusing a module the envelope admitted is a panic**: the envelope states that a module it admits is one every engine compiles.

- **A refusal of the certifier is a verdict**, headed `certifier refusal`, and no panic: the certifier is the check that refuses what the compiler got wrong. Erasure meeting a refusal of a declaration the certifier accepted is a panic.

- **A defect met by a check that declines its effect stays a refusal**, settled while stage 2 was drafted: a panic is for a defect past which nothing honest can be said, and a check of the compiler's own work that declines its effect has an honest answer, that nothing was done, the user's work standing as it was and whoever asked going on. Each is tagged by what it declines and closes on the line that says the defect is the compiler's and where to report it: the formatter's output that does not read back as `formatter refusal`, a manifest write that would change what the pin was not asked about as `pin refusal`, and a test's record the runner cannot read as `unread outcome`.

- **The runtime refuses the run for what the program hands it**, settled with the native README's decision weighed: where the program and the runtime disagree, as no program the compiler writes and the runtime that runs it do, and at a trap only a defect reaches, the run stops as `runtime refusal`, closing on "a bug in Curios" and where to report it, since the runtime cannot tell which side is at fault, so that whoever hosts the run goes on; the host's own invariants panic. The runtime takes no dependency to say it.

- **An executable checks each payload's digest before it deserializes one**, and answers a mismatch as `corrupt bundle`; `curios-native` takes the workspace's `sha2` row.

- **`curios serve` catches no panic of its own**: the thread each connection is answered on already keeps a panic to that connection.

- **The implicit panics over what comes from outside the process are an uncertain entry** of [the workspace's findings](000-findings.md), as an audit whose product is findings is filed, and no stage.

## Weighed against it

- **Every invariant as an error**: a `Result` arm through every signature that no caller can handle, about 1,150 explicit sites, and still none of the implicit ones or a library's.
- **A panic caught per declaration**, so that a broken invariant costs one declaration's reports: the elaborator's state is half-written where the panic struck, and restoring it would be a second undo beside `ItemMark`'s.
- **Aborting on a panic**: no catch is then possible, and the language server ends with every editor's session.
- **Every defect as a panic**, the formatter's read-back among them: where a check already declined the effect, a panic protects nothing and ends whoever asked, the language server's session or the rest of a run over many files.

## Peers

rustc writes a broken invariant as a panic (`bug!`, `span_bug!`), and its driver catches the panic to report it as an internal compiler error, a bug of the compiler's, with where to report it ([`install_ice_hook`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_driver/fn.install_ice_hook.html)). rust-analyzer catches a panic per request and answers the request with an error ([`dispatch.rs`](https://rust-lang.github.io/rust-analyzer/src/rust_analyzer/handlers/dispatch.rs.html)). Deno's panic hook prints that Deno has panicked and that this is a bug in Deno, and where to report it. Roc keeps the two kinds apart where they are raised, an internal error a bug of the compiler's and a user error a message, by a macro each ([roc-lang/roc#2046](https://github.com/roc-lang/roc/issues/2046)). The Rust book draws the same line: [panic](https://doc.rust-lang.org/book/ch09-03-to-panic-or-not-to-panic.html) where going on would rest on an assumption that broke, and a `Result` where a failure is expected.

## Stages

2. **What comes from outside is an error, and what does not is a panic.** Every `compiler fault` that reports a defect of ours panics where it is met, its variant of an `Error` going with it, the cabinet's read-back and Cranelift's refusal among them, and a check that declines its effect keeps its refusal under a tag of its own; the engines' limit is tagged `engine limit`; the engine's creation answers a refused host as an error naming why, and the command and the executable stop with it as `host failure`; an executable checks each payload's digest. Check: a test that damages an executable's program past its header and reads `corrupt bundle`; one that makes a plugin trap and reads the plugin named; the engines' limit's tests read `engine limit`; no error stands under `compiler fault`.
3. **A panic says whose it is.** The report above, said by the command line's hook and the executable's, and worded into the language server's diagnostic and the browser build's `faulted`; the exit codes state 101. Check: a test that makes the command line panic reads the report and 101, and one that makes an executable panic reads its line and 101.

## Verification and retirement

No program moves from refused to accepted or back, and a report changes its words only where `compiler fault` stood and at the engines' limit. No image moves at stage 3, and stage 2 moves only an executable's tail. Retired when every stage has landed: the decision then states the rule with no shortfall, the sites the stages turned are each a test, and the documents that state what a turned site answers are restated.
