# A panic is a broken invariant, and nothing a user brings about is one

**A wart on a critical path.** Every compilation, run and editor session crosses it: what goes wrong reaches the user as a panic that names nothing or as an error tagged `compiler fault`, whether a defect of ours or their own program, file, machine or editor brought it about, and a panic on the command line names no defect and exits with a code no document states. An executable whose payload was damaged runs machine code nobody compiled. The fix: a panic catches an invariant the code itself established, and a user meets one only where something is truly wrong in the compiler. What it buys: a panic a user sees is always the compiler's own defect and says so, and everything a program, a file, the machine or an editor brings about is answered where it is met, as an error its reader can act on. Today the rule is one line of `.claude/rules/rust.md`, "a miss is answered as a miss: `None`, an error, or a panic naming what was missing", which no lint holds and no decision states; the code keeps it nearly everywhere, and not everywhere.

**Restated on 2026-12-20**, when the user settled every point that was open: the lint, a read by an id, the locks, a panic's words and code, the word of the engines' limit, `curios serve`, and the refusals of the certifier and of Cranelift. What a damaged payload meets was read, and the search of the implicit panics went to a findings entry of its own. **Its next step is a delivery, stage 1.**

## What is wrong today

Read at `a4bd5029f`.

- **A panic that names nothing.** 164 bare `.unwrap()` stand in production code, outside tests and test support: `curios-cps` 109, `curios-native` 21, 18 of them on a lock, `curios-emit` 16, `curios-surface` 4, `curios-elab` 4, `xbench` 3, `curios-anf` 3, `curios` 2, `curios-num` 1 and `curios-common` 1. Each panics with "called `Option::unwrap()` on a `None` value", which names no invariant. Clippy's `unwrap_used` finds those 164 and, beside them, 105 in the helpers of integration tests (most in `curios/tests/`), 93 in `test_support` modules and 9 in build scripts: `allow-unwrap-in-tests` exempts a `#[test]` function and a `cfg(test)` module, and nothing else. `missing_assert_message` finds 21 assertions that state no message: 18 in `xbench`'s measurements, one in `InductArm::new` (`curios-core/src/term/shape.rs`) and one in `curios-prelude/tests/std.rs`. The workspace's lint table names none of `unwrap_used`, `missing_assert_message`, `panic` or `indexing_slicing`.
- **One read, many answers.** All but four of `curios-cps`'s 109 read a function, a continuation, a node or a value by its id (`module.function(id).unwrap()`, `curios-cps/src/sharing.rs`), from a module whose arenas mint those ids and leave a deleted one's slot empty, so the read answers an `Option` (`Module::node`, `curios-cps/src/module.rs`). About thirty more sites state the same fact as `expect("a member is live")`, each in words of its own, and `curios-emit` reads the same module sixteen times the same way.
- **A lock's poison is read three ways.** It is passed over, with the reason what the lock guards is whole, by the interner (`curios-common/src/interner.rs`), the qualifier's paths, the transcript, `curios serve`, Binaryen's lock and the native host's endings; `curios-profile/src/trace.rs` has an `expect`; and `curios-native` has a bare `unwrap` at 18 locks of its blocking pool, its children and its host (`blocking.rs`, `os_child.rs`, `os_host.rs`), where nothing catches a panic.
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
- **The codebase is brought to the rule**, and the session that carries this out writes the rule down once at least its foundation is in place: a decision under `documentation/design/`, and `.claude/rules/rust.md`'s line restated to it.

By the user on 2026-12-20.

- **The lint.** `clippy::unwrap_used` and `clippy::missing_assert_message` are denied, in the workspace's lint table and in the Zed extension's copy of it, with `allow-unwrap-in-tests` set in `clippy.toml`: a test function's own name states what it holds, and a helper or a `test_support` module, which many tests share, names nothing of its own, so it states its invariant as production does.

- **A read that only a defect of ours misses panics once, in its owner.** `curios-cps`'s module answers a function, a continuation, a node or a value read by its id, and panics where the id's slot was emptied, naming the id, at the caller's line; the read that answers an `Option` stays where whether the slot is live is the question.

- **A lock is read past its poison only where something goes on after a panic**: a catch, the panic's own ending, and the tables they share. Its owner states why what it guards is whole. Elsewhere an `expect` names the poison.

- **A panic's report is one**, built in `curios-common`, and said by the command line's panic hook, the executable's, the language server's diagnostic and the browser build's `faulted`:

  ```text
  compiler fault
  │  the compiler stopped on a defect of its own: <what the panic said>
  │  it stopped at <file>:<line>:<column>
  │  a bug of the compiler's: report it at https://github.com/valmirjunior0088/curios/issues
  ```

  A backtrace follows only where `RUST_BACKTRACE` asks for one. The command ends with 101, which the exit codes state. The executable `compile` writes says it on its one line, `compiler fault: the runtime stopped on a defect of its own at <file>:<line>:<column>: <what the panic said>; report it at <the same address>`, and ends with 101. `compiler fault` is a panic's tag alone.

- **The engines' limit is an error tagged `engine limit`**, its lines as they are.

- **Machine code the cabinet handed back past its digest that the engine refuses is a panic.**

- **Cranelift refusing a module the envelope admitted is a panic**: the envelope states that a module it admits is one every engine compiles.

- **A refusal of the certifier is a verdict**, headed `certifier refusal`, and no panic: the certifier is the check that refuses what the compiler got wrong. Erasure meeting a refusal of a declaration the certifier accepted is a panic.

- **An executable checks each payload's digest before it deserializes one**, and answers a mismatch as `corrupt bundle`; `curios-native` takes the workspace's `sha2` row.

- **`curios serve` catches no panic of its own**: the thread each connection is answered on already keeps a panic to that connection.

- **The implicit panics over what comes from outside the process are an uncertain entry** of [the workspace's findings](000-findings.md), as an audit whose product is findings is filed, and no stage.

## Weighed against it

- **Every invariant as an error**: a `Result` arm through every signature that no caller can handle, about 1,150 explicit sites, and still none of the implicit ones or a library's.
- **A panic caught per declaration**, so that a broken invariant costs one declaration's reports: the elaborator's state is half-written where the panic struck, and restoring it would be a second undo beside `ItemMark`'s.
- **Aborting on a panic**: no catch is then possible, and the language server ends with every editor's session.
- **`unwrap` refused by `disallowed-methods`**, whose reason would teach the rule as `debug_assert!`'s does: it exempts no test, so the about 2,300 `unwrap`s of tests' own bodies would each become an `expect`.
- **An `expect` at each read by an id**: one fact spelled at about 150 sites, none of them naming the id.
- **Every lock passed over its poison**, which reads what a panic struck in the middle of a section; **an `expect` at every lock**, which stops every check of the language server after the first it caught.
- **A lock that does not poison**: `std::sync::nonpoison` is unstable on the pinned toolchain.

## Peers

rustc writes a broken invariant as a panic (`bug!`, `span_bug!`), and its driver catches the panic to report it as an internal compiler error, a bug of the compiler's, with where to report it ([`install_ice_hook`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_driver/fn.install_ice_hook.html)). rust-analyzer catches a panic per request and answers the request with an error ([`dispatch.rs`](https://rust-lang.github.io/rust-analyzer/src/rust_analyzer/handlers/dispatch.rs.html)). Deno's panic hook prints that Deno has panicked and that this is a bug in Deno, and where to report it. Roc keeps the two kinds apart where they are raised, an internal error a bug of the compiler's and a user error a message, by a macro each ([roc-lang/roc#2046](https://github.com/roc-lang/roc/issues/2046)). The Rust book draws the same line: [panic](https://doc.rust-lang.org/book/ch09-03-to-panic-or-not-to-panic.html) where going on would rest on an assumption that broke, and a `Result` where a failure is expected.

## Stages

1. **The foundation: every panic names what it holds, and the rule is written down.** `curios-cps`'s module answers a read by an id and panics once, and its reads and `curios-emit`'s go through it, the `expect`s of the same fact with them; every other bare `unwrap` and assertion without a message, in production, the helpers of tests, `test_support` and build scripts, states its invariant; each lock follows the rule above; the two lints are denied and `allow-unwrap-in-tests` set; the decision is filed under `documentation/design/`, stating the rule whole, and `.claude/rules/rust.md`'s line restated to it. Check: a bare `unwrap` and an `assert!` without a message in a scratch edit each fail `cargo xtask compiler lint`; no image differs.
2. **What comes from outside is an error, and what does not is a panic.** Every `compiler fault` that reports a defect of ours panics where it is met, its variant of an `Error` going with it, the cabinet's read-back and Cranelift's refusal among them; the engines' limit is tagged `engine limit`; the engine's creation answers a refused host as an error naming why, and the command and the executable stop with it as `host failure`; an executable checks each payload's digest. Check: a test that damages an executable's program past its header and reads `corrupt bundle`; one that makes a plugin trap and reads the plugin named; the engines' limit's tests read `engine limit`; no error stands under `compiler fault`.
3. **A panic says whose it is.** The report above, said by the command line's hook and the executable's, and worded into the language server's diagnostic and the browser build's `faulted`; the exit codes state 101. Check: a test that makes the command line panic reads the report and 101, and one that makes an executable panic reads its line and 101.

## Verification and retirement

No program moves from refused to accepted or back, and a report changes its words only where `compiler fault` stood and at the engines' limit. No image moves at stages 1 and 3, and stage 2 moves only an executable's tail. Retired when every stage has landed: the decision then states the rule with no shortfall, the sites the stages turned are each a test, and the documents that state what a turned site answers are restated.
