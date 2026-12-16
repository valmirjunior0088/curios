# A panic is a broken invariant, and nothing a user brings about is one

**A wart on a critical path.** Every compilation, run and editor session crosses it: what goes wrong reaches the user as a panic that names nothing or as an error tagged `compiler fault`, whether a defect of ours or their own program, file, machine or editor brought it about, and a panic on the command line names no defect and exits with a code no document states. The fix: a panic catches an invariant the code itself established, and a user meets one only where something is truly wrong in the compiler. What it buys: a panic a user sees is always the compiler's own defect and says so, and everything a program, a file, the machine or an editor brings about is answered where it is met, as an error its reader can act on. Today the rule is one line of `.claude/rules/rust.md`, "a miss is answered as a miss: `None`, an error, or a panic naming what was missing", which no lint holds and no decision states; the code keeps it nearly everywhere, and not everywhere.

**Its next step is a decision**: the first two points under *Open*, which stage 1 rests on; the rest settle stages 2 and 3.

## What is wrong today

- **A panic that names nothing.** 164 bare `.unwrap()` stand in production code, outside tests and test support: `curios-cps` 109, most of them a function, a continuation or a node read back by its id (`module.function(id).unwrap()`, `curios-cps/src/sharing.rs`), `curios-native` 21, 18 of them on a lock, `curios-emit` 16, `curios-surface` 4, `curios-elab` 4, `xbench` 3, `curios-anf` 3, `curios` 2, `curios-num` 1 and `curios-common` 1. Each panics with "called `Option::unwrap()` on a `None` value", which names no invariant; one `assert!` states no message (`xbench/src/measurements/listing.rs`). The workspace's lint table names none of `unwrap_used`, `missing_assert_message`, `panic` or `indexing_slicing`.
- **A broken invariant is reported as an error, under the tag `compiler fault`.** Beside the panics, about forty sites answer what only a defect of ours brings about with an error a user reads as "compiler fault": a scope that holds no unit (`CompileError::fault`, `curios-pipeline/src/standard.rs`), a prelude that holds no record of `/std` (`curios-wonder/src/document.rs`), a universe state the solver left invalid and a refusal whose report was not built (`curios-elab/src/error/display.rs`), a declaration the certifier accepted that erasure cannot read (`curios-erase/src/error.rs`), a formatter's output that does not read back (`curios-surface/src/format.rs`), a manifest write that would change what it was not asked to (`curios-package/src/pin.rs`), a bundle that cannot be archived (`curios/src/bundle.rs`), a plugin's bookkeeping lost between its types and its instance (`curios-native/src/plugin.rs`), a value of the wrong kind the compiled program hands the host (`curios-native/src/raw.rs`, `lift.rs`, `lower.rs`, `engine/turns.rs`), a trap the runtime names no kind for, which only a miscompile reaches (`stopped`, `curios-native/src/engine.rs`), and a test that reports no failed check (`curios/src/test_runner.rs`). One event is said two ways, a panic and an error. The ANF verifier already panics on a malformed module (`curios-anf/src/verify.rs`), as erasure states of it.
- **Two errors under the same tag are no defect, and a user meets them.** A module past a limit of the engines (`Exceeded::report`, `curios-wasm/src/envelope.rs`), which a program large enough reaches, though no program is refused for its size; and machine code read back from the cabinet that does not deserialize (`curios/src/main.rs`, `curios/src/testing.rs`), which a damaged payload may reach, though [Reusing what was already built](../usage.md#reusing-what-was-already-built) promises a miss for a damaged entry. Whether a damaged payload reaches it was not read.
- **A plugin's trap is the plugin's, and no test holds it.** A failed call into a plugin is raised as "module failure", naming the plugin and its export (`failed`, `curios-native/src/plugin.rs`), which `stopped` reads before any trap; no test makes a plugin trap, so nothing fails if its trap comes to be told as the compiler's.
- **What the machine refuses is answered by a panic.** `shared_engine` (`curios-native/src/engine.rs`) builds Wasmtime's engine with `.expect("failed to create wasm engine")`, and Wasmtime refuses an engine for a host it cannot run on, which no invariant of ours rules out. No host that refuses it was found.
- **A panic a user meets does not say whose it is.** The command line prints Rust's own `thread 'main' panicked at <file>:<line>` and exits 101, which [the exit codes](../usage.md#exit-codes) do not state; the language server answers one at the document as "the compiler stopped on a defect of its own" ([`curios-wonder`'s README](../../curios-wonder/README.md)); the browser build throws `{ panicked }` to the page (`curios-js/src/lib.rs`). One event has three wordings, and the command line's names no defect.
- **What was not read.** The panics no macro spells: an index or a slice past a buffer, an arithmetic overflow, which every profile checks ([Every profile compiles optimized and checks overflow](../design/every-profile-compiles-optimized-and-checks-overflow.md)), a `RefCell` borrowed twice, and a library's own panic. Of the about 1,150 explicit sites, only the 155 whose text names a file, a store, a size, an encoding or the machine were read one by one.

## What was read

At `475a52c40`, on 2026-12-16:

- **The explicit sites a user reaches guard invariants, the engine's aside.** A stored item that fails to restore comes from a pack whose bytes were checked against its name when it was read, and a damaged pack is deleted and missed (`curios-verdict/src/packs.rs`), as [Reusing what was already built](../usage.md#reusing-what-was-already-built) promises of a damaged entry; the packed reach of a term (28 bits, `curios-core/src/term/scalars.rs`) and every count held in a `u32` pass their width only for a term memory cannot hold; the language server decodes whatever the editor sends into errors; the command line and the package manager panic only on what clap, a parse or an earlier check guaranteed.
- **The panics users have met were broken invariants**, each filed and fixed at its cause: a wrong index in a `let` that stopped the checker, a row read as another kind in the optimizer.
- **The language server catches a check's panic** (`caught`, `curios-wonder/src/server.rs`) and answers it at the document, which the user keeps as it is: it solves a problem now. `curios serve` and the command line catch none.

## Settled

By the user on 2026-12-16.

- **A panic catches an invariant, and a user should ideally never see one unless something is truly wrong.** Whatever a program, a file, the machine or an editor brings about is an error.
- **The codebase is brought to the rule**, and the session that carries this out writes the rule down once at least its foundation is in place: a decision under `documentation/design/`, and `.claude/rules/rust.md`'s line restated to it.

## Open

- **Which lint holds "every panic names its invariant".** Clippy's `unwrap_used` refuses a bare `unwrap` and passes an `expect`, and `missing_assert_message` an `assert!` with none; `unwrap_used` reaches tests unless `clippy.toml` sets `allow-unwrap-in-tests`, a configuration the decision states. Where most bare `unwrap`s are one read, as `curios-cps`'s reads by an id are, the read may answer the value and state its invariant once, in place of an `expect` at each.
- **What a lock's `unwrap` becomes**: an `expect` naming the poison, or the poison passed over, as the language server's locks pass it (`PoisonError::into_inner`), decided by whether what the lock guards is whole after a panic.
- **What a panic says on the command line**: one wording with the language server's, where it stopped, and where it is reported; whether its exit code stays 101, and is stated among the exit codes.
- **What the two errors a user meets are called** once `compiler fault` is a panic's word alone: the engines' limit, a shortfall of the compiler's that a program meets; and a payload that does not read back, a miss where it is damaged.
- **Whether `curios serve` catches a panic per request**, as the language server catches one per check.
- **How the implicit panics over what comes from outside are found**: an index or a slice into bytes a bundle, a pack, a plugin's answer or the wire hands in, and arithmetic over a size read from one. `indexing_slicing` and `arithmetic_side_effects` list every one, and far more besides.

## Weighed against it

- **Every invariant as an error**: a `Result` arm through every signature that no caller can handle, about 1,150 explicit sites, and still none of the implicit ones or a library's.
- **A panic caught per declaration**, so that a broken invariant costs one declaration's reports: the elaborator's state is half-written where the panic struck, and restoring it would be a second undo beside `ItemMark`'s.
- **Aborting on a panic**: no catch is then possible, and the language server ends with every editor's session.

## Peers

rustc writes a broken invariant as a panic (`bug!`, `span_bug!`), and its driver catches the panic to report it as an internal compiler error, a bug of the compiler's, with where to report it. rust-analyzer catches a panic per request and answers the request with an error. The Rust book draws the same line: [panic](https://doc.rust-lang.org/book/ch09-03-to-panic-or-not-to-panic.html) where going on would rest on an assumption that broke, and a `Result` where a failure is expected.

## Stages

1. **The foundation: every panic names what it holds, and the rule is written down.** The lint chosen above denies a panic that names nothing; every bare `unwrap` and the message-less `assert!` state their invariant, or their read does; the decision is filed under `documentation/design/`, and `.claude/rules/rust.md`'s line restated to it. Check: a bare `unwrap` in a scratch edit fails `cargo xtask compiler lint`.
2. **What comes from outside is an error, and what does not is a panic.** Every `compiler fault` that reports a defect of ours panics where it is met; the engines' limit and a payload that does not read back keep an error under a word of their own, the payload a miss where it is damaged; the engine's creation answers a refused host as an error naming why, and the command stops with it; the implicit panics over bytes and sizes from outside the process are found as Open says and each answered as an error. Check: a test for each site turned, holding the error where the input is refused, and a test that makes a plugin trap and reads the plugin named.
3. **A panic says whose it is.** The command line words a panic as the language server does, the compiler's own defect, with where it stopped and where to report it, and the exit codes state the code it ends with; `curios serve` catches one per request where Open decides it does. Check: a test that makes the command line panic reads the wording and the code.

## Verification and retirement

Retired when every stage has landed: the decision then states the rule with no shortfall, and the sites the sweep of stage 2 found are each a test.
