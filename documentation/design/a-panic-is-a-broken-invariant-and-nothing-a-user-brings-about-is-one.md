# A panic is a broken invariant, and nothing a user brings about is one

**Decision.** A panic catches an invariant the code itself established, and a user meets one only where the compiler has a defect. Whatever a program, a file, a manifest, the machine or an editor brings about is an error, answered where it is met in words its reader can act on.

- **Every panic names what it holds.** An `unwrap` states nothing, so the compiler's code writes `expect` with the invariant it relies on, and an assertion states its message; Clippy's `unwrap_used` and `missing_assert_message` refuse the bare forms in the workspace's lint table and in the Zed extension's copy of it. A test function's body is exempt, `allow-unwrap-in-tests` in `clippy.toml`, since the test's own name states what it holds; a helper of tests, a `test_support` module and a build script state their invariant as production code does.

- **A read that only a defect misses panics once, in its owner.** An arena hands out the identities of what it holds and leaves a removed one's slot empty (`curios-common/src/arena.rs`), so a reader holding an identity from a live part of what owns the arena reads it by index, which panics naming the identity at the reader's line; the read that answers an `Option` stays for a reader to whom whether the slot is live is the question. A module over arenas answers both reads by each identity it holds, as `curios-cps`'s does.

- **A lock is read past its poison only where something goes on after a panic**: a catch, the panic's own ending — a drop the unwinding runs, the thread that meets a terminating signal — and the tables they share. Its owner states why what it guards is whole wherever a panic strikes. Every other lock is read by an `expect` naming the poison.

- **A panic says whose it is.** The command line, the executable `compile` writes, the language server and the browser build say a panic in one report, built in `curios-common`, under the tag `compiler fault`, which tags nothing else:

  ```text
  compiler fault
  │  the compiler stopped on a defect of its own: <what the panic said>
  │  it stopped at <file>:<line>:<column>
  │  a bug of the compiler's: report it at https://github.com/valmirjunior0088/curios/issues
  ```

  A backtrace follows only where `RUST_BACKTRACE` asks for one, and the command ends with 101, which [the exit codes](../usage.md#exit-codes) state. The executable says the report on its one line, `compiler fault: the runtime stopped on a defect of its own at <file>:<line>:<column>: <what the panic said>; report it at <the same address>`, and ends with 101. The language server catches a check's panic and answers it at the document, its session going on; `curios serve` catches none of its own, the thread each connection is answered on keeping a panic to that connection.

- **What comes from outside the compiler is an error of its own.** A module past a limit of the engines is refused as `engine limit`; a machine that refuses Wasmtime an engine stops the command and the executable as `host failure`, naming why; an executable whose payload is not the one the compiler wrote, checked by a digest before it is read back, stops as `corrupt bundle`; a damaged entry of the cabinet is a miss, compiled again.

- **A refusal of the certifier is a verdict**, `certifier refusal`, and no panic.

**Rationale.**

- **A panic and an error tell the user opposite things.** A panic a user's input can bring about tells them the compiler is broken where their input is wrong, and an error tagged as the compiler's that their input can bring about tells them the same; an error that only a defect reaches tells them their input was read where it was not. With the line drawn at who brought the event about, each report says whose it is, and one event has one wording.
- **A message is the invariant at the place it broke.** "called `Option::unwrap()` on a `None` value" names neither what was expected nor why; an `expect` states the fact the code relied on, which is what a reader of the report or of the code needs to find the defect.
- **A test's name is its statement.** An `unwrap` in a test's body is read beside the sentence the test's name states; a helper is shared by many tests and names nothing of its own, so a miss in it points at no claim unless it states one.
- **Liveness is the arena's fact, stated once.** Each read of the continuation module would otherwise spell "this is live" in words of its own, none naming the identity; the index states it once, and `#[track_caller]` keeps the place it broke the reader's.
- **Poison matters only to a reader after a panic.** It tells that what a lock guards may be half-written. Where nothing reads after a panic, an `expect` is reached only in a run that already failed; where something does, an `expect` would turn one defect into a second panic: in a drop the unwinding runs it aborts the process, losing the report's code and the terminal a program took, and in the language server it would stop every check after the first one it caught. Passing over the poison there is sound only where the owner can say the data is whole, which it states.
- **A compiler's defect is reported as a defect.** rustc's driver catches a panic and reports it as an internal compiler error with where to report it ([`install_ice_hook`](https://doc.rust-lang.org/nightly/nightly-rustc/rustc_driver/fn.install_ice_hook.html)), and ends with 101; Deno's hook says the same of Deno; Roc keeps an internal error and a user's error apart where each is raised ([roc-lang/roc#2046](https://github.com/roc-lang/roc/issues/2046)). The Rust book draws the line here too: [panic](https://doc.rust-lang.org/book/ch09-03-to-panic-or-not-to-panic.html) where going on would rest on an assumption that broke.
- **The certifier exists to refuse what the compiler got wrong.** Its refusal is the verdict of the check, and a reader of a verdict acts on it; erasure meeting a refusal of what the certifier accepted is two of the compiler's own stages disagreeing, which is a defect.
- **Machine code is trusted for its provenance.** Reading machine code back is `unsafe` on the bytes being the ones the compiler wrote, its caller vouching for them ([`curios-native`'s README](../../curios-native/README.md#the-launcher-is-slim-by-exclusion)); a damaged file is the disk's or a person's doing, which a digest tells from the compiler's, so it is an error, and machine code the cabinet handed back past its digest that the engine refuses is the compiler's defect.

**Rejected.**

- **Every invariant as an error**: a `Result` arm through every signature that no caller can handle, at every explicit site, and still none of a library's panics or the implicit ones of indexing and arithmetic.
- **A panic caught per declaration**, so that a broken invariant costs one declaration's reports: the elaborator's state is half-written where the panic struck, and restoring it would be a second undo beside `ItemMark`'s.
- **Aborting on a panic**: no catch is possible, and the language server ends with every editor's session.
- **`unwrap` refused by `disallowed-methods`**, whose reason would teach the rule as `debug_assert!`'s does: it exempts no test, so every `unwrap` of a test's body would become an `expect` saying what the test's name says.
- **An `expect` at each read by an identity**: one fact spelled at every read, none naming the identity.
- **Every lock read past its poison**, which reads what a panic struck in the middle of a section where nobody stated it whole; **an `expect` at every lock**, which turns a caught panic into a second one.
- **A lock that does not poison**, which the standard library offers only as unstable.
