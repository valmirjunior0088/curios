# An exit ends the scopes still open before it ends the process

**What breaks today.** An exit runs the releases of every scope still open before the run ends, the latest first, as `Io/scope` says. But a release that itself exits, or waits on nothing, stops there: the releases deferred before it never run, so their scopes leave behind what they were to undo. A deadlock's cancel stops the same way. Instead a release that waits on nothing is dropped where it waits, as a driver drops a branch, and the releases before it run.

**Refined on 2026-12-14**, on a prototype rebuilt at `4d816674e`, the user settling each point the same day. **Stage 1 landed** on 2026-12-15: an exit asks the run for its code, and the run carries it out where the program next waits on the host, past the cancel of that wait ([`exit` is a row that asks the run to end](../../../curios-abi/README.md#exit-is-a-row-that-asks-the-run-to-end-and-panic-is-no-row), [A program is advanced turn by turn](../../../curios-native/README.md#a-program-is-advanced-turn-by-turn-and-the-host-waits-only-between-turns)).

**Its next step is a delivery, stage 2.**

## What is wrong today

- **A release that exits during an ending lets nothing before it run.** With the compiler built from this specification's stage 1, a scope that defers two releases and then exits with 7, the second release exiting with 8: the second release runs, told its scope was cancelled, and the run ends with 7, but the first release never runs. `finish` in `curios-native/src/engine/turns.rs`, and `finished` in `curios-browser/src/harness.mjs`, leave a cancel that suspends on no handle where it stands.
- **A deadlock's cancel stops the same way** at a release that waits on nothing.

## How peers answer it

Python's [`sys.exit`](https://docs.python.org/3/library/sys.html#sys.exit) raises, so every `finally` and `with` on the way out runs, and [`os._exit`](https://docs.python.org/3/library/os.html#os._exit) ends at once; Trio cancels a nursery's other tasks at their next checkpoint when one raises it ([nurseries](https://trio.readthedocs.io/en/stable/reference-core.html#nurseries-and-spawning)). Haskell's [`exitWith`](https://hackage.haskell.org/package/base/docs/System-Exit.html) throws, so `bracket` releases, and in a thread other than the main one ends that thread alone. Erlang's [`init:stop`](https://www.erlang.org/doc/apps/erts/init.html#stop/1) takes the applications down before the system ends, beside `halt`, which ends at once; Node.js's [`process.exitCode`](https://nodejs.org/api/process.html#processexitcode) ends the process once its work drains, beside `process.exit`, which ends it with asynchronous work pending. Rust's [`process::exit`](https://doc.rust-lang.org/stable/std/process/fn.exit.html) runs no destructor and sends a program that needs them to return from `main`, Go's [`os.Exit`](https://pkg.go.dev/os#Exit) runs no deferred call, and Java's [`System.exit`](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Runtime.html#exit(int)) runs shutdown hooks and no `finally`.

Curios takes the cancellation every one of the first group runs on the way out: its scopes are the one place a release stands, and the host already cancels a program where it waits. It takes no immediate exit beside it, which none of its programs asks for, and delivers the ending where the program waits on the host rather than at every checkpoint, as Trio does, since a driver that asked at each pass would ask the host where today it asks nothing.

## Settled

- **A release that waits on a handle holds the ending for as long as it waits.**
- **A release that waits on nothing is dropped where it waits**, as a driver drops a branch no longer needed: its own cancel runs, and so do the releases before it, told their scope was cancelled. A release that exits waits on nothing once it has asked; the first code asked stands, so it changes no code.
- **A deadlock's cancel runs the same way.**

## Stages

2. **A release that exits or waits on nothing lets the rest run**, in both hosts. **Check.** A release that exits during an ending for 7: the release deferred before it runs, told cancelled, and the program ends with 7; a release that waits on nothing in a deadlock's cancel: the release deferred before it runs, and the program ends with 1 and the report; the same two in the page's harness.

## Verification and retirement

Verified by the releases of stage 2. Retired with `Io/scope`'s sentence true as it stands, a release dropped where it waits stated in the turns decision, and the peers this specification weighs carried into the decision on `exit`.
