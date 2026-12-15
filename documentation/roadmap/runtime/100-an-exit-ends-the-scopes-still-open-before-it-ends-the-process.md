# An exit ends the scopes still open before it ends the process

**What breaks today.** A program that ends itself from inside a scope leaves behind what the scope was to undo: its temporary files and directories stay on disk, and the children it started keep running. `Io/scope` says that however a scope ends, its children are cancelled and its releases run, and `Proc/exit` ends the process in the middle of a turn with none of it done. A `print` whose reader has gone ends the program through that exit, so a program piped into `head` is enough. Instead an exit asks the run to end, and the run ends where the program next waits, as it already ends a deadlock: past the program's cancel.

**Refined on 2026-12-14**, on a prototype rebuilt at `4d816674e`, the user settling each point the same day: the run keeps the code asked, and no host does; `proc_exit` itself becomes the row that asks, so no host row diverges and no immediate exit is kept; a deadlock is the host's own ask of `1`; a branch that never waits on a handle holds an exit, which is stated rather than delivered at every driver's pass; and the first two stages are one, since the row's meaning and its declaration in `/std` change together.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **An exit runs no release and leaves the children.** With the compiler built from `4d816674e`, two scopes one inside the other, each with a release, the inner holding a child that writes a file after a second: where the body answers, the releases run, the inner first, and the child is killed. Where the body calls `Proc/exit(7)`, exits beside a branch that waits ten seconds, exits from a branch spawned into the scope, or prints to a reader that has gone, no release runs and the child writes its file, the program ending with 7, 9, 5 and 141. A test that exits inside `Test/scope` is reported `exited 4` by `curios test`, its release not run.
- **What a scope undoes that the system does not.** `fs/temp_dir` and `File/temp` remove what they made (`curios-prelude-build/std/fs.crs`, `File.crs`), and `Child/spawn` kills its child (`Proc/Child.crs`). A handle is closed by the system, and a terminal is given back by the host, which `Tty/raw` states.
- **The exit leaves the turn as a trap.** `proc_exit` is the one row that does not return: the native host carries its code out of the call (`ExitTrap`, `curios-native/src/engine.rs`) and the page's harness throws (`ExitSignal`, `curios-browser/src/harness.mjs`), so no suspension stands whose cancel could be run.
- **A release that exits takes a deadlock's ending over.** A program suspended on no handle at the top has that suspension's cancel run to its end and ends with 1 (`run_turns`, `curios-native/src/engine/turns.rs`), its release run and its child killed; but a release that calls `Proc/exit(4)` there ends the run with 4, and the deadlock is never reported.

## How peers answer it

Python's [`sys.exit`](https://docs.python.org/3/library/sys.html#sys.exit) raises, so every `finally` and `with` on the way out runs, and [`os._exit`](https://docs.python.org/3/library/os.html#os._exit) ends at once; Trio cancels a nursery's other tasks at their next checkpoint when one raises it ([nurseries](https://trio.readthedocs.io/en/stable/reference-core.html#nurseries-and-spawning)). Haskell's [`exitWith`](https://hackage.haskell.org/package/base/docs/System-Exit.html) throws, so `bracket` releases, and in a thread other than the main one ends that thread alone. Erlang's [`init:stop`](https://www.erlang.org/doc/apps/erts/init.html#stop/1) takes the applications down before the system ends, beside `halt`, which ends at once; Node.js's [`process.exitCode`](https://nodejs.org/api/process.html#processexitcode) ends the process once its work drains, beside `process.exit`, which ends it with asynchronous work pending. Rust's [`process::exit`](https://doc.rust-lang.org/stable/std/process/fn.exit.html) runs no destructor and sends a program that needs them to return from `main`, Go's [`os.Exit`](https://pkg.go.dev/os#Exit) runs no deferred call, and Java's [`System.exit`](https://docs.oracle.com/en/java/javase/21/docs/api/java.base/java/lang/Runtime.html#exit(int)) runs shutdown hooks and no `finally`.

Curios takes the cancellation every one of the first group runs on the way out: its scopes are the one place a release stands, and the host already cancels a program where it waits. It takes no immediate exit beside it, which none of its programs asks for, and delivers the ending where the program waits on the host rather than at every checkpoint, as Trio does, since a driver that asked at each pass would ask the host where today it asks nothing.

## Settled

- **`proc_exit` asks, and returns.** Its reply is an `ExitAsked(code)`, which the native adapter records in the run's own store, `Guest`, and the page's harness in its run, the first code asked standing. No host row diverges: `Termination` answers a program's own `-> Never` row alone, and what carried a host row that does not return goes.
- **`Proc/exit` asks, then waits on nothing**, again each time it is woken, which nothing does. Its region takes any type, as it does today.
- **The run carries the ending out where the program waits.** At the end of a turn that suspends with an ending asked, that suspension's cancel is run to its end, which cancels every branch where it waits and runs the releases of every scope still open, the latest first, each told its scope was cancelled. Then the run ends with the code asked. A program that answers with an ending asked ends with that code.
- **A deadlock is the host's own ask of 1**, made before its cancel runs: it ends with 1 and its report, whatever a release asks.
- **A release that waits holds the ending for as long as it waits.** One that waits on nothing is dropped where it waits, as a driver drops a branch no longer needed: its cancel runs, and so do the releases after it, told their scope was cancelled. A deadlock's ending runs the same way.
- **What runs between an exit and the ending** is every branch that can go on, until the whole program waits on a handle. An exit a sibling outruns in a `select` is dropped where it waits and the program goes on, to end with its code where it next waits. A branch that keeps moving without waiting on a handle, a loop that only yields, holds the ending for as long.
- **No immediate exit.** A hung ending is ended by a terminating signal, as any program is.
- **No bound on how long an ending takes.**
- **A test that exits** runs its releases, and is reported `exited N` as before.
- **A proof that reaches `Proc/exit` is refused as before, for another reason**: the exit's wait is a recursion, so the refusal names `/std/Proc/halted` as not known to terminate where it named `/std/Proc/proc_exit` as a host function that does not return.
- **What it costs is in the module.** The program that prints one line is emitted as 517,980 bytes of text and 256 functions where it was 488,917 and 241, at `4d816674e`: the exit's wait and the loop of the ending. A wait written as `Io/select([])` brought the driver with it and doubled both.
- **No sentence in three documents saying an exit runs no release**, which leaves the files and the children.

## What it does not reach

A terminating signal and a trap end the process as they do today: a terminal is given back and no release runs. A program's own row declared `-> Never`, which its embedder answers with a `Termination` and the page's hook by throwing, ends the instance at once.

## Stages

1. **An exit asks, and the run carries the ending out where the program waits.** The row, `Proc/exit`, the native adapter and its loop of turns, the scripted host, the page's harness, and what `Io/scope`, `Proc/exit`, `print`, `curios-abi`'s decision on `exit`, `curios-native`'s on turns, [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md), [Effects are descriptions](../../design/theory/effects-are-descriptions-and-the-carrier-has-no-eliminator.md) and `documentation/language.md` say of an ending. **Check.** The four exits above against the real host, by the order the releases ran in, the child and the status, beside the body that answers; under the scripted host, an exit in a scope whose release prints, a deadlock as it was, and a deadlock whose release exits, ending with 1 and the report; the same three in the page's harness; and a test that exits under `curios test` running its release.
2. **A release that exits or waits on nothing lets the rest run**, in both hosts. **Check.** A release that exits during an ending for 7: the release deferred before it runs, told cancelled, and the program ends with 7.

## Verification and retirement

Verified by the endings of stage 1 and the release of stage 2. Retired with `Io/scope`'s sentence true as it stands, `Proc/exit` and `curios-abi`'s row stating the ending, and `curios-prelude-build/README.md`'s decision on a loose printer naming the exit it ends through.
