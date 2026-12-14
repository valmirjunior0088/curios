# An exit ends the scopes still open before it ends the process

**What breaks today.** A program that ends itself from inside a scope leaves behind what the scope was to undo: its temporary files and directories stay on disk, and the children it started keep running. `Io/scope` says that however a scope ends, its children are cancelled and its releases run, and `Proc/exit` ends the process in the middle of a turn with none of it done. A `print` whose reader has gone ends the program through that exit, so a program piped into `head` is enough. Instead an exit asks the host for the ending, and the host ends the run as it already ends a deadlock: past the program's cancel.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **An exit runs no release and leaves the children.** With the compiler built from `6116ea183`, two scopes one inside the other, each with a release, the inner holding a child that writes a file after a second: where the body answers, the releases run, the inner first, and the child is killed. Where the body calls `Proc/exit(7)`, exits beside a branch that waits ten seconds, exits from a branch spawned into the scope, or prints to a reader that has gone, no release runs and the child writes its file, the program ending with 7, 9, 5 and 141.
- **What a scope undoes that the system does not.** `fs/temp_dir` and `File/temp` remove what they made (`curios-prelude-build/std/fs.crs`, `File.crs`), and `Child/spawn` kills its child (`Proc/Child.crs`). A handle is closed by the system, and a terminal is given back by the host, which `Tty/raw` states.
- **The exit leaves the turn as a trap.** `proc_exit` is the one row that does not return: the native host carries its code out of the call (`ExitTrap`, `curios-native/src/engine.rs`), so no suspension stands whose cancel could be run.
- **The host has the other ending already.** A program suspended on no handle at the top has that suspension's cancel run to its end and ends with 1 (`run_turns`, `curios-native/src/engine/turns.rs`). A body that waits on nothing forever ends so: its release is run and its child killed.

## How peers answer it

Python's `sys.exit` raises, so every `finally` and `with` on the way out runs, and Haskell's `exitWith` throws, so `bracket` releases. Rust's [`process::exit`](https://doc.rust-lang.org/stable/std/process/fn.exit.html) runs no destructor and sends a program that needs them to return from `main`, and Go's `os.Exit` runs no deferred call. Curios has no destructor and no `finally`: a scope is the one place a release stands.

## Settled

- **`Proc/exit` asks the host for the ending and then waits on nothing.** The row that asks returns. The wait is what every scope around the exit is ended through, as a cancel ends it.
- **The host carries the ending out at the end of the turn.** Where the program stands suspended, that suspension's cancel is run to its end, which cancels every branch where it waits and runs the releases of every scope still open, the latest first, each told its scope was cancelled. Then the run ends with the code asked. The first code asked stands.
- **A `print` that cannot write ends the program through that exit**, with 141 where its reader has gone, as it does today.
- **A release that waits holds the ending for as long as it waits**, and the releases after it then run.
- **It is shown on a prototype**, a tree at `6dc3c774e` with a row `proc_end`, eight lines in `run_turns` and `Proc/exit` restated. The four endings above each run the releases, inner then outer, and kill the child, ending with 7, with 9 in 1.2 s where a branch waits ten, with 5 and with 141; an exit beside a wait for a child that runs ten seconds ends at once with its code, the child killed; a release that sleeps two seconds delays the ending by two; and the library's 412 tests pass.
- **What it costs is in the module.** The program that prints one line is emitted as 507,421 bytes of text where it was 480,001, thirteen functions more, with this prototype and the first prototype of [a wait for a child that takes what the child writes](../../../curios-prelude-build/README.md#a-wait-for-a-child-takes-what-the-child-writes) in the same tree; it exports the advance already.
- **No sentence in three documents saying an exit runs no release**, which leaves the files and the children.

## Open

- **A release that itself exits, or waits on nothing.** In the prototype the releases after it do not run: `finish` leaves a cancel that suspends on no handle where it stands. Recommended: it is cancelled in turn, as a release dropped where it waits is, so those after it run.
- **What runs between the exit and the end of its turn.** A branch already able to run runs until it next waits.
- **Whether a program keeps a way to end at once with nothing run.** `proc_exit`, the row that does not return, is left with no caller in `/std`.
- **Where the code asked is kept.** The prototype keeps one for the process; each host keeps its own, the scripted host and the page's harness among them, and the harness has a loop of turns of its own.
- **A test that exits**, under `curios test`.
- **How long an ending may take.** Nothing bounds it: a release that waits on a handle no one makes ready holds it.

## What it does not reach

A terminating signal and a trap end the process as they do today: a terminal is given back and no release runs.

## Stages

1. **The host carries out an ending that was asked for.** The row, the native host, the scripted host and the page's harness, and the loop of turns. **Check.** Under the scripted host, a program suspended on a handle whose ending is asked has its cancel run and ends with the code; a deadlock ends as it does.
2. **An exit asks and waits.** `Proc/exit` in `/std`, with what `Io/scope`, `Proc/exit` and `print` say of an ending. **Check.** The five endings above against the real host, by the order the releases ran in, the child and the status.
3. **A release that exits or waits on nothing lets the rest run**, as the first point under *Open* settles it. **Check.** A release that exits during an ending for 7: the release deferred before it runs, and the program ends with 7.

## Verification and retirement

Verified by the endings of stage 2 and the release of stage 3. Retired with `Io/scope`'s sentence true as it stands, `Proc/exit` and `curios-abi`'s row stating the ending, and `curios-prelude-build/README.md`'s decision on a loose printer naming the exit it ends through.
