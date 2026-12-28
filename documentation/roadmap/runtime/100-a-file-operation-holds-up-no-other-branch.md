# A file operation holds up no other branch

**What breaks today.** While a program reads or writes a file, nothing else in it runs: no other branch moves, `Io/timeout` cuts nothing, and Ctrl-C is not heard. On a local file nobody notices. On a disk another machine serves it is as long as that machine takes, and on one that never answers it is for good. Opening, looking at, listing, renaming and removing files held it up too, and no longer do.

**Its next step is a delivery**, stage 3. It waits on nothing.

## What is wrong today

Shown on 2026-12-27 on Linux, by `run` at `c58303464a`, over a disk that answers for a file's name and its open and never for a read:

| Program | What happened |
| --- | --- |
| `Io/timeout` of 200 ms around `File/read_all`, beside a branch that beats every 100 ms | No beat, and no answer until the disk was let go |
| Control: the same over a disk that never answers the open | Every beat kept |

**Cause.** A regular file is read, written and closed on the host's one thread (`handle_read`, `handle_write`, `handle_close`, `curios-native/src/os_host.rs`), under the premise that it "is answered by the disk, which no peer decides on". It fails for a disk another machine serves. An open is off that thread but is made not to wait, so one of a file under a lease answers `EAGAIN`, which a program reads as "the answer was one the system cannot give".

## The design

- **A cut is over once what it cut has ended**, and work on a thread has no limit, as [the native host decides](../../../curios-native/README.md#a-reply-that-comes-later-is-a-handle-the-host-files) for every reply that comes later.
- **A write that has begun is written whole**, and a cut of it waits for that: a `File/write_all` cut by a timeout leaves all of its text where it had begun to write, and nothing is ever held for a file, whose close would drop it.
- **A read asks memory first.** Nothing says ahead of an open whether it will wait, so what names a path always goes to a thread. A read can ask: `preadv2` with `RWF_NOWAIT` answers on the host's thread what is in memory, and a file system that cannot promise that refuses it, so only a read that needs the disk goes to a thread. An end of file told that way is believed only where the file's size bears it out, since Linux 5.9 and 5.10 answer it wrongly, for which [Tokio withdrew the same step](https://github.com/tokio-rs/tokio/issues/3803).
- **A file's place moves when its bytes are answered.** The host reads at the place it keeps for the handle, so a read that is cut has taken nothing.

**What it does not give.** A timeout around an operation on a disk that never answers waits with it, the rest of the program running meanwhile. Nothing ends such a call, and a network disk mounted as `nfs(5)` mounts one by default is asked to wait "indefinitely". A program that wants to hear by a deadline spawns the operation and times its join, which leaves it to its scope: shown on the prototype, answered at 100 ms on a disk that never does.

**Rejected.**

- **A cut write stopped between two pieces**, its rest held for the next write: its cut answers sooner, and the file it was to be is left short as it closes.
- **What only looks left running, and what changes the disk waited for**: a table of operations to keep, no answer for a device that acts as it is opened, and threads left behind, which a program that tries a dead disk again and again piles up: past 64 a healthy file was never answered.
- **A limit on the threads of files**, at 64 or at 500, which lets that many stuck calls deny every other file.
- **An open or a look answered from memory**, by `openat2` with `RESOLVE_CACHED`: it promises that the path is found without the disk and nothing of the file system's own open, which asks the server where the disk is another machine's. Shown on 2026-12-27 on the prototype, over a disk that answers for names and never for an open: a branch beating beside it was silent for good, and so it was beside a look at the file; on a thread, no beat was lost. **The same for the file systems known to be local**, a list to keep, whose one wrong entry holds the whole program.
- **Every read on a thread too**, three hand-overs a small file where one does.
- **A helper process, killed at a cut**: every call crosses to it, a request already sent may still be carried out, and on a disk that never answers the killed process did not end either.
- **`io_uring`**, which Docker's default profile refuses.
- **A timer after which an operation is moved, or a list of the slow ones**: which will wait is not known before it is asked.

## Stages

3. **Reads, writes and the close of a regular file.** A file that took a write is closed on a thread, since a network disk writes back what is unwritten as it closes. Check: a copy of a large file beside a branch that ticks; two branches writing one file, each write whole; a write cut as it begins, whole all the same; a read cut and made again answers the bytes the first would have; an end of file told wrongly from memory is not believed; a read of what is in memory hands nothing over.
4. **An open under a lease waits for it.** An open refused so is asked again on a thread, this time waiting. Check: `File/write_all` of a file another process holds a read lease on succeeds once it is given up.

## Verification and retirement

After each stage: the tests of the crates it touched, by name, and the instruction counts of the programs that read and write files. The scripted host answers each moved row later as well, so a test meets the order a program would. [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) states the rule in place of the premise, [A host operation is a foreign declaration](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) the lane's new contract, `curios-native/README.md` how a reply that comes later is cut, and the documentation of `Io/timeout`, `fs` and `File` what a timeout around a file does and how a join is timed. Once stage 4 lands, this file goes; the entry on macOS's `/dev/stdin` stays until a Mac answers it.
