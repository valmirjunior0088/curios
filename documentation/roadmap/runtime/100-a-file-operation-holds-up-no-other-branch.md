# A file operation holds up no other branch

**What breaks today.** While a program lists, opens, renames, removes, reads or writes a file, nothing else in it runs: no other branch moves, `Io/timeout` cuts nothing, and Ctrl-C is not heard. On a small local file nobody notices. On a large folder it is seconds, and on a disk another machine serves it is as long as that machine takes.

**Its next step is a delivery**, stage 1. It waits on nothing.

## What is wrong today

Shown on 2026-12-27 on Linux, by `run` with the compiler built from `c11935ee4f`:

| Program | What happened |
| --- | --- |
| `Io/timeout` of 20 ms around `fs/remove_all` of 100,000 files | Answered after 4.8 s, and a branch beating every 10 ms was silent as long |
| A branch that beats every 100 ms beside `fs/walk` of 300,300 entries | Silent for 0.5 to 0.6 s |
| `Io/timeout` of 100 ms around the same walk | Answered after 0.2 s, with the whole walk |
| `Io/timeout` of 10 ms around `fs/stat` on a disk that never answers | Never answered |
| Control: the same on a healthy path | Answered at once |

**Cause.** Each of these rows runs on the host's one thread (`curios-native/src/os_host.rs`), under the premise that a regular file "is answered by the disk, which no peer decides on". It fails for work that is long of itself, for a disk another machine serves, for a file the kernel's NFS server has delegated to a client, whose `rename(2)` and `unlink(2)` wait until the client gives it up, and for a file under a lease, whose open is made not to wait and answers `EAGAIN`, which a program reads as "the answer was one the system cannot give".

**Beneath it, a cut is told and never answers.** A call that is cut is dropped through its lane (`came`, `curios-native/src/linking.rs`), and the program goes on. That ends a wait, and a future. It does not end work on a thread, which then runs with no owner, where a scope owns everything else a program opens. Two rows have the hole today, a name lookup and a serial port's drain: 64 of them left behind stop every later one, and `Serial`'s `flush` tells its reader to close a port rather than flush it again. An embedder has it, `blocking` answering a future whose drop leaves its thread. A page has it: a hook's signal is fired and its promise forgotten.

## The design

- **A cut asks, and the call answers once it has ended.** The host answers a dropped call with its own token while what it asked for goes on, and the call suspends on it as on any other, which the code already generated for a call does. A wait on a stream and a future end as they are dropped; work on a thread ends when it returns; a hook's promise when it settles, its signal fired, as the DOM standard has whatever can be aborted reject.
- **So work on a thread has no limit.** A branch waits for its own, so there are never more threads than branches that wait, and how many branches there are is the program's to bound, as `http/Server` bounds its connections. A limit would only choose who is denied.
- **What can be told to stop is.** A walk and a removal of a tree stop between two entries, and a write between two pieces, what is left of it held by the stream as a cut write's is.
- **What names a path always goes to a thread, and a read asks memory first.** Nothing says ahead of an open, or of a look at what a path names, whether it will wait. A read can ask: `preadv2` with `RWF_NOWAIT` answers on the host's thread what is in memory, and a file system that cannot promise that refuses it, so only a read that needs the disk goes to a thread. An end of file told that way is believed only where the file's size bears it out, since Linux 5.9 and 5.10 answer it wrongly, for which [Tokio withdrew the same step](https://github.com/tokio-rs/tokio/issues/3803).
- **An open that has begun runs through to its owner**, as a release that has begun runs to its end: the file's scope holds it before a cut of the open is over, so a file made by `File/temp` is never left with nobody to remove it.
- **A file's place moves when its bytes are answered.** The host reads at the place it keeps for the handle, so a read that is cut has taken nothing.

**What it does not give.** A timeout around an operation on a disk that never answers waits with it, the rest of the program running meanwhile. Nothing ends such a call, and a network disk mounted as `nfs(5)` mounts one by default is asked to wait "indefinitely". A program that wants to hear by a deadline spawns the operation and times its join, which leaves it to its scope: shown on the prototype, answered at 100 ms on a disk that never does.

**Rejected.**

- **What only looks left running, and what changes the disk waited for**: a table of operations to keep, no answer for a device that acts as it is opened, and threads left behind, which a program that tries a dead disk again and again piles up: past 64 a healthy file was never answered.
- **A limit on the threads of files**, at 64 or at 500, which lets that many stuck calls deny every other file.
- **An open or a look answered from memory**, by `openat2` with `RESOLVE_CACHED`: it promises that the path is found without the disk and nothing of the file system's own open, which asks the server where the disk is another machine's. Shown on 2026-12-27 on the prototype, over a disk that answers for names and never for an open: a branch beating beside it was silent for good, and so it was beside a look at the file; on a thread, no beat was lost. **The same for the file systems known to be local**, a list to keep, whose one wrong entry holds the whole program.
- **Every read on a thread too**, three hand-overs a small file where one does.
- **A helper process, killed at a cut**: every call crosses to it, a request already sent may still be carried out, and on a disk that never answers the killed process did not end either.
- **`io_uring`**, which Docker's default profile refuses.
- **A timer after which an operation is moved, or a list of the slow ones**: which will wait is not known before it is asked.

## Stages

1. **A cut is answered.** The lane's contract in `curios-abi`, the native host, the scripted host and the browser's harness; an embedder's work on a thread through a door of its own, and `blocking` handed out no longer. Lookups and the drain stay as they are, left running when cut, under the limit of 64, which is then theirs alone. Check: an embedder's work on a thread, cut, is waited for and its branch's neighbour runs meanwhile; a hook that rejects as its signal fires ends its cut, and one that settles later ends it then; a cut lookup answers at once.
2. **The rows on a path**: open, stat, list, create, rename, remove, the walk and the removal of a whole tree, and an open through to its owner. Check: the table above, every beat kept and each cut answered once its operation has ended; an open, a look and a rename on a disk that never answers, each beside a branch that beats, and the rename timed by its join; `File/temp` and `fs/temp_dir` cut as they create leave nothing once their scope ends; and the cost of creating ten thousand small files and of reading them, on a quiet machine.
3. **Reads, writes and the close of a regular file.** A file that took a write is closed on a thread, since a network disk writes back what is unwritten as it closes. Check: a copy of a large file beside a branch that ticks; two branches writing one file, each write whole; a read cut and made again answers the bytes the first would have; an end of file told wrongly from memory is not believed; a read of what is in memory hands nothing over.
4. **An open under a lease waits for it.** An open refused so is asked again on a thread, this time waiting. Check: `File/write_all` of a file another process holds a read lease on succeeds once it is given up.

## Verification and retirement

After each stage: the tests of the crates it touched, by name, and the instruction counts of the programs that read and write files. The scripted host answers each moved row later as well, so a test meets the order a program would. [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) states the rule in place of the premise, [A host operation is a foreign declaration](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) the lane's new contract, `curios-native/README.md` how a reply that comes later is cut, and the documentation of `Io/timeout`, `fs` and `File` what a timeout around a file does and how a join is timed. Once stage 4 lands, this file goes; the entry on macOS's `/dev/stdin` stays until a Mac answers it.
