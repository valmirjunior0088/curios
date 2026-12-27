# A file operation holds up no other branch

**What breaks today.** While a program lists, opens, renames, removes, reads or writes a file, nothing else in it runs: no other branch moves, `Io/timeout` cuts nothing, and Ctrl-C is not heard. On a small local file nobody notices. On a large folder it is seconds, and on a disk another machine serves it is as long as that machine takes.

**Its next step is a decision**, what a cut does to an operation already begun, and then stage 1. It waits on nothing.

## What is wrong today

Shown on 2026-12-27 on Linux, by `compile` with the compiler built from `main`'s code, over a folder of 486,855 entries on a local disk:

| Program | What happened |
| --- | --- |
| A branch that prints every 200 ms beside `fs/walk` | Nothing printed for 13.3 s, then all went on |
| `Io/timeout` of 100 ms around the same walk | Answered after 2.8 s, with the whole walk |
| Ctrl-C during the same walk, a release pending | Heard 2.4 s later, once the walk had ended |
| Control: Ctrl-C during `Io/sleep` | Heard at once |

The first run read the disk; the later ones found the folder in memory. `fs/remove_all` goes through its tree the same way, by reading.

**Cause.** Each of these rows runs on the host's one thread (`curios-native/src/os_host.rs`), under a premise its README and the code both state: a regular file "is answered by the disk, which no peer decides on, so it is read and written synchronously". The premise fails in four places:

- **Work that is long of itself**, as above.
- **A disk another machine serves**, over NFS or any other way, in every row.
- **A file the kernel's NFS server has delegated to a client.** `rename(2)` and `unlink(2)` wait until the client gives it up, and no flag says not to. By reading, so does whatever makes, moves or removes an entry of a delegated directory, `File/open` creating a file among them, whose `O_NONBLOCK` does not reach this wait (`break_deleg_wait`, `fs/namei.c`). Shown on a real disk: `fs/rename` over a file delegated for three seconds (`F_SETDELEG`) let no other branch print before 2.9 s. An ordinary lease on the same file, the control, held nothing up. `File/write_all` sends whoever must not lose a file to `fs/rename`.
- **A file under a lease**, as Samba with `kernel oplocks` or an NFS server takes one. The open is made not to wait, and Linux answers it `EAGAIN`, which a program reads as "the answer was one the system cannot give". An open that waits would be answered once the lease is given up, 45 seconds at most by default.

**Uncertain, and settled by a Mac:** there, opening `/dev/stdin` copies the descriptor and ignores the flags asked (`dupfdopen` in XNU), so a read of it from a terminal holds the whole program.

## Settled

- **No timer and no list of slow cases.** Which operation will wait is not known before it is asked, so none is singled out.
- **The means are there.** A row may be answered later, and a pool of threads runs what cannot help waiting (`curios-native/src/blocking.rs`): name lookup and a serial port's drain use both. Nothing of `/std`'s signatures changes.

## Open

- **What a cut does to an operation already begun, for the user to settle.** A thread inside the system cannot be stopped.
  - **Let go at once.** The timeout answers on time, and the rename, removal or write may still happen a moment later. It is what Tokio does: such work ["cannot be aborted"](https://docs.rs/tokio/latest/tokio/task/fn.spawn_blocking.html).
  - **Wait for it.** What the program is told is then true, and a timeout over a dead disk never answers.
  - **Recommended: by what the operation does.** One that only reads is let go. One that changes the disk is waited for, since the next line may touch the same path, as a scope's release that removes a temporary folder does; a walk that removes stops between two entries. The second Ctrl-C ends the program all the same.
- **What the hand-over costs.** Each operation then takes a thread's hand-over and a suspension. Stage 1 measures it on a program that reads ten thousand small files. Where it is dear, what the system can answer from memory is answered at once, which Linux can be asked for exactly (`preadv2` with `RWF_NOWAIT`).

## What peers do

- **Every file operation goes to a pool of threads** in [libuv](https://docs.libuv.org/en/v1.x/design.html), under Node, since "there are no platform-specific file I/O primitives libuv could rely on", and in [Tokio](https://docs.rs/tokio/latest/tokio/fs/index.html), since "most operating systems do not provide asynchronous file system APIs". Python's asyncio [offers none](https://docs.python.org/3/library/asyncio-eventloop.html) and says to use a pool.
- **What went wrong for them**: libuv warns that its pool "is quite limited", so slow files hold up name lookups, which share it; ours starts threads as they are needed, up to 64, and shares them alike.

## Stages

1. **The rows on a path**: open, stat, list, create, rename, remove, and the walk and the removal of a whole tree, each answered from the pool. Check: the table above, with every beat kept, the timeout answering within its limit and Ctrl-C heard at once; the delegated rename, its beats unbroken; and the cost of a row before and after.
2. **Reads and writes of a regular file.** Check: a copy of a large file beside a branch that ticks; two branches writing one file, each write whole; a file closed while a read of it is under way.
3. **An open under a lease waits for it.** An open refused so is asked again on the pool, this time waiting. Check: `File/write_all` of a file another process holds a read lease on succeeds once it is given up, and a timeout cuts it before. The alternative: the open is tried again on a deadline, since one that does not wait starts the lease's break all the same ([F_SETLEASE(2)](https://man7.org/linux/man-pages/man2/F_GETLEASE.2const.html)); it holds no thread for the 45 seconds.

## Verification and retirement

After each stage: `curios-native`'s tests, the compiler's host tests, and the instruction counts of the programs that read and write files. The scripted host answers each moved row later as well, so a test meets the order a program would. The decision [A wait is a suspension, and only the host waits](../../design/prelude/a-wait-is-a-suspension-and-only-the-host-waits.md) and `curios-native/README.md` lose the premise and gain the rule, with what a cut does. Once stage 3 lands, this file goes; the entry on macOS stays until a Mac answers it.
