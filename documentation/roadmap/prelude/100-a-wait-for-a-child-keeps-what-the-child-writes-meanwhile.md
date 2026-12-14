# A wait for a child keeps what the child writes meanwhile

**What breaks today.** A program that waits for a child before it has read what the child wrote never returns once the child has written what a pipe holds, and where the child wrote less the program finds the stream closed and the bytes gone. A child ends only once something has taken what it writes: a pipe takes 65,536 bytes, and what is to take the rest is the program, which waits. Instead the wait takes what the child writes while it waits and holds it beside the pipe, and a read after the wait, or beside it, reads it in the order it was written.

**Its next step is a delivery, stage 1.** Restated on 2026-12-14: the prototype this rested on kept the bytes in a cell each read looked at once, so a reader beside the wait read them out of their order, and it closed no pipe, so every child waited for held its descriptors until its scope ended.

## What is wrong today

- **The wait never returns.** At `177675aaa` the status of `head -c 65537 /dev/zero` with `stdout = Stdio/piped()` is still awaited after 8 s, where 65,536 bytes answer at once and so do 65,537 with `Stdio/null()`. The child is asleep in the kernel's write to the pipe, which holds 65,536 bytes nobody reads, and this process waits for it to end. The operating system's pipe does this to any program: Python's `subprocess.call` and Rust's `Command::status` are still waiting on the same child after 5 s.
- **What fits the pipe is lost.** `Child/wait` (`curios-prelude-build/std/Proc/Child.crs`) closes the outputs once the child has ended, so a read of 1,000 bytes after the wait answers `closed`.
- **A reader beside the wait loses the end.** A child writes 60,000 bytes and ends, and a branch beside its wait reads them 6,000 at a time with a pause between: the wait closes the pipe under it, and it is told `closed`.
- **The library has the answer in one place and not the other.** `Proc/run` reads both outputs while the child runs, keeps them and then waits: 100,000,000 bytes are kept and the child's end answered. `Child/wait` takes nothing, and `Proc/status` is a spawn and that wait.
- **The order is a sentence's to keep.** `wait`'s documentation asks a program to "read what it wrote before waiting for it".

## How peers answer it

No peer's plain wait reads. Python's [`wait`](https://docs.python.org/3/library/subprocess.html#subprocess.Popen.wait) "will deadlock" on a child that fills a pipe, and sends the program to `communicate`, which reads and keeps while it waits, as Rust's [`wait_with_output`](https://doc.rust-lang.org/std/process/struct.Child.html#method.wait_with_output) does beside its own `wait`. Go's [`Wait`](https://pkg.go.dev/os/exec#Cmd.StdoutPipe) closes the pipe, so "it is incorrect to call Wait before all reads from the pipe have completed". Erlang's runtime reads a port whether or not its owner asks. Java takes what is left in the pipe as the process exits and closes the descriptor, and the stream reads on from what was taken ([`ProcessImpl`](https://github.com/openjdk/jdk/blob/master/src/java.base/unix/classes/java/lang/ProcessImpl.java)), though nothing is taken while the child still runs.

Adopted: Java's end, after which a child waited for holds no descriptor and its output is still read. Avoided: a wait that is right in one order only.

## Settled

- **`Child/wait` takes what each piped output delivers while it waits, and what the child left in the pipe as it ended, and holds it beside the pipe.**
- **A read answers what is held first and the pipe after it**, whichever branch took a byte, so the bytes come in the order the child wrote them; and a reader that waits is woken by what another branch takes.
- **A pipe whose end the wait meets is closed then**, so a child waited for holds no descriptor. One that a process the child started still writes to stays open and is read on, and the wait takes of it what a pipe holds and no more, so that process cannot hold the wait.
- **A closed output answers `closed`, whoever closed it**: the program, `Child/kill` or the scope the child was started into. What was held of it goes with it.
- **A failure the wait meets in a pipe is held**, and answered by the read that reaches it.
- **No public type and no signature changes**: `Proc`, `Stdio`, `Child`, `End`, `spawn`, `wait` and `status` are as programs write them, and `Proc/Input` shows as little of itself as it did.
- **`Proc/run` stays as it is**, reading both outputs to their end and then waiting. Over this wait it would close the input it has yet to write, and a process the child leaves behind, holding both outputs and filling one while the other is read, would stall it.
- **What is held lives in `/std`**, in a box beside the handle with the latch its readers wait on, as a channel keeps its queue. The host holding it takes a row on every host, and [a buffer behind the handle](../../../curios-prelude-build/README.md#a-piece-of-a-stream-is-cut-from-the-bytes-its-reader-holds) is rejected for a reader already.
- **What is held is bounded by memory alone** (the user, 2026-12-14), as what `Proc/run` captures is. A wait for a child that never stops writing, its output piped and nobody reading it, traps where memory runs out, where today the child is stuck and a timeout cuts the wait: any bound leaves the wait that never returns to a child that writes past it. An output nobody will read is wired `Stdio/null()`.
- **`Proc/status` takes a `Proc` whose outputs are piped** (the user, 2026-12-14): what it took is dropped with the child.
- **It is shown on a prototype**, a copy of the library at `177675aaa` compiled as the package `std`, beside two controls. Of twenty programs that start real children it answers all twenty; the library as it is answers fifteen, and the prototype filed before this one thirteen. Four written after, a slow reader, two waits at once, a wait dropped and run again, and two readers beside a wait, it answers too, where the library as it is answers one.
- **No wait typed by the pipes held.** It refuses one order, adds a step to every program that reads and then waits, and leaves the pipe as it is.
- **No reading and dropping**, which sends nowhere what the program asked for, and **no closing of the outputs before the wait**, after which how the child ended depends on when it wrote.
- **No runtime that reads a child's pipes whether or not the program waits.** A program slower than its child then holds the whole stream, where today the child is slowed to the program's pace.

## What it does not reach

A program that reads one output to its end while the child fills the other waits forever before any wait is written. `Proc/run` takes both at once, and a program that holds both does the same with `Try/both`.

## Stages

1. **A wait keeps what it takes.** The pipe of a child's output and what is held of it as a module of `Proc`, private to it; `Proc/Input` as this process's standard input or such a pipe; a read of a handle that never waits, in `/std/internal/Handle`; and the documentation of `wait`, `kill` and `status`. **Check.** Real children, in `curios/src/tests/host/os.rs`, since the library's own tests run over a scripted host that starts none: both outputs read after a wait past what a pipe holds; a part read, the wait, and the rest; a reader beside the wait, in order and woken while the child runs; a process the child leaves behind, read on; `Proc/status` of a piped output. Scripted ones, beside it: a read after the wait; `closed` after a close, a kill and the scope's end; nothing left open by a wait, nor by one dropped at any of its passes. Each fails on the library as it is or on the prototype filed before. Then the library's own tests and what reads its records, and the compiled size of a program that reads only standard input, beside the size it has today.

## Verification and retirement

Verified by the tests stage 1 names. Retired with `Child/wait` documenting what a wait holds and `curios-prelude-build/README.md` holding why the wait takes what the child writes and what was weighed against it.
