# A wait for a child keeps what the child writes meanwhile

**What breaks today.** A program that waits for a child before it has read what the child wrote never returns once the child has written what a pipe holds, and where the child wrote less the program finds the stream closed and the bytes gone. A child ends only once something has taken what it writes: a pipe takes 65,536 bytes, and what is to take the rest is the program, which waits. Instead the wait takes what the child writes while it waits and keeps it beside the stream, and a read after the wait reads it.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **The wait never returns.** At `bcfc4fdac` the status of `head -c 65537 /dev/zero` with `stdout = Stdio/piped()` is still awaited after 8 s, where 65,536 bytes answer at once and so do 65,537 with `Stdio/null()`. The child is asleep in the kernel's write to the pipe, which holds 65,536 bytes nobody reads, and this process waits for it to end. The operating system's pipe does this to any program: Python's `subprocess.call` and Rust's `Command::status` are still waiting on the same child after 5 s.
- **What fits the pipe is lost.** `Child/wait` (`curios-prelude-build/std/Proc/Child.crs`) closes the outputs once the child has ended, so a read of 1,000 bytes after the wait answers `closed`.
- **The library has the answer in one place and not the other.** `Proc/run` reads both outputs while the child runs, keeps them and then waits: 100,000,000 bytes are kept and the child's end answered in 2.5 s. `Child/wait` takes nothing, and `Proc/status` is a spawn and that wait.
- **The order is a sentence's to keep.** `wait`'s documentation asks a program to "read what it wrote before waiting for it".

## How peers answer it

Python's [`communicate`](https://docs.python.org/3/library/subprocess.html#subprocess.Popen.communicate) and Rust's `wait_with_output` read and keep while they wait, each beside a plain wait that stalls as this one does, and Go's [`os/exec`](https://pkg.go.dev/os/exec) has `Wait` wait for the copy of a command's output into the writer it was given. Erlang's runtime reads a port whether or not its owner asks.

## Settled

- **`Child/wait` takes what each piped output delivers while it waits, and keeps it beside the stream.** It takes no more once the child has ended.
- **A read of `Child/stdout(c)` or `Child/stderr(c)` answers what was kept first and the stream after it**, so the bytes come in the order the child wrote them, whether they were read before the wait, kept by it, or still in the pipe when the child ended.
- **`wait` closes no output.** One is closed with the scope the child was started into, by `Child/kill`, or by the program.
- **No type and no signature changes**: `Proc`, `Stdio`, `Child`, `End`, `spawn`, `wait` and `status` are as programs write them.
- **`Proc/run` is the input written beside that wait**, and then what was kept.
- **What a wait keeps is bounded by memory alone**, as what `Proc/run` captures is.
- **It is shown on a prototype**: a copy of the library at `6dc3c774e` with `Proc.crs` and `Proc/Child.crs` changed, compiled as the package `std` by the compiler built from that commit. Seven tests that start real children pass, and the library's 412 with them: a wait before a read keeps 1,000, 100,000 and 100,000,000 bytes, the last in 0.6 s; ten bytes read before the wait are followed by the 99,990 it kept; one wait keeps both outputs; a read before the wait reads as it did; and `Proc/status` of a child whose output is piped answers. Against the library as it is, six of the seven fail, three of them at their limit of 30 s or 60 s.
- **No wait typed by the pipes held.** It refuses one order, adds a step to every program that reads and then waits, and leaves the pipe as it is.
- **No reading and dropping**, which sends nowhere what the program asked for, and **no closing of the outputs before the wait**, after which how the child ended depends on when it wrote.
- **No runtime that reads a child's pipes whether or not the program waits.** A program slower than its child then holds the whole stream, where today the child is slowed to the program's pace.

## What it does not reach

A program that reads one output to its end while the child fills the other waits forever before any wait is written. `Proc/run` takes both at once, and a program that holds both does the same with `Try/both`.

## Open

- **Where what is kept lives.** The prototype holds it in a cell beside the handle of a `Proc/Input`, which this process's own standard input then has none of. The host holding it, as it holds what was written to a handle and not yet taken, would leave `Input` one thing and add a row.
- **Whether a `Proc` may carry `piped()` to `Proc/status`**, which then keeps an output nothing can read until its scope ends.

## Stages

1. **A wait keeps what it takes.** `Proc.crs` and `Proc/Child.crs` as the prototype has them, `Proc/run` over the wait, the seven tests as `Proc`'s `tests` module, `wait`'s documentation, and whatever `curios/src/tests/host/` holds of a wait closing an output restated. **Check.** The seven tests; the library's; the suites of `curios/src/tests/host/`, which the prototype was not run against.

## Verification and retirement

Verified by the seven tests, six of which fail without the change. Retired with `Proc/Child` documenting what a wait keeps and `curios-prelude-build/README.md` holding why the wait takes what the child writes and what was weighed against it.
