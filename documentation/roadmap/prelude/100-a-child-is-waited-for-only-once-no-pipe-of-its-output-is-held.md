# A child is waited for only once no pipe of its output is held

**What breaks today.** A program that waits for a child while it holds a pipe the child writes to never returns once the child has written what a pipe holds, and nothing but a sentence of `Child/wait`'s documentation keeps one from being written. `Proc/status` writes it for any `Proc` whose output is piped, and a program writes it itself by waiting on a child before it has read what the child wrote. Instead a pipe is asked where its end can be held, and a wait is offered only for a child no output pipe is held of, so neither program is one the checker accepts.

**Its next step is a delivery, stage 1.**

## What is wrong today

- **The wait never returns.** At `bcfc4fdac` the status of `head -c 65537 /dev/zero` with `stdout = Stdio/piped()` is still awaited after 8 s, where 65,536 bytes answer at once and so do 65,537 with `Stdio/null()`. The child is asleep in the kernel's write to the pipe, which holds 65,536 bytes nobody reads, and this process waits for it to end. The operating system's pipe does this to any program: Python's `subprocess.call` and Rust's `Command::status` are still waiting on the same child after 5 s, and answer at once for 65,536 bytes.
- **A `Proc` carries a pipe to functions that cannot hold its end.** `Proc` (`curios-prelude-build/std/Proc.crs`) holds each stream as a `Stdio`, one of whose three cases is `piped()`. `status` answers an `Exit`, which has no place for the end of a pipe, and `run` pipes all three streams whatever the `Proc` says of them; `Child/spawn` alone reads the case. [`/std` takes no value a type could refuse](../../../curios-prelude-build/README.md#std-invents-no-value-where-a-proof-belongs-takes-none-a-type-could-refuse-and-text-is-addressed-by-position) holds that a value a function cannot honour is no value of its parameter's type.
- **`Child/wait` takes a child whatever it holds.** `wait` (`curios-prelude-build/std/Proc/Child.crs`) closes a piped input, waits for the child to end and closes the outputs after it, and its documentation asks the program to "read what it wrote before waiting for it". A `Child` is typed already by the ends it holds, which is how `Child/stdout` of a stream that was not piped is refused as a stream, and `wait` reads none of that.
- **What was not read is dropped without a word where it fits the pipe.** The 65,536 bytes above are gone when `wait` closes the pipe they sit in.

## How peers answer it

None refuses it by a type. Python's [`Popen.wait`](https://docs.python.org/3/library/subprocess.html#subprocess.Popen.wait) states the hazard and points to `communicate`, and Rust's `Child::wait` closes the input alone and leaves the reading to `wait_with_output`: each a function that reads while it waits, which is what `Proc/run` is. Go's [`os/exec`](https://pkg.go.dev/os/exec) copies a command's output into the writer it was given and has `Wait` wait for the copy, and calls a `Run` over its own `StdoutPipe` incorrect.

## Settled

- **A `Proc` says where a stream goes that this process takes no pipe of.** `Stdio` is `inherit()` and `null()`, and `piped()` leaves it.
- **A pipe is asked of what holds its end.** `Child/spawn(s, p, pipes)` takes `pipes: {stdin: Bool, stdout: Bool, stderr: Bool}`, and a stream it takes is piped whatever the `Proc` says of it, as `run` takes all three.
- **A child is typed by the pipes this process holds of it**: `Child(input: Bool, output: Bool, errors: Bool)`, the type of a spawn's answer read off the pipes it was asked for, and `End(held, Piped)` the end where one is held.
- **`Child/wait` is offered for `Child(input, false, false)`.** It closes a piped input first, as it does today: this process is that pipe's writer, so closing it loses nothing the program has not seen.
- **`Child/close_outputs(c)` closes the output pipes this process holds and answers the child at `Child(input, false, false)`.** A child that writes after it is told what any writer to a closed pipe is told, and the program is the one that wrote the close.
- **`Proc/status` spawns with no pipe, and `Proc/run` with all three**: it reads both outputs while it writes the input, closes them and waits.
- **The host's contract is as it is.** `proc_spawn` takes its three `/sys/stdio_mode` codes, each computed in `/std` from the flag and the `Proc`'s field.
- **The typing is shown on a model**, a program at `bcfc4fdac` declaring a `Stdio`, a `Proc`, a `Child`, a `spawn`, a `close_outputs` and a `wait` of these shapes over no host: `status`, `run` and a caller's own wrapper over `spawn` are accepted and run; a wait on a child spawned with `stdout = true` is refused, "type mismatch", `Child(false, true, false)` inferred where `Child(false, false, false)` is expected; and `Stdio/piped()` is an unknown name.
- **No bound on `status` that neither output is piped.** It refuses one of the two programs, and leaves `piped()` a value of a type two of whose three readers cannot honour it.
- **No reading and dropping of what is piped while `wait` waits.** The program said the output comes to it, and it would go nowhere.
- **No closing of the outputs by `wait` before it waits**, as it closes the input. How the child ended would then depend on whether it wrote before the close or after it.

## What it does not reach

A program that reads one pipe to its end while the child fills the other waits forever before any wait is written. `Proc/run` reads both at once, and a program that holds both pipes does the same with `Try/both`.

## Open

- Whether `Child/kill`, which closes every pipe, answers the child at the type that holds none, so that a wait after a kill needs no `close_outputs`.

## Stages

1. **A pipe is asked of the spawn.** `Stdio` loses `piped()`, `Child` and `End` are typed by the pipes held, `Child/spawn` takes them, and `status` and `run` ask for theirs. `wait` still takes any child. Every spawn of the suites is restated: `curios/src/tests/host/cut.rs`, `os.rs`, `proc.rs` and `outcome.rs`, and the type `curios/src/tests/runtime/std.rs` spells. **Check.** The program above is refused, `Stdio/piped()` being no name; `status` of a child that writes 65,537 bytes to the null device answers how it ended; the suites of `curios/src/tests/host/` and `curios-pipeline`'s `standard::tests` pass.
2. **A wait is offered only for a child no output pipe is held of.** `wait` takes `Child(input, false, false)`, `close_outputs` is declared, `run` closes before it waits, and each program of the suites that reads and then waits closes between the two. **Check.** A wait on a child whose output pipe is held is refused, by a test of the refusal; a child that writes 65,537 bytes to a pipe that is closed unread and then waited for answers `signaled(13)`, the broken pipe, as today's `Io/close` of that end followed by `wait` answers at `bcfc4fdac`.

## Verification and retirement

Verified by the two refusals and the two runs above. Retired with `Proc` and `Proc/Child` documenting the rule where `wait`'s sentence stands today, and with `curios-prelude-build/README.md` holding why a pipe is asked of the spawn and what was weighed against it.
