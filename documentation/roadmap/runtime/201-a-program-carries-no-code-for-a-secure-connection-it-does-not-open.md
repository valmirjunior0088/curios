# A program carries no code for a secure connection it does not open

A compiled program is a copy of one launcher, and that launcher holds the whole of TLS, so every program is 1.8 MB larger than it need be unless it opens a secure connection: near half of one that prints a line. It costs nothing at run time and refuses nothing. Next step: a delivery, in two stages.

## The cost

Measured on 2026-12-28 on x86-64 Linux:

| | The launcher | Compressed |
| --- | --- | --- |
| As it ships | 3.82 MB | 1.38 MB |
| With TLS taken out | 2.05 MB | 0.79 MB |

A program that prints one line is 4.09 MB, the launcher and its own code, and would be some 2.3. The compiler knows which programs need TLS: the rows a program links say it, `tls_start`, `tls_server_config` and `tls_start_server` (`curios-abi/src/host/ops.rs`). One that uses `/std/http` always links one.

## What other languages do

- **Go** links what a program imports: one that prints a line was [1.6 MB](https://golang.google.cn/blog/go1.7-binary-size) at Go 1.7, and grows with `net/http` and `crypto/tls`.
- **Deno** puts its whole runtime into each: [58 MB](https://deno.com/blog/v1.41) for the same program on a Mac at Deno 1.41, whose authors name a build of the features a program needs as work to come.

## Known

- **A second launcher is what does it.** `compile` takes the one without TLS where a program links none of the three rows. Both are binaries of `curios-native`, so every check builds both, which a feature of the crate would not give: a feature is one build or the other, and the workspace's builds turn every one on.
- **The host is handed TLS by its entry.** `os_host.rs` names `rustls` where a socket is upgraded, in the two kinds of TLS stream a handle may hold and in what a refusal says. Those go behind one trait, which one binary implements and the other leaves out.
- **What it costs**, by the same measurement: a second launcher in the compiler, 2.05 MB on each target, and 43 seconds more of one core after an edit of the host.
- **The precedent is the launcher's own**: that it holds no compiler is a property of what it is linked from, held on its bytes (`curios/src/bundle/tests.rs`), and not of a path that declines to run ([The launcher is slim by exclusion](../../../curios-native/README.md#the-launcher-is-slim-by-exclusion)).

## Open

- **What a program that links a TLS row and never reaches it carries**: the launcher with TLS, since the rows are read off what is emitted. Whether that is ever a program its author thinks of as small is not known.
- **What else a launcher holds that few programs use**, the serial port and the terminal among them. Each would double the launchers there are, so this is worth doing for one thing alone: if a second is ever wanted, the launcher is linked for the program instead, which needs a linker on the author's machine, and that is another design.

## Stages

1. **The host without TLS.** The trait, the two TLS streams behind it, and what the entry hands over; the launcher as it is, handing it. **Check**: the suites of `curios-native`, its TLS tests among them; the launcher's size, unmoved.
2. **The second launcher, and which one is taken.** The binary that hands none, built and embedded as the first is; `compile` reads the program's rows. **Check**: its bytes hold no `rustls`, as the launcher's hold no backend; a program that prints a line is made with it, one that opens a secure connection is not and connects; the compiler's size, stated.

## Retirement

With the second stage. The rule, which launcher a program is made with and why, is then `curios-native`'s `README.md`'s, beside the launcher's own.
