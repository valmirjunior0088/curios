<div align="center">

# [Curios](https://valmirjunior0088.github.io/curios/)

_Mild opinions about your **rhetoric**. Strong feelings about your **arithmetic**._

Curios is a dependently typed programming language that compiles to WebAssembly. Types can depend on values, proofs live beside ordinary code, and the compiler is happy to double-check your math homework.

[Playground](https://valmirjunior0088.github.io/curios/playground) · [Rust docs](https://valmirjunior0088.github.io/curios/docs/rust/curios/index.html) · [`/std` docs](https://valmirjunior0088.github.io/curios/docs/std/index.html) · [Language reference](documentation/language.md) · [Usage reference](documentation/usage.md) · [Releases](https://github.com/valmirjunior0088/curios/releases) · [Roadmap](documentation/roadmap/)

[![Build](https://github.com/valmirjunior0088/curios/actions/workflows/check.yml/badge.svg)](https://github.com/valmirjunior0088/curios/actions/workflows/check.yml)
[![Release](https://img.shields.io/github/v/release/valmirjunior0088/curios)](https://github.com/valmirjunior0088/curios/releases)
[![License](https://img.shields.io/badge/license-Apache--2.0-blue.svg)](LICENSE)

</div>

> **Status:** Curios is early, experimental, and under active development — syntax, standard library, and compiler may all change without notice.

## A taste

The standard library keeps a list which carries its own length around in its type. It is written in `List/Sized.crs`, so it goes by the name `List/Sized`, and it is a list beside the fact that it holds `n` elements:

```crs
-- List/Sized.crs
pub struct Sized(T: Type, n: Nat): pub Type {
    list: List(T),
    @counted: Holds(List/length(list) == n),
}
```

That length is not a comment, and nobody has to remember to check it. Try telling the compiler that an empty list holds one element, in `sized.crs`:

```crs
use /std/{Nat, List}

pub let empty: List/Sized(Nat, 0) =
    List/Sized/nil();

pub let single: List/Sized(Nat, 1) =
    empty;
```

Then ask what it makes of that, with `curios check sized.crs`:

```text
type mismatch
│  inferred: `List/Sized(Nat, 0)`
│  expected: `List/Sized(Nat, 1)`
│  `0` and `1` differ
│
│  7 │     empty;
│    │     ^^^^^
│
└─ [error] sized.crs:7:5
```

`List/Sized(Nat, 0)` and `List/Sized(Nat, 1)` are simply different types, so the off-by-one never reaches the generated program — there is nothing to test for, because there is nothing to run. And the `counted` field that made that work does its thinking at compile time and then goes home: a proof weighs nothing, so a `List/Sized` in the WebAssembly is exactly the list.

## What you get

- Crashes become type errors — `/` wants a nonzero divisor, and the guard you would write is the proof
- IO where non-blocking is not a suggestion — a wait suspends only the branch that waits
- Proofs and erased arguments guide checking and then vanish, so they cost nothing at runtime
- One pipeline from source to WebAssembly, run natively, in a browser tab, or as one executable
- A standard library for collections, IO, networking, time, randomness, JSON and TOML
- Editor support over `curios wonder --server`, with a tree-sitter grammar and Zed and VS Code extensions

## Try it

The [browser playground](https://valmirjunior0088.github.io/curios/playground) runs the same compiler pipeline as the native CLI, entirely in your browser. No install, no account, nothing to uninstall afterwards.

For the CLI, this drops it into `~/.local/bin`:

```sh
curl -fsSL https://github.com/valmirjunior0088/curios/releases/latest/download/install.sh | sh
```

Then save this as `hello.crs`:

```crs
/std/print("Hello, world!\n")
```

Run it:

```sh
curios run hello.crs
```

## When one file is not enough

A `.crs` file needs no manifest: one no package declares runs on its own, against the standard library alone. A package is what you write once a program outgrows that.

```sh
curios new hello
cd hello
curios run
```

That gives you a whole package, and the manifest declares the two things a package outside an umbrella must: its name and the compiler it is written for. Everything else is found rather than declared: `lib.crs` is the library, `exe.crs` is the program.

```crs
-- lib.crs
use /std/{Str}

pub let message: Str =
    "Hello, world!";
```

```crs
-- exe.crs
use /std/{Fmt}
use /hello/{message}

Fmt/print("%\n")(message)
```

Note what the program imports: `/hello`, the package's own name, which is where its library is [mounted](documentation/usage.md#what-a-package-is-made-of). Delete `exe.crs` and the package is happily just a library; delete `lib.crs` and it is happily just a program, once the program stops asking it for `message`.

A package is also what gets folded into a standalone native executable, runtime and all:

```sh
curios compile -o hello
./hello
```

Dependencies, umbrellas, extra executables, and the rest of the command line live in the [Usage reference](documentation/usage.md).

## Build from source

Building requires Rust (`rustup` installs the pinned toolchain from `rust-toolchain.toml` on first use) and a C++ compiler. A system that builds Rust may still have no C++ compiler, or lose it in an update: it is `gcc-c++` on Fedora, `build-essential` on Debian and Ubuntu, `base-devel` on Arch, and `xcode-select --install` on macOS, each of which brings the `make` the build runs as well. The first build compiles Binaryen from a verified source release and takes several minutes — a good moment to go read the [language reference](documentation/language.md).

```sh
git clone https://github.com/valmirjunior0088/curios
cd curios
cargo xtask distribution build
```

The resulting CLI is `target/release/curios`. The build has four stages — Binaryen's library, a slim runtime launcher, the standard library made by the compiler's own front end, then the compiler that links the first and embeds the other two — and `cargo xtask distribution build` runs them in order. The documentation a release ships is built after it: `cargo xtask docs build` renders the crates' own under `target/doc`. The standard library's pages come from the compiler itself: `curios document --std site` writes them under `site`, read off the prelude it embeds.

## Go deeper

- [Language reference](documentation/language.md) — the whole of Curios, when you want to know what something means or how to spell it
- [Usage reference](documentation/usage.md) — every subcommand, flag, and package concept, when you want to know how to run, test, or ship something
- [Design decisions](documentation/design) — one file per decision, when you want to know _why_ Curios is the way it is; a crate's own are in its `README.md`
- [Soundness board](xboard) — a ticket for every proof of `False` found in the checkers, run again by `cargo xboard report`; [the claim it stands for](documentation/design/soundness/the-soundness-board.md)
- [Development roadmap](documentation/roadmap/) — pending work by area, from small fixes to whole specifications, and [how it is filed](documentation/design/pending-work-is-owned-by-its-specification.md)
- [Benchmark bench](xbench/README.md) — every measurement of Curios, timings against Rust among them, with `cargo xbench report` to say what moved

## Contributing

Curios is still finding its shape, which is the fun part. Bug reports, small programs that expose surprising behavior, and focused language-design feedback are especially useful. Open an issue on [GitHub](https://github.com/valmirjunior0088/curios/issues).

Licensed under [Apache 2.0](LICENSE).
