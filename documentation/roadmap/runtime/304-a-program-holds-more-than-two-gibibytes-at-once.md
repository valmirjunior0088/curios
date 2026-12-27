# A program holds more than two gibibytes at once

**Not refined yet.** A compiled program may hold two gibibytes at once and no more, whatever the machine has. **It waits for a consumer**: no program in the tree comes near it, and the one that may is a compiler of Curios written in Curios, which nobody has begun.

## What is missing

The heap grows to four gibibytes (`GUEST_HEAP`, `curios-native/src/engine.rs`), and the collector copies what is alive from one half to the other, so what a program holds at once is half of that ([The heap is sized ahead of its churn](../../../curios-native/README.md#the-heap-is-sized-ahead-of-its-churn)). Run on 2026-12-26 over Wasmtime 52.0.1: a chain held whole at 2,030 MiB runs, and one at 2,060 MiB stops on `heap exhausted`. No setting of the engine's raises it.

## Known

- **What the compiler in Rust takes**, at its peak: 0.2 GiB to compile one program, 1.03 GiB to build the standard library from nothing on one thread, and 2.86 GiB with its helpers.
- **The stop is an honest one**: the program ends with the engine's own words, and answers nothing wrong.

## Open

- How much of those figures is held at once, and how much an allocator keeps, and what the same data takes as a Curios program lays it out.
- **Which way past it**, of three:
  - each helper a process with a heap of its own, what it is handed crossing as bytes already ([A program spreads its work over instances that share nothing](301-a-program-spreads-its-work-over-instances-that-share-nothing.md));
  - a module's working data let go of once it is checked, which asks nothing of the engine;
  - a larger heap in the engine, whose design names one of sixteen gibibytes under references as narrow as today's, and wider references past that ([#8196](https://github.com/bytecodealliance/wasmtime/pull/8196)). No issue is open for either.

## What releases it, and what ends it

A program that stops there, or a compiler in Curios being wanted. Its first step is then a measurement, of what that program holds at once, and the specification is retired by the program running, or by the reason the bound stays.
