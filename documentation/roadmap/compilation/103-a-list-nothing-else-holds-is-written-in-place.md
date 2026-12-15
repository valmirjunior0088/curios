# A list nothing else holds is written in place

**What breaks today.** A program that writes into a list in a loop, to fill a table, to sort or to shuffle, pays the square of the list's length: `List/set` in a loop copies the whole list at every step, for most lists a program builds: writing once at each index of a list of 64,000 elements takes eight seconds where it takes under one for the few lists the compiler sees to be held by nothing else, and from 32,000 to 64,000 the slow ones take four times as long. `rand/shuffle` is one of the slow. The write in place exists, `List/overwrite`, and is chosen where `curios-cps`'s sharing analysis (`curios-cps/src/sharing.rs`) proves the list unshared; four rules of that analysis each answer "shared" for a list that is not, and a program meets one or another of them almost always.

**Its next step is reading Roc's rule, then stage 1, a delivery.** Each stage changes an analysis a wrong answer of which writes into a list something still holds, so each lands with the program that must keep what it held.

## What is wrong today

Seen: a list grown by appending `5` to one element `n` times, then written once at each index, takes 8.55 s at 64,000 elements where that first element is `n`, and 7.91 s where it is `7`, against 0.76 s where it is `n + 1`; from 32,000 to 64,000 the first two take four times as long. The fast one is `List/overwrite` in `cps-optm`, the slow ones `List/set`. Four causes, each read in `curios-cps/src/sharing.rs` and each with a program that holds it alone:

- **A list is shared for what it holds.** A construction holding a value that may be held elsewhere is judged shared, and a parameter of a closure nothing sees the callers of counts as one whatever its type, so the `Nat` every term after a `!` reads makes the list it is put in shared: `[n]` against `[n + 1]`.
- **A list some constant may be is never written.** A constant list has no tag for a test to rule out (`clear_of_constants`), and a concatenation may be either of its operands: a list grown by `[5, ..acc]` is copied where one grown by `[k + 1, ..acc]` is not, and one grown from `[]` by a constant is copied until one computed element is appended.
- **A loop in `Io` captures its list.** It hands the list through the closure after each `!`, which captures it, and a captured value is shared, though the closure runs once each time it is made: with `Io/pure(…)!` in each round as with a host call.
- **What a `List/map` answers is a parameter.** It arrives as the parameter of the continuation it resumes, and every such parameter is shared but a known function's.

## How peers answer it

- **Lean 4** counts references where a program runs and writes an array in place where the count is one, so the question is never asked of the compiler ([Counting Immutable Beans](https://arxiv.org/abs/1908.05647)). Curios's values are the engine's to collect and carry no count, so what Lean reads at run time is proved here or not known.
- **Roc** is said to have met the same cost, its `List.set` in a loop copying for a like reason, with no source on file; it is read before stage 1.
- **To adopt:** nothing new. The proof stays the compiler's, and each rule that answers "shared" is held to what makes a list reachable twice, which none of the four is.

## The design

None of the four is tried.

- **What a list holds is judged apart from the list.** A list is shared where it is reachable twice. What it holds is judged under a key of its own, as a row's payload slots are, so an element another value also holds shares the element and not the list.
- **A list that may be a constant is told from one that holds its elements.** A concatenation with a computed operand that is never empty is no constant, and a list grown from the empty one by constants is one until an element is computed.
- **A closure made once and entered once captures without sharing.** The continuation after a `!` is entered once each time it is made; proved so, what it captures is held once.
- **A map's answer is a construction**, once no path of the emitted map is seen to hand back its argument.

## Stage 1: what a list holds is judged apart

**Check.** `[n]` grown and written at each index is `List/overwrite` in `cps-optm`, and its time doubles from 32,000 to 64,000. A list written while another value holds it keeps what that value read, at each of the two lists.

## Stage 2: a constant is told from a list that holds its elements

**Check.** The list grown by `[5, ..acc]`, and the one grown from `[]`, written in place; a constant list written through two names keeps the constant.

## Stage 3: a closure entered once

**Check.** The loop in `Io`, with `Io/pure(…)!` and with a host call in each round, written in place; a closure entered twice that writes what it captured keeps the first reading.

## Stage 4: a map's answer

**Check.** A list mapped and then written is written in place; a map that hands back its argument, where one is ever emitted, is not.

## Verification and retirement

`rand/shuffle` runs in time near its list's length, read at 32,000 and 64,000 elements, and each stage's program that must keep what it held is a test of `curios-cps`'s sharing suite and a program run through `curios`'s. `curios-cps`'s README states what makes a list shared, and this file is deleted.
