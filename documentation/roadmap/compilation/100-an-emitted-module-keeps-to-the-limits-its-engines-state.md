# An emitted module keeps to the limits its engines state

A program every stage accepts may be emitted as a module an engine refuses: a program with closures of 100 arities crashes the compiler, and one with a list literal of 10,001 elements writes a page no browser runs, with no word of it. The emitter takes its counts from the program, and an engine's limit on one is met only where whoever wrote the site knew of it. So far each limit has been learned from a crash: a struct's fields, a signature's parameters and results, and a function's locals were, and two more are open. This specification states every limit in one place, holds each module to it, and mends the two.

**Its next step is a delivery, stage 1.**

## What is wrong today

Both were run at `3f24f6378`.

**A program with closures of 100 arities crashes the compiler.** With one closure of each arity from 1 to 99, each called through a value the command line decides, it runs. With arity 100 added, `curios run` panics at `curios/src/compile.rs:34`: "`into_wasm` emitted a module that does not validate: tables count exceeds limit of 100". The emitter declares a table for each closure arity (`emit_clsr_tables`, `curios-emit/src/module_emitter.rs`) and another for each arity a heap calls at (`emit_heap_tables`).

**A list literal of more than 10,000 elements builds a page no browser runs.** `curios compile --target browser` over 10,001 numbers writes its page and says nothing. `WebAssembly.compile` then refuses the module in Node 26: "Requested length 10001 for array.new_fixed too large, maximum is 10000". With 10,000 it compiles. The native engine runs both, so the validation every native build makes (`validate`, `curios/src/compile.rs`) passes the module, and the compiler that runs in a page, `curios-js`, makes none. A list is one `array.new_fixed` over all its elements (`curios-emit/src/expr_emitter.rs`).

[A shape past the engine's limits spills into a trailing struct](../../../curios-emit/README.md#a-shape-past-the-engines-limits-spills-into-a-trailing-struct) already states the rule: "A program is accepted whatever its width, and an accepted program emits a module that validates."

## What the engines state

Section 8 of the [WebAssembly JavaScript interface](https://webassembly.github.io/spec/js-api/index.html#limits) gives exact limits, past which every engine it covers must refuse a module. `wasmparser`, the native engine's validator, states its own (`src/limits.rs`, 0.261.0). These are the ones a program's size reaches:

| What is counted | Browsers | Native | Held today |
| --- | --- | --- | --- |
| A struct's fields | 10,000 | 10,000 | yes, spilled |
| A function's parameters, and its results | 1,000 | 1,000 | yes, spilled |
| A function's locals | 50,000 | 50,000 | folded by live range, so only past 50,000 held at once |
| `array.new_fixed`'s operands | 10,000 | not stated | no |
| Tables | 100,000 | 100 | no |
| Data segments | 100,000 | 100,000 | no: one for each distinct `Bytes` constant |
| A function's body | 7,654,321 bytes | 7,654,321 bytes | no |
| Types, functions, globals | 1,000,000 | 1,000,000 | no |

The two columns differ in both directions, so checking with either engine misses what the other refuses.

## Peers

- **Dart** met the literal's limit the same way, as a page that failed to load: an `array.new_fixed` of 10,890 elements, "maximum is 10000" ([dart-lang/sdk#55396](https://github.com/dart-lang/sdk/issues/55396)). Its fix makes a larger array by `array.new` or `array.new_default` ([c7834b6](https://dart.googlesource.com/sdk/+/c7834b676494a212e076da3fe39de38d663cbe5d)).
- **LLVM** without optimization passes the limit on locals for some functions of a Rust library, and the user meets it in the engine ([llvm-bugs](https://www.mail-archive.com/llvm-bugs@lists.llvm.org/msg95461.html)). To avoid: a limit that only the engine states.

## Decided already

- A program is not refused for its width. Refusing one past the limits is rejected by the decision quoted above.
- A module the compiler emits that an engine refuses is the compiler's fault, never the program's.

## To decide

- **What a module past a limit with no remedy yet is answered with.** Recommended: the report of a compiler fault (`fault`, `curios/src/compile.rs`), which names the limit, the count and the function. Today it is a panic where the native validator knows the limit, and nothing where it does not.
- **Which closures share a table past the limit.** Recommended: the highest arities share one table of `funcref`, where the engine checks each call's signature, and every other arity keeps its own. Nothing changes for a program below the limit. The other way passes the arguments past some arity as one struct, so no closure has a higher arity; every call at such an arity then allocates.

## Stages

1. **Every limit is stated once, and every module is held to it.** `Envelope` (`curios-emit/src/spill.rs`), which holds three limits, holds each row of the table above, at the smaller of the two engines' figures. A pass over the finished module counts each and answers the first one passed. It runs inside `curios-emit`, so the native build, the page and `curios-js` all take it. *Check:* for each limit, under an `Envelope` of small figures as the spilling tests use, a module at the limit that passes and one past it that is refused by name. The program of 10,001 elements is refused for the browser until stage 3 mends it.
2. **Closures of any number of arities.** The tables past the limit become one, for the closures and for the heap's twins. *Check:* programs of 99, 100 and 101 arities run, called directly and through a heap.
3. **A literal of any length.** Past the limit the array is made by `array.new_default` and each element stored, as a vast number's limbs already are. *Check:* `curios-browser`'s suite compiles literals of 10,000 and 10,001 elements in Node, of constants and of computed values.

What is left to stage 1's report is a function's body, its locals held at once, and the data segments, one for each distinct `Bytes` constant. Building a function that large takes Binaryen longer than anyone would wait: [the findings](000-findings.md) hold a literal of 1,000 computed elements at half a minute. Once that is settled, the first two are weighed again. Constants could share one segment, each read at its offset, where a program comes near 100,000 of them.

## Not part of this

A float conversion that loses its count past 2³¹ bits is [a finding of its own](000-findings.md): a number the compiled program holds in too few bits, with no engine's limit involved.

## Verification and retirement

`curios-emit`'s suite, `curios`'s and `curios-browser`'s pass, and no program of `/std` or of `programs/` changes its module in stages 1 to 3. When the last stage lands, the README decision is restated to name every limit and what keeps each, and this file is deleted.
