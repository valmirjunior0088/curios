# An emitted module keeps to the limits its engines state

A program every stage accepts may be emitted as a module an engine refuses. One with closures of 100 arities does, and one of 100,000 distinct texts would. These modules are valid WebAssembly: what they pass is a size limit, which each engine states for itself. Every limit is stated once and each module is held to it; this specification emits within them.

**Its next step is a delivery, stage 6.**

## The rule

- **One envelope.** Each limit is the smallest figure any engine states (`Envelope`, `curios-wasm/src/envelope.rs`). Every target gets the same module, and nothing asks which engine will run it. Where the engines cannot all be met within reason, Wasmtime is.
- **A program is accepted whatever its size.** What grows with the program is emitted in a form that stays inside the envelope. [A shape past the engine's limits spills into a trailing struct](../../../curios-emit/README.md#a-shape-past-the-engines-limits-spills-into-a-trailing-struct) already decides it for structs and signatures, and rejects refusing a program for its width.
- **The encoder holds it.** A module past a limit is the compiler's fault, never the program's, reported with the limit, the count and the function.

## What is wrong today

- **Tables.** With closures of 99 arities, each called through a value the command line decides, a program runs. With 100, it is a compiler fault: "the module has 101 tables, where an engine takes at most 100". The emitter declares a table for each closure arity (`emit_clsr_tables`, `curios-emit/src/module_emitter.rs`) and another for each arity a heap calls at (`emit_heap_tables`).
- **Data segments.** There is one for each distinct text, `Bytes` and wide number: a list of 10,000 texts is emitted with 10,024, of the 100,000 an engine takes.

The encoder holds every module to the limits ([The encoder holds a module to every engine's limits](../../../curios-wasm/README.md#the-encoder-holds-a-module-to-every-engines-limits)), so a program past one is refused as a compiler fault until its stage lands.

## Stages

6. **One data segment for all constants.** Each text, `Bytes` and wide number is read at its offset into one segment. *Check:* a program of several constants emits one segment for them, and each reads back whole.
7. **Tables past the limit are shared.** A pass over the finished module (`curios-emit/src/fit.rs`, which splits a long jump table already) lays the tables of the widest signatures end to end in one table of `funcref`, where the engine checks each call's signature, and adds each one's base to the calls through it. Every other arity keeps its own. *Check:* programs of 99, 100 and 101 arities run, called directly and from a recursion that has moved to the heap.

A function's body, its locals held at once and its globals are left to the encoder's report. A literal of 500,000 constants is inside all three.

## Peers

- **Dart** met the literal's limit the same way, as a page that failed to load: an `array.new_fixed` of 10,890 elements, "maximum is 10000" ([dart-lang/sdk#55396](https://github.com/dart-lang/sdk/issues/55396)). Its fix makes a larger array by `array.new` or `array.new_default` ([c7834b6](https://dart.googlesource.com/sdk/+/c7834b676494a212e076da3fe39de38d663cbe5d)). Adopted, at every length rather than past the limit.
- **LLVM** without optimization passes the limit on locals for some functions of a Rust library, and the user meets it in the engine ([llvm-bugs](https://www.mail-archive.com/llvm-bugs@lists.llvm.org/msg95461.html)). To avoid: a limit that only the engine states.
- **Firefox's baseline compiler** gives each local a slot of its frame whether or not it is live, and its authors leave it to toolchains to keep locals down ([bug 1409124](https://bugzilla.mozilla.org/show_bug.cgi?id=1409124)). Adopted: an arm's constants are bound in its arm.
- **SpiderMonkey** lowered its limit on `br_table` to V8's ([bug 1971581](https://bugzilla.mozilla.org/show_bug.cgi?id=1971581)): a limit no standard states is one all the same.

## Not part of this

A float conversion that loses its count past 2³¹ bits is [a finding of its own](000-findings.md): a number the compiled program holds in too few bits, with no engine's limit involved.

## Verification and retirement

`curios-wasm`'s, `curios-emit`'s, `curios`'s, `curios-prelude`'s and `curios-browser`'s suites pass. The programs of the table above run at and past each limit, their native answers alike and their pages' modules compiled in Node. When the last stage lands, the README decision on spilling is restated as the rule above, naming what keeps each limit, and this file is deleted.
