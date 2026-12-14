# An emitted module keeps to the limits its engines state

A program every stage accepts may be emitted as a module an engine refuses. One with closures of 100 arities crashes the compiler. One with a list or `Bytes` literal of 10,001 elements, or a `match` of 65,521 arms, makes a module browsers refuse, and the compiler does not say so. These modules are valid WebAssembly: what they pass is a size limit, which each engine states for itself. This specification states every limit once, emits within them, and holds each module to them.

**Its next step is a delivery, stage 1.**

## The rule

- **One envelope.** Each limit is the smallest figure any engine states. Every target gets the same module, and nothing asks which engine will run it. Where the engines cannot all be met within reason, Wasmtime is.
- **A program is accepted whatever its size.** What grows with the program is emitted in a form that stays inside the envelope. [A shape past the engine's limits spills into a trailing struct](../../../curios-emit/README.md#a-shape-past-the-engines-limits-spills-into-a-trailing-struct) already decides it for structs and signatures, and rejects refusing a program for its width.
- **The encoder holds it.** A module past a limit is the compiler's fault, never the program's, reported with the limit, the count and the function.

## What is wrong today

Shown at `8c692bedc`, each beside the size just under it, which runs.

| Program | Outcome |
| --- | --- |
| Closures of 100 arities, each called through a value the command line decides | `curios run` panics at `curios/src/compile.rs:34`: "`into_wasm` emitted a module that does not validate: tables count exceeds limit of 100" |
| A list of 10,001 constants | it runs natively; `curios compile --target browser` writes its page, and `WebAssembly.compile` refuses the module in Node 26: "Requested length 10001 for array.new_fixed too large, maximum is 10000" |
| A `Bytes` literal of 10,001 computed bytes | the same |
| A `match` of 65,520 arms, each a constant | the encoder overflows its stack; with more stack, "too many locals" |
| A `match` of 65,521 arms, those constants moved into their arms by a prototype | the compiler's validation passes it; V8 refuses it: "invalid table count (> max br_table size)" |

- **Tables.** The emitter declares a table for each closure arity (`emit_clsr_tables`, `curios-emit/src/module_emitter.rs`) and another for each arity a heap calls at (`emit_heap_tables`).
- **Literals.** A list is one `array.new_fixed` over all its elements (`curios-emit/src/expr_emitter.rs`), and so is a `Bytes` literal with a computed element (`BytesChunk`, `curios-emit/src/code_emitter.rs`).
- **Arms.** The constants every arm passes on are bound in the block before the branch, a local each (`terminator`, `curios-emit/src/machine/structurize.rs`), so all of them are held at once across it.
- **Jump tables.** A `br_table` has an entry for each arm (`match_instrs`, `curios-emit/src/context.rs`) or for each member of an irreducible loop (`emit_dispatch`, `curios-emit/src/expr_emitter.rs`).
- **Data segments.** There is one for each distinct text, `Bytes` and wide number.
- **The check.** Wasmtime's validator is the only one (`validate`, `curios/src/compile.rs`). It states no limit for `array.new_fixed` and none of use for `br_table`, and the compiler that runs in a page, `curios-js`, runs no check at all.

The shapes that pass a limit are slow well below it, since Binaryen's passes pay for what is held at once. Its span took 26.8 s over a literal of 1,000 computed elements, and 20.2 s over a `match` of 2,000 constant arms.

## The envelope

Four sources state limits: the [WebAssembly JavaScript interface](https://webassembly.github.io/spec/js-api/index.html#limits), V8 (`src/wasm/wasm-limits.h`), SpiderMonkey (`js/src/wasm/WasmConstants.h`) and JavaScriptCore (`wasm/WasmLimits.h`). Wasmtime's are its validator's, `wasmparser` 0.261.0's `src/limits.rs`.

| What is counted | Limit | Stated by |
| --- | --- | --- |
| A struct's fields | 10,000 | all |
| `array.new_fixed`'s operands | 10,000 | all but Wasmtime |
| A function's parameters, and its results | 1,000 | all |
| A function's locals, its parameters among them | 50,000 | all |
| A function's body | 7,654,321 bytes | all |
| `br_table`'s entries | 65,520 | V8 and SpiderMonkey |
| Tables | 100 | Wasmtime |
| Memories | 100 | Wasmtime, SpiderMonkey and JavaScriptCore |
| Data segments | 100,000 | all |
| Element segments | 100,000 | Wasmtime |
| An import's or an export's name | 100,000 bytes | Wasmtime |
| A table's slots, and a segment's entries | 10,000,000 | all |
| Types, functions, globals, imports and exports, each | 1,000,000 | all |
| The depth of a type's supertypes | 63 | all |
| The module | 1 GiB | all |

SpiderMonkey also refuses a function whose frame passes 512 KiB. A frame is that engine's own layout, so no count of the compiler's answers for it, and it is not held.

## Stages

1. **The encoder takes its own stack.** `write_instr` (`curios-wasm/src/writer.rs`) recurses inside `recurse`, and the encoder's entry takes a segment, as [Depth is bought with stack](../../design/compilation/depth-is-bought-with-stack-not-with-hand-rolled-frames.md) has it. *Check:* a module of 80,000 nested blocks encodes on a test thread.
2. **One envelope, held by the encoder.** `Envelope` (`curios-emit/src/spill.rs`), which holds three limits, moves to `curios-wasm` and holds each row of the table. `to_bytes` answers the bytes or the first limit passed, and the native build, the page and the playground each report it as a compiler fault. Wasmtime's validation stays, for typing. *Check:* for each row, under an envelope of small figures, a module at the limit encodes and one past it is refused by name.
3. **An arm's constants are bound in its arm.** A branch's edge that passes constants gets a block of its own, which binds them. *Check:* a `match` holds as many locals at 400 arms as at 10, and answers alike.
4. **A long jump table is split.** A pass over the finished module turns a `br_table` past the limit into a comparison and two tables. *Check:* under a small envelope, every case and the default are reached; 65,521 arms compile in Node.
5. **A literal is stored an element at a time.** The array is made by `array.new_default` and each element stored, at every length, so one form is emitted and every program tests it. *Check:* `curios-browser`'s suite compiles literals of 10,000 and 10,001 elements in Node: constants, computed values and `Bytes`.
6. **One data segment for all constants.** Each text, `Bytes` and wide number is read at its offset into one segment. *Check:* a program of several constants emits one segment for them, and each reads back whole.
7. **Tables past the limit are shared.** The pass of stage 4 lays the tables of the widest signatures end to end in one table of `funcref`, where the engine checks each call's signature, and adds each one's base to the calls through it. Every other arity keeps its own. *Check:* programs of 99, 100 and 101 arities run, called directly and from a recursion that has moved to the heap.

A function's body, its locals held at once and its globals are left to stage 2's report. A literal of 500,000 constants is inside all three.

## Peers

- **Dart** met the literal's limit the same way, as a page that failed to load: an `array.new_fixed` of 10,890 elements, "maximum is 10000" ([dart-lang/sdk#55396](https://github.com/dart-lang/sdk/issues/55396)). Its fix makes a larger array by `array.new` or `array.new_default` ([c7834b6](https://dart.googlesource.com/sdk/+/c7834b676494a212e076da3fe39de38d663cbe5d)). Adopted, at every length rather than past the limit.
- **LLVM** without optimization passes the limit on locals for some functions of a Rust library, and the user meets it in the engine ([llvm-bugs](https://www.mail-archive.com/llvm-bugs@lists.llvm.org/msg95461.html)). To avoid: a limit that only the engine states.
- **Firefox's baseline compiler** gives each local a slot of its frame whether or not it is live, and its authors leave it to toolchains to keep locals down ([bug 1409124](https://bugzilla.mozilla.org/show_bug.cgi?id=1409124)). Stage 3 does.
- **SpiderMonkey** lowered its limit on `br_table` to V8's ([bug 1971581](https://bugzilla.mozilla.org/show_bug.cgi?id=1971581)): a limit no standard states is one all the same.

## Not part of this

A float conversion that loses its count past 2³¹ bits is [a finding of its own](000-findings.md): a number the compiled program holds in too few bits, with no engine's limit involved.

## Verification and retirement

`curios-wasm`'s, `curios-emit`'s, `curios`'s, `curios-prelude`'s and `curios-browser`'s suites pass. The programs of the table above run at and past each limit, their native answers alike and their pages' modules compiled in Node. When the last stage lands, the README decision on spilling is restated as the rule above, naming what keeps each limit, and this file is deleted.
