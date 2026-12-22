# A row is linked at the types it states

**Adopted.** Every one of the host's 42 rows is linked typed (decided by the user on 2026-12-11), weighed by what that makes impossible first and by its time second (decided by the user on 2026-11-30): a row linked typed reaches its host in less time than one linked untyped, as every row is today, and where it crosses no array, a value of another Wasm type than its import's does not compile or does not link. Every call a program makes of its host, each print, read and reading of a clock, crosses the untyped link meanwhile. Every row is linked today by the one form that states an array exactly ([`curios-native`'s README](../../../curios-native/README.md#a-host-call-takes-the-memory-its-operands-and-its-reply-hold)); [A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) has the guest check no reply's value, and cast an array a typed row answers to the array it reads.

**Its next step is stage 1, a delivery.**

## What is wrong today

- **An operand is handed over untyped.** Every import is defined by `Linker::func_new` (`link`, `curios-native/src/engine.rs`), which hands each operand over as a `Val`, and an adapter reads each back by its place (`Lift`, `curios-native/src/lift.rs`), through closures whose types are erased (`Trampoline`, `Entered`).
- **A result is checked again as it returns.** Wasmtime holds every result to the import's type (`store_untyped_results`, its `func.rs`, 50.0.0), after the adapter wrote it from a value of the row's type. It is how Wasmtime keeps an untyped function safe, and none of the checks the decision rejects, which would be Curios's own.

## Known

- **What the typed form states.** `Linker::func_wrap` reads the import's type off the closure's own. A number and an `anyref` are stated exactly: the closure's types are the import's, nothing is read by position and nothing is checked again. An array is stated at the abstract type alone, less than the import says today, and an import links only to a function of the type the module declares of it, so the module declares that array abstract. One the guest hands over needs no cast there. One it is answered does, and that cast is a check of a reply, which the decision leaves the guest without. The unchecked form, `Linker::func_new_unchecked`, is `unsafe`.

- **What the typed form does not tell apart.** An import states a carrier, so a `Nat` and an `Int` are one type to it, as a `Bool` and a `Byte` are, and an array stated at the abstract type does not say which array it is.

- **Which rows those are.** Of the host's 42 rows, 18 cross no array, the lane every row that returns carries among what they cross, since its token is a handle or null ([`curios-abi`'s README](../../../curios-abi/README.md)). 16 take an array and answer none, and 8 answer one, 4 of them taking one too. A row of the 18 has its import declared today at the types the typed form would state, as the clock's is, `(func (param (ref null any) i32) (result i64 i64 (ref null any)))`, so typing it changes neither what `curios-emit` declares nor what a page's host is handed.

- **Not every answer is the host's.** A module's answer is linked untyped whatever the host's rows are, its signature being read where it is linked, so the untyped form stands whatever is chosen.

- **An array may yet be stated exactly.** Wasmtime 50.0.0 makes no typed function of a stated type. [`Func::wrap_with_type`](https://github.com/bytecodealliance/wasmtime/issues/9848), "to specify exact function type, rather than inferring it", is open and was last updated on 2025-03-03. Not known: whether it would state an array as the module declares it, and whether a result would be checked as it returns.

- **What linking and an array's type cost, in Wasmtime alone.** Timed by a module whose loop calls one import, linked by `Linker::func_new` or by `func_wrap`, over Wasmtime 50.0.0 with this tree's engine settings: 100,000 and 2,100,000 calls, interleaved, the least of 15 runs a size, the loop's own time taken off. Two runs agree within 2.5%, and the first reads, in nanoseconds a call:

  | What crosses | Untyped | Typed |
  | --- | --- | --- |
  | A number answered | 35.9 | 4.4 |
  | A byte string taken, its length read | 115.7 | 22.3 |
  | Eight bytes answered, the type and the allocator made each call | 467.3 | |
  | Eight bytes answered, the type kept | 255.8 | |
  | Eight bytes answered, the type and the allocator kept, as today | 197.6 | 70.3, the guest's cast included |

  It times no lane, no copy of the bytes taken and none of the host's work, so no part of it is subtracted from a call's time below.

- **What typing saves in a call.** Read from a prototype, over the tree this specification is filed in, of three rows linked by `func_wrap`: `clock_mono`, `handle_write` and `handle_read`. Each kept its spans, its lane's reading and its host's method; a byte string was declared `(ref array)` on the last two's imports, and the one a read answers was cast to `$bytes` in the guest. Five loops were compiled by `curios compile` with each compiler, each the program `loop_program` writes around its turn (`xbench/src/measurements/host_boundary.rs`): the bench's four `process` loops, and one that reads eight bytes of standard input, `Try/run(Io/read(Proc/stdin, 8))`. Both compilers' loops ended alike at no turns and at a thousand, and a program that echoes what it reads wrote the same bytes under both. Each loop was run as a process of its own, with an empty environment, its output to nothing, the read's input `/dev/zero` and the others' nothing, at 100,000 and at 1,100,000 turns, over 15 rounds. Both compilers' runs stood side by side at each size, the first to go alternating by round and by loop. A turn's time is the larger run less the smaller over the million turns between, and what is saved is each round's own pair subtracted. The machine was left quiet, its load over a minute 0.76 before and 1.05 after. In nanoseconds a turn, the median of the rounds and their span:

  | Loop | Untyped | Typed | Saved |
  | --- | --- | --- | --- |
  | Calls nothing | 20.3 [19.8, 24.0] | 20.4 [19.2, 22.0] | -0.1 [-1.5, 4.8] |
  | Reads the monotonic clock | 185.1 [179.9, 195.9] | 92.9 [92.0, 97.2] | 90.7 [85.1, 101.8] |
  | Writes no bytes | 393.4 [386.8, 412.7] | 199.3 [195.0, 215.9] | 194.0 [172.7, 208.9] |
  | Prints `line\n` | 1,695.8 [1,679.0, 1,734.3] | 1,474.3 [1,425.5, 1,534.4] | 232.1 [188.7, 268.9] |
  | Reads eight bytes | 1,785.5 [1,740.2, 1,835.3] | 1,424.1 [1,405.7, 1,506.7] | 363.6 [296.4, 411.2] |

  What is saved is about half of a clock reading's turn and of an empty write's, 14% of a printed line's and 20% of an eight-byte read's.

  The prototype's three rows are written by hand and reach the host with neither of the type-erased closures an untyped call goes through (`Trampoline`, `Entered`), so what it saves is that whole path's and not the typed form's alone. It was read on the native host alone.

## Peers

- **Wasmtime** calls `Func::wrap` the more performant form, since it can optimize a signature it knows, and gives no figure ([`Func`](https://docs.wasmtime.dev/api/wasmtime/struct.Func.html)).

## Decided

- **Every row is typed**, by `Linker::func_wrap`: the 18 that cross no array, each stated exactly; the 16 that take an array and answer none, their imports declaring the array at the abstract type, less than today's state; and the 8 that answer one, the guest casting what it is answered to the array it reads. Since the emitter types an import by its wire types alone (`Table::wire_type`), and nothing in the program says who answers it, every foreign import is declared so, a package's row a plugin answers and a test program's `report` among them, and `sys/panic` is declared and linked at the type its operand's array is.
- **The untyped form stands beside it** for a module's answers, whose signature is read where it is linked, whatever a host's rows are.
- **The browser's host is handed the same imports**, one module serving both targets: a row typed with an array changes what its import declares in both.
- **No row waits** for a typed function that states an array exactly ([`Func::wrap_with_type`](https://github.com/bytecodealliance/wasmtime/issues/9848)); where Wasmtime gives one, the imports may state their arrays exactly again.

## Stages

1. **The rows that cross no array.** The 18 are linked by `func_wrap`, their imports and the browser's unchanged. Check: `curios-native`'s and `curios`'s suites, and the bench's `host_boundary` loops compiled and run under both forms, each loop writing the same under both and the typed form's clock turn below the untyped's.
2. **The rows that take an array and answer none.** The 16 are linked typed, their imports, and every foreign import that takes an array, declaring it abstract in `curios-emit` and in the browser harness, and `sys/panic` declared and linked alike in both. Check: as stage 1's, with `curios-emit`'s and `curios-browser`'s suites, and the typed form's empty-write turn below the untyped's.
3. **The rows that answer an array.** The 8 are linked typed, the guest casting each array it is answered, and the decision's sentence on the cast is the rule the emitter writes. Check: as stage 2's, and the typed form's eight-byte read below the untyped's.

## Retirement

`curios-native`'s decision [A host call takes the memory its operands and its reply hold](../../../curios-native/README.md#a-host-call-takes-the-memory-its-operands-and-its-reply-hold) states that the host's rows are linked by `Linker::func_wrap` and a module's answer by `Linker::func_new`, with *Decided*'s reasons, from stage 1 on; [A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) states the cast already, which stage 3 makes true of the emitter. Once stage 3 lands, the specification is deleted.
