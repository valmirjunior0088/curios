# A row is linked at the types it states

**Adopted.** Each of the host's 19 rows no array crosses is linked by a typed function (decided by the user on 2026-12-11 for every row, and on 2026-12-26 for these, the rest waiting): a value of another Wasm type than its import's does not compile or does not link, and a call reaches its host in fewer instructions than one linked untyped. Every reading of a clock, sleep, wait on a handle, handle closed and random word crosses the untyped link meanwhile, as every row does.

**What changed since it was filed.** It had every row typed at once, on the ground that no typed function that states an array exactly was in sight: every import an array crosses would declare it at the abstract type, and the guest would cast what it is answered. One is in sight now. `Linker::func_wrap_with_type` takes the import's own type ([#15757](https://github.com/bytecodealliance/wasmtime/pull/15757), merged on 2026-12-21 for Wasmtime 53.0.0, due about 2027-01-20). Loosening the imports for the weeks between changes the emitter, the browser's harness and what a page's host is handed, and that release undoes it. So the 24 rows an array crosses wait for it with their imports as they are, and the engine moves to its newest release first.

**Its next step is stage 1, a delivery.**

## What is wrong today

- **The engine's release has ended.** `Cargo.lock` holds Wasmtime 50.0.0, whose last patch was 50.0.5 on 2026-12-17; 52.0.1 is supported to about 2027-02-20.
- **An operand is handed over untyped.** Every import is defined by `Linker::func_new` (`link`, `curios-native/src/engine.rs`), which hands each operand over as a `Val`, and an adapter reads each back by its place (`Lift`, `curios-native/src/lift.rs`), through closures whose types are erased (`Trampoline`, `Entered`).
- **A result is checked again as it returns.** Wasmtime holds every result to the import's type (`store_untyped_results`), after the adapter wrote it from a value of the row's type.
- **A reply can name more values than its row's type, and only a panic says so.** A payload hands its values out one at a time through a callback (`WirePayload`, `WireReply`, `curios-abi/src/host/crossing.rs`), and the runtime counts them as it writes them (`Replied`, `curios-native/src/lower.rs`).

## Decided

- **The engine moves first, by itself**, to 52.0.1, both of the workspace's rows for it at once.
- **A reply is the values its type names**: a tuple of the row's own types, one for each result, which the runtime writes and nothing counts.
- **One form a row, chosen by its types where the runtime is compiled**: `Linker::func_wrap` where no array crosses it, `Linker::func_new` where one does. An embedder's answer is chosen for alike. A module's answer, whose signature is read where it is linked, is untyped whatever its row.
- **No import changes**, in the guest or in the browser, and the guest casts nothing.
- **No `unsafe`** is added.

## Stages

1. **The engine is Wasmtime 52.0.1.** An array's element, and a reference cast to an array, come back unrooted there, and each is rooted where it is read. Check: `curios-native`'s, `curios-cranelift`'s and `curios`'s suites, and a program filed by a compiler over 50.0.0 compiled again and not run.
2. **A reply is the values its type names.** `WireValue`, the callback and the panic go. Check: `curios-abi`'s and `curios-native`'s suites.
3. **A row no array crosses is linked typed.** Check: a test that holds each of the host's rows, as linked, to the type its import states; each of `host_boundary`'s loops writing the same under both forms; and a clock reading's turn taking fewer instructions than the untyped form's.

## Retirement

`curios-native`'s [A host call takes the memory its operands and its reply hold](../../../curios-native/README.md#a-host-call-takes-the-memory-its-operands-and-its-reply-hold) states which form links which row and why, and [A value crosses in the raw form its wire type's carrier has](../../../curios-native/README.md#a-value-crosses-in-the-raw-form-its-wire-types-carrier-has) that each carrier has one Wasm value beside its raw form. [A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) loses the cast of an answered array, which no code writes. The 24 rows go to this area's findings as a blocked entry naming 53.0.0. Once stage 3 lands, the specification is deleted.
