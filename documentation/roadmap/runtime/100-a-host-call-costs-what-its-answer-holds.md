# A host call costs what its answer holds

A program that prints a line, reads a chunk or asks a clock crosses to its host, and the crossing is most of what such a call costs: adopted, so that a program made of small calls is not slower for where its host stands. What a crossing spends is three things, and each is taken the one way it can be: the adapter's own work a call, which is counted; Wasmtime's untyped entry, which a prototype reads; and the recorder's spans, which are no cost of a run nothing records.

## What is wrong today

- Under the recorder, `host_boundary_measurements`' record `01`, at `ecde5d0a8` (`xbench/records/host_boundary_measurements/01.toml`; `xbench/src/measurements/host_boundary.rs`), reads 200,000 `print("line\n")` over the scripted host at 940 ms [915, 1006], where the same loop over `Io/pure` runs in 4.6 ms [4.4, 4.8]. The calls' `host::call` reads 721 ms [696, 773], its `host::lift` 143 ms [137, 155], its `host::answer` 87 ms [82, 92] and its `host::lower` 86 ms [85, 101].
- The adapter allocates five times a call for that row, `handle_write`: 800,000 allocations in `host::lift` and 200,000 in `host::lower` over the 200,000 calls, where the host's answer makes 18 in all.
- A reply's array is allocated under a type looked up in the engine's registry and an allocator made for it on every call (`i8_array_type`, `ArrayRefPre::new`, `curios-native/src/lower.rs`), and a list of scalars is read an element a dynamic value (`lift_scalars`, `curios-native/src/lift.rs`).
- `curios-native` links each row with `func_new` (`link`, `curios-native/src/engine.rs`), Wasmtime's untyped form, which builds a dynamic value of each parameter and checks each result's type (`load_untyped_params`, `store_untyped_results`). The `host::call` span opens inside the closure that form enters, so what the form itself costs is no part of the 721 ms: it lies in the 219 ms of the run outside the span, beside the guest's own loop and one span's recording a call.
- Every figure above is read under the recorder, four spans a call, 800,000 in the run, and what recording them costs is not told from what they time.

## Known

- Wasmtime's typed form roots each reference as its untyped form does (`WasmTy for Rooted<ArrayRef>`), so a typed row saves the dynamic value of each parameter and the check of each result, and no rooting.
- Its typed form states an array at the abstract type, `(ref array)` (`WasmTy::valtype`), and an import is linked to a function of the type the module declares of it, which a function over the abstract array is not where the module declares a concrete one. So a row typed that way links only where the module declares its arrays abstract and casts each result.
- Its unchecked form (`Linker::func_new_unchecked`) is `unsafe`, which the tree takes only by a design that names it before any code, beside the type that could carry the obligation instead.

## Open

- Which of the adapter's five allocations a call the operands and the reply hold: the copies of the handle's token and of the bytes are operands, and the other three are not attributed.
- What a typed row saves, read with nothing recording, and by which design: the module declaring a row's arrays at the abstract type and casting each result, which changes what `curios-emit` declares of every import and what the browser's host is handed, or the host taking the `unsafe` door.

## Stages

1. **The adapter's own work, by count.** The array types a reply is allocated under and their allocators are the run's, made once where the engine is, and each allocation of a lift and of a lowering is attributed, the ones the operands and the reply do not hold removed. Check: `host_boundary_measurements` reads `print_loop/host::lift/allocations` and `print_loop/host::lower/allocations` at what the operands and the reply hold, counts that repeat.
2. **What the crossing costs with nothing recording.** `host_boundary_measurements` reads the print loop and the pure loop once more outside any span, their difference a call being the crossing's and the host's, taken on a quiet machine. It ends with what is left of a call after stage 1, and with the next stage dropped where that is within the span of the reading.
3. **The prototype of a typed row.** A row typed where the module is linked, by the cast, in a scratch copy of the tree, read by stage 2's figure beside the tree as it stands, the two interleaved. It ends with the design chosen between the two, or with nothing more to deliver.

## Verification and retirement

Each stage is held by `host_boundary_measurements`' record, the counts of stage 1 and the unrecorded figure of stage 2. The specification is retired with `curios-native`'s README stating what a call allocates and how a row is linked.
