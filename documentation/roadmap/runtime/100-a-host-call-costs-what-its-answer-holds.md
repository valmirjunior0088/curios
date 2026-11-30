# A host call costs what its answer holds

A program that prints a line, reads a chunk or asks a clock crosses to its host. Adopted: a call takes the memory its operands and its reply hold, and nothing else that grows with either or is made again on every call, so a program made of small calls is not slower for where its host stands, and a large answer takes no multiple of its size. Each part below has one fix, taken in the order of the stages, save how a row is linked, which stage 7 decides by a reading.

**Its next step is stage 1, a ready delivery.**

## What is wrong today

Counted at `eca9bb1ea`, over the real host, by the recorder's counters of bytes and allocations at the two ends of each `host::` slice of a program run under `curios --profile`. The counts repeat.

- **A reply of byte strings takes 24 bytes of host memory a byte.** `Vec<Vec<u8>>`'s `Lower` (`curios-native/src/lower.rs`) makes every byte of each string a `Val` of 24 bytes before the guest's array is made. `Proc/args`, given one argument of 1,000, 10,000 and 100,000 bytes, takes 28,564, 244,564 and 2,404,564 bytes in `host::lower`. `dir_list`, `dns_lookup` and `serial_list` are lowered by it too. A single byte string is copied whole, and so is each one read in (`bytes_of`, `curios-native/src/lift.rs`).
- **A reply that holds an array makes the array's type and its allocator again.** `i8_array_type` is `ArrayType::new`, which registers the type again under the write lock of the engine's registry (`RegisteredType::new`, Wasmtime's `type_registry.rs`), and `ArrayRefPre::new` follows it. A read of eight bytes allocates five times in `host::lower`: the list its reply is encoded to, and four that, read from that code and not profiled, are the type's registration.
- **A handle is encoded to be recognized and copied to be looked up.** `Handle::from_bytes` encodes the standard streams' tokens to compare with, and `Handle::bytes` copies its own (`curios-abi/src/host/types.rs`), which every lookup in the host's tables asks of it (`curios-native/src/table.rs`, `os_host.rs`). A `print` allocates four times in `host::lift`, the text being the only one it needs.
- **A write is filed before it is handed on, and one descriptor is waited on as many are.** `handle_write` files its bytes in `outbound`, and `handed_on` takes them out and files them again where some are left. `writable_now` asks of one descriptor through `ready`, which makes the lists a wait on many needs (`os_host.rs`). `host::answer` allocates five times for a `print` to a file and seven to a pipe, more than its lift or its lowering.
- **A reply is encoded to a list before it is written** (`curios-abi/src/host/crossing.rs`): the one allocation of a clock's reading, of 128 bytes.
- **A list of numbers is made of `Val`s as well**, 24 bytes for a number of eight (`lower_scalars`, `lift_scalars`). No row of the host's takes or answers one; a package's `foreign` row may.
- **Nothing reads a call with nothing recording, or over the real host.** `host_boundary_measurements` runs the scripted host under the recorder, four spans a call: its record `01`, at `ecde5d0a8`, reads 200,000 prints at 940 ms [915, 1006], 4.7 µs each. Timed at `eca9bb1ea` with nothing recording, over the real host, output to `/dev/null`, on an idle machine, each loop built as an executable, run at 100,000 and 1,100,000 turns, the programs interleaved, the least of 15 runs a size and the difference over the turns between: a turn takes 19.5 ns where it calls nothing, 282 where it reads the monotonic clock, 725 where it writes no bytes and 2,129 where it prints `line\n`, 714 of them in the system. The middle run of the larger size was 1 to 3% above its least.

## Known

- **A write keeps one copy of its text.** Operands arrive owned, and the host keeps no reference to guest memory across a call ([A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md)).
- **A write to a standard stream asks first whether it would wait**, since the stream's flags are the process's and are never changed ([The native host never waits on a peer](../../../curios-native/README.md#the-native-host-never-waits-on-a-peer)). What asks it may be made cheaper and never left out, and it keeps `ready`'s order: a FIFO by `select`, and any other descriptor by `poll`, then `select` where the poll answers that it cannot watch it.
- **What linking and an array's type cost, in Wasmtime alone.** Timed by a module whose loop calls one import, linked by `Linker::func_new` or by `func_wrap`, over Wasmtime 50.0.0 with this tree's engine settings: 100,000 and 2,100,000 calls, interleaved, the least of 15 runs a size, the loop's own time taken off. Two runs agree within 2.5%, and the first reads, in nanoseconds a call:

  | What crosses | Untyped | Typed |
  | --- | --- | --- |
  | A number answered | 35.9 | 4.4 |
  | A byte string taken, its length read | 115.7 | 22.3 |
  | Eight bytes answered, the type and the allocator made each call, as today | 467.3 | |
  | Eight bytes answered, the type kept | 255.8 | |
  | Eight bytes answered, the type and the allocator kept | 197.6 | 70.3, the guest's cast included |

  It times no lane, no copy of the bytes taken and none of the host's work, so no part of it is subtracted from a call's time above.
- **What a typed row changes.** Wasmtime's typed form states an array at the abstract type, and an import links only to a function of the type the module declares of it. A row with an array typed that way has the module declare its arrays abstract and cast each one answered, which changes what `curios-emit` declares and what the browser's host is handed. The unchecked form, `Linker::func_new_unchecked`, is `unsafe`.
- **Wasmtime has a bulk copy for arrays of bytes alone**, `new_from_i8_slice` and `copy_to_i8_slice`, so a list of numbers is made and read an element at a time.

## Peers

- **Wasmtime** calls `Func::wrap` the more performant form, since it can optimize a signature it knows, and gives no figure ([`Func`](https://docs.wasmtime.dev/api/wasmtime/struct.Func.html)). Its component lowering writes a list of integers in one loop that "LLVM should pretty easily transform" into "a memcpy on little-endian platforms" (`component/func/typed.rs`, 50.0.0). Adopted: a byte string is copied whole wherever it stands. Stage 7 weighs the typed form.
- **Deno**'s `op2` takes a resource's id as a small integer, `#[smi] ResourceId`, and a buffer borrowed, which "JS may modify" while the op holds it "if V8 is called re-entrantly", or copied, "Safe, but forces a copy" ([`op2`](https://docs.rs/deno_ops/0.118.0/deno_ops/attr.op2.html)). Neither form is adopted: an operand stays the host's own, as *Known* says, and a handle its token's bytes, as *Settled* does.
- **Go** writes first and waits only once the write answers `EAGAIN` ([`fd_unix.go`](https://go.dev/src/internal/poll/fd_unix.go)), on descriptors it can wait on. Not adopted for a standard stream, whose flags are the process's.

## Settled

- **A handle stays its token's bytes.** Its counter never wraps, so no token is used twice, and the empty token is no handle. A number would cross about 80 ns sooner in the table above, untyped, beside the 705 ns a write of no bytes takes over a turn that calls nothing and the 2,110 ns a `print` does. It would change the wire type through `curios-abi`, `curios-core`, `curios-cps`, `curios-emit` and both hosts, and lending the token takes away its copies and changes no wire.

## Open

- How the bench counts what the real host's answer allocates, which it reads today over the scripted host alone.
- Whether a list of numbers is filled and read an element at a time with no list of `Val`s, which spares the host's memory and asks Wasmtime once an element.
- Whether a typed row pays, and by which design: stage 7.

## Stages

1. **A call is read with nothing recording, over the real host.** `host_boundary_measurements` reads the four loops above, at the two sizes, each a program run as a process of its own, with their counts and those of an eight-byte read and of `Proc/args` at two lengths, as the first *Open* settles. Check: a record filed before stage 2, its counts the same in every group.
2. **A list of byte strings is copied a string at a time.** Each string by `new_from_i8_slice`, and a list of numbers as *Open* settles. Check: `Proc/args`' `host::lower` takes the same bytes with one argument of 1,000 bytes and of 100,000; mutation-checked.
3. **An array's type and its allocator are made once.** The types where the engine is, the allocators where the store is. Check: an eight-byte read's `host::lower` allocates once, for the list stage 6 removes.
4. **A handle lends its token.** `Handle::bytes` lends, the standard streams' tokens are constants, and the tables look up what is lent. Check: a `print`'s `host::lift` allocates for its text alone, and looking a handle up allocates nothing.
5. **A write files only what is left.** A write with nothing held before it is handed on first, what is left of it filed, and one descriptor's readiness is asked with no list, in the order *Known* states. Check: a `print`'s `host::answer` allocates nothing, to a file and to a pipe that takes it whole; a write taken in part is still handed on in order, and one that fails is still answered once, each mutation-checked; and the check workflow's macOS job passes, which runs `ready`'s order where it matters.
6. **A reply is written as it is encoded**, with no list between. Check: a clock's reading allocates nothing.
7. **Whether a row is typed.** A typed row prototyped in a scratch copy of the tree, by the cast, its time read by stage 1's loops beside the tree as it then stands, the two interleaved. It ends with the design chosen, with the stages it takes, or with untyped rows kept and the reading as the reason.

## Verification and retirement

A record of `host_boundary_measurements` is taken before stage 2 and after stage 6, and one after each stage between whose check reads it. The specification is retired with `curios-native`'s README stating what a call allocates, where an array's type and allocator are kept and how a row is linked, and its reason, and with `curios-abi`'s stating how a handle lends its token.
