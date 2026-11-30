# A host call costs what its answer holds

A program that prints a line, reads a chunk or asks a clock crosses to its host. Adopted: a call takes the memory its operands and its reply hold, and nothing else that grows with either or is made again on every call, so a program made of small calls is not slower for where its host stands, and a large answer takes no multiple of its size. Each part below has one fix, taken in the order of the stages, save how a row is linked, which stage 8 reads and a specification of its own decides.

**Its next step is stage 6, a ready delivery.**

## What is wrong today

Read from record `02` of `host_boundary_measurements`, taken at `0a21235b9` over the real host: its `counted` figures are what a thousand turns of a loop allocate in each part of a host call, by the recorder's counters at the two ends of each `host::` span of a program run under `curios --profile`, and every one is alike in each of its groups.

- **A write is filed before it is handed on, and one descriptor is waited on as many are.** `handle_write` takes its bytes into what its resource holds of its writes (`taken_in`), and hands them on from there (`Held::handed_on`). `writable_now` asks of one descriptor through `ready`, which makes the lists a wait on many needs (`os_host.rs`). `host::answer` allocates five times for a `print` to a file and seven to a pipe in that record (`counted/print_file`, `counted/print_pipe`), and two and four in a group taken with handles as references and not filed, more than its lift, which allocates for the text alone.
- **A reply is encoded to a list before it is written** (`curios-abi/src/host/crossing.rs`): the one allocation of a clock's reading, of 128 bytes (`counted/clock`), and both of an eight-byte read's in record `04`, taken at `a685bcff7`, of 128 bytes together (`counted/read`): the list is made with room for the status, 32 bytes, and its payload grows it by 96 (`with_payload`), read from that code and not profiled.

## Known

- **What a turn takes with nothing recording.** Record `02` runs each loop as a process of its own over the real host, its output to nothing, and reads what a million turns take, the median of its five groups and their span, in nanoseconds a turn: 20.2 [20.1, 20.4] where a turn calls nothing, 283 [282, 286] where it reads the monotonic clock, 732 [724, 740] where it writes no bytes and 2,136 [2,124, 2,153] where it prints `line\n` (`process/<loop>/between`).

- **A write keeps one copy of its text.** Operands arrive owned, and the host keeps no reference to guest memory across a call ([A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md)).

- **A write to a standard stream asks first whether it would wait**, since the stream's flags are the process's and are never changed ([The native host never waits on a peer](../../../curios-native/README.md#the-native-host-never-waits-on-a-peer)). What asks it may be made cheaper and never left out, and it keeps `ready`'s order: a FIFO by `select`, and any other descriptor by `poll`, then `select` where the poll answers that it cannot watch it.

- **What linking and an array's type cost, in Wasmtime alone.** Timed by a module whose loop calls one import, linked by `Linker::func_new` or by `func_wrap`, over Wasmtime 50.0.0 with this tree's engine settings: 100,000 and 2,100,000 calls, interleaved, the least of 15 runs a size, the loop's own time taken off. Two runs agree within 2.5%, and the first reads, in nanoseconds a call:

  | What crosses | Untyped | Typed |
  | --- | --- | --- |
  | A number answered | 35.9 | 4.4 |
  | A byte string taken, its length read | 115.7 | 22.3 |
  | Eight bytes answered, the type and the allocator made each call | 467.3 | |
  | Eight bytes answered, the type kept | 255.8 | |
  | Eight bytes answered, the type and the allocator kept, as today | 197.6 | 70.3, the guest's cast included |

  It times no lane, no copy of the bytes taken and none of the host's work, so no part of it is subtracted from a call's time above.

- **What a typed row changes.** Wasmtime's typed form states an array at the abstract type, and an import links only to a function of the type the module declares of it. A row with an array typed that way has the module declare its arrays abstract and cast each one answered, which changes what `curios-emit` declares and what the browser's host is handed. The unchecked form, `Linker::func_new_unchecked`, is `unsafe`.

- **What a typed row makes impossible.** The untyped form hands each operand over as a `Val`, which an adapter reads back by its position, and checks every result against the row again as it returns (`store_untyped_results`, Wasmtime's `func.rs`), where [the decision](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md) holds a reply to its row by construction and has nothing examine it again. The typed form states a number and an `anyref` exactly: there the closure's types are the import's, nothing is read by position and nothing is checked again. It states an array at the abstract type alone, less than the import says today, and the cast it asks of the guest is a check of a reply there, which the same decision leaves the guest without. A module's answer is linked untyped whatever the host's rows are, its signature being read at the link. Of the host's 42 rows, 25 take or answer an array.

- **Wasmtime has a bulk copy for arrays of bytes alone**, `new_from_i8_slice` and `copy_to_i8_slice`, so a list of numbers is made and read an element at a time.

## Peers

- **Wasmtime** calls `Func::wrap` the more performant form, since it can optimize a signature it knows, and gives no figure ([`Func`](https://docs.wasmtime.dev/api/wasmtime/struct.Func.html)). Its component lowering writes a list of integers in one loop that "LLVM should pretty easily transform" into "a memcpy on little-endian platforms" (`component/func/typed.rs`, 50.0.0). Adopted: a byte string is copied whole wherever it stands. Stage 8 weighs the typed form. Its component resources are named by an index and a 32-bit generation, "to prevent the ABA problem" of a reused index (`component/resources/host_tables.rs`, 50.0.0). Not adopted: a reference has no index to reuse.
- **Deno**'s `op2` takes a resource's id as a small integer, `#[smi] ResourceId`, and a buffer borrowed, which "JS may modify" while the op holds it "if V8 is called re-entrantly", or copied, "Safe, but forces a copy" ([`op2`](https://docs.rs/deno_ops/0.118.0/deno_ops/attr.op2.html)). Its ids count up in a `u32` by `next_rid += 1` ([`resources.rs`](https://docs.rs/deno_core/0.206.0/src/deno_core/resources.rs.html)), which runs out after four billion. None is adopted: an operand stays the host's own, as *Known* says, and a handle is a reference ([A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md)).
- **Go** writes first and waits only once the write answers `EAGAIN` ([`fd_unix.go`](https://go.dev/src/internal/poll/fd_unix.go)), on descriptors it can wait on. Not adopted for a standard stream, whose flags are the process's.

## Open

- How a row is linked. A typed row is weighed by what it makes impossible first and by its time second (decided by the user on 2026-11-30), in a specification of its own, which stage 8 files with its reading and with the three choices it leaves: an array declared abstract and cast, or its rows left untyped; whether two forms of linking stand side by side; and what the browser's host is handed, one module serving both targets.

## Stages

6. **A write files only what is left.** A write with nothing held before it is handed on first, what is left of it held by its resource, and one descriptor's readiness is asked with no list, in the order *Known* states. Check: a `print`'s `host::answer` allocates nothing, to a file and to a pipe that takes it whole; a write taken in part is still handed on in order, and one that fails is still answered once, each mutation-checked; and the check workflow's macOS job passes, which runs `ready`'s order where it matters.
7. **A reply is written as it is encoded**, with no list between. Check: neither a clock's reading nor an eight-byte read allocates anything in `host::lower`.
8. **Whether a row is typed.** A typed row prototyped in a scratch copy of the tree, by the cast, its time read by the `process` loops of `host_boundary_measurements` beside the tree as it then stands, the two interleaved. It ends with the reading filed in the specification *Open* names, `runtime/101`, whatever it reads.

## Verification and retirement

Two records of `host_boundary_measurements` are taken after the rebase this lands by (decided by the user on 2026-11-30): one before the stages, at the commit that adds the measurement, and one after stage 7. They replace records `02` to `04`, whose commits that rebase replaces, and what is cited here of those is restated from the two. Until then a stage's check is read off one group, taken and not filed. The specification is retired with `curios-native`'s README stating what a call allocates, where an array's type and allocator are kept and how a row is linked, and its reason.
