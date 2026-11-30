# A host call costs what its answer holds

A program that prints a line, reads a chunk or asks a clock crosses to its host. Adopted: a call takes the memory its operands and its reply hold, and nothing else that grows with either or is made again on every call, so a program made of small calls is not slower for where its host stands, and a large answer takes no multiple of its size. Each part below has one fix, taken in the order of the stages, save how a row is linked, which stage 8 decides by a reading.

**Its next step is stage 1, a ready delivery.**

## What is wrong today

Counted at `eca9bb1ea`, over the real host, by the recorder's counters of bytes and allocations at the two ends of each `host::` slice of a program run under `curios --profile`. The counts repeat.

- **A reply of byte strings takes 24 bytes of host memory a byte.** `Vec<Vec<u8>>`'s `Lower` (`curios-native/src/lower.rs`) makes every byte of each string a `Val` of 24 bytes before the guest's array is made. `Proc/args`, given one argument of 1,000, 10,000 and 100,000 bytes, takes 28,564, 244,564 and 2,404,564 bytes in `host::lower`. `dir_list`, `dns_lookup` and `serial_list` are lowered by it too. A single byte string is copied whole, and so is each one read in (`bytes_of`, `curios-native/src/lift.rs`).
- **A reply that holds an array makes the array's type and its allocator again.** `i8_array_type` is `ArrayType::new`, which registers the type again under the write lock of the engine's registry (`RegisteredType::new`, Wasmtime's `type_registry.rs`), and `ArrayRefPre::new` follows it. A read of eight bytes allocates five times in `host::lower`: the list its reply is encoded to, and four that, read from that code and not profiled, are the type's registration.
- **A handle is a number spelled in bytes, and names its resource through a table.** Its token crosses as an array. The host copies it, encodes the standard streams' to compare with it (`Handle::from_bytes`, `curios-abi/src/host/types.rs`) and copies it again for each lookup (`curios-native/src/table.rs`, `os_host.rs`), and the browser's host keys on its hex. One number has many spellings, so a rule of its own lets only the exact bytes name a handle ([A handle is keyed by its exact token](../../../curios-browser/README.md#a-handle-is-keyed-by-its-exact-token)). What a resource's writes still hold is filed beside the table, by the token again. A `print` allocates four times in `host::lift`, the text being the only one it needs.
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

- **An `anyref` holds an i31 or a host's reference, and a program's values are `anyref` already.** Wasmtime's host turns its reference into one and back (`AnyRef::convert_extern`, `ExternRef::convert_any`), and `ExternRef::data` answers nothing for an i31 or for an object of the guest's. The JavaScript API turns null, a `Number` in the i31's range and any other object into null, an i31 and a host's reference, and each back into itself ([`ToWebAssemblyValue`](https://webassembly.github.io/spec/js-api/)). Asked of Wasmtime 50.0.0: a reference kept in a guest's array across two collections comes back naming the same resource, an i31 and an array the guest makes open none, and the same resource wrapped again is read in a second store. Asked of V8 under Node 26.4.0: the same object comes back, closed where it was closed meanwhile, the `Number`s 0, 1 and 2 come back themselves, and an array the guest makes is none of the harness's objects, by a private field. No program compares a handle or opens one: `/sys/Handle` is three constants and no operation.

- **What each form of a handle costs, in Wasmtime alone**, timed as above, untyped, 100,000 and 1,100,000 calls, with the lookup, the opening or the filing a host does behind it. Two runs' least times agree within 4%, the second on a busy machine; the first reads, in nanoseconds a call:

  | What crosses | Bytes, as today | A 64-bit number | A reference |
  | --- | --- | --- | --- |
  | A handle taken, its resource found | 238.8 | 63.2 | 99.4 |
  | A new handle answered | 597.7 | 75.1 | 201.1 |

  A standard stream taken as an i31, nothing looked up, reads 63.7.

- **A reference let go of is kept until a collection.** The copying collector lets go of a host's data only as it sweeps (`sweep_extern_refs`, `copying.rs`), and counts none of the host's memory behind it. Of 3,000,000 references made and let go of one after another over a heap of 32 MiB at first, 524,287, 52,429, 15,421 and 4,033 are alive at once beside 0, 256, 1,024 and 4,096 bytes of the guest's own a turn, where the process holds about 80, 5, 1 and 0 MiB more than with numbers, 17 of which are alive. The resource counted is one word behind a lock, and a watch or a deadline is such a handle for each wait.

- **Wasmtime has a bulk copy for arrays of bytes alone**, `new_from_i8_slice` and `copy_to_i8_slice`, so a list of numbers is made and read an element at a time.

## Peers

- **Wasmtime** calls `Func::wrap` the more performant form, since it can optimize a signature it knows, and gives no figure ([`Func`](https://docs.wasmtime.dev/api/wasmtime/struct.Func.html)). Its component lowering writes a list of integers in one loop that "LLVM should pretty easily transform" into "a memcpy on little-endian platforms" (`component/func/typed.rs`, 50.0.0). Adopted: a byte string is copied whole wherever it stands. Stage 8 weighs the typed form. Its component resources are named by an index and a 32-bit generation, "to prevent the ABA problem" of a reused index (`component/resources/host_tables.rs`, 50.0.0). Not adopted: a reference has no index to reuse.
- **Deno**'s `op2` takes a resource's id as a small integer, `#[smi] ResourceId`, and a buffer borrowed, which "JS may modify" while the op holds it "if V8 is called re-entrantly", or copied, "Safe, but forces a copy" ([`op2`](https://docs.rs/deno_ops/0.118.0/deno_ops/attr.op2.html)). Its ids count up in a `u32` by `next_rid += 1` ([`resources.rs`](https://docs.rs/deno_core/0.206.0/src/deno_core/resources.rs.html)), which runs out after four billion. None is adopted: an operand stays the host's own, as *Known* says, and a handle is a reference, as *Settled* does.
- **Go** writes first and waits only once the write answers `EAGAIN` ([`fd_unix.go`](https://go.dev/src/internal/poll/fd_unix.go)), on descriptors it can wait on. Not adopted for a standard stream, whose flags are the process's.

## Settled

- **A handle is a reference to what it names** (decided by the user on 2026-11-29). A standard stream is the i31 `0`, `1` or `2`, which WebAssembly writes as a constant, every other handle is a reference its host makes, and null is no handle, the padding a failed row answers. Each crosses as `anyref`, the host converting its own, so a program holds one as it holds any value and no instruction is emitted for it. The resource is in the reference with what its writes still hold: natively an `Arc` of its state, in a page an object whose state is private. So no counter makes a handle and no table finds one, none is ever used for another resource, and a closed one is the same reference with nothing in it, which answers `not_found` as it does today. An adapter refuses an operand that is none of these, as it refuses any operand that is no value of its type.
- **`curios-abi`'s `Handle` names no wasm value**: it is `Stdin`, `Stdout`, `Stderr` or an `Arc<dyn Any + Send + Sync>`, of which each host reads its own resource and refuses another's, so the table of rows and every host stay free of the engine. Lists and options of handles cross as they do today, a reference standing where its token's bytes did.
- **No two resources are locked at once.** A wait takes what it polls of each resource, its descriptor shared and its flags, under that resource's lock alone, and polls with none held. So a handle listed twice, or beside a watch of it, never waits on itself, and no order of locks has to be kept.
- **A handle is closed by its close, and one nothing reaches is let go of at a collection** (decided by the user on 2026-11-29). A close lets go of the resource at once, and what is left for a collection is the handle's shell, its state boxed so that the shell is small. A handle no value of the program reaches is used by no step of it, so letting its resource go where a collection finds it changes nothing the program reads: a peer sees it close at no stated time, where today it stays open until the host ends. No host keeps a list of what is open. What closes a resource at a stated time is the scope it was opened into, and `/std` is held to that by its own tests.

**Rejected.** A 64-bit number from a counter that stops rather than wraps: it names no resource twice either, takes 36 ns less to take and 126 less to answer than a reference and leaves nothing for a collection, but it names its resource through a table beside it, so a number in error names another resource where a reference in error opens none. Its token's bytes, which give one handle many spellings. A slot and a generation, which keep the number and the table, and reuse a slot once its generations run out unless it is retired. A 32-bit counter, which four billion handles exhaust. A reference that holds a number of a table, which is the number and the reference both. A list of every open resource, kept so that one let go of unclosed stays open until its host ends: work at every open and close to keep a leak. A collection as what closes a resource a program still means to close, which closes it at no stated time: a scope does.

## Open

- How the bench counts what the real host's answer allocates, which it reads today over the scripted host alone.
- Whether a list of numbers is filled and read an element at a time with no list of `Val`s, which spares the host's memory and asks Wasmtime once an element.
- Whether a typed row pays, and by which design: stage 8.

## Stages

1. **A call is read with nothing recording, over the real host.** `host_boundary_measurements` reads the four loops above, at the two sizes, each a program run as a process of its own, with their counts and those of an eight-byte read and of `Proc/args` at two lengths, as the first *Open* settles. Check: a record filed before stage 2, its counts the same in every group.
2. **A list of byte strings is copied a string at a time.** Each string by `new_from_i8_slice`, and a list of numbers as *Open* settles. Check: `Proc/args`' `host::lower` takes the same bytes with one argument of 1,000 bytes and of 100,000; mutation-checked.
3. **An array's type and its allocator are made once.** The types where the engine is, the allocators where the store is. Check: an eight-byte read's `host::lower` allocates once, for the list stage 7 removes.
4. **A resource holds its own state.** Natively, and in the scripted host, the table keeps each resource behind a lock of its own with what its writes still hold, and no two are locked at once, the tokens still the wire's. Check: the hosts' suites pass unchanged; a wait on one handle listed twice, and on a watch beside its target, TLS streams among them, ends; each mutation-checked.
5. **A handle is a reference.** `Handle` crosses as `anyref` at every stage that reads its wire type, the three streams as i31 constants, in the native host, the scripted host, the browser's harness and what its hooks are handed, and a resource is let go of with the last reference to it. The tokens, their mint, the tables they key and the harness's hex are deleted, with the decision that keyed them. Check: a `print`'s `host::lift` allocates for its text alone; on both hosts a handle kept by a program across collections names its resource, an object a program makes is refused, and a closed handle answers `not_found`; a handle let go of unclosed has its resource let go of at a collection natively, and a watch's target and a terminal taken raw are kept by what holds them; the most memory a loop of waits holds is read by `host_boundary_measurements`; each mutation-checked.
6. **A write files only what is left.** A write with nothing held before it is handed on first, what is left of it held by its resource, and one descriptor's readiness is asked with no list, in the order *Known* states. Check: a `print`'s `host::answer` allocates nothing, to a file and to a pipe that takes it whole; a write taken in part is still handed on in order, and one that fails is still answered once, each mutation-checked; and the check workflow's macOS job passes, which runs `ready`'s order where it matters.
7. **A reply is written as it is encoded**, with no list between. Check: a clock's reading allocates nothing.
8. **Whether a row is typed.** A typed row prototyped in a scratch copy of the tree, by the cast, its time read by stage 1's loops beside the tree as it then stands, the two interleaved. It ends with the design chosen, with the stages it takes, or with untyped rows kept and the reading as the reason.

## Verification and retirement

A record of `host_boundary_measurements` is taken before stage 2 and after stage 7, and one after each stage between whose check reads it. The specification is retired with `curios-native`'s README stating what a call allocates, where an array's type and allocator are kept and how a row is linked, and its reason, and with a decision of `documentation/design/runtime/` stating what a handle is, its reasons and what it rejects, which stage 5 lands and `curios-browser`'s README links in place of its own.
