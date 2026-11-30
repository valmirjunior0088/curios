# A host call costs what its answer holds

A program that prints a line, reads a chunk or asks a clock crosses to its host. Adopted: a call takes the memory its operands and its reply hold, and nothing else that grows with either or is made again on every call, so a program made of small calls is not slower for where its host stands, and a large answer takes no multiple of its size. Each part below has one fix, taken in the order of the stages, save how a row is linked, which [a specification of its own](101-a-row-is-linked-at-the-types-it-states.md) decides.

**Its next step is its retirement, a ready delivery: every stage has landed.**

## Known

- **What a turn takes with nothing recording.** Record `02` runs each loop as a process of its own over the real host, its output to nothing, and reads what a million turns take, the median of its five groups and their span, in nanoseconds a turn: 20.2 [20.1, 20.4] where a turn calls nothing, 283 [282, 286] where it reads the monotonic clock, 732 [724, 740] where it writes no bytes and 2,136 [2,124, 2,153] where it prints `line\n` (`process/<loop>/between`).

- **A write keeps one copy of its text.** Operands arrive owned, and the host keeps no reference to guest memory across a call ([A host operation is a foreign declaration whose types are its whole contract](../../design/runtime/a-host-operation-is-a-foreign-declaration-whose-types-are-its-whole-contract.md)).

- **Wasmtime has a bulk copy for arrays of bytes alone**, `new_from_i8_slice` and `copy_to_i8_slice`, so a list of numbers is made and read an element at a time.

## Peers

- **Wasmtime** calls `Func::wrap` the more performant form, since it can optimize a signature it knows, and gives no figure ([`Func`](https://docs.wasmtime.dev/api/wasmtime/struct.Func.html)). Its component lowering writes a list of integers in one loop that "LLVM should pretty easily transform" into "a memcpy on little-endian platforms" (`component/func/typed.rs`, 50.0.0). Adopted: a byte string is copied whole wherever it stands. How a row is linked is [a specification of its own](101-a-row-is-linked-at-the-types-it-states.md)'s. Its component resources are named by an index and a 32-bit generation, "to prevent the ABA problem" of a reused index (`component/resources/host_tables.rs`, 50.0.0). Not adopted: a reference has no index to reuse.
- **Deno**'s `op2` takes a resource's id as a small integer, `#[smi] ResourceId`, and a buffer borrowed, which "JS may modify" while the op holds it "if V8 is called re-entrantly", or copied, "Safe, but forces a copy" ([`op2`](https://docs.rs/deno_ops/0.118.0/deno_ops/attr.op2.html)). Its ids count up in a `u32` by `next_rid += 1` ([`resources.rs`](https://docs.rs/deno_core/0.206.0/src/deno_core/resources.rs.html)), which runs out after four billion. None is adopted: an operand stays the host's own, as *Known* says, and a handle is a reference ([A handle is a reference to what it names](../../design/runtime/a-handle-is-a-reference-to-what-it-names.md)).
- **Go** writes first and waits only once the write answers `EAGAIN` ([`fd_unix.go`](https://go.dev/src/internal/poll/fd_unix.go)), on descriptors it can wait on. Not adopted for a standard stream, whose flags are the process's.

## Verification and retirement

Two records of `host_boundary_measurements` are taken after the rebase this lands by (decided by the user on 2026-11-30): one before the stages, at the commit that adds the measurement, and one after the last of them. They replace records `02` to `04`, whose commits that rebase replaces, and what is cited here of those is restated from the two. Until then a stage's check is read off one group, taken and not filed. The check workflow's macOS job is still to run over the readiness of one descriptor asked alone (`ready_alone`, `os_host.rs`): it is the one run of `ready`'s order where a poll cannot watch a descriptor. The specification is retired with `curios-native`'s README stating what a call allocates, where an array's type and allocator are kept and how a row is linked, and its reason.
