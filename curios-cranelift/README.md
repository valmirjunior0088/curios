# curios-cranelift

The compiling half of the Curios engine: Cranelift behind Wasmtime, on the engine `curios-native` configures. It precompiles a module to the `.cwasm` a bundle carries and a cabinet files, compiles one to machine code a process holds, writes held machine code out, and describes the engine a payload is addressed under. The native compiler links it; the launcher never does.

## Decisions

### The backend is a crate beside the runtime

**Decision.** Everything that needs a compiler behind Wasmtime lives here, and `curios-native` has no feature that reaches one. The two take Wasmtime from one row of the workspace manifest, each naming the features it needs: the runtime the engine, this crate `cranelift` and `parallel-compilation`. What crosses between them is the engine, `shared_engine`, and `MachineCode`, the value a compiled module is handed over as and written out from; nothing above the pair names a wasmtime type.

**Rationale.** The launcher is `curios-native`'s binary and must link no backend. As a feature of that crate, the backend gated code inside it, so the launcher's own build was a configuration no workspace check compiled: a workspace build turns every feature of a shared crate on at once. As a crate, no feature of the launcher's reaches a backend, and all that its own build leaves out is `test-support`. One row keeps the version single where two manifests name the dependency, as it does for `wasm-bindgen` beside its generator.

**Rejected.** The feature, for the reason above. Bytes as what crosses, a declared module precompiled here and read back there: every module would then pass the one operation whose safety rests on its caller, where a `MachineCode` made here passes none.

### What Cranelift makes is good to have

**Decision.** The machine code Cranelift makes of a module is good to have and no more, as what Binaryen makes of it is ([`curios-binaryen`](../curios-binaryen/README.md#the-last-stage-over-bytes)): nothing the compiler guarantees rests on it, and a measurement of what the compiler makes is taken over the module it emits. It stays a target of measurements of its own, since the module the compiler emits is written to be friendly to it.

**Rationale.** The emitted module is the last representation the compiler controls, so a guarantee or a figure resting on the machine code an engine makes of it would move with the engine's version rather than with the compiler.

### Compilation runs across threads, and only where compilation exists

**Decision.** This crate takes Wasmtime's `parallel-compilation` beside the backend, so the native product compiles a module's functions across a thread pool, while the launcher, which never links this crate, links no pool: `cargo tree -p curios-native -e normal` names no `rayon`, as it names no `cranelift-codegen`.

The pool is this crate's own and never the process's, `rayon`'s global one: as many threads as the machine gives this process, or, where the system refuses one of them, half of those it had started, or a refusal by name where it starts none. The threads are started first and handed to the pool as it is made. Whatever of the engine spreads its work is called inside `across_threads`, `curios-native`'s `validate` and `module_exports` too, which Wasmtime spreads in a build that links its backend. `RAYON_NUM_THREADS` is not read.

**Rationale.** Wasmtime compiles each function on its own and joins the results in order, so the artifact does not depend on the thread count — `curios compile programs/monad_suspend.crs` writes the same executable byte for byte either way, and a payload's header needs no new component. To measure what the pool buys, read the `precompile` span of the stream `curios --profile <PATH> run programs/monad_suspend.crs` files under a build with the feature and one without.

`rayon`'s global pool is made once a process and panics where one of its threads is refused, then and at each later use, so a container held to fewer threads than its machine has processors could compile nothing and was told of a defect of the compiler's. A pool that asks again for fewer meets the room its first threads still take as they end, where threads that are standing already leave nothing to be refused. Half of them and not all, since what follows a compile starts threads too, the run's own among them.

The work runs on a thread of the pool, and one that waits for the others may take up another module's compile on its own stack. The compiler makes one module at a time, so there is none to take.

**Rejected.** Counting first how many threads could be had, and asking `rayon` for as many: another process may take the room in between. Wasmtime's own `parallel_compilation(false)`, which slows every compile for those that are held short. The caller's thread as the pool's one worker where none can be started: such a pool works only while that thread is in it, so a call from any other waits for ever, and what follows the compile needs a thread in any case.
