---
paths:
  - "curios-native/**"
  - "curios-cranelift/**"
  - "curios-binaryen/**"
  - "curios/src/bundle.rs"
  - "curios/src/bundle/**"
  - "curios/tests/process/bundle.rs"
---

# The runtime, the launcher, the backend and Binaryen

- `curios` embeds the slim launcher with `include_bytes!`, built by `cargo xtask compiler launcher` in its own Cargo invocation so feature unification keeps Cranelift and Binaryen out; a `curios-native` binary from a workspace build is no evidence the launcher is slim.
- `curios-native` has no feature that reaches a compiler: everything that needs Cranelift is `curios-cranelift`'s, which `curios` and the suites link and the launcher never does, and `curios/src/bundle/tests.rs` holds that on the shipped image. `curios` is the only crate of the product combining Binaryen with Cranelift, names no wasmtime type, and reaches the engine by asking `curios_native::shared_engine` for it, which a machine may refuse, and handing it to `curios_native::validate` and `curios_cranelift`'s `precompile` and `compile`. Wasmtime's version is one `[workspace.dependencies]` row the two crates take.
- A module reaches the runtime as a `MachineCode`, which only an engine makes: compiled by `curios-cranelift`, or read back through `MachineCode::deserialize`, the `unsafe` door, or `Compiled::deserialize`, which goes through it and keeps a program's rows beside its code, each called where the bytes' provenance is known — the launcher's footer and the cabinet's read-backs. A new path for machine code goes through one of the two, never through bytes a safe function takes.
- A change to the runtime or the bundle format also reaches the launcher's dependency boundary and the bundle integration tests.
- Binaryen's static library is built by a step, `cargo xtask compiler binaryen`, from the source release `xtask/tasks.toml` pins, with the CMake it pins and the machine's C++ compiler, and filed under `curios-binaryen/.artifacts/<triple>` with a record of the source, the script and the compiler; `curios-binaryen/build.rs` links it and builds nothing. The record sums `xtask/tasks/compiler/binaryen.sh`, so any edit to that script, a comment included, builds the library again.
- A cost that traces into Wasmtime, Cranelift or Binaryen is attributed, with its evidence, and reported: none of the three is patched, vendored or built from scratch to probe it, and it is no pending work of Curios's unless the module Curios hands over is the cause.
- No guarantee and no measurement of the pipeline rests on Binaryen or Cranelift: a guarantee is stated of the module Curios emits, `wonder --stage wasm`, and what Binaryen gains is measured by itself and labelled so.
- The local steps build for Linux alone, and the check workflow's macOS job is the one build of the native host's suites there: a name used only under a `target_os` gate is unused on the other system and fails that job's lint. A platform's tests sit in a module gated once, on its `mod` line.
