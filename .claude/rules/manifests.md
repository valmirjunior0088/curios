---
paths:
  - "**/Cargo.toml"
  - "**/build.rs"
  - "rust-toolchain.toml"
  - ".cargo/**"
---

# Manifests, build scripts and build products

- Data flows down the pipeline and Rust dependencies point up it: a lowering depends on the representation it constructs.
- Crate boundaries, not Cargo features, separate the compiler, runtime and browser products. Where an external dependency's version is stated is [A dependency is stated once and taken where it is needed](../../documentation/design/a-dependency-is-stated-once-and-taken-where-it-is-needed.md)'s.
- The prelude's build script and the program resolve a dependency's features apart, and a package the two reach at two feature sets is built twice with every crate above it. The root manifest states the union for each such package and `curios-package`, which stands in both graphs, takes it, as `curios-js` does, whose program links no `curios-package`. A test build's `test-support` reaches the script through the prelude: `curios-prelude`'s own asks `curios-prelude-build`'s, which asks it of every crate the build links, and a member above the prelude asks the prelude's in its dev-dependencies, so its tests built alone make no crate of the workspace twice. `compiler lint features` holds both, so an update that moves a dependency's features restates the rows, and a new member above the prelude takes its row.
- The lint table is the root manifest's, inherited by every member and restated by `editors/zed/Cargo.toml`, a workspace of its own, and kept equal by hand. It denies warnings, so every build of every configuration fails on one and no step passes a flag for it.
- Each tool's version is stated once: `rust-toolchain.toml` for Rust and its targets, which rustup reads, and the `tools` of the task files for every other tool a step runs, each with its download and SHA-256 for every host, which `xtask` fetches before a run's first step and keeps in `xtask/.artifacts`. Cargo and CMake are the host's, run by build scripts under any cargo command.
- A build script and its dependencies are compiled optimized under both profiles, the prelude's being the compiler run over the library; a change to a build profile retakes `documentation/design/every-profile-compiles-optimized-and-checks-overflow.md`'s measurement.
- `rust-toolchain.toml`'s floor is Wasmtime's; bump it when the workspace manifest's `wasmtime` row moves past it.
- A build product that outlives its build lives in `.artifacts/` beside its owner, never under `target/`; `cargo clean` leaves it, so delete one by hand to force a rebuild. Generated `.wasm` and other build products are never committed; `Cargo.lock` is.
- What `target/` holds is cleared with `cargo clean`, run in the tree it clears while no build runs there: nothing under `target/` is deleted by hand, the incremental cache included.
