# curios

The Curios native compiler: the compile-and-run helpers, the CLI, the documentation pages, and the one crate of the product that links both native backends — Binaryen via `curios-binaryen` and Cranelift via `curios-cranelift`. A browser build goes through Binaryen alone, and is written beside the page `curios-browser` lays out. Runtime-only embedders stay on the slim `curios-native`, whose launcher this crate embeds into bundled executables; the questions `wonder` answers, and the cabinet they read, stay in `curios-wonder` and `curios-verdict` beneath this crate, which link neither back end. The command-line reference belongs to [usage.md](../documentation/usage.md); local architecture belongs to the crate rustdoc.

## Design

### Distribution is ahead-of-time

**Decision.** The native product precompiles modules to `.cwasm` with Cranelift at build time and bundles them with the slim runtime launcher into standalone executables. The launcher deserializes and runs; it cannot compile. Other native distribution modes are not foreclosed; none is planned yet.

**Rationale.** User startup does no compilation work, the launcher stays slim precisely because Cranelift and Binaryen are excluded from it, and pinning the compiler and runtime to one Wasmtime version guarantees every `.cwasm` matches the engine that deserializes it.
