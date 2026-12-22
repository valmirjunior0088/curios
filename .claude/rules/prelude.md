---
paths:
  - "curios-prelude/**"
  - "curios-prelude-build/**"
  - "curios-module/src/registry.rs"
  - "curios-common/src/syntax.rs"
---

# The prelude: `/sys` and `/std`

- `/sys` and `/std` are two units in that order, each elaborated, certified and erased by `curios-prelude`'s build into the image of a certified unit under its `OUT_DIR`, once a state of the sources the build links: a run under another configuration, whatever its profile, copies the images the checkout keeps, `curios-prelude/.artifacts/`, and a change to how the build keys or reuses them reaches `curios-prelude-build/src/images/tests.rs`. The build's work is `curios-prelude-build`'s, which `curios-prelude` takes as a build-dependency alone: `/std` is authored in `curios-prelude-build/std/`, `/sys`'s roster and the work in its `src/`. Nothing enumerates `/std`'s modules but the `mod` lines of their parents' headers, and `the_std_record_names_every_authored_source_and_no_other` refuses a `.crs` file no header declares.
- There is no source fallback: an archive that fails to build or restore is a compiler invariant and fails loudly.
- A package named `std` is the standard library: `curios-pipeline`'s `standard` module withholds the archived `/std` for it when it is the fold's first unit and hands the archive over as its baseline. Any other unit claiming a prelude prefix collides and is refused.
- `cargo tree -p curios-prelude --edges normal,build` contains neither `curios-emit` nor `curios-wasm`: a build script reaching the emitter would re-elaborate the library on every emitter edit.
- A name the compiler emits is filled into the `SyntaxRegistry` from `curios-module/src/registry.rs`; fill it there only when Rust emits it.
- A `/sys` roster entry states its name, its parameters' names and its node; its types are read off `Intrinsic::signature`, so an operation is typed in `curios-core` and nowhere in the prelude's crates.
- A change to `/std`'s sources also reaches `curios-pipeline`'s `standard::tests`, which `curios test` does not run: every declaration of the library held to its record and its answers, and every `let` read back as a report prints it, the ones the translation is known to decline listed there under their reason.
- It also reaches the Curios programs the browser's tests hold, which two steps alone compile: `cargo xtask bundle test`, those of `curios-browser/src/harness.test.mjs` and `curios-js/src/curios.test.mjs`, and `cargo xtask distribution test`, the fixture packages of `curios-browser/src/page.test.mjs`.
