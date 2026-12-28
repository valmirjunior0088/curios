//! The launcher's guards' positive control: the size of the image every bundled executable is built from.

use {
    crate::{Measure, read},
    curios::LAUNCHER,
};

/// The positive control for the two guards beside the binary's bundle, `the_embedded_launcher_carries_no_native_backend` and `the_embedded_launcher_stays_slim` (`curios/src/bundle/tests.rs`) — the evidence that they can fail.
///
/// A guard that has never been shown to bite is decoration. A failing image is a build of its own, so this measurement reads the *current* image's size, `embedded launcher`, for a compiler-carrying one built as below to be compared with. That the current image holds no marker is `the_embedded_launcher_carries_no_native_backend`'s, at every run. `cargo xbench measure launcher_guard_positive_control` takes it.
///
/// To rebuild the failing image (a few minutes, most of them its link):
///
/// 1. `cargo build --release -p curios-native --target <triple> --features wasmtime/cranelift`, under the `env` the step `compiler launcher` sets (`xtask/tasks/compiler.toml`), since its settings are what the launcher weighs by
/// 2. inspect `target/<triple>/release/curios-native`
/// 3. re-run `cargo xtask compiler launcher`, which rebuilds that path without the backend
///
/// The image built so holds the markers `cranelift-codegen` and `cranelift_codegen` and is more than twice the slim one's size, so both guards fail against it. Dead-code elimination does *not* remove the backend, a link of the whole program as one unit included, even though the launcher calls no compiling API — enabling the feature is enough.
///
/// # Its records
///
/// `cargo xbench report launcher_guard_positive_control` reads them: each figure's readings by group, and what each sitting was taken under.
///
/// Re-run this after bumping wasmtime or changing the release profile or what the step sets over it: the string markers depend on panic-location paths surviving, which `strip = true` would not change (they are `.rodata` literals, not symbols) but a toolchain change might.
pub fn launcher_guard_positive_control() {
    read(
        "embedded launcher",
        Measure::Bytes,
        None,
        LAUNCHER.len() as u64,
    );
}
