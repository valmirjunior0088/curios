//! Links the static library of the Binaryen release the task files pin, which `cargo xtask compiler binaryen` builds and files in `.artifacts/<triple>/` beside this crate, and refuses the build where none is filed or it is of another release. This script builds nothing: a library in an `OUT_DIR` would be built again for every Cargo mode and feature set, and by whatever CMake the machine holds.
//!
//! The record beside the library says what it was built of (`xtask/tasks/compiler/binaryen.sh`). Whether the script and the machine's compiler are still the ones it names is the step's to ask, which every step that links this crate runs first; `cargo curios`, `cargo xboard` and `cargo xbench` are no steps, and link what is filed.

use std::{env, fs, path::PathBuf};

/// The Binaryen release the library is built from, by the version `xtask/tasks.toml` pins, `[data.binaryen]`.
const BINARYEN_VERSION: &str = "version_133";

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    let asked = |name: &str| {
        env::var(name).unwrap_or_else(|_| panic!("Cargo runs a build script with `{name}` set"))
    };
    let target = asked("TARGET");
    let directory = PathBuf::from(asked("CARGO_MANIFEST_DIR"))
        .join(".artifacts")
        .join(&target);
    let library = directory.join("libbinaryen.a");
    let record = directory.join("libbinaryen.a.record");
    // By their absolute paths, as the link names the first: one replaced by hand, or deleted, runs this again.
    for file in [&library, &record] {
        println!("cargo:rerun-if-changed={}", file.display());
    }

    let built = fs::read_to_string(&record)
        .ok()
        .filter(|_| library.is_file());
    let refusal = match built {
        None => Some("is not built".to_owned()),
        Some(built) => (!built
            .lines()
            .any(|line| line == format!("source=binaryen-{BINARYEN_VERSION}")))
        .then(|| format!("is of another release than `{BINARYEN_VERSION}`")),
    };
    if let Some(refusal) = refusal {
        // `cargo::error` needs the *two*-colon form: `cargo:error` is an unknown metadata key, discarded without a word.
        println!(
            "cargo::error=Binaryen's library for {target} {refusal}: run `cargo xtask compiler binaryen`"
        );
        return;
    }

    println!("cargo:rustc-link-search=native={}", directory.display());
    println!("cargo:rustc-link-lib=static=binaryen");
    if target.contains("apple") {
        println!("cargo:rustc-link-lib=c++");
    } else if target.contains("linux") {
        println!("cargo:rustc-link-lib=stdc++");
    }
}
