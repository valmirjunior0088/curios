//! Builds the Binaryen source release the task files pin.
//!
//! The source is kept in `.artifacts/binaryen-<version>/` beside this crate: `cargo xtask` fetches it there at the digest `xtask/tasks.toml` pins, `[data.binaryen]`, before the first step of any run, and this script reads it where it has a library to build and fetches nothing.
//!
//! Cargo gives distinct build-script fingerprints their own `OUT_DIR`, so that directory cannot cache an expensive C++ build shared by ordinary builds, tests, and Clippy. This script builds in `OUT_DIR`, then keeps only the static library in one locked cache per compilation target in `.artifacts/` beside this crate — outside Cargo's target tree, so `cargo clean` does not take a build measured in minutes with it — and empties `OUT_DIR` again. A cache entry is complete only once its library is in place and the script writes the build's marker into its `lock`, the file the entry is locked by.

use std::{
    env,
    fs::{self, File, OpenOptions},
    hash::{DefaultHasher, Hasher},
    io::{Read, Seek, SeekFrom, Write},
    path::{Path, PathBuf},
    process::Command,
};

/// The Binaryen release the library is built from, which names the directory its source is kept in: the version `xtask/tasks.toml` pins, where a build that names another finds nothing kept.
const BINARYEN_VERSION: &str = "version_133";

/// This script's own bytes, hashed — the build *recipe*, as distinct from the source it builds.
///
/// Derived, and not a constant bumped by hand: nothing but a contributor's memory would connect a changed CMake flag to the bump that invalidates every warm cache, so one commit could link a library built with the old flags here and with the new flags on a cold machine. Deriving it removes the step instead of documenting it.
///
/// `include_bytes!` rather than a read at run time, because the path is then resolved by the compiler relative to this file and cannot go looking in the wrong directory. Hashing the file that computes the hash is not circular: the hash is never written into the file.
///
/// The cost is that any edit here — a comment included — discards the cache. This file changes rarely, and the error is in the direction of rebuilding.
fn build_schema() -> String {
    // A hash the standard library fixes for one release of itself and no longer: a toolchain that changes it builds the library once more, which errs as every other part of the marker does.
    let mut hasher = DefaultHasher::new();
    hasher.write(include_bytes!("build.rs"));

    format!("{:016x}", hasher.finish())
}

/// How the C++ toolchain identifies itself, which is what the cached library is actually compatible with.
///
/// The entry's *path* carries the target triple, so an architecture cannot be confused, and nothing in the path carries the platform underneath it: two machines of one triple on different distributions produce incompatible static libraries under identical paths. The cache sits beside the crate, one `rsync`, shared checkout or restored CI cache away from such a machine.
///
/// A probe that fails answers with the compiler's name rather than a fixed string, so an unidentifiable toolchain differs from an identified one and forces a rebuild rather than silently inheriting someone else's.
fn toolchain() -> String {
    let compiler = env::var("CXX").unwrap_or_else(|_| "c++".to_owned());

    Command::new(&compiler)
        .arg("--version")
        .output()
        .ok()
        .filter(|probe| probe.status.success())
        .and_then(|probe| String::from_utf8(probe.stdout).ok())
        .and_then(|version| version.lines().next().map(str::to_owned))
        .unwrap_or_else(|| format!("unidentified {compiler}"))
}

fn build_marker() -> String {
    let schema = build_schema();
    let target = env::var("TARGET").expect("Cargo sets `TARGET` for a build script");
    let toolchain = toolchain();

    format!("version={BINARYEN_VERSION}\nschema={schema}\ntarget={target}\ntoolchain={toolchain}\n")
}

/// The file a cache entry is locked by, where it records that it is done: emptied by [`build`] before it fills the entry and written last, so what it holds is what says the entry is usable.
///
/// Spelled here rather than at each use because [`main`] declares it to Cargo as a rerun input and opens it, and the two must be the same file.
fn lock_file(entry: &Path) -> PathBuf {
    entry.join("lock")
}

/// The lock at `path`, made empty where there is none, opened and held: no two units of the checkout fill or read the entry at once, and dropping it lets it go.
fn lock(path: &Path) -> File {
    let file = OpenOptions::new()
        .create(true)
        .truncate(false)
        .read(true)
        .write(true)
        .open(path)
        .unwrap_or_else(|error| panic!("open cache lock {}: {error}", path.display()));
    file.lock()
        .unwrap_or_else(|error| panic!("lock cache {}: {error}", path.display()));
    file
}

/// The names the static library takes: `libbinaryen.a`, or `binaryen.lib` on MSVC.
const LIBRARY_NAMES: [&str; 2] = ["libbinaryen.a", "binaryen.lib"];

/// The static library in `directory`, under whichever name the platform gives it.
fn library_in(directory: &Path) -> Option<PathBuf> {
    LIBRARY_NAMES
        .iter()
        .map(|name| directory.join(name))
        .find(|path| path.is_file())
}

/// Remove `directory` and make it again, empty. This script is the only writer in its `OUT_DIR`.
fn fresh(directory: &Path) {
    if directory.exists() {
        fs::remove_dir_all(directory)
            .unwrap_or_else(|error| panic!("empty {}: {error}", directory.display()));
    }
    fs::create_dir_all(directory)
        .unwrap_or_else(|error| panic!("create {}: {error}", directory.display()));
}

/// Where the source is kept, which a build reads only where it has a library to make: beside this crate, under its name and version in the task files, where `cargo xtask` files it.
fn source() -> PathBuf {
    let kept = PathBuf::from(
        env::var("CARGO_MANIFEST_DIR").expect("Cargo sets `CARGO_MANIFEST_DIR` for a build script"),
    )
    .join(".artifacts")
    .join(format!("binaryen-{BINARYEN_VERSION}"));
    assert!(
        kept.join("CMakeLists.txt").is_file(),
        "the Binaryen source is not kept at {}\n\nEvery `cargo xtask` run fetches it before its first step, at the release and the digest `xtask/tasks.toml` pins, and no build fetches: run `cargo xtask compiler launcher`, then build again. This crate builds release {BINARYEN_VERSION}.",
        kept.display()
    );

    kept
}

/// Fill the cache `entry` unless `lock`, held, already names this build: build the kept source in `out` and install it there, keep the static library alone in the entry's `lib/`, and empty `out` again. The lock is emptied before the entry is filled and written last, so an entry cut short holds an empty one or a part of one, which names no build.
fn build(entry: &Path, mut lock: &File, out: &Path) {
    let cached = entry.join("lib");
    let marker = build_marker();

    let mut held = String::new();
    if lock.read_to_string(&mut held).is_ok() && held == marker && library_in(&cached).is_some() {
        return;
    }

    lock.set_len(0).expect("empty the Binaryen cache's lock");
    if cached.exists() {
        fs::remove_dir_all(&cached).expect("remove the cached Binaryen library");
    }
    fresh(out);

    let source = source();

    // An assertion names the file it is written in, so the directories the source is kept and built in would be in every compiler that links the library: each mapped to a word, as the release's Rust is (`xtask/tasks/compiler.toml`). CMake writes its flags as one line, which a shell splits, so each path stands in quotes.
    let mapped = [
        format!("-ffile-prefix-map=\"{}\"=binaryen", source.display()),
        format!("-ffile-prefix-map=\"{}\"=binaryen", out.display()),
    ];
    let prefix = cmake::Config::new(&source)
        .profile("Release")
        .cflag(&mapped[0])
        .cflag(&mapped[1])
        .cxxflag(&mapped[0])
        .cxxflag(&mapped[1])
        .define("BUILD_SHARED_LIBS", "OFF")
        .define("BUILD_TOOLS", "OFF")
        .define("BUILD_TESTS", "OFF")
        .define("ENABLE_WERROR", "OFF")
        .build();

    // CMake installs into `lib` or `lib64` as the platform prefers; the entry keeps one `lib/` either way.
    let installed = ["lib", "lib64"]
        .iter()
        .find_map(|directory| library_in(&prefix.join(directory)))
        .unwrap_or_else(|| {
            panic!(
                "Binaryen did not install its static library under {}",
                prefix.display()
            )
        });
    fs::create_dir_all(&cached).expect("create the cached Binaryen library's directory");
    fs::copy(
        &installed,
        cached.join(
            installed
                .file_name()
                .expect("the installed library is a file"),
        ),
    )
    .expect("keep the Binaryen library in the cache");
    lock.seek(SeekFrom::Start(0))
        .and_then(|_| lock.write_all(marker.as_bytes()))
        .expect("mark Binaryen cache done");

    fresh(out);
}

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    // The cache marker carries the C++ toolchain's own identity, and `toolchain()` reads `CXX` to find it — but a build script only re-runs on an environment change it declares. Without this, switching `CXX` replays the cached link directives and the marker is never consulted, which is precisely the case the probe exists for.
    println!("cargo:rerun-if-env-changed=CXX");

    let target_triple = env::var("TARGET").expect("Cargo sets `TARGET` for a build script");
    let binaryen_dir = PathBuf::from(
        env::var("CARGO_MANIFEST_DIR").expect("Cargo sets `CARGO_MANIFEST_DIR` for a build script"),
    )
    .join(".artifacts")
    .join(&target_triple);
    // Every directive this script emits is an absolute path into the entry below, and the entry sits outside Cargo's target tree — so nothing else tells Cargo when it goes away. Without this, deleting `.artifacts` by hand replays stale `-L` paths into a directory that no longer exists instead of rebuilding it. `curios/build.rs` declares its launcher for the same reason, and states it.
    println!(
        "cargo:rerun-if-changed={}",
        lock_file(&binaryen_dir).display()
    );

    fs::create_dir_all(&binaryen_dir).expect("create Binaryen cache entry");
    let held = lock(&lock_file(&binaryen_dir));

    build(
        &binaryen_dir,
        &held,
        &PathBuf::from(env::var("OUT_DIR").expect("Cargo sets `OUT_DIR` for a build script")),
    );

    println!(
        "cargo:rustc-link-search=native={}",
        binaryen_dir.join("lib").display()
    );
    println!("cargo:rustc-link-lib=static=binaryen");

    if target_triple.contains("apple") {
        println!("cargo:rustc-link-lib=c++");
    } else if target_triple.contains("linux") {
        println!("cargo:rustc-link-lib=stdc++");
    }
}
