//! Tells this crate's `prelude` program how Cargo compiles it: the flags, which name the directory it files the prelude's images in, and the profile, which it names when it asks Cargo of itself.

/// The flags Cargo hands the compiler beside a profile's, as it shows them to a build script.
const FLAGS: &str = "CARGO_ENCODED_RUSTFLAGS";

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed={FLAGS}");

    let flags = std::env::var(FLAGS).expect("Cargo runs a build script with its flags set");
    println!("cargo:rustc-env=CURIOS_PRELUDE_FLAGS={flags}");
    let profile =
        std::env::var("PROFILE").expect("Cargo runs a build script with its profile named");
    println!("cargo:rustc-env=CURIOS_PRELUDE_PROFILE={profile}");
}
