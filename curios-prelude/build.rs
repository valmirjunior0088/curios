//! The fixed prelude's build, as Cargo runs it: the work is `curios-prelude-build`'s `compile`, filed where the library that embeds the images reads them, and done once a state of the sources the build links, a run under any other configuration of the same state copying them from the images the checkout keeps (`curios_prelude_build::Images`).
//!
//! The compiled crate is the verdict: the build panics on the first refusal of any stage, the certifier's among them, and images are filed only once the work is done, so the crate compiles only if the certifier accepted the whole prelude, and nothing can reach the prelude except through a crate that compiled.

use {
    curios_package::MANIFEST,
    curios_prelude_build::{
        Built, Images, Settled, compile, image_files, key, prelude_roots, std_directory,
    },
    std::{
        env,
        path::{Path, PathBuf},
        process::Command,
    },
};

/// The flags Cargo hands the compiler beside a profile's, as it shows them to a build script: part of how the script was built, which the images' key holds.
const FLAGS: &str = "CARGO_ENCODED_RUSTFLAGS";

fn main() {
    // `curios-prelude-build`, the work, is a build-dependency, so an edit of it runs this script again as an edit of any crate it links does.
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed={FLAGS}");

    // The restorer includes each root's image, pack and documentation record by the names the build files them under, and names each root by its word, every one read off what the prelude's build answers, by the root's place in the fold, so the restorer spells none of them.
    let mut files = Vec::new();
    for (place, root) in prelude_roots().into_iter().enumerate() {
        let [image, pack, documentation] = image_files(root);
        println!("cargo:rustc-env=CURIOS_PRELUDE_ROOT_{place}={root}");
        println!("cargo:rustc-env=CURIOS_PRELUDE_IMAGE_{place}={image}");
        println!("cargo:rustc-env=CURIOS_PRELUDE_PACK_{place}={pack}");
        println!("cargo:rustc-env=CURIOS_PRELUDE_DOCUMENTATION_{place}={documentation}");
        files.extend([image, pack, documentation]);
    }

    // Filed under `OUT_DIR`, where Cargo keeps a build script's outputs, because the library that includes them is their one reader: nothing outside the build opens an image.
    let out = PathBuf::from(
        env::var_os("OUT_DIR").expect("Cargo runs a build script with `OUT_DIR` set"),
    );
    let prelude = PathBuf::from(
        env::var_os("CARGO_MANIFEST_DIR")
            .expect("Cargo runs a build script with `CARGO_MANIFEST_DIR` set"),
    );
    let workspace = prelude
        .parent()
        .expect("the prelude's crate sits at the workspace's root");
    let images = prelude.join(".artifacts");
    // Held until the images are in `out` and filed: a unit of another profile may run beside this one, and it waits for these images rather than making its own.
    let kept = Images::open(images.clone());
    let rustc = rustc_identity();
    let flags = env::var(FLAGS).unwrap_or_default();
    let built = Built::here(&rustc, &flags);
    let state = key(workspace, &prelude, &built);

    // Every configuration takes the kept images where they are its state's and it built this script as the run that made them did, whatever else its profile says, since the same sources built alike make the same bytes.
    let reads = match kept.reuse(&state, &out) {
        Some(reads) => {
            println!("the prelude's images reused from {}", images.display());
            reads
        }
        None => {
            let reads = made(&out);
            let again = key(workspace, &prelude, &built);
            match kept.settle(&state, &again, &out, &files, &reads) {
                Settled::Filed => {
                    println!("the prelude's images filed in {}", images.display())
                }
                Settled::Moved => println!(
                    "cargo:warning=a source the prelude's build links changed while it ran, so its images are not filed"
                ),
            }
            reads
        }
    };

    // Each file the lowering read, rather than the directory: the read set is closed — a module joins `/std` only through a `mod` in a header that is itself a read, so the edit that adds a file changes a file already watched, and the rerun then records the new one. Watching the directory would also rerun this build for anything else written under it, and a question asked about a `/std` module writes its cabinet's memo there. The kept images name each under `std/`, so images taken from another checkout watch this one's.
    let std = std_directory();
    for read in &reads {
        println!("cargo:rerun-if-changed={}", std.join(read).display());
    }

    // The library's manifest is read beside its files, as a package's is: what it names, describes and says its modules answer is part of what the unit is made from.
    println!("cargo:rerun-if-changed={}", std.join(MANIFEST).display());
}

/// Make the prelude's images in `out`, answering the files the lowering read, named under `std/`.
fn made(out: &Path) -> Vec<PathBuf> {
    let std = std_directory();
    compile(out)
        .into_iter()
        .map(|path| {
            path.strip_prefix(&std)
                .unwrap_or_else(|_| panic!("{} is not under {}", path.display(), std.display()))
                .to_path_buf()
        })
        .collect()
}

/// What the compiler Cargo builds with says of itself, `rustc -vV`: its release, its commit and its host. Where the probe fails, the compiler's name, so an unidentified compiler reads a key of its own rather than another's.
fn rustc_identity() -> String {
    let rustc = env::var("RUSTC").unwrap_or_else(|_| "rustc".to_owned());

    Command::new(&rustc)
        .arg("-vV")
        .output()
        .ok()
        .filter(|probe| probe.status.success())
        .and_then(|probe| String::from_utf8(probe.stdout).ok())
        .unwrap_or_else(|| format!("unidentified {rustc}"))
}
