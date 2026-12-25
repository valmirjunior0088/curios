//! Hands the library the prelude's images to embed, where they are of the sources as they stand, and refuses the build where they are not.
//!
//! `curios-prelude-build`'s `prelude` makes them, as a program Cargo builds of the libraries the compiler is built of. This script makes none and links nothing of the compiler, whose front half would be compiled again for it, and once more for Clippy. What it asks is what the maker asks: whether every file on the images' list still holds what the list says, the images among them.

use {
    curios_common::{digest, first_changed},
    std::{
        env,
        fs::{self, File},
        path::{Path, PathBuf},
    },
};

/// The flags Cargo hands the compiler beside a profile's, as it shows them to a build script: they name the directory the maker they were handed to files its images in.
const FLAGS: &str = "CARGO_ENCODED_RUSTFLAGS";

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed={FLAGS}");

    if let Err(refusal) = taken() {
        // `cargo::error` needs the *two*-colon form: `cargo:error` is an unknown metadata key, discarded without a word.
        println!(
            "cargo::error=the standard library's images {refusal}: run `cargo xtask compiler prelude`, or a program by `cargo curios`, which makes them first"
        );
    }
}

/// Copy the images into `OUT_DIR` and name each for the library, or say what stands against it.
fn taken() -> Result<(), String> {
    let asked = |name: &str| {
        env::var_os(name).unwrap_or_else(|| panic!("Cargo runs a build script with `{name}` set"))
    };
    let prelude = PathBuf::from(asked("CARGO_MANIFEST_DIR"));
    let workspace = prelude
        .parent()
        .expect("the prelude's crate sits at the workspace's root");
    let filed = Path::new(".artifacts").join(digest(asked(FLAGS).as_encoded_bytes()));
    let directory = prelude.join(&filed);
    let out = PathBuf::from(asked("OUT_DIR"));
    let list = directory.join("list");
    // Cargo is told to watch each file by its path from this crate, where it looks for one that is not absolute. It keeps what it is told in the target directory, and a checkout that took its own from another, or shares it, would go on watching the other's files by their whole paths.
    println!("cargo:rerun-if-changed={}", filed.join("list").display());

    // Held until the images are in `out`: a maker at work holds it alone, and what it makes is waited for.
    let lock = directory.join("lock");
    let _held = File::options()
        .read(true)
        .write(true)
        .create(true)
        .truncate(false)
        .open(&lock)
        .and_then(|lock| lock.lock_shared().map(|()| lock))
        .map_err(|_| "are not made".to_owned())?;
    let text = fs::read_to_string(&list).map_err(|_| "are not made".to_owned())?;
    // Its last line says that it ends, so one cut short, or empty, is none.
    let listed = text
        .strip_suffix("\nend\n")
        .and_then(|files| {
            files
                .lines()
                .map(|line| {
                    let (digest, path) = line.split_once(' ')?;

                    Some((PathBuf::from(path), digest.to_owned()))
                })
                .collect::<Option<Vec<_>>>()
        })
        .ok_or("have no list that can be read")?;
    // Every file on it, an image among them, so an edit of any runs this again and is refused.
    for (path, _) in &listed {
        println!(
            "cargo:rerun-if-changed={}",
            Path::new("..").join(path).display()
        );
    }

    let held = |path: &Path| Some(digest(&fs::read(workspace.join(path)).ok()?));
    if let Some(changed) = first_changed(&listed, held) {
        return Err(format!("were made before `{}` changed", changed.display()));
    }

    // The images are the files listed from their own directory, three a root in the order of the fold: its unit, its pack and its documentation record. The library includes each by the name given here and names each root by its unit's, so it spells none of them.
    let images = listed
        .iter()
        .map(|(path, _)| workspace.join(path))
        .filter(|path| path.starts_with(&directory))
        .collect::<Vec<_>>();
    for (place, root) in images.chunks(3).enumerate() {
        for (image, part) in root.iter().zip(["IMAGE", "PACK", "DOCUMENTATION"]) {
            let name = image
                .file_name()
                .expect("an image is a file of its directory");
            fs::copy(image, out.join(name))
                .map_err(|error| format!("cannot be copied, {}: {error}", image.display()))?;
            println!(
                "cargo:rustc-env=CURIOS_PRELUDE_{part}_{place}={}",
                name.display()
            );
        }
        println!(
            "cargo:rustc-env=CURIOS_PRELUDE_ROOT_{place}={}",
            root[0]
                .file_stem()
                .expect("a root's unit is named by it")
                .display()
        );
    }

    Ok(())
}
