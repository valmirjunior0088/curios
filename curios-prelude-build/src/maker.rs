//! The work of this crate's program: the prelude's images made in the directory it is handed, where the ones there are of another state of their sources.
//!
//! `cargo xtask compiler prelude` runs it and names the directory, `curios-prelude`'s own, as `compiler launcher` files the launcher in the compiler's. That crate's build script takes the images and makes none: it links nothing of the compiler, and this program is compiled of the libraries the compiler itself is.

mod images;
use images::*;

mod sources;
use sources::*;

use {
    crate::{compile, image_files, prelude_roots, std_directory},
    curios_package::MANIFEST,
    curios_unit::helpers_here,
    std::{
        env,
        path::{self, Path},
    },
};

/// Make the images in `directory` where the ones there are not of the sources as they stand.
pub fn make(directory: &Path) -> Result<(), String> {
    let program =
        env::current_exe().map_err(|error| format!("this program's own path: {error}"))?;
    let directory =
        path::absolute(directory).map_err(|error| format!("{}: {error}", directory.display()))?;
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("this crate sits at the workspace's root");
    // `cargo run` says which checkout it was asked in. A target directory two of them share hands one the other's program, which would read its own checkout's sources.
    if let Some(asked) = env::var_os("CARGO_MANIFEST_DIR")
        && Path::new(&asked) != Path::new(env!("CARGO_MANIFEST_DIR"))
    {
        return Err(format!(
            "this program was built in {}, and another checkout runs it: run `cargo clean` in this one, since the crates it links were built there too, and cargo would link them again",
            workspace.display()
        ));
    }
    let images = Images::at(workspace, directory);
    if images.current() {
        return Ok(());
    }
    if let Some(source) = written_since(&program)? {
        return Err(format!(
            "{} changed after the program that makes the standard library's images was built: run `cargo xtask compiler prelude` again, which builds it again first",
            source.display()
        ));
    }

    let mut sources = sources(workspace, &program)?;
    // Beside the library's own files, which the walk answers as it reads them.
    sources.push(std_directory().join(MANIFEST));
    // Read ahead of the walk, so one changed during it is on the list as it was when the walk began.
    let sources = digested(sources)?;

    images.make(sources, |directory| {
        eprintln!("making the standard library's images, for the sources as they stand");
        let read = compile(directory, helpers_here());
        let made = prelude_roots().into_iter().flat_map(image_files).collect();

        Made { read, made }
    })
}
