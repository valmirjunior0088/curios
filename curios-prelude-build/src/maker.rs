//! The work of `prelude`, this crate's program: the prelude's images made where they are of another state of their sources, then the cargo command it is handed, if any, run in its own place.
//!
//! `cargo xtask compiler prelude` runs it alone, and `cargo curios`, `cargo xboard` and `cargo xbench` run their program through it, so what they run embeds the library as it stands with no step before them. `curios-prelude`'s build script takes the images and makes none: it links nothing of the compiler, and this program is compiled of the libraries the compiler itself is.
//!
//! Nothing here writes to standard output, which is the program's that runs next.

mod cargo;
use cargo::*;

mod images;
use images::*;

use {
    crate::{compile, image_files, prelude_roots, std_directory},
    curios_package::MANIFEST,
    curios_unit::helpers_here,
    std::{env, ffi::OsString, os::unix::process::CommandExt, path::Path, process::Command},
};

/// Set for this program where it starts over as what Cargo has just built of it, and for nothing it runs.
const STARTED_OVER: &str = "CURIOS_PRELUDE_STARTED_OVER";

/// Make the images where they are not of the sources as they stand, then become `cargo` handed `next`, where it holds anything. For the program this crate builds alone, which it asks Cargo about and starts over: it answers only where nothing follows, or with what stood in the way.
pub fn with_images(next: Vec<OsString>) -> Result<(), String> {
    let program =
        env::current_exe().map_err(|error| format!("this program's own path: {error}"))?;
    let workspace = Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("this crate sits at the workspace's root");
    // `cargo run` says which checkout it was asked in. A target directory two of them share hands one the other's program, which would make images there.
    if let Some(asked) = env::var_os("CARGO_MANIFEST_DIR")
        && Path::new(&asked) != Path::new(env!("CARGO_MANIFEST_DIR"))
    {
        return Err(format!(
            "this program was built in {}, and another checkout runs it: run `cargo clean` in this one, since the crates it links were built there too, and cargo would link them again",
            workspace.display()
        ));
    }
    let images = Images::at(workspace, env!("CURIOS_PRELUDE_FLAGS"));

    if !images.current() {
        // What runs here, by its bytes: while Cargo is waited for, another build may put a newer program in its place, and Cargo then answers for that one.
        let running = digested(vec![program.clone()])?;
        let mut sources = sources(workspace, &program)?;
        // Beside the library's own files, which the walk answers as it reads them.
        sources.push(std_directory().join(MANIFEST));
        // Read before Cargo is asked, so what it then holds unchanged is what these are the digests of.
        let sources = digested(sources)?;
        let built = built_again(workspace)?;
        let another = digested(vec![program.clone()])? != running;
        if let Some(built) = built.or_else(|| another.then(|| "this program".to_owned())) {
            return Err(started_over(&program, next, &built));
        }
        images.make(sources, |directory| {
            eprintln!("making the standard library's images, for the sources as they stand");
            let read = compile(directory, helpers_here());
            let made = prelude_roots().into_iter().flat_map(image_files).collect();

            Made { read, made }
        })?;
    }

    match next.is_empty() {
        true => Ok(()),
        false => Err(replaced(
            Command::new("cargo").args(next).env_remove(STARTED_OVER),
        )),
    }
}

/// Become the program that now stands where this one did, or say why not: a source changed after the compiler had read it, `built` naming what Cargo built again, so what runs here is of an older text than its sources hold.
fn started_over(program: &Path, next: Vec<OsString>, built: &str) -> String {
    match env::var_os(STARTED_OVER) {
        // Once, since a crate Cargo builds at every asking would have it start for ever.
        Some(_) => format!(
            "cargo built {built} again each time it was asked, so the standard library's images are not made: leave its sources as they are, and run this again"
        ),
        None => replaced(Command::new(program).args(next).env(STARTED_OVER, "")),
    }
}

/// Run `command` in this program's place, answering only where it cannot be run.
fn replaced(command: &mut Command) -> String {
    let error = command.exec();

    format!("run {}: {error}", command.get_program().display())
}
