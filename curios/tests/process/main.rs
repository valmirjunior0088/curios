//! What the built `curios` does as a process: each module a command or a concern of the command line, driven through `CARGO_BIN_EXE_curios` with arguments, standard input and a project on disk, and read back by what it leaves: its streams and its exit code, the files it writes, and what it answers over loopback where it serves.
//!
//! One target rather than one a file: Cargo links a binary for each integration test target, each linking every dependency it names, so an edit beneath `curios` would link each of them again. nextest still runs each test in a process of its own.

mod bundle;
mod check;
mod cli;
mod curate;
mod document;
mod format;
mod harness_cli;
mod payload;
mod peers;
mod profile;
mod run;
mod serve;
mod wonder;

use std::{fs, path::Path};

/// The standard library's package copied into `into`, all but its cabinet, for a test that compiles it to leave the tree's own package keeping none.
fn standard_library(into: &Path) {
    fn copied(from: &Path, to: &Path) {
        fs::create_dir_all(to).expect("the copy's directory is made");
        for entry in fs::read_dir(from).expect("the library's directory is read") {
            let entry = entry.expect("the library's directory is read");
            let name = entry.file_name();
            if name == ".curios" {
                continue;
            }
            match entry.file_type().expect("an entry's kind is read").is_dir() {
                true => copied(&entry.path(), &to.join(&name)),
                false => {
                    fs::copy(entry.path(), to.join(&name)).expect("a file is copied");
                }
            }
        }
    }

    copied(
        &Path::new(env!("CARGO_MANIFEST_DIR")).join("../curios-prelude-build/std"),
        into,
    );
}
