//! What the transport suites share: a temporary project on disk and the `curios` process run in it.

use {
    curios::CABINET,
    curios_common::test_support::*,
    std::{
        fs,
        io::Write,
        path::Path,
        process::{Command, Output, Stdio},
    },
};

/// A directory of its own, shared with no other test and gone with it — canonical, which matters here because the server publishes the root the governance walk canonicalizes, and a URI computed from any other spelling would never match the one published.
pub fn temporary(name: &str) -> Temporary {
    Temporary::new("cli-wonder", name)
}

pub fn write(root: &Path, path: &str, contents: &str) {
    let path = root.join(path);
    fs::create_dir_all(path.parent().expect("a file written has a parent"))
        .expect("the test's directory is made");
    fs::write(path, contents).expect("the test's file is written");
}

/// A package whose library spreads over two files and whose executable uses it, each file laid out as the formatter writes it, so a check of it says nothing.
pub fn project(name: &str) -> Temporary {
    let root = temporary(name);
    write(
        &root,
        "curios.toml",
        concat!(
            "compiler = \"",
            env!("CARGO_PKG_VERSION"),
            "\"\nname = \"app\"\n\n[executables]\napp = {}\n"
        ),
    );
    write(&root, "lib.crs", "pub mod util\n");
    write(
        &root,
        "util.crs",
        "pub def word: /std/Str =\n    \"placed\";\n",
    );
    write(&root, "app.crs", "/std/print(/app/util/word)\n");
    root
}

/// Run the compiler in `root`, with the arguments given and `stdin` on its standard input.
pub fn curios(root: &Path, arguments: &[&str], stdin: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_curios"))
        .env_remove(CABINET)
        .current_dir(root)
        .args(arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("run the compiler");
    child
        .stdin
        .take()
        .expect("the command's stream is piped")
        .write_all(stdin.as_bytes())
        .expect("the program is written to the command");

    child.wait_with_output().expect("the compiler exits")
}

pub fn stdout(output: &Output) -> String {
    String::from_utf8_lossy(&output.stdout).into_owned()
}
