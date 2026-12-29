//! Starting a package.
//!
//! What it produces is a package the rest of this crate already accepts — no template escapes the rules, and nothing here knows a rule the manifest parser does not.
//!
//! It writes every part a package has: a manifest, a library header, and one executable. A package can still be a program alone or a library alone — the manifest decides, and deleting either file says so — but *starting* one is not the moment to ask which, and a flag asking would only be answerable by somebody who already knows what the two are. Beside them goes a `.gitignore` for `.curios/`, since the one directory the toolchain generates is the one thing in a fresh package that should never be committed.

#[cfg(test)]
mod tests;

use {
    crate::{
        CompilerVersion, EXECUTABLE, LIBRARY, MANIFEST, PRODUCTS, Refused, anything_at,
        package_name, umbrella_over,
    },
    curios_common::{Flush, OsError, Report},
    std::{
        fs::{self, File},
        io::Write,
        path::{Path, PathBuf},
    },
};

/// Scaffold a package in `directory`, named after it, `flush` asking the disk for each file.
///
/// The name comes from the directory rather than from a second argument, because a package's name is the one thing it must declare for itself and offering two places to say it invites them to disagree. It is checked before anything is written: a directory half-populated with a manifest nothing can parse is worse than no directory at all.
pub fn scaffold(directory: &Path, flush: Flush) -> Result<Vec<PathBuf>, Box<Report>> {
    let name = directory
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .ok_or_else(|| {
            Refused::of("invalid name")
                .stating("this path names no package")
                .stating("a package is named after the directory it is started in")
                .about_path(directory)
        })?;

    // The same predicate the manifest parser applies, rather than a second opinion about what a name may be.
    package_name(&name).map_err(|refused| refused.about_path(directory))?;

    let manifest = directory.join(MANIFEST);
    if anything_at(&manifest) {
        return Err(Refused::of("directory in use")
            .stating(format_args!("this directory already holds a `{MANIFEST}`"))
            .stating("`new` starts a package and adopts none")
            .about_path(directory));
    }

    let library = directory.join(LIBRARY);
    let program = directory.join(EXECUTABLE);
    let ignore = directory.join(IGNORE);

    // Every file it would write is checked before any is, for the same reason as the manifest: a file that is already there is the user's, and `new` writes rather than adopts.
    for (path, name) in [
        (&library, LIBRARY),
        (&program, EXECUTABLE),
        (&ignore, IGNORE),
    ] {
        if anything_at(path) {
            return Err(Refused::of("directory in use")
                .stating(format_args!("this directory already holds a `{name}`"))
                .stating("`new` writes one and adopts none")
                .about_path(directory));
        }
    }

    fs::create_dir_all(directory).map_err(|error| {
        Refused::of("unwritable directory")
            .stating(OsError(&error))
            .about_path(directory)
    })?;

    let compiler = match umbrella_over(directory)? {
        Some(_) => String::new(),
        None => format!("compiler = \"{}\"\n", CompilerVersion::current()),
    };
    // The program reads its own library rather than printing a literal, so the two files it starts with demonstrate the one thing a package *is*: a namespace mounted at its declared name. Neither file is named after the package, which is what keeps `use /hello/{message}` from reading `hello` twice for two different things.
    let files = [
        (&manifest, format!("name = {name:?}\n{compiler}")),
        (
            &library,
            "use /std/{Str}\n\npub def message: Str =\n    \"Hello, world!\";\n".to_string(),
        ),
        (
            &program,
            format!("use /std/{{Fmt}}\nuse /{name}/{{message}}\n\nFmt/print(\"%\\n\")(message)\n"),
        ),
        (&ignore, format!("/{PRODUCTS}/\n")),
    ];
    // All of them or none: one left behind would have the next asking refused for what stands there. Each is this command's own to take away, having been created where nothing stood.
    let mut written = Vec::new();
    for (path, contents) in &files {
        if let Err(refused) = write(path, contents, flush) {
            for path in written {
                let _ = fs::remove_file(path);
            }

            return Err(refused);
        }
        written.push(path);
    }

    // In the order they were written, which is the order a reader wants them: the directory that now exists, then what is in it.
    Ok(vec![
        directory.to_path_buf(),
        manifest,
        library,
        program,
        ignore,
    ])
}

/// The ignore file a scaffolded package starts with, holding `.curios/` and nothing else.
const IGNORE: &str = ".gitignore";

/// One scaffolded file, created where nothing stands: whatever is at its path is the user's, a link that leads nowhere as much as a file, and is neither written over nor written through.
///
/// One the disk could not keep is taken away.
fn write(path: &Path, contents: &str, flush: Flush) -> Result<(), Box<Report>> {
    File::create_new(path)
        .and_then(|mut file| {
            file.write_all(contents.as_bytes())
                .and_then(|()| flush(&file))
                .inspect_err(|_| {
                    let _ = fs::remove_file(path);
                })
        })
        .map_err(|error| {
            Refused::of("unwritable file")
                .stating(OsError(&error))
                .about_path(path)
        })
}
