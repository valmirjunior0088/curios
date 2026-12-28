//! Where everything a build generates or fetches is kept.
//!
//! `.curios/` sits beside the governing root — the umbrella's manifest when one governs the invocation, the package's otherwise — and it is **the only generated directory in the tree**: member directories hold user files and nothing else.
//!
//! It holds what a command emits, a family for each target and one for documentation, beside the [cabinet](crate::Cabinet), which holds whole what is kept for reuse, each family in its own subtree rather than sharing one namespace:
//!
//! ```text
//! .curios/
//!   native/           json/serve        what `curios compile` emits for the native target
//!   browser/          json/serve/       what it emits for a browser: the page's directory
//!   documentation/    json/             what `curios document` emits
//!   cabinet/
//!     sources/        c1/<digest>/      materialized source trees, keyed by their manifest hash
//!     foreign/        f1/<digest>       fetched foreign modules, keyed by the hash they were accepted against
//!     objects/        <compiler>/       what one compiler filed, an object an address: a judged unit's
//!                       <address>/      `unit` file and the one it replaced, with the packs of the blobs
//!                                       they name; or an executable's precompiled payloads, a file a target
//!     compiler                          this machine's memo of the digest of the compiler running now,
//!                                       whose inode and change time are in the name a compiler files
//!                                       under here, so no copy of the cabinet has it
//! ```
//!
//! Two transient entries pass through the cabinet beside its families, each renamed into its place or removed: `staging.<pid>.<n>`, where `curios curate` and `curios pin` stage a delivery whose digest they have yet to compute, and a collection holds what it takes away until it has read the manifests again ([`Cabinet::staging`](crate::Cabinet::staging)), and `compiler.<pid>.part`, the memo as it is written.
//!
//! Separated because the alternative re-invites a collision that nesting otherwise removes: a hash has to be transformed to sit in a directory name at all — `c1:<digest>` most naturally becoming `c1/<digest>` — and a package legitimately named `c1` would then land on top of it.
//!
//! That tree is what a project gets when nothing points elsewhere. A cabinet named for every project a run sees (`CURIOS_CABINET`, which the command line reads) stands in for `cabinet/` whole — never for `native/`, `browser/` or `documentation/`, which belong to the package that declared them — so two projects pinning one revision materialize and compile it once, and a project shares, moves or clears what it keeps for reuse as one directory.
//!
//! A product's family is named for the target it is built for, as the manifest's `[foreign.<handle>.<target>]` tables name it, and every family of the cabinet is the plural of what it holds: sources, foreign modules and objects. A rename orphans entries under an old name rather than misreading them, since nothing looks in the old directory, so an existing tree rebuilds once; and a filing in the project's own cabinet takes away what no family of the running compiler holds, the orphans with it (`curios-verdict`'s `collect_project`).

#[cfg(test)]
mod tests;

use {
    crate::{Refused, Target},
    curios_common::{OsError, Report},
    std::{
        fs::{self, DirEntry, FileType},
        io,
        path::{Path, PathBuf},
    },
};

/// The generated directory itself.
pub const PRODUCTS: &str = ".curios";

/// The family of every package's documentation.
const DOCUMENTATION: &str = "documentation";

/// What a project's commands emit: a build of each executable for each target and each package's documentation, beside the project.
///
/// Named by the package that declared them, they belong to the project that built them and stay in its `.curios/` whatever cabinet it files into.
pub struct Products {
    /// The governing root — the umbrella's directory when one governs, the package's otherwise.
    project: PathBuf,
}

impl Products {
    /// The products of the project at `project`.
    pub fn at(project: PathBuf) -> Self {
        Self { project }
    }

    /// The products of the project at `project`, for a command that emits one: refused where a link stands in the way of any (`refuse_links`).
    pub fn opened(project: PathBuf) -> Result<Self, Box<Report>> {
        let products = Self::at(project);
        let elsewhere = "`--output` names another place for what a command emits";

        refuse_links(&products.directory(), |_| true, elsewhere)?;
        for family in products.families() {
            refuse_links(&family, |_| false, elsewhere)?;
        }

        Ok(products)
    }

    /// Where a build of an executable for `target` is written: a native executable's file, or a browser page's directory, nested under the package that declares it, beside the project.
    ///
    /// A package's name is the one identity in a compilation that cannot collide (law 2), so nesting by it removes the collision by construction — two members of one umbrella may both declare `serve` and nothing has to refuse it. Nesting also fixes the path *inside* `.curios/`: `<target>/<package>/<executable>` does not depend on what encloses the package, so joining an umbrella re-roots a build without renaming it.
    pub fn built(&self, target: Target, package: &str, executable: &str) -> PathBuf {
        self.directory()
            .join(target.spelled())
            .join(package)
            .join(executable)
    }

    /// Where a package's generated documentation is written: nested under the package, beside the project, for the reason an executable is.
    pub fn documentation(&self, package: &str) -> PathBuf {
        self.directory().join(DOCUMENTATION).join(package)
    }

    /// `.curios/` itself.
    pub fn directory(&self) -> PathBuf {
        self.project.join(PRODUCTS)
    }

    /// Every family of what a command emits, each where it stands: a build's for each target, and the documentation's. Beside them `.curios/` holds the project's own cabinet, and nothing else of its own.
    pub fn families(&self) -> Vec<PathBuf> {
        Target::ALL
            .into_iter()
            .map(|target| self.directory().join(target.spelled()))
            .chain([self.directory().join(DOCUMENTATION)])
            .collect()
    }
}

/// Refuse a link at `directory` or anywhere beneath it, `elsewhere` saying how what stands there is put in another place; a directory `passed` answers for is asked itself, and not listed.
///
/// **What this toolchain writes or takes away in a project stands in that project.** `git` checks out the links a commit holds, so a project may bring a `.curios/` that leads to its reader's own files, and what is filed would be written over them and what is collected taken from them. A link is refused whatever it leads to, since one to nothing leads to a directory as soon as somebody makes it.
///
/// Asked as a project is opened, again before its cabinet is collected, and again before what was built is written: a checkout puts a link over an ignored `.curios/` without asking.
pub fn refuse_links(
    directory: &Path,
    passed: impl Fn(&Path) -> bool,
    elsewhere: &str,
) -> Result<(), Box<Report>> {
    let unread = |at: &Path, error: &io::Error| {
        Refused::of("unreadable directory")
            .stating(OsError(error))
            .about_path(at)
    };
    // The directory to list at `at`, where it is one.
    let asked = |at: PathBuf, kind: io::Result<FileType>| match kind {
        Ok(kind) if kind.is_symlink() => Err(linked(&at, elsewhere)),
        Ok(kind) => Ok((kind.is_dir() && !passed(&at)).then_some(at)),
        Err(error) if out_of_reach(&error) => Ok(None),
        Err(error) => Err(unread(&at, &error)),
    };

    let kind = fs::symlink_metadata(directory).map(|metadata| metadata.file_type());
    let mut left = asked(directory.to_path_buf(), kind)?
        .into_iter()
        .collect::<Vec<_>>();
    while let Some(at) = left.pop() {
        let entries = match fs::read_dir(&at) {
            Ok(entries) => entries,
            // One that may be entered and not listed is refused: what stands in it is written through unseen.
            Err(error) => match fs::symlink_metadata(at.join(".")) {
                Err(entered) if out_of_reach(&entered) => continue,
                _ => return Err(unread(&at, &error)),
            },
        };
        // In the order of their names, so of two links one is named on every machine.
        let mut entries = entries
            .collect::<io::Result<Vec<_>>>()
            .map_err(|error| unread(&at, &error))?;
        entries.sort_by_cached_key(DirEntry::file_name);
        for entry in entries {
            left.extend(asked(entry.path(), entry.file_type())?);
        }
    }

    Ok(())
}

/// The refusal of the link at `at`, `elsewhere` saying how what stands there is put in another place.
fn linked(at: &Path, elsewhere: &str) -> Box<Report> {
    Refused::of("symbolic link")
        .stating("a command writes here, and removes what it wrote")
        .stating("a link leads both somewhere else")
        .stating("the project may have brought it, since `git` checks out links")
        .stating(elsewhere)
        .about_path(at)
}

/// Whether `error` says no command writes or removes anything at a path: nothing stands there, a file stands over it, or a directory over it may not be entered, as one a `sudo` left.
fn out_of_reach(error: &io::Error) -> bool {
    matches!(
        error.kind(),
        io::ErrorKind::NotFound | io::ErrorKind::NotADirectory | io::ErrorKind::PermissionDenied
    )
}
