//! The one way a delivery comes in: what a manifest names from outside its package, a tree at a revision of a repository or a module at an address, fetched, held to what a delivered tree may hold, hashed as it is read, described, judged by its asker, and filed under the digest it has — by one owner, which `curate` and `pin` both ask.
//!
//! **One owner, so one rule.** Each of the two once had its own way through — its own staging, its own refusals, its own order of hashing and filing — so a rule one kept the other did not. Here a delivery is the same steps whoever asks for it: [`deliver_tree`] and [`deliver_module`] answer the digest, and the asker does what is its own with it: `curate` holds it to the row's pin, through the judgment it hands in, before anything is filed or a tree's files are written, and `pin`, which has nothing to judge it by, writes it into the row.
//!
//! **Why fetching lives here and nowhere else.** Opacity is a compiler property — it compares a `rev` and never interprets one — and interpretation is exactly what turning a revision into bytes requires. Putting it in the cabinet's tool is a decision rather than a concession, because acceptance is by hash: *any* transport may deliver the bytes, an untrusted one included, and a delivery that fails its hash is refused regardless of who fetched it. A separate fetcher layered above this would double the tooling for zero integrity gain. The compiler itself never fetches.
//!
//! That same argument picks the transports: programs already on the developer's machine, shelled out to — `git` for a package tree, `curl` or `wget` for a foreign module. A second implementation of the git protocol vendored into this workspace would buy nothing the hash does not already guarantee, while owning an authentication story — ssh keys, credential helpers, private remotes — that the one already installed handles; an HTTP client would buy no more, against proxy and certificate configuration the installed one already reads. Two fetchers rather than one because neither is universally present and choosing between them would be arbitrary.
//!
//! **A delivered tree is the files of its commit, and nothing of how they arrived.** The commit is fetched into a bare repository beside the tree and read from it, each file the blob that was committed, and the repository is dropped with the staging: an object store differs run to run, so hashing it would make the criterion unreproducible and the cabinet key meaningless, and a checkout would make the files what the machine's configuration makes of them. This is not something the scheme could state, because the scheme hashes whatever it is handed; it is a fact about what a delivery hands it.
//!
//! **Judged before it is written out, where its asker has a pin, and filed under the digest it has.** The digest is computed as the delivery is read — a tree's from the object store, a module's from the file its transport fetched — so a delivery `curate` refuses by its pin is never filed, and goes with the staging. What is filed holds bytes that hash to its name by construction: a module is the file that was hashed, and a tree is hashed again as it was written, which a file system that respells a name or takes two names for one changes. What `pin` refuses of a tree it filed, a manifest that names another package or a row its hash does not cover, is read from what was fetched, since another command may take away what is filed, and leaves an entry nothing reaches, which the cabinet takes away as a filing command ends.

#[cfg(test)]
mod tests;

use {
    crate::{
        Address, Cabinet, FileHash, PRODUCTS, REPOSITORY_SIGNS, Refused, Row, Target, TreeHash,
        TreeHashing, masked, plain,
    },
    curios_common::{Code, OsError, Report, Unfed, Unstarted, open_file},
    curios_unicode::{canonical_decomposition, case_folding},
    std::{
        collections::{BTreeMap, BTreeSet, btree_map},
        fs::{self, File},
        io::{self, BufRead, BufReader, Read, Write},
        panic,
        path::{Path, PathBuf},
        process::{self, Command, ExitStatus, Output, Stdio},
        str, thread,
    },
};

/// What whoever narrates a delivery is told of it, in the order it happens: asked, arrived, described, filed. A delivery that stops says nothing more: how far it came says whether its transport failed or a rule refused what it brought.
#[derive(Debug, Clone, Copy)]
pub enum Delivering<'a> {
    /// The transport is about to be asked for what stands at this address.
    Asked(&'a Address),
    /// It delivered, and nothing has judged what it brought yet.
    Arrived,
    /// What a module turned out to be, said before anything believes the digest derived from it. A tree is described by nothing a narrator says.
    Described(&'a Probe),
    /// It is in the cabinet, under the digest it has.
    Filed,
}

/// Deliver `rev` of the repository at `url`: fetched, read from its commit, hashed as it is read, held by `judged` before a file of it is written, written, and filed under the digest it has, which is answered beside what `read` makes of the tree as it was written, before it is filed: from there on another command may take it away. A refusal of the delivery stands at `written`, the row that asked for it, and `told` hears each step.
///
/// **What was written is hashed again**, and refused where it hashes otherwise than the commit did: a file system that respells a name or takes two of the commit's paths for one writes another tree than the commit names, and the cabinet holds bytes under their own digest alone.
pub fn deliver_tree<T>(
    cabinet: &Cabinet,
    url: &Address,
    rev: &str,
    written: &Row,
    judged: impl FnOnce(&TreeHash) -> Result<(), Box<Report>>,
    read: impl FnOnce(&Path) -> T,
    mut told: impl FnMut(Delivering<'_>),
) -> Result<(TreeHash, T), Box<Report>> {
    staged(cabinet, |staging| {
        told(Delivering::Asked(url));
        let Transported { git, files } =
            transport_tree(staging, url, rev, || told(Delivering::Arrived))
                .map_err(|refused| written.refuse(refused))?;
        let hash = git
            .hashed(&files)
            .map_err(|refused| written.refuse(refused))?;
        judged(&hash)?;

        let tree = staging.join("tree");
        fs::create_dir(&tree).map_err(|error| {
            written.refuse(
                Refused::of("unwritable cabinet")
                    .stating(format_args!("`{}` could not be made", tree.display()))
                    .stating(OsError(&error)),
            )
        })?;
        git.write(&files, &tree)
            .map_err(|refused| written.refuse(refused))?;
        let held = TreeHash::of(&tree)?;
        if held != hash {
            return Err(written.refuse(
                Refused::of("unwritable cabinet")
                    .stating("this file system does not keep the names the commit gives its files")
                    .stating(format_args!("git: `{url}`"))
                    .stating(format_args!("rev: `{rev}`"))
                    .stating(format_args!("obtained: {}", Code(&held)))
                    .stating(format_args!("expected: {}", Code(&hash)))
                    .stating("some file systems respell a name, as HFS+ does")
                    .stating("some take two names for one, by ignoring case"),
            ));
        }
        let read = read(&tree);
        file(
            &tree,
            &cabinet.source(&hash),
            &staging.join("altered"),
            || cabinet.tree(&hash).is_ok(),
        )?;
        told(Delivering::Filed);

        Ok((hash, read))
    })
}

/// Deliver the module at `url`, for `target`: fetched, hashed as it is read, described, held by `judged`, and filed under the digest it has, which is answered. `subject` names it as a refusal of the fetch says it; a refusal stands at `written`, the row that asked for it, and `told` hears each step.
pub fn deliver_module(
    cabinet: &Cabinet,
    url: &Address,
    target: Target,
    subject: &str,
    written: &Row,
    judged: impl FnOnce(&FileHash) -> Result<(), Box<Report>>,
    mut told: impl FnMut(Delivering<'_>),
) -> Result<FileHash, Box<Report>> {
    staged(cabinet, |staging| {
        let module = staging.join("module");
        told(Delivering::Asked(url));
        transport_module(&module, url, subject).map_err(|refused| written.refuse(refused))?;
        told(Delivering::Arrived);

        let unreadable = |error: io::Error| {
            written.refuse(
                Refused::of("unreadable file")
                    .stating(format_args!(
                        "what was fetched from `{url}` could not be read"
                    ))
                    .stating(OsError(&error)),
            )
        };
        let hash = File::open(&module)
            .and_then(FileHash::of_reader)
            .map_err(unreadable)?;
        told(Delivering::Described(
            &Probe::of(module.clone(), true, target).map_err(unreadable)?,
        ));
        judged(&hash)?;
        file(
            &module,
            &cabinet.foreign(&hash),
            &staging.join("altered"),
            || cabinet.module(&hash).is_ok(),
        )?;
        told(Delivering::Filed);

        Ok(hash)
    })
}

/// Run `work` in a directory of the cabinet it claims, and remove that directory however the work ends: a delivery's, or a collection's of what it takes away.
///
/// **Claimed, never cleared.** The directory is made where none stands, under a name nothing else holds — this process's id and a count — so two at once, in two processes or in two threads of one, never stage in one place, and none removes what another is fetching into. A name that stands already, a crashed process's under a reused id among them, is passed over for the next.
///
/// The work's refusal is the answer where it is refused; where it succeeded, a staging that could not be removed is refused, since it stays in the cabinet: in a project's own until a collection a day later, and in a named one until whoever named it clears it.
pub fn staged<T>(
    cabinet: &Cabinet,
    work: impl FnOnce(&Path) -> Result<T, Box<Report>>,
) -> Result<T, Box<Report>> {
    let mut claim = 0_u64;
    let staging = loop {
        let staging = cabinet.staging(&format!("{}.{claim}", process::id()));
        if let Some(parent) = staging.parent() {
            fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
        }
        match fs::create_dir(&staging) {
            Ok(()) => break staging,
            Err(error) if error.kind() == io::ErrorKind::AlreadyExists => claim += 1,
            Err(error) => return Err(unwritable(&staging, &error)),
        }
    };

    let worked = work(&staging);
    let removed = fs::remove_dir_all(&staging);
    let worked = worked?;
    removed.map_err(|error| unwritable(&staging, &error))?;

    Ok(worked)
}

/// File what was staged at `staged` at `placed`, the place of the digest it was just found to have, `held` answering whether the cabinet holds that digest already.
///
/// Another delivery may have filed the same digest meanwhile. Content-addressed means they are the same bytes, so losing the race costs nothing but the work, and what was staged goes with the staging. An entry that stands there and no longer hashes to its name is moved to `aside`, in this delivery's own staging, which goes with it, and what was staged is filed in its place.
///
/// **A collection stops none of it.** One may take what stands there, or the directory over it, between any two of these steps, so a step that met something gone is taken again, for as long as what was staged stands.
fn file(
    staged: &Path,
    placed: &Path,
    aside: &Path,
    held: impl Fn() -> bool,
) -> Result<(), Box<Report>> {
    loop {
        if let Some(parent) = placed.parent() {
            fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
        }
        let Err(error) = fs::rename(staged, placed) else {
            return Ok(());
        };

        let error = match fs::symlink_metadata(placed) {
            Ok(_) if held() => return Ok(()),
            Ok(_) => match fs::rename(placed, aside) {
                Ok(()) => continue,
                Err(error) => error,
            },
            // What the rename met there has gone since.
            Err(_)
                if matches!(
                    error.kind(),
                    io::ErrorKind::AlreadyExists | io::ErrorKind::DirectoryNotEmpty
                ) =>
            {
                continue;
            }
            Err(_) => error,
        };
        if error.kind() != io::ErrorKind::NotFound || fs::symlink_metadata(staged).is_err() {
            return Err(unwritable(placed, &error));
        }
    }
}

/// What one fetcher's invocation settles: `None` where it is not on `PATH` and the next may be tried, `Some` where it ran and its outcome is the answer.
///
/// **Absent and failed are different failures, and only the first is a reason to look further.** A 404 or a refused connection is what this invocation found; asking a second program would either find the same thing or find something else and hide the disagreement.
fn attempted(
    program: &str,
    attempt: io::Result<Output>,
    subject: &str,
    url: &Address,
) -> Option<Result<(), Refused>> {
    match attempt {
        Err(error) if error.kind() == io::ErrorKind::NotFound => None,
        Err(error) => Some(Err(Refused::of("fetcher not run")
            .stating(format_args!("`{program}` could not be run"))
            .stating(Unstarted(&error)))),
        Ok(output) if output.status.success() => Some(Ok(())),
        Ok(output) => Some(Err(Refused::of("fetch failed")
            .stating(format_args!(
                "{subject} could not be fetched from `{url}` with `{program}`"
            ))
            .stating(masked(String::from_utf8_lossy(&output.stderr).trim())))),
    }
}

/// Ask the first fetcher on `PATH` for `url`, into `scratch`.
///
/// The address follows `--`, so it is read as one whatever it begins with, and a `url` that names nothing is refused by the fetcher, as one that cannot be reached is.
///
/// Two of them because neither is universally installed and both are ubiquitous enough that demanding a particular one would be arbitrary — the same reasoning that shells out at all rather than vendoring a client.
///
/// `subject` names what is being fetched, since the two who ask describe it differently: `curate` knows the package a row was declared by, and `curios pin` is being handed the row that does not exist yet.
fn transport_module(scratch: &Path, url: &Address, subject: &str) -> Result<(), Refused> {
    let curl = Command::new("curl")
        .args([
            "--location",
            "--fail",
            "--silent",
            "--show-error",
            // An address names one module, and `[1-3]` in one is no list of three.
            "--globoff",
            "--output",
        ])
        .arg(scratch)
        .args(["--", url.written()])
        .output();

    if let Some(outcome) = attempted("curl", curl, subject, url) {
        return outcome;
    }

    // `wget` follows redirects and fails on an HTTP error rather than saving the error page without being asked, so it needs neither of curl's first two flags. It says what went wrong and nothing of how far it is, where `--quiet` would say neither.
    let wget = Command::new("wget")
        .args(["--no-verbose", "--output-document"])
        .arg(scratch)
        .args(["--", url.written()])
        .output();

    if let Some(outcome) = attempted("wget", wget, subject, url) {
        return outcome;
    }

    Err(Refused::of("no fetcher")
        .stating(format_args!("{subject} is fetched from `{url}`"))
        .stating("neither `curl` nor `wget` is on `PATH`")
        .stating("install either one, and this toolchain fetches through it"))
}

/// Ask `git` for `rev` of `url`, fetched into `scratch`, and list the files of the commit it names, sorted by path as [`TreeHashing`] takes them, beside the `git` that reads their blobs.
///
/// **The tree is read from its commit and never checked out.** A checkout follows the configuration of the machine that makes it — its line endings, the filters a repository's attributes name, `core.symlinks` — so one commit would hash otherwise on another machine, and a pin would hold on one alone. Fetched into a bare repository, with no work tree and no index, and read from its object store, each file is the blob that was committed; how the user reaches a remote and signs in to it, which is the rest of their configuration, stays theirs.
///
/// **No value reaches `git` as an option.** Every operand follows `--end-of-options`, so a `url` or a `rev` is read as what it is whatever it begins with, and one that names nothing is refused by the fetch, as a revision the remote does not hold is.
///
/// `arrived` is called once the commit has been fetched, before its tree is read: what the tree holds is judged of what arrived, and a refusal of it is no failure of the transport.
fn transport_tree(
    scratch: &Path,
    url: &Address,
    rev: &str,
    arrived: impl FnOnce(),
) -> Result<Transported, Refused> {
    let git = Git::in_(scratch)?;
    git.run(&["init", "--quiet", "--bare"])?;

    // A shallow fetch of the one revision is what this wants, and what it brought is `FETCH_HEAD` — which is the pin whether it named an object, a branch or a tag, and the only spelling that is.
    let commit = match git.fetch(&["--depth", "1"], url, rev, &[rev]) {
        Ok(_) => git.commit("FETCH_HEAD", rev, url)?,

        // A server may decline to serve one revision by object name, and the whole history is the fallback rather than the default because it is the thing worth not transferring. Its branches and tags are fetched under their own names, so the revision is resolved against them *by name*, never through `FETCH_HEAD`: a fetch of several refs points it at whichever came first, so reaching for it here would deliver another revision for any pin the shallow fetch could not serve — including one naming a revision that does not exist, which would report a wrong `rev` as a delivery disagreeing with its `hash`.
        //
        // What `git` said of the one revision goes with a refusal after the second fetch: a commit that no branch or tag holds, and that the server declined to hand out by its name, is a revision with no mistake in it.
        Err(declined) => {
            git.fetch(
                &[],
                url,
                rev,
                &["+refs/heads/*:refs/heads/*", "+refs/tags/*:refs/tags/*"],
            )?;
            git.commit(rev, rev, url).map_err(|missed| {
                // The first says what was fetched, which the miss has said already.
                let (_, reasons) = declined.said.into_parts();
                reasons.into_iter().skip(1).fold(
                    missed.stating(format_args!("asked for `{rev}` alone first, `git` said")),
                    Refused::stating,
                )
            })?
        }
    };

    arrived();

    let mut files = git.files(&commit, url, rev)?;
    files.sort_by(|left, right| left.path.cmp(&right.path));

    Ok(Transported { git, files })
}

/// What a tree's transport brought: the `git` that reads its object store, and the files of the commit it fetched, sorted by path.
struct Transported {
    git: Git,
    files: Vec<Committed>,
}

/// A file of a fetched commit: its path from the tree's root, checked, and the blob it holds.
struct Committed {
    path: String,
    blob: String,
}

/// The `git` a delivery runs: in the directory it stages in, on the bare repository beside the tree it writes, and without the variables by which whoever started this process tells `git` which repository is its own.
///
/// **`git` inherits the environment, and sets `GIT_DIR` for what it runs itself** — a hook of a linked worktree, `git rebase --exec` — so a delivery started there would work on that repository: fetch into it, check out over its index, move its `HEAD`. The variables dropped are the ones `git rev-parse --local-env-vars` names, which is `git`'s own list of what says where a repository is, rather than one kept here by hand, but for the three that carry configuration, which says how the user reaches a remote and signs in to it.
struct Git {
    directory: PathBuf,
    removed: Vec<String>,
}

impl Git {
    /// The `git` that runs in `directory`, its repository there under `repository`.
    fn in_(directory: &Path) -> Result<Self, Refused> {
        let listed = output(
            Command::new("git")
                .current_dir(directory)
                .args(["rev-parse", "--local-env-vars"]),
            "rev-parse --local-env-vars",
        )?;
        let removed = printed(listed, "rev-parse --local-env-vars")?
            .lines()
            .filter(|variable| !CONFIGURATION.contains(variable))
            .map(str::to_string)
            .collect();

        Ok(Self {
            directory: directory.to_path_buf(),
            removed,
        })
    }

    /// `git`, its repository named and its environment cleared, ready for `arguments`.
    fn command(&self, arguments: &[&str]) -> Command {
        let mut command = Command::new("git");
        command
            .current_dir(&self.directory)
            .args(["--git-dir", REPOSITORY])
            .args(arguments);
        for variable in &self.removed {
            command.env_remove(variable);
        }

        command
    }

    /// Run `git` with `arguments`, answering what it printed.
    fn run(&self, arguments: &[&str]) -> Result<Vec<u8>, Refused> {
        output(&mut self.command(arguments), &arguments.join(" "))
    }

    /// Fetch `refs` of the repository at `url`, by `options`, for what `rev` names: a refusal says what was fetched from where, as a row states it, and why in `git`'s own words. No reader wrote the command.
    fn fetch(
        &self,
        options: &[&str],
        url: &Address,
        rev: &str,
        refs: &[&str],
    ) -> Result<(), Refused> {
        let asked = [
            &["fetch", "--quiet"][..],
            options,
            &["--end-of-options", url.written()],
            refs,
        ]
        .concat();
        let fetched = self
            .command(&asked)
            .stdin(Stdio::null())
            .output()
            .map_err(|error| not_run("fetch", &error))?;

        match fetched.status.success() {
            true => Ok(()),
            false => Err(ended(
                Refused::of("fetch failed").stating(format_args!(
                    "`{rev}` could not be fetched from `{url}` with `git`"
                )),
                fetched.status,
                &fetched.stderr,
            )),
        }
    }

    /// The commit `name` names in the repository, peeled from a tag where it names one: where the fetch left what `rev` names, by which a miss is told.
    ///
    /// **`git` keeps a miss and a failure apart, and so does this.** Under `--verify --quiet` a name that resolves to no commit ends it with 1, a miss told in the delivery's words; a repository it cannot read ends it with another status, told in its own. It ends with 1 as well where the name leads to an object whose bytes are not the ones it is named by, and says so, which the miss is told with.
    fn commit(&self, name: &str, rev: &str, url: &Address) -> Result<String, Refused> {
        let peeled = format!("{name}^{{commit}}");
        let spelled = "rev-parse --verify --quiet";
        let resolved = self
            .command(&[
                "rev-parse",
                "--verify",
                "--quiet",
                "--end-of-options",
                &peeled,
            ])
            .stdin(Stdio::null())
            .output()
            .map_err(|error| not_run(spelled, &error))?;

        match resolved.status.code() {
            Some(0) => Ok(printed(resolved.stdout, spelled)?.trim().to_string()),
            Some(1) => {
                let missed = Refused::of("fetch failed")
                    .stating(format_args!("`{rev}` names no commit fetched from `{url}`"));

                Err(match String::from_utf8_lossy(&resolved.stderr).trim() {
                    "" => missed,
                    said => missed.stating(masked(said)),
                })
            }
            _ => Err(failed(spelled, resolved.status, &resolved.stderr)),
        }
    }

    /// Every file of `commit`'s tree, each refused where it is no file a delivered tree may hold, any two whose paths a file system may take for one ([`clashing`]), a `.curios` ([`products_in`]), and any that show `git` a repository ([`repository_in`]).
    fn files(&self, commit: &str, url: &Address, rev: &str) -> Result<Vec<Committed>, Refused> {
        let listed = self.run(&[
            "ls-tree",
            "-r",
            "-z",
            "--full-tree",
            "--end-of-options",
            commit,
        ])?;
        let holding =
            |path: &str| format!("the tree fetched from `{url}` at `{rev}` holds `{path}`");

        let files = listed
            .split(|&byte| byte == 0)
            .filter(|entry| !entry.is_empty())
            .map(|entry| {
                let (head, path) = entry
                    .iter()
                    .position(|&byte| byte == b'\t')
                    .map(|tab| (&entry[..tab], &entry[tab + 1..]))
                    .ok_or_else(|| unlisted(entry))?;
                let path = str::from_utf8(path).map_err(|_| {
                    Refused::of("invalid name")
                        .stating(format_args!(
                            "the name of a file is not UTF-8: `{}`",
                            String::from_utf8_lossy(path)
                        ))
                        .stating(format_args!("git: `{url}`"))
                        .stating(format_args!("rev: `{rev}`"))
                        .stating("a tree's hash covers its files' names, and reads them as UTF-8")
                })?;
                if let Err(unplain) = plain(path) {
                    return Err(Refused::of("invalid path")
                        .stating(holding(path))
                        .stating(unplain)
                        .stating(
                            "a delivered tree names each file by its path from the tree's root",
                        ));
                }

                match str::from_utf8(head)
                    .map_err(|_| unlisted(entry))?
                    .split(' ')
                    .collect::<Vec<_>>()[..]
                {
                    ["100644" | "100755", "blob", blob] => Ok(Committed {
                        path: path.to_string(),
                        blob: blob.to_string(),
                    }),
                    ["120000", "blob", _] => Err(Refused::of("symbolic link")
                        .stating(holding(path))
                        .stating("a delivered tree may hold none")
                        .stating("following one reaches outside the tree")
                        .stating("where one leads depends on where the tree is unpacked")),
                    ["160000", "commit", _] => Err(Refused::of("submodule")
                        .stating(holding(path))
                        .stating("a delivered tree may hold none")
                        .stating("a submodule's files are those of another repository")
                        .stating("the tree's hash does not cover them")),
                    _ => Err(unlisted(entry)),
                }
            })
            .collect::<Result<Vec<_>, _>>()?;

        if let Some(clash) = clashing(&files) {
            let [first, second] = clash.files;
            let [one, other] = clash.places;
            let refused = Refused::of("path collision");
            let (refused, rule) = match one == other {
                true => (
                    refused.stating(format_args!(
                        "the tree holds two entries of one name: `{one}`"
                    )),
                    "a path names one file or one directory",
                ),
                false => (
                    match case_folded(one) == case_folded(other) {
                        true => refused.stating(format_args!(
                            "where case is ignored, these are one name: `{one}` and `{other}`"
                        )),
                        // The two may print alike, so each is told by its scalars as well.
                        false => refused
                            .stating(format_args!(
                                "some file systems take these for one name: `{one}` and `{other}`"
                            ))
                            .stating(format_args!(
                                "the first is written `{}`, and the second `{}`",
                                one.escape_default(),
                                other.escape_default()
                            )),
                    },
                    "a delivered tree has to fit any machine, so it holds no such pair",
                ),
            };
            return Err(refused
                .stating(format_args!("git: `{url}`"))
                .stating(format_args!("rev: `{rev}`"))
                .stating(format_args!("the tree holds: `{first}`"))
                .stating(format_args!("and: `{second}`"))
                .stating(rule));
        }

        if let Some(place) = products_in(&files) {
            return Err(Refused::of("products in a tree")
                .stating(holding(place))
                .stating("a delivered tree may hold none")
                .stating(format_args!(
                    "`{PRODUCTS}` is what the toolchain makes of a package"
                ))
                .stating("a package is delivered as its sources")
                .stating("its author has to remove this from the commit"));
        }

        if let Some(signs) = repository_in(&files) {
            let spelled = signs
                .iter()
                .map(|sign| format!("`{sign}`"))
                .collect::<Vec<_>>()
                .join(" and ");
            return Err(Refused::of("repository in a tree")
                .stating(format_args!(
                    "the tree fetched from `{url}` at `{rev}` holds {spelled}"
                ))
                .stating("a delivered tree may hold none")
                .stating("a package is delivered as its sources")
                .stating("its author has to remove this from the commit"));
        }

        Ok(files)
    }

    /// The hash of `files` as their blobs read, in the order they are listed: what the tree hashes to as it was committed, with no file held whole and none written.
    fn hashed(&self, files: &[Committed]) -> Result<TreeHash, Refused> {
        let hashing = self.blobs(files, TreeHashing::new(), |hashing, file, size, blob| {
            hashing
                .file(&file.path, size, blob)
                .map_err(|unfed| match unfed {
                    Unfed::Unread(error) => Stopped::Refused(unread(&error)),
                    Unfed::Misframed => Stopped::Short(file),
                })
        })?;

        Ok(hashing.hash())
    }

    /// Write each of `files` into `tree` as the blob it was committed as: no filter, conversion or attribute stands between the two.
    ///
    /// Each file is created where nothing stands yet, so two paths this file system takes for one by a rule [`clashing`] does not hold them to are refused rather than one written over the other. Its mode is not written: the hash covers each file's path and contents and nothing else, so a mode the cabinet kept would be whichever delivery of one digest was filed first.
    fn write(&self, files: &[Committed], tree: &Path) -> Result<(), Refused> {
        let unwritable = |path: &Path, error: io::Error| {
            Refused::of("unwritable cabinet")
                .stating(format_args!("`{}` could not be written", path.display()))
                .stating(OsError(&error))
        };

        // What the staging holds already was written from this tree: `clashing` let two paths by that this file system takes for one, whole or as one's directory.
        let taken = |file: &Committed| {
            Refused::of("path collision")
                .stating(format_args!(
                    "this file system takes this path and another for one name: `{}`",
                    file.path
                ))
                .stating("the package's author has to rename one of the two")
        };

        self.blobs(files, (), |(), file, _, blob| {
            let at = tree.join(&file.path);
            if let Some(parent) = at.parent() {
                fs::create_dir_all(parent).map_err(|error| match error.kind() {
                    io::ErrorKind::AlreadyExists | io::ErrorKind::NotADirectory => taken(file),
                    _ => unwritable(parent, error),
                })?;
            }
            let mut created = File::create_new(&at).map_err(|error| match error.kind() {
                io::ErrorKind::AlreadyExists => taken(file),
                _ => unwritable(&at, error),
            })?;
            io::copy(blob, &mut created).map_err(|error| unwritable(&at, error))?;

            Ok(())
        })
    }

    /// The blob of each of `files`, in their order, handed to `each` as a reader of the size `git` announced for it, beside what `each` answered of the one before: the one place `git cat-file --batch` is spoken, its answers held to what was asked, each the file's blob and read to the size announced. `each` reads what it is handed to its end, so a reader left short is an answer that ended short.
    fn blobs<'f, A>(
        &self,
        files: &'f [Committed],
        start: A,
        mut each: impl FnMut(A, &'f Committed, u64, &mut dyn Read) -> Result<A, Stopped<'f>>,
    ) -> Result<A, Refused> {
        let mut child = self
            .command(&["cat-file", "--batch"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .map_err(|error| not_run("cat-file --batch", &error))?;
        let (Some(mut asked), Some(answered)) = (child.stdin.take(), child.stdout.take()) else {
            unreachable!("both streams are piped above");
        };

        // `git` answers as it is asked, so the asking runs beside the reading: written whole first, a tree larger than the pipe holds would leave each waiting on the other.
        let read = thread::scope(|scope| {
            // Where it is not started its end of the pipe goes with it, so `git` reads an end and is waited for below.
            let asking = thread::Builder::new()
                .spawn_scoped(scope, move || {
                    files
                        .iter()
                        .try_for_each(|file| writeln!(asked, "{}", file.blob))
                })
                .map_err(|error| {
                    Stopped::Refused(
                        Refused::of("fetch failed")
                            .stating("`git cat-file --batch` could not be asked for the files of the tree")
                            .stating(Unstarted(&error)),
                    )
                })?;
            let mut answered = BufReader::new(answered);

            let mut folded = start;
            for file in files {
                let mut header = String::new();
                let read = answered
                    .read_line(&mut header)
                    .map_err(|error| Stopped::Refused(unread(&error)))?;
                if read == 0 {
                    return Err(Stopped::Ended(file));
                }
                let size = match header.trim_end().split(' ').collect::<Vec<_>>()[..] {
                    [blob, "blob", size] if blob == file.blob => size.parse::<u64>().ok(),
                    _ => None,
                }
                .ok_or_else(|| {
                    Stopped::Refused(Refused::of("fetch failed").stating(format_args!(
                        "`git cat-file` answered `{}` for `{}`",
                        header.trim_end(),
                        file.path
                    )))
                })?;

                let mut blob = (&mut answered).take(size);
                folded = each(folded, file, size, &mut blob)?;
                let left = blob.limit();
                let mut newline = [0; 1];
                let whole = left == 0
                    && match answered.read_exact(&mut newline) {
                        Ok(()) => newline == *b"\n",
                        Err(error) if error.kind() == io::ErrorKind::UnexpectedEof => false,
                        Err(error) => return Err(Stopped::Refused(unread(&error))),
                    };
                if !whole {
                    return Err(Stopped::Short(file));
                }
            }

            asking
                .join()
                .unwrap_or_else(|payload| panic::resume_unwind(payload))
                .map_err(|error| {
                    Stopped::Refused(
                        Refused::of("fetch failed")
                            .stating(
                                "could not ask `git cat-file --batch` for every file of the tree",
                            )
                            .stating(OsError(&error)),
                    )
                })?;

            Ok(folded)
        });

        let finished = child
            .wait_with_output()
            .map_err(|error| not_run("cat-file --batch", &error))?;

        match (read, finished.status.success()) {
            (Ok(folded), true) => Ok(folded),
            (Ok(_), false) => Err(failed(
                "cat-file --batch",
                finished.status,
                &finished.stderr,
            )),
            (Err(Stopped::Ended(file) | Stopped::Short(file)), false) => {
                Err(
                    failed("cat-file --batch", finished.status, &finished.stderr)
                        .stating(format_args!("it was asked for `{}`", file.path)),
                )
            }
            (Err(Stopped::Ended(file)), true) => {
                Err(Refused::of("fetch failed").stating(format_args!(
                    "`git cat-file --batch` ended before it answered for `{}`",
                    file.path
                )))
            }
            (Err(Stopped::Short(file)), true) => {
                Err(Refused::of("fetch failed").stating(format_args!(
                    "`git cat-file` ended `{}` short of what it announced",
                    file.path
                )))
            }
            (Err(Stopped::Refused(refused)), _) => Err(refused),
        }
    }
}

/// Two files of a tree that a file system may not hold side by side, and the place each has in the tree where they clash: the file itself, or a directory over it.
struct Clash<'f> {
    files: [&'f str; 2],
    places: [&'f str; 2],
}

/// The first two of `files` that clash: a place of one, itself or a directory over it, and a place of the other are one once [`folded`], where they are spelled apart or are not both directories. Asked of the names alone, so the answer is one on every machine, whatever its file system would have made of them.
fn clashing(files: &[Committed]) -> Option<Clash<'_>> {
    let mut held = BTreeMap::<String, (&str, bool, &str)>::new();

    for file in files {
        let path = file.path.as_str();
        for (place, directory) in places(path) {
            match held.entry(folded(place)) {
                btree_map::Entry::Vacant(vacant) => {
                    vacant.insert((place, directory, path));
                }
                btree_map::Entry::Occupied(occupied) => {
                    let &(standing, over, first) = occupied.get();
                    if standing != place || !(over && directory) {
                        return Some(Clash {
                            files: [first, path],
                            places: [standing, place],
                        });
                    }
                }
            }
        }
    }

    None
}

/// Each place `path` has in its tree, and whether it is a directory: every directory over the file, then the file itself.
fn places(path: &str) -> impl Iterator<Item = (&str, bool)> {
    path.match_indices('/')
        .map(|(end, _)| (&path[..end], true))
        .chain([(path, false)])
}

/// `place` as every spelling of it that a file system may take for it is: its case folded and each letter spelled one way, as Unicode matches two texts by their canonical decompositions whatever their case. It is decomposed before case is folded, since U+0345 is a mark to put in its order and folds to a letter, and after, since what a letter folds to may decompose.
fn folded(place: &str) -> String {
    canonical_decomposition(&case_folded(&canonical_decomposition(place)))
}

/// `place` once case is folded.
fn case_folded(place: &str) -> String {
    place.chars().flat_map(case_folding).collect()
}

/// The first place of `files`, as the commit spells it, whose own name is [`PRODUCTS`] once case is folded, in whichever directory it stands. `None` where there is none.
fn products_in(files: &[Committed]) -> Option<&str> {
    files
        .iter()
        .flat_map(|file| places(&file.path))
        .map(|(place, _)| place)
        .find(|place| {
            let name = place.rsplit_once('/').map_or(*place, |(_, name)| name);

            folded(name) == PRODUCTS
        })
}

/// The places of `files`, as the commit spells them, that show `git` a repository in one directory ([`REPOSITORY_SIGNS`]), once case is folded. `None` where no directory holds a whole set. Asked of the names alone, as [`clashing`] is, so the answer is one on every machine.
fn repository_in(files: &[Committed]) -> Option<Vec<&str>> {
    let mut held = BTreeMap::new();
    // Each directory by what a name in it is spelled after: nothing at the root.
    let mut directories = BTreeSet::from([String::new()]);
    for file in files {
        for (place, directory) in places(&file.path) {
            if directory {
                directories.insert(format!("{}/", folded(place)));
            }
            held.insert(folded(place), place);
        }
    }

    directories.iter().find_map(|directory| {
        REPOSITORY_SIGNS.iter().find_map(|names| {
            names
                .iter()
                .map(|name| held.get(&format!("{directory}{}", folded(name))).copied())
                .collect::<Option<Vec<_>>>()
        })
    })
}

/// Why the reading of `git cat-file --batch`'s answers stopped before the last file's.
enum Stopped<'f> {
    /// The answers ended before the one for this file began: `git` stopped, and where it failed what it said is the reason.
    Ended(&'f Committed),
    /// The one for this file ended short of the size announced for it: told as [`Stopped::Ended`] is.
    Short(&'f Committed),
    /// What was read, or what was made of it, is refused.
    Refused(Refused),
}

impl From<Refused> for Stopped<'_> {
    fn from(refused: Refused) -> Self {
        Self::Refused(refused)
    }
}

/// The refusal of a `git cat-file --batch` whose answers could not be read, in the system's words.
fn unread(error: &io::Error) -> Refused {
    Refused::of("fetch failed")
        .stating("what `git cat-file --batch` answered could not be read")
        .stating(OsError(error))
}

/// The repository a delivery fetches into, beside the tree it writes.
const REPOSITORY: &str = "repository";

/// What `git rev-parse --local-env-vars` names that a delivery keeps: the configuration the user's own `git -c` handed down, which says how they reach a remote and not which repository is theirs.
const CONFIGURATION: [&str; 3] = ["GIT_CONFIG", "GIT_CONFIG_PARAMETERS", "GIT_CONFIG_COUNT"];

/// An entry of `git ls-tree` that is no file, link or submodule, in `git`'s own words.
fn unlisted(entry: &[u8]) -> Refused {
    Refused::of("fetch failed").stating(format_args!(
        "`git ls-tree` listed `{}`, which is no file a tree holds",
        String::from_utf8_lossy(entry)
    ))
}

/// What `command`, spelled `spelled` as its arguments, printed, or its refusal in its own words.
fn output(command: &mut Command, spelled: &str) -> Result<Vec<u8>, Refused> {
    let output = command
        .stdin(Stdio::null())
        .output()
        .map_err(|error| not_run(spelled, &error))?;

    match output.status.success() {
        true => Ok(output.stdout),
        false => Err(failed(spelled, output.status, &output.stderr)),
    }
}

/// What `git`, run as `spelled`, printed, as the text it is: a name or a list of names, never bytes a reader has to guess at.
fn printed(stdout: Vec<u8>, spelled: &str) -> Result<String, Refused> {
    String::from_utf8(stdout).map_err(|_| {
        Refused::of("fetch failed").stating(format_args!(
            "`git {spelled}` printed bytes that spell no UTF-8"
        ))
    })
}

/// The refusal of a `git` that could not be run at all: one that is not installed is told as a module's missing fetcher is, by what it is wanted for and not by the first command asked of it.
fn not_run(spelled: &str, error: &io::Error) -> Refused {
    match error.kind() {
        io::ErrorKind::NotFound => Refused::of("no fetcher")
            .stating("a package's tree is fetched with `git`, which is not on `PATH`"),
        _ => Refused::of("fetcher not run")
            .stating(format_args!("`git {spelled}` could not be run"))
            .stating(Unstarted(error))
            .stating("a delivery asks the `git` on this machine for a package's tree"),
    }
}

/// The refusal of a `git` that ran as `spelled` and failed ([`ended`]).
fn failed(spelled: &str, status: ExitStatus, stderr: &[u8]) -> Refused {
    ended(
        Refused::of("fetch failed").stating(format_args!("`git {spelled}` failed")),
        status,
        stderr,
    )
}

/// `refused`, of a `git` that ran and failed, with why: in its own words, or by how it ended where it left none, as one that was killed does.
fn ended(refused: Refused, status: ExitStatus, stderr: &[u8]) -> Refused {
    match String::from_utf8_lossy(stderr).trim() {
        "" => refused.stating(status),
        said => refused.stating(masked(said)),
    }
}

/// What a module's delivery turned out to be, for whoever pins it to read before believing the pin derived from it.
///
/// **A report rather than a check, and it says so.** Nothing verified these bytes — deriving a pin is exactly the step where there is no pin to verify against — so what this offers is a description of what arrived and, for a fetch, the reminder that a description is all it is.
///
/// This crate can read the leading magic and nothing further: naming what a module exports needs a WebAssembly implementation, which lives above here. [`Probe::at`] is how that reader is let in — the delivery is on disk while it is described, so a caller that *has* such an implementation opens it and says more, and one that does not still has everything below.
#[derive(Debug, Clone)]
pub struct Probe {
    /// What arrived, in bytes.
    pub bytes: u64,
    /// What the bytes look like: a WebAssembly module by its magic, or what could be said instead.
    pub kind: String,
    /// Whether a caller that can read a WebAssembly module's exports should: a native delivery that opens with the magic. Bytes that are not a module at all have already been answered by [`Probe::kind`], and asking a WebAssembly implementation to confirm it earns a byte-by-byte report of the mismatch and no new fact; a browser delivery is a JavaScript gateway, whose exports are held to its rows where the page loads it.
    pub magic: bool,
    /// Whether these bytes came over the network, which is what nothing vouched for. A module the package carries is a file already in the project.
    pub fetched: bool,
    /// Where the delivery sits while it is described: staged before it is filed when fetched, and where the row names it when carried.
    pub at: PathBuf,
}

impl Probe {
    /// Describe the file at `at`, delivered for `target`, by its length and its leading magic, which is as far as this crate can read it.
    pub(crate) fn of(at: PathBuf, fetched: bool, target: Target) -> io::Result<Self> {
        let file = open_file(&at)?;
        let bytes = file.metadata()?.len();
        let mut opening = Vec::new();
        file.take(4).read_to_end(&mut opening)?;
        // The four bytes every WebAssembly module opens with. Enough to tell a module from an HTML error page a fetcher saved without being asked, which is the mistake worth catching even where nothing can read further.
        let wasm = opening.starts_with(b"\0asm");
        let (kind, magic) = match (target, wasm) {
            (Target::Native, true) => ("a WebAssembly module".to_string(), true),
            (Target::Native, false) => (
                "no WebAssembly module: its first bytes are not `\\0asm`".to_string(),
                false,
            ),
            (Target::Browser, true) => (
                "a WebAssembly module, where a JavaScript gateway goes".to_string(),
                false,
            ),
            (Target::Browser, false) => (
                "a JavaScript gateway, checked where the page loads it".to_string(),
                false,
            ),
        };

        Ok(Self {
            bytes,
            kind,
            magic,
            fetched,
            at,
        })
    }
}

/// The refusal of a place in the cabinet the system would not let be written, in the system's words.
pub fn unwritable(path: &Path, error: &io::Error) -> Box<Report> {
    Refused::of("unwritable cabinet")
        .stating(OsError(error))
        .about_path(path)
}
