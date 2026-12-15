//! The cabinet's tool, and the toolchain's one fetcher: `curate` and `pin` reach the network through it alone.
//!
//! **Why fetching lives here and nowhere else.** Opacity is a compiler property — it compares a `rev` and never interprets one — and interpretation is exactly what turning a revision into bytes requires. Putting it here is a decision rather than a concession, because acceptance is by hash: *any* transport may deliver the bytes, an untrusted one included, and a delivery that fails its hash is refused regardless of who fetched it. A separate fetcher layered above this would double the tooling for zero integrity gain. The compiler itself never fetches.
//!
//! That same argument picks the transports: programs already on the developer's machine, shelled out to — `git` for a package tree, `curl` or `wget` for a foreign module. A second implementation of the git protocol vendored into this workspace would buy nothing the hash does not already guarantee, while owning an authentication story — ssh keys, credential helpers, private remotes — that the one already installed handles; an HTTP client would buy no more, against proxy and certificate configuration the installed one already reads. Two fetchers rather than one because neither is universally present and choosing between them would be arbitrary.
//!
//! **A delivered tree is the files of its commit, and nothing of how they arrived.** The commit is fetched into a bare repository beside the tree and read from it, each file the blob that was committed, and the repository is dropped with the staging: an object store differs run to run, so hashing it would make the criterion unreproducible and the cabinet key meaningless, and a checkout would make the files what the machine's configuration makes of them. This is not something the scheme could state, because the scheme hashes whatever it is handed; it is a fact about what `curate` hands it.

#[cfg(test)]
mod tests;

use {
    crate::{
        Cabinet, Dependency, FileHash, Foreign, Governing, MANIFEST, Manifest, Module, Refused,
        Row, Snapshot, Subject, Target, TreeHash, plain,
    },
    curios_common::{Code, OsError, Report},
    std::{
        collections::BTreeSet,
        fmt,
        fs::{self, File},
        io::{self, BufRead, BufReader, Read, Write},
        panic,
        path::{Path, PathBuf},
        process::{Command, Output, Stdio},
        str, thread,
    },
};

/// One package to bring into the cabinet: which one, where from, and the snapshot that decides what to accept.
///
/// The transport sits here rather than in [`Snapshot`] because only a fetch needs it. What two dependents must agree on is the snapshot alone, so a mirror and its origin are one acquisition's worth of difference and no conflict at all.
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct Acquisition {
    pub name: String,
    pub url: String,
    pub snapshot: Snapshot,
    /// The row that pins it, in the manifest of the first package the walk met writing it: where a refusal of the fetch stands.
    pub written: Row,
}

impl Acquisition {
    /// What the delivered tree must hash to, which is also where it is filed.
    fn hash(&self) -> &TreeHash {
        &self.snapshot.hash
    }
}

impl fmt::Display for Acquisition {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{} from {} at {}",
            self.name, self.url, self.snapshot.rev
        )
    }
}

/// One foreign module to bring into the cabinet: the row that named it, the package that declared that row, the target whose table names it, and what the delivery must hash to.
///
/// A module reveals nothing further — it is a file, not a tree with a manifest — so these are gathered and fetched after the package fixed point rather than inside it.
#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
pub struct ModuleAcquisition {
    /// The package whose manifest declared the row, for a refusal to name.
    pub package: String,
    /// The row's own name, which is what a report and `curios pin --refresh` call it.
    pub name: String,
    /// The target whose table names it, which `curios pin --target` names too.
    pub target: Target,
    pub url: String,
    pub hash: FileHash,
    /// The row's table of that target, in its package's manifest: where a refusal of the fetch stands.
    pub written: Row,
}

impl fmt::Display for ModuleAcquisition {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            formatter,
            "{} of {} from {}",
            self.name, self.package, self.url
        )
    }
}

/// Everything one `curate` brought in: the trees, then the modules those trees' manifests named.
#[derive(Debug, Default)]
pub struct Curated {
    pub packages: Vec<Acquisition>,
    pub modules: Vec<ModuleAcquisition>,
}

impl Curated {
    /// Whether the cabinet already held everything the manifests reference, which is what a second `curate` over an unchanged project finds.
    pub fn is_empty(&self) -> bool {
        self.packages.is_empty() && self.modules.is_empty()
    }
}

/// One fetch of a `curate`, as whoever narrates it is told: what is about to be fetched, that its transport delivered it, and that it was held to its pin and placed. A fetch that stops says nothing more: its error is `curate`'s, and how far it had come says whether the transport failed or what it brought was refused.
pub enum Fetch<'a> {
    /// A package's tree is about to be fetched.
    Package(&'a Acquisition),
    /// A foreign module is about to be fetched.
    Module(&'a ModuleAcquisition),
    /// The transport delivered what was just announced, which nothing has judged yet.
    Arrived,
    /// What arrived is what was pinned, and is in the cabinet.
    Placed,
}

/// Bring every snapshot the governing package reaches into the cabinet, and then every foreign module the manifests now readable name, `told` of each fetch as it goes.
///
/// Iterated to a fixed point rather than walked once, because a dependency's own dependencies cannot be read until it is there: each round materializes what the manifests currently reachable declare, and the next round sees further. A round that finds nothing absent is the end of it.
///
/// Modules come after, in one pass. A fetched module is a file and declares nothing, so it can reveal no further rows — which is what lets this be a pass rather than another fixed point.
pub fn curate(
    governing: &Governing,
    mut told: impl FnMut(Fetch<'_>),
) -> Result<Curated, Box<Report>> {
    let cabinet = &governing.cabinet;
    let mut curated = Curated::default();

    // The module set converges with the trees: each round reads further manifests, so the round that fetches nothing new is also the one whose module set is complete.
    let named = loop {
        let reachable = acquisitions(governing)?;
        let absent = reachable
            .packages
            .into_iter()
            .filter(|acquisition| !cabinet.source(acquisition.hash()).is_dir())
            .collect::<Vec<_>>();

        if absent.is_empty() {
            break reachable.fetches;
        }

        // Two dependents pinning one tree through two mirrors are one acquisition's worth of difference, as `Acquisition` states: the tree is fetched once, from the first transport named for it, and reported once. The set above tells them apart by `url`, and the filter ran before anything landed, so this is where the second one learns the first already placed it.
        let mut placed = BTreeSet::new();
        for acquisition in absent {
            if !placed.insert(acquisition.hash().clone()) {
                continue;
            }

            told(Fetch::Package(&acquisition));
            fetch(cabinet, &acquisition, || told(Fetch::Arrived))?;
            told(Fetch::Placed);
            curated.packages.push(acquisition);
        }
    };

    // Content-keyed like a tree, so two packages naming one module fetch it once and every project on the machine shares the entry.
    for acquisition in named {
        if cabinet.foreign(&acquisition.hash).is_file() {
            continue;
        }

        told(Fetch::Module(&acquisition));
        fetch_module(cabinet, &acquisition, || told(Fetch::Arrived))?;
        told(Fetch::Placed);
        curated.modules.push(acquisition);
    }

    Ok(curated)
}

/// What one walk of a graph's manifests found.
#[derive(Default)]
struct Reachable {
    /// The trees to bring in.
    packages: BTreeSet<Acquisition>,
    /// The modules to fetch, which is the `url` rows alone.
    fetches: BTreeSet<ModuleAcquisition>,
    /// Every foreign provider, however delivered, with the package and directory it belongs to — what a link needs, where the two above are what a fetch needs.
    providers: Vec<Provider>,
}

/// One foreign provider a package of a graph declares: the package, the directory its manifest sits in and a carried module's path is read from, the provider's handle, and what it states.
#[derive(Debug, Clone)]
pub struct Provider {
    pub package: String,
    pub directory: PathBuf,
    pub name: String,
    pub foreign: Foreign,
}

/// Every foreign provider the governing package's graph declares.
///
/// One walk with the fetch's, for the reason `acquisitions` gives: resolution is where a directory comes from, and a second traversal could resolve a row differently.
pub fn declared_modules(governing: &Governing) -> Result<Vec<Provider>, Box<Report>> {
    Ok(acquisitions(governing)?.providers)
}

/// What a graph's manifests pin, by the hash each is accepted against: what its project's own cabinet keeps of its sources and its foreign modules ([`Reach`](crate::Reach)).
#[derive(Default)]
pub struct Pins {
    /// Every tree a dependency row pins.
    pub trees: BTreeSet<TreeHash>,
    /// Every foreign module a `url` row fetches.
    pub modules: BTreeSet<FileHash>,
}

/// What the governing package's graph pins, read in the walk its fetch reads it in, for the reason `acquisitions` gives.
pub fn pins(governing: &Governing) -> Result<Pins, Box<Report>> {
    let reachable = acquisitions(governing)?;

    Ok(Pins {
        trees: reachable
            .packages
            .into_iter()
            .map(|acquisition| acquisition.snapshot.hash)
            .collect(),
        modules: reachable
            .fetches
            .into_iter()
            .map(|acquisition| acquisition.hash)
            .collect(),
    })
}

/// Every acquisition reachable through manifests that are readable *now*, and every foreign module those manifests name.
///
/// Unreadable ones are not an error here: a dependency that has not been materialized is precisely what this walk exists to discover, and refusing on it would make the first round the only round.
///
/// Both are collected in the one walk because both are read off the same manifests. A second traversal would have to resolve each dependency row a second time to find them, and resolution is where a cabinet path comes from — so the two walks could disagree about which tree a row meant.
fn acquisitions(governing: &Governing) -> Result<Reachable, Box<Report>> {
    let mut reachable = Reachable::default();
    let mut seen = BTreeSet::new();
    let mut frontier = vec![(governing.package.clone(), governing.directory.clone())];

    while let Some((package, directory)) = frontier.pop() {
        if !seen.insert(package.name.clone()) {
            continue;
        }

        for (name, foreign) in &package.foreign {
            // A carried file needs no fetch: it is in the tree already, and what it must be is checked where it is read rather than here. Every target's is fetched, since nothing here knows which target a build will ask for.
            for (target, delivery) in Target::ALL
                .into_iter()
                .filter_map(|target| Some((target, foreign.delivery(target)?)))
            {
                if let Module::Fetched(url) = &delivery.module {
                    reachable.fetches.insert(ModuleAcquisition {
                        package: package.name.clone(),
                        name: name.clone(),
                        target,
                        url: url.clone(),
                        hash: delivery.hash.clone(),
                        written: Row::of(
                            governing.manifest_of(&directory),
                            ["foreign", name.as_str(), target.spelled()],
                        ),
                    });
                }
            }

            reachable.providers.push(Provider {
                package: package.name.clone(),
                directory: directory.clone(),
                name: name.clone(),
                foreign: foreign.clone(),
            });
        }

        for (name, row) in &package.dependencies {
            // A `catalog` marker names a row the umbrella holds, and *that* row is what this walk must realize — so it is resolved before the dispatch below, leaving the fetchable arm the only place a fetch is decided. Resolved after instead, a fetchable catalog row would be acquired by nobody: the marker would land in the cabinet at a hash nothing had put there, and `order` would refuse it naming `curate`, which had just declined to fetch it. A member marker names a directory rather than a row, so only this one indirects.
            //
            // The base travels with the row because a relative `path` is relative to whoever wrote it: the umbrella's root for a catalog row, the depending package's own directory otherwise. `order` reads it the same way, at `Walk::point`'s catalog arm.
            let (row, base, written) = match row {
                Dependency::Catalog => match catalogued(governing, name) {
                    Some(row) => (
                        row,
                        governing.root.as_path(),
                        Row::of(governing.root.join(MANIFEST), ["catalog", name.as_str()]),
                    ),
                    None => continue,
                },
                row => (
                    row,
                    directory.as_path(),
                    Row::of(
                        governing.manifest_of(&directory),
                        ["dependencies", name.as_str()],
                    ),
                ),
            };

            let resolved = match row {
                // A pin of a name the umbrella enumerates is `order`'s to refuse, and it does, naming the member; what this walk declines is to fetch on its behalf first, since a fetch is a network action and a refused row earns none.
                Dependency::Git { .. } if governing.members.contains_key(name) => continue,
                Dependency::Git { url, rev, hash } => {
                    reachable.packages.insert(Acquisition {
                        name: name.clone(),
                        url: url.clone(),
                        snapshot: Snapshot {
                            rev: rev.clone(),
                            hash: hash.clone(),
                        },
                        written,
                    });

                    governing.cabinet.source(hash)
                }
                Dependency::Path { path } => base.join(path),
                // A member is on disk already, and governance refused every entry no manifest answers before this walk began; a name the roster lacks is `order`'s to refuse, and this walk only needs somewhere further to look.
                Dependency::Member => match governing.members.get(name) {
                    Some(directory) => directory.clone(),
                    None => continue,
                },
                // Unreachable: a catalog row may name no marker (`Document::umbrella` refuses one), so the resolution above lands on a fetchable or `path` row or on nothing.
                Dependency::Catalog => continue,
            };

            if let Ok(Manifest::Package(package)) = Manifest::from_path(&resolved.join(MANIFEST)) {
                frontier.push((package, resolved));
            }
        }
    }

    Ok(reachable)
}

/// Fetch one foreign module, accept it against its pin, and file it in the cabinet.
///
/// **Shelled out, as `git` is, and for the reason the module doc gives.** Acceptance is by hash, so any transport may deliver the bytes — which makes the one already installed the right one to use rather than an HTTP client vendored into this crate. What `curate` owns is the criterion, not the download.
///
/// The scratch path is keyed by the digest the row states rather than by what arrives, so a delivery that fails its hash is removed and nothing is ever filed under a key it does not have.
fn fetch_module(
    cabinet: &Cabinet,
    acquisition: &ModuleAcquisition,
    arrived: impl FnOnce(),
) -> Result<(), Box<Report>> {
    let placed = cabinet.foreign(&acquisition.hash);
    let scratch = placed.with_extension("fetching");

    if let Some(parent) = placed.parent() {
        fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
    }
    let _ = fs::remove_file(&scratch);

    let subject = format!(
        "the foreign module `{}` of `{}`",
        acquisition.name, acquisition.package
    );
    let outcome = deliver_module(&scratch, &acquisition.url, &subject)
        .map_err(|refused| acquisition.written.refuse(refused))
        .and_then(|()| {
            arrived();

            accept_module(&scratch, &placed, acquisition)
        });

    if outcome.is_err() {
        let _ = fs::remove_file(&scratch);
    }

    outcome
}

/// What one fetcher's invocation settles: `None` where it is not on `PATH` and the next may be tried, `Some` where it ran and its outcome is the answer.
///
/// **Absent and failed are different failures, and only the first is a reason to look further.** A 404 or a refused connection is what this invocation found; asking a second program would either find the same thing or find something else and hide the disagreement.
fn attempted(
    program: &str,
    attempt: io::Result<Output>,
    subject: &str,
    url: &str,
) -> Option<Result<(), Refused>> {
    match attempt {
        Err(error) if error.kind() == io::ErrorKind::NotFound => None,
        Err(error) => Some(Err(Refused::of("fetcher not run")
            .stating(format_args!("`{program}` could not be run"))
            .stating(OsError(&error)))),
        Ok(output) if output.status.success() => Some(Ok(())),
        Ok(output) => Some(Err(Refused::of("fetch failed")
            .stating(format_args!(
                "{subject} could not be fetched from `{url}` with `{program}`"
            ))
            .stating(String::from_utf8_lossy(&output.stderr).trim()))),
    }
}

/// Ask the first fetcher on `PATH` for `url`, into `scratch`.
///
/// The address follows `--`, so it is read as one whatever it begins with, and a `url` that names nothing is refused by the fetcher, as one that cannot be reached is.
///
/// Two of them because neither is universally installed and both are ubiquitous enough that demanding a particular one would be arbitrary — the same reasoning that shells out at all rather than vendoring a client.
///
/// `subject` names what is being fetched, since the two callers describe it differently: `curate` knows the package a row was declared by, and `curios pin` is being handed the row that does not exist yet.
pub fn deliver_module(scratch: &Path, url: &str, subject: &str) -> Result<(), Refused> {
    let curl = Command::new("curl")
        .args([
            "--location",
            "--fail",
            "--silent",
            "--show-error",
            "--output",
        ])
        .arg(scratch)
        .args(["--", url])
        .output();

    if let Some(outcome) = attempted("curl", curl, subject, url) {
        return outcome;
    }

    // `wget` follows redirects and fails on an HTTP error rather than saving the error page without being asked, so it needs neither of curl's first two flags.
    let wget = Command::new("wget")
        .args(["--quiet", "--output-document"])
        .arg(scratch)
        .args(["--", url])
        .output();

    if let Some(outcome) = attempted("wget", wget, subject, url) {
        return outcome;
    }

    Err(Refused::of("no fetcher")
        .stating(format_args!("{subject} is fetched from `{url}`"))
        .stating("neither `curl` nor `wget` is on `PATH`")
        .stating("this toolchain reaches the network through whichever of them is installed"))
}

/// Accept the delivery against its pin and place it, or refuse stating both digests.
fn accept_module(
    scratch: &Path,
    placed: &Path,
    acquisition: &ModuleAcquisition,
) -> Result<(), Box<Report>> {
    let bytes = fs::read(scratch).map_err(|error| {
        Refused::of("unreadable file")
            .stating(OsError(&error))
            .about_path(scratch)
    })?;
    let delivered = FileHash::of_bytes(&bytes);

    if delivered != acquisition.hash {
        // The same two conditions `Delivery::bytes` states, with the likely one inverted: bytes that arrived from elsewhere changed without you, where bytes you build change because you built them.
        return Err(acquisition.written.refuse_at(
            "hash",
            Refused::of("hash mismatch")
                .stating(format_args!(
                    "the foreign module `{}` of `{}` was fetched from `{}`",
                    acquisition.name, acquisition.package, acquisition.url
                ))
                .stating(format_args!("obtained: {}", Code(&delivered)))
                .stating(format_args!("expected: {}", Code(&acquisition.hash)))
                .stating("intended if the publisher re-cut this version and said so, or you repointed this row yourself")
                .stating("pay close attention if nothing announced a change")
                .stating("an artifact replaced in place, under a version already published, is what a compromised release looks like")
                .stating("this hash is the only thing that noticed")
                .trying(format!(
                    "{} --refresh",
                    Subject::Foreign(acquisition.target).invocation(&acquisition.name)
                )),
        ));
    }

    // Another process may have placed the identical bytes while this one was fetching. Content-addressed means they are the same bytes, so losing the race costs nothing but the work.
    match fs::rename(scratch, placed) {
        Ok(()) => Ok(()),
        Err(_) if placed.is_file() => {
            let _ = fs::remove_file(scratch);

            Ok(())
        }
        Err(error) => Err(unwritable(placed, &error)),
    }
}

/// The row the governing umbrella's `[catalog]` files under `name`, when one governs and it holds that name.
///
/// A row rather than a directory, because where it points is the caller's question and *what it is* decides how: a fetchable one has to be acquired before it points anywhere at all.
fn catalogued<'a>(governing: &'a Governing, name: &str) -> Option<&'a Dependency> {
    governing.umbrella.as_ref()?.catalog.get(name)
}

/// Fetch `acquisition`, verify it, and place it — in that order, and only in that order.
///
/// The tree is hashed where it lands temporarily and moved into the cabinet only once it has been accepted, so a failed or interrupted fetch cannot leave a directory the cabinet would later read as a verified delivery.
fn fetch(
    cabinet: &Cabinet,
    acquisition: &Acquisition,
    arrived: impl FnOnce(),
) -> Result<(), Box<Report>> {
    let scratch = cabinet
        .source(acquisition.hash())
        .with_extension("fetching");
    let _ = fs::remove_dir_all(&scratch);
    fs::create_dir_all(&scratch).map_err(|error| unwritable(&scratch, &error))?;

    let outcome = deliver(
        &scratch,
        &acquisition.url,
        &acquisition.snapshot.rev,
        arrived,
    )
    .map_err(|refused| acquisition.written.refuse(refused))
    .and_then(|tree| accept(&tree, cabinet, acquisition));

    // The repository the tree was fetched into stays behind whether or not the tree was filed, and a refused tree with it.
    let _ = fs::remove_dir_all(&scratch);

    outcome
}

/// Ask `git` for `rev` of `url`, and write the tree of the commit it names into `scratch`, answering where that tree stands: `scratch`'s `tree`, beside the repository it was fetched into.
///
/// **The tree is read from its commit and never checked out.** A checkout follows the configuration of the machine that makes it — its line endings, the filters a repository's attributes name, `core.symlinks` — so one commit would hash otherwise on another machine, and a pin would hold on one alone. Fetched into a bare repository, with no work tree and no index, and read from its object store, each file is the blob that was committed; how the user reaches a remote and signs in to it, which is the rest of their configuration, stays theirs.
///
/// **No value reaches `git` as an option.** Every operand follows `--end-of-options`, so a `url` or a `rev` is read as what it is whatever it begins with, and one that names nothing is refused by the fetch, as a revision the remote does not hold is.
///
/// `arrived` is called once the commit has been fetched, before its tree is read: what the tree holds is judged of what arrived, and a refusal of it is no failure of the transport.
///
/// Takes the two fields rather than an [`Acquisition`], because `curios pin` delivers a tree it has no pin for yet — computing that pin is the whole of what it is doing.
pub fn deliver(
    scratch: &Path,
    url: &str,
    rev: &str,
    arrived: impl FnOnce(),
) -> Result<PathBuf, Refused> {
    let git = Git::in_(scratch)?;
    git.run(&["init", "--quiet", "--bare"])?;

    // A shallow fetch of the one revision is what this wants, and what it brought is `FETCH_HEAD` — which is the pin whether it named an object, a branch or a tag, and the only spelling that is.
    let commit = match git.run(&[
        "fetch",
        "--quiet",
        "--depth",
        "1",
        "--end-of-options",
        url,
        rev,
    ]) {
        Ok(_) => git.commit("FETCH_HEAD", url)?,

        // A server may decline to serve one revision by object name, and the whole history is the fallback rather than the default because it is the thing worth not transferring. Its branches and tags are fetched under their own names, so the revision is resolved against them *by name*, never through `FETCH_HEAD`: a fetch of several refs points it at whichever came first, so reaching for it here would deliver another revision for any pin the shallow fetch could not serve — including one naming a revision that does not exist, which would report a wrong `rev` as a delivery disagreeing with its `hash`.
        Err(_) => {
            git.run(&[
                "fetch",
                "--quiet",
                "--end-of-options",
                url,
                "+refs/heads/*:refs/heads/*",
                "+refs/tags/*:refs/tags/*",
            ])?;
            git.commit(rev, url)?
        }
    };

    arrived();

    let tree = scratch.join("tree");
    fs::create_dir(&tree).map_err(|error| {
        Refused::of("unwritable cabinet")
            .stating(format_args!("`{}` could not be made", tree.display()))
            .stating(OsError(&error))
    })?;
    let files = git.files(&commit, url, rev)?;
    git.write(&files, &tree)?;

    Ok(tree)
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

    /// The commit `name` names in the repository, peeled from a tag where it names one.
    ///
    /// `--quiet` keeps `git` to its exit status where the name resolves to nothing, so a failure is that miss, in the delivery's words.
    fn commit(&self, name: &str, url: &str) -> Result<String, Refused> {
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

        match resolved.status.success() {
            true => Ok(printed(resolved.stdout, spelled)?.trim().to_string()),
            false => Err(Refused::of("fetch failed").stating(format_args!(
                "`{name}` names no commit fetched from `{url}`"
            ))),
        }
    }

    /// Every file of `commit`'s tree, each refused where it is no file a delivered tree may hold.
    fn files(&self, commit: &str, url: &str, rev: &str) -> Result<Vec<Committed>, Refused> {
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

        listed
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
                            "the tree fetched from `{url}` at `{rev}` names a file by bytes that spell no UTF-8, `{}`",
                            String::from_utf8_lossy(path)
                        ))
                        .stating("the hash spells every path in UTF-8 whatever the platform, and a name it cannot spell is one it cannot verify")
                })?;
                if let Err(unplain) = plain(path) {
                    return Err(Refused::of("invalid path")
                        .stating(holding(path))
                        .stating(unplain)
                        .stating("a delivered tree names each file by its path from the tree's root"));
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
                        .stating("recording one hashes a path whose meaning depends on where it is unpacked")),
                    ["160000", "commit", _] => Err(Refused::of("submodule")
                        .stating(holding(path))
                        .stating("a delivered tree may hold none")
                        .stating("a submodule's files are another repository's commit, which the tree's hash does not cover")),
                    _ => Err(unlisted(entry)),
                }
            })
            .collect()
    }

    /// Write each of `files` into `tree` as the blob it was committed as: no filter, conversion or attribute stands between the two.
    ///
    /// Each file is created where nothing stands yet, so a tree that names one path twice is refused rather than written over. Its mode is not written: the hash covers each file's path and contents and nothing else, so a mode the cabinet kept would be whichever delivery of one digest was filed first.
    fn write(&self, files: &[Committed], tree: &Path) -> Result<(), Refused> {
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
        let unwritable = |path: &Path, error: io::Error| {
            Refused::of("unwritable cabinet")
                .stating(format_args!("`{}` could not be written", path.display()))
                .stating(OsError(&error))
        };

        // `git` answers as it is asked, so the asking runs beside the reading: written whole first, a tree larger than the pipe holds would leave each waiting on the other.
        let written = thread::scope(|scope| {
            let asking = scope.spawn(move || {
                files
                    .iter()
                    .try_for_each(|file| writeln!(asked, "{}", file.blob))
            });
            let mut answered = BufReader::new(answered);

            for file in files {
                let mut header = String::new();
                answered
                    .read_line(&mut header)
                    .map_err(|error| unwritable(tree, error))?;
                let size = match header.trim_end().split(' ').collect::<Vec<_>>()[..] {
                    [blob, "blob", size] if blob == file.blob => size.parse::<u64>().ok(),
                    _ => None,
                }
                .ok_or_else(|| {
                    Refused::of("fetch failed").stating(format_args!(
                        "`git cat-file` answered `{}` for `{}`",
                        header.trim_end(),
                        file.path
                    ))
                })?;

                let at = tree.join(&file.path);
                if let Some(parent) = at.parent() {
                    fs::create_dir_all(parent).map_err(|error| unwritable(parent, error))?;
                }
                let mut created = File::create_new(&at).map_err(|error| unwritable(&at, error))?;
                let copied = io::copy(&mut (&mut answered).take(size), &mut created)
                    .map_err(|error| unwritable(&at, error))?;
                let mut newline = [0; 1];
                answered
                    .read_exact(&mut newline)
                    .map_err(|error| unwritable(&at, error))?;
                if copied != size || newline != *b"\n" {
                    return Err(Refused::of("fetch failed").stating(format_args!(
                        "`git cat-file` ended `{}` short of what it announced",
                        file.path
                    )));
                }
            }

            asking
                .join()
                .unwrap_or_else(|payload| panic::resume_unwind(payload))
                .map_err(|error| unwritable(tree, error))
        });

        let finished = child
            .wait_with_output()
            .map_err(|error| not_run("cat-file --batch", &error))?;

        match (written, finished.status.success()) {
            (Ok(()), true) => Ok(()),
            (Ok(()), false) => Err(failed("cat-file --batch", &finished.stderr)),
            (Err(refused), _) => Err(refused),
        }
    }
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
        false => Err(failed(spelled, &output.stderr)),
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

/// The refusal of a `git` that could not be run at all.
fn not_run(spelled: &str, error: &io::Error) -> Refused {
    Refused::of("fetcher not run")
        .stating(format_args!("`git {spelled}` could not be run"))
        .stating(OsError(error))
        .stating("`curate` is the only thing in this toolchain that fetches, and it fetches by asking the `git` on this machine")
}

/// The refusal of a `git` that ran and failed, in its own words.
fn failed(spelled: &str, stderr: &[u8]) -> Refused {
    Refused::of("fetch failed")
        .stating(format_args!("`git {spelled}` failed"))
        .stating(String::from_utf8_lossy(stderr).trim())
}

/// Verify the delivered `tree` and move it into the cabinet.
fn accept(tree: &Path, cabinet: &Cabinet, acquisition: &Acquisition) -> Result<(), Box<Report>> {
    let delivered = TreeHash::of(tree)?;

    if &delivered != acquisition.hash() {
        // The two conditions the module refusals state, with the discriminator a *tree* has and a file does not: what the row pins decides whether the delivery could have moved at all.
        return Err(acquisition.written.refuse(
            Refused::of("hash mismatch")
                .stating(format_args!(
                    "the dependency `{}` was fetched from `{}` at `{}`",
                    acquisition.name, acquisition.url, acquisition.snapshot.rev
                ))
                .stating(format_args!("obtained: {}", Code(&delivered)))
                .stating(format_args!(
                    "expected: {}",
                    Code(&acquisition.snapshot.hash)
                ))
                .stating("intended if this row pins a branch or a tag, and it has moved")
                .stating("pay close attention if this row pins a commit, which should not move")
                .stating("a tree that changed under one means its history was rewritten")
                .trying(format!(
                    "curios pin dependency {} --refresh",
                    acquisition.name
                )),
        ));
    }

    let placed = cabinet.source(acquisition.hash());
    if let Some(parent) = placed.parent() {
        fs::create_dir_all(parent).map_err(|error| unwritable(parent, &error))?;
    }

    // Another process may have placed the identical tree while this one was fetching. Content-addressed means the two are the same tree, so losing the race costs nothing but the work.
    match fs::rename(tree, &placed) {
        Ok(()) => Ok(()),
        Err(_) if placed.is_dir() => Ok(()),
        Err(error) => Err(unwritable(&placed, &error)),
    }
}

/// The refusal of a place in the cabinet the system would not let be written, in the system's words.
pub fn unwritable(path: &Path, error: &io::Error) -> Box<Report> {
    Refused::of("unwritable cabinet")
        .stating(OsError(error))
        .about_path(path)
}
