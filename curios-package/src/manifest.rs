//! `curios.toml`: the two modes a manifest is in, and the refusals it earns before anything is compiled.
//!
//! Reading one is two passes over a file. The first is TOML's, into a [`Document`] whose every field is optional — *presence* decides the mode, so a manifest declaring both modes is a refusal this crate writes rather than a deserialization failure naming whichever shape happened to be tried second. The second pass is [`Document::classify`]: it turns present fields into the modes below, refusing a name no path could spell, a row missing the pin its source requires, and an executable claiming a stem that is already spoken for.
//!
//! There is no code escape and there never will be one by accident: the document is data, and a computed configuration would be a new decision rather than a latent capability. There is also no privilege field in either mode — a mounted package is `RootKind::Ordinary` because the loader hands `insert_root` that argument, and this parser has no path to it.

#[cfg(test)]
pub mod test_support;

#[cfg(test)]
mod dependency_tests;
#[cfg(test)]
mod foreign_tests;
#[cfg(test)]
mod package_tests;

use {
    crate::{
        Address, Cabinet, CompilerVersion, FileHash, FormatSettings, Refused, Row, Step, Subject,
        TreePin, decode, misshapen,
    },
    curios_common::{
        About, Code, OsError, Report, Said, Source, grown, is_identifier, is_reserved, read_file,
        read_text,
    },
    curios_surface::SYNTAX,
    serde::Deserialize,
    std::{
        collections::BTreeMap,
        fmt, fs, io,
        path::{Component, Path, PathBuf},
        str::FromStr,
    },
};

/// Whether anything is at `path`: a file, a directory, or a link wherever it leads. The one way this crate asks whether a file whose presence declares something is there.
///
/// **Only absence is a no**: the system answering that nothing is there, or that a segment above it is no directory, so nothing can be. Whatever else it answers, something is, and the read that follows reports it in its own words: a link that leads nowhere, a directory in a file's place and a file the system will not open are each a fault of what is there, never the absence of a library, a program or a manifest.
pub fn anything_at(path: &Path) -> bool {
    !matches!(
        fs::symlink_metadata(path),
        Err(error) if matches!(error.kind(), io::ErrorKind::NotFound | io::ErrorKind::NotADirectory)
    )
}

/// The file a project is declared in.
pub const MANIFEST: &str = "curios.toml";

/// The library header a package's `name` obligates, beside the manifest. Its stem enters no qualified name: the manifest names that namespace, so `lib` is a spelling nothing can refer to.
pub const LIBRARY: &str = "lib.crs";

/// The package's own executable, found beside the manifest when no `[executables]` key claims the package's name. Like [`LIBRARY`], presence is the declaration and the stem enters no qualified name.
pub const EXECUTABLE: &str = "exe.crs";

/// The extension every Curios source file carries, which is what makes an executable's declared name enough to locate it.
pub const EXTENSION: &str = "crs";

/// A parsed `curios.toml`, in exactly one of two mutually exclusive modes.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Manifest {
    /// A namespace for definitions.
    Package(Package),
    /// A namespace for packages.
    Umbrella(Umbrella),
}

impl Manifest {
    /// The manifest `path` holds, with every refusal named against that file — and the package's own executable, when `exe.crs` sits beside it.
    ///
    /// Discovery happens here rather than in [`FromStr`], because only this spelling knows where the manifest *is*. The text alone can be parsed without a filesystem, which is what the tests and the umbrella walk rely on.
    pub fn from_path(path: &Path) -> Result<Self, Box<Report>> {
        Ok(
            match (Self::of_text(path, read_text(path))?, path.parent()) {
                (Self::Package(package), Some(directory)) => {
                    Self::Package(package.discovered(directory))
                }
                (manifest, _) => manifest,
            },
        )
    }

    /// The manifest `read` is the text of, with every refusal named against the file at `path`, which need not hold it any longer.
    pub fn of_text(path: &Path, read: io::Result<String>) -> Result<Self, Box<Report>> {
        let source = read.map(|text| Source::held(path, text)).map_err(|error| {
            let mut said = Said::line("unreadable file");
            said.stating(OsError(&error));

            Report::about(About::Path(path.to_path_buf()), said)
        })?;

        source
            .text()
            .parse()
            .map_err(|refused: Refused| Box::new(refused.located(&source)))
    }
}

impl FromStr for Manifest {
    type Err = Refused;

    // Parsed by toml, which refuses text that is no TOML where it stopped, then read into its shape by `decode`, which refuses a table of the wrong shape as this crate words and places every refusal of a manifest.
    //
    // Inside `grown`, whatever thread reads it: toml builds, reads and drops its tree by native recursion with no bracket of its own, and bounds how deep brackets nest and how long a dotted key is, each at eighty, but not the two together, some six thousand tables one inside another.
    fn from_str(source: &str) -> Result<Self, Self::Err> {
        grown(|| {
            let table = toml::from_str::<toml::Table>(source).map_err(|error| {
                let refused = Refused::of("syntax error").stating(error.message());

                match error.span() {
                    Some(range) => refused.range(range),
                    None => refused,
                }
            })?;

            decode::<Document>(table)?.classify()
        })
    }
}

/// A namespace for definitions: it names itself, states what it depends on, and enumerates its entry programs.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Package {
    /// The canonical name, which is this package's mount prefix and the only way any consumer refers to it. Declared here and nowhere else — no umbrella contributes to it, so reorganizing a tree renames nothing.
    pub name: String,
    /// The compiler the standalone package is written for. An umbrella member leaves this absent and inherits its umbrella's.
    pub compiler: Option<CompilerVersion>,
    /// How the standalone package's files are formatted, `None` where it states no `[format]`. An umbrella member leaves this absent and inherits its umbrella's, as it does `compiler`.
    pub format: Option<FormatSettings>,
    /// What the package is, in a sentence or a few, for the landing page of its documentation. A fact about the package as a whole, which is what the manifest declares and no source file does — the library root is declared by no `mod`, so it has nowhere else to carry prose.
    pub description: Option<String>,
    /// Which executable a bare `curios run` means. `None` when there is at most one for it to mean.
    pub default: Option<String>,
    /// What this package depends on, by the canonical name each dependency declares for itself.
    pub dependencies: BTreeMap<String, Dependency>,
    /// The entry programs this package declares, by the name each is run by: a single legal identifier, which is what keeps `curios run <name>` and `curios run <file>.crs` two spaces that cannot overlap.
    pub executables: BTreeMap<String, Executable>,
    /// What implements this package's `foreign` declarations, by each provider's handle: a single legal identifier, which exists for the same reason an executable's name does — so a command can name the provider. Nothing in Curios source refers to it: a `foreign` declaration is reached by its own qualified name, never through the module that implements it. Empty for the overwhelming majority of packages, which declare none.
    pub foreign: BTreeMap<String, Foreign>,
}

impl Package {
    /// This package, plus its own executable when `exe.crs` sits in `directory` and no key already claims that name.
    ///
    /// **Presence is the declaration, exactly as it is for `lib.crs`**, for the reasons the `layout` module states.
    ///
    /// A key wins over the file: somebody who wrote this name in `[executables]` meant the path it gives.
    fn discovered(mut self, directory: &Path) -> Self {
        if !self.executables.contains_key(&self.name) && anything_at(&directory.join(EXECUTABLE)) {
            self.executables.insert(
                self.name.clone(),
                Executable {
                    path: PathBuf::from(EXECUTABLE),
                },
            );
        }

        self
    }

    /// The executable `name` as a refusal names it: one the manifest keys by its name, and the package's own program by the file that declares it. Presence is that program's declaration, so a reader who wrote no key for it would otherwise look for the name in the manifest and not find it there.
    pub fn describe(&self, name: &str, executable: &Executable) -> String {
        match name == self.name && executable.path == Path::new(EXECUTABLE) {
            true => format!(
                "the package's own executable `{name}` that `{EXECUTABLE}` beside the manifest declares"
            ),
            false => format!("the executable `{name}`"),
        }
    }
}

/// A namespace for packages: the ones inside its tree, and the pinned rows those may share.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Umbrella {
    /// The compiler every enumerated member is written for, which each inherits.
    pub compiler: CompilerVersion,
    /// How every enumerated member's files are formatted, `None` where it states no `[format]`.
    pub format: Option<FormatSettings>,
    /// Where each member's own manifest sits, relative to this one. A member may lie arbitrarily deep on disk; umbrellas themselves do not nest.
    pub members: Vec<PathBuf>,
    /// The rows a member reaches by declaring `catalog = true`. A row here fetches nothing by itself — activation lives in the package that names it.
    pub catalog: BTreeMap<String, Dependency>,
}

/// One declared entry program, which [`Package::executables`] keys by the name it is run by: the file it is compiled from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Executable {
    /// `<name>.crs` beside the manifest, unless its key's table stated one — or `exe.crs` for the package's own executable, which is found rather than declared. Deriving a path from a declared name is not disk discovery: for a key, declaration still decides existence.
    pub path: PathBuf,
}

/// One dependency row: the resolver that answers for a name, and what that resolver needs in order to.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Dependency {
    /// A live member of the governing umbrella, unpinned because live code has no pin.
    Member,
    /// The governing umbrella's `[catalog]` row of this name.
    Catalog,
    /// A repository at an exact revision, accepted by hash.
    Git {
        url: Address,
        /// The fetch instruction — the thing a remote can be asked for. Opaque: compared for equality, never interpreted, so the compiler needs no notion of a registry, a version scheme, or a VCS.
        rev: String,
        hash: TreePin,
    },
    /// A live sibling on disk, for a project with no umbrella over it.
    Path { path: PathBuf },
}

impl Dependency {
    /// The snapshot this row pins, for a fetchable source. Live code pins nothing, so two live rows agree only by resolving to one place.
    pub fn snapshot(&self) -> Option<Snapshot> {
        match self {
            Self::Git { rev, hash, .. } => Some(Snapshot {
                rev: rev.clone(),
                hash: hash.clone(),
            }),
            _ => None,
        }
    }

    /// How this row, stated by a package at `at` inside a delivered tree, is covered by a hash: a `git` row by its own, and a `path` by the tree's, where it stays inside it. `at` is the package's directory below the tree's root, `` at the root itself.
    ///
    /// Read off the spelling alone, the filesystem never asked: a delivered tree holds no symbolic link, so where a path leads inside it is where its segments say, and a path that leaves it is refused whether or not anything stands where it leads.
    pub fn covered(&self, at: &Path) -> Result<Covered, Uncovered> {
        match self {
            Self::Git { .. } => Ok(Covered::Pinned),
            Self::Member => Err(Uncovered::Member),
            Self::Catalog => Err(Uncovered::Catalog),
            Self::Path { path } => {
                let mut within = at.to_path_buf();
                for component in path.components() {
                    match component {
                        Component::Normal(segment) => within.push(segment),
                        Component::CurDir => {}
                        Component::ParentDir => {
                            if !within.pop() {
                                return Err(Uncovered::Climbing(path.clone()));
                            }
                        }
                        Component::RootDir | Component::Prefix(_) => {
                            return Err(Uncovered::Rooted(path.clone()));
                        }
                    }
                }

                Ok(Covered::Within(within))
            }
        }
    }
}

/// How a row of a delivered package is covered by a hash ([`Dependency::covered`]).
#[derive(Debug, PartialEq, Eq)]
pub enum Covered {
    /// A `git` row, by the hash it states: a delivery of its own.
    Pinned,
    /// A `path` into the delivered tree, by the tree's own hash: where it leads below the tree's root.
    Within(PathBuf),
}

/// What a row of a delivered package names that the delivery's hash does not cover ([`Dependency::covered`]), as a refusal states it.
#[derive(Debug, PartialEq, Eq)]
pub enum Uncovered {
    /// `member = true`, answered by the umbrella of whoever compiles the package.
    Member,
    /// `catalog = true`, answered by the umbrella of whoever compiles the package.
    Catalog,
    /// A `path` from the filesystem's root.
    Rooted(PathBuf),
    /// A `path` whose `..` leaves the tree.
    Climbing(PathBuf),
}

impl fmt::Display for Uncovered {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Member => formatter
                .write_str("`member = true`, which the umbrella of whoever compiles it answers"),
            Self::Catalog => formatter
                .write_str("`catalog = true`, which the umbrella of whoever compiles it answers"),
            Self::Rooted(path) => write!(
                formatter,
                "`path = \"{}\"`, a place outside the tree",
                path.display()
            ),
            Self::Climbing(path) => write!(
                formatter,
                "`path = \"{}\"`, which climbs out of the tree",
                path.display()
            ),
        }
    }
}

/// Exactly what a row pins: the instruction that fetches it, and the criterion that accepts it.
///
/// **`url` is not part of it, and that omission is the rule.** Acceptance is by hash, so any transport may deliver the bytes — which makes two dependents pinning one tree through different mirrors an *agreement*, not a conflict. This is the type the resolver compares, so what it leaves out is what a conflict is allowed to differ in. Where a fetch must actually be performed, `Acquisition` carries this alongside the transport that answers for it.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Snapshot {
    pub rev: String,
    pub hash: TreePin,
}

/// The manifest as TOML spells it, with every field optional.
///
/// Deserializing straight into one shape per mode would make "declares both" a failure naming whichever shape was tried second, and "declares neither" a failure naming both. Those are this crate's refusals to write, so the deserializer is handed a shape that accepts either and nothing is decided until [`Document::classify`].
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct Document {
    name: Option<String>,
    compiler: Option<String>,
    format: Option<FormatSettings>,
    description: Option<String>,
    default: Option<String>,
    dependencies: Option<BTreeMap<String, DependencyRow>>,
    executables: Option<BTreeMap<String, ExecutableRow>>,
    foreign: Option<BTreeMap<String, ForeignRow>>,
    members: Option<Vec<String>>,
    catalog: Option<BTreeMap<String, DependencyRow>>,
}

impl Document {
    /// Which mode this document is in, and what that answer costs.
    fn classify(self) -> Result<Manifest, Refused> {
        let package = declared(&[
            ("name", self.name.is_some()),
            ("description", self.description.is_some()),
            ("default", self.default.is_some()),
            ("dependencies", self.dependencies.is_some()),
            ("executables", self.executables.is_some()),
            ("foreign", self.foreign.is_some()),
        ]);
        let umbrella = declared(&[
            ("members", self.members.is_some()),
            ("catalog", self.catalog.is_some()),
        ]);

        match (package.is_empty(), umbrella.is_empty()) {
            (false, false) => Err(Refused::of("ambiguous manifest")
                .stating(format_args!(
                    "this manifest declares {package} beside {umbrella}"
                ))
                .stating("a manifest is a package or an umbrella, never both")
                .stating("a package holds definitions, and an umbrella holds packages")
                .stating("make an umbrella one directory up, with this package as a member")
                .entry([match self.members.is_some() {
                    true => "members",
                    false => "catalog",
                }])),
            (true, true) => Err(Refused::of("empty manifest")
                .stating("this manifest declares neither a package nor an umbrella")
                .stating("a package states `name`, and an umbrella states `members`")
                .stating(format_args!("a bare `.crs` file needs no {MANIFEST}"))),
            (false, true) => self.package().map(Manifest::Package),
            (true, false) => self.umbrella().map(Manifest::Umbrella),
        }
    }

    /// This document read as a package.
    fn package(self) -> Result<Package, Refused> {
        let Some(spelling) = self.name else {
            return Err(Refused::of("missing name")
                .stating("this package declares no `name`")
                .stating("a name is its mount prefix, and every consumer's way to refer to it"));
        };
        let name = package_name(&spelling).map_err(|refused| refused.value(["name"]))?;
        let dependencies = table(self.dependencies.unwrap_or_default(), "dependencies")?;
        without_library_rows(&name, &dependencies)?;

        let mut executables = BTreeMap::new();
        for (written, row) in self.executables.unwrap_or_default() {
            let executable = row
                .executable(&written)
                .map_err(|refused| refused.under(["executables", written.as_str()]))?;
            executables.insert(written, executable);
        }

        // `default` is a reference like any other, so a dangling one is refused here rather than discovered by a `curios run` that finds nothing. The package's own name is exempt: it is the one name [`Package::discovered`] may still add, from an `exe.crs` this pass cannot see — and when that file turns out to be absent too, `curios run` refuses it by name before anything elaborates.
        if let Some(default) = &self.default
            && default != &name
            && !executables.contains_key(default)
        {
            return Err(Refused::of("unknown executable")
                .stating(format_args!("`default` names `{default}`"))
                .stating("this package declares no executable of that name")
                .value(["default"]));
        }

        let mut foreign = BTreeMap::new();
        for (written, row) in self.foreign.unwrap_or_default() {
            let provider = row
                .foreign(&name, &written, &foreign)
                .map_err(|refused| refused.under(["foreign", written.as_str()]))?;
            foreign.insert(written, provider);
        }

        Ok(Package {
            name,
            compiler: self.compiler.map(|version| version.parse()).transpose()?,
            format: self.format.map(FormatSettings::checked).transpose()?,
            description: self.description,
            default: self.default,
            dependencies,
            executables,
            foreign,
        })
    }

    /// This document read as an umbrella.
    fn umbrella(self) -> Result<Umbrella, Refused> {
        let catalog = table(self.catalog.unwrap_or_default(), "catalog")?;

        // A catalog row is what a member's marker resolves *to*, so it cannot be a marker itself: umbrellas do not nest, and nothing sits above one to answer a marker it wrote.
        if let Some((name, marker)) = catalog.iter().find_map(|(name, row)| match row {
            Dependency::Member => Some((name, "member")),
            Dependency::Catalog => Some((name, "catalog")),
            Dependency::Git { .. } | Dependency::Path { .. } => None,
        }) {
            return Err(Refused::of("misplaced marker")
                .stating(format_args!("the catalog row `{name}` is a marker"))
                .stating("a catalog row is what a marker resolves to")
                .stating("it states `git` or `path`")
                .entry(["catalog", name.as_str(), marker]));
        }

        Ok(Umbrella {
            compiler: self
                .compiler
                .ok_or_else(|| {
                    Refused::of("missing compiler version")
                        .stating("this umbrella states no `compiler`")
                        .stating(format_args!(
                            "write it as `compiler = \"{}\"`, and its members inherit it",
                            CompilerVersion::current()
                        ))
                })?
                .parse()?,
            format: self.format.map(FormatSettings::checked).transpose()?,
            members: self
                .members
                .unwrap_or_default()
                .into_iter()
                .map(PathBuf::from)
                .collect(),
            catalog,
        })
    }
}

/// One dependency row as TOML spells it: the key that names its source, and the union of every field any source takes.
///
/// The source is the key the row states — `git`, `path`, or a marker, `member` or `catalog` — as a foreign row's delivery is a carried or a fetched file by which of `path` and `url` it states, so a row means the keys it states and no field beside them says what the others mean. The union rather than one shape per source, because which fields a row may carry is a refusal this crate writes: a row missing its pin should be told which pin, not told that no shape matched.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct DependencyRow {
    catalog: Option<bool>,
    git: Option<String>,
    member: Option<bool>,
    path: Option<String>,
    rev: Option<String>,
    hash: Option<String>,
}

impl DependencyRow {
    /// What this row resolves to, or which source it names besides another, or which field its source cannot use — or requires.
    fn dependency(self) -> Result<Dependency, Refused> {
        let Self {
            catalog,
            git,
            member,
            path,
            rev,
            hash,
        } = self;

        // One source a row: two leave nothing to decide which is meant, and none names no place. The second is the later in the order the table is read.
        let sources = [
            ("catalog", catalog.is_some()),
            ("git", git.is_some()),
            ("member", member.is_some()),
            ("path", path.is_some()),
        ]
        .into_iter()
        .filter_map(|(key, stated)| stated.then_some(key))
        .collect::<Vec<_>>();
        let source = match sources.as_slice() {
            [source] => *source,
            [] => {
                return Err(Refused::of("missing source")
                    .stating("this row names no source")
                    .stating("a row states `git`, `path`, `member = true` or `catalog = true`"));
            }
            [first, second, ..] => {
                return Err(Refused::of("conflicting fields")
                    .stating(format_args!("this row states `{first}` beside `{second}`"))
                    .stating("a dependency comes from one source")
                    .entry([*second]));
            }
        };

        // A marker says yes or nothing: `member = false` would name a source and deny it at once.
        if let Some(marker) = [("catalog", catalog), ("member", member)]
            .into_iter()
            .find_map(|(marker, marked)| (marked == Some(false)).then_some(marker))
        {
            return Err(misshapen(
                &Code(false).to_string(),
                "`true`",
                vec![Step::key(marker)],
            ));
        }

        // Exactly the pins this source takes, in both directions, so a pin is never quietly ignored and never quietly defaulted: a `rev` on a live row is a pin somebody believed in.
        if let Some(field) = [("rev", rev.is_some()), ("hash", hash.is_some())]
            .into_iter()
            .find_map(|(field, stated)| (stated && git.is_none()).then_some(field))
        {
            return Err(Refused::of("surplus field")
                .stating(format_args!("this row's source is `{source}`"))
                .stating(format_args!("that source takes no `{field}`"))
                .entry([field]));
        }

        let require = |field: &str, value: Option<String>| {
            value.ok_or_else(|| {
                Refused::of("missing field")
                    .stating(format_args!("this row's source is `{source}`"))
                    .stating(format_args!("that source requires `{field}`"))
            })
        };

        Ok(match (git, path) {
            (Some(url), _) => Dependency::Git {
                url: Address::parse(&url).map_err(|said| Refused::saying(said).value(["git"]))?,
                rev: require("rev", rev)?,
                hash: TreePin::parse(&require("hash", hash)?)
                    .map_err(|said| Refused::saying(said).value(["hash"]))?,
            },
            (None, Some(path)) => Dependency::Path { path: path.into() },
            (None, None) if member.is_some() => Dependency::Member,
            (None, None) => Dependency::Catalog,
        })
    }
}

/// Where the WebAssembly module implementing a package's `foreign` declarations comes from.
///
/// Exclusive, as a [`Dependency`]'s sources are and for the same reason: a row states one or the other, never both, so nothing has to decide which wins. What the module must *be* is not here — that is the row's `hash`, which both deliveries state, because it answers a different question from where the bytes arrived.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Module {
    /// A file the package carries, at a plain relative path from the manifest. What a small package that would rather commit its module than publish one writes, and what a project building its own into a gitignored directory names.
    Filed(PathBuf),
    /// A file fetched once and filed in the cabinet. What a package whose module is too large to live in a source tree writes.
    Fetched(Address),
}

/// What a program is built to run on: the native host, or a browser.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Target {
    Native,
    Browser,
}

impl Target {
    /// Every target, in the order a reader meets them.
    pub const ALL: [Target; 2] = [Target::Native, Target::Browser];

    /// The target's one spelling: what `--target` takes, the `[foreign.<handle>.<target>]` table a provider states its delivery in, and the `.curios/<target>/` entry its products are written under.
    pub fn spelled(self) -> &'static str {
        match self {
            Target::Native => "native",
            Target::Browser => "browser",
        }
    }
}

/// The names a browser page holds for itself — its page, its loader and its module — which no file of any package may stand at: a `static` key, a carried gateway's path, or a fetched gateway's `<row>.js`.
pub const PAGE_FILES: [&str; 3] = ["index.html", "index.js", "index.wasm"];

/// One declared provider of `foreign` implementations, which [`Package::foreign`] keys by its handle: what each target links, and the export of it that answers each of the package's declarations it is named for.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Foreign {
    /// The WebAssembly module the native target links, where the provider states `[foreign.<handle>.native]`.
    pub native: Option<Delivery>,
    /// The JavaScript gateway a browser links, and the files its page serves beside it, where the provider states `[foreign.<handle>.browser]`.
    pub browser: Option<Gateway>,
    /// The export that answers each declaration, as `fully qualified path -> export name`: keyed by what is answered, so a provider states one export a declaration, and a declaration two providers claim is refused where the manifest is read. The manifest names each from the package's own root, and the qualified path is made of it and the package's name where the provider is read (`own_declaration`), so every path here lies under the package's prefix. A `foreign` declaration no entry names is the host's to answer, or is refused by name where a program reaches it.
    pub answers: BTreeMap<String, String>,
}

/// One file a target links for a foreign provider: where it comes from, and what it must be.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Delivery {
    pub module: Module,
    /// What the file must be, whichever way it arrived.
    ///
    /// **Stated for a carried file too, and that is the case it matters most for.** A fetched one is obviously unvouched-for until it is checked. A carried one *looks* covered by the tree hash its consumer pinned — and is, when the package was fetched from git. But the entry package is hashed against nothing, and `path` and `member` dependencies are deliberately unpinned, because live code has no pin. That is exactly where a locally built module lives, so without this the common case is the unchecked one.
    pub hash: FileHash,
}

/// What a browser links for a foreign provider: its gateway, and the files the page serves beside it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Gateway {
    /// The `.js` module whose exports answer the provider's declarations.
    pub delivery: Delivery,
    /// Each file or directory the page serves, by the page path it is served at, beside the package path it is read from, both plain relative: `[foreign.<handle>.browser.static]`.
    pub statics: BTreeMap<String, PathBuf>,
}

impl Gateway {
    /// Where the gateway of the foreign row `name` stands in a page, from its package's root.
    pub fn stands(&self, name: &str) -> String {
        stands(&self.delivery.module, name)
    }
}

/// Where a gateway delivered as `module` for the foreign row `name` stands in a page, from its package's root: at its path where the package carries it, and at `<name>.js` where it is fetched, since a fetched one has no path in the package.
fn stands(module: &Module, name: &str) -> String {
    match module {
        Module::Filed(path) => path
            .components()
            .map(|component| component.as_os_str().to_string_lossy())
            .collect::<Vec<_>>()
            .join("/"),
        Module::Fetched(_) => format!("{name}.js"),
    }
}

impl Foreign {
    /// What `target` links for this provider, where it states its table.
    pub fn delivery(&self, target: Target) -> Option<&Delivery> {
        match target {
            Target::Native => self.native.as_ref(),
            Target::Browser => self.browser.as_ref().map(|gateway| &gateway.delivery),
        }
    }
}

/// One `[foreign]` provider as TOML spells it under its handle: each target's delivery in a table of its own, and what its exports answer.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ForeignRow {
    native: Option<DeliveryRow>,
    browser: Option<GatewayRow>,
    answers: Option<BTreeMap<String, String>>,
}

/// A provider's `browser` table as TOML spells it: a delivery, and the files its page serves.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct GatewayRow {
    path: Option<String>,
    url: Option<String>,
    hash: Option<String>,
    #[serde(rename = "static")]
    statics: Option<BTreeMap<String, String>>,
}

/// One target's table of a provider as TOML spells it — the union of every field either delivery takes, for the reason [`DependencyRow`] is a union.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct DeliveryRow {
    path: Option<String>,
    url: Option<String>,
    hash: Option<String>,
}

impl Delivery {
    /// The file's bytes, accepted against this delivery's `hash`, for the provider `name`'s table of `target`.
    ///
    /// **Checked at the moment the bytes are used, whoever delivered them.** A fetched module is the cabinet's to answer for ([`Cabinet::module`]), which hashes it again: it was accepted once, when it was filed, and checking again costs one digest over a file about to be compiled, so an entry edited after the fact is refused rather than linked, and fetched again by the next `curate`. A carried module has no fetch to have been checked at, so this is its only check and the reason the row states a hash at all.
    ///
    /// `directory` is the package's own, which a carried module's path is relative to; `cabinet` answers for a fetched one, where the entry's name is already the digest.
    pub fn bytes(
        &self,
        name: &str,
        target: Target,
        directory: &Path,
        cabinet: &Cabinet,
    ) -> Result<Vec<u8>, Box<Report>> {
        // The provider's table of this target, in its package's manifest, which is where its `hash` is written.
        let written = Row::of(
            directory.join(MANIFEST),
            ["foreign", name, target.spelled()],
        );
        let path = match &self.module {
            Module::Filed(path) => directory.join(path),
            Module::Fetched(url) => {
                return cabinet.module(&self.hash).map_err(|unheld| {
                    unheld.refused(
                        &written,
                        format_args!("the foreign module `{name}` is fetched from `{url}`"),
                        "module",
                        &self.hash,
                    )
                });
            }
        };

        let bytes = read_file(&path).map_err(|error| {
            written.refuse(
                Refused::of("unreadable file")
                    .stating(format_args!(
                        "the foreign module `{name}` is read from {}",
                        path.display()
                    ))
                    .stating(OsError(&error)),
            )
        })?;

        let delivered = FileHash::of_bytes(&bytes);
        if delivered != self.hash {
            // The two conditions rather than one instruction: a re-pin is the ordinary answer here and the alarming one, and which it is depends on something only the reader knows.
            return Err(written.refuse_at(
                "hash",
                Refused::of("hash mismatch")
                    .stating(format_args!(
                        "the foreign module `{name}` is not what its row pins"
                    ))
                    .stating(format_args!("path: `{}`", path.display()))
                    .stating(format_args!("obtained: {}", Code(&delivered)))
                    .stating(format_args!("expected: {}", Code(&self.hash)))
                    .stating("intended if you rebuilt the module from source you control")
                    .stating("pay close attention if you did not, or a dependency delivered it")
                    .trying(format!(
                        "{} --refresh",
                        Subject::Foreign(target).invocation(name)
                    )),
            ));
        }

        Ok(bytes)
    }
}

impl ForeignRow {
    /// This table as the provider `name` of the package `package`, against the ones read before it, its refusals written of the provider, which whoever reads the table places under its key.
    fn foreign(
        self,
        package: &str,
        name: &str,
        declared: &BTreeMap<String, Foreign>,
    ) -> Result<Foreign, Refused> {
        let Self {
            native,
            browser,
            answers,
        } = self;

        canonical(name)?;

        if native.is_none() && browser.is_none() {
            return Err(Refused::of("missing module")
                .stating(format_args!("`{name}` names no module"))
                .stating(format_args!(
                    "state `[foreign.{name}.native]` for what the native target links"
                ))
                .stating(format_args!(
                    "or `[foreign.{name}.browser]` for what a browser does"
                ))
                .stating("each has a `hash`, and either a `path` or a `url`")
                .stating("a `path` names a file the package carries")
                .stating("a `url` names one it fetches"));
        }
        let native = native
            .map(|row| row.delivery(name, Target::Native))
            .transpose()
            .map_err(|refused| refused.under(["native"]))?;
        let browser = browser
            .map(|row| row.gateway(name))
            .transpose()
            .map_err(|refused| refused.under(["browser"]))?;

        // Each declaration is claimed once across the package's providers: nothing chooses between two answers, and the providers of one manifest are where two claims on one declaration can be written.
        let mut claimed = BTreeMap::new();
        for (spelled, export) in answers.unwrap_or_default() {
            let answer = |refused: Refused| refused.entry(["answers", spelled.as_str()]);
            let declaration = own_declaration(package, &spelled, name).map_err(answer)?;

            if let Some((other, _)) = declared
                .iter()
                .find(|(_, foreign)| foreign.answers.contains_key(&declaration))
            {
                return Err(answer(
                    Refused::of("duplicate answer")
                        .stating(format_args!(
                            "two rows answer `{declaration}`: `{other}` and `{name}`"
                        ))
                        .stating("a declaration is answered by one export of one module"),
                ));
            }

            claimed.insert(declaration, export);
        }

        Ok(Foreign {
            native,
            browser,
            answers: claimed,
        })
    }
}

impl DeliveryRow {
    /// This table of the foreign row `name`, the one for `target`, as what that target links.
    fn delivery(self, name: &str, target: Target) -> Result<Delivery, Refused> {
        let Self { path, url, hash } = self;

        delivered(path, url, hash, name, target)
    }
}

impl GatewayRow {
    /// This `browser` table of the foreign row `name`, as what a browser links for it.
    ///
    /// **The page's own names are refused here, for every package.** A gateway the package carries stands at its path in the page, a fetched one at `<row>.js`, and a `static` key at itself, so each of [`PAGE_FILES`] is refused where the manifest is read rather than where a page is put together, and in a library as in a program, so no package can come to depend on standing there.
    fn gateway(self, name: &str) -> Result<Gateway, Refused> {
        let Self {
            path,
            url,
            hash,
            statics,
        } = self;

        let delivery = delivered(path, url, hash, name, Target::Browser)?;
        held_by_the_page(
            &stands(&delivery.module, name),
            &format!("the gateway of the foreign row `{name}`"),
        )?;

        let mut served = BTreeMap::new();
        for (page, package) in statics.unwrap_or_default() {
            let subject = format!("the static file `{page}` of the foreign row `{name}`");
            let entry = |refused: Refused| refused.entry(["static", page.as_str()]);
            let valued = |refused: Refused| refused.value(["static", page.as_str()]);

            plain_static(&page, &subject, "page path").map_err(entry)?;
            held_by_the_page(&page, &subject).map_err(entry)?;
            let read = plain_static(&package, &subject, "package path").map_err(valued)?;
            // What a name that begins with a dot holds is a repository's, a tool's or the toolchain's own, a token among it, and a page's JavaScript reads what its page serves.
            if let Some(hidden) = package.split('/').find(|name| name.starts_with('.')) {
                return Err(valued(
                    Refused::of("invalid path")
                        .stating(format_args!("{subject} is read from `{package}`"))
                        .stating(format_args!(
                            "a page serves nothing whose name begins with a dot: `{hidden}`"
                        ))
                        .stating("keep the file under another name")
                        .stating(format_args!("the page still has it at `{page}`")),
                ));
            }

            served.insert(page, read);
        }

        Ok(Gateway {
            delivery,
            statics: served,
        })
    }
}

/// Refuse a page path `stands` that one of [`PAGE_FILES`] is, for `subject`.
fn held_by_the_page(stands: &str, subject: &str) -> Result<(), Refused> {
    match PAGE_FILES.contains(&stands) {
        true => Err(Refused::of("reserved path")
            .stating(format_args!("{subject} would stand at `{stands}`"))
            .stating("the page holds that path for itself")
            .stating(format_args!(
                "no file of a package may stand at {}",
                PAGE_FILES.map(|file| format!("`{file}`")).join(", ")
            ))),
        false => Ok(()),
    }
}

/// `path`, one side of a `static` entry for `subject`, as a plain relative path naming something.
fn plain_static(path: &str, subject: &str, side: &str) -> Result<PathBuf, Refused> {
    plain(path).map_err(|unplain| match unplain {
        Unplain::Empty => {
            Refused::of("invalid path").stating(format_args!("{subject} has an empty {side}"))
        }
        unplain => Refused::of("invalid path")
            .stating(format_args!("{subject} has the {side} `{path}`"))
            .stating(unplain)
            .stating("a `static` entry names a page path, and a file inside the package")
            .stating(A_PLAIN_PATH_HAS_NONE),
    })
}

/// The delivery a target's table states, for the foreign row `name`.
fn delivered(
    path: Option<String>,
    url: Option<String>,
    hash: Option<String>,
    name: &str,
    target: Target,
) -> Result<Delivery, Refused> {
    let invocation = Subject::Foreign(target).invocation(name);
    let target = target.spelled();

    // Where the file comes from: one spelling or the other, checked in both directions so neither is quietly ignored nor quietly defaulted — `DependencyRow`'s rule, applied to the other thing a manifest delivers.
    let module = match (path, url) {
        (Some(path), None) => Module::Filed(plain_relative(&path, name)?),
        (None, Some(url)) => Module::Fetched(
            Address::parse(&url).map_err(|said| Refused::saying(said).value(["url"]))?,
        ),
        (Some(_), Some(_)) => {
            return Err(Refused::of("conflicting fields")
                .stating(format_args!(
                    "`{name}` states `path` beside `url` in `[foreign.{name}.{target}]`"
                ))
                .stating("a file is carried by the package or fetched, never both")
                .entry(["url"]));
        }
        (None, None) => {
            return Err(Refused::of("missing field")
                .stating(format_args!(
                    "`{name}` names no file in `[foreign.{name}.{target}]`"
                ))
                .stating("state a `path` if the package carries it, or a `url` to fetch it"));
        }
    };

    // Both deliveries state it, because it answers what the file *is* rather than where it came from — and the carried case is the one that would otherwise go unchecked, since the tree holding it may be the entry package or a live path dependency, neither of which is pinned.
    let Some(hash) = hash else {
        return Err(Refused::of("missing hash")
            .stating(format_args!(
                "`{name}` states no `hash` in `[foreign.{name}.{target}]`"
            ))
            .stating("a file is accepted against one however it arrives")
            .trying(format!("{invocation} --refresh")));
    };

    Ok(Delivery {
        module,
        hash: FileHash::parse(&hash).map_err(|said| Refused::saying(said).value(["hash"]))?,
    })
}

/// The qualified name of the declaration `spelled` names in the library of the package `package`, for the foreign row `row`.
///
/// **A module answers its own package's declarations, and the spelling is what makes that so.** The path is read from the package's root, plain and relative as an executable's is, so every declaration it can name lies under the package's own prefix: a claim on another package's row, or on the standard library's, has no spelling, and nothing later has to hold a claim to its claimant. An absolute path is refused here, where the manifest is read.
fn own_declaration(package: &str, spelled: &str, row: &str) -> Result<String, Refused> {
    if let Some(absolute) = spelled.strip_prefix('/') {
        let own = absolute
            .strip_prefix(package)
            .and_then(|rest| rest.strip_prefix('/'));

        return Err(match own {
            Some(relative) => Refused::of("unrooted name")
                .stating(format_args!("`{row}` says an export answers `{spelled}`"))
                .stating("a declaration is named from the package's own root")
                .stating(format_args!("write `{relative}`")),
            None => Refused::of("unknown declaration")
                .stating(format_args!("`{row}` says an export answers `{spelled}`"))
                .stating(format_args!("that is no declaration of `/{package}`"))
                .stating("a module answers the declarations of its own package alone")
                .stating("each is named from the package's root")
                .stating(format_args!(
                    "`digest/sha256` names `/{package}/digest/sha256`"
                )),
        });
    }

    for segment in spelled.split('/') {
        canonical(segment)?;
    }

    Ok(format!("/{package}/{spelled}"))
}

/// A path a row names inside its own package, refused where it is not one — the rule an executable's `path` keeps too.
fn plain_relative(path: &str, subject: &str) -> Result<PathBuf, Refused> {
    plain(path).map_err(|unplain| {
        Refused::of("invalid path")
            .stating(format_args!("`{subject}` names the module `{path}`"))
            .stating(unplain)
            .stating(A_ROW_NAMES_A_FILE)
            .stating(A_PLAIN_PATH_HAS_NONE)
            .value(["path"])
    })
}

/// Why a spelling is no plain relative path: what [`plain`] found in it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Unplain {
    /// Nothing is spelled.
    Empty,
    /// It begins with `/`, naming a place outside every package.
    Rooted,
    /// Two `/` stand together, or one ends it: a second spelling of the path without it.
    EmptySegment,
    /// A segment of `.` or `..`, which names a place by where another stands.
    Relative(&'static str),
}

impl fmt::Display for Unplain {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Empty => formatter.write_str("it is empty"),
            Self::Rooted => formatter.write_str("its leading `/` is no plain relative path"),
            Self::EmptySegment => {
                formatter.write_str("it has an empty segment, between two `/` or after the last")
            }
            Self::Relative(segment) => {
                write!(formatter, "its `{segment}` is no plain relative path")
            }
        }
    }
}

/// How a row names a file of its package, as each refusal of the path it names says it.
pub const A_ROW_NAMES_A_FILE: &str =
    "a row names a file of the package by its path from the manifest";

/// What no path [`plain`] takes holds, as each refusal of one says it.
pub const A_PLAIN_PATH_HAS_NONE: &str =
    "such a path has no `.`, no `..`, no empty segment, no leading `/`";

/// `spelled` as a path inside a package, read by its `/`-separated segments, or what makes it none.
///
/// **A path has one spelling**, because the checks that keep a file in one unit and the page's own names compare a path as written. Read by its segments rather than by `Path::components`, which reads `a//b`, `a/./b` and `a/b/` as `a/b`: each of those is a second spelling of a path, and is refused as one. Each caller words its own refusal, since what the path names is the caller's to say.
pub fn plain(spelled: &str) -> Result<PathBuf, Unplain> {
    if spelled.is_empty() {
        return Err(Unplain::Empty);
    }
    if spelled.starts_with('/') {
        return Err(Unplain::Rooted);
    }

    match spelled.split('/').find_map(|segment| match segment {
        "" => Some(Unplain::EmptySegment),
        "." => Some(Unplain::Relative(".")),
        ".." => Some(Unplain::Relative("..")),
        _ => None,
    }) {
        Some(unplain) => Err(unplain),
        None => Ok(PathBuf::from(spelled)),
    }
}

/// One `[executables]` entry as TOML spells it, under the name it is run by.
#[derive(Deserialize)]
#[serde(deny_unknown_fields)]
struct ExecutableRow {
    path: Option<String>,
}

impl ExecutableRow {
    /// This entry as the entry program `name` declares, its refusals written of the entry, which whoever reads the table places at its key.
    fn executable(self, name: &str) -> Result<Executable, Refused> {
        let Self { path } = self;

        if name == "_" {
            return Err(Refused::of("invalid name")
                .stating("`_` names nothing, and an executable is run by its name"));
        }
        if !is_identifier(name) {
            return Err(Refused::of("invalid name")
                .stating(format_args!(
                    "the executable `{name}` is not named by one identifier"
                ))
                .stating("`curios run` could not tell it from a file argument"));
        }

        // One rule for every key, including the package's own name: a declared executable is compiled from the file named after it. `exe.crs` is not a default here — it is what `Package::discovered` finds when *no* key claims the package's name, so writing a key always means what it says and never silently redirects an existing package's file.
        let spelled = path.unwrap_or_else(|| format!("{name}.{EXTENSION}"));

        // An entry names a file inside its package by the path the package spells, plainly: the check below compares that spelling, and `./lib.crs` or `app/../lib.crs` would walk past it to fail later as a parse error inside the header (law 4). Resolving the spelling instead would resolve `..` lexically through symlinks the package cannot see.
        let path = plain(&spelled).map_err(|unplain| {
            Refused::of("invalid path")
                .stating(format_args!(
                    "the executable `{name}` is compiled from `{spelled}`"
                ))
                .stating(unplain)
                .stating(A_ROW_NAMES_A_FILE)
                .stating(A_PLAIN_PATH_HAS_NONE)
                .value(["path"])
        })?;

        // The library header is the library's root, so no program is compiled from it.
        if path == Path::new(LIBRARY) {
            return Err(Refused::of("misplaced executable")
                .stating(format_args!("`{name}` is compiled from `{LIBRARY}`"))
                .stating("that file is the package's library header"));
        }

        Ok(Executable { path })
    }
}

/// The keys of `keys` that are present, listed for a refusal that names both parties.
fn declared(keys: &[(&'static str, bool)]) -> String {
    keys.iter()
        .filter(|(_, present)| *present)
        .map(|(key, _)| format!("`{key}`"))
        .collect::<Vec<_>>()
        .join(" and ")
}

/// Every row of the table `key` names, by the canonical name each is filed under.
fn table(
    rows: BTreeMap<String, DependencyRow>,
    key: &str,
) -> Result<BTreeMap<String, Dependency>, Refused> {
    rows.into_iter()
        .map(|(written, row)| {
            let placed = |refused: Refused| refused.under([key, written.as_str()]);

            Ok((
                dependency_name(&written).map_err(placed)?,
                row.dependency().map_err(placed)?,
            ))
        })
        .collect()
}

/// Refuse the first row of `dependencies` where the package `name` is the standard library's: every package is compiled over the library, so nothing is compiled before it for it to depend on.
fn without_library_rows(
    name: &str,
    dependencies: &BTreeMap<String, Dependency>,
) -> Result<(), Refused> {
    match dependencies.keys().next() {
        Some(row) if name == SYNTAX.roots.std => Err(Refused::of("misplaced dependency")
            .stating(format_args!(
                "`{name}` is the standard library, and depends on no package"
            ))
            .stating("every package is compiled over it")
            .stating("delete the row, or give the package another name")
            .under(["dependencies", row.as_str()])),
        _ => Ok(()),
    }
}

/// The name a row of dependencies files its package under by `written`: a [`canonical`] one, and not the standard library's.
///
/// Every package reaches the library with no row, so a row of its name could only put another in its place, and not beneath the package that wrote it alone: a program has one library, so the row of a dependency would replace it under whoever depends on that.
fn dependency_name(written: &str) -> Result<String, Refused> {
    let name = canonical(written)?;
    if name == SYNTAX.roots.std {
        return Err(Refused::of("reserved name")
            .stating(format_args!(
                "`{name}` is the standard library, and needs no row"
            ))
            .stating("delete the row"));
    }

    Ok(name)
}

/// The canonical name `written` states, refused when it is not one.
///
/// **A name is one word, and that is the whole rule.** It is the prefix the package mounts at, and a prefix is an atom: `myorg` in a hypothetical `myorg/json` would denote nothing on its own, so admitting segments here would make every package silently declare namespaces nobody wrote. A segment of names is a real thing to want, but it belongs to a package's own modules, where somebody declares each one.
pub fn canonical(written: &str) -> Result<String, Refused> {
    let refuse = |reason: &str| {
        Refused::of("invalid name")
            .stating(format_args!("`{written}` is no name a path could spell"))
            .stating(reason)
            .stating("a name is one identifier: no dashes, no `/`, no keyword")
    };

    match written {
        "" => Err(refuse("it is empty")),
        // `is_identifier` rejects a `/` along with everything else a segment could not be, so the one-word rule needs no separate check for it.
        _ if !is_identifier(written) => Err(refuse("it is no identifier")),
        _ if is_reserved(written) => Err(refuse("it is a keyword")),
        "_" => Err(refuse("it names nothing")),
        _ => Ok(written.to_string()),
    }
}

/// The name a package gives itself by `written`: a [`canonical`] one, and not the root the compiler mounts beneath every package.
///
/// **`std` is a name like any other here**, and the package that takes it is the standard library, compiled in the archived one's place. The root beneath it is no package's in any reading: only the library may name it, so whatever took its name could be reached by nobody.
pub fn package_name(written: &str) -> Result<String, Refused> {
    let name = canonical(written)?;
    if name == SYNTAX.roots.sys {
        return Err(Refused::of("invalid name")
            .stating(format_args!(
                "`{name}` is the compiler's own root, mounted beneath every package"
            ))
            .stating("give the package another name"));
    }

    Ok(name)
}
