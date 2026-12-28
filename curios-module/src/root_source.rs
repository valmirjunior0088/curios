//! Where a unit's module bodies come from.
//!
//! **The layout rule:** `mod x` declared in a namespace's header resolves to `x.crs` in that namespace's directory. A unit's root — a library's `lib.crs`, a program's entry, a file checked as a module of its own — has the directory it sits in as its namespace's, and every other module its stem directory: `mod util` in `<dir>/main.crs` reads `<dir>/util.crs`, and `util`'s own children read from `<dir>/util/`. Below the root a qualified name's tail and its path are one string, which is how the library's `/json/parse/lexer` is `parse/lexer.crs` beside its manifest ([`RootSource::namespace_of`]).
//!
//! A stem is never part of a name. `<dir>` and `main` are spelling, and `/util` is the qualifier.
//!
//! Every file a source reads passes through one of two doors, [`RootSource::read`] for its text and [`RootSource::load`] for its tree, which hold one source for each distinct text of a file per thread and parse it at most once: see [`parsed`].

use {
    super::{Error, LoadError, PackageRoot},
    curios_common::{
        Mount, Qualifier, RootKind, Source, SourceName, identity, is_identifier, read_text, recurse,
    },
    curios_surface::{Module, TopItem},
    std::{
        cell::RefCell,
        collections::{BTreeMap, BTreeSet, HashMap},
        iter,
        path::{Path, PathBuf},
        rc::Rc,
        sync::Arc,
    },
};

/// The modules a unit is lowered from: one base per prefix it mounts.
///
/// **A source is a resolver, never an assumed filesystem.** Turning a qualifier into a module is the whole contract, which is why a directory and a tree already in memory are two bases here rather than two kinds of unit. `curios-js` supplies every body inline and compiles with no filesystem at all; a build script hands the fixed prelude over already parsed; a package read from disk is read lazily, one header at a time. Fetching stays separable for the same reason — whatever placed the bytes, what arrives here is a base.
///
/// Lookup is longest-match over the claimed prefixes, exactly as [`Mount::owning`] is everywhere else, and the mounts of one source are pairwise disjoint because a unit claims each of its prefixes once.
pub struct RootSource {
    bases: Vec<(Mount, Base)>,
    /// The mount whose interface the unit documents, with its description — a package's library with the manifest's sentence, the standard library with a constant. At most one, so a unit has one record; `None` for every other unit, since a program has no consumer and a prelude mount nobody names has no page. See [`RootSource::documented`].
    documented: Option<(Qualifier, Option<String>)>,
    /// The prefixes this unit declared a dependency on, and so the only ones its names may resolve into — `None` when nothing declared any, which is every caller with no manifest to read one out of. See [`RootSource::declaring`].
    declares: Option<Vec<Qualifier>>,
    /// The `foreign` declarations a module of this unit's package answers, each by its qualified name beside the manifest row that says so. See [`RootSource::answering`].
    answers: Vec<(String, String)>,
    /// Whether the unit is built or tested. See [`RootSource::tested`].
    compiled: Compiled,
    /// Text consulted before the disk for every file this source would read. See [`Overlay`].
    overlay: Overlay,
    /// Every file this source has read, by the path it was read as. See [`RootSource::reads`].
    ///
    /// Interior mutability because resolution is a `&self` operation everywhere above this, and recording what was read is not a reason to thread `&mut` through the lowering. Nothing here is `Send` — a surface module is an `Rc` tree — so this costs no bound that was not already spent.
    reads: RefCell<BTreeMap<PathBuf, Arc<Source>>>,
    /// The module whose own modules lie in each directory a file was read from, by what the directory resolves to. See [`RootSource::kept_apart`].
    kept: RefCell<BTreeMap<PathBuf, Qualifier>>,
}

/// What a unit is compiled for: built, for a program or a unit compiled after it, or tested, as the subject of a test compilation. A tested unit holds its `test` declarations and a built one none, so the same source is two units.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
#[curios_archive::archived]
pub enum Compiled {
    Built,
    Tested,
}

/// What a walk of `mod` chains does at a file it cannot read: refuse the walk, as a listing of a unit's files that is relied on does, or end that branch there, as a claim on files made before anything has read them does.
#[derive(Clone, Copy)]
enum Unreadable {
    Refuses,
    EndsBranch,
}

/// Where one mount's modules are.
enum Base {
    /// Read from disk. `header` is the file the mount's own namespace is declared in, and everything below the prefix reads from `directory`: `<prefix>/a/b` is `<directory>/a/b.crs`. `package` is the package the files are read for, which names each of them ([`RootSource::reading_for`]); none for a loose file.
    Disk {
        header: Header,
        directory: PathBuf,
        package: Option<PackageRoot>,
    },
    /// Supplied already parsed, by canonical qualifier, the mount's own header filed under the prefix itself.
    Supplied(BTreeMap<Qualifier, Module>),
    /// A text no file holds, the root's own: standard input, or a pipe a path names, written as a module. It sits in no directory, so a file-backed `mod` in it is unfound.
    Text(Arc<Source>),
}

/// The file a mount's own namespace is declared in, by who reads it.
enum Header {
    /// The entry program's, which its caller parsed as the program it is ([`Entrypoint`](curios_surface::Entrypoint)) and this source never reads: named for which program the unit is.
    InHand(PathBuf),
    /// Read through this source, as every file below it is.
    Read(PathBuf),
}

impl Header {
    /// The file, whoever reads it.
    fn file(&self) -> &Path {
        match self {
            Header::InHand(file) | Header::Read(file) => file,
        }
    }

    /// The file, where this source is what reads it.
    fn read(&self) -> Option<&Path> {
        match self {
            Header::InHand(_) => None,
            Header::Read(file) => Some(file),
        }
    }
}

impl RootSource {
    /// The entry program with no filesystem: every `mod` it declares must carry an inline body. Used by tests exercising resolution in isolation, and by embedders (`curios-js`) with no filesystem at all.
    pub fn none() -> Self {
        Self::over(vec![(root_mount(), Base::Supplied(BTreeMap::new()))])
    }

    /// The entry program written in `header`, its own modules beside it: `mod util` in `<dir>/main.crs` reads `<dir>/util.crs`.
    ///
    /// `header` is never read — the entry's own body is its [`Entrypoint`](curios_surface::Entrypoint), which the caller already has — so the path is here for the directory it names and to say which program this is ([`headers`](Self::headers)), and an entrypoint parsed from a string can still be given one.
    pub fn entry(header: &Path) -> Self {
        Self::over(vec![(
            root_mount(),
            Base::Disk {
                header: Header::InHand(header.to_path_buf()),
                directory: Self::namespace_of(header),
                package: None,
            },
        )])
    }

    /// The directory a unit's root reads its modules from: the one `header` sits in, so `mod util` in `<dir>/main.crs` reads `<dir>/util.crs`. A module below the root reads its own from its stem directory, which the qualifier spells below this one.
    pub fn namespace_of(header: &Path) -> PathBuf {
        header.parent().unwrap_or(Path::new(".")).to_path_buf()
    }

    /// [`entry`](Self::entry) for an entry whose text is in hand: `source` is what was parsed from `header`, and is logged as read.
    ///
    /// The header is never read through this source, so nothing else would log it, and a cabinet that verifies a unit against what it was compiled from finds the entry's own text among them only if it is put there: the text that was parsed, never a re-read of the path, which races an edit landing between the parse and the digest and records newer text against an older artifact.
    pub(crate) fn opened(header: &Path, source: &Arc<Source>) -> Self {
        let unit = Self::entry(header);
        unit.reads
            .borrow_mut()
            .insert(header.to_path_buf(), Arc::clone(source));

        unit
    }

    /// A unit mounted at `prefix`, declared in `header` and holding its modules under `directory`: a root's is [`namespace_of`](Self::namespace_of) its header.
    pub fn mounted(
        prefix: &str,
        kind: RootKind,
        header: impl Into<PathBuf>,
        directory: impl Into<PathBuf>,
    ) -> Self {
        Self::over(vec![(
            Mount::new(Qualifier::from([prefix]), kind),
            Base::Disk {
                header: Header::Read(header.into()),
                directory: directory.into(),
                package: None,
            },
        )])
    }

    /// The module `header` holds, checked on its own: a unit at the compilation root, as a program's declarations are, its own modules beside it.
    pub fn root(header: impl Into<PathBuf>) -> Self {
        let header = header.into();
        let directory = Self::namespace_of(&header);

        Self::over(vec![(
            root_mount(),
            Base::Disk {
                header: Header::Read(header),
                directory,
                package: None,
            },
        )])
    }

    /// [`root`](Self::root) for a module that arrived as text rather than as a file. Text sits in no directory, so a file-backed `mod` in it is unfound, as it is in a program supplied the same way.
    pub fn supplied_root(source: Arc<Source>) -> Self {
        Self::over(vec![(root_mount(), Base::Text(source))])
    }

    /// This source with its files read for `package`, which names each file it reads ([`PackageRoot::name_of`]): what a package's library and executables are read as, and a loose file is not.
    pub fn reading_for(mut self, package: PackageRoot) -> Self {
        for (_, base) in &mut self.bases {
            if let Base::Disk { package: read, .. } = base {
                *read = Some(package.clone());
            }
        }

        self
    }

    /// The packages this source reads its files for, each standing where this machine holds it: what a unit restored for the source resolves the names of its stored texts by ([`PackageRoot::file_of`]).
    pub fn packages(&self) -> Vec<PackageRoot> {
        self.bases
            .iter()
            .filter_map(|(_, base)| match base {
                Base::Disk { package, .. } => package.clone(),
                Base::Supplied(_) | Base::Text(_) => None,
            })
            .collect()
    }

    /// A unit's modules supplied already parsed, claiming nothing until [`insert_root`](Self::insert_root) says so. Nothing is read, which is what lets a build script or an embedder hand a whole unit over.
    pub fn supplied() -> Self {
        Self::over(Vec::new())
    }

    /// A source over `bases`, having read nothing yet.
    fn over(bases: Vec<(Mount, Base)>) -> Self {
        Self {
            bases,
            documented: None,
            declares: None,
            answers: Vec::new(),
            compiled: Compiled::Built,
            overlay: Overlay::default(),
            reads: RefCell::new(BTreeMap::new()),
            kept: RefCell::new(BTreeMap::new()),
        }
    }

    /// This source with the mount `prefix` marked as the one the unit documents, described by `description` — the mount `document_unit` makes the unit's documentation record of. The prefix must be one this source claims.
    pub fn documented(mut self, prefix: &str, description: Option<&str>) -> Self {
        let prefix = Qualifier::from([prefix]);
        assert!(
            self.bases.iter().any(|(mount, _)| mount.prefix == prefix),
            "'{}' is not a mount this source claims",
            prefix.join()
        );

        self.documented = Some((prefix, description.map(str::to_string)));
        self
    }

    /// Whether the unit documents a mount: a package's library and the standard library do, and a loose module, which no consumer reaches, does not.
    pub fn documents(&self) -> bool {
        self.documented.is_some()
    }

    /// The mount this source documents, with its description, when one was marked.
    pub(crate) fn documented_mount(&self) -> Option<(Qualifier, Option<String>)> {
        self.documented.clone()
    }

    /// This source with `prefixes` as the units it declared a dependency on — the only ones its names may resolve into.
    ///
    /// **Declaring is how a unit reaches a closed root.** `/sys` is mounted by every compilation and named by no manifest, so it is not in the default set; the standard library reaches it by declaring it here, and nothing else can, which is the whole of what a privilege tier would say, expressed as a dependency.
    ///
    /// Left unset, a unit sees every prefix in scope but a closed root — the honest reading of "the caller did not decide", since a fold whose order is all its dependency information has nothing to narrow by.
    pub fn declaring(self, prefixes: impl IntoIterator<Item = Qualifier>) -> Self {
        Self {
            declares: Some(prefixes.into_iter().collect()),
            ..self
        }
    }

    /// The prefixes this source declared a dependency on, when it declared any.
    pub fn declared(&self) -> Option<&[Qualifier]> {
        self.declares.as_deref()
    }

    /// This source with the `foreign` declarations its package's manifest says a module answers, each by its qualified name beside the manifest row that names it.
    ///
    /// **A claim is held where the unit is.** A manifest spells a declaration from its package's own root, so a claim names nothing outside the package; whether it names a declaration at all is the unit's to say, and the fold asks every unit it compiles or restores. A claim on no declaration is refused there, against the rows the unit holds, and not by predicting a qualified name from a source position.
    pub fn answering(self, claims: impl IntoIterator<Item = (String, String)>) -> Self {
        Self {
            answers: claims.into_iter().collect(),
            ..self
        }
    }

    /// The declarations this source's package says a module answers, as [`RootSource::answering`] was handed them.
    pub fn answered(&self) -> &[(String, String)] {
        &self.answers
    }

    /// This source compiled with its tests: every `test` declaration its modules hold is lowered and registered, where a build of the same source lowers none.
    ///
    /// **Marked on a test compilation's subject alone.** `curios test` marks what it tests and `wonder` what it answers about, and nothing either stands on is marked, so a unit in scope holds tests only where it is the subject, and the tail a test program closes with schedules every test in scope.
    pub fn tested(self) -> Self {
        Self {
            compiled: Compiled::Tested,
            ..self
        }
    }

    /// This source compiled without its tests, as a build compiles it: what a question that read it [`tested`](Self::tested) compiles it as when it goes on to build the program.
    pub fn built(self) -> Self {
        Self {
            compiled: Compiled::Built,
            ..self
        }
    }

    /// What this source is compiled for ([`RootSource::tested`]).
    pub fn compiled(&self) -> Compiled {
        self.compiled
    }

    /// This source with `overlay` consulted before the disk on every read, and before what an overlay it was given earlier holds.
    pub fn with_overlay(self, overlay: Overlay) -> Self {
        let overlay = overlay.over(&self.overlay);
        // What this source read before may stand under another text, and is read again. The entry program's own text it never read: the caller parsed it and is compiled from it, and with nothing logged for it a cabinet would answer the next text of the program by what this one came to.
        let reads = self
            .reads
            .take()
            .into_iter()
            .filter(|(path, _)| self.in_hand(path))
            .collect::<BTreeMap<_, _>>();

        Self {
            overlay,
            reads: RefCell::new(reads),
            ..self
        }
    }

    /// Whether the file at `path` is the entry program's, whose text the caller has in hand ([`Header::InHand`]).
    fn in_hand(&self, path: &Path) -> bool {
        self.bases.iter().any(|(_, base)| {
            matches!(base, Base::Disk { header: Header::InHand(file), .. } if file == path)
        })
    }

    /// Claim `prefix` as a supplied root, `module` being the header it is declared in.
    ///
    /// One segment, because a root's name is one word: a mount prefix is an atom, and a name with segments in it would imply namespaces nobody declared. Only the mount at the compilation root is shorter, which the subject a command is given claims.
    pub fn insert_root(&mut self, prefix: &str, kind: RootKind, module: Module) {
        // A caller's broken contract, not a program's: `Qualifier::from(["a/b"])` would build one segment spelling two, and every path derived from it would then be wrong in a way no later check looks for.
        assert!(
            is_identifier(prefix),
            "a root's name is one identifier, and '{prefix}' is not"
        );

        let prefix = Qualifier::from([prefix]);
        assert!(
            !self.bases.iter().any(|(mount, _)| mount.prefix == prefix),
            "root '{}' is already claimed",
            prefix.join()
        );

        let mut modules = BTreeMap::new();
        modules.insert(prefix, module);
        self.bases
            .push((Mount::new(prefix, kind), Base::Supplied(modules)));
    }

    /// Every file this source has read so far, by the path it was read as, with the text that was parsed from it.
    ///
    /// **This is a unit's input set, and it is closed.** A file can only join it by being declared `mod x` in a header, and that header is itself a read — so nothing can enter the set without changing something already in it. Cross-unit references read nothing at all: `Self::owning` claims only qualifiers inside this source's own mounts, so `use /json/Value` resolves against a compiled predecessor rather than a file. Together those are why a cache can verify a stored unit by re-reading exactly this list and needs no record of what was *looked for and not found*.
    ///
    /// Empty until something is resolved, and empty forever for a source supplied already parsed — which is why the fixed prelude has an archive of its own rather than a place in such a cabinet.
    ///
    /// Keyed by the path each was read as, which within one source is its mount's directory and the module's segments, so each module is an entry: two modules that are one file through a link are two reads, each under the name its package gives it, and a record that held the file once would go on believing a unit after the link became a file of its own. What outlives the process holds each by its name (`curios_unit::recorded`), so a project moved keeps its records.
    pub fn reads(&self) -> Vec<(PathBuf, Arc<Source>)> {
        self.reads
            .borrow()
            .iter()
            .map(|(path, source)| (path.clone(), Arc::clone(source)))
            .collect()
    }

    /// The file each mount's own namespace is declared in, an entry's among them though its caller reads it: with the prefixes claimed, which unit this source is. None for a mount supplied already parsed, so a source with none has nothing on disk.
    pub fn headers(&self) -> Vec<&Path> {
        self.bases
            .iter()
            .filter_map(|(_, base)| match base {
                Base::Disk { header, .. } => Some(header.file()),
                Base::Supplied(_) | Base::Text(_) => None,
            })
            .collect()
    }

    /// The prefixes this source claims.
    pub fn mounts(&self) -> Vec<Mount> {
        self.bases.iter().map(|(mount, _)| mount.clone()).collect()
    }

    /// The text of the module `qualifier` names, unparsed: the file a [`load`](Self::load) of it would parse, read through the overlay as that would read it, and logged as read whether or not anything goes on to parse it. `None` for a module supplied already parsed, which has no text.
    ///
    /// **One source for each text of a file.** What this hands back is the source a later parse of the same text is parsed from ([`tree_of`]), so a span taken from a head read here and one taken from the tree lie in one source, which is how a span knows its file.
    pub(crate) fn read(&self, qualifier: &Qualifier) -> Result<Option<Arc<Source>>, Error> {
        let missing = || Error::ModuleNotFound {
            path: qualifier.join(),
        };

        let Some((mount, base)) = self.owning(qualifier) else {
            return Err(missing());
        };
        let (header, directory, package) = match base {
            Base::Supplied(_) => return Ok(None),
            Base::Text(source) => {
                return match qualifier == &mount.prefix {
                    true => Ok(Some(Arc::clone(source))),
                    false => Err(missing()),
                };
            }
            Base::Disk {
                header,
                directory,
                package,
            } => (header, directory, package),
        };
        let path = match qualifier == &mount.prefix {
            true => header.read().ok_or_else(missing)?.to_path_buf(),
            false => self.kept_apart(
                qualifier,
                file(directory, qualifier, mount.prefix.segments().len()),
            )?,
        };
        let name = package.as_ref().and_then(|package| package.name_of(&path));

        let source = match self.first_read(&path) {
            Some(source) => source,
            None => sourced(&path, self.overlay.get(&path), name).map_err(|cause| {
                Error::ModuleLoadFailed {
                    module: *qualifier,
                    cause: Box::new(cause),
                }
            })?,
        };
        self.reads.borrow_mut().insert(path, Arc::clone(&source));

        Ok(Some(source))
    }

    /// The source this one read at `path` before, which it is answered by from then on: **a source reads each file once**, so all that is made from it is made from one text, the one [`RootSource::reads`] lists, whenever the file is saved.
    fn first_read(&self, path: &Path) -> Option<Arc<Source>> {
        self.reads.borrow().get(path).cloned()
    }

    /// The module `qualifier` names, from whichever base claims it.
    pub(crate) fn load(&self, qualifier: &Qualifier) -> Result<Module, Error> {
        let missing = || Error::ModuleNotFound {
            path: qualifier.join(),
        };

        let Some((mount, base)) = self.owning(qualifier) else {
            return Err(missing());
        };

        match base {
            Base::Supplied(modules) => modules.get(qualifier).cloned().ok_or_else(missing),
            Base::Text(source) if qualifier == &mount.prefix => {
                tree_of(source).map_err(|cause| Error::ModuleLoadFailed {
                    module: *qualifier,
                    cause: Box::new(cause),
                })
            }
            Base::Text(_) => Err(missing()),
            Base::Disk {
                header,
                directory,
                package,
            } => {
                let path = match qualifier == &mount.prefix {
                    true => header.read().ok_or_else(missing)?.to_path_buf(),
                    false => self.kept_apart(
                        qualifier,
                        file(directory, qualifier, mount.prefix.segments().len()),
                    )?,
                };
                let name = package.as_ref().and_then(|package| package.name_of(&path));

                let (module, source) = match self.first_read(&path) {
                    Some(source) => tree_of(&source).map(|module| (module, source)),
                    None => parsed(&path, self.overlay.get(&path), name),
                }
                .map_err(|cause| Error::ModuleLoadFailed {
                    module: *qualifier,
                    cause: Box::new(cause),
                })?;

                // Recorded after the read succeeded, so the record names something that existed, and under the path it was read as, so each module read is an entry: a record short one would let a cache confirm a unit against less than it was compiled from.
                self.reads.borrow_mut().insert(path, source);

                Ok(module)
            }
        }
    }

    /// Whether a chain of `mod` declarations from the owning mount's header reaches `qualifier`, read as the lowering reads it — through the overlay first, then the disk.
    ///
    /// **This is the question "is this file part of the unit", asked before any compile and independent of the cabinet.** A unit's input set is closed (see [`Self::reads`]): a file joins it only by being declared, so a file the walk does not reach is one no compilation of this unit ever reads. Asking the walk rather than the record of a compilation is what keeps the answer the same on a cache hit, where nothing is read at all. An inline `mod x { … }` is walked as the body it carries, and a file module is loaded, so what this reads is exactly what discovery would.
    ///
    /// The module asked about is never loaded: the `mod` that declares it is the whole answer, and what the file holds is not part of the question. Loading it would make a declared file that cannot be read answer `Err` where the truthful answer is `true`, and the caller asking whether the file is claimed would be told nothing.
    ///
    /// `Err` is a header on the chain that could not be read or parsed, or one that declares no such module and holds an item the parser could not read that may have been its `mod` line — a fault the compilation reports on its own account, so a caller adds nothing beside it.
    pub fn declares_module(&self, qualifier: &Qualifier) -> Result<bool, Error> {
        let Some((mount, _)) = self.owning(qualifier) else {
            return Ok(false);
        };

        let items = self.load(&mount.prefix)?.items;

        self.declared_below(items, &mount.prefix, qualifier)
    }

    /// [`declares_module`](Self::declares_module) for the one header this source never reads: whether a `mod` chain from the entry program whose items are `items` reaches `qualifier`, a module under the entry's own mount.
    ///
    /// An entry's header ends in a term, which a module's loader would read as a broken item; whoever opened the entry parsed it once as the program it is, and hands its items over. Everything below them is read through this source, so a module beside the entry is loaded exactly as the compilation would load it.
    pub fn entry_declares(&self, items: &[TopItem], qualifier: &Qualifier) -> Result<bool, Error> {
        self.declared_below(items.to_vec(), &Qualifier::empty(), qualifier)
    }

    /// Whether a `mod` chain from `items`, the header of `prefix`, reaches `qualifier`: each segment below `prefix` declared by the header before it, an inline module walked as the body it carries and a file module loaded.
    fn declared_below(
        &self,
        mut items: Vec<TopItem>,
        prefix: &Qualifier,
        qualifier: &Qualifier,
    ) -> Result<bool, Error> {
        let mut path = *prefix;
        let mut segments = qualifier.segments()[prefix.segments().len()..]
            .iter()
            .peekable();

        while let Some(segment) = segments.next() {
            let module = path;
            path = path.with(segment);

            let Some(declaration) = items.iter().find_map(|item| match item {
                TopItem::Mod(declaration) if declaration.label.to_string() == *segment => {
                    Some(declaration)
                }
                _ => None,
            }) else {
                let unread = items.iter().find_map(|item| match item {
                    TopItem::Broken(broken) if broken.lost.modules => Some(broken),
                    _ => None,
                });

                return match unread {
                    Some(broken) => Err(Error::ModuleLoadFailed {
                        module,
                        cause: Box::new(LoadError::Parse(broken.error.clone())),
                    }),
                    None => Ok(false),
                };
            };

            if segments.peek().is_none() {
                break;
            }

            items = match &declaration.module {
                Some(module) => module.items.clone(),
                None => self.load(&path)?.items,
            };
        }

        Ok(true)
    }

    /// Every file a unit mounted from disk is written in: each mount's header, then every file module a `mod` chain from it reaches, in declaration order. A walk of the headers is the one thing that can list them, since a file joins a unit only by being declared; a supplied mount has none, and the entry's header is its caller's to name.
    pub fn declared_files(&self) -> Result<Vec<PathBuf>, Error> {
        let mut files = Vec::new();

        for (mount, base) in &self.bases {
            let Base::Disk {
                header: Header::Read(header),
                ..
            } = base
            else {
                continue;
            };

            files.push(header.clone());
            let items = self.load(&mount.prefix)?.items;
            self.files_below(items, &mount.prefix, &mut files, Unreadable::Refuses)?;
        }

        Ok(files)
    }

    /// [`declared_files`](Self::declared_files) for the entry program whose items are `items`: every file its `mod` chain reaches, the header itself not among them.
    pub fn entry_declared_files(&self, items: &[TopItem]) -> Result<Vec<PathBuf>, Error> {
        let mut files = Vec::new();
        self.files_below(
            items.to_vec(),
            &Qualifier::empty(),
            &mut files,
            Unreadable::Refuses,
        )?;

        Ok(files)
    }

    /// Every file a `mod` chain from this source's headers reaches, as [`declared_files`](Self::declared_files) lists them, a file that does not read ending its own branch rather than the walk: what a unit claims before anything has said whether each of its files reads, a program declared as a module among them.
    pub fn reached_files(&self) -> Vec<PathBuf> {
        let mut files = Vec::new();

        for (mount, base) in &self.bases {
            let Base::Disk {
                header: Header::Read(header),
                ..
            } = base
            else {
                continue;
            };

            files.push(header.clone());
            if let Ok(module) = self.load(&mount.prefix) {
                let _ = self.files_below(
                    module.items,
                    &mount.prefix,
                    &mut files,
                    Unreadable::EndsBranch,
                );
            }
        }

        files
    }

    /// [`reached_files`](Self::reached_files) for the entry program whose items are `items`, the header itself not among them.
    pub fn entry_reached_files(&self, items: &[TopItem]) -> Vec<PathBuf> {
        let mut files = Vec::new();
        let _ = self.files_below(
            items.to_vec(),
            &Qualifier::empty(),
            &mut files,
            Unreadable::EndsBranch,
        );

        files
    }

    /// The files below `items`, the header of `prefix`, appended to `files`: a file module's own file before the files below it, and an inline module walked as the body it carries. A file that does not read refuses the walk or ends its branch, as `unreadable` says.
    fn files_below(
        &self,
        items: Vec<TopItem>,
        prefix: &Qualifier,
        files: &mut Vec<PathBuf>,
        unreadable: Unreadable,
    ) -> Result<(), Error> {
        for item in items {
            let TopItem::Mod(declaration) = item else {
                continue;
            };
            let path = prefix.with(&declaration.label.to_string());

            match declaration.module {
                // With room to recurse: a module is written in a module as deep as its program nests them.
                Some(module) => {
                    recurse(|| self.files_below(module.items, &path, files, unreadable))?
                }
                None => {
                    if let Some((mount, Base::Disk { directory, .. })) = self.owning(&path) {
                        files.push(file(directory, &path, mount.prefix.segments().len()));
                    }
                    match (self.load(&path), unreadable) {
                        (Ok(module), _) => {
                            self.files_below(module.items, &path, files, unreadable)?
                        }
                        (Err(_), Unreadable::EndsBranch) => {}
                        (Err(error), Unreadable::Refuses) => return Err(error),
                    }
                }
            }
        }

        Ok(())
    }

    /// `path`, the file the module `qualifier` is read from, refused where the directory it lies in holds the modules of another module than its parent.
    ///
    /// **No two modules of a unit keep their own modules in one directory**, each directory taken as what it resolves to. Two that do, through a link, are one set of files read as two sets of modules, so a few directories that each hold two links to the next would hold twice the modules at every level, and one that holds a link to itself would hold modules without end. A directory linked once is followed, and one file may be two modules.
    fn kept_apart(&self, qualifier: &Qualifier, path: PathBuf) -> Result<PathBuf, Error> {
        let module = qualifier.without_last();
        let directory = resolved(&path);
        let keeper = *self
            .kept
            .borrow_mut()
            .entry(directory.clone())
            .or_insert(module);

        match keeper == module {
            true => Ok(path),
            false => Err(Error::SharedDirectory {
                module,
                keeper,
                directory,
            }),
        }
    }

    /// The file `qualifier` would be read from as a module some `mod` line declares, where one stands there, beside its path below the directory its unit keeps its modules in: a module of this unit's, or of its package's library, which another unit is. `None` for a file a unit begins at ([`Self::begins_at`]), which no `mod` declares.
    pub(crate) fn standing(&self, qualifier: &Qualifier) -> Option<(PathBuf, PathBuf)> {
        let library = self
            .packages()
            .into_iter()
            .find(|package| qualifier.is_within(&Qualifier::from([package.name.as_str()])));
        let (directory, claimed) = match (&library, self.owning(qualifier)) {
            (Some(library), _) => (&library.directory, 1),
            (None, Some((mount, Base::Disk { directory, .. }))) => {
                (directory, mount.prefix.segments().len())
            }
            (None, _) => return None,
        };
        if qualifier.segments().len() <= claimed {
            return None;
        }
        let below = file(Path::new(""), qualifier, claimed);
        let path = directory.join(&below);
        let stands = self.overlay.get(&path).is_some() || path.is_file();

        (stands && !self.begins_at(&path)).then_some((path, below))
    }

    /// Whether a unit begins at `path`: this one, or its package's library or one of its programs. A `mod` line that reads such a file claims it for two units, or for one unit twice.
    fn begins_at(&self, path: &Path) -> bool {
        let at = identity(path);

        self.bases.iter().any(|(_, base)| match base {
            Base::Disk {
                header, package, ..
            } => {
                let roots = package.iter().flat_map(|package| &package.roots);

                iter::once(header.file())
                    .chain(roots.map(PathBuf::as_path))
                    .any(|root| identity(root) == at)
            }
            Base::Supplied(_) | Base::Text(_) => false,
        })
    }

    /// The base whose prefix `qualifier` most specifically lies within.
    fn owning(&self, qualifier: &Qualifier) -> Option<(&Mount, &Base)> {
        self.bases
            .iter()
            .filter(|(mount, _)| qualifier.is_within(&mount.prefix))
            .max_by_key(|(mount, _)| mount.prefix.segments().len())
            .map(|(mount, base)| (mount, base))
    }
}

impl Default for RootSource {
    fn default() -> Self {
        Self::supplied()
    }
}

/// What the directory `file` lies in resolves to.
fn resolved(file: &Path) -> PathBuf {
    match file.parent() {
        Some(directory) if !directory.as_os_str().is_empty() => identity(directory),
        _ => identity(Path::new(".")),
    }
}

/// Whether the directories `files` lie in are as many as they are spelled, each taken as what it resolves to: what a unit's modules are held to as they are read (`RootSource::kept_apart`), asked of the files a record says a unit was read from, whose texts say nothing of a link put in a directory's place since.
pub fn kept_apart<'a>(files: impl IntoIterator<Item = &'a Path>) -> bool {
    let spelled = files
        .into_iter()
        .map(|file| (file.parent(), file))
        .collect::<BTreeMap<_, _>>();
    let held = spelled
        .values()
        .map(|file| resolved(file))
        .collect::<BTreeSet<_>>();

    held.len() == spelled.len()
}

/// A unit asked about, apart from the units it is compiled after: what a question about one unit, its test run and its documentation compile, so the unit is the one asked about wherever it is read and never the last of a list.
pub struct ScopedUnit {
    /// The units `unit` is compiled after, in the order a fold compiles them, each after everything it reads.
    pub scope: Vec<RootSource>,
    /// The unit asked about.
    pub unit: RootSource,
}

impl ScopedUnit {
    /// This unit compiled tested and every unit of its scope built, as `curios test` compiles its subject ([`RootSource::tested`]).
    pub fn tested(self) -> Self {
        Self {
            unit: self.unit.tested(),
            ..self
        }
    }

    /// Every unit of the fold with `overlay` consulted before the disk ([`RootSource::with_overlay`]).
    pub fn with_overlay(self, overlay: &Overlay) -> Self {
        Self {
            scope: self
                .scope
                .into_iter()
                .map(|unit| unit.with_overlay(overlay.clone()))
                .collect(),
            unit: self.unit.with_overlay(overlay.clone()),
        }
    }
}

/// One file as a thread holds it: the last text of it that parsed, with its tree, and the text it was last read as where nothing has parsed that one.
///
/// Two texts and never more, so the memo is bounded by how many files a process reads and never by how often one is edited. They differ where the file was read and not parsed since — a text that does not parse, or one whose tree nothing has asked for.
#[derive(Default)]
struct Held {
    parsed: Option<(Arc<Source>, Module)>,
    read: Option<Arc<Source>>,
}

thread_local! {
    /// Every file this thread has read, by the one spelling of its path. See [`sourced`] and [`tree_of`].
    static PARSED: RefCell<HashMap<PathBuf, Held>> = RefCell::new(HashMap::new());
}

/// The source of the file at `path`, named `name` — its text from `held` when an overlay holds the file, from the disk otherwise — one for each text the thread holds of it under that name: a text read again is the source it was.
///
/// **The file keys it and the name is matched.** Two checkouts of one package are two files under one name, so a name never keys it; and a file read under another name — loose, then declared by a `mod` — is read as a source of its own, so a unit never holds a source its package did not name. A text the thread does not hold takes the place of the one last read and not parsed, and of no parse: reading a file evicts nothing a later read of its last good text wants.
fn sourced(
    path: &Path,
    held: Option<&str>,
    name: Option<SourceName>,
) -> Result<Arc<Source>, LoadError> {
    let text = match held {
        Some(text) => text.to_owned(),
        None => read_text(path).map_err(|error| LoadError::Read {
            path: path.into(),
            error,
        })?,
    };
    let key = identity(path);

    let hit = PARSED.with(|parsed| {
        let parsed = parsed.borrow();
        let held = parsed.get(&key)?;

        held.parsed
            .iter()
            .map(|(source, _)| source)
            .chain(&held.read)
            .find(|source| source.text() == text && source.name() == name.as_ref())
            .cloned()
    });
    if let Some(hit) = hit {
        return Ok(hit);
    }

    let source = Arc::new(Source::of(name, Some(path.to_path_buf()), text));
    PARSED.with(|parsed| {
        parsed.borrow_mut().entry(key).or_default().read = Some(Arc::clone(&source));
    });

    Ok(source)
}

/// The tree `source` parses to, parsed once per thread for as long as the thread holds that text of the file: the half of [`parsed`] a reader of [`RootSource::read`] calls once it needs the tree after all.
///
/// A parse that succeeds is the file's last good one from then on. One that fails is not entered and evicts nothing, and a source the thread does not hold — an earlier text of its file, or a text with no file — is parsed and not remembered.
pub fn tree_of(source: &Arc<Source>) -> Result<Module, LoadError> {
    let key = source.identity();

    let hit = PARSED.with(|parsed| {
        let parsed = parsed.borrow();
        let (held, tree) = parsed.get(key?)?.parsed.as_ref()?;

        Arc::ptr_eq(held, source).then(|| tree.clone())
    });
    if let Some(hit) = hit {
        return Ok(hit);
    }

    let tree = Module::parse(source).map_err(LoadError::Parse)?;
    PARSED.with(|parsed| {
        let mut parsed = parsed.borrow_mut();

        if let Some(held) = key.and_then(|key| parsed.get_mut(key))
            && held
                .read
                .as_ref()
                .is_some_and(|read| Arc::ptr_eq(read, source))
        {
            held.parsed = Some((Arc::clone(source), tree.clone()));
            held.read = None;
        }
    });

    Ok(tree)
}

/// The module at `path`, named `name`, parsed once per distinct text per thread — from `held` when an overlay holds the file, from the disk otherwise.
///
/// **A hit hands back the same `Arc<Source>` the memo parsed and a clone of its tree**, so the read record digests exactly the text that was parsed, and the clone is an `Rc` bump per term and one vector per item. Keyed by the path's one spelling and validated by text equality rather than keyed by a digest: one entry per file ([`Held`]), its parse replaced when a later text of the file parses. A parse failure is not entered and evicts nothing, so the last good parse of a file being edited stays where the next read of that text wants it.
///
/// Thread-local because a surface module is an `Rc` tree, which cannot cross a thread; its spans could, since a source is shared by `Arc`. A one-shot compilation parses each file once already, except where the fold asks for a header twice, which discovery and the declared-module walk do; the language server's one analyst thread keeps the memo across every check it runs, so a keystroke parses the file it changed and no other. Nothing evicts: the bound is the file count, and a file deleted or renamed leaves one entry nothing asks for again.
pub fn parsed(
    path: &Path,
    held: Option<&str>,
    name: Option<SourceName>,
) -> Result<(Module, Arc<Source>), LoadError> {
    let source = sourced(path, held, name)?;

    Ok((tree_of(&source)?, source))
}

/// Text standing in for files: `path → text`, consulted before the disk by every [`RootSource`] it is handed to, and by the entry opened through [`overlay_entrypoint`](crate::overlay_entrypoint).
///
/// **One door for every source.** An editor holds documents the disk does not have yet, and they reach the compiler as an overlay rather than as a second way to read, so the path a language server takes is the path the one-shot query is tested on. A read that misses the overlay falls through to the disk unchanged, and a read that hits is recorded exactly as a disk read is — under the path, with the text that was parsed — so what a compilation was verified against stays one list.
///
/// Keys are compared by [`identity`]: the canonical path when the file exists, and the canonical parent joined with the file name when it does not yet — which is the case an unsaved new module is.
#[derive(Clone, Default)]
pub struct Overlay {
    texts: Rc<BTreeMap<PathBuf, String>>,
}

impl Overlay {
    /// An overlay holding `texts`.
    pub fn of(texts: impl IntoIterator<Item = (PathBuf, String)>) -> Self {
        Self {
            texts: Rc::new(
                texts
                    .into_iter()
                    .map(|(path, text)| (identity(&path), text))
                    .collect(),
            ),
        }
    }

    /// This overlay with what `beneath` holds of every file it holds none of itself.
    fn over(self, beneath: &Overlay) -> Self {
        if beneath.texts.is_empty() || Rc::ptr_eq(&self.texts, &beneath.texts) {
            return self;
        }
        let mut texts = (*beneath.texts).clone();
        texts.extend(
            self.texts
                .iter()
                .map(|(path, text)| (path.clone(), text.clone())),
        );

        Self {
            texts: Rc::new(texts),
        }
    }

    /// The text held for `path`, if any.
    pub fn get(&self, path: &Path) -> Option<&str> {
        self.texts.get(&identity(path)).map(String::as_str)
    }
}

#[cfg(test)]
mod tests;

#[cfg(any(test, feature = "test-support"))]
mod test_support;

/// The mount at the compilation root: the empty prefix, which the subject a command is given claims, a program or a module checked on its own.
fn root_mount() -> Mount {
    Mount::new(Qualifier::empty(), RootKind::Ordinary)
}

/// The file `qualifier` reads from under `directory`, with its first `claimed` segments spelling the mount rather than a path.
fn file(directory: &Path, qualifier: &Qualifier, claimed: usize) -> PathBuf {
    let mut segments = qualifier.iter().skip(claimed).collect::<Vec<_>>();
    let label = segments.pop().expect("a qualifier below its own mount");

    segments
        .into_iter()
        .fold(directory.to_path_buf(), |path, segment| path.join(segment))
        .join(format!("{label}.crs"))
}
