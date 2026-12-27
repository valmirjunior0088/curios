//! What an invocation is about: every command's argument, resolved once.
//!
//! **A spelling means one thing.** `-` is standard input, an argument ending in `.crs` or `.crsc` or holding a path separator is a file, any other argument is an executable's name, and no argument at all is the governing package entire. The rule is lexical and probes no disk — an executable's name is a single identifier, so it can hold neither `.crs` nor a separator nor be `-`, and the spaces cannot overlap — and it is spelled here once, so no two commands can come to read one argument two ways.
//!
//! That is also why `-` is spelled at all, rather than a bare invocation reading standard input when one is piped in. No argument already means the governing package, and deciding between the two would mean asking whether a terminal is attached — which makes one command line mean different things in a shell and in a pipeline.
//!
//! **What is selected is one of four things.** The package entire — its library and every program it declares, which a command that needs one program narrows to the sole or `default` one; a library; a program; or a loose module. A program is *declared*, with a home in its package's `.curios/` and the units it is compiled against, or *loose*, with neither: a loose program is compiled against the prelude and nothing else, and the type has no field that could carry more. A loose text is a program where a term closes its declarations and a module where none does — a unit of its own, as a library is, its declarations at the compilation root as a program's are — and which it is is read here, once, so every command is handed what the text is and none reads it again.
//!
//! **A file is placed by what declares it, never by where it sits** (law 1). It is an executable's when it is that executable's entry or a module a `mod` chain from the entry reaches, the library's when a chain from `lib.crs` reaches it, and loose otherwise, as a file of Curios/Core always is, no `mod` line reaching one — carrying, when a package's directory holds it, why it is in none of that package's units and what would put it in one, so a question can say so before it answers. Every command places a file this one way; what a command then does with a program or a library is its contract's to decide.

#[cfg(test)]
mod tests;

use {
    crate::{
        Cabinet, EXECUTABLE, Executable, Governing, LIBRARY, Package, Products, Refused, Target,
        anything_at, module_below, module_of, order, package_root, reachable,
    },
    curios_common::{
        Qualifier, Report, RootKind, STDIN_NAME, Source, SourceName, identity, read_text,
    },
    curios_module::{
        LoadError, Overlay, PackageRoot, RootSource, ScopedUnit, module_entrypoint,
        open_entrypoint, overlay_entrypoint, supply_entrypoint,
    },
    curios_surface::{Entrypoint, Form, WrittenIn},
    std::{
        path::{Path, PathBuf},
        sync::Arc,
    },
};

/// How an argument is spelled, decided before anything looks at a manifest or the disk.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Spelling {
    /// `-`: the text on standard input, a program or a module.
    Stdin,
    /// What is sought on disk: a path, by its `.crs` or `.crsc` suffix or a separator; an executable's name; or, with no argument, the governing package entire.
    Sought(Sought),
}

impl Spelling {
    /// How standard input is asked for. Not an identifier, so it cannot collide with an executable's name, and not path-shaped, so it cannot collide with a file's.
    pub const STDIN: &'static str = "-";

    /// The spelling `argument` takes, by its text alone.
    pub fn of(argument: Option<&str>) -> Self {
        match argument {
            None => Self::Sought(Sought::Nothing),
            Some(Self::STDIN) => Self::Stdin,
            Some(argument) if names_a_file(argument) => {
                Self::Sought(Sought::File(PathBuf::from(argument)))
            }
            Some(argument) => Self::Sought(Sought::Name(argument.to_string())),
        }
    }
}

/// Whether `argument` names a file rather than an executable: by the extension of a file written in either dialect ([`WrittenIn`]), or by a separator.
///
/// Both separators, not the platform's: an executable's name is an identifier, so neither can appear in one, and a path written with the other spelling is still plainly a path. Named for what it decides rather than `is_file`, which reads as a question about the disk — and this asks nothing of it.
fn names_a_file(argument: &str) -> bool {
    WrittenIn::EVERY
        .into_iter()
        .any(|written| argument.ends_with(&format!(".{}", written.extension())))
        || argument.contains('/')
        || argument.contains('\\')
}

/// What an argument selects.
pub enum Selection {
    /// The governing package entire, boxed since it holds everything that governs the invocation where a program holds its own units alone.
    Entire(Box<Entire>),
    /// A package's library.
    Library(Library),
    /// One program.
    Program(Program),
    /// A text no package declares, written as declarations alone.
    Module(LooseModule),
}

impl Selection {
    /// The governing root of what this selects, which `.curios/` sits beside: `None` for a program or a module no package declares, which has none.
    pub fn root(&self) -> Option<&Path> {
        match self {
            Self::Entire(entire) => Some(&entire.governing.root),
            Self::Library(library) => Some(&library.root),
            Self::Program(program) => program.home().map(|home| home.root.as_path()),
            Self::Module(_) => None,
        }
    }

    /// What `sought` selects, under the manifest `manifest` names or the one nearest `directory`, reading `overlay`'s text before the disk for every header a file's placement walks, and filing into the cabinet `cabinet` names or the governing root's own. Standard input is no part of this: whoever reads the command line drains it where `-` asks for it, and selects what it held by [`Selection::supplied`].
    pub fn of(
        sought: Sought,
        manifest: Option<&Path>,
        directory: &Path,
        overlay: &Overlay,
        cabinet: Option<&Path>,
    ) -> Result<Self, Box<Report>> {
        Ok(match sought {
            Sought::File(path) => placed(path, manifest, overlay, cabinet)?,
            Sought::Name(name) => {
                let governing = Governing::found(manifest, directory, cabinet)?;
                governing.check_compiler()?;
                let (name, executable) = named(&governing, &name)?;
                Self::Program(program(&governing, name, executable)?)
            }
            Sought::Nothing => {
                let governing = Governing::found(manifest, directory, cabinet)?;
                governing.check_compiler()?;
                Self::Entire(Box::new(Entire { governing }))
            }
        })
    }

    /// A text the command was handed whole, selected loose: a program compiled against the prelude alone where a term closes its declarations, and a module of its own otherwise. No manifest governs it, and nothing places it.
    pub fn supplied(supplied: Supplied, overlay: &Overlay) -> Result<Self, Box<Report>> {
        loose(Entry::Supplied(supplied), overlay)
    }
}

/// What a selection is sought by on disk: a file, an executable's name, or the governing package entire. A text the command was handed whole is no place on disk, and is selected loose ([`Selection::supplied`]).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Sought {
    /// A file, placed by what declares it.
    File(PathBuf),
    /// An executable of the governing package, by its name.
    Name(String),
    /// The governing package entire.
    Nothing,
}

/// The governing package entire: its library, when it has one, and every program it declares.
pub struct Entire {
    pub governing: Governing,
}

impl Entire {
    /// What it holds, its library and every program it declares: what a command asked of the package entire goes through. One that holds neither is refused, since an answer over it, no lint and no test that failed, would read as one over files nothing declares.
    pub fn parts(&self) -> Result<(Option<Library>, Vec<Program>), Box<Report>> {
        let (library, programs) = (self.library()?, self.programs()?);
        if library.is_none() && programs.is_empty() {
            return Err(Refused::of("empty package")
                .stating(format_args!(
                    "`{}` holds no library and declares no executable",
                    self.governing.package.name
                ))
                .stating(format_args!(
                    "`{LIBRARY}` is its library and `{EXECUTABLE}` its executable, each beside the manifest"
                ))
                .about_path(&self.governing.manifest));
        }

        Ok((library, programs))
    }

    /// Its library, compiled against everything it depends on — `None` when no `lib.crs` sits beside the manifest as the walk over its graph reads it ([`order`]).
    pub fn library(&self) -> Result<Option<Library>, Box<Report>> {
        Ok(order(&self.governing)?.library().map(|units| Library {
            package: self.governing.package.name.clone(),
            root: self.governing.root.clone(),
            cabinet: self.governing.cabinet.clone(),
            manifest: self.governing.manifest.clone(),
            units,
            through: None,
        }))
    }

    /// Every program it declares, by name.
    pub fn programs(&self) -> Result<Vec<Program>, Box<Report>> {
        self.governing
            .package
            .executables
            .iter()
            .map(|(name, executable)| program(&self.governing, name, executable))
            .collect()
    }

    /// The program no argument means to a command that needs one: the sole one, or the one `default` names.
    pub fn default_program(&self) -> Result<Program, Box<Report>> {
        let (name, executable) = sole(&self.governing)?;

        program(&self.governing, name, executable)
    }

    /// Every file the package is written in: its library's, then each program's, by the program's name.
    pub fn declared_files(&self) -> Result<Vec<PathBuf>, Box<Report>> {
        let (library, programs) = self.parts()?;
        let mut files = match library {
            Some(library) => library.declared_files()?,
            None => Vec::new(),
        };

        for program in programs {
            files.extend(program.declared_files()?);
        }

        Ok(files)
    }
}

/// A package's library, compiled against everything it depends on.
pub struct Library {
    /// The package whose library it is, which is what its pages are filed under.
    pub package: String,
    /// The governing root, which is where `.curios/` sits and its pages are written beside.
    pub root: PathBuf,
    /// The cabinet the library is filed in.
    pub cabinet: Cabinet,
    /// The manifest that declares it, beside which its header sits — and what a report names when the invocation stands somewhere else.
    pub manifest: PathBuf,
    /// The library, apart from the units it is compiled after, in dependency order.
    pub units: ScopedUnit,
    /// The file the library was selected through, when it was selected through one.
    pub through: Option<PathBuf>,
}

impl Library {
    /// The library, as a report names it.
    pub fn named(&self) -> Named {
        Named::Library(self.package.clone())
    }

    /// Every file the library is written in: its header, and every file module its `mod` lines reach.
    pub fn declared_files(&self) -> Result<Vec<PathBuf>, Box<Report>> {
        self.units
            .unit
            .declared_files()
            .map_err(|error| Box::new(error.report()))
    }
}

/// Where a program's text comes from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Entry {
    /// A text read once, where its subject was selected: what standard input held, or what a path that is no file gave.
    Supplied(Supplied),
    /// A file on disk.
    File(PathBuf),
}

/// A text the command was handed whole, read to its end where it was admitted, and what it is written in: standard input's, which the command line says, having no name to say it by, or that of a path no file stands at, a pipe a shell names. Read once, since neither answers a second read.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Supplied {
    pub text: String,
    pub written: WrittenIn,
    /// The path that gave it; `None` for standard input.
    pub path: Option<PathBuf>,
}

impl Supplied {
    /// The text as a source, named as a report closes on it: by its path, or as standard input.
    pub fn source(&self) -> Arc<Source> {
        match &self.path {
            Some(path) => Source::held(path, self.text.as_str()),
            None => Source::named(SourceName::stdin(), self.text.as_str()),
        }
    }

    /// The text, as a report names it.
    pub fn named(&self) -> Named {
        match &self.path {
            Some(path) => Named::File(path.clone()),
            None => Named::Stdin,
        }
    }

    /// What asked for it on the command line, which a program is passed as its own name.
    pub fn invoked(&self) -> &Path {
        self.path.as_deref().unwrap_or(Path::new(Spelling::STDIN))
    }
}

impl Entry {
    /// `refused`, as the report of a refusal of this text.
    pub fn about(&self, refused: Refused) -> Box<Report> {
        match self {
            Self::File(path)
            | Self::Supplied(Supplied {
                path: Some(path), ..
            }) => refused.about_path(path),
            Self::Supplied(Supplied { path: None, .. }) => refused.about_named(STDIN_NAME),
        }
    }
}

/// Which subject a program or a library is, as a report names it: what was asked for, never the file it resolved to.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Named {
    /// A package's library, by the package's name.
    Library(String),
    /// A package's executable, by its name.
    Executable(String),
    /// A file no unit declares, as it was given.
    File(PathBuf),
    /// The text on standard input.
    Stdin,
}

/// One program: its entry, and what it is compiled against.
pub struct Program {
    entry: Entry,
    /// The text the entry was selected by, where no package declares it: told a program by it, the entry is compiled from it. `None` for a declared executable's, read as its unit's other files are, and for a file that could not be read, whose compilation reports the read.
    read: Option<Arc<Source>>,
    scope: Scope,
    through: Option<PathBuf>,
}

/// What a program is compiled against. Private, so a program is loose or declared by construction and never a loose one carrying a declared one's scope.
enum Scope {
    /// The prelude and nothing else, with nowhere to file what was built.
    Loose,
    /// A declared executable of its package.
    Declared {
        // Boxed, since the other program holds nothing and every program pays for the larger.
        home: Box<Home>,
        /// The units it is compiled against, in fold order: everything its package depends on, then its package's library where it has one ([`PackageUnits::into_units`](crate::PackageUnits::into_units)).
        units: Vec<RootSource>,
        /// The prefixes the entry may name: its package's declared dependencies, its own library, and `/std`. Carried rather than derived by the caller, because it is the manifest's statement and nothing downstream reads a manifest.
        declares: Vec<Qualifier>,
    },
}

/// Where a declared program belongs.
pub struct Home {
    /// The governing root, which is where `.curios/` sits and the program is built beside.
    pub root: PathBuf,
    /// The cabinet the program is filed in. Carried because what a compilation may reuse is a fact about the project it is in and who ran it, and only the walk knows which project that is.
    pub cabinet: Cabinet,
    /// The manifest that declares it, for a report to name when the invocation stands somewhere else.
    pub manifest: PathBuf,
    /// The package that declares it. Carried beside `executable` because the two together are the one identity in a compilation that cannot collide, which is what `.curios/` addresses a built artifact by; neither alone will do, since an umbrella's members may each declare a `serve`.
    pub package: String,
    /// The directory the package's manifest sits in, which the program's files are named below.
    pub directory: PathBuf,
    /// The executable's declared name.
    pub executable: String,
    /// The files the package's units begin at, which no `mod` line declares ([`PackageRoot::roots`]).
    pub roots: Vec<PathBuf>,
}

impl Home {
    /// Where a build of the executable for `target` is written, under the governing root's `.curios/`: refused where a link stands in its way ([`Products::opened`]).
    pub fn built(&self, target: Target) -> Result<PathBuf, Box<Report>> {
        let products = Products::opened(self.root.clone())?;

        Ok(products.built(target, &self.package, &self.executable))
    }

    /// The package the program's files are read for.
    pub fn package_root(&self) -> PackageRoot {
        PackageRoot::new(&self.package, &self.directory).beginning_at(self.roots.clone())
    }
}

impl Program {
    /// A program compiled against the prelude alone.
    fn loose(entry: Entry, read: Option<Arc<Source>>) -> Self {
        Self {
            entry,
            read,
            scope: Scope::Loose,
            through: None,
        }
    }

    /// This program, selected through `file`, one of its modules.
    fn selected_through(self, file: PathBuf) -> Self {
        Self {
            through: Some(file),
            ..self
        }
    }

    /// Where its text comes from.
    pub fn entry(&self) -> &Entry {
        &self.entry
    }

    /// The text its entry was selected by, which whoever compiles it reads in place of its file; `None` where its file is to be read.
    pub fn read(&self) -> Option<&Arc<Source>> {
        self.read.as_ref()
    }

    /// `path`, its entry's file, opened: from the text it was selected by, and from the disk where it was selected by none, for its package where one declares it.
    fn open_file(&self, path: &Path) -> Result<(Entrypoint, RootSource, Arc<Source>), LoadError> {
        let package = self.home().map(Home::package_root);

        match &self.read {
            Some(source) => overlay_entrypoint(path, source.text(), package.as_ref())
                .map_err(LoadError::Program),
            None => open_entrypoint(path, package.as_ref()),
        }
    }

    /// The program, as a report names it: the executable its package declares it as, the file it was given as, or standard input.
    pub fn named(&self) -> Named {
        match (self.entry(), self.home()) {
            (_, Some(home)) => Named::Executable(home.executable.clone()),
            (Entry::File(path), None) => Named::File(path.clone()),
            (Entry::Supplied(supplied), None) => supplied.named(),
        }
    }

    /// Where it belongs — `None` for a loose program, which has no project and so no `.curios/`.
    pub fn home(&self) -> Option<&Home> {
        match &self.scope {
            Scope::Loose => None,
            Scope::Declared { home, .. } => Some(home),
        }
    }

    /// The entry opened, as every command that compiles the program opens it: its text parsed, the loader its own modules resolve through, declaring the prefixes its manifest declares ([`Program::declares`]), and the source it was read from — a file read for its package where one declares it, or a text the command was handed whole.
    pub fn opened(&self) -> Result<(Entrypoint, RootSource, Arc<Source>), Vec<Report>> {
        let (entrypoint, loader, source) = match &self.entry {
            Entry::File(path) => self.open_file(path).map_err(|error| error.reports())?,
            Entry::Supplied(supplied) => {
                supply_entrypoint(supplied.source()).map_err(|unread| unread.reports())?
            }
        };
        let loader = match self.declares() {
            Some(declares) => loader.declaring(declares),
            None => loader,
        };

        Ok((entrypoint, loader, source))
    }

    /// The prefixes its entry may name, as its manifest declares them — `None` for a loose program, which declared nothing and so sees every open prefix in scope, which is the prelude's.
    pub fn declares(&self) -> Option<Vec<Qualifier>> {
        match &self.scope {
            Scope::Loose => None,
            Scope::Declared { declares, .. } => Some(declares.clone()),
        }
    }

    /// The file it was selected through, when that file is one of its modules rather than its entry.
    pub fn through(&self) -> Option<&Path> {
        self.through.as_deref()
    }

    /// The units it is compiled against, predecessors first — none for a loose program.
    pub fn into_units(self) -> Vec<RootSource> {
        match self.scope {
            Scope::Loose => Vec::new(),
            Scope::Declared { units, .. } => units,
        }
    }

    /// Every file the program is written in: its entry, and every file module its entry's `mod` lines reach — none for a program on standard input.
    pub fn declared_files(&self) -> Result<Vec<PathBuf>, Box<Report>> {
        let Entry::File(entry) = &self.entry else {
            return Ok(Vec::new());
        };
        let (entrypoint, loader, _) = self
            .open_file(entry)
            .map_err(|error| Box::new(error.report()))?;

        let mut files = vec![entry.clone()];
        files.extend(
            loader
                .entry_declared_files(&entrypoint.module.items)
                .map_err(|error| Box::new(error.report()))?,
        );

        Ok(files)
    }
}

/// The executable `name`, declared as `executable` by the package `governing` governs, and everything needed to compile it.
fn program(
    governing: &Governing,
    name: &str,
    executable: &Executable,
) -> Result<Program, Box<Report>> {
    Ok(Program {
        entry: Entry::File(governing.directory.join(&executable.path)),
        read: None,
        scope: Scope::Declared {
            home: Box::new(Home {
                root: governing.root.clone(),
                cabinet: governing.cabinet.clone(),
                manifest: governing.manifest.clone(),
                package: governing.package.name.clone(),
                directory: governing.directory.clone(),
                executable: name.to_string(),
                roots: package_root(&governing.package, &governing.directory).roots,
            }),
            declares: reachable(&governing.package),
            units: order(governing)?.into_units(),
        },
        through: None,
    })
}

/// `file`, placed in the unit whose `mod` chain declares it, and loose when none does: a file its package's directory holds and no `mod` reaches is taken on its own, as one no package holds is.
fn placed(
    file: PathBuf,
    manifest: Option<&Path>,
    overlay: &Overlay,
    cabinet: Option<&Path>,
) -> Result<Selection, Box<Report>> {
    // No `mod` line reaches Curios/Core, so a file of it is in no unit, wherever it sits.
    if WrittenIn::of(&file) == WrittenIn::CoreText {
        return loose(Entry::File(file), overlay);
    }

    let spelled = identity(&file);

    // An umbrella found first declares no unit, so nothing declares the file — exactly as when no manifest is above it at all.
    let Some(governing) = Governing::of_file(&file, manifest, cabinet)? else {
        return loose(Entry::File(file), overlay);
    };
    let directory = identity(&governing.directory);
    let package = package_root(&governing.package, &directory);

    // A file is a unit's when its `mod` chain reaches it, and roots that sit in one directory share it: the package's directory holds the library's modules and those of every executable beside the manifest alike. Where a file sits says which roots may declare it, and only their chains say which does. A file two of them reach is taken for the first here, and refused as that one's units are ordered (`order`). A chain that could not be read says nothing of the file, so its unit takes the file only where no chain that was read declares it and the file is written as a module, a program being what no `mod` line declares: a module that only looks unlinked because its unit is broken is that unit's, whose compilation reports the fault on its own account, and a broken program claims nothing the library declares.
    let header = directory.join(LIBRARY);
    let mut unread = None;
    for (name, executable) in &governing.package.executables {
        let entry = identity(&governing.directory.join(&executable.path));
        if spelled == entry {
            return Ok(Selection::Program(program(&governing, name, executable)?));
        }
        // The library's header is the library's own, whatever a program beside it declares.
        if spelled == header {
            continue;
        }

        let namespace = RootSource::namespace_of(&entry);
        let Some(module) = spelled
            .starts_with(&namespace)
            .then(|| module_below(&namespace, &spelled))
            .flatten()
        else {
            continue;
        };
        match entry_declares(&entry, &module, &package, overlay) {
            Chain::Reaches => {
                return Ok(Selection::Program(
                    program(&governing, name, executable)?.selected_through(file),
                ));
            }
            Chain::Misses => {}
            Chain::Unread => unread = unread.or(Some(Claimant::Program(name, executable))),
        }
    }

    // Everything else the package's directory holds is its library's to declare, when it has one.
    if anything_at(&header)
        && let Some(module) = module_of(&governing.package, &directory, &spelled)
    {
        // Placement reads only the module chain: a file no chain reaches inherits neither this package's dependencies nor its compiler requirement.
        let library = RootSource::mounted(
            &governing.package.name,
            RootKind::Ordinary,
            &header,
            RootSource::namespace_of(&header),
        )
        .reading_for(package)
        .with_overlay(overlay.clone());
        match Chain::read(library.declares_module(&module)) {
            Chain::Reaches => {
                if let Some(library) = library_through(&governing, overlay, &file)? {
                    return Ok(Selection::Library(library));
                }
            }
            Chain::Misses => {}
            Chain::Unread => unread = unread.or(Some(Claimant::Library)),
        }
    }

    let alone = loose(Entry::File(file.clone()), overlay)?;
    let (Selection::Module(_), Some(claimant)) = (&alone, unread) else {
        return Ok(alone);
    };
    match claimant {
        Claimant::Program(name, executable) => Ok(Selection::Program(
            program(&governing, name, executable)?.selected_through(file),
        )),
        Claimant::Library => Ok(match library_through(&governing, overlay, &file)? {
            Some(library) => Selection::Library(library),
            None => alone,
        }),
    }
}

/// What a unit's `mod` chain answers of a file: it reaches the file, it does not, or it could not be read, its header or one on the way unreadable or unparsed, or holding an item the parser could not read that may have been the line that reaches it.
enum Chain {
    Reaches,
    Misses,
    Unread,
}

impl Chain {
    /// What a walk of a chain answered, one that could not read a header being [`Chain::Unread`]: the fault is the compilation's to report, on its own account.
    fn read<E>(walked: Result<bool, E>) -> Self {
        match walked {
            Ok(true) => Self::Reaches,
            Ok(false) => Self::Misses,
            Err(_) => Self::Unread,
        }
    }
}

/// A unit whose chain could not be read, which takes a module no chain that was read declares.
#[derive(Clone, Copy)]
enum Claimant<'a> {
    Program(&'a String, &'a Executable),
    Library,
}

/// The library of the package `governing` governs, selected through `file`: a module its header's chain declares, or one placed in it because that chain could not be read. `None` where the walk over its graph finds no `lib.crs`, gone since placement read it: the file is then placed as in a package with no library.
fn library_through(
    governing: &Governing,
    overlay: &Overlay,
    file: &Path,
) -> Result<Option<Library>, Box<Report>> {
    Ok(order(governing)?.library().map(|units| Library {
        package: governing.package.name.clone(),
        root: governing.root.clone(),
        cabinet: governing.cabinet.clone(),
        manifest: governing.manifest.clone(),
        units: ScopedUnit {
            unit: units.unit.with_overlay(overlay.clone()),
            ..units
        },
        through: Some(file.to_path_buf()),
    }))
}

/// The text `entry` holds, which no package declares, as what it is written as: a program compiled against the prelude alone where a term closes its declarations, and a module otherwise. A file's text is read through `overlay` before the disk, and one that cannot be read is a program, whose compilation reports the read.
///
/// **It is read here and nowhere after.** What is selected holds the text that said what it is, and every command compiles that one. Read again, a file could answer otherwise: one edited in between is a program by one text and compiled from another, and a path whose second read is empty, as macOS's `/dev/stdin` over a file is, would be checked as the module nothing is written in, which passes.
fn loose(entry: Entry, overlay: &Overlay) -> Result<Selection, Box<Report>> {
    let (source, written) = match &entry {
        Entry::File(path) => {
            let text = match overlay.get(path) {
                Some(text) => text.to_string(),
                None => match read_text(path) {
                    Ok(text) => text,
                    Err(_) => return Ok(Selection::Program(Program::loose(entry, None))),
                },
            };

            (Source::held(path, text), WrittenIn::of(path))
        }
        Entry::Supplied(supplied) => (supplied.source(), supplied.written),
    };
    if Form::of(&source, written) == Form::Program {
        return Ok(Selection::Program(Program::loose(entry, Some(source))));
    }

    Ok(Selection::Module(LooseModule {
        entry,
        read: source,
    }))
}

/// A text no package declares, written as declarations alone: a unit of its own, compiled against the prelude alone and filed nowhere, its declarations standing at the compilation root as a program's do.
pub struct LooseModule {
    entry: Entry,
    /// The text it was selected by, which it is compiled from.
    read: Arc<Source>,
}

impl LooseModule {
    /// Where its text comes from.
    pub fn entry(&self) -> &Entry {
        &self.entry
    }

    /// The text it was selected by, which whoever compiles it reads in place of its file.
    pub fn read(&self) -> &Arc<Source> {
        &self.read
    }

    /// The module, as a report names it: the file it was given as, or standard input.
    pub fn named(&self) -> Named {
        match &self.entry {
            Entry::File(path) => Named::File(path.clone()),
            Entry::Supplied(supplied) => supplied.named(),
        }
    }

    /// The unit it is, at the compilation root: a file with its own modules beside it, and a text the command was handed whole supplied, each as the text it was selected by. Curios/Core is read by its own reader.
    pub fn unit(&self) -> RootSource {
        match &self.entry {
            Entry::File(path) => {
                let read = (path.clone(), self.read.text().to_string());

                RootSource::root(path).with_overlay(Overlay::of([read]))
            }
            Entry::Supplied(_) => RootSource::supplied_root(Arc::clone(&self.read)),
        }
    }

    /// The module as the program that runs its tests is compiled from: its items as the program's own ([`module_entrypoint`]), beside the source its `mod` lines resolve through.
    pub fn opened(&self) -> Result<(Entrypoint, RootSource), Box<Report>> {
        let loader = self.unit();
        let entrypoint = module_entrypoint(&loader).map_err(|error| Box::new(error.report()))?;

        Ok((entrypoint, loader))
    }
}

/// What the `mod` chain from `entry`, an executable of `package`, answers of `module`, reading `overlay`'s text before the disk. An entry that cannot be read or parsed is a chain that could not be read, as a header below it is.
fn entry_declares(
    entry: &Path,
    module: &Qualifier,
    package: &PackageRoot,
    overlay: &Overlay,
) -> Chain {
    let opened = match overlay.get(entry) {
        Some(text) => overlay_entrypoint(entry, text, Some(package)).ok(),
        None => open_entrypoint(entry, Some(package)).ok(),
    };
    let Some((entrypoint, loader, _)) = opened else {
        return Chain::Unread;
    };

    Chain::read(
        loader
            .with_overlay(overlay.clone())
            .entry_declares(&entrypoint.module.items, module),
    )
}

/// The executable `name` names in the package `governing` governs, by the name it is keyed by.
fn named<'a>(
    governing: &'a Governing,
    name: &str,
) -> Result<(&'a str, &'a Executable), Box<Report>> {
    let package = &governing.package;
    if let Some((name, executable)) = package.executables.get_key_value(name) {
        return Ok((name.as_str(), executable));
    }

    // The package's own name is declared by a file's presence rather than by a key, so the refusal names the file: this is the one name `Document::package` lets a `default` state without a key behind it, and the reader who wrote that `default` has to be told what declares it.
    let refused = match name == package.name {
        true => Refused::of("unknown executable")
            .stating(format_args!("`{name}` has no executable of its own"))
            .stating(format_args!(
                "no `{EXECUTABLE}` sits beside the manifest, and no `[executables]` key declares one by that name"
            )),
        false => Refused::of("unknown executable").stating(format_args!(
            "`{}` declares no executable named `{name}`",
            package.name
        )),
    };

    Err(candidates(refused, package).about_path(&governing.manifest))
}

/// The executable no argument means, by its name: the sole one, or the one `default` names.
fn sole(governing: &Governing) -> Result<(&str, &Executable), Box<Report>> {
    let package = &governing.package;
    if let Some(default) = &package.default {
        return named(governing, default);
    }

    let mut declared = package.executables.iter();
    match (declared.next(), declared.next()) {
        (Some((name, executable)), None) => Ok((name.as_str(), executable)),
        (None, _) => Err(Refused::of("no executable")
            .stating(format_args!("`{}` declares no executable", package.name))
            .stating(format_args!(
                "add `{EXECUTABLE}`, or declare one in `[executables]`"
            ))
            .about_path(&governing.manifest)),
        (Some(_), Some(_)) => Err(candidates(
            Refused::of("ambiguous executable").stating(format_args!(
                "`{}` declares more than one executable and no `default`",
                package.name
            )),
            package,
        )
        .stating("name one, or state `default`")
        .about_path(&governing.manifest)),
    }
}

/// `refused`, resting as well on the executables `package` does declare, which leaves the reader somewhere to go: each by its name, and the package's own by the file that declares it, since no key does.
fn candidates(refused: Refused, package: &Package) -> Refused {
    match package.executables.is_empty() {
        true => refused,
        false => refused.stating(format_args!(
            "it declares: {}",
            package
                .executables
                .iter()
                .map(
                    |(name, executable)| match executable.path == Path::new(EXECUTABLE) {
                        true => format!("`{name}`, by `{EXECUTABLE}`"),
                        false => format!("`{name}`"),
                    }
                )
                .collect::<Vec<_>>()
                .join(", ")
        )),
    }
}
