//! What `curios test` compiles and runs, with nothing it shows: the subjects a selection declares tests in ([`test_subjects`]), each one's test program under the prefixes its tests are selected at or under, for the target it runs on — taken from a cabinet where nothing it was made from moved, and compiled and filed there otherwise ([`TestSubject::compile`]) — and each of its tests run under a host its caller hands in ([`TestRun::run`]), or the page a browser runs them in ([`Tested::page`]). The command line narrates around these pieces; a caller running a package's tests in process asserts on what they answer.
//!
//! **A subject is one test program.** For the governing package entire it is its library and then each executable, and for a library, a program or a loose file its own. The one unit compiled tested among a subject's is its own ([`RootSource::tested`]), so its program schedules its own tests and nothing it stands on.
//!
//! **The cabinet is consulted exactly as `run` consults it**: one payload per declared subject and target, filed under a reserved executable name no identifier can spell (it contains `/`), holding every test the subject declares, module by module, beside the target's payload, so a warm run recompiles nothing and still reports everything. The prefixes a payload's tests were selected under are part of what it is verified against, so a run under other prefixes replaces the subject's one payload. A loose subject has no cabinet, so its tests are compiled every time.

mod outcome;
pub use outcome::{FailedCheck, Outcome};

use {
    crate::{bindings_of, engine, engine_refused, linked_of, optimize, to_cwasm},
    curios_abi::{ForeignStore, HostOps, RunAs},
    curios_browser::page,
    curios_common::{Authored, Location, Qualifier, Report, SourceName},
    curios_native::{Compiled, Stop, TestEnd},
    curios_package::{Cabinet, Entry, LIBRARY, Named, Runs, Selection, Target, tests_filed_as},
    curios_pipeline::{
        Cache, CompileError, Fold, Judging, Progress, ScheduledTest, Stage, TestModule, Took,
        fold_sources,
    },
    curios_surface::{Entrypoint, PackageRoot, RootSource, ScopedUnit},
    curios_verdict::{Program, Verdicts},
    std::{
        collections::BTreeMap,
        io,
        path::{Path, PathBuf},
    },
};

/// What stands in for a library's entry text when the payload is keyed. A library is compiled through [`Entrypoint::trivial`], which is built rather than parsed and so has no text of its own; the key has to be *something* constant, and naming it here says which constant and why. The library's own content reaches the address through the unit chain, so nothing depends on this being the program.
const LIBRARY_KEY: &str = "<library>";

/// The name a subject's page runs its program by, which is its first argument and the page's title: the package's name for its library, an executable's name, a loose file's stem, and `stdin` for standard input, which a URL could not spell as `-`.
pub fn page_name(named: &Named) -> String {
    match named {
        Named::Library(name) | Named::Executable(name) => name.clone(),
        Named::File(path) => path.file_stem().map_or_else(
            || "program".to_string(),
            |stem| stem.to_string_lossy().into_owned(),
        ),
        Named::Stdin => "stdin".to_string(),
    }
}

/// Where a declared subject's test payload is filed: the cabinet it is filed in, the package it is filed under and the executable its own declarations are filed as, the name reserved in the package for the payload, and the manifest that declares it.
struct Filing {
    cabinet: Cabinet,
    package: String,
    /// The entry, by the name its package gives it: what the payload is verified against.
    entry: SourceName,
    /// The text the entry was parsed from, which the payload is keyed on: [`LIBRARY_KEY`] for a library, which has none.
    text: String,
    executable: Option<String>,
    reserved: String,
    manifest: PathBuf,
}

/// One subject's test program as it is compiled: the units it stands on, its entry with the loader that entry's `mod` lines resolve through, the file that entry is, and where it is filed, for a subject a package declares.
pub struct TestSubject {
    named: Named,
    units: Vec<RootSource>,
    entrypoint: Entrypoint,
    loader: RootSource,
    entry: PathBuf,
    filing: Option<Filing>,
}

/// The entry as `run` passes it as `argv[0]`: a file's path, and for standard input the `-` that asked for it.
fn invoked(entry: &Entry) -> PathBuf {
    match entry {
        Entry::File(path) => path.clone(),
        Entry::Supplied(supplied) => supplied.invoked().to_path_buf(),
    }
}

/// Every subject `selection` declares tests in, in the order a run takes them: for the governing package entire its library, where it has one, then each executable in declaration order. A loose text is its own subject, a program or a module.
pub fn test_subjects(selection: Selection) -> Result<Vec<TestSubject>, CompileError> {
    match selection {
        Selection::Entire(entire) => {
            let (library, programs) = entire.parts()?;
            let mut subjects = Vec::new();
            if let Some(library) = library {
                // The library is tested in its own subject and built in every executable's, each over the dependency graph with the governing package's own library last — the order `wonder` walks and `run` compiles.
                subjects.push(TestSubject::library(
                    library.units,
                    &library.package,
                    &library.cabinet,
                    &library.manifest,
                ));
            }
            for program in programs {
                subjects.push(TestSubject::declared(program)?);
            }

            Ok(subjects)
        }
        Selection::Library(library) => Ok(vec![TestSubject::library(
            library.units,
            &library.package,
            &library.cabinet,
            &library.manifest,
        )]),
        Selection::Program(program) => match program.home() {
            Some(_) => Ok(vec![TestSubject::declared(program)?]),
            None => {
                let (entrypoint, loader, _) = program.opened().map_err(CompileError::Failure)?;

                Ok(vec![TestSubject::loose(
                    (entrypoint, loader),
                    &invoked(program.entry()),
                    program.named(),
                )])
            }
        },
        Selection::Module(module) => Ok(vec![TestSubject::loose(
            module.opened()?,
            &invoked(module.entry()),
            module.named(),
        )]),
    }
}

impl TestSubject {
    /// The packages the subject reads its files for: what a test's file is found again through, where a filed test program keeps the name of its source alone ([`Location`]).
    fn packages(&self) -> Vec<PackageRoot> {
        self.units
            .iter()
            .chain([&self.loader])
            .flat_map(RootSource::packages)
            .collect()
    }

    /// A library's tests. It has no written entry, so it is compiled through the trivial one: the subject is the library, compiled tested after its scope, the last unit under that entry, and the tail replacing the entry schedules its tests. [`LIBRARY_KEY`] stands in for the entry text the payload is keyed on.
    fn library(library: ScopedUnit, package: &str, cabinet: &Cabinet, manifest: &Path) -> Self {
        let ScopedUnit { mut scope, unit } = library.tested();
        scope.push(unit);

        Self {
            named: Named::Library(package.to_string()),
            units: scope,
            entrypoint: Entrypoint::trivial(),
            loader: RootSource::none(),
            entry: manifest.with_file_name(LIBRARY),
            filing: Some(Filing {
                cabinet: cabinet.clone(),
                package: package.to_string(),
                entry: SourceName::of(package, Path::new(LIBRARY))
                    .expect("a package's name and its header's are plain names"),
                text: LIBRARY_KEY.to_string(),
                executable: None,
                reserved: tests_filed_as(None),
                manifest: manifest.to_path_buf(),
            }),
        }
    }

    /// An executable's tests: its entry, opened with the prefixes its manifest declares as a run opens it ([`curios_package::Program::declares`]), its own declarations compiled tested, with the tail scheduling their tests.
    fn declared(program: curios_package::Program) -> Result<Self, CompileError> {
        let home = program.home().expect("a declared program has a home");
        let name = home.executable.clone();
        let (entrypoint, loader, source) = program.opened().map_err(CompileError::Failure)?;
        let entry = invoked(program.entry());
        let filing = Filing {
            cabinet: home.cabinet.clone(),
            package: home.package.clone(),
            entry: source
                .name()
                .cloned()
                .expect("a declared program's entry is named by its package"),
            text: source.text().to_owned(),
            executable: Some(home.executable.clone()),
            reserved: tests_filed_as(Some(&home.executable)),
            manifest: home.manifest.clone(),
        };
        Ok(Self {
            named: Named::Executable(name),
            units: program.into_units(),
            entrypoint,
            loader: loader.tested(),
            entry,
            filing: Some(filing),
        })
    }

    /// The tests of a text no package declares: a program's by its entry, and a module's by its items as an entry's ([`curios_package::LooseModule::opened`]), compiled against the prelude alone. `invoked` is the entry as `run` passes it.
    fn loose((entrypoint, loader): (Entrypoint, RootSource), invoked: &Path, named: Named) -> Self {
        Self {
            named,
            units: Vec::new(),
            entrypoint,
            loader: loader.tested(),
            entry: invoked.to_path_buf(),
            filing: None,
        }
    }

    /// Which subject this is, as a report names it.
    pub fn named(&self) -> &Named {
        &self.named
    }

    /// The manifest that declares the subject, for one a package declares: what a report names and its rows are linked from.
    pub fn manifest(&self) -> Option<&Path> {
        self.filing.as_ref().map(|filing| filing.manifest.as_path())
    }

    /// The directory of the cabinet the subject is filed in, for one a package declares: what its package's graph is read out of where its rows are linked.
    fn cabinet(&self) -> Option<&Path> {
        self.filing
            .as_ref()
            .map(|filing| filing.cabinet.directory())
    }

    /// The cabinet the subject is filed in, opened by `open` at the governing root, and told the executable its own declarations are filed as where it is one. `None` for a loose subject, which has no project to keep anything for.
    ///
    /// One handle per subject, as `run` holds one per invocation: a handle's placed chain is one compilation's, and a second fold on the same handle would carry the first's placements into the chain the second payload is filed against — one entry too long, which the cabinet skips.
    pub fn filed(&self, open: impl FnOnce(&Cabinet) -> Option<Verdicts>) -> Option<Verdicts> {
        let filing = self.filing.as_ref()?;
        let verdicts = open(&filing.cabinet)?;

        Some(match &filing.executable {
            Some(executable) => verdicts.executing(&filing.package, executable),
            None => verdicts,
        })
    }

    /// The subject's test program for the target `P` is built for, scheduling its tests at or under any of `under` — from `verdicts` when nothing it was made from has changed and the prefixes are the ones it was filed under, and compiled and filed there otherwise, `progress` told each step of the compile and `storing` handed the filing to do, once the program is built. Without a cabinet, compiled and filed nowhere, and `storing` not called. A selection meeting none of the subject's tests is filed too, with no payload, so a second run under it reuses every subject.
    pub fn compile<P: TargetPayload>(
        &self,
        judging: &Judging,
        verdicts: Option<&Verdicts>,
        under: &[Qualifier],
        mut observe: impl FnMut(Stage<'_>),
        mut progress: impl FnMut(Progress<'_>),
        storing: impl FnOnce(&dyn Fn() -> io::Result<Took>),
    ) -> Result<Tested<P>, CompileError> {
        let sources = fold_sources(&self.units);
        let program = self.filing.as_ref().map(|filing| Program {
            package: &filing.package,
            executable: &filing.reserved,
            entry: &filing.entry,
            text: &filing.text,
            loader: &self.loader,
            tests: Some(under),
        });
        let runs = match P::TARGET {
            Target::Native => Runs::Native { engine: engine()? },
            Target::Browser => Runs::Browser,
        };

        if let Some((verdicts, program)) = verdicts.zip(program.as_ref())
            && let Some((bytes, foreigns)) = verdicts.payload_get(program, &sources, runs)
            && let Some(tested) = decode(&bytes, foreigns, &self.packages())
        {
            return Ok(tested);
        }

        let compiled = Fold::new(
            judging,
            &self.units,
            verdicts.map(|verdicts| verdicts as &dyn Cache),
        )
        .tests(
            &self.entrypoint,
            &self.loader,
            under.to_vec(),
            &mut observe,
            &mut progress,
        )?;
        let built = compiled
            .compiled
            .map(|(module, foreigns)| P::built(&module).map(|payload| (payload, foreigns)))
            .transpose()?;
        let tested = Tested {
            modules: compiled.modules,
            unmatched: compiled.unmatched,
            built,
        };

        if let Some((verdicts, program)) = verdicts.zip(program.as_ref()) {
            storing(&|| {
                let bytes = match encode(&tested) {
                    Ok(bytes) => bytes,
                    Err(why) => {
                        return Ok(Took::Skipped(format!("it could not be serialized: {why}")));
                    }
                };
                let foreigns = tested
                    .built
                    .as_ref()
                    .map(|(_, foreigns)| foreigns.clone())
                    .unwrap_or_default();

                verdicts.payload_put(program, &sources, bytes.as_ref(), &foreigns, runs)
            });
        }

        Ok(tested)
    }
}

/// A test program as the target it is built for consumes it, as `payload_of` makes one: what [`TestSubject::compile`] builds, the cabinet files under that target, and only that target's runner reads.
pub trait TargetPayload: Sized {
    /// The target it is built for.
    const TARGET: Target;

    /// `module` built as the target consumes it.
    fn built(module: &curios_wasm::Module) -> Result<Self, Box<Report>>;

    /// The bytes the cabinet files.
    fn bytes(&self) -> &[u8];

    /// The payload whose bytes the cabinet filed under its target.
    fn filed(bytes: Vec<u8>) -> Self;
}

/// Machine code the native runtime deserializes.
pub struct Cwasm(Vec<u8>);

impl TargetPayload for Cwasm {
    const TARGET: Target = Target::Native;

    fn built(module: &curios_wasm::Module) -> Result<Self, Box<Report>> {
        to_cwasm(module).map(Self)
    }

    fn bytes(&self) -> &[u8] {
        &self.0
    }

    fn filed(bytes: Vec<u8>) -> Self {
        Self(bytes)
    }
}

/// The module Binaryen wrote, which any browser runs.
pub struct BrowserModule(Vec<u8>);

impl TargetPayload for BrowserModule {
    const TARGET: Target = Target::Browser;

    fn built(module: &curios_wasm::Module) -> Result<Self, Box<Report>> {
        optimize(module).map(Self)
    }

    fn bytes(&self) -> &[u8] {
        &self.0
    }

    fn filed(bytes: Vec<u8>) -> Self {
        Self(bytes)
    }
}

/// One subject compiled as a test program for one target: every test it declares, module by module, scheduled or skipped, and its payload with the rows it imports — `None` where it schedules none — made by [`TestSubject::compile`] alone, in this process or read back from the project's own cabinet, which is what lets [`Tested::loaded`] load its machine code.
pub struct Tested<P> {
    modules: Vec<TestModule>,
    unmatched: Vec<Qualifier>,
    built: Option<(P, ForeignStore)>,
}

impl<P> Tested<P> {
    /// Every test the subject declares, module by module, in the order its program runs them.
    pub fn modules(&self) -> &[TestModule] {
        &self.modules
    }

    /// The path of each scheduled test, in schedule order: a test's index among them is the one it is run at.
    pub fn scheduled(&self) -> impl Iterator<Item = &Authored> {
        self.modules
            .iter()
            .flat_map(|module| module.scheduled.iter().map(|test| &test.path))
    }

    /// Each prefix the program was selected under that selects none of the subject's tests.
    pub fn unmatched(&self) -> &[Qualifier] {
        &self.unmatched
    }

    /// Every test the subject declares, scheduled or not, by its path: the paths a selection meeting none of them is answered with the nearest of.
    pub fn declared(&self) -> impl Iterator<Item = &Authored> {
        self.modules.iter().flat_map(|module| {
            module
                .scheduled
                .iter()
                .map(|test| &test.path)
                .chain(&module.skipped)
        })
    }
}

impl Tested<Cwasm> {
    /// The program, compiled for the native target, loaded to run the tests of `subject` it schedules, with what answers each `foreign` row it reaches: `None` where it schedules none, and so was built no further than its judgment.
    pub fn loaded(&self, subject: &TestSubject) -> Result<Option<TestRun>, Box<Report>> {
        let Some((Cwasm(cwasm), foreigns)) = &self.built else {
            return Ok(None);
        };
        // SAFETY: a `Tested` is made by `TestSubject::compile` alone, from machine code this process precompiled or read back from the project's own cabinet, where a compilation of this compiler filed it.
        let engine = curios_native::shared_engine().map_err(engine_refused)?;
        let compiled = unsafe { Compiled::deserialize(engine, cwasm, foreigns.clone()) }
            .unwrap_or_else(|error| {
                panic!("the engine refuses machine code this compiler made: {error}")
            });
        // Resolved once for the subject: its manifests are walked and its modules compiled here, and each test is handed the resolution. A run instantiates a module in its own store, so every test still meets an instance of its own, which keeps one test's marks in a module's memory out of the next one's. A loose subject has no package, so nothing declares what would answer a `foreign` of its own, and `bindings_of` refuses one it reaches, saying so.
        let bindings = bindings_of(subject.manifest(), foreigns, subject.cabinet(), RunAs::Test)?;

        Ok(Some(TestRun {
            compiled,
            bindings,
            // argv[0] is the entry as `run` passes it: the path's bytes, since `/std/Proc/program` answers the bytes it is handed.
            argv0: subject.entry.as_os_str().as_encoded_bytes().to_vec(),
        }))
    }
}

impl Tested<BrowserModule> {
    /// The program, compiled for a browser, laid out as the page that runs the tests of `subject` it schedules, every file by its page path, its rows linked to the gateways `subject`'s packages declare: `None` where it schedules none. A reached row no gateway answers is refused as `compile` refuses it, naming the row and the table.
    pub fn page(
        &self,
        subject: &TestSubject,
    ) -> Result<Option<BTreeMap<String, Vec<u8>>>, Box<Report>> {
        let Some((BrowserModule(module), foreigns)) = &self.built else {
            return Ok(None);
        };
        let linked = linked_of(subject.manifest(), foreigns, subject.cabinet(), RunAs::Test)?;

        page(
            curios_browser::Program {
                name: &page_name(&subject.named),
                package: subject
                    .filing
                    .as_ref()
                    .map(|filing| filing.package.as_str()),
                module: module.clone(),
                foreigns,
            },
            linked,
        )
        .map(Some)
    }
}

/// A subject's test program, loaded and bound, each of whose tests runs in an instantiation of its own.
pub struct TestRun {
    compiled: Compiled,
    bindings: curios_native::ForeignBindings,
    argv0: Vec<u8>,
}

impl TestRun {
    /// Run the test at `index` in the schedule under the host `host` makes of the program's name and its one argument, `[argv0, index]`, which is how the program's runner is told which to run. A test that returns hands back what it reported, each record one check that failed, which [`Outcome::of`] reads; a trap is the error.
    pub fn run<H: HostOps + Send + Sync + 'static>(
        &self,
        index: usize,
        host: impl FnOnce(Vec<Vec<u8>>) -> H,
    ) -> Result<TestEnd, Stop> {
        let arguments = vec![self.argv0.clone(), index.to_string().into_bytes()];

        self.compiled
            .run_test(host(arguments), self.bindings.clone())
    }
}

/// What the cabinet files for one test program: its modules and each prefix it was selected under that selects nothing, by their segments, beside the target's payload — none where it schedules no test — one archive as every other artifact in the cabinet is, under the target's own payload directory, which says what the bytes are. A corrupt or foreign payload fails to decode and is a miss, never an error.
#[curios_archive::archived]
struct TestPayload {
    modules: Vec<ModulePayload>,
    unmatched: Vec<Vec<String>>,
    payload: Option<Vec<u8>>,
}

/// One module's tests as the cabinet files them: the segments of its path, each scheduled test's, and of each skipped test's path.
#[curios_archive::archived]
struct ModulePayload {
    path: Vec<String>,
    scheduled: Vec<ScheduledPayload>,
    skipped: Vec<Vec<String>>,
}

/// One scheduled test as the cabinet files it: the segments of its path, and where its name is written, its file left out ([`Location`]).
#[curios_archive::archived]
struct ScheduledPayload {
    path: Vec<String>,
    location: Option<Location>,
}

/// `tested` as the bytes the cabinet files, or why they will not serialize, for which nothing is filed, exactly as of a unit.
fn encode<P: TargetPayload>(tested: &Tested<P>) -> Result<curios_archive::Serialized, String> {
    let payload = TestPayload {
        modules: tested
            .modules
            .iter()
            .map(|module| ModulePayload {
                path: module.path.segments().to_vec(),
                scheduled: module
                    .scheduled
                    .iter()
                    .map(|test| ScheduledPayload {
                        path: test.path.segments().to_vec(),
                        location: test.location.clone(),
                    })
                    .collect(),
                skipped: module
                    .skipped
                    .iter()
                    .map(|test| test.segments().to_vec())
                    .collect(),
            })
            .collect(),
        unmatched: tested
            .unmatched
            .iter()
            .map(|prefix| prefix.segments().to_vec())
            .collect(),
        payload: tested
            .built
            .as_ref()
            .map(|(payload, _)| payload.bytes().to_vec()),
    };

    curios_archive::to_bytes(&payload)
}

/// The inverse of [`encode`], with the rows the cabinet filed beside the bytes, read as the payload of the target whose directory they were filed in, `None` on any malformation; each test's file found again through `packages`, those the subject reads its files for.
fn decode<P: TargetPayload>(
    bytes: &[u8],
    foreigns: ForeignStore,
    packages: &[PackageRoot],
) -> Option<Tested<P>> {
    let payload = curios_archive::from_bytes::<TestPayload>(bytes).ok()?;
    let located = |location: Option<Location>| {
        location.map(|location| Location {
            file: location
                .name
                .as_ref()
                .and_then(|name| packages.iter().find_map(|package| package.file_of(name))),
            ..location
        })
    };
    let modules = payload
        .modules
        .into_iter()
        .map(|module| {
            Some(TestModule {
                path: Qualifier::from(module.path),
                scheduled: module
                    .scheduled
                    .into_iter()
                    .map(|test| {
                        Some(ScheduledTest {
                            path: Authored::read(Qualifier::from(test.path))?,
                            location: located(test.location),
                        })
                    })
                    .collect::<Option<_>>()?,
                skipped: module
                    .skipped
                    .into_iter()
                    .map(|test| Authored::read(Qualifier::from(test)))
                    .collect::<Option<_>>()?,
            })
        })
        .collect::<Option<_>>()?;

    Some(Tested {
        modules,
        unmatched: payload.unmatched.into_iter().map(Qualifier::from).collect(),
        built: payload.payload.map(|bytes| (P::filed(bytes), foreigns)),
    })
}
